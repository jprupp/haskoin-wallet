{-# LANGUAGE OverloadedRecordDot #-}

-- | The program hw, from the command line to the answer. 'clientMain' is
-- all of it: it protects the memory of the process, runs the setup of a
-- first run, reads the command, the configuration and the database, which
-- it brings to the version of this hw, and runs the command. A listing
-- goes to the screen through the pager, chunk after chunk. Any other
-- answer is read whole, then printed, on the screen or in JSON
-- ('jsonPrinter').
--
-- What a command does with the lock of the commands, which keeps two
-- commands from changing the wallet at the same time
-- ("Haskoin.Wallet.Database.CommandLock"), is decided here, by its kind
-- ('lockKind'), and nowhere else for a command that may change the
-- wallet:
--
-- * A command that may change the wallet holds the lock for all its work
--   (@walletWork@): it opens the database to write, which makes or
--   migrates its tables, writes a missing journal, runs, with its
--   questions and its saves, and writes the copies, the journal and the
--   accounts of the indexer. The lock is released before the answer is
--   printed and before an indexer is restarted: a pager or a pipe that
--   nobody reads must not keep the wallet held.
--
-- * A command that only reads ('Haskoin.Wallet.Cli.Command.onlyReads')
--   takes no lock when the database file is ready (the type
--   t'FileState'), and answers while
--   another command holds the wallet. It takes the lock for a moment in
--   two cases, and lets go of it before it prints: for a file that needs
--   work before it can be read, which it waits for as any command, and
--   for a journal that is missing or behind, which it leaves alone when
--   the lock is taken (@readStart@).
--
-- * A command of the indexer holds the lock while the database is
--   opened to write, not for its run: it may wait on its user and
--   download for minutes. startindexer reads the accounts of the wallet
--   in that same hold (@startIndexerWork@), and takes the lock a second
--   time, for its last step: the write of the accounts that the indexer
--   follows ("Haskoin.Wallet.Commands.Indexer"). runindexer takes no
--   lock at all.
--
-- Whatever hw does under the lock, it does with the configuration as its
-- file has it then, read again under the lock (@underLockOf@): the
-- command that held the lock before may have changed it, and a command
-- that waited must not act on what it read before the wait. So it
-- writes no journal that setconfig --no-journal has just removed, and
-- does not go on with a --network that setconfig has just hidden.
--
-- Help, --version and a usage error stop before the configuration is
-- read: they work without a wallet, and leave the data directory as it is.
module Haskoin.Wallet.Main where

import Control.Applicative ((<|>))
import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (AsyncException (UserInterrupt), Exception (..), IOException, SomeException, asyncExceptionFromException, asyncExceptionToException, catch, evaluate, mask, throwIO, try, uninterruptibleMask_)
import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (forM_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Text (Text)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding, utf8)
import Haskoin.Wallet.Amounts (UnitChoice)
import Haskoin.Wallet.Cli.Command (Command (..), LockKind (..), addressCodeOf, coinsListedOf, csvFileOf, lockKind, namesFirstStep, txShownOf, viewOf, wordsLayoutOf, wrapsLines, writesEvents)
import Haskoin.Wallet.Cli.Events.Channel (writeNotice)
import Haskoin.Wallet.Cli.HiddenInput (forgetTypedSecrets, hideInputAgain, stoppedWithInputShown)
import Haskoin.Wallet.Cli.Listing (ChunkAt (..), KeptTags, Sections, configListingOrder, streamListing)
import Haskoin.Wallet.Cli.Pager (Paged (..), Shown (..), pagerCommand, tableShown, withPager)
import Haskoin.Wallet.Cli.Parser (GlobalOptions (..), generalOptionsAlone, namedInPortfolio, parserMain)
import Haskoin.Wallet.Cli.PrettyPrinter (prettyPrinter)
import Haskoin.Wallet.Cli.PrettyPrinter.Listing (chunkOfSections, firstStepDoc, keptTagsDoc, sectionsPrinter, tableHead)
import Haskoin.Wallet.Cli.PrettyPrinter.NextSteps (printNextSteps)
import Haskoin.Wallet.Cli.Response (Response (..), responseFailed)
import Haskoin.Wallet.Cli.Setup (needsSetup, setupMain)
import Haskoin.Wallet.Cli.Style (Style, renderWithin)
import Haskoin.Wallet.Cli.Wrap (dieWith, screenWidthOf, warn, warningsThrough)
import Haskoin.Wallet.Commands (answerWalletNaming, commandListing, commandResponse, journalBeforeCommand, journalBehind, keptTagsOfListing, listingTagWidths, listingWalletNaming, refusedNetwork, restartForNewAccounts, runsOnDamagedDatabase)
import Haskoin.Wallet.Commands.Indexer (cmdStartIndexer, startIndexerAccounts)
import Haskoin.Wallet.Commands.MessageSigning (showCheckedMessage)
import Haskoin.Wallet.Config (Config (..), commandUnit, configUnderLock, databaseFile, initConfig, realDatabaseFile)
import Haskoin.Wallet.Config.View (View (..))
import Haskoin.Wallet.Database (DB, DatabaseFailure (..), runDB, tryDatabase)
import Haskoin.Wallet.Database.Backup (backupDatabase, migrationBackupDirectory)
import Haskoin.Wallet.Database.CommandLock (LockWait (..), holdingCommandLock, underCommandLock)
import Haskoin.Wallet.Database.Failure (Busy (..), databaseFailureExplained)
import Haskoin.Wallet.Database.Migration (FileState (..), Hooks (..), checkDatabaseNamed, migrateDB)
import Haskoin.Wallet.Database.Portfolio (WalletNaming)
import Haskoin.Wallet.Database.Tag (TagWidths)
import Haskoin.Wallet.Failure (Failure, failureSaying, failureText)
import Haskoin.Wallet.Indexer.Run (runIndexer)
import Haskoin.Wallet.Memory (keepMemoryPrivate)
import Haskoin.Wallet.Network (AnyNetwork)
import Haskoin.Wallet.Util (encodeJsonPretty, encodeJsonPrettyLazy)
import Prettyprinter (Doc, vcat)
import qualified System.Console.Terminal.Size as Terminal
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess, exitWith)
import System.IO (hFlush, stdout)
import System.Posix.Signals (Handler (..), Signal, installHandler, raiseSignal, sigCONT, sigHUP, sigINT, sigTERM, sigTSTP)

{- The program -}

-- | Run hw on the arguments of the process: see the header of this module
clientMain :: IO ()
clientMain = handlingStops >> endingOnSignals runCommand forgetTypedSecrets

{- Signals -}

-- | Run hw, then the steps that put its terminal back, however hw ended:
-- the echo of the terminal after a secret
-- ("Haskoin.Wallet.Cli.HiddenInput") and what was typed ahead of it. A
-- kill (SIGTERM) or the end of its terminal (SIGHUP) ends the run as
-- Ctrl-C does, which GHC alone turns into an exception. A kill at the
-- question of the mnemonic left the terminal without echo, and the user
-- then typed commands that did not show.
--
-- The steps take a bounded time: the longest waits two seconds for the
-- end of a paste. So SIGINT, SIGTERM and SIGHUP are held while they run
-- ('holdingSignals'), and nothing interrupts them. A second Ctrl-C there
-- once ended hw at once, by the action of the system, with the terminal
-- as the wait had it: without echo, and giving bytes rather than lines.
-- Before the steps start, while the command still ends, a second signal
-- ends hw at once, as before: it is the way out of a command that hangs.
--
-- Once the steps ran, hw ends by the first signal that came, with the
-- action the system gives it, so that the shell sees how it ended: 143
-- for a kill.
endingOnSignals :: IO () -> IO () -> IO ()
endingOnSignals run putBack = do
  mainThread <- myThreadId
  forM_ [sigTERM, sigHUP] $ \signal ->
    installHandler signal (CatchOnce (throwTo mainThread (EndedBySignal signal))) Nothing
  ended `catch` \(EndedBySignal signal) -> do
    _ <- installHandler signal Default Nothing
    raiseSignal signal
  where
    ended = mask $ \restore -> do
      outcome <- try (restore run)
      held <- uninterruptibleMask_ (holdingSignals putBack)
      unless (either bySignal (const False) outcome) $ forM_ held (throwIO . endingBy)
      either throwIO return outcome
    bySignal :: SomeException -> Bool
    bySignal failure = isJust (fromException failure :: Maybe EndedBySignal) || fromException failure == Just UserInterrupt

-- | Run the steps given with SIGINT, SIGTERM and SIGHUP held: none of
-- them ends hw meanwhile, and the first that came is given, if any. The
-- caller then ends hw by it. Nothing takes these signals afterwards: this
-- is for the last steps of hw.
holdingSignals :: IO () -> IO (Maybe Signal)
holdingSignals steps = do
  first <- newIORef Nothing
  forM_ [sigINT, sigTERM, sigHUP] $ \signal ->
    installHandler signal (Catch (atomicModifyIORef' first (\held -> (held <|> Just signal, ())))) Nothing
  steps
  readIORef first

-- | The exception by which a signal that was held ends hw: that of GHC
-- for Ctrl-C, whose way out writes what hw still has to print, and
-- t'EndedBySignal' for a kill or a hangup
endingBy :: Signal -> SomeException
endingBy signal
  | signal == sigINT = toException UserInterrupt
  | otherwise = toException (EndedBySignal signal)

-- | The signal that ends hw, as an exception of the main thread. It is
-- asynchronous, as Ctrl-C is: the steps that catch every synchronous
-- failure of a command, to report it, let it pass.
newtype EndedBySignal = EndedBySignal Signal
  deriving (Show)

instance Exception EndedBySignal where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

-- | Have Ctrl-Z (SIGTSTP) stop hw with the terminal of the user as hw
-- found it, and have hw hide its input again when it continues
-- (SIGCONT): see "Haskoin.Wallet.Cli.HiddenInput". The handler of hw
-- takes the place of the one of the runtime of GHC, which stops hw with
-- the terminal as it is: without echo at the question of a secret.
--
-- hw stops by the action that the system gives the signal, as a program
-- with no handler does. The system then stops no program that no shell
-- could continue, where SIGSTOP would stop it for good.
handlingStops :: IO ()
handlingStops = do
  void $ installHandler sigTSTP (Catch (stoppedWithInputShown stop)) Nothing
  void $ installHandler sigCONT (Catch hideInputAgain) Nothing
  where
    stop = do
      handler <- installHandler sigTSTP Default Nothing
      raiseSignal sigTSTP
      void (installHandler sigTSTP handler Nothing)

-- | What 'clientMain' runs before it forgets what was typed ahead of a
-- secret ("Haskoin.Wallet.Cli.HiddenInput"): hw ends through an exit from
-- several places here, and each must pass there.
runCommand :: IO ()
runCommand = do
  -- This comes first, before any secret is typed. See
  -- "Haskoin.Wallet.Memory".
  keepMemoryPrivate
  setUtf8Encoding
  argumentsProblem <- invalidArgumentsError
  forM_ argumentsProblem dieWith
  -- Plain hw, where it was never set up, asks its user the settings to
  -- start with and writes the configuration file. With a file, plain hw
  -- shows its help, as --help does: the parser has it do so. See
  -- "Haskoin.Wallet.Cli.Setup".
  firstRun <- needsSetup
  when firstRun $ setupMain >> exitSuccess
  -- Options alone, as hw --json, name no command. Before the setup, they
  -- get the refusal every command gets, which says to run plain hw,
  -- rather than the usage error of the parser. Once hw is set up, the
  -- parser says that the command is missing.
  optionsOnly <- generalOptionsAlone <$> getArgs
  when optionsOnly $ either (dieWith . failureText) (const (return ())) =<< initConfig
  (cmd, globals) <- parserMain
  let line = Line cmd globals
  -- sync --events: from here on stderr holds events alone, so each
  -- warning of this run is a notice among them
  when (writesEvents cmd) $ warningsThrough writeNotice
  -- Only a command reads the configuration and touches the database:
  -- help, --version and usage errors leave ~/.hw as it is, and a
  -- database newer than this hw still gets help. A command run before
  -- hw was set up is refused here, and told to run plain hw: it takes
  -- no lock, and creates no file.
  (fileConfig, warnings) <- orRefuse line =<< initConfig
  forM_ warnings warn
  -- What the command line says of one command, and no key of the file
  let cfg = fileConfig {configNoPager = globals.globalNoPager, configInPortfolio = namedInPortfolio globals}
      -- The work under the lock of the commands, which reads the
      -- configuration again, and refuses a network that it hides now
      locked :: (Config -> IO (Either Failure a)) -> IO a
      locked work = do
        outcome <- orRefuse line =<< underLockOf line cfg warnings work
        either (uncurry (answerHidden line)) return outcome
  case lockKind cmd of
    ChangesWallet -> finish line =<< locked (walletWork line)
    RunsIndexer -> do
      -- Before the wait for the lock, which checks again: a network
      -- hidden already is refused at once
      refuseHidden line cfg
      case cmd of
        -- runindexer runs for days, and holds no database, so that the
        -- other commands run beside it
        CommandRunIndexer netM -> runIndexerMain globals.globalJson cfg netM
        -- startindexer reads the accounts of the wallet in the hold
        -- that opens the database, and runs with them
        CommandStartIndexer netM yes -> do
          (now, accountsRead) <- locked (startIndexerWork line netM)
          printAnswer line now =<< cmdStartIndexer now netM yes accountsRead
        _ -> runUnlocked line =<< locked (startUp line BusyUnderLock (const True))
    ReadsOnly -> do
      refuseHidden line cfg
      runUnlocked line =<< readStart line cfg locked

{- A command and the lock of the commands -}

-- | What the command line of a run of hw says: its command, and the
-- options that go with any command. It is one value because every step
-- of a run needs both.
data Line = Line
  { lineCommand :: !Command,
    lineOptions :: !GlobalOptions
  }

-- | What a command that may change the wallet leaves to do once the
-- lock of the commands is released: its answer to print, with the
-- configuration that it ran with, and the indexers to restart
-- ('commandResponse')
data Done = Done !Config !Response ![AnyNetwork]

-- | Run the work of a command under the lock of the commands, which hw
-- waits for as a command does, with the configuration read again under
-- the lock ('configUnderLock'). The work starts from the configuration
-- given, which found the database, and from the warnings told already.
-- A lock that another command still holds after the wait is the failure
-- with the reason databasebusy: nothing was done.
--
-- A --network that the configuration read under the lock hides is
-- refused here, before any work: the answer is then that refusal, with
-- the configuration that hides the network, and the work does not run
-- ('refusedNetwork'). It is the one place where a command under the
-- lock is checked, whatever its kind. The check before the lock
-- (@refuseHidden@) is not enough for a command that waited: setconfig
-- may have hidden the network meanwhile, and the command then set up an
-- index, or made a database, for a network that hw no longer shows. The
-- caller prints the refusal once the lock is released (@answerHidden@).
underLockOf :: Line -> Config -> [String] -> (Config -> IO (Either Failure a)) -> IO (Either Failure (Either (Config, Failure) a))
underLockOf line cfg told work =
  underCommandLock cfg . runExceptT $ do
    (now, warnings) <- ExceptT (configUnderLock cfg told)
    liftIO (forM_ warnings warn)
    case refusedNetwork now line.lineCommand of
      Just refusal -> return (Left (now, refusal))
      Nothing -> Right <$> ExceptT (work now)

-- | All the work of a command that may change the wallet, under the lock
-- of the commands, which the caller holds from before this to after it
-- (@underLockOf@). It is the one place where such a command runs.
--
-- First comes 'startUp', then the command, and what hw does by itself
-- after it ('commandResponse'). What is left is printed once the lock is
-- released (@finish@).
walletWork :: Line -> Config -> IO (Either Failure Done)
walletWork line cfg = runExceptT $ do
  _ <- ExceptT (startUp line BusyUnderLock (const True) cfg)
  (response, followed) <- liftIO (commandResponse cfg (commandUnit cfg line.lineOptions.globalUnit) line.lineCommand)
  return (Done cfg response followed)

-- | What startindexer does under the lock of the commands before its
-- question, in one hold, which the caller has (@underLockOf@): 'startUp',
-- then the read of the accounts that it starts from
-- ('startIndexerAccounts'). The answer is the configuration for the
-- command to run with, and those accounts, or the failure of SQLite on
-- their read. That failure is no refusal of this hold: the command
-- answers it itself, after its refusals that need no account
-- ('cmdStartIndexer').
--
-- Both are one hold so that the command waits for the lock once before
-- its question. A wait that fails with the reason databasebusy then did
-- nothing, and what the command reads is read under the configuration
-- that the hold checked: a network that setconfig hid meanwhile is
-- refused before either. The read once had a hold of its own, in the
-- code of the command, after this one. A setconfig between the two went
-- unseen, and a second wait that timed out said databasebusy once the
-- first hold had made the database.
startIndexerWork :: Line -> Maybe AnyNetwork -> Config -> IO (Either Failure (Config, Either Failure [Text]))
startIndexerWork line netM cfg = runExceptT $ do
  now <- ExceptT (startUp line BusyUnderLock (const True) cfg)
  accountsRead <- liftIO (startIndexerAccounts now netM)
  return (now, accountsRead)

-- | What hw does on the database before a command, under the lock of
-- the commands, which the caller holds: the configuration given, for the
-- command to run with, or the refusal of a database that hw does not
-- open.
--
-- The database is opened to write when the function says so of its file
-- ('openDatabase'). Then the journal hw keeps for ledger is written
-- when the configuration asks for one and the file is not there: the
-- key was set by hand or in the setup, or the file was deleted. It is
-- also written when the accounts of the tags changed in the
-- configuration file since it was written ('journalBeforeCommand'). A
-- damaged database that the command runs on has no journal to write.
startUp :: Line -> Busy -> (FileState -> Bool) -> Config -> IO (Either Failure Config)
startUp line busy writes cfg = runExceptT $ do
  opened <- ExceptT (openDatabase line busy writes cfg)
  liftIO $ when (isJust opened) (journalBeforeCommand cfg line.lineCommand)
  return cfg

-- | Look at the database file before a command, and open it to write
-- when the function says so of its state: its tables are then made, or
-- migrated, and its file is put in WAL mode. The caller holds the lock
-- of the commands when the function may say so. The answer is the state
-- of the file as it was found, or Nothing for a damaged database that
-- the command runs on.
--
-- A database of an earlier version is refused, untouched, and the
-- refusal names its file. Its version is read without a connection that
-- writes, which would change the journal mode of its file.
--
-- A database SQLite cannot read stops every command but those that
-- bring a backup back, and show of a database file, which says what a
-- backup holds ('runsOnDamagedDatabase'). They run without it. Any
-- other failure of SQLite stops the command, with a sentence that says
-- what to do.
openDatabase :: Line -> Busy -> (FileState -> Bool) -> Config -> IO (Either Failure (Maybe FileState))
openDatabase line busy writes cfg = do
  let database = databaseFile cfg
  opened <- tryDatabase . runExceptT $ do
    state <- ExceptT (checkDatabaseNamed database (realDatabaseFile cfg))
    when (writes state) $
      ExceptT (runDB cfg (migrateDB (migrationHooks line.lineOptions.globalJson cfg) database))
    return state
  case opened of
    Right checked -> return (Just <$> checked)
    Left failure -> do
      runs <- case failure of
        DatabaseDamaged _ -> runsOnDamagedDatabase line.lineCommand
        _ -> return False
      if runs then return (Right Nothing) else Left <$> databaseFailureExplained busy cfg failure

-- | What a command that only reads does before it reads, with the
-- function that runs work under the lock of the commands: the
-- configuration for the command to run with.
--
-- A database file that is ready is read as it is, and the command takes
-- no lock for it, so that it answers beside a command that holds the
-- wallet. A journal that is missing or behind is then written when the
-- lock is free at once, and left to the next command when it is not:
-- the command must answer now, and the command that holds the lock
-- passed here as it began.
--
-- Whether the journal is behind is asked two times. The first time
-- costs no lock, and goes by the configuration that the command read as
-- it started. The second time is under the lock, and goes by the
-- configuration read again there ('configUnderLock'): a setconfig
-- --no-journal that ended in between removed the journal, and the first
-- configuration would write it again. That second reading serves the
-- journal alone. The command runs with the configuration it had, tells
-- no warning of the second reading, and leaves the journal alone,
-- without a word, when the second reading fails: the journal is no part
-- of its answer.
--
-- A file that is not ready, a new one, one to migrate or one that is not
-- in WAL mode, is opened to write under the lock, which the command
-- waits for as any command. The file is looked at again under the lock:
-- the command that held it may have done the work.
--
-- SQLite that says the database is busy keeps the reason databasebusy
-- here, under the lock too ('BusyToRead'): the command changes nothing
-- of the wallet, so to run it again is always safe.
readStart :: Line -> Config -> ((Config -> IO (Either Failure Config)) -> IO Config) -> IO Config
readStart line cfg locked = do
  found <- orRefuse line =<< openDatabase line BusyToRead (const False) cfg
  if found == Just NeedsPreparing
    then locked (startUp line BusyToRead (/= ReadyToRead))
    else do
      behind <- journalBehind cfg
      when behind . void . holdingCommandLock TryOnce (realDatabaseFile cfg) $
        configUnderLock cfg [] >>= mapM_ (\(now, _) -> journalBeforeCommand now line.lineCommand)
      return cfg

-- | Refuse a command whose --network names a network that the
-- configuration hides, before the database is looked at and before any
-- lock, for a command that holds no lock for its run ('refusedNetwork').
-- A command that only reads most often takes no lock at all: this is
-- then its one check. A command that goes on to the lock is checked
-- again there, with the configuration of that moment (@underLockOf@).
refuseHidden :: Line -> Config -> IO ()
refuseHidden line cfg = forM_ (refusedNetwork cfg line.lineCommand) (answerHidden line cfg)

-- | End hw with the refusal of a --network that the configuration given
-- hides. The refusal is the answer of the command, in JSON too, with the
-- reason hiddennetwork: it goes where an answer goes, and not where the
-- refusal of a database does (@refuseWith@). No lock is held here.
answerHidden :: Line -> Config -> Failure -> IO a
answerHidden line cfg refusal = printAnswer line cfg (ResponseError refusal) >> exitFailure

-- | Run a command that holds no lock of the commands for its run, one
-- that only reads or one of the indexer, and print its answer.
--
-- A listing goes to the screen, unless --json or --csv asks for it
-- whole: then it is an answer as any other. On the screen, a listing
-- that asks for no order takes that of the configuration.
runUnlocked :: Line -> Config -> IO ()
runUnlocked line cfg = case commandListing cfg (configListingOrder cfg) cmd of
  Just listing
    | not globals.globalJson,
      Nothing <- csvFileOf cmd -> do
        pager <- pagerCommand stdout globals.globalNoPager
        naming <- listingWalletNaming cfg
        tagsWide <- listingTagWidths cfg
        -- The tags the listing keeps the rows of, which its first line
        -- names. A word that is no tag is refused, as any answer is.
        kept <- keptTagsOfListing cfg cmd
        case kept of
          Left refusal -> printAnswer line cfg (ResponseError refusal)
          Right keptM -> do
            let firstStep = if namesFirstStep cmd then firstStepDoc else const Nothing
                view = viewOf (configListingView cfg) cmd
            failure <- printListing cfg pager (commandUnit cfg globals.globalUnit) view naming tagsWide (wrapsLines view) keptM firstStep listing
            forM_ failure (printAnswer line cfg . ResponseError)
  _ -> do
    (response, followed) <- commandResponse cfg (commandUnit cfg globals.globalUnit) cmd
    finish line (Done cfg response followed)
  where
    cmd = line.lineCommand
    globals = line.lineOptions

-- | What is left of a command once its work is done and the lock of the
-- commands released: the indexers restart when the command gave them
-- accounts to follow, and the answer is printed.
finish :: Line -> Done -> IO ()
finish line (Done cfg response followed) = do
  restartForNewAccounts followed
  printAnswer line cfg response

-- | Print the answer of a command, on the screen or in JSON, in the
-- unit and the view that an option asks for, or those of the
-- configuration. An answer that says the command failed exits as a
-- failure. The screen names the wallet of each portfolio when the
-- database has several. JSON always gives the wallet.
printAnswer :: Line -> Config -> Response -> IO ()
printAnswer line cfg res
  | line.lineOptions.globalJson = jsonPrinter res
  | otherwise = do
      naming <- answerWalletNaming cfg res
      showCheckedMessage cmd res
      prettyPrinter (commandUnit cfg line.lineOptions.globalUnit) (viewOf (configListingView cfg) cmd) naming (addressCodeOf cmd) (txShownOf cmd) (coinsListedOf cmd) (wordsLayoutOf cmd) res
      printNextSteps cmd res
  where
    cmd = line.lineCommand

-- | The value that a step before the command gave, or the end of hw
-- with its refusal ('refuseWith')
orRefuse :: Line -> Either Failure a -> IO a
orRefuse line = either (refuseWith line.lineOptions.globalJson) return

-- | Print a listing on the screen, chunk by chunk, through the pager when
-- there is one, its elements in the view given. The pager keeps the rows
-- of a table whole, and the first lines of a table of one section taller
-- than the screen on the screen, its title and its header ('tableHead'):
-- the first chunk tells how tall the table is, the height of the
-- terminal how tall the screen. The pager wraps the
-- lines of the other views, rather than cut them ('wrapsLines').
-- Every chunk names the wallet of a portfolio or not, as given, and
-- gives the columns of tags of a table the widths given.
--
-- A listing that fails answers with why, and writes nothing of it: the
-- failure is no part of the listing, so it does not go through the
-- pager, which cuts a long line of a table at the edge of the screen.
-- The caller prints it as the failure of any command, once the pager has
-- ended.
--
-- A listing that keeps the rows of some tags starts with a line that
-- names them ('keptTagsDoc'), above its first chunk, so that the reader
-- knows rows are left out. That line is then the first one, not the
-- title of a table, so the pager keeps no line on the screen.
--
-- Below a chunk comes what the function given says of its answer, if
-- anything: how to get the first row of a listing that has none, for a
-- command line that narrows the listing in no way ('namesFirstStep').
printListing :: Config -> Maybe String -> UnitChoice -> View -> WalletNaming -> TagWidths -> Bool -> Maybe KeptTags -> (Response -> Maybe (Doc Style)) -> ExceptT Failure (DB IO) Sections -> IO (Maybe Failure)
printListing cfg pager choice view naming tagsWide wraps keptM firstStep listing = do
  screenRows <- fmap Terminal.height <$> Terminal.size
  -- The width the pager prints on: the title of balances takes more
  -- lines on a narrow screen
  width <- screenWidthOf stdout
  let linesOf = length . lines . renderWithin width
  -- How many lines the first chunk starts with that the pager can keep
  -- on the screen, if any: the pager starts at the first chunk, and asks
  -- then
  headLines <- newIORef Nothing
  let shownOf doc
        | wraps = return WrappedLines
        | otherwise = maybe Lines (tableShown screenRows (linesOf doc)) <$> readIORef headLines
  withPager (Paged {pagedOn = stdout, pagedName = "listing", pagedSecure = False, pagedAgain = False}) pager shownOf $ \write -> do
    streamed <- streamListing cfg listing $ \at answer -> do
      sections <- sectionsPrinter choice view naming tagsWide answer
      when (chunkFirst at && isNothing keptM) $ writeIORef headLines (linesOf <$> (tableHead view at =<< sections))
      write . vcat $
        [keptTagsDoc kept | Just kept <- [keptM], chunkFirst at]
          <> [chunkOfSections at answer sections]
          <> maybeToList (firstStep answer)
    return (either Just (const Nothing) streamed)

-- | Stop a command that hw refuses once its command line is read, before
-- it runs: a home that is not set up, a database that cannot be opened,
-- or one of an earlier version. With --json, the refusal is the JSON
-- error of any refusal of a command, on stdout: a script reads one kind
-- of failure. Before, these were text on stderr, and stdout was empty. A
-- command line that does not read is refused by the parser, as text on
-- stderr, with the usage of the command: no --json was read.
refuseWith :: Bool -> Failure -> IO a
refuseWith json refusal
  | json = jsonPrinter (ResponseError refusal) >> exitFailure
  | otherwise = dieWith (failureText refusal)

-- | How the migration talks to the user, on stderr, and backs up the
-- database before it changes anything. A backup that fails stops the
-- command ('refuseWith').
migrationHooks :: Bool -> Config -> Hooks
migrationHooks json cfg =
  Hooks
    { announce = warn,
      backup = \version stamp -> do
        let database = databaseFile cfg
        -- Without its backup, the database is not migrated
        copy <- either (refuseWith json . failureSaying) return =<< backupDatabase database (realDatabaseFile cfg) (migrationBackupDirectory database) version stamp
        warn $ "The database at version " <> show version <> " was backed up to " <> copy
    }

-- | Run the indexer of a network until a signal stops it
-- ("Haskoin.Wallet.Indexer.Run"), and end hw: with the exit code of the
-- failure, which says whether a person must act first
runIndexerMain :: Bool -> Config -> Maybe AnyNetwork -> IO a
runIndexerMain json cfg netM =
  runIndexer cfg netM >>= either failed (const exitSuccess)
  where
    failed (code, failure) = do
      if json then C8.putStr (encodeJsonPretty (ResponseError (failureSaying failure))) else warn failure
      exitWith code

{- The encoding of the arguments -}

-- | Use UTF-8 for the command line arguments, the standard streams and file
-- paths, whatever the locale of the process is.
--
-- GHC decodes the command line arguments with the file system encoding, which
-- follows the locale. In a process without a UTF-8 locale (cron jobs,
-- containers, some ssh sessions), every non-ASCII character of an argument is
-- replaced by U+FFFD. The message given to signmsg would then be signed
-- silently altered, and printing it back would fail. This must run before the
-- arguments are parsed.
--
-- With the strict UTF-8 encoding, an argument that is not valid UTF-8 is an
-- error instead of being altered.
setUtf8Encoding :: IO ()
setUtf8Encoding = do
  setLocaleEncoding utf8
  setFileSystemEncoding utf8

-- | The error to report when the command line arguments are not valid UTF-8,
-- or Nothing when they are. GHC decodes the arguments on every call of
-- getArgs, so the command line parser would otherwise fail with a raw
-- decoding exception.
invalidArgumentsError :: IO (Maybe String)
invalidArgumentsError = do
  decoded <- try getArgs :: IO (Either IOException [String])
  return $
    case decoded of
      Left _ ->
        Just
          "The command line arguments are not valid UTF-8.\
          \ hw reads and prints text, including signed messages, as UTF-8."
      Right _ -> Nothing

{- JSON output -}

-- | The answer in JSON on stdout. A failure exits as one, as the pretty
-- printer does, so that a script can tell it from the exit code.
--
-- The answer is whole when this starts: the command read it in one
-- transaction, so a failure of the database is the JSON error alone, and
-- never follows a part of an answer. Its text is not whole. It is written
-- piece by piece as it is made ('encodeJsonPrettyLazy'), and each row of
-- the answer is let go of once it is written: a long listing then takes
-- no more memory to write than to read. Whether the answer is a failure
-- is worked out before the write for that reason. Asked after it, the
-- question kept the whole answer until the end.
--
-- stdout is flushed here. What is left in its buffer at the end of the
-- program is written by the runtime of GHC, which ignores a failure: an
-- answer cut short by a full disk would end with success. Here the
-- failure of a write ends hw as any failure it does not expect. A reader
-- that went away, as in @hw txs --json | head@, still ends hw in silence
-- and with success: the runtime of GHC does so for stdout.
--
-- An answer that is a failure exits as one even when its text could not
-- be written.
jsonPrinter :: Response -> IO ()
jsonPrinter res = do
  failed <- evaluate (responseFailed res)
  if failed
    then (try write :: IO (Either IOException ())) >> exitFailure
    else write
  where
    write = BL.putStr (encodeJsonPrettyLazy res) >> hFlush stdout

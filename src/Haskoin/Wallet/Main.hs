-- | The program hw, from the command line to the answer. 'clientMain' is
-- all of it: it protects the memory of the process, runs the setup of a
-- first run, reads the command, the configuration and the database, which
-- it brings to the version of this hw, and runs the command. A listing
-- goes to the screen through the pager, chunk after chunk. Any other
-- answer is read whole, then printed, on the screen or in JSON
-- ('jsonPrinter').
--
-- A command that may change the database opens it to write, under the
-- lock of the commands, before it runs. A command that only reads
-- ('onlyReads') opens no connection that writes when the database file is
-- ready (the type t'FileState'): it then takes no lock at all, and
-- answers while another command holds the database.
--
-- Help, --version and a usage error stop before the configuration is
-- read: they work without a wallet, and leave the data directory as it is.
module Haskoin.Wallet.Main where

import Control.Applicative ((<|>))
import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (AsyncException (UserInterrupt), Exception (..), IOException, SomeException, asyncExceptionFromException, asyncExceptionToException, catch, evaluate, mask, throwIO, try, uninterruptibleMask_)
import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (forM_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, isNothing, maybeToList)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding, utf8)
import Haskoin.Wallet.Amounts (UnitChoice)
import Haskoin.Wallet.Cli.Command (Command (..), addressCodeOf, coinsListedOf, csvFileOf, namesFirstStep, onlyReads, txShownOf, viewOf, wordsLayoutOf, wrapsLines, writesEvents)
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
import Haskoin.Wallet.Commands (answerWalletNaming, commandListing, commandResponse, journalBeforeCommand, keptTagsOfListing, listingTagWidths, listingWalletNaming, refusedNetwork, runsOnDamagedDatabase)
import Haskoin.Wallet.Commands.MessageSigning (showCheckedMessage)
import Haskoin.Wallet.Config (Config (..), commandUnit, databaseFile, initConfig)
import Haskoin.Wallet.Config.View (View (..))
import Haskoin.Wallet.Database (DB, DatabaseFailure (..), runDB, tryDatabase)
import Haskoin.Wallet.Database.Backup (backupDatabase, migrationBackupDirectory)
import Haskoin.Wallet.Database.Failure (databaseFailureExplained)
import Haskoin.Wallet.Database.Migration (FileState (..), Hooks (..), checkDatabaseFile, migrateDB)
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
  (cmd, globals@(GlobalOptions unitGiven json noPager _ _)) <- parserMain
  -- sync --events: from here on stderr holds events alone, so each
  -- warning of this run is a notice among them
  when (writesEvents cmd) $ warningsThrough writeNotice
  -- Only a command reads the configuration and touches the database:
  -- help, --version and usage errors leave ~/.hw as it is, and a
  -- database newer than this hw still gets help. A command run before
  -- hw was set up is refused here, and told to run plain hw.
  (fileConfig, warnings) <- either (refuseWith json) return =<< initConfig
  -- What the command line says of one command, and no key of the file
  let cfg = fileConfig {configNoPager = noPager, configInPortfolio = namedInPortfolio globals}
  forM_ warnings warn
  let choice = commandUnit cfg unitGiven
      -- The view an option asks for, or that of the configuration
      view = viewOf (configListingView cfg) cmd
      -- An answer on the screen, or in JSON. One that says the command
      -- failed exits as a failure. The screen names the wallet of each
      -- portfolio when the database has several. JSON always gives the
      -- wallet.
      answer res
        | json = jsonPrinter res
        | otherwise = do
            naming <- answerWalletNaming cfg res
            showCheckedMessage cmd res
            prettyPrinter choice view naming (addressCodeOf cmd) (txShownOf cmd) (coinsListedOf cmd) (wordsLayoutOf cmd) res
            printNextSteps cmd res
  -- A --network the configuration hides is refused before the command
  -- runs and before the database is opened: nothing but the
  -- configuration says so. The refusal is an answer, in JSON too.
  forM_ (refusedNetwork cfg cmd) $ \refusal -> do
    answer (ResponseError refusal)
    exitFailure
  -- runindexer runs for days, and holds no database, so that the other
  -- commands run beside it. It ends here.
  case cmd of
    CommandRunIndexer netM -> runIndexerMain json cfg netM
    _ -> return ()
  -- A database of an earlier version is refused, untouched, and the
  -- refusal names its file. Its version is read without a connection
  -- that writes, which would change the journal mode of its file.
  --
  -- The database is then opened to write, under the lock of the
  -- commands: its tables are made, or migrated, and its file is put in
  -- WAL mode. A command that only reads skips that when the file needs
  -- none of it, so that it takes no lock and answers beside a command
  -- that holds the database. On a file that is not ready it waits for
  -- the lock as any command, and is refused when the database stays held.
  let database = databaseFile cfg
  opened <- tryDatabase . runExceptT $ do
    state <- ExceptT (checkDatabaseFile database)
    unless (onlyReads cmd && state == ReadyToRead) $
      ExceptT (runDB cfg (migrateDB (migrationHooks json cfg) database))
  case opened of
    -- The journal hw keeps for ledger is written now when the
    -- configuration asks for one and the file is not there: the key
    -- was set by hand or in the setup, or the file was deleted. It is
    -- also written now when the accounts of the tags changed in the
    -- configuration file since it was written. Every command passes
    -- here, a listing too, which leaves the journal alone while another
    -- command holds the database.
    Right checked -> either (refuseWith json) return checked >> journalBeforeCommand cfg cmd
    -- A database SQLite cannot read stops every command but those that
    -- bring a backup back, and show of a database file, which says what a
    -- backup holds. They run without it. Any other failure of SQLite
    -- stops the command, with a sentence that says what to do.
    Left failure -> do
      runs <- case failure of
        DatabaseDamaged _ -> runsOnDamagedDatabase cmd
        _ -> return False
      unless runs $ refuseWith json =<< databaseFailureExplained cfg failure
  -- A listing goes to the screen, unless --json or --csv asks for it
  -- whole: then it is an answer as any other. On the screen, a listing
  -- that asks for no order takes that of the configuration.
  case commandListing cfg (configListingOrder cfg) cmd of
    Just listing
      | not json,
        Nothing <- csvFileOf cmd -> do
          pager <- pagerCommand stdout noPager
          naming <- listingWalletNaming cfg
          tagsWide <- listingTagWidths cfg
          -- The tags the listing keeps the rows of, which its first line
          -- names. A word that is no tag is refused, as any answer is.
          kept <- keptTagsOfListing cfg cmd
          case kept of
            Left refusal -> answer (ResponseError refusal)
            Right keptM -> do
              let firstStep = if namesFirstStep cmd then firstStepDoc else const Nothing
              failure <- printListing cfg pager choice view naming tagsWide (wrapsLines view) keptM firstStep listing
              forM_ failure $ \refusal -> answer (ResponseError refusal)
    _ -> answer =<< commandResponse cfg choice cmd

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
        copy <- either (refuseWith json . failureSaying) return =<< backupDatabase database (migrationBackupDirectory database) version stamp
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

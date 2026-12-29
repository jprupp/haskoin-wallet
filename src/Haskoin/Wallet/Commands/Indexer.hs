{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The commands of the indexer that hw runs on this computer, in place of
-- a server: startindexer, stopindexer, indexerstatus, resyncindexer and
-- deleteindexer. runindexer, which runs it, is in
-- "Haskoin.Wallet.Indexer.Run": it runs for days, and holds no database.
--
-- The indexer is haskoin-indexer in its wallet mode, which hw calls as a
-- library ("Haskoin.Indexer.Embedded"), so that its user installs hw
-- alone. The library asks no question: each question of the program
-- haskoin-indexer is asked here, in the words of hw, and its answer is a
-- call or a field of the settings. startindexer asks one question, which
-- says everything the set-up costs, the download of the node too, and
-- --yes answers it for a script.
--
-- systemd runs the indexer, as a service of the user: hw runs for one
-- command and ends ("Haskoin.Wallet.Indexer.Systemd"). On a computer
-- without it, startindexer sets the index up, and gives the command line
-- that the user runs in their own way. A shell that does not reach the
-- systemd of the user, while the unit of the indexer is there, is refused
-- by the commands that change the service (@reachableManager@): what they
-- would do by hand there would miss the service.
--
-- The library holds the locks of the folders of an index while a run
-- uses them. So a new first sync is a request that the library keeps in
-- the index ('requestNewSync'), and deleteindexer deletes through the
-- library ('deleteWalletIndex'), which holds those locks while it
-- deletes: a runindexer that starts then is refused, and one that runs
-- refuses the deletion.
--
-- These commands change nothing in the configuration. The key host-NET
-- says which server hw asks about the network, and the word local there
-- names the indexer ("Haskoin.Wallet.Config"). A user may keep asking a
-- server while the first sync of the indexer runs, for hours or days, and
-- move to the indexer once it ends.
module Haskoin.Wallet.Commands.Indexer
  ( cmdStartIndexer,
    startIndexerAccounts,
    cmdStopIndexer,
    cmdIndexerStatus,
    cmdResyncIndexer,
    cmdDeleteIndexer,
    indexerNetwork,
    indexerSettings,
    failureSentence,
    noNodeSentence,
    lineOnStderr,
  )
where

import Control.Monad (filterM, forM, unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Haskoin (Network)
import Haskoin.Indexer.Embedded hiding (Failure)
import qualified Haskoin.Indexer.Embedded as Indexer (Failure)
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Cli.Prompt (ScriptAnswer (..), Terminal (..), askYes, terminal)
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Commands.Run (runResponse)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database (runDB)
import Haskoin.Wallet.Database.CommandLock (LockWait (..), NotHeld (..), holdingCommandLock, lockUnusable)
import Haskoin.Wallet.Database.Failure (Busy (..), catchDatabaseFailure, databaseFailureExplained)
import Haskoin.Wallet.Database.Portfolio (noWallets)
import Haskoin.Wallet.Failure (Failure, Reason (Declined), failBecause, failWith, failureSaying, orFail)
import Haskoin.Wallet.FileIO (privateDirectory)
import Haskoin.Wallet.Indexer.Accounts (networkDescriptors, writeDatabaseAccounts)
import Haskoin.Wallet.Indexer.Address (indexerAddress, indexerNetworks, indexerPort, runsIndexer)
import Haskoin.Wallet.Indexer.Answer
import Haskoin.Wallet.Indexer.Files hiding (newSyncAdvice)
import qualified Haskoin.Wallet.Indexer.Files as Files
import Haskoin.Wallet.Indexer.Health (refusedAddresses, syncShown)
import Haskoin.Wallet.Indexer.Systemd
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, NetworkRecord)
import Haskoin.Wallet.Store (healthIn)
import Haskoin.Wallet.Util (liftEitherIO)
import System.Directory (doesDirectoryExist, doesFileExist, getFileSize, listDirectory, pathIsSymbolicLink)
import System.FilePath ((</>))
import System.IO (hFlush, hIsTerminalDevice, hPutStr, hPutStrLn, stderr)
import Prelude hiding (log)

{- startindexer -}

-- | Set up the indexer of a network when it is not, write the accounts
-- it follows, and start it: as a service of systemd, or by the hand of
-- the user, who gets the command line. Its question comes after every
-- refusal, and before anything is written or downloaded.
--
-- An index set up already needs no question, unless its node program is
-- gone: the program found on the PATH may have moved, or the folder of
-- the programs been emptied. startindexer then downloads one, after its
-- own question, as runindexer says it does, and keeps the index.
--
-- The command takes the lock of the commands two times, each for a
-- moment, and holds it over no question and no download: a set-up may
-- wait on its user, and download for minutes, while other commands of
-- hw run.
--
-- The first hold is that of "Haskoin.Wallet.Main", which opens the
-- database there, and reads the accounts in the same hold
-- ('startIndexerAccounts'): what is given last is that reading, or the
-- failure of SQLite on it, which is answered here, after the refusals
-- that need no account. This code takes no lock for it. A second hold
-- for the read was turned down. It acted on the configuration of the
-- first one, so a network that setconfig hid between the two was set up
-- all the same. And a second wait that timed out answered databasebusy,
-- which says that the command did nothing, after the first hold had
-- made the database.
--
-- One of the other commands may add a portfolio while startindexer is
-- at its question, and write the file of the accounts itself when the
-- index is there ('Haskoin.Wallet.Indexer.Accounts.writeNewAccounts').
-- So the file is never written from the accounts read at the start,
-- which would take that portfolio out of it again: the accounts are
-- read a second time right before the write, in the second hold of the
-- lock, with the write (@writeAccountsNow@).
--
-- The configuration is not read again for that last hold, nor after the
-- question. A network that setconfig hides while startindexer waits on
-- its user ends as one hidden after startindexer: with an index, which
-- setconfig never removes.
--
-- The first reading still serves: it refuses a database without a
-- wallet and an account that the indexer does not take before the
-- question, and a new index is set up with it. An account added since
-- is not in that index, and needs not be: the start that follows reads
-- the file, and adds each account of it that the index does not follow.
-- No block was read by then, so the index answers such an account
-- whole, as it does the accounts of the set-up. It is the way a
-- portfolio added after the set-up reaches the index too.
cmdStartIndexer :: Config -> Maybe AnyNetwork -> Bool -> Either Failure [Text] -> IO Response
cmdStartIndexer cfg netM yes accountsRead =
  runResponse $ do
    AnyNetwork net <- indexerNetwork cfg netM
    manager <- reachableManager net
    descriptors <- liftEither accountsRead
    when (null descriptors) $ failWith noWallets
    accounts <- orFail (first (accountsRefusal net) (mapM (parseDescriptor net) descriptors))
    hw <- liftIO hwPath
    when manager $ mapM_ failWith (serviceRefusal hw)
    let folders = indexerFolders cfg net
    setUp <-
      liftIO (indexState folders.index) >>= \case
        NotSetUp -> do
          program <- prepareSetUp cfg net yes manager
          liftIO (privateDirectory folders.index)
          -- The lines of the set-up say again what the question of hw has
          -- just said, and that the first sync starts, which only the
          -- runner below does
          withExceptT (failureSaying . failureSentence net) . ExceptT $ setUpWalletIndex (indexerSettings cfg net program.path (\_ -> return ())) accounts
          return True
        WalletIndex _ -> False <$ nodeOfIndex cfg net yes
        other -> failWith (unusableIndex cfg net other)
    added <- writeAccountsNow cfg net
    runner <- startRunner net manager hw (not setUp && not (null added))
    return (ResponseIndexer (IndexerStarted (AnyNetwork net) setUp runner (hostOf cfg net)))

-- | The accounts that startindexer starts from: the descriptor of every
-- account of the database on the network of the command, read in a
-- transaction of its own. The caller holds the lock of the commands,
-- and opened the database in the same hold ("Haskoin.Wallet.Main"):
-- what startindexer does before its question is then one wait for the
-- lock, under one reading of the configuration, which is the one given.
--
-- The network is that of the command as the configuration given has it,
-- which 'cmdStartIndexer' works out the same way. One that runs no
-- indexer is read all the same, and refused there, with the other
-- refusals of the command. A failure of SQLite on the read is for
-- 'cmdStartIndexer' too, which answers it in its turn, as a failure of
-- the command: the caller hands it over with the accounts.
startIndexerAccounts :: Config -> Maybe AnyNetwork -> IO (Either Failure [Text])
startIndexerAccounts cfg netM =
  catchDatabaseFailure BusyUnderLock cfg (runDB cfg (networkDescriptors (commandNetwork cfg netM)))

-- | Write the file of the accounts of a network as the database holds
-- them now, in one hold of the lock of the commands: the accounts that
-- the file did not hold before. The read and the write share the hold,
-- so that no other command adds an account between them
-- ('writeDatabaseAccounts'). The hold is short, and comes after the
-- question and the download, which ran without the lock.
--
-- Without the lock, the accounts are not written, and the failure says
-- what stays done (@accountsNotWritten@): startindexer may have set an
-- index up and downloaded a node by now.
writeAccountsNow :: (NetworkRecord net) => Config -> net -> ExceptT Failure IO [Text]
writeAccountsNow cfg net =
  ExceptT $ either (Left . accountsNotWritten database) id <$> holdingCommandLock WaitForCommands database write
  where
    database = realDatabaseFile cfg
    write =
      writeDatabaseAccounts cfg net >>= \case
        Left failure -> Left <$> databaseFailureExplained BusyUnderLock cfg failure
        Right written -> return (first failureSaying written)

-- | The failure of startindexer when it does not get the lock of the
-- commands of the database file given for its last step, the write of
-- the accounts that the indexer follows. It has no reason, whatever kept
-- the lock from startindexer, and says what to run. The reason
-- databasebusy tells a program that the command did nothing
-- ('Haskoin.Wallet.Database.CommandLock.notHeldFailure'), and so do the
-- words \"the command did not run\" of a lock file that cannot be opened:
-- neither is true here. The question was answered, and an index may be
-- set up and a node downloaded. The next startindexer finds them, and
-- goes on to this write.
--
-- A lock that another command holds, and a lock file that the system
-- does not open, with its reason, end the same way: with what was not
-- done, what stays done, and when to run startindexer again.
accountsNotWritten :: FilePath -> NotHeld -> Failure
accountsNotWritten database notHeld = failureSaying $ case notHeld of
  HeldByCommand -> "Another hw command holds the wallet, so " <> notWritten <> "when the other command has finished"
  LockUnusable reason -> lockUnusable database reason <> notWritten <> "once the lock file can be opened"
  where
    notWritten = "the accounts that the indexer follows were not written. What startindexer did before that stays done: run it again "

-- | The program of the node that a set-up runs, found or downloaded,
-- after the question of the set-up: the room it needs, the node it runs,
-- and how it runs, as a service when the systemd of the user is there
prepareSetUp :: Config -> Network n -> Bool -> Bool -> ExceptT Failure IO NodeProgram
prepareSetUp cfg net yes manager = do
  let folders = indexerFolders cfg net
  -- Before the indexer looks for its node, which makes the folder of the
  -- programs, and those above it, with the mode the umask gives
  liftIO (makeShared cfg)
  withExceptT (failureSaying . failureSentence net) (ExceptT (checkRoom net folders))
  found <- liftIO (findNode folders net)
  confirm yes (setUpNotice cfg net found manager) ("Set up the indexer of " <> net.name <> "?") "Nothing was set up"
  maybe (downloadedNode folders net) return found

-- | The node program of an index set up already: the one found, or else
-- one downloaded after a question, which says that the index stays
nodeOfIndex :: Config -> Network n -> Bool -> ExceptT Failure IO NodeProgram
nodeOfIndex cfg net yes = do
  let folders = indexerFolders cfg net
  liftIO (makeShared cfg)
  found <- liftIO (findNode folders net)
  when (isNothing found) $
    confirm
      yes
      [ noNodeSentence folders net,
        downloadSentence folders net,
        "The index in " <> folders.index <> " stays as it is."
      ]
      ("Download " <> nodeName net <> " for the indexer of " <> net.name <> "?")
      "Nothing was downloaded"
  maybe (downloadedNode folders net) return found

-- | Download the node program of a network, with its progress on the
-- terminal
downloadedNode :: Folders -> Network n -> ExceptT Failure IO NodeProgram
downloadedNode folders net = do
  downloaded <- liftIO (downloadNode folders net =<< progressOn (nodeName net))
  withExceptT (failureSaying . failureSentence net) (ExceptT (return downloaded))

-- | That no node program of a network is there to run
noNodeSentence :: (NetworkRecord net) => Folders -> net -> String
noNodeSentence folders net = "No bitcoind of " <> net.name <> " is on the PATH or in " <> folders.programs <> "."

-- | What hw does when no node program is there
downloadSentence :: (NetworkRecord net) => Folders -> net -> String
downloadSentence folders net = "hw downloads " <> nodeName net <> " from its publisher into " <> folders.programs <> ", and checks it."

-- | What startindexer says before its question
setUpNotice :: Config -> Network n -> Maybe NodeProgram -> Bool -> [String]
setUpNotice cfg net found manager =
  [ "hw sets up an indexer of " <> net.name <> " in " <> folders.index <> ": an index of the accounts of your wallets, and a node of " <> nodeName net <> " that hw runs. No other server then sees your addresses.",
    chainSentence,
    "An account with transactions that you add after the first sync needs a new first sync, which hw resyncindexer starts. An account with no transaction yet can be added at any time.",
    case found of
      Nothing -> downloadSentence folders net
      Just program -> "The node is " <> program.path <> maybe "" (\version -> ", version " <> cs version) program.version <> ".",
    if manager
      then "The indexer then runs in the background, as a service of systemd, which starts it at each login."
      else "This computer has no systemd of the user, so you run the indexer yourself, with hw runindexer."
  ]
  where
    folders = indexerFolders cfg net
    room = roomNeeded net
    -- A chain of regtest is made on this computer, and is small
    chainSentence
      | room.node == 0 = "Its node makes a chain of " <> net.name <> " of its own, on this computer."
      | otherwise = "The node downloads the whole chain of " <> net.name <> " first, which takes hours, or days on a slow computer or line. It needs " <> gigabytes room.node <> " on the drive, and the index " <> gigabytes room.index <> "."

-- | The node of the network, for the user
nodeName :: (NetworkRecord net) => net -> String
nodeName net
  | isJust net.cashAddrPrefix = "Bitcoin Cash Node"
  | otherwise = "Bitcoin Core"

-- | The progress of a download on the terminal, in megabytes, on one line
-- that each piece writes again. Nothing where stderr is no terminal.
progressOn :: String -> IO (Progress -> IO ())
progressOn program = do
  shown <- hIsTerminalDevice stderr
  return $ \progress -> when shown $ do
    hPutStr stderr ("\rDownloading " <> program <> ": " <> inMegabytes progress.received <> " of " <> inMegabytes progress.size <> " MB")
    when (progress.received >= progress.size) (hPutStrLn stderr "")
    hFlush stderr
  where
    inMegabytes bytes = show (bytes `div` 1000000)

-- | Start the indexer of a network once it is set up, given whether the
-- systemd of the user is there and the path of hw: its service, which is
-- restarted when asked, so that it reads the accounts again; or the
-- command line the user runs, on a computer without systemd of the user
startRunner :: (NetworkRecord net) => net -> Bool -> FilePath -> Bool -> ExceptT Failure IO Runner
startRunner net manager hw restart =
  if not manager
    then return (ByHand (Text.pack <$> hw : runIndexerArguments net))
    else do
      state <- liftIO (serviceState net)
      -- A service that hit its limit of starts refuses even this one
      when (state == ServiceFailed) $ liftEitherIO (resetFailed net)
      liftEitherIO (installService hw net)
      when (restart && state == ServiceIs "active") $ liftEitherIO (restartService False net)
      return AsService

{- stopindexer -}

-- | Stop the service of the indexer of a network, which waits until its
-- node stopped, and keep it from starting at the next login
cmdStopIndexer :: Config -> Maybe AnyNetwork -> IO Response
cmdStopIndexer cfg netM =
  runResponse $ do
    AnyNetwork net <- indexerNetwork cfg netM
    hasService net
    liftIO $ hPutStrLn stderr ("The indexer of " <> net.name <> " stops its node first, which can take minutes.")
    liftEitherIO (stopService net)
    return (ResponseIndexer (IndexerStopped (AnyNetwork net)))

-- | Refuse a network whose indexer no service of systemd runs
hasService :: (NetworkRecord net) => net -> ExceptT Failure IO ()
hasService net = do
  manager <- reachableManager net
  unless manager $
    failWith ("This computer has no systemd of the user, so hw runs no service of the indexer. Stop the hw runindexer --network " <> net.name <> " that you started, with Ctrl-C or kill.")
  state <- liftIO (serviceState net)
  when (state == NoService) $
    failWith ("hw runs no service of the indexer of " <> net.name <> ". To start one:\n  hw startindexer --network " <> net.name)

{- indexerstatus -}

-- | The state of the indexer of a network, or of each network that has
-- one, among those hw shows
cmdIndexerStatus :: Config -> Maybe AnyNetwork -> IO Response
cmdIndexerStatus cfg netM =
  runResponse $ do
    nets <- case netM of
      Just _ -> (: []) <$> indexerNetwork cfg netM
      Nothing -> liftIO (filterM hasIndexer (onShownNetworks cfg id indexerNetworks))
    ResponseIndexer . IndexerStatuses <$> liftIO (mapM (\(AnyNetwork net) -> statusOf cfg net) nets)
  where
    hasIndexer net = do
      folder <- doesDirectoryExist (indexerFolders cfg net).index
      unit <- doesFileExist =<< unitFile net
      return (folder || unit)

-- | What the indexer of a network is: its index, its service, what its
-- health check says, and whether hw asks it
statusOf :: (HwNetwork n) => Config -> Network n -> IO IndexerStatus
statusOf cfg net = do
  let folder = (indexerFolders cfg net).index
  shownIndex <-
    indexState folder >>= \case
      NotSetUp -> return IndexMissing
      WalletIndex _ -> return IndexReady
      other -> return (IndexUnusable (cs (unusableIndex cfg net other)))
  manager <- hasUserManager
  unit <- doesFileExist =<< unitFile net
  shownService <-
    if not manager
      then return (if unit then UnitUnreached else NoManager)
      else
        serviceState net >>= \case
          NoService -> return NoUnit
          ServiceIs word -> return (UnitIs word)
          ServiceFailed -> UnitFailed <$> lastLines 5 net
  report <- maybe (return (Left "no address")) (healthIn net) (indexerAddress net)
  return
    IndexerStatus
      { network = AnyNetwork net,
        folder = folder,
        index = shownIndex,
        service = shownService,
        asked = hostOf cfg net,
        health = either (Left . cs) (Right . failingTexts) report,
        sync = either (const Nothing) syncShown report,
        refused = either (const 0) refusedAddresses report
      }
  where
    -- A check that is degraded is one to look at too, as one that fails
    failingTexts :: Store.Health -> [Text]
    failingTexts health = [check.text | check <- health.checks, check.status /= Store.Passing]

{- resyncindexer -}

-- | Have the indexer of a network read the whole chain again at its next
-- start, after a question that says what it costs, and start it again.
-- The request stays in the index until a start begins the new first sync:
-- a start that fails before, as one refused while another run holds the
-- index, keeps it for the next.
cmdResyncIndexer :: Config -> Maybe AnyNetwork -> Bool -> IO Response
cmdResyncIndexer cfg netM yes =
  runResponse $ do
    AnyNetwork net <- indexerNetwork cfg netM
    manager <- reachableManager net
    let folders = indexerFolders cfg net
    liftIO (indexState folders.index) >>= \case
      WalletIndex _ -> return ()
      NotSetUp -> failWith (noIndexer net)
      other -> failWith (unusableIndex cfg net other)
    confirm
      yes
      [ "A new first sync reads the whole chain of " <> net.name <> " again: the node of the indexer deletes its blocks and downloads them again, which takes as long as the first sync.",
        "Until it ends, the indexer answers nothing about your addresses, so hw cannot sync " <> net.name <> " with it."
      ]
      ("Start a new first sync of the indexer of " <> net.name <> "?")
      "Nothing was changed"
    withExceptT (failureSaying . failureSentence net) (ExceptT (requestNewSync folders))
    state <- liftIO (if manager then serviceState net else return NoService)
    runner <-
      if state == NoService
        then (\hw -> ByHand (Text.pack <$> hw : runIndexerArguments net)) <$> liftIO hwPath
        else do
          liftIO $ hPutStrLn stderr ("The indexer of " <> net.name <> " stops its node first, which can take minutes.")
          AsService <$ liftEitherIO (restartService True net)
    return (ResponseIndexer (IndexerResync (AnyNetwork net) runner))

{- deleteindexer -}

-- | Delete the indexer of a network: its service, its index and the
-- blocks of its node, after a question that says how much goes. The
-- programs of the nodes stay, for the indexers of the other networks.
--
-- The library deletes, under the locks that a run takes
-- ('deleteWalletIndex'): a runindexer that the user started holds them,
-- in its start and its stop too, when nothing answers at its port, and
-- refuses the deletion. Its service, if any, stops first. The unit goes
-- last, once the folders are gone: a deletion refused or stopped half
-- way leaves the unit, and the command, run again, finishes it.
cmdDeleteIndexer :: Config -> Maybe AnyNetwork -> Bool -> IO Response
cmdDeleteIndexer cfg netM yes =
  runResponse $ do
    AnyNetwork net <- indexerNetwork cfg netM
    let folders = indexerFolders cfg net
        folder = folders.index
    there <- liftIO (doesDirectoryExist folder)
    unit <- liftIO (doesFileExist =<< unitFile net)
    unless (there || unit) $ failWith (noIndexer net)
    _ <- reachableManager net
    -- The library does not delete a whole index, which hw never makes
    liftIO (indexState folder) >>= \case
      WholeIndex -> failWith (unusableIndex cfg net WholeIndex)
      _ -> return ()
    -- A service that runs holds the locks, and stops after the question.
    -- Any other holder is a run that the user started.
    service <- liftIO (if unit then serviceState net else return NoService)
    unless (mayRun service) $
      liftIO (indexInUse folders) >>= mapM_ (failWith . deletionRefusal net)
    bytes <- liftIO (if there then folderBytes folder else return 0)
    confirm
      yes
      [ "deleteindexer deletes " <> folder <> ": the index of your accounts, and the blocks of its node, " <> megabytes bytes <> ".",
        if (roomNeeded net).node == 0
          then "The chain of its node goes with it."
          else "A new indexer of " <> net.name <> " downloads the whole chain again.",
        "The programs of the nodes in " <> folders.programs <> " stay."
      ]
      ("Delete the indexer of " <> net.name <> "?")
      "Nothing was deleted"
    when unit $ do
      liftIO $ hPutStrLn stderr ("The indexer of " <> net.name <> " stops its node first, which can take minutes.")
      liftEitherIO (stopService net)
    withExceptT (failureSaying . deletionRefusal net) (ExceptT (deleteWalletIndex folders lineOnStderr))
    when unit $ liftEitherIO (removeUnit net)
    return (ResponseIndexer (IndexerDeleted (AnyNetwork net) folder bytes (networkServer cfg net == Just LocalIndexer)))
  where
    mayRun = \case
      ServiceIs word -> word /= "inactive"
      _ -> False

-- | Why the indexer of a network is not deleted: a run that the user
-- started holds it, or what the library says
deletionRefusal :: Network n -> Indexer.Failure -> String
deletionRefusal net = \case
  FolderLocked _ _ HeldElsewhere ->
    "The indexer of " <> net.name <> " runs. Stop the hw runindexer --network " <> net.name <> " that you started, with Ctrl-C or kill, then delete it."
  failure -> failureSentence net failure

-- | The bytes of the files of a folder and of the folders in it. A link
-- counts as itself, never as what it leads to.
folderBytes :: FilePath -> IO Integer
folderBytes folder = do
  names <- listDirectory folder
  sizes <- forM names $ \name -> do
    let path = folder </> name
    link <- pathIsSymbolicLink path
    directory <- doesDirectoryExist path
    if link then return 0 else if directory then folderBytes path else getFileSize path
  return (sum sizes)

{- What the commands share -}

-- | The network of a command of the indexer: the one --network names, or
-- the default network, refused when the indexer does not run on it
indexerNetwork :: (Monad m) => Config -> Maybe AnyNetwork -> ExceptT Failure m AnyNetwork
indexerNetwork cfg netM = do
  let net = commandNetwork cfg netM
  unless (runsIndexer net) $
    failWith ("The indexer of hw does not run on " <> net.name <> ". It runs on " <> networksText indexerNetworks <> ".")
  return net

-- | Whether the systemd of the user runs the indexer here, after the
-- refusal of a network whose unit is there while this shell does not
-- reach that systemd, as a shell of sudo or su does not: a command that
-- changes the service would then miss it, and go on by hand beside it.
reachableManager :: (NetworkRecord net) => net -> ExceptT Failure IO Bool
reachableManager net = do
  manager <- liftIO hasUserManager
  unit <- liftIO (doesFileExist =<< unitFile net)
  when (unit && not manager) $
    failWith ("The indexer of " <> net.name <> " is a service of the systemd of the user, which this shell cannot reach, as a shell of sudo or su cannot. Run the command again in your own login session.")
  return manager

-- | Write a line of the indexer on stderr at once: the journal of systemd
-- keeps each as it comes, and a person sees why the command waits
lineOnStderr :: Text -> IO ()
lineOnStderr line = Text.IO.hPutStrLn stderr line >> hFlush stderr

-- | The settings of the indexer of a network, given its node and where its
-- lines go: its folders, its port, and the command that starts a new first
-- sync, in its sentences
indexerSettings :: Config -> Network n -> FilePath -> (Text -> IO ()) -> Settings n
indexerSettings cfg net program logLine =
  Settings
    { network = net,
      folders = indexerFolders cfg net,
      port = fromMaybe 0 (indexerPort net),
      nodeProgram = program,
      log = logLine,
      newSyncAdvice = Files.newSyncAdvice net
    }

-- | A failure of the indexer in the words of hw where hw has words of its
-- own, else in those of the indexer
failureSentence :: Network n -> Indexer.Failure -> String
failureSentence net = \case
  CannotServe host port True _ ->
    "Another program takes the port " <> show port <> " of " <> host <> ", which the indexer of " <> net.name <> " answers at. Stop it, then start the indexer again."
  -- A folder that cannot be locked is no other indexer: the library says
  -- why
  FolderLocked _ folder HeldElsewhere ->
    "Another indexer of " <> net.name <> " runs on " <> folder <> " already."
  -- The indexer of the network as one, with its node and its index, as
  -- the notice of the set-up names them
  TooLittleRoom short ->
    "The drive of " <> short.folder <> " has " <> gigabytes short.free <> " free, and the indexer of " <> net.name <> " needs " <> gigabytes short.needed <> " there" <> forWhat short.for <> ". Free some room on that drive."
  -- The library says to keep a copy of the descriptors of the index and
  -- to delete its folder. hw keeps the accounts itself, and has a command
  -- for each step.
  IndexDamaged _ ->
    "The index of the indexer of " <> net.name <> " is damaged, or an earlier version of hw made it, and it must be built again. Delete it, then start the indexer again:\n  hw deleteindexer --network " <> net.name <> "\n  hw startindexer --network " <> net.name
  failure -> cs (describeFailure failure)
  where
    room = roomNeeded net
    forWhat = \case
      NodeAndIndex -> ": " <> gigabytes room.node <> " for its node, and " <> gigabytes room.index <> " for its index"
      NodeOnly -> " for its node"
      IndexOnly -> " for its index"

-- | The refusal of an account that the indexer does not take, which
-- means hw wrote a descriptor that the indexer does not read
accountsRefusal :: (NetworkRecord net) => net -> Text -> String
accountsRefusal net why = "The indexer of " <> net.name <> " refuses an account of the wallet: " <> cs why

-- | The refusal of a network that has no indexer of hw
noIndexer :: (NetworkRecord net) => net -> String
noIndexer net = "hw has no indexer of " <> net.name <> ". To set one up:\n  hw startindexer --network " <> net.name

-- | The refusal of a folder that holds an index hw cannot run
unusableIndex :: (NetworkRecord net) => Config -> net -> IndexState -> String
unusableIndex cfg net = \case
  WholeIndex -> folder <> " holds a whole index of haskoin-indexer, which hw does not run. Move it away, and hw startindexer sets up the indexer of hw there."
  OtherFormat version -> "The index in " <> folder <> " is of the format version " <> cs version <> ", which this hw does not read. " <> anew
  Damaged why -> "The index in " <> folder <> " cannot be read: " <> cs why <> ". " <> anew
  _ -> "The index in " <> folder <> " cannot be used. " <> anew
  where
    folder = (indexerFolders cfg net).index
    anew = "hw deleteindexer --network " <> net.name <> " deletes it, then hw startindexer sets up a new one, which reads the chain again."

-- | Make the folder of the indexers and that of the programs of the
-- nodes, which the owner alone can enter. The folder of each network is
-- in the first, and holds the public keys of its accounts: no other user
-- of the computer may list it.
makeShared :: Config -> IO ()
makeShared cfg = do
  privateDirectory (configDataDirectory cfg)
  privateDirectory (indexerRoot cfg)
  privateDirectory (programsFolder cfg)

-- | Ask whether to go on, after a notice with a sentence a line, unless
-- --yes answered it: a no stops the command, with the last text
confirm :: Bool -> [String] -> String -> String -> ExceptT Failure IO ()
confirm yes notice asked refused =
  unless yes $ do
    liftIO $ mapM_ (tell terminal) notice
    agreed <- askYes terminal (ScriptOption "--yes") asked
    unless agreed $ failBecause Declined refused

{-# LANGUAGE OverloadedStrings #-}

-- | One command at a time, as a user and a program that runs hw meet it:
-- the commands that only read the database answer while another command
-- holds it, with the wallet as it was before that command, and the
-- commands that may change it wait for the lock of the commands, which
-- a command keeps for all its work. The lock itself, and the connection
-- that only reads, are tested in "Haskoin.Wallet.DatabaseLockSpec".
module Haskoin.Wallet.Workflow.DatabaseLockSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Database.Persist as P
import Haskoin (btc)
import Haskoin.Wallet.Database (DBPendingTx, DBTxInfo, runDBRead)
import Haskoin.Wallet.Database.CommandLock (LockWait (..), holdingCommandLock)
import Haskoin.Wallet.Database.Portfolio (getWallets, setWalletDescription)
import Haskoin.Wallet.Failure (FailureKind (..), Reason (DatabaseBusy))
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (copyFile, createDirectory, createFileLink, doesFileExist, doesPathExist, listDirectory, removeFile, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.Signals (Signal, sigINT, sigKILL, sigTERM, signalProcess)
import Test.Hspec
import qualified Toml
import UnliftIO.Async (async, wait, withAsync)

spec :: Spec
spec = do
  readingSpec
  changingSpec
  lockFileSpec
  waitingSpec
  sendingSpec
  otherProgramSpec
  journalModeSpec
  syncSpec

-- | The command lines of the commands that only read the database, in a
-- home that 'homeToRead' made: each on the screen and with --json, which
-- take other ways through hw, a listing that a tag narrows, whose tag is
-- looked up before its rows, and show of the address that was handed out:
-- by no word, by its path and by itself
readingLines :: [[String]]
readingLines =
  concat [[[command], [command, "--json"]] | command <- ["portfolios", "balances", "txs", "activity", "pendingtxs", "coins", "addresses", "contacts", "tags", "showconfig"]]
    <> [["addresses", "--tag", "rent"], ["show"], ["show", "bip44/0/0"], ["show", "bip44/0/0", "--json"], ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]]

{- The commands that only read -}

readingSpec :: Spec
readingSpec = do
  describe "A command that only reads the database, while another command holds it" $ do
    -- The other command gives the wallet the description family, as
    -- label wallet does, and has not committed it
    let whileWalletDescribed home = whileHeld (databaseOf home) (mapM_ (\(walletId, _) -> setWalletDescription walletId "family") =<< getWallets)
        walletDescriptionsIn home = walletDescriptionsOf <$> hwJson home ["portfolios"] []

    it "shows the wallet as it was before the other command" $
      withHome $ \home -> do
        newTestPortfolio home
        whileWalletDescribed home (walletDescriptionsIn home) `shouldReturn` Right [(mainPortfolioRef, "")]

    it "shows what the other command wrote once that command is done" $
      withHome $ \home -> do
        newTestPortfolio home
        whileWalletDescribed home (return ())
        walletDescriptionsIn home `shouldReturn` Right [(mainPortfolioRef, "family")]

    -- A command that waits for the database waits three seconds for it,
    -- and the other command holds the database until the listing has
    -- ended. On the screen, a listing reads the database several times,
    -- each in a transaction of its own.
    it "answers in less than the three seconds a command waits for the database" $
      withHome $ \home -> do
        homeToRead home
        (run, seconds) <- whileHeld (databaseOf home) (return ()) (secondsOf (hw home ["addresses"] []))
        (runExit run, seconds < 3) `shouldBe` (ExitSuccess, True)

    forM_ readingLines $ \args ->
      it ("answers hw " <> unwords args <> " as it does when no command holds the database, without a word on its error output") $
        withHome $ \home -> do
          homeToRead home
          free <- hw home args []
          held <- whileHeld (databaseOf home) (return ()) (hw home args [])
          (runExit held, runErr held, runOut held) `shouldBe` (ExitSuccess, "", runOut free)

    -- The chain pays 50000 satoshis to the first receiving address
    it "shows a transaction of the wallet, with the 50000 satoshis it pays the portfolio" $
      withChain paidChain $ \home _ -> do
        synced home
        held <- whileHeld (databaseOf home) (return ()) (hwJson home ["show", txidArg payment] [])
        heldTxsOf held `shouldBe` Right [(mainPlace, 50000)]

    it "shows a coin of the wallet as it does when no command holds the database" $
      withChain paidChain $ \home _ -> do
        synced home
        let args = ["show", txidArg payment <> ":0"]
        free <- hw home args []
        held <- whileHeld (databaseOf home) (return ()) (hw home args [])
        (runExit held, runErr held, runOut held) `shouldBe` (ExitSuccess, "", runOut free)

    it "writes the CSV file of a listing" $
      withHome $ \home -> do
        homeToRead home
        let file = home </> "addresses.csv"
        run <- whileHeld (databaseOf home) (return ()) (hw home ["addresses", "--csv", file] [])
        written <- doesFileExist file
        (runExit run, runErr run, written) `shouldBe` (ExitSuccess, "", True)

  describe "A command that only reads the database" $ do
    -- SQLite keeps two files beside a database that is open, and removes
    -- them as the last command closes it
    forM_ readingLines $ \args ->
      it ("leaves the database file byte for byte as it was after hw " <> unwords args <> ", and no file beside it") $
        withHome $ \home -> do
          homeToRead home
          stored <- BS.readFile (databaseOf home)
          files <- sort <$> listDirectory (home </> ".hw")
          _ <- hw home args []
          BS.readFile (databaseOf home) `shouldReturn` stored
          (sort <$> listDirectory (home </> ".hw")) `shouldReturn` files

    it "creates the database of a home that has none, and answers" $
      withHome $ \home -> do
        missing <- not <$> doesFileExist (databaseOf home)
        listed <- portfolioRefsOf <$> hwJson home ["portfolios"] []
        created <- doesFileExist (databaseOf home)
        (missing, listed, created) `shouldBe` (True, Right [], True)

    -- The journal is on when the listing reads its settings. The
    -- listing then stops at its first warning, for as long as the test
    -- wants: the configuration file has 20000 keys that hw does not
    -- know, and the warning that names them does not fit in the pipe of
    -- the error output, which the test does not read yet (20000 keys of
    -- 15 bytes each, with their commas = 300000 bytes, and a pipe holds
    -- 65536). setconfig --no-journal runs meanwhile, and removes the
    -- journal. The test then reads the pipe, and the listing goes on.
    it "writes no journal that setconfig --no-journal removed after the command read its settings" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["setconfig", "--journal"] []
        appendFile (configOf home) (concat ["unknown-" <> show key <> " = 0\n" | key <- [10000 .. 29999 :: Int]])
        (code, _) <- hwPiped home ["portfolios", "--json"] $ \listing -> do
          -- The first line of the warning: the settings are read
          _ <- nextErrorLine listing
          _ <- answer home ["setconfig", "--no-journal"] []
          let readToEnd = nextErrorLine listing >>= mapM_ (const readToEnd)
          readToEnd
          pipedEnd listing
        (,) code <$> doesFileExist (home </> ".hw" </> "portfolios.ledger") `shouldReturn` (ExitSuccess, False)

    -- The first command of a home makes the tables, under the lock of
    -- the commands: it waits for that lock as any command
    it "waits for the database of a home whose database has no tables yet, and says so when the database stays held" $
      withHome $ \home -> do
        run <- whileHeld (databaseOf home) (return ()) (hw home ["portfolios"] [])
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

{- The commands that may change the database -}

changingSpec :: Spec
changingSpec =
  describe "A command that may change the database, while another command holds it" $ do
    -- The other command holds the database the whole time: hw waits its
    -- three seconds, then gives up
    it "waits for the other command, and says that the database is in use when it does not finish" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- whileHeld (databaseOf home) (return ()) (hw home ["label", "portfolio", "savings"] [])
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

    it "changes nothing when it gives up" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- whileHeld (databaseOf home) (return ()) (hw home ["label", "wallet", "family"] [])
        (walletDescriptionsOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right [(mainPortfolioRef, "")]

    -- show of a file changes nothing, but it takes a file of a wallet
    -- into the database, and undoes that, to show what importwallet would
    -- make of the file: it holds the database as the commands that change
    -- it
    it "waits when it is show of a file of a wallet, which writes to the database what it then undoes" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "wallet.jsonl"
        _ <- answer home ["exportwallet", file] []
        run <- whileHeld (databaseOf home) (return ()) (hw home ["show", file] [])
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

{- The lock of the commands -}

-- What a command that could not take the lock answers, as --json gives it
busy :: Either String (FailureKind, Text)
busy = Right (Because DatabaseBusy, "The database is in use by another hw command; try again when it has finished")

-- The other command holds the lock of the commands and nothing of
-- SQLite, as a command does between two of its transactions: SQLite
-- alone would let the second command in there
lockFileSpec :: Spec
lockFileSpec =
  describe "The lock of the commands, a file beside the database that a command holds for all its work" $ do
    it "keeps a command that may change the wallet waiting for three seconds, then refuses it with the reason databasebusy, and that command changes nothing" $
      withHome $ \home -> do
        newTestPortfolio home
        (refused, seconds) <- whileLockHeld (databaseOf home) (secondsOf (hwJson home ["label", "wallet", "family"] []))
        described <- walletDescriptionsOf <$> hwJson home ["portfolios"] []
        -- Three seconds of waiting, then less than one to answer
        (failureOf refused, described, seconds >= 3, seconds < 4) `shouldBe` (busy, Right [(mainPortfolioRef, "")], True, True)

    it "is a file of the owner alone, portfolios.sqlite.lock, which stays once the command has ended" $
      withHome $ \home -> do
        newTestPortfolio home
        -- The permission bits of rw-------
        (.&. 0o777) . fileMode <$> getFileStatus (databaseOf home <> ".lock") `shouldReturn` 0o600

    it "is not taken by a command that only reads, which answers at once while another command holds it" $
      withHome $ \home -> do
        newTestPortfolio home
        (run, seconds) <- whileLockHeld (databaseOf home) (secondsOf (hw home ["portfolios"] []))
        (runExit run, runErr run, seconds < 3) `shouldBe` (ExitSuccess, "", True)

    -- newportfolio --existing asks for the mnemonic under the lock
    it "is held while a command waits at a question" $
      withHome $ \home ->
        whileHwWaitsAt home ["newportfolio", "--existing"] "Mnemonic, or a share of a backup: " (const (lockFree (databaseOf home)))
          `shouldReturn` False

    -- The system lets go of the lock of a process that ended, however it
    -- ended: no command finds a lock that nothing holds
    it "is free at once when the command that holds it is killed, and the next command runs" $
      withHome $ \home -> do
        newTestPortfolio home
        whileHwWaitsAt home ["newportfolio", "--existing"] "Mnemonic, or a share of a backup: " $ \holder -> do
          signalProcess sigKILL holder
          (_, seconds) <- secondsOf (answer home ["label", "wallet", "family"] [])
          described <- walletDescriptionsOf <$> hwJson home ["portfolios"] []
          (described, seconds < 2) `shouldBe` (Right [(mainPortfolioRef, "family")], True)

    -- A lock file that cannot be opened: a directory has its name
    it "stops a command that may change the wallet when the lock file cannot be opened, and that command changes nothing" $
      withHome $ \home -> do
        newTestPortfolio home
        let lock = databaseOf home <> ".lock"
        removeFile lock
        createDirectory lock
        refused <- hwJson home ["label", "wallet", "family"] []
        described <- walletDescriptionsOf <$> hwJson home ["portfolios"] []
        (failureOf refused, described)
          `shouldBe` ( Right (NoReason, Text.pack ("The lock file " <> lock <> " could not be opened: is a directory. It keeps two commands from changing the wallet at the same time, so the command did not run")),
                       Right [(mainPortfolioRef, "")]
                     )

    -- Both homes keep their database on one drive, as two users of one
    -- wallet do, or one user with two data directories
    it "is one lock for two homes whose database is a link to one file: a command of one home waits for a command of the other" $
      withHome $ \home -> withHome $ \other -> do
        newTestPortfolio home
        let shared = home </> "drive" </> "portfolios.sqlite"
        createDirectory (home </> "drive")
        renameFile (databaseOf home) shared
        createFileLink shared (databaseOf home)
        createFileLink shared (databaseOf other)
        refused <- whileHwWaitsAt home ["newportfolio", "--existing"] "Mnemonic, or a share of a backup: " $ \_ ->
          hwJson other ["label", "wallet", "family"] []
        failureOf refused `shouldBe` busy

    it "is beside the file that the database links to, and not in the home" $
      withHome $ \home -> do
        newTestPortfolio home
        let shared = home </> "drive" </> "portfolios.sqlite"
        createDirectory (home </> "drive")
        renameFile (databaseOf home) shared
        removeFile (databaseOf home <> ".lock")
        createFileLink shared (databaseOf home)
        _ <- answer home ["label", "wallet", "family"] []
        (,) <$> doesPathExist (shared <> ".lock") <*> doesPathExist (databaseOf home <> ".lock") `shouldReturn` (True, False)

{- A command that waits for the lock -}

waitingSpec :: Spec
waitingSpec = do
  -- The home shows btc, bch and btctest4. The other command hides
  -- btctest4 while this one waits, as setconfig --host btctest4=none
  -- does. This one read the configuration before that, with btctest4
  -- shown.
  describe "A command on a network that another command hides while it waits for the lock of the commands" $ do
    it "is refused with the reason hiddennetwork when it may change the wallet" $
      withHome $ \home -> do
        newTestPortfolio home
        whileHiddenMeanwhile home ["receive", "--network", "btctest4"] `shouldReturn` (ExitFailure 1, hiddenMeanwhile)

    -- The home has no database yet, so the listing waits for the lock
    -- to make one
    it "is refused with the reason hiddennetwork when it only reads, in a home that has no database yet" $
      withHome $ \home ->
        whileHiddenMeanwhile home ["addresses", "--network", "btctest4"] `shouldReturn` (ExitFailure 1, hiddenMeanwhile)

    it "makes no database in a home that has none" $
      withHome $ \home -> do
        _ <- whileHiddenMeanwhile home ["addresses", "--network", "btctest4"]
        doesFileExist (databaseOf home) `shouldReturn` False

  describe "A command that may change the wallet and finds the lock of the commands held" $ do
    -- The other command lets go 0.3 seconds after this one started
    it "runs once the other command lets go, well before its three seconds are over" $
      withHome $ \home -> do
        newTestPortfolio home
        waiting <- whileLockHeld (databaseOf home) $ do
          started <- async (secondsOf (answer home ["label", "wallet", "family"] []))
          started <$ threadDelay 300000
        (_, seconds) <- wait waiting
        described <- walletDescriptionsOf <$> hwJson home ["portfolios"] []
        (described, seconds < 2) `shouldBe` (Right [(mainPortfolioRef, "family")], True)

    -- A program that stops hw must not wait for the three seconds, and
    -- what it stopped must not run later
    forM_ [("a kill (SIGTERM)", sigTERM, ExitFailure (-15)), ("Ctrl-C (SIGINT)", sigINT, ExitFailure (-2))] $ \(name, signal, ended) ->
      it ("ends at once on " <> name <> " while it waits, and does nothing once the other command lets go") $
        withHome $ \home -> do
          newTestPortfolio home
          ((code, _), seconds) <- whileLockHeld (databaseOf home) (secondsOf (stoppedWhileWaiting signal home ["label", "wallet", "family"]))
          described <- walletDescriptionsOf <$> hwJson home ["portfolios"] []
          -- Half a second before the signal, then less than one to end
          (code, seconds < 1.5, described) `shouldBe` (ended, True, Right [(mainPortfolioRef, "")])

    -- The other command turned the journal off while this one waited,
    -- as setconfig --no-journal does: it set the key and removed the file.
    -- This one read the configuration before that, with the journal on.
    it "acts on the configuration as it is once it has the lock: it writes no journal that the other command turned off meanwhile" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["setconfig", "--journal"] []
        let journal = home </> ".hw" </> "portfolios.ledger"
        waiting <- whileLockHeld (databaseOf home) $ do
          started <- async (hw home ["label", "wallet", "family"] [])
          threadDelay 300000
          setConfigKey home "journal" (Toml.Bool False)
          removeFile journal
          return started
        run <- wait waiting
        (,) (runExit run) <$> doesFileExist journal `shouldReturn` (ExitSuccess, False)

    -- The database of the home is a link to a file on a drive. While
    -- the command waits, the link is made to lead to another file, as by
    -- a user who moves the wallet to another drive. The lock that the
    -- command waited for is that of the first file.
    it "does not run when the link of the database leads to another file once it has the lock, and says which two files" $
      withHome $ \home -> do
        newTestPortfolio home
        let first = home </> "drive" </> "portfolios.sqlite"
            second = home </> "other-drive" </> "portfolios.sqlite"
        createDirectory (home </> "drive")
        createDirectory (home </> "other-drive")
        renameFile (databaseOf home) first
        copyFile first second
        createFileLink first (databaseOf home)
        waiting <- whileLockHeld first $ do
          started <- async (hwJson home ["label", "wallet", "family"] [])
          threadDelay 300000
          removeFile (databaseOf home)
          createFileLink second (databaseOf home)
          return started
        refused <- wait waiting
        described <- walletDescriptionsOf <$> hwJson home ["portfolios"] []
        (failureOf refused, described)
          `shouldBe` ( Right (NoReason, Text.pack ("The database " <> databaseOf home <> " was the file " <> first <> " when this command started, and is the file " <> second <> " now. The command did not run")),
                       Right [(mainPortfolioRef, "")]
                     )
  where
    -- hw has started and waits for the lock half a second later: it
    -- writes nothing while it waits
    stoppedWhileWaiting :: Signal -> FilePath -> [String] -> IO (ExitCode, Text)
    stoppedWhileWaiting signal = hwPipedSignalledOnce signal (const (threadDelay 500000))
    -- The whole answer of a command with --json, started while another
    -- command holds the lock of the commands. That command hides
    -- btctest4 0.3 seconds later, and lets go of the lock.
    whileHiddenMeanwhile :: FilePath -> [String] -> IO (ExitCode, Text)
    whileHiddenMeanwhile home args = do
      setShownNetworks home ["btc", "bch", "btctest4"]
      waiting <- whileLockHeld (databaseOf home) $ do
        started <- async (jsonText home args)
        threadDelay 300000
        setConfigKey home "host-btctest4" (Toml.Text "none")
        return started
      wait waiting
    hiddenMeanwhile :: Text
    hiddenMeanwhile =
      "{\n\
      \  \"error\": \"The network btctest4 is hidden. hw shows btc and bch. To show btctest4 too, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\\n  hw setconfig --host btctest4=URL\",\n\
      \  \"reason\": \"hiddennetwork\",\n\
      \  \"type\": \"error\"\n\
      \}\n"

{- A command that sends -}

-- A command that sends saves two times: the transaction it signed,
-- before the transaction leaves the computer, and that it was sent.
-- SQLite lets go of the database at each save. The chain pays 50000
-- satoshis to the first receiving address.
sendingSpec :: Spec
sendingSpec =
  describe "A send, which saves its transaction before it sends it" $ do
    let paying = ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--json"]
        -- What a read and a second command find while the send waits:
        -- how many transactions are pending, and whether the lock is free
        found home = (,) <$> (length <$> pendingTxsOf home) <*> lockFree (databaseOf home)

    -- The send is stopped once the test has looked: the store never
    -- answers
    it "keeps the lock of the commands while the store holds the transaction without an answer, with the signed transaction saved" $
      withChainAskedToTake paidChain $ \home _ asked -> do
        synced home
        during <- newIORef Nothing
        hwInterruptedOnce (asked >> found home >>= writeIORef during . Just) home paying seedOnce
        readIORef during `shouldReturn` Just (1, False)

    it "keeps the lock of the commands while it waits for the sync that follows the sending, with the transaction saved" $
      withChainAskedForBalancesLater paidChain $ \home _ keepNow asked answerNow -> do
        synced home
        keepNow
        whileHwWaits home paying seedOnce asked (\sent -> found home <* answerNow <* sent) `shouldReturn` (1, False)

    -- Another command tries the lock without a pause for the whole run
    -- of the send. It may get the lock before the send takes it, and
    -- once the send let go of it. Each time, it reads what the wallet
    -- holds while it has the lock: the 1 transaction of before the send
    -- with none pending, or the 2 of after it with none pending. A send
    -- that let go of the lock in the middle would show its transaction
    -- pending, or not yet in the history.
    it "never lets another command in between its first effect and its last write" $
      withChain paidChain $ \home _ -> do
        synced home
        let database = databaseOf home
            held :: IO (Int, Int)
            held = runDBRead (configIn (home </> ".hw")) $ (,) <$> P.count ([] :: [P.Filter DBPendingTx]) <*> P.count ([] :: [P.Filter DBTxInfo])
        seen <- newIORef []
        -- A millisecond between two tries, so that the send gets the lock
        let watching = do
              _ <- holdingCommandLock TryOnce database (held >>= \state -> modifyIORef seen (state :))
              threadDelay 1000
              watching
        sent <- withAsync watching (const (hw home paying seedOnce))
        states <- nub <$> readIORef seen
        (runExit sent, filter (`notElem` [(0, 1), (0, 2)]) states) `shouldBe` (ExitSuccess, [])
        unless ((0, 1) `elem` states) $ expectationFailure "The watcher never had the lock before the send"

{- A program that is not hw -}

-- The program holds the database file through SQLite, and knows nothing
-- of the lock of the commands, which the command of hw has
otherProgramSpec :: Spec
otherProgramSpec =
  describe "A command that may change the wallet, while a program that is not hw holds the database file" $ do
    it "fails with no reason, and does not say to try again" $
      withHome $ \home -> do
        newTestPortfolio home
        refused <- whileHeldInItsJournalMode (databaseOf home) (hwJson home ["label", "wallet", "family"] [])
        failureOf refused
          `shouldBe` Right (NoReason, Text.pack ("A program that is not an hw command holds the database " <> databaseOf home <> ", so this command stopped: what it saved before that, if anything, stays saved"))

    -- The copy is the database file, copied by hand: it is in WAL mode,
    -- and hw opens such a copy to read and write. The program holds it as
    -- a second restore of it does, in another home. A text took the place
    -- of the database.
    it "fails with no reason when it is restoredatabase and the program holds the copy, names both files, and leaves a damaged database and its directory as they were" $
      withHome $ \home -> do
        newTestPortfolio home
        let copy = home </> "copy.sqlite"
        copyFile (databaseOf home) copy
        BS.writeFile (databaseOf home) "These are the notes of the user, not a database\n"
        refused <- whileHeldInItsJournalMode copy (hwJson home ["restoredatabase", copy] [])
        left <- BS.readFile (databaseOf home)
        files <- sort <$> listDirectory (home </> ".hw")
        (failureOf refused, left, files)
          `shouldBe` ( Right (NoReason, Text.pack ("Another program holds the database " <> databaseOf home <> " or the copy " <> copy <> ", which may be an hw command that uses the same copy. Nothing was restored, and the database is as it was")),
                       "These are the notes of the user, not a database\n",
                       ["auto-backups", "config.toml", "portfolios.sqlite", "portfolios.sqlite.lock"]
                     )

{- A database file that keeps a rollback journal -}

-- A command that reads beside a command that writes needs the database
-- in WAL mode: with a rollback journal, the read would make the commit of
-- the writer fail
journalModeSpec :: Spec
journalModeSpec =
  describe "A backup put in the place of the database by hand, which keeps a rollback journal" $ do
    it "is not in WAL mode until hw opens it" $
      withHome $ \home -> do
        newTestPortfolio home
        backupPutInPlace home
        inWalModeIn home `shouldReturn` False

    it "is read by a command that only reads, which answers with its portfolios" $
      withHome $ \home -> do
        newTestPortfolio home
        backupPutInPlace home
        (portfolioRefsOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right [mainPortfolioRef]

    it "is left in WAL mode by a command that only reads" $
      withHome $ \home -> do
        newTestPortfolio home
        backupPutInPlace home
        _ <- answer home ["portfolios"] []
        inWalModeIn home `shouldReturn` True

    -- The other program holds the file as it is, with its rollback
    -- journal: hw cannot bring it to WAL mode, and does not read beside it
    it "is not read by a command that only reads while another program holds it: the command says that the database is in use" $
      withHome $ \home -> do
        newTestPortfolio home
        backupPutInPlace home
        run <- whileHeldInItsJournalMode (databaseOf home) (hw home ["portfolios"] [])
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

{- A sync that waits for its server -}

-- The chain pays 50000 satoshis to the first receiving address, in a
-- block that two more confirm
syncSpec :: Spec
syncSpec =
  describe "While hw sync waits for its server" $ do
    -- What portfolio0 of the test wallet can spend on btc
    let spendableIn home = spendableOn (AnyNetwork btc) <$> hwJson home ["portfolios"] []

    it "a listing shows the portfolio as it was before the sync" $
      withChainAskedForBalances paidChain $ \home _ asked answerNow -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        during <- whileSyncWaits home asked $ \syncEnd -> spendableIn home <* answerNow <* syncEnd
        during `shouldBe` Right [(mainPortfolioRef, 0)]

    -- The sync holds the database the whole time it waits: this is what
    -- the listing above answers beside
    it "a command that changes the wallet waits, and says that the database is in use" $
      withChainAskedForBalances paidChain $ \home _ asked answerNow -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- whileSyncWaits home asked $ \syncEnd -> hw home ["label", "portfolio", "savings"] [] <* answerNow <* syncEnd
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

    it "a listing shows what the sync found once the sync is done" $
      withChainAskedForBalances paidChain $ \home _ asked answerNow -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        sync <- whileSyncWaits home asked (answerNow >>)
        runExit sync `shouldBe` ExitSuccess
        spendableIn home `shouldReturn` Right [(mainPortfolioRef, 50000)]

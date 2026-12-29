{-# LANGUAGE OverloadedStrings #-}

-- | The lock of SQLite on the database, the connection that reads
-- without it, and what a busy database is to a command. A transaction
-- that may change the database takes the lock of SQLite as it begins,
-- and the next one waits for it a while. A command that only reads takes
-- no lock: it reads what was committed while a writer holds the
-- database, keeps no writer from committing, and cannot write. The lock
-- of the commands, which a command of hw holds around its transactions,
-- is between processes: it is tested with the hw of the build, in
-- "Haskoin.Wallet.Workflow.DatabaseLockSpec".
module Haskoin.Wallet.DatabaseLockSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Database.Persist.Sql (Single (..), rawExecute, rawSql)
import Haskoin.Wallet.Cli.Parser (Label (..), Target (..))
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Commands (cmdLabel)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.CommandLock (NotHeld (..), lockFileOf, notHeldFailure)
import Haskoin.Wallet.Database.Failure (Busy (..), databaseFailureExplained)
import Haskoin.Wallet.Failure (Reason (DatabaseBusy), failureBecause, failureSaying, reworded)
import Haskoin.Wallet.TestUtils (configIn, inScratchDirectory, whileHeld, whileHeldInItsJournalMode)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Hspec
import UnliftIO.Async (async, wait)

spec :: Spec
spec = do
  describe "The lock of SQLite on the database" $ do
    -- The first transaction has only read so far
    it "is taken as a transaction that may change the database begins, before its first write" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        whileHeld database (() <$ tables) (tryDatabase (runDBWith 100 database (rawExecute "create table t (x int)" [])))
          `shouldReturn` Left DatabaseInUse

    it "is released at the end of the transaction" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        whileHeld database (return ()) (return ())
        tryDatabase (runDBWith 100 database (rawExecute "create table t (x int)" [])) `shouldReturn` Right ()

    it "waits for a transaction that finishes in time" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        held <- newEmptyMVar
        writer <- async $ runDBWith 100 database $ do
          rawExecute "create table first (x int)" []
          liftIO $ putMVar held ()
          -- Held for 0.3 seconds, well within the 2 seconds the other waits
          liftIO $ threadDelay 300000
        takeMVar held
        tryDatabase (runDBWith 2000 database (rawExecute "create table second (x int)" []))
          `shouldReturn` Right ()
        wait writer
        runDBWith 100 database tables `shouldReturn` ["first", "second"]

    it "is refused at once, without a wait, to work that must not wait" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        whileHeld database (return ()) (tryDatabase (runDBAtOnce (configIn dir) tables))
          `shouldReturn` Left DatabaseInUse

  describe "A busy database, for a command that holds the lock of the commands" $ do
    -- No command of hw holds the database then, so to try again when a
    -- command has finished is no help. A program that reads the reason
    -- databasebusy tries again: this failure has no reason. The command
    -- waits its full 'busyTimeout' before it answers.
    it "is the failure of the command, with no reason, when a program that is not hw holds the database" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        whileHeldInItsJournalMode database (cmdLabel (configIn dir) (Label "portfolio" (Just "savings") False (Target Nothing Nothing)))
          `shouldReturn` ResponseError (failureSaying ("A program that is not an hw command holds the database " <> database <> ", so this command stopped: what it saved before that, if anything, stays saved"))

    it "has no reason, and says that a program that is not hw holds the database" $
      inScratchDirectory $ \dir ->
        databaseFailureExplained BusyUnderLock (configIn dir) DatabaseInUse
          `shouldReturn` failureSaying ("A program that is not an hw command holds the database " <> dir </> "portfolios.sqlite" <> ", so this command stopped: what it saved before that, if anything, stays saved")

    it "still has no reason when a command puts its own words around it" $
      inScratchDirectory $ \dir -> do
        failure <- databaseFailureExplained BusyUnderLock (configIn dir) DatabaseInUse
        reworded (const "The payment was not saved") failure `shouldBe` failureSaying "The payment was not saved"

  -- The copy may be the busy file, and its holder a command of hw in
  -- another data directory: the lock of the commands is of one database
  describe "A busy file, for restoredatabase, which reads a copy beside the database" $
    it "has no reason, names the database and the copy, and says that nothing was restored" $
      inScratchDirectory $ \dir ->
        databaseFailureExplained (BusyRestoring "/backups/copy.sqlite") (configIn dir) DatabaseInUse
          `shouldReturn` failureSaying ("Another program holds the database " <> dir </> "portfolios.sqlite" <> " or the copy /backups/copy.sqlite, which may be an hw command that uses the same copy. Nothing was restored, and the database is as it was")

  describe "A busy database, for a command that only reads and holds no lock" $
    it "has the reason databasebusy, and says to try again" $
      inScratchDirectory $ \dir ->
        databaseFailureExplained BusyToRead (configIn dir) DatabaseInUse
          `shouldReturn` failureBecause DatabaseBusy "The database is in use by another hw command; try again when it has finished"

  describe "The lock of the commands" $ do
    it "is a file named after the database, with .lock at its end" $
      lockFileOf "/home/user/.hw/portfolios.sqlite" `shouldBe` "/home/user/.hw/portfolios.sqlite.lock"

    it "gives a command the reason databasebusy when another command of hw holds it" $
      notHeldFailure "/home/user/.hw/portfolios.sqlite" HeldByCommand
        `shouldBe` failureBecause DatabaseBusy "The database is in use by another hw command; try again when it has finished"

    it "gives a command no reason when its file cannot be opened, and names the file and the cause" $
      notHeldFailure "/home/user/.hw/portfolios.sqlite" (LockUnusable "permission denied")
        `shouldBe` failureSaying "The lock file /home/user/.hw/portfolios.sqlite.lock could not be opened: permission denied. It keeps two commands from changing the wallet at the same time, so the command did not run"

  describe "A read of the database without the lock" $ do
    -- The writer made the table second, and has not committed it
    it "reads what was committed while a writer holds the database" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        runDBWith 100 database (rawExecute "create table first (x int)" [])
        whileHeld database (rawExecute "create table second (x int)" []) (tryDatabase (runDBRead (configIn dir) tables))
          `shouldReturn` Right ["first"]

    it "reads what the writer wrote once the writer has committed" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        runDBWith 100 database (rawExecute "create table first (x int)" [])
        whileHeld database (rawExecute "create table second (x int)" []) (return ())
        runDBRead (configIn dir) tables `shouldReturn` ["first", "second"]

    -- The read is still open when the writer commits. With a rollback
    -- journal in place of the write-ahead log, the commit would fail.
    it "does not keep a writer from committing" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        runDBWith 100 database (rawExecute "create table first (x int)" [])
        reading <- newEmptyMVar
        release <- newEmptyMVar
        reader <- async $ runDBRead (configIn dir) $ do
          seen <- tables
          liftIO $ putMVar reading ()
          liftIO $ takeMVar release
          return seen
        takeMVar reading
        committed <- tryDatabase (runDBWith 100 database (rawExecute "create table second (x int)" []))
        putMVar release ()
        seen <- wait reader
        (committed, seen) `shouldBe` (Right (), ["first"])

    it "refuses a write, in the words of SQLite" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        runDBWith 100 database (rawExecute "create table first (x int)" [])
        tryDatabase (runDBRead (configIn dir) (rawExecute "create table second (x int)" []))
          `shouldReturn` Left (DatabaseReadOnly "attempt to write a readonly database")

    it "leaves the tables as they were when a write is refused" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        runDBWith 100 database (rawExecute "create table first (x int)" [])
        _ <- tryDatabase (runDBRead (configIn dir) (rawExecute "create table second (x int)" []))
        runDBWith 100 database tables `shouldReturn` ["first"]

    -- hw makes the database before a command that only reads runs
    it "does not create a database file that is not there" $
      inScratchDirectory $ \dir -> do
        _ <- tryDatabase (runDBRead (configIn dir) tables)
        doesFileExist (dir </> "portfolios.sqlite") `shouldReturn` False

-- | The tables of the database, by name
tables :: DB IO [Text]
tables = map unSingle <$> rawSql "select name from sqlite_master where type = 'table' order by name" []

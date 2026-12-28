{-# LANGUAGE OverloadedStrings #-}

-- | The database lock, and the connection that reads without it. A
-- command that may change the database takes the lock as it begins, the
-- next such command waits for it a while, and gives up with a message. A
-- command that only reads takes no lock: it reads what was committed
-- while a writer holds the database, keeps no writer from committing,
-- and cannot write. The commands themselves are tested with the hw of
-- the build, in "Haskoin.Wallet.Workflow.DatabaseLockSpec".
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
import Haskoin.Wallet.Failure (Reason (DatabaseBusy), failureBecause)
import Haskoin.Wallet.TestUtils (configIn, inScratchDirectory, whileHeld)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Hspec
import UnliftIO.Async (async, wait)

spec :: Spec
spec = do
  describe "The database lock" $ do
    -- The first command has only read so far
    it "is taken as a command that may change the database begins, before its first write" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        whileHeld database (() <$ tables) (tryDatabase (runDBWith 100 database (rawExecute "create table t (x int)" [])))
          `shouldReturn` Left DatabaseInUse

    it "is released at the end of the command" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        whileHeld database (return ()) (return ())
        tryDatabase (runDBWith 100 database (rawExecute "create table t (x int)" [])) `shouldReturn` Right ()

    it "waits for a command that finishes in time" $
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

    -- The command waits its full 'busyTimeout' before answering
    it "answers a command with the message when the database stays held" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        whileHeld database (return ()) (cmdLabel (configIn dir) (Label "portfolio" (Just "savings") (Target Nothing Nothing)))
          `shouldReturn` ResponseError (failureBecause DatabaseBusy "The database is in use by another hw command; try again when it has finished")

    it "is refused at once, without a wait, to work that must not wait" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        whileHeld database (return ()) (tryDatabase (runDBAtOnce (configIn dir) tables))
          `shouldReturn` Left DatabaseInUse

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

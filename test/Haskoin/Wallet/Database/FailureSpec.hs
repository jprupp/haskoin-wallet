{-# LANGUAGE OverloadedStrings #-}

-- | The damaged database that restoredatabase replaces, where the
-- replacement itself fails: what hw answers, and which files it leaves.
-- A move that fails must leave every file of the damaged database where
-- it was. The restores that work, and those that refuse their copy, are
-- run as a user runs them, in "Haskoin.Wallet.Workflow.PortfolioSpec"
-- and in "Haskoin.Wallet.CommandsSpec".
--
-- The folder of a test holds the database alone, a text that is no
-- database, and stands for the data directory.
module Haskoin.Wallet.Database.FailureSpec (spec) where

import Control.Exception (finally)
import qualified Data.ByteString as BS
import Data.List (sort)
import Haskoin.Wallet.Database.Failure (MovesStopped (..), damagedNotReplaced, moveAllOrNone, replacingDamaged)
import Haskoin.Wallet.Failure (Failure, failureSaying)
import Haskoin.Wallet.TestUtils (inScratchDirectory)
import System.Directory (createDirectory, createFileLink, doesPathExist, listDirectory, removeFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Test.Hspec

spec :: Spec
spec = do
  -- The new database is whole, and the last move fails: the file of the
  -- new database is gone when it must take the name of the database. No
  -- fault of a disk is at hand in a test, so the function that builds
  -- the new database removes its file, and says that it built it.
  describe "A damaged database, when the new database cannot take its place" $ do
    it "is not replaced: the answer gives the reason of the system, and says that nothing was restored and that the damaged database is where it was" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        replaced <- replacingDamaged database database (\new -> built <$ removeFile new)
        replaced
          `shouldBe` Left (failureSaying ("The new database could not take the place of the damaged one: no such file or directory. Nothing was restored, and the damaged database " <> database <> " is where it was"))

    it "has its name again, byte for byte" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        _ <- replacingDamaged database database (\new -> built <$ removeFile new)
        BS.readFile database `shouldReturn` "These are the notes of the user, not a database\n"

    it "leaves no file in broken-databases" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        _ <- replacingDamaged database database (\new -> built <$ removeFile new)
        listDirectory (dir </> "broken-databases") `shouldReturn` []

    -- SQLite keeps a write-ahead log beside a database, under its name
    -- and -wal, and the index of that log under its name and -shm
    it "has its write-ahead log and the index of that log beside it again, byte for byte" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        BS.writeFile (database <> "-wal") "the log of the damaged database"
        BS.writeFile (database <> "-shm") "the index of that log"
        _ <- replacingDamaged database database (\new -> built <$ removeFile new)
        (,) <$> BS.readFile (database <> "-wal") <*> BS.readFile (database <> "-shm")
          `shouldReturn` ("the log of the damaged database", "the index of that log")

    -- The function leaves a write-ahead log beside the file it was given
    it "leaves no file of the new database: the folder holds the database and the directory broken-databases alone" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        _ <- replacingDamaged database database (\new -> built <$ (BS.writeFile (new <> "-wal") "a log" >> removeFile new))
        sort <$> listDirectory dir `shouldReturn` ["broken-databases", "portfolios.sqlite"]

    -- The database of the data directory is a link to a file on a drive.
    -- hw names such a database by the file, and moves the file.
    it "is still what a link to it leads to" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "drive" </> "portfolios.sqlite"
            link = dir </> "portfolios.sqlite"
        createDirectory (dir </> "drive")
        BS.writeFile database "These are the notes of the user, not a database\n"
        createFileLink database link
        _ <- replacingDamaged database database (\new -> built <$ removeFile new)
        BS.readFile link `shouldReturn` "These are the notes of the user, not a database\n"

    it "is replaced by the next restore, which moves it into broken-databases byte for byte" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        _ <- replacingDamaged database database (\new -> built <$ removeFile new)
        _ <- replacingDamaged database database (\new -> built <$ BS.writeFile new "The new database")
        moved <- onlyFileIn (dir </> "broken-databases")
        (,) <$> BS.readFile database <*> BS.readFile moved
          `shouldReturn` ("The new database", "These are the notes of the user, not a database\n")

  -- A file that hw could not put back is no case that a test can make
  -- without a fault of the disk: the sentence is built from what the
  -- moves answer. Here the data directory is a link to a folder on a
  -- drive, so the real file has another path than the one hw names.
  describe "A damaged database that hw could not put back, after the new database could not take its place" $ do
    it "is named with both reasons, and with each file to move back and where it belongs, the database before its log, once no other command runs and only when every place is free" $
      damagedNotReplaced
        "/home/you/.hw/portfolios.sqlite"
        "/mnt/drive/hw/portfolios.sqlite1234-5.tmp"
        "/home/you/.hw/broken-databases/portfolios-2026-11-16T08-12-45.310Z.sqlite"
        ( MovesStopped
            ("/mnt/drive/hw/portfolios.sqlite1234-5.tmp", "/mnt/drive/hw/portfolios.sqlite")
            "input/output error"
            ( Just
                ( "permission denied",
                  [ ("/mnt/drive/hw/portfolios.sqlite", "/home/you/.hw/broken-databases/portfolios-2026-11-16T08-12-45.310Z.sqlite"),
                    ("/mnt/drive/hw/portfolios.sqlite-wal", "/home/you/.hw/broken-databases/portfolios-2026-11-16T08-12-45.310Z.sqlite-wal")
                  ]
                )
            )
        )
        `shouldBe` "The new database could not take the place of the damaged one: input/output error. hw then could not put back every file of the damaged database: permission denied. Nothing was restored. Stop every other hw command first. If every place named here is free, move /home/you/.hw/broken-databases/portfolios-2026-11-16T08-12-45.310Z.sqlite back to /home/you/.hw/portfolios.sqlite, then /home/you/.hw/broken-databases/portfolios-2026-11-16T08-12-45.310Z.sqlite-wal back to /home/you/.hw/portfolios.sqlite-wal. Then run restoredatabase again"

  -- The second file cannot move: a directory has the name it is to take
  describe "Files to move, all or none, when the second one cannot move" $ do
    it "leave the first file where it was, byte for byte, and nothing at the name it was to take" $
      inScratchDirectory $ \dir -> do
        BS.writeFile (dir </> "log") "the first file"
        BS.writeFile (dir </> "database") "the second file"
        createDirectory (dir </> "taken")
        _ <- moveAllOrNone [(dir </> "log", dir </> "log-aside"), (dir </> "database", dir </> "taken")]
        (,) <$> BS.readFile (dir </> "log") <*> doesPathExist (dir </> "log-aside")
          `shouldReturn` ("the first file", False)

    it "answer with the move that failed and the reason of the system, and name no file left to put back" $
      inScratchDirectory $ \dir -> do
        BS.writeFile (dir </> "log") "the first file"
        BS.writeFile (dir </> "database") "the second file"
        createDirectory (dir </> "taken")
        moveAllOrNone [(dir </> "log", dir </> "log-aside"), (dir </> "database", dir </> "taken")]
          `shouldReturn` Left (MovesStopped (dir </> "database", dir </> "taken") "is a directory" Nothing)

  describe "Files to move, all or none, when each one can move" $ do
    it "all have their new names, byte for byte" $
      inScratchDirectory $ \dir -> do
        BS.writeFile (dir </> "log") "the first file"
        BS.writeFile (dir </> "database") "the second file"
        _ <- moveAllOrNone [(dir </> "log", dir </> "log-aside"), (dir </> "database", dir </> "database-aside")]
        (,,) <$> (sort <$> listDirectory dir) <*> BS.readFile (dir </> "log-aside") <*> BS.readFile (dir </> "database-aside")
          `shouldReturn` (["database-aside", "log-aside"], "the first file", "the second file")

  -- The folder lost the right to be written, as that of a disk mounted
  -- read-only
  describe "A damaged database in a folder where hw cannot make the file of the new database" $ do
    it "is not replaced: the answer names the folder and the reason of the system, and says that nothing was restored" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        replaced <- inReadOnly dir (replacingDamaged database database (const (return built)))
        replaced
          `shouldBe` Left (failureSaying ("The file of the new database could not be made in the folder " <> dir <> ": permission denied. Nothing was restored, and the damaged database " <> database <> " is where it was"))

    it "stays where it is, byte for byte, with no other file beside it" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        _ <- inReadOnly dir (replacingDamaged database database (const (return built)))
        (,) <$> listDirectory dir <*> BS.readFile database
          `shouldReturn` (["portfolios.sqlite"], "These are the notes of the user, not a database\n")
  where
    -- What a function that built the new database answers
    built :: Either Failure ()
    built = Right ()
    -- Run an action while a folder may be read and not written: r-x for
    -- its owner. The right comes back after, so that the folder can be
    -- removed.
    inReadOnly dir action = (setFileMode dir 0o500 >> action) `finally` setFileMode dir 0o700
    -- The one file of a directory
    onlyFileIn directory = do
      names <- listDirectory directory
      case names of
        [name] -> return (directory </> name)
        other -> fail ("Not one file in " <> directory <> ": " <> show other)

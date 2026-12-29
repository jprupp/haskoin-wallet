{-# LANGUAGE OverloadedStrings #-}

-- | The damaged database that restoredatabase replaces, where the
-- replacement itself fails: what hw answers, and which files it leaves.
-- The restores that work, and those that refuse their copy, are run as a
-- user runs them, in "Haskoin.Wallet.Workflow.PortfolioSpec" and in
-- "Haskoin.Wallet.CommandsSpec".
--
-- The folder of a test holds the database alone, a text that is no
-- database, and stands for the data directory.
module Haskoin.Wallet.Database.FailureSpec (spec) where

import Control.Exception (finally)
import qualified Data.ByteString as BS
import Haskoin.Wallet.Database.Failure (replacingDamaged)
import Haskoin.Wallet.Failure (Failure, failureSaying)
import Haskoin.Wallet.TestUtils (inScratchDirectory)
import System.Directory (listDirectory, removeFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Test.Hspec

spec :: Spec
spec = do
  -- The new database is whole, the damaged one has moved, and the last
  -- step fails: the file of the new database is gone. No fault of a disk
  -- is at hand in a test, so the function that builds the new database
  -- removes its file, and says that it built it.
  describe "A damaged database that has moved, when the new database cannot take its place" $ do
    it "is named where it is now, with the reason of the system, that nothing was restored, and to run restoredatabase again" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        replaced <- replacingDamaged database database (\new -> built <$ removeFile new)
        moved <- onlyFileIn (dir </> "broken-databases")
        replaced
          `shouldBe` Left (failureSaying ("The damaged database was moved to " <> moved <> ", and the new database could not take its place: no such file or directory. Nothing was restored, and no database is at " <> database <> " now. Run restoredatabase again with the same copy"))

    it "is kept byte for byte in broken-databases" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        _ <- replacingDamaged database database (\new -> built <$ removeFile new)
        moved <- onlyFileIn (dir </> "broken-databases")
        BS.readFile moved `shouldReturn` "These are the notes of the user, not a database\n"

    -- SQLite keeps a write-ahead log beside a database, under its name
    -- and -wal: the function leaves one beside the file it was given
    it "leaves no file of the new database: the folder holds the directory broken-databases alone" $
      inScratchDirectory $ \dir -> do
        let database = dir </> "portfolios.sqlite"
        BS.writeFile database "These are the notes of the user, not a database\n"
        _ <- replacingDamaged database database (\new -> built <$ (BS.writeFile (new <> "-wal") "a log" >> removeFile new))
        listDirectory dir `shouldReturn` ["broken-databases"]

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

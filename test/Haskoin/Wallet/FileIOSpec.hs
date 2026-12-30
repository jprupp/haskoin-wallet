{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The JSON files hw reads and writes, and the message of a file it cannot
-- read or write: the file, with the reason the system or the decoder gives
module Haskoin.Wallet.FileIOSpec (spec) where

import Control.Exception (ErrorCall (..), finally, throwIO)
import Control.Monad.Except (runExceptT)
import Data.Bits ((.&.))
import Data.Bytewise.Json (Value, object, (.=))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Text (Text)
import Haskoin (Net (..))
import Haskoin.Wallet.Database.Coin (JsonCoin)
import Haskoin.Wallet.Failure (failureSaying)
import Haskoin.Wallet.FileIO
import Haskoin.Wallet.TestUtils (inScratchDirectory, underUmask)
import System.Directory (createDirectory, createFileLink, getPermissions, listDirectory, pathIsSymbolicLink, setOwnerWritable, setPermissions)
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import Test.Hspec

-- | A document of the tests
document :: Value
document = object ["name" .= ("main" :: Text), "index" .= (0 :: Int)]

-- | Another one, to replace the first
renamed :: Value
renamed = object ["name" .= ("savings" :: Text), "index" .= (0 :: Int)]

-- | Whether a failure starts with the text
failsWith :: String -> Either String a -> Bool
failsWith start = either (start `isPrefixOf`) (const False)

spec :: Spec
spec = do
  describe "A JSON file" $
    it "is read back as the document written" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        writeJsonFile file document `shouldReturn` Right ()
        readJsonFile file `shouldReturn` Right document

  describe "A JSON file that cannot be read" $ do
    it "is named, with the reason: it does not exist" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "missing.json"
        (readJsonFile file :: IO (Either String Value))
          `shouldReturn` Left ("The file " <> file <> " could not be read: no such file or directory")

    it "is named, with the reason: it is a directory" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "folder.json"
        createDirectory file
        (readJsonFile file :: IO (Either String Value))
          `shouldReturn` Left ("The file " <> file <> " could not be read: is a directory")

    -- The reason is the decoder's, in its own words
    it "is named, with the reason of the decoder, when it is not JSON" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "notes.txt"
        writeFile file "not json"
        result <- readJsonFile file :: IO (Either String Value)
        result `shouldSatisfy` failsWith ("The file " <> file <> " could not be read: ")

    it "is named, with the reason of the decoder, when it is not the document expected" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        writeJsonFile file document `shouldReturn` Right ()
        result <- readJsonFile file :: IO (Either String (JsonCoin 'Btc))
        result `shouldSatisfy` failsWith ("The file " <> file <> " could not be read: ")

  describe "A JSON file that cannot be written" $ do
    it "is named, with the reason: its directory does not exist" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "missing" </> "doc.json"
        writeJsonFile file document
          `shouldReturn` Left ("The file " <> file <> " could not be written: no such file or directory")

    -- The path was free when the command checked it, and a file took it
    -- while the command did its work
    it "is named, with the reason, when a file took its path, which is kept" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        writeFile file "kept"
        writeJsonFile file document
          `shouldReturn` Left ("The file " <> file <> " could not be written: file exists")
        readFile file `shouldReturn` "kept"

    it "is named, with the reason: a directory stands at its path" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        createDirectory file
        writeJsonFile file document
          `shouldReturn` Left ("The file " <> file <> " could not be written: is a directory")

  -- Other programs read - as the standard output. hw wrote a file named
  -- -, which is awkward to read and to delete.
  describe "The path of a file to write, checked before the work of a command" $ do
    it "is refused when it is -, since hw writes files only" $
      runExceptT (checkFileToWrite "-")
        `shouldReturn` Left "hw writes files only, not the standard output: give a file name in place of -"

    it "is refused when a file has it, which is named" $
      inScratchDirectory $ \dir -> do
        writeFile (dir </> "taken.txt") ""
        runExceptT (checkFileToWrite (dir </> "taken.txt"))
          `shouldReturn` Left (failureSaying ("The file " <> dir </> "taken.txt" <> " exists already, and hw never overwrites a file: give another name, or delete it first"))

    it "is refused when a folder has it, which is said" $
      inScratchDirectory $ \dir -> do
        createDirectory (dir </> "reports")
        runExceptT (checkFileToWrite (dir </> "reports"))
          `shouldReturn` Left (failureSaying (dir </> "reports" <> " is a folder: give the name of a new file"))

    -- The system answered "no such file or directory" for the name ""
    it "is refused when it is empty, which is said" $
      runExceptT (checkFileToWrite "")
        `shouldReturn` Left "The file name is empty: give the name of a new file"

    it "is taken when it is free" $
      inScratchDirectory $ \dir ->
        runExceptT (checkFileToWrite (dir </> "free.txt")) `shouldReturn` Right ()

    -- The user who means a file of that name writes its path
    it "is taken when it is a file named - written with its directory" $
      inScratchDirectory $ \dir ->
        runExceptT (checkFileToWrite (dir </> "-")) `shouldReturn` Right ()

    it "leaves nothing behind when it is taken" $
      inScratchDirectory $ \dir -> do
        _ <- runExceptT (checkFileToWrite (dir </> "free.txt"))
        listDirectory dir `shouldReturn` []

    -- Found before a command asks for a secret, not when it writes
    it "is refused when its directory does not exist, with the reason of the system" $
      inScratchDirectory $ \dir ->
        runExceptT (checkFileToWrite (dir </> "nofolder" </> "signed.txt"))
          `shouldReturn` Left (failureSaying ("The file " <> dir </> "nofolder" </> "signed.txt" <> " could not be written: no such file or directory"))

    -- A link to nothing: the path seems free, and the write would follow
    -- the link. The link takes the name as a file does.
    it "is refused when it is a link to nothing, as a name taken" $
      inScratchDirectory $ \dir -> do
        createFileLink (dir </> "nowhere" </> "x") (dir </> "dangling.csv")
        runExceptT (checkFileToWrite (dir </> "dangling.csv"))
          `shouldReturn` Left (failureSaying ("The file " <> dir </> "dangling.csv" <> " exists already, and hw never overwrites a file: give another name, or delete it first"))

  describe "A new file" $ do
    -- It is written next to its path, then takes it
    it "leaves no other file next to it" $
      inScratchDirectory $ \dir -> do
        writeJsonFile (dir </> "doc.json") document `shouldReturn` Right ()
        listDirectory dir `shouldReturn` ["doc.json"]

    -- A command killed while it writes leaves the file it was filling.
    -- Its name must not be taken for the name of a whole file.
    it "is filled next to its path, under a name that ends in .tmp" $
      inScratchDirectory $ \dir -> do
        filled <- newIORef ""
        placeFile AtFreePath (dir </> "doc.json") (writeIORef filled)
        new <- readIORef filled
        (takeDirectory new, takeExtension new) `shouldBe` (dir, ".tmp")

    it "is its owner's alone to read and write" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        writeJsonFile file document `shouldReturn` Right ()
        -- The permission bits of rw-------
        (.&. 0o777) . fileMode <$> getFileStatus file `shouldReturn` 0o600

    it "is not left at its path, nor next to it, when it could not be filled" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        placeFile AtFreePath file (\_ -> throwIO (ErrorCall "no contents"))
          `shouldThrow` (== ErrorCall "no contents")
        listDirectory dir `shouldReturn` []

  -- Under the umask 022, a directory would be made rwxr-xr-x and a file
  -- rw-r--r--, which other users of the computer can read
  describe "The data directory and the database, made private" $ do
    it "is a directory its owner alone can enter, whatever the umask lets" $
      inScratchDirectory $ \dir -> underUmask 0o022 $ do
        privateDirectory (dir </> ".hw")
        -- The permission bits of rwx------
        (.&. 0o777) . fileMode <$> getFileStatus (dir </> ".hw") `shouldReturn` 0o700

    it "is an empty file its owner alone can read and write, whatever the umask lets" $
      inScratchDirectory $ \dir -> underUmask 0o022 $ do
        privateFile (dir </> "portfolios.sqlite")
        (.&. 0o777) . fileMode <$> getFileStatus (dir </> "portfolios.sqlite") `shouldReturn` 0o600
        readFile (dir </> "portfolios.sqlite") `shouldReturn` ""

    it "leaves a file that exists as it is" $
      inScratchDirectory $ \dir -> do
        writeFile (dir </> "portfolios.sqlite") "a database"
        privateFile (dir </> "portfolios.sqlite")
        readFile (dir </> "portfolios.sqlite") `shouldReturn` "a database"

  describe "A file of the data directory that is a link" $ do
    -- The database is there, in a directory the user may not enter
    it "is refused with the reason of the system when its target cannot be reached" $
      inScratchDirectory $ \dir -> do
        createDirectory (dir </> "shut")
        writeFile (dir </> "shut" </> "db.sqlite") ""
        createFileLink (dir </> "shut" </> "db.sqlite") (dir </> "portfolios.sqlite")
        setFileMode (dir </> "shut") 0o000
        checked <- runExceptT (checkFileLink "The database" (dir </> "portfolios.sqlite")) `finally` setFileMode (dir </> "shut") 0o700
        checked `shouldBe` Left (failureSaying ("The database " <> dir </> "portfolios.sqlite" <> " links to " <> dir </> "shut" </> "db.sqlite" <> ", which could not be read: permission denied"))

    -- Nothing is missing, and no drive would help
    it "is refused with the reason of the system, and no word about a drive, when it leads to itself" $
      inScratchDirectory $ \dir -> do
        createFileLink "portfolios.sqlite" (dir </> "portfolios.sqlite")
        runExceptT (checkFileLink "The database" (dir </> "portfolios.sqlite"))
          `shouldReturn` Left (failureSaying ("The database " <> dir </> "portfolios.sqlite" <> " links to portfolios.sqlite, which could not be read: too many levels of symbolic links"))

    -- The link leads to a second link, which leads to a drive that is not
    -- mounted: the path of the drive is the one to know
    it "names the target of the last link when it leads to a link to nothing" $
      inScratchDirectory $ \dir -> do
        createFileLink (dir </> "drive" </> "db.sqlite") (dir </> "second.sqlite")
        createFileLink (dir </> "second.sqlite") (dir </> "portfolios.sqlite")
        runExceptT (checkFileLink "The database" (dir </> "portfolios.sqlite"))
          `shouldReturn` Left (failureSaying ("The database " <> dir </> "portfolios.sqlite" <> " links to " <> dir </> "drive" </> "db.sqlite" <> ", which does not exist. If it is on a drive, mount the drive and try again."))

  describe "A file replaced" $ do
    it "is left as it was when the new one could not be filled" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        writeJsonFile file document `shouldReturn` Right ()
        placeFile InPlaceOfFile file (\_ -> throwIO (ErrorCall "no contents"))
          `shouldThrow` (== ErrorCall "no contents")
        readJsonFile file `shouldReturn` Right document
        listDirectory dir `shouldReturn` ["doc.json"]

    -- As a configuration file kept in a folder under version control
    it "through a link, is the file the link leads to" $
      inScratchDirectory $ \dir -> do
        createDirectory (dir </> "vault")
        writeJsonFile (dir </> "vault" </> "doc.json") document `shouldReturn` Right ()
        createFileLink ("vault" </> "doc.json") (dir </> "doc.json")
        replaceJsonFile (dir </> "doc.json") renamed `shouldReturn` Right ()
        readJsonFile (dir </> "vault" </> "doc.json") `shouldReturn` Right renamed

    it "through a link, leaves the link in place" $
      inScratchDirectory $ \dir -> do
        createDirectory (dir </> "vault")
        writeJsonFile (dir </> "vault" </> "doc.json") document `shouldReturn` Right ()
        createFileLink ("vault" </> "doc.json") (dir </> "doc.json")
        replaceJsonFile (dir </> "doc.json") renamed `shouldReturn` Right ()
        pathIsSymbolicLink (dir </> "doc.json") `shouldReturn` True
        listDirectory (dir </> "vault") `shouldReturn` ["doc.json"]

    -- A file made read-only on purpose, in a folder the user can write
    it "is refused when it is read-only, with the reason, and left as it was" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        writeJsonFile file document `shouldReturn` Right ()
        writable <- getPermissions file
        setPermissions file (setOwnerWritable False writable)
        replaceJsonFile file renamed `shouldReturn` Left ("The file " <> file <> " could not be written: permission denied")
        readJsonFile file `shouldReturn` Right document
        listDirectory dir `shouldReturn` ["doc.json"]

  -- As signtx and signsweep replace the --input file with the signed
  -- transaction
  describe "A JSON file replaced" $ do
    it "reads as the new document" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "doc.json"
        writeJsonFile file document `shouldReturn` Right ()
        replaceJsonFile file renamed `shouldReturn` Right ()
        readJsonFile file `shouldReturn` Right renamed

    -- The new document is written next to the file, then takes its place
    it "leaves no other file next to it" $
      inScratchDirectory $ \dir -> do
        writeJsonFile (dir </> "doc.json") document `shouldReturn` Right ()
        replaceJsonFile (dir </> "doc.json") renamed `shouldReturn` Right ()
        listDirectory dir `shouldReturn` ["doc.json"]

    -- A directory that cannot be written takes no new file
    it "is left as it was when it cannot be replaced, and named with the reason" $
      inScratchDirectory $ \dir -> do
        let folder = dir </> "read-only"
            file = folder </> "doc.json"
        createDirectory folder
        writeJsonFile file document `shouldReturn` Right ()
        writable <- getPermissions folder
        setPermissions folder (setOwnerWritable False writable)
        replaced <- replaceJsonFile file renamed `finally` setPermissions folder writable
        replaced `shouldBe` Left ("The file " <> file <> " could not be written: permission denied")
        readJsonFile file `shouldReturn` Right document
        listDirectory folder `shouldReturn` ["doc.json"]

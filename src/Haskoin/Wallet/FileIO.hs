{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The files hw reads and writes: the bytes of a transaction file, and
-- JSON documents, written pretty-printed so that a user can read them, at a
-- path that must be free, or in place of a file the user agreed to replace.
-- Every file is written whole next to its path first, and put on the disk,
-- before it takes the path in one step ('placeFile'): a crash leaves no
-- part of a file under its name. What a command that was killed leaves is
-- the file it was filling, under a name that ends in .tmp
-- ('newFileNextTo'). A file that cannot be read or written is a
-- message naming it, with the reason the system gives, never an exception.
module Haskoin.Wallet.FileIO where

import Control.Exception (bracket, catch, onException, throwIO, try)
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader (MonadIO (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Bytewise.Json (FromJSON, ToJSON, eitherDecodeStrict')
import Data.Char (isDigit, toLower)
import Data.List (dropWhileEnd, stripPrefix)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import GHC.IO.Exception (IOException (..))
import Haskoin.Wallet.Failure (Failure, failWith, orFail)
import Haskoin.Wallet.Util
import qualified System.Directory as D
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (IOMode (ReadMode), hClose, openBinaryTempFile, withBinaryFile)
import System.IO.Error (catchIOError, isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Directory (createDirectory)
import System.Posix.Files (FileStatus, getFileStatus, isDirectory)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, openFd)
import System.Posix.Unistd (fileSynchronise)

{- Paths -}

-- | Refuse a path where a command cannot write the file the user asked
-- for, before the command does its work: an empty name, the name @-@, a
-- folder, a path that is taken, by a file or a link, even a link to
-- nothing, and a free path where the system refuses a file, as in a
-- directory that does not exist or that the user cannot write to. Each
-- refusal says what to do. The write checks the path again, since a file
-- can take it in the meantime.
--
-- The free path is tried as the write takes it ('claimPath'): an empty
-- file is made there, then removed at once. A command that asks for a
-- mnemonic finds out so before it asks, and the user does not type the
-- secret for a signature that would be thrown away.
--
-- Other programs read @-@ as the standard output, and hw wrote a file of
-- that name, awkward to read and to delete. hw does not write a file to
-- the standard output either: the answer of the command goes there, and a
-- file of hw is its owner's alone to read, which a stream is not. A user
-- who means a file named @-@ writes it with its directory, @.\/-@.
checkFileToWrite :: (MonadIO m) => FilePath -> ExceptT Failure m ()
checkFileToWrite path = do
  when (null path) $ failWith "The file name is empty: give the name of a new file"
  when (path == "-") $ failWith "hw writes files only, not the standard output: give a file name in place of -"
  folder <- liftIO $ D.doesDirectoryExist path
  when folder $ failWith (path <> " is a folder: give the name of a new file")
  taken <- liftIO $ pathTaken path
  when taken $ failWith ("The file " <> path <> " exists already, and hw never overwrites a file: give another name, or delete it first")
  tryFileAt path

-- | Refuse a file that a replacement could not write, before the command
-- does its work: one the user cannot write ('replacedFile'), with the
-- reason of the system. signtx asks so before the user types a secret, as
-- 'checkFileToWrite' does for a new file.
checkFileToReplace :: (MonadIO m) => FilePath -> ExceptT Failure m ()
checkFileToReplace file = orFail . first (couldNotWrite file) =<< liftIO (systemReason (void (replacedFile file)))

-- | Whether something has the path: a file, or a link, even one to
-- nothing, which the write would follow. The system said "file exists"
-- of a link to nothing, which seemed free.
pathTaken :: FilePath -> IO Bool
pathTaken path = (||) <$> D.doesPathExist path <*> (D.pathIsSymbolicLink path `catch` noPath)
  where
    noPath :: IOException -> IO Bool
    noPath _ = return False

-- | Refuse a path where the system refuses a new file, with its reason:
-- an empty file is made there as the write makes it ('claimPath'), then
-- removed at once. A directory at the path is refused as one.
tryFileAt :: (MonadIO m) => FilePath -> ExceptT Failure m ()
tryFileAt path = liftEitherIO $ first (couldNotWrite path) <$> systemReason (claimPath path >> D.removeFile path)

-- | A path as a word of the shell, for a command the user may copy: as
-- it is when every character of it means itself there, in single quotes
-- otherwise, with a quote inside it written '\''
shellWord :: FilePath -> String
shellWord path
  | not (null path) && all plain path = path
  | otherwise = "'" <> concatMap quoted path <> "'"
  where
    plain c = c `elem` ("/._-+@%:,=" :: String) || c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9']
    quoted '\'' = "'\\''"
    quoted c = [c]

{- Failures -}

-- | An action on files, or the reason the system gives for its failure, as
-- in "no such file or directory"
systemReason :: IO a -> IO (Either String a)
systemReason action = first ioReason <$> try action

-- | The reason the system gives for a failure, as in "permission denied"
ioReason :: IOException -> String
ioReason e = case ioe_description e of
  c : rest -> toLower c : rest
  [] -> show e

-- | The message of a file that could not be read, and why
couldNotRead :: FilePath -> String -> String
couldNotRead file reason = "The file " <> file <> " could not be read: " <> reason

-- | The message of a file that could not be written, and why
couldNotWrite :: FilePath -> String -> String
couldNotWrite file reason = "The file " <> file <> " could not be written: " <> reason

{- Writing a file -}

-- | Where a file is written
data Placement
  = -- | At a path that must be free. A file that took the path since it
    -- was checked is not written over.
    AtFreePath
  | -- | In place of the file at the path, which the user agreed to
    -- replace
    InPlaceOfFile
  deriving (Eq, Show)

-- | Write a file: the given action fills a new file next to its path,
-- whose contents are put on the disk before it takes the path in one
-- step, and the directory is put on the disk after, so that a crash
-- leaves either the whole file or none of it. A free path is taken first,
-- with an empty file, so that no file written there in the meantime is
-- lost: a crash before the step leaves that empty file. A file replaced is
-- the one a link leads to, and one the user cannot write is refused
-- ('replacedFile'). A write that fails is the exception of the system, and
-- leaves nothing behind. The file can be read and written by its owner
-- alone, the mode a new file is made with.
placeFile :: Placement -> FilePath -> (FilePath -> IO ()) -> IO ()
placeFile placement path fill = do
  (file, claimed) <- case placement of
    AtFreePath -> (path, True) <$ claimPath path
    InPlaceOfFile -> (\file -> (file, False)) <$> replacedFile path
  let unclaim = when claimed $ ignoringFailure (D.removeFile file)
  new <- newFileNextTo file `onException` unclaim
  (fill new >> syncFile new >> D.renameFile new file)
    `onException` (ignoringFailure (D.removeFile new) >> unclaim)
  syncDirectory (takeDirectory file)

-- | The file that a replacement takes the place of. Through a link, it is
-- the file the link leads to, so that the link stays: a user keeps the
-- configuration file in a folder under version control, for instance,
-- and links it into ~\/.hw. The new file is then made next to that file,
-- on its drive, where it takes the path in one step. The rename alone
-- would replace the link with a file, and the file it leads to would keep
-- the old contents.
--
-- A file the user cannot write is refused with the reason of the system,
-- \"permission denied\", as a file made read-only on purpose: the rename
-- needs only the directory, and would replace it all the same. A path
-- with no file, or a link to nothing, is taken as it is.
replacedFile :: FilePath -> IO FilePath
replacedFile path = do
  exists <- D.doesFileExist path
  if not exists
    then return path
    else do
      file <- D.canonicalizePath path
      closeFd =<< openFd file WriteOnly defaultFileFlags
      return file

-- | Take a path with an empty file, which the file written replaces. The
-- system refuses with "file exists" when the path is taken, of a
-- directory too: hw says "is a directory" of one, as it would of a
-- write into it.
claimPath :: FilePath -> IO ()
claimPath file = create `catch` taken
  where
    create = closeFd =<< openFd file WriteOnly defaultFileFlags {creat = Just 0o600, exclusive = True}
    taken e
      | isAlreadyExistsError e = do
          folder <- D.doesDirectoryExist file
          throwIO $ if folder then e {ioe_description = "is a directory"} else e
      | otherwise = throwIO e

-- | Create the directory, if missing, so that its owner alone can enter
-- it, mode 0700, whatever the umask allows: the data directory of hw,
-- whose database holds the keys of the accounts, every address and the
-- history. An existing directory is left as it is.
privateDirectory :: FilePath -> IO ()
privateDirectory dir = do
  exists <- D.doesDirectoryExist dir
  unless exists $ createDirectory dir 0o700 `catch` alreadyThere

-- | Refuse a path where a directory of hw goes when it is a link that
-- leads to no directory ('followLink'), or to something else. The
-- directory is on a drive that is not mounted, most often, and its files
-- are there: hw must neither create another directory in its place nor
-- take it for empty ("Haskoin.Wallet.Config" says so of ~\/.hw, and
-- "Haskoin.Wallet.Database.Backup" of the directories of the backups).
-- Nothing is created. A path with nothing at it passes: it is no link.
checkDirectoryLink :: FilePath -> ExceptT Failure IO ()
checkDirectoryLink dir = do
  linked <- orFail . first notRead =<< liftIO (systemReason (isSymbolicLink dir))
  when linked $ do
    status <- followLink "The directory" dir
    unless (isDirectory status) $ do
      target <- liftIO $ D.getSymbolicLinkTarget dir
      failWith ("The directory " <> dir <> " links to " <> target <> ", which is not a directory")
  where
    notRead reason = "The directory " <> dir <> " could not be read: " <> reason

-- | Refuse a file that is a link to nothing, named by what it is, as in
-- \"The database\": a file of the data directory of hw ('followLink'). The
-- file is on a drive that is not mounted, most often. hw must not create
-- what the link names: SQLite would make a new, empty database there, with
-- the mode the umask gives, readable by every user, and hw would show an
-- empty wallet without a word. Nothing is created. A path the system
-- does not let hw look at is no link here: what reads or writes the file
-- says why.
checkFileLink :: String -> FilePath -> ExceptT Failure IO ()
checkFileLink kind file = do
  linked <- liftIO $ either (const False) id <$> systemReason (isSymbolicLink file)
  when linked $ void (followLink kind file)

-- | What a link leads to, or the refusal of a link that leads nowhere. The
-- link is named by what it is, as in \"The database\".
--
-- A target that does not exist, for certain, is most often on a drive that
-- is not mounted, and the refusal says so. It names the path that is
-- missing: the target of the last link, when the link leads to a second
-- link.
--
-- Any other failure is refused with the reason of the system, and without
-- a word about a drive. The target may well be there, as in a directory
-- closed to the user, or no drive can bring it, as for a link that leads
-- to itself.
followLink :: String -> FilePath -> ExceptT Failure IO FileStatus
followLink kind link = do
  -- getFileStatus follows the links
  reached <- liftIO $ try (getFileStatus link)
  case reached of
    Right status -> return status
    Left failure
      | isDoesNotExistError failure -> do
          missing <- liftIO $ chainEnd link
          failWith (leadsTo missing <> "does not exist. If it is on a drive, mount the drive and try again.")
      | otherwise -> do
          target <- liftIO $ D.getSymbolicLinkTarget link
          failWith (leadsTo target <> "could not be read: " <> ioReason failure)
  where
    leadsTo target = kind <> " " <> link <> " links to " <> target <> ", which "

-- | The path a chain of links ends at, when the chain leads nowhere: the
-- target of the last link, read from the directory of that link. The
-- chain has no loop then, since the system answers a loop otherwise. It
-- is followed for 40 links at most all the same, as Linux follows one:
-- the links may change while hw reads them.
chainEnd :: FilePath -> IO FilePath
chainEnd = follow (40 :: Int)
  where
    follow steps link = do
      target <- (takeDirectory link </>) <$> D.getSymbolicLinkTarget link
      further <- either (const False) id <$> systemReason (isSymbolicLink target)
      if further && steps > 1 then follow (steps - 1) target else return target

-- | Whether a path is a symbolic link. A path with nothing at it is no
-- link.
isSymbolicLink :: FilePath -> IO Bool
isSymbolicLink path =
  D.pathIsSymbolicLink path `catchIOError` \failure ->
    if isDoesNotExistError failure then return False else ioError failure

-- | Create an empty file, if missing, that its owner alone can read and
-- write, mode 0600: the database before SQLite opens it, which takes an
-- empty file for a new database and gives its journals the mode of the
-- database. An existing file is left as it is.
privateFile :: FilePath -> IO ()
privateFile file = (closeFd =<< openFd file WriteOnly defaultFileFlags {creat = Just 0o600, exclusive = True}) `catch` alreadyThere

-- | Nothing to do for a path made already, by another hw for instance
alreadyThere :: IOException -> IO ()
alreadyThere e = unless (isAlreadyExistsError e) (throwIO e)

-- | A new, empty file next to the given one, that no other process can
-- have made or opened. Its name is the name of the given file, a number
-- and .tmp.
--
-- A write that fails removes this file, but a command that is killed, or
-- a power loss, leaves it there, perhaps half written. The name once kept
-- the extension of the file, so that what a kill left of a copy of the
-- database ended in .sqlite: it looked like a copy, `show` read it, and
-- restoredatabase restored it. The .tmp says that the file is not whole.
newFileNextTo :: FilePath -> IO FilePath
newFileNextTo file = do
  (new, h) <- openBinaryTempFile (takeDirectory file) (takeFileName file <> unfinishedExtension)
  new <$ hClose h

-- | What ends the name of a file that is being filled
unfinishedExtension :: String
unfinishedExtension = ".tmp"

-- | The name of the file that an unfinished file was filled for, when
-- the name given is one that 'newFileNextTo' makes: that name, a number
-- made of digits and dashes, and .tmp. A name that ends with digits of
-- its own comes back without them, so this is for a caller that knows
-- the names it looks for, as the rotation of the copies does.
unfinishedFor :: FilePath -> Maybe FilePath
unfinishedFor name = do
  numbered <- reverse <$> stripPrefix (reverse unfinishedExtension) (reverse name)
  let whole = dropWhileEnd (\c -> isDigit c || c == '-') numbered
  if null whole || whole == numbered then Nothing else Just whole

-- | Put the contents of a file on the disk
syncFile :: FilePath -> IO ()
syncFile file = bracket (openFd file ReadOnly defaultFileFlags) closeFd fileSynchronise

-- | Put the entries of a directory on the disk, so that a file just made
-- or moved there is found after a crash. A filesystem that cannot sync a
-- directory, or a directory hw cannot open, is no reason to refuse a
-- write that went through: the failure is ignored, as SQLite ignores it.
syncDirectory :: FilePath -> IO ()
syncDirectory dir = ignoringFailure $ bracket (openFd dir ReadOnly defaultFileFlags) closeFd fileSynchronise

-- | An action whose failure is not reported: the cleanup after a write
-- that failed, which must not hide the reason, and the sync of a directory
ignoringFailure :: IO () -> IO ()
ignoringFailure action = void (try action :: IO (Either IOException ()))

{- Files of bytes -}

-- | Write bytes to a new file, or say why they could not be written
writeFileBytes :: FilePath -> ByteString -> IO (Either String ())
writeFileBytes file bytes = first (couldNotWrite file) <$> systemReason (placeFile AtFreePath file (`C8.writeFile` bytes))

-- | Replace a file with bytes, or say why it could not be replaced: a
-- write that fails leaves the file as it was
replaceFileBytes :: FilePath -> ByteString -> IO (Either String ())
replaceFileBytes file bytes = first (couldNotWrite file) <$> systemReason (placeFile InPlaceOfFile file (`C8.writeFile` bytes))

-- | Read the bytes of a file, or say why they could not be read
readFileBytes :: FilePath -> IO (Either String ByteString)
readFileBytes file = first (couldNotRead file) <$> systemReason (C8.readFile file)

-- | Read the first bytes of a file, as many as the count given, or all of
-- a shorter file, or say why they could not be read. show tells a
-- database from the other files it takes by these bytes
-- ("Haskoin.Wallet.Database.File"). A database may be large, and show
-- never needs it whole in memory.
readFileStart :: Int -> FilePath -> IO (Either String ByteString)
readFileStart count file =
  first (couldNotRead file) <$> systemReason (withBinaryFile file ReadMode (`BS.hGet` count))

{- JSON files -}

-- | Write a JSON document to a file, or say why it could not be written
writeJsonFile :: (ToJSON a) => FilePath -> a -> IO (Either String ())
writeJsonFile file doc = writeFileBytes file (encodeJsonPretty doc)

-- | Replace a file with a JSON document, or say why it could not be
-- replaced: see 'replaceFileBytes'
replaceJsonFile :: (ToJSON a) => FilePath -> a -> IO (Either String ())
replaceJsonFile file doc = replaceFileBytes file (encodeJsonPretty doc)

-- | Read a JSON document from a file, or say why it could not be read: the
-- system could not read the file, or it is not the document expected
readJsonFile :: (FromJSON a) => FilePath -> IO (Either String a)
readJsonFile file = do
  bytes <- readFileBytes file
  return $ bytes >>= first (couldNotRead file) . eitherDecodeStrict'

{- Text files -}

-- | Read a text file as UTF-8, or say why it could not be read
readTextFile :: FilePath -> IO (Either String Text)
readTextFile file = do
  bytes <- systemReason (C8.readFile file)
  return $ first (couldNotRead file) (decoded =<< bytes)
  where
    decoded = either (const $ Left "it is not UTF-8 text") Right . decodeUtf8'

-- | Write a new text file as UTF-8, or say why it could not be written
writeTextFile :: FilePath -> Text -> IO (Either String ())
writeTextFile file content = writeFileBytes file (encodeUtf8 content)

-- | Replace a file with a text as UTF-8, or say why it could not be
-- replaced: see 'replaceFileBytes'
replaceTextFile :: FilePath -> Text -> IO (Either String ())
replaceTextFile file content = replaceFileBytes file (encodeUtf8 content)

{-# LANGUAGE LambdaCase #-}

-- | What hw does when SQLite fails on its database: the sentence a
-- command answers with in place of an exception, and the damaged
-- database that restoredatabase moves aside.
--
-- A database is damaged when its file is no database, or is one cut
-- short: a copy that stopped halfway, a full disk, a file put there by
-- mistake. That is the moment the backups exist for, so the answer names
-- the newest backup of the database and the command that restores it.
-- hw tells the damage from the failure of SQLite alone, and checks no
-- row ("Haskoin.Wallet.Database".'DatabaseFailure').
--
-- A command that meets a damaged database changes nothing: it says so
-- again each time, until the user restores a backup. Moving the file
-- aside as soon as hw sees the damage was turned down. hw would then
-- start a new, empty database, and the next command would show a wallet
-- without a portfolio, with no word of why. A file that reads as damaged
-- for a moment, a copy still being written for instance, would be moved
-- too.
--
-- restoredatabase moves the damaged database itself
-- ('replacingDamaged'), into the directory broken-databases next to the
-- database, with the files SQLite keeps beside a database. A move by
-- hand would leave those behind, and SQLite would apply them to the new
-- database. Nothing is deleted: the user may still look into the file.
-- The damaged database moves only once the database that takes its
-- place is whole, so a restore that fails before that leaves it where it
-- was. A move that fails is undone with those before it
-- ('moveAllOrNone'): the restore placed the new database, or the
-- damaged one is back where it was.
--
-- When no backup of the database helps, the wallet is created again in
-- a new database. The answer then gives two ways, with their commands:
-- importwallet with the newest copy of the labels, which needs no
-- mnemonic and brings the labels and the tags back, and recover, from
-- the mnemonic.
module Haskoin.Wallet.Database.Failure
  ( Busy (..),
    catchDatabaseFailure,
    databaseFailureExplained,
    databaseFailureReason,
    databaseFailureText,
    heldByOtherProgram,
    newestBackup,
    newestLabels,
    databaseDamage,
    brokenDatabaseDirectory,
    brokenDatabaseName,
    replacingDamaged,
    damagedNotReplaced,
    MovesStopped (..),
    moveAllOrNone,
  )
where

import Control.Exception (mask_, onException)
import Control.Monad (filterM, forM, forM_, join, when)
import Control.Monad.Except (ExceptT (..), runExceptT, withExceptT)
import Data.Either (isLeft)
import Data.List (intercalate, sortOn)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Time (UTCTime, getCurrentTime)
import Haskoin.Wallet.Config (Config, databaseFile, databasePlace)
import Haskoin.Wallet.Database (DatabaseFailure (..), databaseInUse, tryDatabase)
import Haskoin.Wallet.Database.Backup (autoBackupDirectory, databaseCopyTime, labelCopyTime, rollingFiles, stampText, userBackupDirectory)
import Haskoin.Wallet.Database.Migration (checkDatabaseFile, moveAsideCommand, recreateSteps)
import Haskoin.Wallet.Failure (Failure, Reason (DatabaseBusy, DatabaseIncompatible), failureBecause, failureSaying)
import qualified Haskoin.Wallet.Failure as Reason (Reason (..))
import Haskoin.Wallet.FileIO (ignoringFailure, newFileNextTo, privateDirectory, shellWord, syncDirectory, systemReason)
import System.Directory (doesFileExist, doesPathExist, getPermissions, removeFile, renameFile, writable)
import System.FilePath (takeBaseName, takeDirectory, takeExtension, takeFileName, (</>))

{- What a command answers -}

-- | What a busy SQLite is to the command that met it ('DatabaseInUse'),
-- by what the command holds itself. The code that runs the work says
-- which, since it knows how it runs: SQLite gives one failure for both.
--
-- The difference is what a program that runs hw may do next. The reason
-- 'DatabaseBusy' tells it to run the same command again later, and that
-- is safe only for a command that did nothing.
data Busy
  = -- | The command only reads, and holds no lock. It answers with the
    -- reason 'DatabaseBusy' and the sentence of a database in use: a
    -- read changes nothing, so to read again is always safe.
    BusyToRead
  | -- | The command holds the lock of the commands
    -- ("Haskoin.Wallet.Database.CommandLock"), so no command of hw holds
    -- the database: a program that is not one does. The failure has no
    -- reason, and its sentence does not say to try again
    -- ('heldByOtherProgram'). The command may have saved something
    -- before, as a command that sends does, and a second run could pay
    -- twice. A command that may change the wallet answers 'DatabaseBusy'
    -- only when it did not get the lock, before it did anything
    -- ('Haskoin.Wallet.Database.CommandLock.notHeldFailure').
    BusyUnderLock
  | -- | The command is restoredatabase, which holds the lock of the
    -- commands and reads the copy given beside the database. The busy
    -- file may then be that copy, and the program that holds it may be
    -- hw: the lock of the commands is of one database, and a command of
    -- another data directory can use the same copy. The failure has no
    -- reason, as under 'BusyUnderLock', and its sentence names both
    -- files and says that nothing was restored (@restoreHeldUp@).
    BusyRestoring !FilePath
  deriving (Eq, Show)

-- | Run work on the database of hw, answering with a failure that says
-- what to do, in place of an exception, when SQLite fails on it
-- ('databaseFailureExplained')
catchDatabaseFailure :: Busy -> Config -> IO a -> IO (Either Failure a)
catchDatabaseFailure busy cfg action =
  either (fmap Left . databaseFailureExplained busy cfg) (return . Right) =<< tryDatabase action

-- | The failure of a command that SQLite failed on the database of hw,
-- with what hw says of it. It is the one place where a failure of
-- SQLite becomes the failure of a command: at startup, inside a command,
-- and in the work hw does by itself beside one. The directories of the
-- backups are read when the answer names a copy: the newest one of the
-- database for a damaged database, and the newest one of the labels
-- where the wallet is created again.
--
-- The failure has the reason of its kind ('databaseFailureReason'), set
-- from the constructor and not from the words of SQLite. A busy SQLite
-- is the one kind whose reason and sentence depend on the command that
-- met it (the type t'Busy').
databaseFailureExplained :: Busy -> Config -> DatabaseFailure -> IO Failure
databaseFailureExplained busy cfg failure = do
  let database = databaseFile cfg
      named = case failure of
        DatabaseDamaged _ -> True
        DatabaseOfOtherBuild _ -> True
        _ -> False
  newest <- if named then newestBackup database else return Nothing
  labels <- if named then newestLabels database else return Nothing
  place <- if named then databasePlace cfg else return database
  unwritable <- case failure of
    DatabaseReadOnly _ -> unwritablePart database
    _ -> return Nothing
  return . maybe failureSaying failureBecause (databaseFailureReason busy failure) $
    maybe (databaseFailureText busy database place newest labels failure) (unwritableText database) unwritable

-- | The reason of a failure of SQLite on the database, if a program
-- that runs hw acts on it: it reads again later when a read found the
-- database busy, and stops with the sentence when this hw cannot use the
-- file, or when the file is damaged. A database that may not be written
-- and any other failure, as a full disk, have none: the sentence says
-- what to do, and it is neither to wait nor to restore a backup. Nor
-- has a busy database under the lock of the commands: the command may
-- have done a part of its work (the type t'Busy').
databaseFailureReason :: Busy -> DatabaseFailure -> Maybe Reason.Reason
databaseFailureReason busy failure = case failure of
  DatabaseInUse -> case busy of
    BusyToRead -> Just DatabaseBusy
    BusyUnderLock -> Nothing
    BusyRestoring _ -> Nothing
  DatabaseDamaged _ -> Just Reason.DatabaseDamaged
  DatabaseOfOtherBuild _ -> Just DatabaseIncompatible
  DatabaseReadOnly _ -> Nothing
  DatabaseFailed _ -> Nothing

-- | What of the database the user may not write, which SQLite needs to
-- write even for a command that only reads: the folder, where SQLite
-- keeps its journal beside the database, or the file itself
data UnwritablePart = UnwritableFolder | UnwritableFile

-- | The part of the database that the user may not write, as the system
-- tells it, the folder first: a disk mounted read-only makes both
-- unwritable, and the folder is what to fix then. Nothing when both may
-- be written, or when the system does not tell.
unwritablePart :: FilePath -> IO (Maybe UnwritablePart)
unwritablePart database = do
  folder <- mayWrite (takeDirectory database)
  file <- mayWrite database
  return $ case (folder, file) of
    (False, _) -> Just UnwritableFolder
    (_, False) -> Just UnwritableFile
    _ -> Nothing
  where
    mayWrite path = either (const True) writable <$> systemReason (getPermissions path)

-- | What hw says of a database it may not write: the folder or the file
-- to give the right to write to. The words of SQLite, "attempt to write a
-- readonly database", name neither, and the database is not read-only:
-- what holds it is.
unwritableText :: FilePath -> UnwritablePart -> String
unwritableText database UnwritableFolder =
  "The folder "
    <> takeDirectory database
    <> " cannot be written, and hw needs to write there: SQLite keeps the journal of the database beside it, even for a command that only reads. Give yourself the right to write to the folder, or mount its disk with writing allowed"
unwritableText database UnwritableFile =
  "The database " <> database <> " cannot be written: give yourself the right to write the file"

-- | What hw says of a failure of SQLite on the database file given.
-- The second path is the real file of that database as a message names
-- it ('databasePlace'), next to which a damaged database is moved. The
-- newest backup of the database and the newest copy of its labels are
-- the next two arguments, if hw has them. Each kind of failure gets its
-- way out:
--
-- * A busy database: to try again, for a command that only reads. For a
--   command under the lock of the commands, that a program which is not
--   hw holds the file, and that what the command saved before stays
--   saved. It does not say to try again. For restoredatabase, that
--   another program holds the database or the copy, and that nothing
--   was restored (the type t'Busy').
--
-- * A damaged database: the command that restores the newest backup,
--   written out, since the user may never have run it. Without a backup,
--   the ways to create the wallet again, from a copy of the labels or
--   from the mnemonic.
--
-- * A database of another build: no backup of the database helps, since
--   that build made the backups too. The wallet is created again.
--
-- * A database SQLite may not write: 'databaseFailureExplained' names
--   the folder or the file to give the right to write to
--   (@unwritableText@). When the system tells neither, the words of
--   SQLite, as for any other failure.
--
-- * Any other failure: the words of SQLite, which name the cause, such
--   as "database or disk is full".
--
-- A paragraph is one line here, and is wrapped where it is printed
-- ("Haskoin.Wallet.Cli.Wrap"). A command to copy is a line of its own,
-- indented, which stays whole.
databaseFailureText :: Busy -> FilePath -> FilePath -> Maybe FilePath -> Maybe FilePath -> DatabaseFailure -> String
databaseFailureText busy database place newest labels failure = case failure of
  DatabaseInUse -> case busy of
    BusyToRead -> databaseInUse
    BusyUnderLock -> heldByOtherProgram database <> ", so this command stopped: what it saved before that, if anything, stays saved"
    BusyRestoring copy -> restoreHeldUp database copy
  DatabaseDamaged said -> intercalate "\n" (damaged said)
  DatabaseOfOtherBuild said ->
    intercalate "\n" . recreating database labels $
      "The database " <> database <> " does not have the tables of this hw (" <> said <> "), so another build of hw made it. Use the hw that made it, or move the database aside and create the wallet again"
  DatabaseReadOnly said -> sqliteFailed said
  DatabaseFailed said -> sqliteFailed said
  where
    sqliteFailed said = "SQLite could not use the database " <> database <> " (" <> said <> ")"
    broken = brokenDatabaseDirectory place
    isDamaged said = "The database " <> database <> " is damaged: SQLite cannot read it (" <> said <> ")."
    damaged said = case newest of
      Just backup ->
        [ isDamaged said <> " To put the newest backup in its place, run:",
          "",
          "  hw restoredatabase " <> shellWord backup,
          "",
          "restoredatabase moves the damaged database into the directory " <> broken <> ". hw showbackups shows the other backups."
        ]
      Nothing ->
        [ isDamaged said <> " hw has no backup of it in the directories " <> autoBackupDirectory database <> " and " <> userBackupDirectory database <> ".",
          "",
          "With a backup kept elsewhere, run hw restoredatabase FILE, which moves the damaged database into the directory " <> broken <> ".",
          ""
        ]
          <> recreating database labels "Without one, move the damaged database aside and create the wallet again"

-- | What hw knows when SQLite says that the database file given is busy
-- while this command holds the lock of the commands: no command of hw
-- holds the file, so another program does. hw does not know which. The
-- sentence stands alone in a warning about work that hw does beside a
-- command ('Haskoin.Wallet.Commands.Run.besideCommand'), and starts the
-- failure of a command.
heldByOtherProgram :: FilePath -> String
heldByOtherProgram database = "A program that is not an hw command holds the database " <> database

-- | What restoredatabase says when SQLite finds a file busy as it
-- begins to put the copy given in place of the database given. hw does
-- not know which of the two files is held, nor by whom: SQLite gives one
-- failure for both. A program that is not hw may hold the database. The
-- copy may be held by any program that writes it, and by an hw command
-- of another data directory: one that restores the same copy while that
-- copy is in WAL mode, or one whose database the copy is.
--
-- The restore begins before it changes anything, and a damaged database
-- is not moved before the database that replaces it is whole
-- ('replacingDamaged'). So the sentence can say that nothing was
-- restored. The failure still has no reason: the reason databasebusy is
-- for the lock of the commands alone.
restoreHeldUp :: FilePath -> FilePath -> String
restoreHeldUp database copy =
  "Another program holds the database "
    <> database
    <> " or the copy "
    <> copy
    <> ", which may be an hw command that uses the same copy. Nothing was restored, and the database is as it was"

-- | The ways to create a wallet again when hw cannot read its database
-- and no backup of the database helps, after the start of the sentence
-- that says to move the database aside and to create the wallet again.
-- The lines end that sentence and give the commands.
--
-- With a copy of the labels, there are two ways. importwallet with that
-- copy brings back the portfolios, their labels and their tags, which
-- the mnemonic does not. It runs twice, around a sync: the labels of
-- what the wallet does not have yet wait for the sync to find it. The
-- other way is recover, from the mnemonic. Without a copy of the
-- labels, the mnemonic is the one way, with the steps of a database of
-- an earlier version ('recreateSteps').
recreating :: FilePath -> Maybe FilePath -> String -> [String]
recreating database labelsM start = case labelsM of
  Nothing -> (start <> " from its mnemonic:") : recreateSteps database
  Just labels ->
    [ start <> ":",
      "",
      moveAsideCommand database,
      "",
      "Then, from the newest copy of its labels, which brings back the portfolios, their labels and their tags:",
      "",
      "  hw importwallet " <> shellWord labels,
      "  hw sync",
      "  hw importwallet " <> shellWord labels,
      "",
      "The second importwallet sets the labels of what the sync found. Or, from the mnemonic, which brings back the portfolios that were paid, without their labels:",
      "",
      "  hw recover"
    ]

-- | The newest backup of a database file: the newest copy hw made by
-- itself or the newest one backup wrote, whichever is the later
newestBackup :: FilePath -> IO (Maybe FilePath)
newestBackup = newestCopy databaseCopyTime

-- | The newest copy of the labels of a database file, in the same two
-- directories
newestLabels :: FilePath -> IO (Maybe FilePath)
newestLabels = newestCopy labelCopyTime

-- | The newest copy of one kind of a database file, in the directory of
-- the copies hw makes by itself and in that of the backup command. The
-- function given reads the time of a copy of that kind from the name of
-- a file. A directory that cannot be read holds no copy here: the
-- failure to report is that of the database.
newestCopy :: (FilePath -> FilePath -> Maybe UTCTime) -> FilePath -> IO (Maybe FilePath)
newestCopy timeOf database = do
  found <- forM [autoBackupDirectory database, userBackupDirectory database] $ \directory ->
    rollingFiles directory (timeOf database)
  return . fmap snd . listToMaybe . sortOn (Down . fst) $ concat [copies | Right (copies, _) <- found]

{- The damaged database set aside -}

-- | The words of SQLite on the database file when it is damaged, and
-- nothing when SQLite reads it, or when it is not there. The file is
-- read as hw reads the format version of a database before it opens it,
-- and is not changed.
databaseDamage :: FilePath -> IO (Maybe String)
databaseDamage database = do
  probed <- tryDatabase (checkDatabaseFile database)
  return $ case probed of
    Left (DatabaseDamaged said) -> Just said
    _ -> Nothing

-- | Where restoredatabase moves a damaged database: the directory
-- broken-databases next to the database file given, which is its real
-- file as a message names it ('databasePlace'). For the database of hw,
-- it is ~\/.hw\/broken-databases, unless the database is a link to a
-- file elsewhere: the directory is then next to that file. hw never
-- removes a file there. It is apart from the directories of the
-- backups, whose files restoredatabase reads.
--
-- The directory is next to the real file, and not in the data directory
-- as those of the backups are, so that the move is a rename on one
-- drive whatever the link leads to: it happens at once and whole, or
-- not at all. A user links the database to keep it on another drive,
-- and a move to the data directory would then be a copy across drives,
-- which can stop halfway and needs the room of a second file. The
-- sentences of hw give the directory in full, so the user finds it.
brokenDatabaseDirectory :: FilePath -> FilePath
brokenDatabaseDirectory place = takeDirectory place </> "broken-databases"

-- | The name a damaged database takes in that directory, from the time
-- it is moved: portfolios-2026-11-14T10-05-33.123Z.sqlite. The time
-- keeps two damaged databases apart.
brokenDatabaseName :: FilePath -> UTCTime -> FilePath
brokenDatabaseName database time = takeBaseName database <> "-" <> stampText time <> takeExtension database

-- | Put a new database in the place of a damaged one, which is kept: the
-- function given builds the new database in the file it gets, and
-- answers with what it read there, or with why it could not. Once the
-- new database is whole, the damaged one is moved into
-- 'brokenDatabaseDirectory' and the new one takes its name
-- (@takingPlace@). The answer is what the function read, and where the
-- damaged database is now.
--
-- The first path is the real file of the database as a message names it
-- ('databasePlace'), and the second its real file, which the caller
-- found once ('Haskoin.Wallet.Config.realDatabaseFile'). Every file here
-- is next to the real file: the new database is built there, and every
-- move is a rename inside one drive. A database that is a link stays a
-- link to the same file, and the lock of the commands, which is beside
-- that file, stays the lock of the database.
--
-- The damaged database stays where it is until nothing can fail but the
-- renames. To move it first and fill a new database in its place was
-- turned down: a copy that hw could not read after all, or a copy that
-- another program held, then left the user with an empty database and
-- the damaged one elsewhere. A restore that fails before the renames
-- leaves the damaged database in place.
--
-- The new database is built in a file that this run made, and that no
-- other program can have made ('newFileNextTo'): the name of the
-- database, a number and .tmp. Only that file is ever removed here, with
-- the files SQLite keeps beside it, and only when the restore fails.
-- The build once used the fixed name of the database and .tmp, and
-- removed a file of that name first. A file of that name is not always
-- one of hw: it was the copy to restore itself, when the user had named
-- a backup so, and the restore then deleted the backup with the
-- database damaged. The lock of the commands says who may change the
-- wallet, and not whose file that is. So a file that a restore left
-- when it was killed stays, as what a kill leaves of any file hw
-- writes: the user deletes it.
--
-- The renames end in one of two states ('moveAllOrNone'): the new
-- database has the name of the database, or every file of the damaged
-- one is back where it was, and the failure says so. A rename that
-- fails undoes those before it.
--
-- Before, a rename that failed left the files that had moved in
-- broken-databases. When the new database could not take the name of
-- the database, nothing had that name any more, and the failure said to
-- run restoredatabase again. For a database behind a link, that run was
-- refused at once: the link led to nothing
-- ('Haskoin.Wallet.FileIO.checkFileLink', a refusal that is right, since
-- the drive of the file may not be mounted). When the damaged file
-- itself could not move, its log was in broken-databases already, away
-- from its database.
--
-- A file that cannot be put back either is the one case left where the
-- damaged database is not whole in one place. The failure then gives
-- both reasons, and where each file is and where it belongs
-- ('damagedNotReplaced'), so that the user moves it back and restores
-- again: with the files back, a link leads to its database as before.
--
-- The new database is removed after any failure. To keep it and tell
-- the user to give it the name of the database was turned down: a file
-- moved over a database by hand is what restoredatabase exists to
-- avoid.
--
-- Two ways to place the new database without a moment where nothing has
-- the name of the database were turned down. The first gives the
-- damaged file a second name in broken-databases, as a hard link, and
-- renames the new database over the first one. A drive without hard
-- links, as one of FAT or exFAT, would then never restore. The second
-- swaps the two files in one call of the system (renameat2 with an
-- exchange). Linux alone has it, and hw would need a foreign call for
-- it.
replacingDamaged :: FilePath -> FilePath -> (FilePath -> IO (Either Failure a)) -> IO (Either Failure (a, FilePath))
replacingDamaged place real build =
  systemReason (newFileNextTo real) >>= \case
    Left reason -> return (Left (failureSaying (notStarted reason)))
    Right new -> do
      replaced <- runExceptT (placing new) `onException` removeDatabaseFiles new
      replaced <$ when (isLeft replaced) (removeDatabaseFiles new)
  where
    placing new = do
      held <- ExceptT (build new)
      moved <- withExceptT failureSaying (ExceptT (takingPlace place real new))
      return (held, moved)
    notStarted reason =
      "The file of the new database could not be made in the folder "
        <> takeDirectory real
        <> ": "
        <> reason
        <> ". "
        <> nothingRestored place

-- | Remove the file that 'replacingDamaged' built a database in, with
-- the files SQLite keeps beside a database, those of them that are
-- there. No connection uses them by then. It is a cleanup, which reports
-- no failure: a file that stays is one more file for the user to
-- delete.
removeDatabaseFiles :: FilePath -> IO ()
removeDatabaseFiles file = forM_ ["-wal", "-shm", ""] $ \suffix ->
  ignoringFailure (removeFile (file <> suffix))

-- | What ends the failure of a restore over a damaged database that
-- left every file where it found it, given the database as a message
-- names it
nothingRestored :: FilePath -> String
nothingRestored place = "Nothing was restored, and the damaged database " <> place <> " is where it was"

-- | Move the damaged database out of the way, into
-- 'brokenDatabaseDirectory', and give its name to the new database,
-- which is whole in the file given last. The answer is where the
-- damaged database is now, or why the new one is not in its place. The
-- first path names the database, and the second is its real file, which
-- is the one that moves: a link to it stays where it is.
--
-- The files SQLite keeps beside a database, its write-ahead log and the
-- index of that log, go with it under the same name, and go first. A
-- crash in between then leaves the damaged database in place without
-- them, and never a log without its database, which SQLite would apply
-- to the next database made there. The new database comes last.
--
-- That holds for a crash alone. A move that fails is undone with those
-- before it ('moveAllOrNone'): the answer then says that the damaged
-- database is where it was, or names each file that could not be put
-- back ('damagedNotReplaced').
takingPlace :: FilePath -> FilePath -> FilePath -> IO (Either String FilePath)
takingPlace place real new = do
  time <- getCurrentTime
  let directory = brokenDatabaseDirectory place
      moved = directory </> brokenDatabaseName place time
  prepared <- systemReason $ do
    privateDirectory directory
    taken <- doesPathExist moved
    if taken
      then return (Left "a file has that name already")
      else Right <$> filterM (doesFileExist . fst) [(real <> suffix, moved <> suffix) | suffix <- ["-wal", "-shm", ""]]
  case join prepared of
    Left reason -> return (Left (notMovedTo moved <> ": " <> reason <> ". " <> nothingRestored place))
    Right aside ->
      moveAllOrNone (aside <> [(new, real)]) >>= \case
        Left stopped -> return (Left (damagedNotReplaced place new moved stopped))
        Right () -> Right moved <$ syncDirectory (takeDirectory real)

-- | What starts the failure of a damaged database that could not go to
-- the path given, in broken-databases
notMovedTo :: FilePath -> String
notMovedTo moved = "The damaged database could not be moved to " <> moved

-- | Why a new database is not in the place of a damaged one, from the
-- moves that stopped: the database as a message names it, the file of
-- the new database, and where the damaged one was to go.
--
-- With every file put back, the sentence says that the damaged database
-- is where it was. Else it gives the reason of the move that failed and
-- the reason of the file that could not be put back, then each file
-- that is still in broken-databases with the path it belongs at, in the
-- order to move them back: the database before its log.
--
-- The paths were free when hw stopped, and may not be when the user
-- moves the files: a command that finds no database starts a new one at
-- its place. So the sentence first has every other hw command stopped,
-- and has the files moved only when every place is free. A check of each
-- file at its own move would not do: with a new database at the place of
-- the damaged one, the database would stay and its log would still go
-- beside the new one. When a place is taken, what is left of the sentence
-- is right: restoredatabase restores into the database that it finds.
--
-- A file is named in the folder of the database as a message names it,
-- and not by its real path, which has every link of its folders
-- followed ('databasePlace'). Both lead to one file.
damagedNotReplaced :: FilePath -> FilePath -> FilePath -> MovesStopped -> String
damagedNotReplaced place new moved (MovesStopped (from, _) reason putBack) =
  failed <> ": " <> reason <> ". " <> case putBack of
    Nothing -> nothingRestored place
    Just (why, standing) ->
      "hw then could not put back every file of the damaged database: "
        <> why
        <> ". Nothing was restored. Stop every other hw command first. If every place named here is free, move "
        <> intercalate ", then " [to <> " back to " <> named file | (file, to) <- standing]
        <> ". Then run restoredatabase again"
  where
    failed
      | from == new = "The new database could not take the place of the damaged one"
      | otherwise = notMovedTo moved
    named file = takeDirectory place </> takeFileName file

-- | Why 'moveAllOrNone' stopped: the move that failed, as its two
-- paths, and the reason of the system. Then nothing when every move
-- made before it was undone, or else the reason of the system for the
-- first file that could not be put back, with the moves that still
-- stand, the last one made first.
data MovesStopped = MovesStopped !(FilePath, FilePath) !String !(Maybe (String, [(FilePath, FilePath)]))
  deriving (Eq, Show)

-- | Rename each file to the path given with it, in the order of the
-- list: all of them, or none. When a rename fails, those made before it
-- are undone, the last one first, and the answer says what failed
-- (the type t'MovesStopped'). A rename takes the place of a file that
-- has the new name, as that of the system does.
--
-- The undoing stops at the first file that cannot be put back, and
-- leaves the moves made before that one as they are. The caller gives
-- a log before its database. The database then comes back before its
-- log, and a log never comes back to a place that its database did not
-- come back to.
--
-- The exception of a signal that ends hw, Ctrl-C or a kill
-- ("Haskoin.Wallet.Main"), is held while the files move: hw then ends
-- once they are all moved, or all back, and not between two renames.
-- The renames take no time that a user would wait for.
moveAllOrNone :: [(FilePath, FilePath)] -> IO (Either MovesStopped ())
moveAllOrNone = mask_ . moving []
  where
    -- The moves made so far, the last one first, then those to make
    moving _ [] = return (Right ())
    moving made (move@(from, to) : rest) =
      systemReason (renameFile from to) >>= \case
        Right () -> moving (move : made) rest
        Left reason -> Left . MovesStopped move reason <$> puttingBack made
    puttingBack [] = return Nothing
    puttingBack standing@((from, to) : earlier) =
      systemReason (renameFile to from) >>= \case
        Right () -> puttingBack earlier
        Left reason -> return (Just (reason, standing))

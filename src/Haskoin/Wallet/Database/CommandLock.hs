{-# LANGUAGE LambdaCase #-}

-- | The lock of the commands: one command that may change the wallet
-- runs at a time, from before its first effect to after its last write.
--
-- SQLite cannot give that by itself. Its write lock lasts for one
-- transaction, and a command of hw is several: it makes the tables,
-- writes a journal, runs, copies the database, and a command that sends
-- saves the transaction it signed before it hands it to the network
-- ('Haskoin.Wallet.Commands.Run.keepSoFar'). Between two transactions
-- nothing held the database, and another command that waited for it ran
-- whole in that instant. A command that sent could then answer that the
-- database was busy after the network took its transaction.
--
-- So the commands share a second lock, which a command keeps across its
-- transactions: an advisory lock of the system on a file beside the
-- database ('lockFileOf'). The transactions of SQLite stay inside it,
-- and only save. The order is always the same, this lock and then
-- SQLite, and a process takes this lock once for a hold: a command
-- cannot wait for itself.
--
-- What the system gives:
--
-- * The lock ends with the process, however it ends: an error, Ctrl-C,
--   a kill, a power loss. No command finds a lock that nothing holds,
--   and there is nothing to clean. So the file is never deleted: to
--   delete it while a command waits for it would let two commands in.
--
-- * The lock is of the open file, not of the process: a program that hw
--   starts would hold it too if it had the file open, and would keep it
--   after hw ended. The file is opened so that the system closes it in
--   every program hw starts (@openLockFile@).
--
-- * It is advisory. A program that is not hw does not take it, and only
--   the lock of SQLite stops that program, for one transaction
--   (the type t'Haskoin.Wallet.Database.Failure.Busy').
--
-- hw takes the lock in few places, and the code of a command never
-- does. "Haskoin.Wallet.Main" takes it for the whole work of a command
-- that may change the wallet, and for the short work that a command
-- which only reads needs before it reads. A command of the indexer
-- holds it there while the database is opened, and not for its run,
-- since it may wait on its user and download for minutes. startindexer
-- reads the accounts of the wallet in that hold, and is the one command
-- that takes the lock a second time: for its last step, the write of
-- the accounts that the indexer follows
-- ("Haskoin.Wallet.Commands.Indexer").
--
-- A lock inside SQLite was turned down. Its exclusive locking mode
-- keeps the lock from one transaction to the next, and keeps the readers
-- out too, which must answer beside a sync. One transaction for a whole
-- command would undo, on a failure after the sending, the record of a
-- transaction that is on the network.
module Haskoin.Wallet.Database.CommandLock
  ( lockFileOf,
    LockWait (..),
    NotHeld (..),
    holdingCommandLock,
    underCommandLock,
    notHeldFailure,
    lockUnusable,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, onException)
import Control.Monad (join)
import Data.Bifunctor (first)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hTryLock)
import Haskoin.Wallet.Config (Config, realDatabaseFile)
import Haskoin.Wallet.Database (busyTimeout, databaseInUse)
import Haskoin.Wallet.Failure (Failure, Reason (DatabaseBusy), failureBecause, failureSaying)
import Haskoin.Wallet.FileIO (systemReason)
import System.IO (Handle, hClose)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadWrite), closeFd, defaultFileFlags, fdToHandle, openFd)

-- | The lock file of a database file, which must be its real file
-- ('realDatabaseFile'): beside it, with .lock added to its name. Two
-- data directories that link to one database then share one lock, and
-- the lock stays with the database when a link changes.
lockFileOf :: FilePath -> FilePath
lockFileOf database = database <> ".lock"

-- | How long hw waits for the lock when another command holds it
data LockWait
  = -- | As long as a command waits for another one, 'busyTimeout': for
    -- work that must be done
    WaitForCommands
  | -- | Not at all: for work that a command which only reads does beside
    -- its answer, and leaves to the next command when it cannot
    TryOnce
  deriving (Eq, Show)

-- | Why hw does not hold the lock of the commands
data NotHeld
  = -- | Another command of hw holds it, and still did at the end of the
    -- wait: the work did not start
    HeldByCommand
  | -- | The lock file could not be opened or locked, for the reason of
    -- the system. The work did not start: hw never runs it without the
    -- lock.
    LockUnusable !String
  deriving (Eq, Show)

-- | Run the work while this process holds the lock of the commands of a
-- database, given by its real file. The lock is released when the work
-- ends, however it ends. Without the lock, the work does not run, and
-- the answer says why (the type t'NotHeld').
--
-- A signal that ends hw during the wait ends it at once: the wait
-- sleeps between its tries, and the exception of the signal stops a
-- sleep ("Haskoin.Wallet.Main"). The work then never starts. The wait
-- inside SQLite that this one replaces was a foreign call, which a
-- signal did not stop before its three seconds were over.
holdingCommandLock :: LockWait -> FilePath -> IO a -> IO (Either NotHeld a)
holdingCommandLock wait database work =
  bracket (systemReason (openLockFile (lockFileOf database))) (mapM_ hClose) $ \case
    Left reason -> return (Left (LockUnusable reason))
    Right file ->
      systemReason (lockedWithin wait file) >>= \case
        Left reason -> return (Left (LockUnusable reason))
        Right False -> return (Left HeldByCommand)
        Right True -> Right <$> work

-- | Open the lock file, and create it when it is missing, for its owner
-- alone. What it holds is never changed: only its lock counts.
--
-- The system closes the file in a program that hw starts, the pager or
-- systemctl (close-on-exec). The lock is of the open file, which such a
-- program would share, and would keep locked after hw ended. A file
-- that GHC opens by itself stays open there, so the file is opened
-- through the system call.
openLockFile :: FilePath -> IO Handle
openLockFile file = do
  descriptor <- openFd file ReadWrite defaultFileFlags {creat = Just 0o600, cloexec = True, noctty = True}
  fdToHandle descriptor `onException` closeFd descriptor

-- | Take the lock of an open lock file, and say whether hw has it. A
-- lock that another command holds is tried again after each short
-- sleep, until the wait is over. The time is read from a clock that
-- never goes back, so a change of the time of the computer neither cuts
-- the wait nor stretches it. The lock is tried once more after the last
-- sleep, however late hw woke up.
lockedWithin :: LockWait -> Handle -> IO Bool
lockedWithin TryOnce file = hTryLock file ExclusiveLock
lockedWithin WaitForCommands file = do
  started <- getMonotonicTimeNSec
  let deadline = started + fromIntegral busyTimeout * 1000000
      trying = do
        taken <- hTryLock file ExclusiveLock
        now <- getMonotonicTimeNSec
        if taken || now >= deadline
          then return taken
          else threadDelay pauseMicroseconds >> trying
  trying
  where
    -- Short enough that a command which follows another one starts as
    -- the first one ends, long enough that a wait costs nothing
    pauseMicroseconds = 10000

-- | Run work on the database of hw under the lock of the commands,
-- which hw waits for as a command does, and answer with the failure of
-- a lock that hw did not get ('notHeldFailure'). It is how hw takes the
-- lock for work that must be done: the whole work of a command that may
-- change the wallet, what a command which only reads prepares, and
-- what a command of the indexer does before its run
-- ("Haskoin.Wallet.Main").
--
-- A process holds the lock once at a time: work under the lock must not
-- ask for it again. The system would refuse the second hold as one of
-- another command, and GHC refuses to open the file twice.
underCommandLock :: Config -> IO (Either Failure a) -> IO (Either Failure a)
underCommandLock cfg work =
  join . first (notHeldFailure database) <$> holdingCommandLock WaitForCommands database work
  where
    database = realDatabaseFile cfg

-- | The failure of a command that did not get the lock of the commands
-- of the database file given, and did nothing before it asked for it. A
-- lock that another command holds is the one failure with the reason
-- 'DatabaseBusy' that a command which may change the wallet gives: the
-- command did nothing, so a program runs it again later.
--
-- It is not the failure of a step that follows other work: startindexer
-- asks for the lock a last time once its index may be set up, and says
-- then what stays done ("Haskoin.Wallet.Commands.Indexer").
notHeldFailure :: FilePath -> NotHeld -> Failure
notHeldFailure database = \case
  HeldByCommand -> failureBecause DatabaseBusy databaseInUse
  LockUnusable reason -> failureSaying (lockUnusable database reason <> "the command did not run")

-- | What hw says of the lock file of a database file that it could not
-- open or lock, with the reason of the system, up to what hw did not do
-- for want of the lock: the caller ends the sentence with that. hw never
-- does without the lock what the lock is for.
lockUnusable :: FilePath -> String -> String
lockUnusable database reason =
  "The lock file "
    <> lockFileOf database
    <> " could not be opened: "
    <> reason
    <> ". It keeps two commands from changing the wallet at the same time, so "

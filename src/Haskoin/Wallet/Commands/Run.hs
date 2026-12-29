{-# LANGUAGE OverloadedStrings #-}

-- | Running a command: its transaction of the database, and what hw does by
-- itself beside it.
--
-- A command that may change the database is one transaction of it
-- ('runDBResponse'). One that fails leaves the database as it was, and
-- answers with its error. send and sendall are the one exception: each
-- keeps the transaction it signed before it sends it ('keepSoFar'). A
-- command that only reads the database is one transaction too, which
-- takes no lock and reads what was last committed ('readDBResponse'): it
-- answers while another command holds the database. A command that
-- needs no database only turns its failure into an answer
-- ('runResponse').
--
-- What hw does by itself after a command, a copy of the database or the
-- journal it keeps, runs in a transaction of its own ('afterCommand'). It
-- only warns when it fails: the command is done by then, and its answer
-- stands.
--
-- No other command of hw changes the database during any of this, in a
-- transaction or between two of them: "Haskoin.Wallet.Main" holds the
-- lock of the commands from before the first transaction of a command
-- to after the last ("Haskoin.Wallet.Database.CommandLock"). Nothing
-- here takes that lock. A transaction still takes the write lock of
-- SQLite, which keeps out a program that is not hw while it lasts.
module Haskoin.Wallet.Commands.Run
  ( afterCommand,
    besideCommand,
    WhenBusy (..),
    runDBResponse,
    runDBOn,
    readDBResponse,
    keepSoFar,
    runResponse,
    answered,
  )
where

import Control.Exception (displayException)
import Control.Monad (join, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.Trans.Class (lift)
import Data.Either (isLeft)
import Database.Persist.Sqlite (transactionSave, transactionUndo)
import Haskoin.Wallet.Cli.Listing (readOnce)
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Cli.Wrap (warn)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Failure (Busy (..), catchDatabaseFailure, databaseFailureExplained, heldByOtherProgram)
import Haskoin.Wallet.Failure (Failure, failureText)
import UnliftIO.Exception (tryAny)

-- | Run what hw does by itself after a command, in a transaction of its
-- own: a copy (@automaticCopy@), or the journal it keeps
-- (@keepJournal@). A failure is told on stderr and stops nothing, since
-- the command is done. The warning starts with the first text, which
-- says what was not done. Then comes the reason. It ends by saying that
-- the command is done, and with the second text, which says what to run
-- to do it now.
--
-- The command still holds the lock of the commands here, so no other
-- command of hw can take the database between the command and this
-- work, as one could before that lock.
afterCommand :: String -> String -> Config -> ExceptT Failure (DB IO) () -> IO ()
afterCommand notDone whatToRun =
  besideCommand notDone WaitThenWarn ("The command itself is done. " <> whatToRun)

-- | What the work hw does by itself beside a command does when SQLite
-- says that the database is busy ('besideCommand'). The caller holds
-- the lock of the commands, so it is a program that is not hw that
-- holds the file.
data WhenBusy
  = -- | Wait 'busyTimeout' for the other program, as a command does.
    -- When it still holds the database then, warn that the work was not
    -- done.
    WaitThenWarn
  | -- | Do not wait, and leave the work undone without a word. It is for
    -- the work beside a command that only reads, which must answer at
    -- once and on its own output alone.
    LeaveAtOnce

-- | Run what hw does by itself beside a command, in a transaction of its
-- own, under the lock of the commands, which the caller holds. It is the
-- work of 'afterCommand', and of the journal hw writes before a command
-- when the file is missing or behind the configuration
-- ('Haskoin.Wallet.Commands.Journal.journalBeforeCommand').
--
-- A failure is told on stderr and stops nothing: the user asked for the
-- command, not for this. The warning starts with the first text, which
-- says what was not done. Then comes the reason. It ends with the third
-- text, which says what this means for the command and what to run. A
-- database that a program which is not hw holds is waited for and then
-- told in the same way ('heldByOtherProgram'), or left at once without
-- a warning, as the second argument says.
besideCommand :: String -> WhenBusy -> String -> Config -> ExceptT Failure (DB IO) () -> IO ()
besideCommand notDone whenBusy whatNow cfg action = do
  made <- tryAny . tryDatabase . holding $ runExceptT action
  case (made, whenBusy) of
    (Left failure, _) -> notDoneFor (displayException failure)
    -- The failure of a command would say that the command stopped
    (Right (Left DatabaseInUse), WaitThenWarn) -> notDoneFor (heldByOtherProgram (databaseFile cfg))
    (Right (Left DatabaseInUse), LeaveAtOnce) -> return ()
    (Right (Left failure), _) -> notDoneFor . failureText =<< databaseFailureExplained BusyUnderLock cfg failure
    (Right (Right outcome), _) -> either (notDoneFor . failureText) return outcome
  where
    notDoneFor reason = warn (notDone <> " " <> reason <> ". " <> whatNow)
    holding = case whenBusy of
      WaitThenWarn -> runDB cfg
      LeaveAtOnce -> runDBAtOnce cfg

-- | Run a command in one transaction of the database. What a command
-- wrote before it failed is undone, back to where it last called
-- 'keepSoFar', if it did.
--
-- The command is one that may change the wallet, so it runs under the
-- lock of the commands, which "Haskoin.Wallet.Main" holds for all its
-- work: no other command of hw changes the database meanwhile, at a
-- 'keepSoFar' either. SQLite that says the database is busy then means
-- a program that is not hw, and the failure has no reason
-- ('BusyUnderLock').
runDBResponse :: Config -> ExceptT Failure (DB IO) Response -> IO Response
runDBResponse cfg action = answered <$> runDBOn BusyUnderLock cfg (runDB cfg) action

-- | Run a command that only reads the database, in one transaction that
-- takes no lock and refuses every write ('readOnce'). The command does
-- not wait for another one that holds the database, and answers with
-- what was last committed. A listing reads the same way
-- ("Haskoin.Wallet.Cli.Listing"). The command must be one that
-- 'Haskoin.Wallet.Cli.Command.onlyReads' names, since hw opens the
-- database to write before any other command alone.
readDBResponse :: Config -> ExceptT Failure (DB IO) Response -> IO Response
readDBResponse cfg action = answered <$> readOnce cfg action

-- | Run a command in one transaction of the database, as 'runDBResponse'
-- does, on the connection that the function given opens: its answer, or
-- its failure. What it wrote before it failed is undone. A failure of
-- SQLite is a failure of the command too, which says what to do
-- ('catchDatabaseFailure'), and a busy SQLite is what the first argument
-- says it is to this command (the type t'Busy').
--
-- It is there for restoredatabase, whose connection also reads a copy of
-- the database ('runDBWithAttached'), and whose answer needs more than
-- its transaction when it replaces a damaged database.
runDBOn :: Busy -> Config -> (DB IO (Either Failure a) -> IO (Either Failure a)) -> ExceptT Failure (DB IO) a -> IO (Either Failure a)
runDBOn busy cfg run action =
  fmap join . catchDatabaseFailure busy cfg . run $ do
    answer <- runExceptT action
    when (isLeft answer) transactionUndo
    return answer

-- | Keep what the command wrote so far, whatever happens next: a failure
-- after this point undoes only what was written after it.
--
-- A command is one transaction of the database, so that a failure leaves
-- no trace. send and sendall need one exception (@prepareSignSend@). Each
-- signs a transaction, then hands it to the network, and the second step
-- can fail after the transaction left the computer, or be interrupted
-- while the store waits for its nodes. The signed transaction must be in
-- the wallet by then, with its coins locked, as it is between signtx and
-- broadcast. So the command ends its transaction of the database here,
-- and goes on in a new one, which asks for the write lock of SQLite as
-- it begins (persistent's @transactionSave@ commits, then begins as
-- 'Haskoin.Wallet.Database.runDB' does).
--
-- Between the two, SQLite holds nothing. No other command of hw can
-- come in there: this command keeps the lock of the commands across its
-- transactions ("Haskoin.Wallet.Database.CommandLock"), and before that
-- lock a switch or a sync that waited ran whole in that instant. A
-- program that is not hw takes no such lock, and can still take the
-- database file there. This command then waits for it as for any
-- program, and fails with no reason when the wait is too long
-- ('BusyUnderLock'), with what it kept still kept: the answer does not
-- say to try again, since the transaction may be on the network. For
-- that program alone, nothing after this point may count on what the
-- command read before it: the command reads again what it goes on with,
-- and it keeps the portfolio it works in, which it settled when it
-- started ('Haskoin.Wallet.Commands.Scope.workplaceOf').
keepSoFar :: ExceptT Failure (DB IO) ()
keepSoFar = lift transactionSave

-- | Run a command that needs no database
runResponse :: ExceptT Failure IO Response -> IO Response
runResponse action = answered <$> runExceptT action

-- | The answer of a command, or its failure as an answer
answered :: Either Failure Response -> Response
answered = either ResponseError id

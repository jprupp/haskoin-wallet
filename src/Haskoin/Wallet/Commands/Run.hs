{-# LANGUAGE OverloadedStrings #-}

-- | Running a command: its transaction of the database, and what hw does by
-- itself beside it.
--
-- A command that may change the database is one transaction of it, which
-- no other command changes meanwhile ('runDBResponse'). One that fails
-- leaves the database as it was, and answers with its error. send and
-- sendall are the one exception: each keeps the transaction it signed
-- before it sends it ('keepSoFar'). A command that only reads the
-- database is one transaction too, which takes no lock and reads what was
-- last committed ('readDBResponse'): it answers while another command
-- holds the database. A command that needs no database only turns its
-- failure into an answer ('runResponse').
--
-- What hw does by itself after a command, a copy of the database or the
-- journal it keeps, runs in a transaction of its own ('afterCommand'). It
-- only warns when it fails: the command is done by then, and its answer
-- stands.
module Haskoin.Wallet.Commands.Run
  ( afterCommand,
    besideCommand,
    WhenHeld (..),
    runDBResponse,
    runDBResponseOn,
    readDBResponse,
    keepSoFar,
    runResponse,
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
import Haskoin.Wallet.Database.Failure (catchDatabaseFailure, databaseFailureExplained)
import Haskoin.Wallet.Failure (Failure, failureText)
import UnliftIO.Exception (tryAny)

-- | Run what hw does by itself after a command, in a transaction of its
-- own, which holds the database: a copy (@automaticCopy@), or the journal
-- it keeps (@keepJournal@). A failure is told on stderr and stops
-- nothing, since the command is done. The warning starts with the first
-- text, which says what was not done. Then comes the reason: the second
-- text when another hw held the database for too long. It ends by saying
-- that the command is done, and with the third text, which says what to
-- run to do it now.
afterCommand :: String -> String -> String -> Config -> ExceptT Failure (DB IO) () -> IO ()
afterCommand notDone databaseTaken whatToRun =
  besideCommand notDone (WaitThenWarn databaseTaken) ("The command itself is done. " <> whatToRun)

-- | What the work hw does by itself beside a command does when another
-- hw command holds the database ('besideCommand')
data WhenHeld
  = -- | Wait 'busyTimeout' for the other command, as a command does. When
    -- it still holds the database then, warn that the work was not done,
    -- with this text as the reason.
    WaitThenWarn !String
  | -- | Do not wait, and leave the work undone without a word. It is for
    -- the work beside a command that only reads, which must answer at
    -- once and on its own output alone while a sync runs.
    LeaveAtOnce

-- | Run what hw does by itself beside a command, in a transaction of its
-- own, which holds the database. It is the work of 'afterCommand', and
-- of the journal hw writes before a command when the file is missing or
-- behind the configuration
-- ('Haskoin.Wallet.Commands.Journal.journalBeforeCommand').
--
-- A failure is told on stderr and stops nothing: the user asked for the
-- command, not for this. The warning starts with the first text, which
-- says what was not done. Then comes the reason. It ends with the third
-- text, which says what this means for the command and what to run. A
-- database that another hw holds is waited for and then told in the same
-- way, or left at once without a warning, as the second argument says.
besideCommand :: String -> WhenHeld -> String -> Config -> ExceptT Failure (DB IO) () -> IO ()
besideCommand notDone whenHeld whatNow cfg action = do
  made <- tryAny . tryDatabase . holding $ runExceptT action
  case (made, whenHeld) of
    (Left failure, _) -> notDoneFor (displayException failure)
    (Right (Left DatabaseInUse), WaitThenWarn databaseTaken) -> notDoneFor databaseTaken
    (Right (Left DatabaseInUse), LeaveAtOnce) -> return ()
    (Right (Left failure), _) -> notDoneFor . failureText =<< databaseFailureExplained cfg failure
    (Right (Right outcome), _) -> either (notDoneFor . failureText) return outcome
  where
    notDoneFor reason = warn (notDone <> " " <> reason <> ". " <> whatNow)
    holding = case whenHeld of
      WaitThenWarn _ -> runDB cfg
      LeaveAtOnce -> runDBAtOnce cfg

-- | Run a command in one transaction of the database, which no other
-- command changes meanwhile, except at a 'keepSoFar'. What a command
-- wrote before it failed is undone, back to where it last called
-- 'keepSoFar', if it did.
runDBResponse :: Config -> ExceptT Failure (DB IO) Response -> IO Response
runDBResponse cfg = runDBResponseOn cfg (runDB cfg)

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
-- does, on the connection that the function given opens. It is
-- there for restoredatabase, whose connection also reads a copy of the
-- database ('runDBWithAttached'). A failure of SQLite is an answer too,
-- which says what to do ('catchDatabaseFailure').
runDBResponseOn :: Config -> (DB IO (Either Failure Response) -> IO (Either Failure Response)) -> ExceptT Failure (DB IO) Response -> IO Response
runDBResponseOn cfg run action = do
  result <- catchDatabaseFailure cfg . run $ do
    answer <- runExceptT action
    when (isLeft answer) transactionUndo
    return answer
  return $ answered (join result)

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
-- and goes on in a new one, which asks for the lock of the database as
-- it begins (persistent's @transactionSave@ commits, then begins as
-- 'Haskoin.Wallet.Database.runDB' does).
--
-- Between the two, nothing holds the database. Another command that
-- waits for it can take it in that instant and run whole, a switch or a
-- sync for instance. This command then waits for it as any command
-- does, and fails with 'Haskoin.Wallet.Database.DatabaseInUse' when the
-- wait is too long, with what it kept still kept. So nothing after this
-- point may count on what the command read before it: the command
-- reads again what it goes on with, and it keeps the portfolio it works
-- in, which it settled when it started
-- ('Haskoin.Wallet.Commands.Scope.workplaceOf').
keepSoFar :: ExceptT Failure (DB IO) ()
keepSoFar = lift transactionSave

-- | Run a command that needs no database
runResponse :: ExceptT Failure IO Response -> IO Response
runResponse action = answered <$> runExceptT action

-- | The answer of a command, or its failure as an answer
answered :: Either Failure Response -> Response
answered = either ResponseError id

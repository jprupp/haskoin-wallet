{-# LANGUAGE FlexibleContexts #-}

-- | The failure of a command: why hw did not do what it was asked.
--
-- A failure is made where hw finds that it cannot go on, often deep in a
-- command: a prompt whose input ended, a store that is down, a row that
-- is missing. From there it travels to the answer of the command, which
-- shows its sentence ("Haskoin.Wallet.Cli.Response"). On the way, code
-- may catch it and go on, or put other words around its sentence.
--
-- The failure is a type of its own (the type t'Failure'), and not the
-- sentence alone, so that what hw knows of a failure where it is made
-- stays with it up to the answer. A plain text would leave the answer to
-- read the kind of a failure out of its English sentence. A note kept
-- beside the command would go stale when a failure is caught and the
-- command goes on. So everything a failure holds is a field of this
-- type, and code that changes the words of a failure keeps the rest of
-- it ('reworded').
--
-- Where the type is used, and where a plain text stays:
--
-- * Every action that may fail a command runs in @ExceptT@ t'Failure':
--   the commands, the questions to the user, the work on the database,
--   the questions to the store, the sync. A function of @IO@ that runs
--   such an action to its end answers @Either@ t'Failure', and so does
--   the row that a sync keeps for a network whose store failed.
--
-- * Code that only checks or reads a value answers @Either String@, with
--   the sentence alone: a parser, the check of an amount or of an
--   address, the reader of a file. It makes no failure of a command by
--   itself. The command that calls it does, with 'orFail'. So a pure
--   function stays free of this module, and reads in a test as the
--   sentence it answers.
--
-- * The store has failures of its own, told apart by their constructors
--   ("Haskoin.Wallet.Store"). Each becomes a t'Failure' where a command
--   meets it.
module Haskoin.Wallet.Failure
  ( Failure,
    failureSaying,
    failureText,
    reworded,
    failWith,
    orFail,
  )
where

import Control.Monad.Except (MonadError, throwError)
import Data.String (IsString (..))

-- | Why a command failed. It holds the sentence the user reads, which
-- ends without a full stop when it is one sentence: the answer adds
-- nothing to it.
--
-- Its constructor stays in this module. A failure is made with
-- 'failureSaying', or written as a text between quotes, and its sentence
-- is changed with 'reworded': a field added here then needs no change
-- where failures are made or passed on.
--
-- Two failures are equal when they hold the same.
newtype Failure = Failure
  { -- | The sentence of a failure, as the user reads it
    failureText :: String
  }
  deriving (Eq, Show)

-- | A sentence between quotes is the failure that says it, so that a
-- failure with fixed words reads as its sentence in the code
instance IsString Failure where
  fromString = failureSaying

-- | The failure that says the sentence given
failureSaying :: String -> Failure
failureSaying = Failure

-- | A failure with its sentence changed by the function given, and the
-- rest of it kept. It is how code puts words around the failure of a
-- step: what the step was for, or what the user does next.
reworded :: (String -> String) -> Failure -> Failure
reworded change failure = failure {failureText = change (failureText failure)}

-- | Fail with the sentence given. A failure that is a value already is
-- thrown as it is, with @throwError@.
failWith :: (MonadError Failure m) => String -> m a
failWith = throwError . failureSaying

-- | The value that code which only checks or reads answered, or the
-- failure that says its sentence. It is the one way from @Either String@
-- into an action that may fail a command.
orFail :: (MonadError Failure m) => Either String a -> m a
orFail = either failWith return

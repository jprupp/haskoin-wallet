{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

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
-- Beside its sentence, a failure holds its reason, when it has one (the
-- type t'FailureKind'). The sentence is for a person. The reason is for
-- a program that runs hw and must act on a failure, as a desktop
-- application does: it offers the setup when hw is not set up, tries a
-- read again when the database is busy, and offers a sync when a
-- statement needs one. The --json answer gives the reason as one word
-- ('reasonWord', 'serverReasonWord'), so that no program matches the
-- sentence, which hw is then free to change.
--
-- The reasons are a closed and short list. A failure gets one only
-- where the code that makes it knows it for a fact, and only where a
-- program would act on it: every other failure has none, and a program
-- shows its sentence. A reason is never worked out from a sentence.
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
--   sentence it answers. The one exception is pure code that refuses for
--   a reason: only it knows the reason, so it answers @Either@
--   t'Failure', as the statements and the payment confirmation of report
--   do ("Haskoin.Wallet.Report.Statement"), and the check of the version
--   of a database ("Haskoin.Wallet.Database.Migration").
--
-- * The store has failures of its own, told apart by their constructors
--   ("Haskoin.Wallet.Store"). Each becomes a t'Failure' where a command
--   meets it.
module Haskoin.Wallet.Failure
  ( Failure,
    failureSaying,
    failureBecause,
    serverFailure,
    failureText,
    failureKind,
    reworded,
    failWith,
    failBecause,
    orFail,
    FailureKind (..),
    Reason (..),
    ServerReason (..),
    reasonWord,
    serverReasonWord,
  )
where

import Control.Monad.Except (MonadError, throwError)
import Data.String (IsString (..))
import Data.Text (Text)
import Haskoin.Wallet.Network (AnyNetwork)

-- | Why a command failed. It holds the sentence the user reads, which
-- ends without a full stop when it is one sentence: the answer adds
-- nothing to it. It holds the reason of the failure too, when the code
-- that made it knew one (the type t'FailureKind').
--
-- Its constructor stays in this module. A failure is made with
-- 'failureSaying', 'failureBecause' or 'serverFailure', or written as a
-- text between quotes, and its sentence is changed with 'reworded': a
-- field added here then needs no change where failures are made or
-- passed on.
--
-- Two failures are equal when they hold the same.
data Failure = Failure
  { -- | The sentence of a failure, as the user reads it
    failureText :: !String,
    -- | What hw knows of a failure beside its sentence
    failureKind :: !FailureKind
  }
  deriving (Eq, Show)

-- | What hw knows of a failure beside its sentence: the reason a program
-- acts on, if the failure has one. The three cases are apart because a
-- failure of the server of a network comes with that network: a command
-- over several networks fails with the failure of one of them, and the
-- program must learn which without reading the sentence.
data FailureKind
  = -- | Nothing: a program shows the sentence. Most failures are of
    -- this kind, as every refusal of a command about its own arguments.
    NoReason
  | -- | A reason that is about hw, its files or its user
    Because !Reason
  | -- | A reason that is about the server of the network given
    OfServer !ServerReason !AnyNetwork
  deriving (Eq, Show)

-- | Why a command failed, when the reason is about hw, its files or its
-- user. Each value is there because a program does something else on it
-- than show the sentence, and is one word in a --json answer
-- ('reasonWord').
data Reason
  = -- | hw has no configuration file, for certain: the user runs plain hw
    -- first
    NotSetUp
  | -- | The configuration file is there and hw refuses what it holds, or
    -- hw cannot read it or reach it, and it may well be there: a setup
    -- would not help
    InvalidConfig
  | -- | Another command holds the database: the same command works later
    DatabaseBusy
  | -- | The database is of another format version than this hw reads, or
    -- of another build of hw: this hw cannot use it
    DatabaseIncompatible
  | -- | SQLite cannot read the database file: the sentence names the way
    -- to restore a backup
    DatabaseDamaged
  | -- | The command names a network that the configuration hides
    HiddenNetwork
  | -- | The command needs the chain, and the networks it is about have no
    -- server
    NoServer
  | -- | The input ended before the answer to a question, or the user left
    -- the question: nothing was done
    Cancelled
  | -- | The user answered no to a question: nothing was done
    Declined
  | -- | The wallet is behind what the command needs, and a plain sync
    -- brings it there
    SyncFirst
  | -- | The command names a portfolio with --in-wallet and --in-portfolio,
    -- and the database has no such portfolio: no wallet with that
    -- fingerprint, or no portfolio at that index in it. A program reads
    -- the portfolios again.
    UnknownPortfolio
  | -- | The command names a portfolio with --in-wallet and --in-portfolio,
    -- and something else that this portfolio does not have: an address,
    -- a coin or a transaction of another portfolio, a contact, a
    -- transaction that the portfolio does not pay, or something that no
    -- wallet of the database has. A program asks its user for another
    -- one, or shows the portfolio that has it.
    NotInPortfolio
  deriving (Eq, Show, Enum, Bounded)

-- | Why the server of a network failed a command, where hw knows it for
-- a fact. A failure of a server that fits none of these has no reason:
-- an address with no store, a redirect, an answer that hw refuses.
data ServerReason
  = -- | hw could not reach the server, the server gave no answer, or
    -- what answered is no store: an error page, a text that is no JSON
    ServerDown
  | -- | The store answers, and cannot serve now: it says that it is not
    -- healthy, that it still loads its unconfirmed transactions or that
    -- it is busy, its chain ends below the block the wallet synced to, or
    -- its chain changed during the sync. The same command may work later.
    ServerNotReady
  | -- | The store says that it serves another network
    WrongNetwork
  | -- | The store is as high as the wallet, and does not have the block
    -- that the wallet keeps of its last sync
    OtherChain
  deriving (Eq, Show, Enum, Bounded)

-- | The word of a reason in a --json answer. A program reads it, so a
-- word never changes once a release has it.
reasonWord :: Reason -> Text
reasonWord reason = case reason of
  NotSetUp -> "notsetup"
  InvalidConfig -> "invalidconfig"
  DatabaseBusy -> "databasebusy"
  DatabaseIncompatible -> "databaseincompatible"
  DatabaseDamaged -> "databasedamaged"
  HiddenNetwork -> "hiddennetwork"
  NoServer -> "noserver"
  Cancelled -> "cancelled"
  Declined -> "declined"
  SyncFirst -> "syncfirst"
  UnknownPortfolio -> "unknownportfolio"
  NotInPortfolio -> "notinportfolio"

-- | The word of a reason about a server in a --json answer, as
-- 'reasonWord' gives that of the other reasons
serverReasonWord :: ServerReason -> Text
serverReasonWord reason = case reason of
  ServerDown -> "serverdown"
  ServerNotReady -> "servernotready"
  WrongNetwork -> "wrongnetwork"
  OtherChain -> "otherchain"

-- | A sentence between quotes is the failure that says it, so that a
-- failure with fixed words reads as its sentence in the code. It has no
-- reason.
instance IsString Failure where
  fromString = failureSaying

-- | The failure that says the sentence given, with no reason
failureSaying :: String -> Failure
failureSaying said = Failure said NoReason

-- | The failure that says the sentence given, for the reason given
failureBecause :: Reason -> String -> Failure
failureBecause reason said = Failure said (Because reason)

-- | The failure of the server of a network that says the sentence given,
-- with its reason when the code that makes it knows one. The network
-- goes with a reason alone: without one, the failure is that of
-- 'failureSaying'.
serverFailure :: AnyNetwork -> Maybe ServerReason -> String -> Failure
serverFailure net reason said = Failure said (maybe NoReason (`OfServer` net) reason)

-- | A failure with its sentence changed by the function given, and the
-- rest of it kept. It is how code puts words around the failure of a
-- step: what the step was for, or what the user does next.
reworded :: (String -> String) -> Failure -> Failure
reworded change failure = failure {failureText = change (failureText failure)}

-- | Fail with the sentence given. A failure that is a value already is
-- thrown as it is, with @throwError@.
failWith :: (MonadError Failure m) => String -> m a
failWith = throwError . failureSaying

-- | Fail with the sentence given, for the reason given
failBecause :: (MonadError Failure m) => Reason -> String -> m a
failBecause reason = throwError . failureBecause reason

-- | The value that code which only checks or reads answered, or the
-- failure that says its sentence. It is the one way from @Either String@
-- into an action that may fail a command.
orFail :: (MonadError Failure m) => Either String a -> m a
orFail = either failWith return

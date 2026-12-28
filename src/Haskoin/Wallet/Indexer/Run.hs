{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | runindexer: the indexer of a network, run in the foreground until
-- SIGTERM or SIGINT. The service of systemd that startindexer installs
-- runs it, and so does a user who has no systemd of the user
-- ("Haskoin.Wallet.Indexer.Files").
--
-- It is no command as the others. It runs for days, so it holds no
-- database of hw, which the other commands need: it reads the accounts
-- from the file that hw writes for it, and asks the library to follow
-- them ("Haskoin.Indexer.Embedded"). Its lines go to stderr, which the
-- journal of systemd keeps. The library handles SIGTERM and SIGINT for
-- the time of the run, and stops the node in order before it returns.
--
-- A failure that comes again at each start until a person acts ends it
-- with its own exit code ('needsPersonExit'), which the unit does not
-- start again: the service then fails, and indexerstatus shows its last
-- lines, which say what to do. Its own refusals, before the library
-- runs, are such failures: no index, no file of the accounts, an account
-- refused, no node.
--
-- A new first sync that resyncindexer asked for is a request that the
-- library keeps in the index, and takes at the start that begins it
-- ('Haskoin.Indexer.Embedded.requestNewSync'): runindexer passes nothing
-- for it.
module Haskoin.Wallet.Indexer.Run
  ( runIndexer,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.String.Conversions (cs)
import Data.Text (Text)
import GHC.Conc (getNumProcessors)
import Haskoin (Network)
import Haskoin.Indexer.Embedded (Folders (..), IndexState (..), NodeProgram (..), RunOptions (..), findNode, indexState, needsPerson, parseDescriptor, runWalletIndex)
import qualified Haskoin.Indexer.Embedded as Indexer (Failure)
import Haskoin.Wallet.Commands.Indexer (failureSentence, indexerNetwork, indexerSettings, lineOnStderr, noNodeSentence)
import Haskoin.Wallet.Config (Config)
import Haskoin.Wallet.Failure (failureText)
import Haskoin.Wallet.FileIO (readTextFile)
import Haskoin.Wallet.Indexer.Files (accountsFile, accountsOfFile, indexerFolders, needsPersonExit)
import Haskoin.Wallet.Network (AnyNetwork (..))
import System.Exit (ExitCode (..))

-- | Run the indexer of the network given, or of the default network,
-- until a signal stops it: what went wrong, with the exit code, or
-- nothing when a signal stopped it
runIndexer :: Config -> Maybe AnyNetwork -> IO (Either (ExitCode, String) ())
runIndexer cfg netM = runExceptT $ do
  AnyNetwork net <- withExceptT (needsAPerson . failureText) (indexerNetwork cfg netM)
  let folders = indexerFolders cfg net
  liftIO (indexState folders.index) >>= \case
    WalletIndex _ -> return ()
    _ -> throwError (needsAPerson ("hw has no index of " <> net.name <> " in " <> folders.index <> ". To set one up:\n  hw startindexer --network " <> net.name))
  text <- withExceptT needsAPerson (ExceptT (readTextFile (accountsFile cfg net)))
  accounts <- withExceptT needsAPerson (ExceptT (return (first (refused net) (mapM (parseDescriptor net) (accountsOfFile text)))))
  program <-
    liftIO (findNode folders net) >>= \case
      Just found -> return found
      Nothing -> throwError (needsAPerson (noNodeSentence folders net <> " hw startindexer --network " <> net.name <> " downloads one."))
  cores <- liftIO (min 4 <$> getNumProcessors)
  withExceptT (failed net) . ExceptT $
    runWalletIndex (indexerSettings cfg net program.path lineOnStderr) RunOptions {cores = cores} accounts
  where
    -- A refusal before the library runs comes again at each start
    needsAPerson message = (ExitFailure needsPersonExit, message)
    refused :: Network n -> Text -> String
    refused net why = "The indexer of " <> net.name <> " refuses an account of the file " <> accountsFile cfg net <> ": " <> cs why
    failed :: Network n -> Indexer.Failure -> (ExitCode, String)
    failed net failure = (if needsPerson failure then ExitFailure needsPersonExit else ExitFailure 1, failureSentence net failure)

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The accounts that the indexer of each network follows, in step with
-- the database: every account of every portfolio of the network, written
-- to the file that runindexer reads at each start
-- ("Haskoin.Wallet.Indexer.Files").
--
-- A command that adds portfolios, newportfolio, recover or importwallet,
-- adds accounts on every network. Once it is done, hw writes the file of
-- each network that has an index, and restarts the service that runs it
-- ('followNewAccounts'). A new start adds the accounts that the index
-- does not follow yet. hw restarts nothing for an account that left: an
-- index never forgets an account, and a restart stops the node, which
-- takes minutes.
--
-- It runs after the transaction of the command, as the copies of the
-- database do ("Haskoin.Wallet.Commands.Backup"). The indexer then reads
-- the accounts that the command left, and a command that failed leaves
-- nothing to follow.
module Haskoin.Wallet.Indexer.Accounts
  ( networkDescriptors,
    writeAccounts,
    followNewAccounts,
  )
where

import Conduit (MonadUnliftIO)
import Control.Monad (forM_, unless)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Indexer.Embedded (Folders (..), IndexState (..), indexState)
import Haskoin.Wallet.Cli.Wrap (warn)
import Haskoin.Wallet.Config (Config)
import Haskoin.Wallet.Database (DB, runDB, tryDatabase)
import Haskoin.Wallet.Database.Account (accountDescriptorText, accountNetwork, getAccounts)
import Haskoin.Wallet.FileIO (readTextFile, replaceTextFile)
import Haskoin.Wallet.Indexer.Address (indexerNetworks)
import Haskoin.Wallet.Indexer.Files (accountsFile, accountsFileText, accountsOfFile, indexerFolders)
import Haskoin.Wallet.Indexer.Systemd (ServiceState (..), hasUserManager, restartService, serviceState)
import Haskoin.Wallet.Network (AnyNetwork, NetworkRecord)

-- | The descriptor of every account of the database on a network, in the
-- order of the accounts
networkDescriptors :: (MonadUnliftIO m, NetworkRecord net) => net -> DB m [Text]
networkDescriptors net = do
  accounts <- getAccounts
  return [accountDescriptorText portfolio acc | (portfolio, _, acc) <- accounts, (accountNetwork acc).name == net.name]

-- | Write the file of the accounts of a network, when it does not hold
-- these already: the accounts it did not hold before, which a new start
-- of the indexer adds, or why the file could not be written
writeAccounts :: (NetworkRecord net) => Config -> net -> [Text] -> IO (Either String [Text])
writeAccounts cfg net descriptors = do
  let file = accountsFile cfg net
      text = accountsFileText net descriptors
  before <- readTextFile file
  let added = filter (`notElem` either (const []) accountsOfFile before) descriptors
  if before == Right text
    then return (Right [])
    else fmap (const added) <$> replaceTextFile file text

-- | After a command that changed the portfolios: the accounts of each
-- network that has an index, written again, and the service of the index
-- restarted when it runs and the file holds an account more, so that the
-- index follows it. What hw does, and what it could not do, goes to
-- stderr: the command is done, and its answer stands.
followNewAccounts :: Config -> IO ()
followNewAccounts cfg =
  forM_ indexerNetworks $ \net ->
    indexState (indexerFolders cfg net).index >>= \case
      WalletIndex _ -> follow net
      _ -> return ()
  where
    follow :: AnyNetwork -> IO ()
    follow net =
      tryDatabase (runDB cfg (networkDescriptors net)) >>= \case
        Left _ -> warn (notWritten net "the database could not be read")
        Right descriptors ->
          writeAccounts cfg net descriptors >>= \case
            Left failure -> warn (notWritten net failure)
            Right added -> unless (null added) (restart net)
    restart :: AnyNetwork -> IO ()
    restart net = do
      manager <- hasUserManager
      state <- if manager then serviceState net else return NoService
      case state of
        ServiceIs word
          | word `elem` [Text.pack "active", Text.pack "activating"] ->
              restartService False net >>= \case
                Left failure -> warn ("The indexer of " <> net.name <> " was not restarted, so it does not follow the new accounts yet: " <> failure <> ". Restart it with hw stopindexer and hw startindexer.")
                Right () -> warn ("The indexer of " <> net.name <> " restarts to follow the new accounts. It stops its node first, which can take minutes.")
        _ -> warn ("The indexer of " <> net.name <> " follows the new accounts from its next start.")
    notWritten :: AnyNetwork -> String -> String
    notWritten net reason =
      "The indexer of " <> net.name <> " does not follow the new accounts yet: " <> reason <> ". hw startindexer --network " <> net.name <> " writes them."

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
-- each network that has an index ('writeNewAccounts'), and restarts the
-- service that runs it ('restartForNewAccounts'). A new start adds the
-- accounts that the index does not follow yet. hw restarts nothing for
-- an account that left: an index never forgets an account, and a restart
-- stops the node, which takes minutes.
--
-- The files are written after the transaction of the command, as the
-- copies of the database are ("Haskoin.Wallet.Commands.Backup"), and
-- under the lock of the commands, which the command still holds
-- ("Haskoin.Wallet.Database.CommandLock"). The indexer then reads the
-- accounts that the command left, a command that failed leaves nothing
-- to follow, and no other command writes a file of accounts that it read
-- before this one. startindexer, which holds the lock for moments only,
-- reads the accounts and writes the file in one of them
-- ('writeDatabaseAccounts'). The services are restarted once the lock is
-- released: a restart starts a program and waits for it, and no other
-- command has to wait for that.
module Haskoin.Wallet.Indexer.Accounts
  ( networkDescriptors,
    writeDatabaseAccounts,
    writeNewAccounts,
    restartForNewAccounts,
  )
where

import Conduit (MonadUnliftIO)
import Control.Monad (filterM, forM_)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Indexer.Embedded (Folders (..), IndexState (..), indexState)
import Haskoin.Wallet.Cli.Wrap (warn)
import Haskoin.Wallet.Config (Config)
import Haskoin.Wallet.Database (DB, DatabaseFailure, runDB, tryDatabase)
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

-- | Write the file of the accounts of a network with the accounts that
-- the database holds now, read in a transaction of their own: the
-- accounts that the file did not hold before (@writeAccounts@), why the
-- file could not be written, or the failure of SQLite on the database.
--
-- The caller holds the lock of the commands across the read and the
-- write. No other command then adds an account between the two, and
-- writes a file that this one would replace with the accounts it read
-- before. A caller that read the accounts earlier, and let go of the
-- lock since, must not write what it read then: it comes here.
writeDatabaseAccounts :: (NetworkRecord net) => Config -> net -> IO (Either DatabaseFailure (Either String [Text]))
writeDatabaseAccounts cfg net =
  tryDatabase (runDB cfg (networkDescriptors net)) >>= traverse (writeAccounts cfg net)

-- | After a command that changed the portfolios, under the lock of the
-- commands: the accounts of each network that has an index, written
-- again. The answer is the networks whose file holds an account more,
-- for the caller to restart their services once it released the lock
-- ('restartForNewAccounts'). What hw could not do goes to stderr: the
-- command is done, and its answer stands.
writeNewAccounts :: Config -> IO [AnyNetwork]
writeNewAccounts cfg = filterM follow =<< filterM hasIndex indexerNetworks
  where
    hasIndex :: AnyNetwork -> IO Bool
    hasIndex net =
      indexState (indexerFolders cfg net).index >>= \case
        WalletIndex _ -> return True
        _ -> return False
    -- Whether the file of the network holds an account more
    follow :: AnyNetwork -> IO Bool
    follow net =
      writeDatabaseAccounts cfg net >>= \case
        Left _ -> False <$ warn (notWritten net "the database could not be read")
        Right (Left failure) -> False <$ warn (notWritten net failure)
        Right (Right added) -> return (not (null added))
    notWritten :: AnyNetwork -> String -> String
    notWritten net reason =
      "The indexer of " <> net.name <> " does not follow the new accounts yet: " <> reason <> ". hw startindexer --network " <> net.name <> " writes them."

-- | Restart the service of the index of each network given, when it
-- runs, so that the index follows the accounts that its file holds now
-- ('writeNewAccounts'). It runs without the lock of the commands. What
-- hw does, and what it could not do, goes to stderr.
restartForNewAccounts :: [AnyNetwork] -> IO ()
restartForNewAccounts nets = forM_ nets restart
  where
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

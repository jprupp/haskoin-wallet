{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | sync, and the user who watches a sync or a recovery on the terminal:
-- the status line, and the question of a scan that finds too many used
-- addresses in a row ('terminalWatcher'). "Haskoin.Wallet.Sync" does the
-- work with the store. recover and the commands that send a transaction
-- sync with the same watcher.
module Haskoin.Wallet.Commands.Sync
  ( terminalWatcher,
    cmdSync,
  )
where

import Control.Monad (forM, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Maybe (isNothing)
import Data.String.Conversions (cs)
import Haskoin.Wallet.Cli.Prompt
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Run (runDBResponse)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Contacts (Contact, Holder)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Contact (heldContacts)
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Failure (failWith, failureText)
import Haskoin.Wallet.Network (AnyNetwork, onNetwork, portfolioNetworks, withAnyNetwork)
import Haskoin.Wallet.Store
import Haskoin.Wallet.Sync
import Haskoin.Wallet.Sync.Status (StatusLine (..), withStatusLine)

-- | The question of a scan that reaches
-- 'Haskoin.Wallet.Database.Address.scanLimit' used addresses in a row,
-- put to the user on the terminal. --yes does not answer it, so that
-- a sync nobody watches does not believe a store that lies: an input that
-- has ended cancels the command instead. The status line makes room for
-- it, and comes back with the next step.
--
-- "Keep looking?" alone reads as "more, or is this enough?", and a user
-- who answered no to keep what was found lost it. So the question says
-- first why it is asked, when a yes is right, and that a no keeps
-- nothing ('scanNotice'), a sentence a line, as the question of a wallet
-- behind the chain is laid out (@confirmBehind@).
scanQuestion :: StatusLine -> ScanQuestion (DB IO)
scanQuestion line found = do
  liftIO $ eraseStatus line
  liftIO $ mapM_ (tell terminal) (found : scanNotice)
  askYes terminal (NoScriptOption "to see what the store reports") "Keep looking?"

-- | What the user reads between the report of the store and the question
-- of a scan. With an honest store, a yes always ends: the scan stops at
-- the gap. So a no is for a report the user does not believe, and what
-- was found so far is that report: nothing of it is kept.
scanNotice :: [String]
scanNotice =
  [ "A store that lies can report this without end.",
    "If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept."
  ]

-- | The user on the terminal, watching a sync or a search on the line
terminalWatcher :: StatusLine -> Watcher (DB IO)
terminalWatcher line = Watcher {question = scanQuestion line, status = showStep line}

-- | Sync every portfolio, on every network it has an account on, or on the
-- --network alone. A sync covers every portfolio, the active one or not:
-- a user of several wallets wants them all synced, and syncing one too
-- many does no harm. It covers the networks hw shows: a hidden network
-- has no server, and the answer does not name it. A network without a
-- server is named and left out. So is one whose store is
-- down, or fails during the sync of one of its pools, which also makes
-- the command exit with an error once the others are synced: the sync of
-- that pool is undone, and the syncs of the other networks are kept
-- ('syncPools'). So is one whose store is not on the chain of the last
-- sync, which only --new-chain follows
-- ('Haskoin.Wallet.Sync.chainSeen'). The answer gives the wallets with
-- their portfolios too, read after the sync: it shows each portfolio
-- synced under the line of its wallet, and the steps after a sync work
-- in the active portfolio, which they mark.
cmdSync :: Config -> Maybe AnyNetwork -> SyncMode -> IO Response
cmdSync cfg netM mode =
  withStatusLine $ \line ->
    runDBResponse cfg $ do
      -- A new chain is taken on one network at a time, the one the user
      -- names: the stores of the other networks are refused as before
      when (mode == NewChain && isNothing netM) $
        failWith "--new-chain goes with --network: it follows the new chain of the store of one network"
      portfolios <- lift getAllPortfolios
      when (null portfolios) $ failWith noWallets
      pools <- concat <$> mapM (lift . portfolioPools . (.portfolioId)) portfolios
      let chosen = [pool | pool <- pools, isShown cfg (onNetwork pool), maybe True (== onNetwork pool) netM]
      stores <- liftIO $ webStores cfg
      synced <- syncPools cfg stores chosen mode (terminalWatcher line)
      wallets <- lift walletsShown
      held <- lift $ shownHeldContacts cfg netM
      return $
        ResponseSync
          (syncedPools synced)
          (syncedNotServed synced)
          [(net, cs (failureText failure)) | (net, failure) <- syncedDown synced]
          held
          wallets

-- | The contacts of the address book that a wallet of the database holds
-- the address of, on the networks hw shows, or on the --network of the
-- sync alone, by network, each with that address of the wallet
-- ("Haskoin.Wallet.Contacts"). sync ends with
-- them. It is the command that makes most addresses the wallet's, in a
-- wallet that importwallet or recover just added, and the one a user runs
-- every day, so it is where they learn that a contact is their own
-- address now.
--
-- They are those the wallet holds once the sync is done, and not those
-- this sync found. So sync names such a contact each time, until the
-- user deletes it: as long as it is in the address book, its tags count
-- in tags and in the filters of txs, where no view shows it. A sync that
-- told it once would also miss the contact whose address receive gave
-- out, or importwallet made from a labelled record.
shownHeldContacts :: Config -> Maybe AnyNetwork -> DB IO [(AnyNetwork, [(Contact, Holder)])]
shownHeldContacts cfg netM =
  fmap (filter (not . null . snd)) . forM [net | net <- portfolioNetworks, isShown cfg net, maybe True (== net) netM] $ \net ->
    (,) net <$> withAnyNetwork net heldContacts

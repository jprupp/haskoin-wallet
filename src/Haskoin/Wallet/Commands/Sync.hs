{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | sync, and who watches a sync or a recovery: the user on the terminal,
-- with the status line and the question of a scan that finds too many
-- used addresses in a row ('terminalWatcher'), or a program that runs hw
-- sync --json --events and reads both as events (@eventsWatcher@).
-- "Haskoin.Wallet.Sync" does the work with the store. recover and the
-- commands that send a transaction sync with the watcher of the terminal.
module Haskoin.Wallet.Commands.Sync
  ( terminalWatcher,
    cmdSync,
  )
where

import Control.Monad (forM, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Maybe (isNothing)
import Haskoin.Wallet.Cli.Command (SyncWatch (..))
import Haskoin.Wallet.Cli.Events.Channel (Channel, ask, newChannel, tellProgress)
import Haskoin.Wallet.Cli.Prompt
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Run (runDBResponse)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Contacts (Contact, Holder)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Contact (heldContacts)
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Failure (failWith)
import Haskoin.Wallet.Network (AnyNetwork, onNetwork, portfolioNetworks, withAnyNetwork)
import Haskoin.Wallet.Store
import Haskoin.Wallet.Sync
import Haskoin.Wallet.Sync.Events (scanLimitQuestion, syncProgress)
import Haskoin.Wallet.Sync.Status (StatusLine (..), Subject (..), withStatusLine)

-- | The question of a scan that reaches
-- 'Haskoin.Wallet.Database.Address.scanLimit' used addresses in a row,
-- put to the user on the terminal. --yes does not answer it, so that
-- a sync nobody watches does not believe a store that lies: an input that
-- has ended cancels the command instead. The status line makes room for
-- it, and comes back with the next step.
--
-- The question comes after why it is asked, when a yes is right, and
-- that a no keeps nothing ('scanNotice'), a sentence a line, as the
-- question of a wallet behind the chain is laid out (@confirmBehind@).
scanQuestion :: StatusLine -> ScanQuestion (DB IO)
scanQuestion line report = do
  liftIO $ eraseStatus line
  liftIO $ mapM_ (tell terminal) (report.reportSentence : scanNotice)
  askYes terminal (NoScriptOption whyAPerson) scanQuestionWords

-- | Why no option answers the question of a scan, as the end of a
-- sentence: the answer is worth what the person who gives it has read
whyAPerson :: String
whyAPerson = "to see what the store reports"

-- | The user on the terminal, watching a sync or a search on the line
terminalWatcher :: StatusLine -> Watcher (DB IO)
terminalWatcher line = Watcher {question = scanQuestion line, status = showStep line . (.subjectLabel)}

-- | A program that runs hw sync --json --events, watching the sync by the
-- events of the channel: each step as a progress event, and the question
-- of a scan as a question event, which the program puts to its user and
-- answers with a line on stdin ("Haskoin.Wallet.Sync.Events").
--
-- A yes goes on, and a no stops the scan as a no on the terminal does.
-- No option answers the question here either, and an input that ends at
-- it cancels the command: the program must not answer for its user.
eventsWatcher :: Channel -> Watcher (DB IO)
eventsWatcher channel =
  Watcher
    { question = \report -> (== "yes") <$> ask channel (ProgramAsks whyAPerson) (scanLimitQuestion report),
      status = \subject step -> mapM_ (tellProgress channel) (syncProgress subject step)
    }

-- | Run a sync with who watches it: the user on the status line of the
-- terminal, which is gone when the sync ends, or the program that reads
-- the events of a new channel. With events, hw writes no status line,
-- whatever stderr is: the stream holds events alone.
watchedBy :: SyncWatch -> (Watcher (DB IO) -> IO a) -> IO a
watchedBy OnTerminal run = withStatusLine (run . terminalWatcher)
watchedBy ByEvents run = run . eventsWatcher =<< newChannel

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
cmdSync :: Config -> Maybe AnyNetwork -> SyncMode -> SyncWatch -> IO Response
cmdSync cfg netM mode watch =
  watchedBy watch $ \watcher ->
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
      synced <- syncPools cfg stores chosen mode watcher
      wallets <- lift walletsShown
      held <- lift $ shownHeldContacts cfg netM
      return $
        ResponseSync
          (syncedPools synced)
          (syncedNotServed synced)
          (syncedDown synced)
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

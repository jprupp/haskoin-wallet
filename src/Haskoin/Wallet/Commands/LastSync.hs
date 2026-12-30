{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TupleSections #-}

-- | How far the last sync of each portfolio went, for the commands that
-- write a file for somebody else: report, exportjournal and exportsheet.
--
-- Such a file must not rest on a portfolio that is behind. A listing on
-- the screen may: its reader is the owner, who runs a sync and looks
-- again. An accountant only has the file. So the three commands go by the
-- same rules ("Haskoin.Wallet.Report.Statement"), and this module reads
-- from the database what the rules need. The two exports ask for most of
-- it at once ('refuseBeforeSync'), and for the rest with the history that
-- they read anyway ('refuseHalfRead'). A report asks for the pieces
-- ('historyOf', 'poolHistory'), since it is also made from the
-- transactions, and from some of the portfolios only.
module Haskoin.Wallet.Commands.LastSync
  ( historyOf,
    poolHistory,
    refuseBeforeSync,
    sharedAmong,
    refuseHalfRead,
  )
where

import Control.Monad (forM)
import Control.Monad.Except (ExceptT (..), liftEither)
import Control.Monad.Trans.Class (lift)
import qualified Data.Map.Strict as Map
import Haskoin.Wallet.Commands.Answer (SectionSync (..), sectionSync)
import Haskoin.Wallet.Commands.Scope (listedPools)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account (poolAccounts)
import Haskoin.Wallet.Database.BestBlock (LastReached (..), lastReached)
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.TxInfo (ListedTx (..), confirmedBlocksOf, withLearntAddresses)
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..))
import Haskoin.Wallet.Report.Statement (PoolHistory (..), PoolSync (..), PortfolioHistory (..), SharedTx, refuseExport, refuseUnreadExport, sharedTxs, syncedTo)

-- | Refuse an export, named as the sentence names it, "journal" or
-- "spreadsheet", while a sync is needed first ('refuseExport'). It is
-- given every portfolio of the database, and looks at them on the networks
-- hw shows, which are those of the export.
--
-- The rules need the last block with a transaction, and nothing else of
-- the transactions. So the blocks are read alone ('confirmedBlocksOf'), and
-- the histories have no transaction: the export reads them itself, after
-- this. One more rule then goes by what it read ('refuseHalfRead').
--
-- The journal that hw keeps by itself is not refused, so only the two
-- commands call this ("Haskoin.Wallet.Commands.Journal").
refuseBeforeSync :: Config -> String -> [Portfolio] -> ExceptT Failure (DB IO) ()
refuseBeforeSync cfg export portfolios = do
  found <- forM portfolios $ \portfolio -> do
    pools <- listedPools cfg portfolio Nothing
    syncs <- forM pools $ \(On _ pool) -> poolHistory portfolio pool []
    blocks <- forM pools $ \(On net pool) -> map ((AnyNetwork net,) . fst) <$> confirmedBlocksOf pool
    return (historyOf portfolio syncs, concat blocks)
  let (histories, blocks) = unzip found
  liftEither $ refuseExport export (Map.fromListWith max (concat blocks)) histories

-- | The transactions of a portfolio on a network that also have an address
-- of a portfolio of the database, among those it counts as of others, given
-- its whole history. The export gives the history it read to write its
-- file, or reads it for this when it writes a part of it only. This keeps a
-- few words of each transfer between portfolios, and nothing of the other
-- transactions ('sharedTxs').
sharedAmong :: (HwNetwork n) => Portfolio -> Pool n -> [ListedTx n] -> ExceptT Failure (DB IO) [On SharedTx]
sharedAmong portfolio pool listed = do
  known <- lift $ withLearntAddresses pool listed
  let shared = sharedTxs (portfolioRef portfolio) (listedTxInfo <$> known)
  return $! shared `seq` (On pool.poolNetwork <$> shared)

-- | Refuse an export, named as in 'refuseBeforeSync', when a portfolio has
-- not read its side of a transaction ('refuseUnreadExport'), given what
-- 'sharedAmong' found in the history of every portfolio. The export calls
-- this before it writes its file.
refuseHalfRead :: String -> [On SharedTx] -> ExceptT Failure (DB IO) ()
refuseHalfRead export shared = do
  naming <- lift walletNaming
  liftEither $ refuseUnreadExport export naming shared

-- | A portfolio as a report reads it, with what is given for each
-- network
historyOf :: Portfolio -> [On PoolHistory] -> PortfolioHistory
historyOf portfolio = PortfolioHistory (portfolioRef portfolio) (dBWalletDescription portfolio.portfolioWallet) (dBPortfolioDescription portfolio.portfolioRow)

-- | A portfolio on a network as a report reads it: the transactions
-- given, with the addresses the portfolio learnt since it read them
-- ('withLearntAddresses'), and how far its last sync went there
poolHistory :: (HwNetwork n) => Portfolio -> Pool n -> [ListedTx n] -> ExceptT Failure (DB IO) (On PoolHistory)
poolHistory portfolio pool transactions = do
  sync <- poolSync portfolio pool
  known <- lift $ withLearntAddresses pool transactions
  return (On pool.poolNetwork (PoolHistory sync known))

-- | How far a portfolio knows a network: the block its own last sync
-- reached there, with the time of that block, and whether a later sync
-- of another portfolio still found it in the chain ('lastReached'). A portfolio
-- that never synced there counts as not synced when it has an address
-- on the network, by the rule of the views ('sectionSync'): one without
-- an address holds nothing.
poolSync :: Portfolio -> Pool n -> ExceptT Failure (DB IO) PoolSync
poolSync portfolio pool = do
  reached <- lastReached pool
  case reached of
    Just kept -> return (PoolReached (syncedTo kept) kept.reachedStaleness)
    Nothing -> do
      accounts <- lift $ poolAccounts pool
      state <- sectionSync portfolio pool.poolNetwork accounts
      return (if state.sectionShownNotSynced then PoolNeverSynced else PoolWithoutAddress)

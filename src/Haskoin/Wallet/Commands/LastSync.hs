{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TupleSections #-}

-- | How far the last sync of each portfolio went, for the commands that
-- write a file for somebody else: report, exportjournal and exportsheet.
--
-- Such a file must not rest on a portfolio that is behind. A listing on
-- the screen may: its reader is the owner, who runs a sync and looks
-- again. An accountant only has the file. So the three commands go by the
-- same rules ("Haskoin.Wallet.Report.Statement"), and this module reads
-- from the database what the rules need. The two exports ask for all of
-- it at once ('refuseBeforeSync'). A report asks for the pieces
-- ('historyOf', 'poolHistory'), since it is also made from the
-- transactions, and from some of the portfolios only.
module Haskoin.Wallet.Commands.LastSync
  ( historyOf,
    poolHistory,
    refuseBeforeSync,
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
import Haskoin.Wallet.Database.TxInfo (ListedTx, confirmedBlocksOf, unreadTransfers)
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..))
import Haskoin.Wallet.Report.Statement (PoolHistory (..), PoolSync (..), PortfolioHistory (..), UnreadTransfer (..), refuseExport, syncedTo)

-- | Refuse an export, named as the sentence names it, "journal" or
-- "spreadsheet", while a sync is needed first ('refuseExport'). It is
-- given every portfolio of the database, and looks at them on the networks
-- hw shows, which are those of the export.
--
-- The rules need the last block with a transaction and the transfers that
-- a portfolio has not read ('unreadTransfers'), and nothing else of the
-- transactions. So the blocks are read alone ('confirmedBlocksOf'), and
-- the histories have no transaction: the export reads them itself, after
-- this.
--
-- The journal that hw keeps by itself is not refused, so only the two
-- commands call this ("Haskoin.Wallet.Commands.Journal").
refuseBeforeSync :: Config -> String -> [Portfolio] -> ExceptT Failure (DB IO) ()
refuseBeforeSync cfg export portfolios = do
  found <- forM portfolios $ \portfolio -> do
    pools <- listedPools cfg portfolio Nothing
    syncs <- forM pools $ \(On _ pool) -> poolHistory portfolio pool []
    blocks <- forM pools $ \(On net pool) -> map ((AnyNetwork net,) . fst) <$> confirmedBlocksOf pool
    unread <- forM pools $ \(On net pool) ->
      (AnyNetwork net,) . map (\(tid, other) -> UnreadTransfer tid (portfolioRef portfolio) other) <$> unreadTransfers pool
    return (historyOf portfolio syncs, concat blocks, unread)
  let (histories, blocks, unread) = unzip3 found
  liftEither $ refuseExport export (Map.fromListWith max (concat blocks)) (Map.fromListWith (flip (<>)) (concat unread)) histories

-- | A portfolio as a report reads it, with what is given for each
-- network
historyOf :: Portfolio -> [On PoolHistory] -> PortfolioHistory
historyOf portfolio = PortfolioHistory (portfolioRef portfolio) (dBWalletDescription portfolio.portfolioWallet) (dBPortfolioDescription portfolio.portfolioRow)

-- | A portfolio on a network as a report reads it: the transactions
-- given, with how far the last sync of the portfolio went there
poolHistory :: (HwNetwork n) => Portfolio -> Pool n -> [ListedTx n] -> ExceptT Failure (DB IO) (On PoolHistory)
poolHistory portfolio pool transactions = do
  sync <- poolSync portfolio pool
  return (On pool.poolNetwork (PoolHistory sync transactions))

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

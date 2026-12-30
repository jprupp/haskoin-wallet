{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TupleSections #-}

-- | activity: the figures of the active portfolio month by month, and its
-- balance day by day, on each network hw shows. This module reads from
-- the database what the figures are worked out from, and asks the
-- computer for its clock. "Haskoin.Wallet.Activity" works them out.
module Haskoin.Wallet.Commands.Activity
  ( cmdActivity,
    Clock (..),
    activityAnswer,
  )
where

import Control.Monad (forM)
import Control.Monad.Except (ExceptT (..), liftEither)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, maybeToList)
import Data.Time (Day, LocalTime (..), TimeZone, UTCTime, ZonedTime (..), getTimeZone, getZonedTime, utc)
import Haskoin.Wallet.Activity
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Answer (SectionSync (..), sectionSync)
import Haskoin.Wallet.Commands.Run (readDBResponse)
import Haskoin.Wallet.Commands.Scope (listedPools, workPortfolioOf)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account (poolAccounts)
import Haskoin.Wallet.Database.BestBlock (LastReached (..), Staleness (..), SyncedBlock (..), lastReached)
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.TxInfo (bareUnconfirmed, confirmedBlocksOf, poolHasTxs, settledHistoryWith)
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..))
import Haskoin.Wallet.Report.AccountStatement (AccountEntry (..), accountEntry)
import Haskoin.Wallet.Report.Statement (SyncedTo (..), syncedTo, unconfirmedLeftOut)
import Numeric.Natural (Natural)

-- | Answer with the activity of the active portfolio over as many months
-- as given, up to the running one, on each network hw shows, or on the
-- --network alone ('activityAnswer').
--
-- The command only reads: it takes no lock of the database, and answers
-- while another command holds it, a sync for instance, with what was
-- last committed ('readDBResponse'). A program that shows the wallet
-- asks for it each time its overview opens.
cmdActivity :: Config -> Maybe AnyNetwork -> Natural -> IO Response
cmdActivity cfg netM count = do
  now <- getZonedTime
  readDBResponse cfg $ activityAnswer cfg (Clock (localDay (zonedTimeToLocalTime now)) getTimeZone) netM count

-- | What activity asks the computer: the day it is, which says the
-- running month, and the zone of its clock at a time, which says the day
-- a block is dated on. A test gives a day and a zone of its own.
data Clock = Clock
  { clockToday :: !Day,
    clockZoneAt :: !(UTCTime -> IO TimeZone)
  }

-- | The activity of the portfolio the command works in, the active one
-- unless a program names another ('workPortfolioOf'), on the networks hw
-- shows, or on
-- the one given, as txs chooses them ('listedPools'), over as many months
-- as given, the last of which is the month of the clock.
--
-- The groups are those of txs. A network where the portfolio synced and
-- has a transaction has its figures. A network where it never synced
-- says so, and has no figure, when the portfolio has an address there. A
-- network where it synced and found nothing, or has no address, is left
-- out, as in every listing (the type t'SectionSync'): most portfolios use
-- one network of the several that hw shows.
--
-- The whole command fails when the figures of one network are refused:
-- for two states of the chain, as the statement of the portfolio is
-- ('monthlyActivity'), or for a history that does not add up. A network
-- that has no figure refuses nothing.
activityAnswer :: Config -> Clock -> Maybe AnyNetwork -> Natural -> ExceptT Failure (DB IO) Response
activityAnswer cfg clock netM count = do
  portfolio <- workPortfolioOf cfg
  pools <- listedPools cfg portfolio netM
  groups <- forM pools $ \(On net pool) -> do
    accounts <- lift $ poolAccounts pool
    state <- sectionSync portfolio net accounts
    reached <- lastReached pool
    let place = portfolioPlace portfolio (AnyNetwork net)
    case reached of
      Just kept -> map ((place,) . Just) . maybeToList <$> poolActivity clock asked portfolio pool kept
      Nothing -> return [(place, Nothing) | state.sectionShownNotSynced]
  return $ ResponseActivity (concat groups)
  where
    asked = monthsUpTo count (monthOf clock.clockToday)

-- | The activity of a portfolio on a network over the months given
-- ('monthlyActivity'), from what the database has now and what hw kept
-- of the block that the last sync of the portfolio reached there. Nothing when the
-- portfolio has no transaction there: txs then has no section for the
-- network. A portfolio whose transactions are all dead or unconfirmed
-- has one, with months that count none of them.
--
-- The account statement reads the whole history of every portfolio for
-- the same figures ('Haskoin.Wallet.Database.TxInfo.wholeHistory'). This
-- reads less, since it runs each time a program shows the wallet. Of the
-- other portfolios it reads the blocks alone (@otherPool@). Of the
-- portfolio it keeps the entry of each transaction, a few numbers, and
-- lets the transaction go ('settledHistoryWith').
--
-- The best block of the network is not read: it is that of the newest
-- sync of any portfolio there, and the figures of a portfolio stop at its
-- own last sync ('lastReached').
--
-- The days are read on the clock of this computer, each with the zone
-- the computer had on that day, as in a statement.
poolActivity :: (HwNetwork n) => Clock -> [CalendarMonth] -> Portfolio -> Pool n -> LastReached -> ExceptT Failure (DB IO) (Maybe Activity)
poolActivity clock asked portfolio pool kept = do
  listed <- lift $ poolHasTxs pool
  if not listed
    then return Nothing
    else do
      (unconfirmed, amount) <- unconfirmedLeftOut <$> bareUnconfirmed pool
      entries <- settledHistoryWith accountEntry pool
      others <- mapM (otherPool pool) . filter ((/= portfolio.portfolioId) . (.portfolioId)) =<< lift getAllPortfolios
      let times = nubOrd (syncedToTime reached : [time | other <- others, (_, Just time) <- other.blocks] <> [time | entry <- entries, Just time <- [entryTime entry]])
      zones <- liftIO $ Map.fromList <$> mapM (\time -> (time,) <$> clock.clockZoneAt time) times
      liftEither . fmap Just $
        monthlyActivity
          (portfolioRef portfolio)
          net
          (\time -> Map.findWithDefault utc time zones)
          asked
          reached
          kept.reachedStaleness
          others
          (LeftOut (fromIntegral unconfirmed) amount)
          entries
  where
    net = pool.poolNetwork
    reached = syncedTo kept

-- | Another portfolio on the network of the pool of an activity, as the
-- database has it: the block of each of its confirmed transactions
-- there, which the rule that cuts a month needs, and which say with the
-- height the portfolio of the activity reached where its figures stop
-- ('Haskoin.Wallet.Report.Statement.knownThrough'). Then whether the
-- block its last sync reached there is stale, which says that it read
-- another state of the chain than the portfolio of the activity.
--
-- Both are cheap, as the command runs each time a program shows the
-- wallet. The blocks come from an index alone ('confirmedBlocksOf'). The
-- block it reached is one row, and is read only for a portfolio that has
-- a confirmed transaction there: the figures rest on no other
-- ('monthlyActivity').
otherPool :: Pool n -> Portfolio -> ExceptT Failure (DB IO) OtherPool
otherPool ownPool other = do
  blocks <- confirmedBlocksOf pool
  reached <- if null blocks then return Nothing else lastReached pool
  return
    OtherPool
      { ref = portfolioRef other,
        staleAt = listToMaybe [kept.reachedBlock.syncedHeight | Just kept <- [reached], kept.reachedStaleness == Stale],
        blocks = [(height, Just time) | (height, time) <- blocks]
      }
  where
    pool = portfolioPool other ownPool.poolNetwork

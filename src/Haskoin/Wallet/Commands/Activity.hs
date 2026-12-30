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
import Control.Monad.Except (ExceptT (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import Data.Time (Day, LocalTime (..), TimeZone, UTCTime, ZonedTime (..), getTimeZone, getZonedTime, utc)
import Haskoin.Wallet.Activity
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Answer (SectionSync (..), sectionSync)
import Haskoin.Wallet.Commands.Run (readDBResponse)
import Haskoin.Wallet.Commands.Scope (listedPools, workPortfolioOf)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account (poolAccounts)
import Haskoin.Wallet.Database.BestBlock (syncedBlockAt)
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.TxInfo (bareUnconfirmed, confirmedBlocksOf, poolHasTxs, settledHistoryWith)
import Haskoin.Wallet.Failure (Failure, orFail)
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
activityAnswer :: Config -> Clock -> Maybe AnyNetwork -> Natural -> ExceptT Failure (DB IO) Response
activityAnswer cfg clock netM count = do
  portfolio <- workPortfolioOf cfg
  pools <- listedPools cfg portfolio netM
  groups <- forM pools $ \(On net pool) -> do
    accounts <- lift $ poolAccounts pool
    state <- sectionSync portfolio net accounts
    reached <- syncedBlockAt pool
    let place = portfolioPlace portfolio (AnyNetwork net)
    case reached of
      Just (block, seconds) -> map ((place,) . Just) . maybeToList <$> poolActivity clock asked portfolio pool (syncedTo block seconds)
      Nothing -> return [(place, Nothing) | state.sectionShownNotSynced]
  return $ ResponseActivity (concat groups)
  where
    asked = monthsUpTo count (monthOf clock.clockToday)

-- | The activity of a portfolio on a network over the months given
-- ('monthlyActivity'), from what the database has now and the block the
-- last sync of the portfolio reached there. Nothing when the portfolio
-- has no transaction there: txs then has no section for the network. A
-- portfolio whose transactions are all dead or unconfirmed has one, with
-- months that count none of them.
--
-- The account statement reads the whole history of every portfolio for
-- the same figures ('Haskoin.Wallet.Database.TxInfo.wholeHistory'). This
-- reads less, since it runs each time a program shows the wallet. Of the
-- other portfolios it reads the blocks alone, which the rule that cuts a
-- month needs ('confirmedBlocksOf'), and which say with the height the
-- portfolio reached where its figures stop
-- ('Haskoin.Wallet.Report.Statement.knownThrough'). Of the portfolio it keeps the entry
-- of each transaction, a few numbers, and lets the transaction go
-- ('settledHistoryWith').
--
-- The best block of the network is not read: it is that of the newest
-- sync of any portfolio there, and the figures of a portfolio stop at its
-- own last sync ('syncedBlockAt').
--
-- The days are read on the clock of this computer, each with the zone
-- the computer had on that day, as in a statement.
poolActivity :: (HwNetwork n) => Clock -> [CalendarMonth] -> Portfolio -> Pool n -> SyncedTo -> ExceptT Failure (DB IO) (Maybe Activity)
poolActivity clock asked portfolio pool reached = do
  listed <- lift $ poolHasTxs pool
  if not listed
    then return Nothing
    else do
      (unconfirmed, amount) <- unconfirmedLeftOut <$> bareUnconfirmed pool
      entries <- settledHistoryWith accountEntry pool
      others <- filter ((/= portfolio.portfolioId) . (.portfolioId)) <$> lift getAllPortfolios
      blocks <- concat <$> mapM (\other -> confirmedBlocksOf (portfolioPool other net)) others
      let times = nubOrd (syncedToTime reached : map snd blocks <> [time | entry <- entries, Just time <- [entryTime entry]])
      zones <- liftIO $ Map.fromList <$> mapM (\time -> (time,) <$> clock.clockZoneAt time) times
      orFail . fmap Just $
        monthlyActivity
          (portfolioRef portfolio)
          net
          (\time -> Map.findWithDefault utc time zones)
          asked
          reached
          [(height, Just time) | (height, time) <- blocks]
          (LeftOut (fromIntegral unconfirmed) amount)
          entries
  where
    net = pool.poolNetwork

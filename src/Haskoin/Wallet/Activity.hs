{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The activity of a portfolio on a network, month by month: what the
-- command activity answers. For each of the last calendar months, how
-- many transactions the portfolio had, what it received, what it sent,
-- the fees it paid, and what it held at the end. Then the balance at the
-- end of each day on which it changed, over the whole life of the
-- portfolio.
--
-- A program that draws the wallet, as the desktop app does, shows a
-- chart of the months and a curve of the balance. It could add up the
-- transactions of txs itself. Its figures would then differ from the
-- account statement of report, which a reader checks them against, each
-- time a block is dated out of order near the end of a month, and
-- whenever its own rule for a fee or a transfer differs. So hw works the
-- figures out, by the rules of the statement, and nothing here is a
-- second copy of them.
--
-- = The figures are those of the account statement
--
-- The figures of a month are those of the account statement of that
-- month for the same portfolio
-- ("Haskoin.Wallet.Report.AccountStatement"): its lines, what it
-- received, what it sent, its fees, and its closing balance. Three things
-- make them agree:
--
-- * A month is cut by blocks, as a statement cuts its period
--   ('firstDaysCounted'): a block counts for a day when it, or a higher
--   block, is dated on that day or before. The rule looks at the
--   confirmed transactions of every portfolio on the network, so the
--   function takes the blocks of them all.
--
-- * The amount and the fee of a transaction are those of its line
--   ('Haskoin.Wallet.Report.AccountStatement.accountEntry'), in the order
--   of the chain ('inChainOrder'). They are those of the account of the
--   portfolio: a payment to another portfolio of the holder is sent here,
--   and received there.
--
-- * Only confirmed live transactions count. What the unconfirmed ones
--   would change is given apart (the type t'LeftOut').
--
-- The balance at the end of a day is then the balance that the balance
-- statement gives the portfolio for that day
-- ("Haskoin.Wallet.Report.BalanceStatement").
--
-- = What the wallet knows
--
-- A statement for a day is refused when the last sync of a portfolio it
-- covers reached a block dated on that day or before
-- ('Haskoin.Wallet.Report.Statement.refuseBehind'), and when it counts
-- a block above the block that sync reached
-- ('Haskoin.Wallet.Report.Statement.refuseAhead'): the portfolio does
-- not know the whole of that day. A program that shows the wallet cannot
-- be refused the whole answer for that. So each month says what the
-- wallet knows of it (the type t'Coverage'), by the same rule, from the
-- day the portfolio knows the network up to:
--
-- * A month that ended before that day is whole.
--
-- * The month of that day has the figures up to the last sync, as a
--   statement of now has them. For a portfolio synced today, it is the
--   running month.
--
-- * A later month has no figures. A zero there would say that nothing
--   happened, which the wallet does not know.
--
-- That day is the first day that the block the last sync of the
-- portfolio reached counts for
-- ('Haskoin.Wallet.Report.Statement.knownThrough'): the day the block is
-- dated on, or an earlier day that a higher block is dated on, among the
-- blocks of the confirmed transactions of every portfolio. The database
-- keeps the block and its time for each portfolio and network
-- ('Haskoin.Wallet.Database.BestBlock.lastReached'). So what a month
-- covers follows from the height the portfolio reached and from the
-- blocks that cut the month, as the refusal of a statement does, and
-- not from the date of one block: a month is whole exactly when the
-- statement of that month is not refused for the last sync of the
-- portfolio.
--
-- One refusal of a statement is a refusal here too: a portfolio whose
-- last sync reached a block that a later sync of another portfolio no
-- longer found in the chain
-- ('Haskoin.Wallet.Report.Statement.refuseTwoChains'). The chain
-- replaced blocks between the two syncs. When the portfolio of the
-- figures is that one, its figures are of the blocks that were
-- replaced. When it is another one, the figures of the portfolio would
-- still be cut into days by the blocks of both, since the rule that
-- cuts a month looks at the blocks of every portfolio: a block that
-- only the other state has would move a transaction to another day, and
-- to another month. The answer has no word that would say so of a
-- month. So 'monthlyActivity' refuses, by the rule of the statement and
-- with its sentence ('refuseStaleBlock'), exactly when the account
-- statement of the portfolio alone would be refused for it. A month is
-- then whole exactly when its statement is not refused at all.
--
-- One more refusal of the statement is a refusal here: a transaction has
-- an address of the portfolio that its last sync did not count as its own
-- ('Haskoin.Wallet.Report.Statement.refuseUnread'). The portfolio gave the
-- address out after that sync, or an unconfirmed payment from another
-- portfolio came after it. The history of the portfolio then counts the
-- address as one of somebody else, or does not have the transaction. A
-- payment to itself would show the whole amount as sent, in a month said
-- to be whole, and what the unconfirmed transactions would change would
-- leave out one that another portfolio shows. hw knows that such figures
-- are wrong, and a plain sync makes them right, so 'monthlyActivity'
-- refuses all of them, as for a stale block, whichever month the
-- transaction is in. A transaction above the block that the last sync
-- reached refuses nothing: the figures stop before it.
--
-- The block is not the best block of the network, which the newest sync
-- of any portfolio there reached: a sync that fails for one portfolio,
-- and the sync that follows a sending, leave a portfolio at an older
-- block. A statement goes by the same block of each portfolio it covers
-- (the type t'Haskoin.Wallet.Report.Statement.PoolSync'), so the two
-- agree on what a portfolio knows.
--
-- A transaction counts on the first day its block counts for, and on the
-- day the figures stop at the latest: the wallet knows no later day. So
-- every figure follows from one list, the confirmed transactions each
-- with the day it counts on, and the months and the days agree with each
-- other.
--
-- A month before the first transaction of the portfolio is known: it has
-- no transaction, and a closing balance of zero.
module Haskoin.Wallet.Activity
  ( -- * Calendar months
    CalendarMonth (..),
    monthOf,
    firstDayOf,
    lastDayOf,
    monthsUpTo,

    -- * The activity of a portfolio on a network
    Activity (..),
    MonthActivity (..),
    Coverage (..),
    MonthFigures (..),
    BalancePoint (..),
    LeftOut (..),
    OtherPool (..),
    monthlyActivity,

    -- * JSON
    activityPairs,
    parseActivity,
    notSyncedPairs,
  )
where

import Control.Monad (join, unless)
import Data.Bytewise.Json (Object, Pair, Parser, Value (..), object, withObject, (.:), (.=))
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime, addGregorianMonthsClip, defaultTimeLocale, formatTime, fromGregorian, gregorianMonthLength, parseTimeM, toGregorian)
import Haskoin (BlockHeight)
import Haskoin.Wallet.Database.BestBlock (Staleness (..))
import Haskoin.Wallet.Database.Portfolio (PortfolioRef (..), walletNamingOf)
import Haskoin.Wallet.Failure (Failure, failureSaying)
import Haskoin.Wallet.Network (NetworkRecord)
import Haskoin.Wallet.Report.AccountStatement (AccountEntry (..), balancesAfter, belowZeroRefusal, inChainOrder)
import Haskoin.Wallet.Report.Statement (SharedTx, StatementScope (..), SyncedTo (..), firstDaysCounted, knownThrough, refuseStaleBlock, refuseUnread)
import Haskoin.Wallet.Util (ZoneAt)
import Numeric.Natural (Natural)

{- Calendar months -}

-- | A month of a year on the calendar, as in December 2026. The months
-- are those of the clock of the computer, as the days of a statement
-- are.
data CalendarMonth = CalendarMonth
  { year :: !Integer,
    -- | From 1 for January to 12 for December
    month :: !Int
  }
  deriving (Eq, Ord, Show)

-- | The month a day is in
monthOf :: Day -> CalendarMonth
monthOf day = let (year, month, _) = toGregorian day in CalendarMonth year month

-- | The first day of a month
firstDayOf :: CalendarMonth -> Day
firstDayOf named = fromGregorian named.year named.month 1

-- | The last day of a month
lastDayOf :: CalendarMonth -> Day
lastDayOf named = fromGregorian named.year named.month (gregorianMonthLength named.year named.month)

-- | As many months as given, one after the other, the oldest first, the
-- last of which is the month given: the months activity lists, up to the
-- running one
monthsUpTo :: Natural -> CalendarMonth -> [CalendarMonth]
monthsUpTo count lastMonth =
  [monthOf (addGregorianMonthsClip (negate before) (firstDayOf lastMonth)) | before <- [toInteger count - 1, toInteger count - 2 .. 0]]

{- The activity of a portfolio on a network -}

-- | What happened to a portfolio on a network that it synced with, as
-- 'monthlyActivity' works it out
data Activity = Activity
  { -- | The months asked for, the oldest first, each with its figures
    months :: ![MonthActivity],
    -- | The day the portfolio knows the network up to: the figures stop
    -- there. It is the first day that the block of its last sync counts
    -- for ('knownThrough'): the day that block is dated on, unless a
    -- higher block, which another portfolio has a transaction in, is
    -- dated on an earlier day.
    through :: !Day,
    -- | What the figures leave out
    unconfirmed :: !LeftOut,
    -- | The balance at the end of each day on which it changed, the
    -- oldest first, over the whole life of the portfolio, whatever the
    -- months asked for. The portfolio held nothing before the first one,
    -- and each balance holds up to the next one, the last up to the day
    -- the figures stop.
    balances :: ![BalancePoint]
  }
  deriving (Eq, Show)

-- | A month, with its figures when the wallet knows some of it
data MonthActivity = MonthActivity
  { month :: !CalendarMonth,
    -- | Nothing for a month after the day the figures stop: the wallet
    -- knows nothing of it
    figures :: !(Maybe (Coverage, MonthFigures))
  }
  deriving (Eq, Show)

-- | How much of a month its figures cover
data Coverage
  = -- | The whole month: the figures stop on a later day. The figures
    -- are those of the account statement of the month.
    WholeMonth
  | -- | The month up to the last sync of the portfolio: the figures
    -- stop on a day of the month. They are those of an account statement
    -- of the month made right after that sync, up to then.
    UpToSync
  deriving (Eq, Show)

-- | The figures of a month, in satoshis: those of the account of the
-- portfolio in the account statement of the month
data MonthFigures = MonthFigures
  { -- | How many confirmed transactions the month counts
    transactions :: !Natural,
    -- | What the portfolio received: its gains added up
    incoming :: !Natural,
    -- | What the portfolio sent, fees included: its losses added up
    outgoing :: !Natural,
    -- | The fees of the transactions the portfolio made, which are part
    -- of what it sent
    fees :: !Natural,
    -- | What the portfolio held at the end of the month, or at the last
    -- sync for a month the sync stopped in
    closing :: !Natural
  }
  deriving (Eq, Show)

-- | What a portfolio held at the end of a day, in satoshis: what the
-- balance statement of that day gives it. On the day the figures stop,
-- it is what the portfolio held at the last sync.
data BalancePoint = BalancePoint
  { day :: !Day,
    balance :: !Natural
  }
  deriving (Eq, Show)

-- | The unconfirmed transactions of the portfolio on the network, which
-- no figure counts: how many, and what they would add to the balance, in
-- satoshis, or take from it below zero
-- ('Haskoin.Wallet.Report.Statement.unconfirmedLeftOut')
data LeftOut = LeftOut
  { count :: !Natural,
    amount :: !Integer
  }
  deriving (Eq, Show)

-- | Another portfolio of the database on the network of an activity:
-- what 'monthlyActivity' reads of it. The figures of a portfolio are
-- its own, and the other portfolios still say two things: which day a
-- block counts for, and whether it read the state of the chain that the
-- portfolio of the figures read.
data OtherPool = OtherPool
  { ref :: !PortfolioRef,
    -- | The height of the block its last sync reached on the network,
    -- when that block is stale ('Stale'). It is not read when the
    -- portfolio has no confirmed transaction there.
    staleAt :: !(Maybe BlockHeight),
    -- | The block of each of its confirmed transactions on the network,
    -- with its time
    blocks :: ![(BlockHeight, Maybe UTCTime)]
  }
  deriving (Eq, Show)

-- | The activity of a portfolio on a network over the months given, the
-- oldest first. It is worked out from:
--
-- * the zone of the clock of the computer at a time, which says the day a
--   block is dated on
-- * the block that the last sync of the portfolio reached, and whether
--   a later sync of another portfolio still found it in the chain
-- * every other portfolio of the database (the type t'OtherPool'). The
--   rule that cuts the months looks at the block of every confirmed
--   transaction on the network ('firstDaysCounted'): those of the other
--   portfolios are here, and those of this portfolio are in its entries.
-- * the live transactions on the network, of every portfolio, that have an
--   address of the portfolio which its last sync may not have counted as
--   its own ('Haskoin.Wallet.Report.Statement.sharedTxs')
-- * what the figures leave out
-- * the entries of the account of the portfolio
--   ('Haskoin.Wallet.Report.AccountStatement.accountEntry'), in the order
--   the history lists its transactions, the newest first
--
-- The figures stop on the first day that the block of the last sync of
-- the portfolio counts for ('knownThrough'), whatever the other
-- portfolios synced since: a block of theirs above it, dated on an
-- earlier day, brings that day forward and never pushes it back.
--
-- There are three refusals, and the portfolios and the network are named
-- for them. The first is that of the account statement of the portfolio
-- alone, for two states of the chain ('refuseStaleBlock'): the
-- portfolio and every other portfolio that has a confirmed transaction
-- on the network are what that statement rests on, and one of them
-- reached a block that is stale. The wallets are named as in the
-- statement, from the wallets of all the portfolios. The second is that
-- of the same statement for a transaction that the last sync of the
-- portfolio did not read as its own ('refuseUnread'), up to the block of
-- that sync. The third is a history that takes the balance below zero,
-- which a sound history never does, and which the statements refuse too.
monthlyActivity :: (NetworkRecord net) => PortfolioRef -> net -> ZoneAt -> [CalendarMonth] -> SyncedTo -> Staleness -> [OtherPool] -> [SharedTx n] -> LeftOut -> [AccountEntry] -> Either Failure Activity
monthlyActivity ref net zoneAt asked reachedBlock staleness others shared leftOut newestFirst = do
  refuseStaleBlock "figures" naming net staleUnder
  refuseUnread "figures" (OnePortfolio ref) (maybe True (<= syncedToHeight reachedBlock)) naming net shared
  unless (all (>= 0) held) . Left . failureSaying $ belowZeroRefusal ref net
  return
    Activity
      { months = monthActivity <$> asked,
        through = reached,
        unconfirmed = leftOut,
        balances = changes 0 (Map.toAscList dayEnds)
      }
  where
    naming = walletNamingOf (length (nubOrd (map (.refWallet) (ref : map (.ref) others))))
    -- The portfolios with a stale block among those the account
    -- statement of the portfolio alone rests on, in the order of the
    -- portfolios
    staleUnder =
      sortOn fst $
        [(ref, syncedToHeight reachedBlock) | staleness == Stale]
          <> [(other.ref, height) | other <- others, not (null other.blocks), Just height <- [other.staleAt]]
    entries = inChainOrder entryBlock newestFirst
    held = balancesAfter entries
    firstDays = firstDaysCounted zoneAt (concatMap (.blocks) others <> [(entryBlock entry, entryTime entry) | entry <- entries])
    -- The day the figures stop on
    reached = knownThrough zoneAt firstDays reachedBlock
    -- The day an entry counts on: the first day its block counts for,
    -- and the day the figures stop at the latest. A block dated after
    -- the block of the last sync was read by that sync, and so was a
    -- block without a day.
    countedOn entry = maybe reached (min reached) (join (Map.lookup (entryBlock entry) firstDays))
    counted = [(countedOn entry, entry, after) | (entry, after) <- zip entries held]
    -- The balance after the last entry of each day
    dayEnds = Map.fromList [(countedDay, after) | (countedDay, _, after) <- counted]
    -- The entries of each month, in no order: they are added up
    byMonth = Map.fromListWith (<>) [(monthOf countedDay, [entry]) | (countedDay, entry, _) <- counted]
    -- The days on which the balance is another one than on the day before
    changes _ [] = []
    changes before ((ended, after) : later)
      | after == before = changes before later
      | otherwise = BalancePoint ended (fromInteger after) : changes after later
    monthActivity named
      | reached < firstDayOf named = MonthActivity named Nothing
      | reached <= lastDayOf named = MonthActivity named (Just (UpToSync, monthFigures named))
      | otherwise = MonthActivity named (Just (WholeMonth, monthFigures named))
    monthFigures named =
      let inMonth = Map.findWithDefault [] named byMonth
       in MonthFigures
            { transactions = fromIntegral (length inMonth),
              incoming = fromInteger (sum [entryAmount entry | entry <- inMonth, entryAmount entry > 0]),
              outgoing = fromInteger (sum [negate (entryAmount entry) | entry <- inMonth, entryAmount entry < 0]),
              fees = sum [fee | entry <- inMonth, Just fee <- [entryFee entry]],
              closing = maybe 0 (fromInteger . snd) (Map.lookupLE (lastDayOf named) dayEnds)
            }

{- JSON -}

-- | The keys of the activity of a portfolio on a network that it synced
-- with, beside the keys that say where it is: the day the figures stop,
-- what they leave out, the months and the balances. The amounts are in
-- satoshis. The days are days of the clock of the computer, as the
-- months are, written as 2026-12-28.
activityPairs :: Activity -> [Pair]
activityPairs activity =
  [ "synced" .= True,
    "through" .= dayText activity.through,
    "unconfirmed" .= object ["count" .= activity.unconfirmed.count, "amount" .= activity.unconfirmed.amount],
    "months" .= (monthJson <$> activity.months),
    "balances" .= [object ["day" .= dayText point.day, "balance" .= point.balance] | point <- activity.balances]
  ]

-- | The same keys for a network where the portfolio never synced. hw
-- asked no server what happened there, so no key states a figure: no
-- month, no balance, and null for the others.
notSyncedPairs :: [Pair]
notSyncedPairs =
  [ "synced" .= False,
    "through" .= Null,
    "unconfirmed" .= Null,
    "months" .= ([] :: [Value]),
    "balances" .= ([] :: [Value])
  ]

-- | A month in JSON: its year and its month, from 1 to 12, how much of
-- it the figures cover, and the figures. A month the wallet knows
-- nothing of has no key for a figure: a zero would say that nothing
-- happened.
monthJson :: MonthActivity -> Value
monthJson listed =
  object $
    ["year" .= listed.month.year, "month" .= listed.month.month]
      <> case listed.figures of
        Nothing -> ["coverage" .= ("none" :: Text)]
        Just (coverage, figures) ->
          [ "coverage" .= coverageText coverage,
            "transactions" .= figures.transactions,
            "incoming" .= figures.incoming,
            "outgoing" .= figures.outgoing,
            "fees" .= figures.fees,
            "closing" .= figures.closing
          ]

-- | How much of a month its figures cover, as JSON says it
coverageText :: Coverage -> Text
coverageText = \case
  WholeMonth -> "whole"
  UpToSync -> "partial"

-- | The activity of a portfolio on a network back from the keys of
-- 'activityPairs' and 'notSyncedPairs': nothing for a network where the
-- portfolio never synced
parseActivity :: Object -> Parser (Maybe Activity)
parseActivity o = do
  synced <- o .: "synced"
  if synced
    then do
      through <- parseDay =<< o .: "through"
      unconfirmed <- withObject "unconfirmed transactions" (\left -> LeftOut <$> left .: "count" <*> left .: "amount") =<< o .: "unconfirmed"
      months <- mapM parseMonth =<< o .: "months"
      balances <- mapM (withObject "balance of a day" (\point -> BalancePoint <$> (parseDay =<< point .: "day") <*> point .: "balance")) =<< o .: "balances"
      return (Just (Activity months through unconfirmed balances))
    else return Nothing

-- | A month back from 'monthJson'
parseMonth :: Value -> Parser MonthActivity
parseMonth = withObject "month" $ \o -> do
  named <- CalendarMonth <$> o .: "year" <*> o .: "month"
  coverage <- o .: "coverage"
  let figures = MonthFigures <$> o .: "transactions" <*> o .: "incoming" <*> o .: "outgoing" <*> o .: "fees" <*> o .: "closing"
  MonthActivity named <$> case coverage :: Text of
    "none" -> return Nothing
    "whole" -> Just . (,) WholeMonth <$> figures
    "partial" -> Just . (,) UpToSync <$> figures
    other -> fail ("Unknown coverage of a month: " <> show other)

-- | A day as JSON writes it, as in 2026-12-28
dayText :: Day -> Text
dayText = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d"

-- | A day back from 'dayText'
parseDay :: Text -> Parser Day
parseDay written = maybe (fail ("Not a day: " <> show written)) return (parseTimeM False defaultTimeLocale "%Y-%m-%d" (Text.unpack written))

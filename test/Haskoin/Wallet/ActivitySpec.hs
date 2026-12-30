{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The activity of a portfolio month by month, as activity works it
-- out: the months it lists, the figures of a month, how a month is cut,
-- what the wallet knows of a month, of a portfolio whose last sync is
-- older than that of another portfolio too, where a block of that other
-- portfolio stops the figures, the refusal beside a portfolio that read
-- another state of the chain, and the balance of each day.
-- The story of the transactions is that of
-- "Haskoin.Wallet.Report.TestUtils".
module Haskoin.Wallet.ActivitySpec (spec) where

import Data.Either (isRight)
import Data.Maybe (mapMaybe)
import Data.Time (TimeZone, UTCTime (..), fromGregorian, utc)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Activity
import Haskoin.Wallet.Database.BestBlock (SyncedBlock (..))
import Haskoin.Wallet.Database.Portfolio (PortfolioRef (..))
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, Reason (SyncFirst), failureBecause)
import Haskoin.Wallet.Network (AnyNetwork (..), On (..))
import Haskoin.Wallet.Report.AccountStatement
import Haskoin.Wallet.Report.BalanceStatement
import Haskoin.Wallet.Report.Statement
import Haskoin.Wallet.Report.TestUtils
import Haskoin.Wallet.TestUtils hiding (tableRows)
import Haskoin.Wallet.Util (ZoneAt)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Gen, choose, elements, forAll, oneof, vectorOf)

-- portfolio0 receives 50000 in block 800000, and spends 41000 of it in
-- block 800001: 40000 to another address and 1000 of fee. It then holds
-- 50000 - 41000 = 9000. Both blocks are dated 14 Nov 2023 at 22:13:20
-- UTC, 23:13:20 on a clock of Central Europe, unless a test dates them
-- otherwise. A history lists its transactions the newest first.

-- | Months of 2023 and 2024
september, october, november, december, january, february, march :: CalendarMonth
september = CalendarMonth 2023 9
october = CalendarMonth 2023 10
november = CalendarMonth 2023 11
december = CalendarMonth 2023 12
january = CalendarMonth 2024 1
february = CalendarMonth 2024 2
march = CalendarMonth 2024 3

-- | 30 Nov 2023 at 23:30 UTC, which a clock of Central Europe reads as
-- 1 Dec 2023 at 00:30
lateOnNovember30 :: UTCTime
lateOnNovember30 = UTCTime (fromGregorian 2023 11 30) (23 * 3600 + 30 * 60)

-- | The block 800002, dated at the time given, as the best block of
-- btc: what a statement and the activity read of the last sync
syncedAt :: UTCTime -> SyncedTo
syncedAt time = SyncedTo 800002 (fakeBlockHash 2) time

-- | 1 Dec 2023 at 00:01 UTC, 30 Nov 2023 at 23:59 UTC, and 1 Dec 2023 at
-- 00:05 UTC: the times of three blocks around the end of November, the
-- second of which is dated before the first
justInDecember, lastOfNovember, laterInDecember :: UTCTime
justInDecember = UTCTime (fromGregorian 2023 12 1) 60
lastOfNovember = UTCTime (fromGregorian 2023 11 30) (23 * 3600 + 59 * 60)
laterInDecember = UTCTime (fromGregorian 2023 12 1) 300

-- | 5 Mar 2024 at 12:00 UTC: a sync that reached a block of that time
-- knows the whole of February 2024 and of every month before
inMarch :: UTCTime
inMarch = noonOf 2024 3 5

-- | 2 Jan 2024 at 12:00 UTC: a sync that reached a block of that time
-- knows January 2024 in part, and nothing of a later month
inJanuary :: UTCTime
inJanuary = noonOf 2024 1 2

-- | The activity of portfolio0 on btc over the months given, on the
-- clock given: after a sync of portfolio0 that reached the block 800002
-- at the time given ('syncedAt'), with the confirmed transactions of
-- the other portfolios given, and with its own transactions, the newest
-- first. No unconfirmed transaction is counted as left out.
activityOn :: ZoneAt -> [TxInfo 'Btc] -> [CalendarMonth] -> UTCTime -> [TxInfo 'Btc] -> Either Failure Activity
activityOn zoneAt others asked reached = activityAfter (syncedAt reached) zoneAt others asked

-- | That activity after a sync of portfolio0 that reached the block
-- given, which is its settled block too, as for 'reaching'. The other
-- portfolio never synced.
activityAfter :: SyncedTo -> ZoneAt -> [TxInfo 'Btc] -> [CalendarMonth] -> [TxInfo 'Btc] -> Either Failure Activity
activityAfter reached = activityBeside [] (SyncedBlock (syncedToHash reached) (syncedToHeight reached)) reached

-- | That activity beside portfolio1, which has the confirmed
-- transactions of the other portfolios, and whose last sync kept the
-- blocks given first, none when it never synced. The last sync of
-- portfolio0 kept the settled block given, and reached the block given
-- after it.
activityBeside :: [SyncedBlock] -> SyncedBlock -> SyncedTo -> ZoneAt -> [TxInfo 'Btc] -> [CalendarMonth] -> [TxInfo 'Btc] -> Either Failure Activity
activityBeside keptByPortfolio1 settled reached zoneAt others asked transactions =
  monthlyActivity
    mainPortfolioRef
    btc
    zoneAt
    asked
    reached
    settled
    [OtherPool (PortfolioRef 0 1) keptByPortfolio1 (mapMaybe confirmedIn others)]
    (LeftOut 0 0)
    (mapMaybe accountEntry transactions)

-- | A transaction of another portfolio in the block at the height given,
-- dated at the time given
otherIn :: BlockHeight -> UTCTime -> TxInfo 'Btc
otherIn height time = datedAt time (txOnChain spendSeenByPortfolio1 2 (Store.BlockRef height 1) 2 False "")

-- | That activity on a clock of Central Europe in winter, in a database
-- with no other portfolio
activityOver :: [CalendarMonth] -> UTCTime -> [TxInfo 'Btc] -> Either Failure Activity
activityOver = activityOn (const cet) []

-- | What an activity says of each month: nothing, or how much of the
-- month the figures cover and the figures
figuresOf :: Either Failure Activity -> Either Failure [Maybe (Coverage, MonthFigures)]
figuresOf = fmap (\activity -> map (.figures) activity.months)

-- | The balance of each day of an activity
balancesOf :: Either Failure Activity -> Either Failure [BalancePoint]
balancesOf = fmap (.balances)

-- | The payment of 'spent' as portfolio1 sees it: it gains the 40000
seenByPortfolio1 :: TxInfo 'Btc
seenByPortfolio1 = txOnChain spendSeenByPortfolio1 2 (Store.BlockRef 800001 1) 2 False ""

spec :: Spec
spec = do
  describe "The months activity lists" $ do
    it "are the month given alone for one month" $
      monthsUpTo 1 (CalendarMonth 2026 12) `shouldBe` [CalendarMonth 2026 12]

    it "are the months before the one given and that one, the oldest first, into the year before" $
      monthsUpTo 3 (CalendarMonth 2026 1) `shouldBe` [CalendarMonth 2025 11, CalendarMonth 2025 12, CalendarMonth 2026 1]

    -- 14 months that end with December 2026 start with November 2025
    it "are as many as asked, more than a year too" $
      monthsUpTo 14 (CalendarMonth 2026 12)
        `shouldBe` [ CalendarMonth 2025 11,
                     CalendarMonth 2025 12,
                     CalendarMonth 2026 1,
                     CalendarMonth 2026 2,
                     CalendarMonth 2026 3,
                     CalendarMonth 2026 4,
                     CalendarMonth 2026 5,
                     CalendarMonth 2026 6,
                     CalendarMonth 2026 7,
                     CalendarMonth 2026 8,
                     CalendarMonth 2026 9,
                     CalendarMonth 2026 10,
                     CalendarMonth 2026 11,
                     CalendarMonth 2026 12
                   ]

    it "each run from the first day of the month to its last day, the 29th for February of a leap year" $
      (monthOf (fromGregorian 2024 2 14), firstDayOf february, lastDayOf february)
        `shouldBe` (CalendarMonth 2024 2, fromGregorian 2024 2 1, fromGregorian 2024 2 29)

  describe "The figures of a month" $ do
    -- 2 transactions. 50000 came in. 40000 + 1000 of fee = 41000 went
    -- out. 50000 - 41000 = 9000 are left.
    it "are its transactions, what the portfolio received, what it sent with the fees, the fees it paid, and what it held at the end" $
      figuresOf (activityOver [november] inMarch [spent, received]) `shouldBe` Right [whole 2 50000 41000 1000 9000]

    it "are zeros for a month before the first transaction of the portfolio, which held nothing" $
      figuresOf (activityOver [september, october] inMarch [spent, received]) `shouldBe` Right [whole 0 0 0 0 0, whole 0 0 0 0 0]

    -- The 50000 of November stay through December, and 41000 go in
    -- January: 50000 - 41000 = 9000
    it "are zeros with the balance of the month before for a quiet month between two active ones" $
      figuresOf (activityOver [november, december, january] inMarch [datedAt (noonOf 2024 1 20) spent, received])
        `shouldBe` Right [whole 1 50000 0 0 50000, whole 0 0 0 0 50000, whole 1 0 41000 1000 9000]

    it "leave out an unconfirmed transaction" $
      figuresOf (activityOver [november] inMarch [spentUnconfirmed, received]) `shouldBe` Right [whole 1 50000 0 0 50000]

    it "leave out a dead transaction, even one that was in a block" $
      figuresOf (activityOver [november] inMarch [txOnChain spendSummary 2 (Store.BlockRef 800001 1) 0 True "", received])
        `shouldBe` Right [whole 1 50000 0 0 50000]

    it "are refused when the transactions take the balance below zero: such a history is not sound" $
      activityOver [november] inMarch [spent]
        `shouldBe` Left "The transactions of portfolio0 of wallet0 on btc take its balance below zero: hw sync --full reads them again"

  describe "A payment from one portfolio to another" $ do
    -- portfolio0 pays 40000 to portfolio1 with 1000 of fee: 41000 leave
    -- portfolio0, and 40000 reach portfolio1, which pays no fee
    it "is sent with its fee by the portfolio that pays, and received without the fee by the portfolio it pays" $
      ( figuresOf (activityOver [november] inMarch [spent, received]),
        figuresOf (monthlyActivity (PortfolioRef 0 1) btc (const cet) [november] (syncedAt inMarch) (SyncedBlock (fakeBlockHash 2) 800002) [OtherPool mainPortfolioRef [] (mapMaybe confirmedIn [spent, received])] (LeftOut 0 0) (mapMaybe accountEntry [seenByPortfolio1]))
      )
        `shouldBe` (Right [whole 2 50000 41000 1000 9000], Right [whole 1 40000 0 0 40000])

  describe "A month is cut by the blocks, on the clock of the computer" $ do
    -- The block 800001 is dated 30 Nov at 23:30 UTC, which is 1 Dec at
    -- 00:30 one hour ahead of UTC
    it "counts a block dated after midnight on the clock of the computer in the new month" $
      figuresOf (activityOver [november, december] inMarch [datedAt lateOnNovember30 spent, received])
        `shouldBe` Right [whole 1 50000 0 0 50000, whole 1 0 41000 1000 9000]

    it "counts the same block in the old month on a clock at UTC" $
      figuresOf (activityOn (const utc) [] [november, december] inMarch [datedAt lateOnNovember30 spent, received])
        `shouldBe` Right [whole 2 50000 41000 1000 9000, whole 0 0 0 0 9000]

    -- The block 800000 is dated 1 Dec, and the block 800001 after it 30
    -- Nov: the chain had both at the end of November
    it "counts a block dated in the new month in the old one when a later block is dated in the old one" $
      figuresOf (activityOver [november, december] inMarch [datedAt (noonOf 2023 11 30) spent, datedAt (noonOf 2023 12 1) received])
        `shouldBe` Right [whole 2 50000 41000 1000 9000, whole 0 0 0 0 9000]

    -- The later block, 800001, holds a transaction of portfolio1 alone
    it "counts it in the old month too when the later block holds a transaction of another portfolio" $
      figuresOf (activityOn (const cet) [datedAt (noonOf 2023 11 30) seenByPortfolio1] [november, december] inMarch [datedAt (noonOf 2023 12 1) received])
        `shouldBe` Right [whole 1 50000 0 0 50000, whole 0 0 0 0 50000]

  describe "What the wallet knows of a month" $ do
    -- The last sync reached a block dated 2 Jan 2024: November and
    -- December are known whole, January up to that sync, and nothing of
    -- February and March
    it "is all of a month before the last sync, the month of the last sync up to it, and nothing of a later month" $
      figuresOf (activityOver [november, december, january, february, march] inJanuary [spent, received])
        `shouldBe` Right [whole 2 50000 41000 1000 9000, whole 0 0 0 0 9000, upToSync 0 0 0 0 9000, Nothing, Nothing]

    it "has the transactions up to the last sync in the month of that sync" $
      figuresOf (activityOver [december, january] inJanuary [datedAt (noonOf 2024 1 1) spent, received])
        `shouldBe` Right [whole 0 0 0 0 50000, upToSync 1 0 41000 1000 9000]

    it "stops on the day the block of the last sync is dated on" $
      fmap (.through) (activityOver [january] inJanuary [spent, received]) `shouldBe` Right (fromGregorian 2024 1 2)

    -- 31 Dec 2023 at 23:30 UTC is 1 Jan 2024 at 00:30 one hour ahead of
    -- UTC: December is then over
    it "reads the day of the last sync on the clock of the computer" $ do
      let lateOnDecember31 = UTCTime (fromGregorian 2023 12 31) (23 * 3600 + 30 * 60)
          known zoneAt = fmap (\activity -> (activity.through, map (fmap fst . (.figures)) activity.months)) (activityOn zoneAt [] [december, january] lateOnDecember31 [spent, received])
      (known (const cet), known (const utc))
        `shouldBe` ( Right (fromGregorian 2024 1 1, [Just WholeMonth, Just UpToSync]),
                     Right (fromGregorian 2023 12 31, [Just UpToSync, Nothing])
                   )

    -- The sync reached the block 800002, dated 31 Jan at 23:50 UTC. The
    -- block 800001 under it is dated 1 Feb at 00:10 UTC: the wallet knew
    -- it at that sync, and knows nothing of February.
    it "counts a block dated after the block of the last sync in the month of that sync" $
      figuresOf (activityOn (const utc) [] [january, february] (UTCTime (fromGregorian 2024 1 31) (23 * 3600 + 50 * 60)) [datedAt (UTCTime (fromGregorian 2024 2 1) 600) spent, received])
        `shouldBe` Right [upToSync 1 0 41000 1000 9000, Nothing]

    it "comes with the unconfirmed transactions counted as left out" $
      fmap (.unconfirmed) (monthlyActivity mainPortfolioRef btc (const cet) [november] (syncedAt inMarch) (SyncedBlock (fakeBlockHash 2) 800002) [] (LeftOut 1 (-41000)) (mapMaybe accountEntry [received]))
        `shouldBe` Right (LeftOut 1 (-41000))

  describe "What the wallet knows of a portfolio whose last sync is older than that of another portfolio" $ do
    -- The last sync of portfolio0 reached a block dated 20 Nov 2023.
    -- Another portfolio synced later, and has a transaction in the block
    -- 800005, dated 20 Dec 2023.
    it "is the month of its own last sync up to that sync, and nothing of a later month, whatever the other portfolio read since" $
      fmap (\activity -> (activity.through, map (.figures) activity.months)) (activityOn (const cet) [otherIn 800005 (noonOf 2023 12 20)] [november, december, january] (noonOf 2023 11 20) [spent, received])
        `shouldBe` Right (fromGregorian 2023 11 20, [upToSync 2 50000 41000 1000 9000, Nothing, Nothing])

    -- The payment made is in the block 800001, which has no time here.
    -- The last sync of portfolio0 reached a block dated 20 Nov 2023, and
    -- the block 800005 of another portfolio is dated 20 Dec 2023.
    it "counts a block without a time on the day of its own last sync, not on the day of a later block of another portfolio" $
      fmap
        (\activity -> (map (.figures) activity.months, activity.balances))
        ( monthlyActivity
            mainPortfolioRef
            btc
            (const cet)
            [november, december, january]
            (syncedAt (noonOf 2023 11 20))
            (SyncedBlock (fakeBlockHash 2) 800002)
            [OtherPool (PortfolioRef 0 1) [] (mapMaybe confirmedIn [otherIn 800005 (noonOf 2023 12 20)])]
            (LeftOut 0 0)
            [AccountEntry 800001 Nothing (-41000) (Just 1000), AccountEntry 800000 (Just seenTime) 50000 Nothing]
        )
        `shouldBe` Right ([upToSync 2 50000 41000 1000 9000, Nothing, Nothing], [BalancePoint day14 50000, BalancePoint (fromGregorian 2023 11 20) 9000])

  describe "What the wallet knows when a block above the last sync of the portfolio is dated before the block of that sync" $ do
    -- The clock is at UTC. The last sync of portfolio0 reached the block
    -- 800000, dated 1 Dec 2023 at 00:01, which holds the 50000 it
    -- received. Another portfolio synced later, and has a transaction in
    -- the block 800001, dated 30 Nov 2023 at 23:59. That block counts
    -- for 30 Nov, and portfolio0 never read it.
    let stoppedAt800000 asked = activityAfter (SyncedTo 800000 (fakeBlockHash 0) justInDecember) (const utc) [datedAt lastOfNovember seenByPortfolio1] asked [datedAt justInDecember received]

    it "is the month of the higher block up to the last sync, and nothing of the next month, though the block of the sync is dated in that next month" $
      figuresOf (stoppedAt800000 [november, december]) `shouldBe` Right [upToSync 1 50000 0 0 50000, Nothing]

    it "stops on the day the higher block is dated on" $
      fmap (.through) (stoppedAt800000 [november]) `shouldBe` Right (fromGregorian 2023 11 30)

    it "is still all of a month that ended before the day of the higher block" $
      figuresOf (stoppedAt800000 [october, november]) `shouldBe` Right [whole 0 0 0 0 0, upToSync 1 50000 0 0 50000]

    it "has the balance of the last sync on the day the figures stop, and no later day" $
      balancesOf (stoppedAt800000 [november]) `shouldBe` Right [BalancePoint (fromGregorian 2023 11 30) 50000]

    -- The 50000 came on 14 Nov 2023. The last sync of portfolio0 reached
    -- the block 800002, dated 1 Jan 2024 at 00:01, and the block 800005
    -- of another portfolio is dated 31 Dec 2023 at 23:59.
    it "keeps a month with a transaction whole when it ended before the day of the higher block" $
      figuresOf (activityOn (const utc) [otherIn 800005 (UTCTime (fromGregorian 2023 12 31) (23 * 3600 + 59 * 60))] [november, december, january] (UTCTime (fromGregorian 2024 1 1) 60) [received])
        `shouldBe` Right [whole 1 50000 0 0 50000, upToSync 0 0 0 0 50000, Nothing]

  describe "The figures of a portfolio beside a portfolio whose last sync saw another block at one height" $ do
    -- The clock is at UTC. portfolio0 received 50000 in the block
    -- 800000, dated 1 Dec 2023 at 00:01, and its last sync reached the
    -- block 800001, dated 00:05. portfolio1 has the 40000 of a block
    -- 800001 dated 30 Nov 2023 at 23:59, which its own last sync
    -- reached. A block 800001 dated on 30 Nov makes the block 800000
    -- count for 30 Nov: it moves the receipt of portfolio0 from December
    -- to November. It must do so only when it is the block 800001 of the
    -- chain that portfolio0 read.
    let reached800001 = SyncedTo 800001 (fakeBlockHash 1) laterInDecember
        seenOnNovember30 = [datedAt lastOfNovember seenByPortfolio1]
        beside keptByPortfolio1 others = activityBeside keptByPortfolio1 (SyncedBlock (fakeBlockHash 1) 800001) reached800001 (const utc) others [november] [datedAt justInDecember received]
        refusal = failureBecause SyncFirst "The last syncs of portfolio0 and portfolio1 on btc saw two different blocks at height 800001: the chain changed between them, and the figures would mix its two states. Run hw sync first"

    it "are refused when the last sync of the other portfolio reached another block at the height the portfolio reached, and the refusal names both portfolios and the height" $
      beside [SyncedBlock (fakeBlockHash 2) 800001] seenOnNovember30 `shouldBe` Left refusal

    -- portfolio1 went on to the block 800101, and kept the block 800001
    -- of the chain it read as its settled block
    it "are refused when the settled block of the last sync of the other portfolio is another block than the one the portfolio reached" $
      beside [SyncedBlock (fakeBlockHash 8) 800101, SyncedBlock (fakeBlockHash 2) 800001] seenOnNovember30 `shouldBe` Left refusal

    -- portfolio0 went on to the block 800101, and kept the block 800001
    -- of the chain it read as its settled block
    it "are refused when the settled block of the last sync of the portfolio is another block than the one the other portfolio reached" $
      activityBeside [SyncedBlock (fakeBlockHash 2) 800001] (SyncedBlock (fakeBlockHash 1) 800001) (SyncedTo 800101 (fakeBlockHash 8) laterInDecember) (const utc) seenOnNovember30 [november] [datedAt justInDecember received]
        `shouldBe` Left refusal

    -- The receipt counts on 30 Nov: November has it, and closes at 50000
    it "are given when the last sync of the other portfolio reached the same block, and its block then says which day a block counts for" $
      figuresOf (beside [SyncedBlock (fakeBlockHash 1) 800001] seenOnNovember30) `shouldBe` Right [whole 1 50000 0 0 50000]

    -- The receipt stays on 1 Dec: November has nothing
    it "are given when the other portfolio has no confirmed transaction on the network, whatever block its last sync reached" $
      figuresOf (beside [SyncedBlock (fakeBlockHash 2) 800001] []) `shouldBe` Right [whole 0 0 0 0 0]

    it "are refused with the names of the wallets when the database has several wallets" $
      monthlyActivity mainPortfolioRef btc (const utc) [november] reached800001 (SyncedBlock (fakeBlockHash 1) 800001) [OtherPool (PortfolioRef 1 0) [SyncedBlock (fakeBlockHash 2) 800001] (mapMaybe confirmedIn seenOnNovember30)] (LeftOut 0 0) (mapMaybe accountEntry [datedAt justInDecember received])
        `shouldBe` Left (failureBecause SyncFirst "The last syncs of portfolio0 of wallet0 and portfolio0 of wallet1 on btc saw two different blocks at height 800001: the chain changed between them, and the figures would mix its two states. Run hw sync first")

    -- The figures are those of portfolio1 here, and the other portfolio
    -- is portfolio0
    it "are refused with the portfolios named in their order, as a statement names them" $
      monthlyActivity (PortfolioRef 0 1) btc (const utc) [november] reached800001 (SyncedBlock (fakeBlockHash 1) 800001) [OtherPool mainPortfolioRef [SyncedBlock (fakeBlockHash 2) 800001] (mapMaybe confirmedIn seenOnNovember30)] (LeftOut 0 0) (mapMaybe accountEntry [datedAt justInDecember received])
        `shouldBe` Left refusal

  describe "The balance of each day" $ do
    it "is given for each day on which it changed, the oldest first" $
      balancesOf (activityOver [november] inMarch [datedAt (noonOf 2024 1 20) spent, received])
        `shouldBe` Right [BalancePoint (fromGregorian 2023 11 14) 50000, BalancePoint (fromGregorian 2024 1 20) 9000]

    -- 50000 came and 41000 went on the same day
    it "is the balance at the end of the day, after every transaction of that day" $
      balancesOf (activityOver [november] inMarch [spent, received]) `shouldBe` Right [BalancePoint day14 9000]

    -- On 20 Nov, 20000 go in block 800001 and 20000 come in block 800002
    it "is not given for a day whose transactions leave the portfolio with what it held the day before" $
      balancesOf
        ( monthlyActivity
            mainPortfolioRef
            btc
            (const cet)
            [november]
            (syncedAt inMarch)
            (SyncedBlock (fakeBlockHash 2) 800002)
            []
            (LeftOut 0 0)
            [ AccountEntry 800002 (Just (noonOf 2023 11 20)) 20000 Nothing,
              AccountEntry 800001 (Just (noonOf 2023 11 20)) (-20000) (Just 1000),
              AccountEntry 800000 (Just seenTime) 50000 Nothing
            ]
        )
        `shouldBe` Right [BalancePoint day14 50000]

    it "covers the whole life of the portfolio, whatever months are asked" $
      balancesOf (activityOver [march] inMarch [datedAt (noonOf 2024 1 20) spent, received])
        `shouldBe` Right [BalancePoint (fromGregorian 2023 11 14) 50000, BalancePoint (fromGregorian 2024 1 20) 9000]

    it "is that of the day the clock of the computer reads" $
      balancesOf (activityOver [november] inMarch [datedAt lateOnNovember30 spent, received])
        `shouldBe` Right [BalancePoint day14 50000, BalancePoint (fromGregorian 2023 12 1) 9000]

    -- The block 800000 is dated 1 Dec, and the block 800001 after it 30
    -- Nov: both count from 30 Nov
    it "counts a block from the day a later block is dated on, when that day comes first" $
      balancesOf (activityOver [november] inMarch [datedAt (noonOf 2023 11 30) spent, datedAt (noonOf 2023 12 1) received])
        `shouldBe` Right [BalancePoint (fromGregorian 2023 11 30) 9000]

    it "stops on the day of the last sync, with what the portfolio held at that sync" $
      balancesOf (activityOn (const utc) [] [january] (UTCTime (fromGregorian 2024 1 31) (23 * 3600 + 50 * 60)) [datedAt (UTCTime (fromGregorian 2024 2 1) 600) spent, received])
        `shouldBe` Right [BalancePoint day14 50000, BalancePoint (fromGregorian 2024 1 31) 9000]

  describe "The activity and the statements of report" $ do
    -- 50000 are held at the end of November, and 41000 go on 20 Dec
    it "closes a month with the balance the account statement of the next month opens with" $ do
      let history = [datedAt (noonOf 2023 12 20) spent, received]
          opening = fmap (map activityOpening . concatMap activityPortfolios . accountsAssets)
      ( figuresOf (activityOver [november] inMarch history),
        opening (accountStatement EveryWallet (const cet) (PeriodStart (fromGregorian 2023 12 1) cet) (AtEndOf (fromGregorian 2023 12 31) cet) [reaching (syncedAt inMarch) (savings history)])
        )
        `shouldBe` (Right [whole 1 50000 0 0 50000], Right [50000])

    -- 50000 - 41000 = 9000 at the first change address at the end of 14 Nov
    it "gives a day the balance the balance statement of that day gives the portfolio" $ do
      let held = fmap (map (sum . map holdingBalance . holdingsAddresses) . concatMap assetPortfolios . statementAssets)
      ( balancesOf (activityOver [november] inMarch [spent, received]),
        held (balanceStatement EveryWallet (const cet) (AtEndOf day14 cet) [reaching (syncedAt inMarch) (savings [spent, received])])
        )
        `shouldBe` (Right [BalancePoint day14 9000], Right [9000])

    -- The clock is at UTC. portfolio0 stopped at the block 800000, dated
    -- 1 Dec 2023 at 00:01, with the 50000 it received there. portfolio1
    -- reached the block 800001, dated 30 Nov at 23:59, where portfolio0
    -- paid it 40000: portfolio0 has yet to read that payment.
    it "does not give a month as whole when the account statement of that month is refused for a block above the last sync of the portfolio" $ do
      let stoppedAt800000 = SyncedTo 800000 (fakeBlockHash 0) justInDecember
          histories = [reaching stoppedAt800000 (savings [datedAt justInDecember received]), paidInBlock800001 (SyncedTo 800001 (fakeBlockHash 1) lastOfNovember)]
      ( figuresOf (activityAfter stoppedAt800000 (const utc) [datedAt lastOfNovember seenByPortfolio1] [november] [datedAt justInDecember received]),
        statedFigures utc histories november
        )
        `shouldBe` ( Right [upToSync 1 50000 0 0 50000],
                     Left (failureBecause SyncFirst "The last sync of portfolio0 on btc stopped at block 800000, and the statement counts a transaction of block 800001: it could miss transactions. Run hw sync first")
                   )

    -- Both portfolios then reached the block 800002, dated 1 Dec 2023 at
    -- 00:05, and portfolio0 has read its payment of the block 800001:
    -- 50000 received - 40000 sent - 1000 of fee = 9000
    it "gives that month as whole, with the figures of that statement, once both portfolios reached a block above" $ do
      let reachedBoth = SyncedTo 800002 (fakeBlockHash 2) laterInDecember
          own = [datedAt lastOfNovember spent, datedAt justInDecember received]
          november9000 = MonthFigures {transactions = 2, incoming = 50000, outgoing = 41000, fees = 1000, closing = 9000}
      ( figuresOf (activityAfter reachedBoth (const utc) [datedAt lastOfNovember seenByPortfolio1] [november] own),
        statedFigures utc [reaching reachedBoth (savings own), paidInBlock800001 reachedBoth] november
        )
        `shouldBe` (Right [Just (WholeMonth, november9000)], Right november9000)

    -- The clock is at UTC. portfolio0 received 50000 in the block
    -- 800000, dated 1 Dec 2023 at 00:01, and its last sync reached the
    -- block 800001, dated 00:05. portfolio1 has the 40000 of another
    -- block 800001, dated 30 Nov 2023 at 23:59, which its own last sync
    -- reached.
    it "is refused when the account statement of the portfolio alone is refused for another block that another portfolio reached at one height" $ do
      let reached800001 = SyncedTo 800001 (fakeBlockHash 1) laterInDecember
          own = [datedAt justInDecember received]
      ( activityBeside [SyncedBlock (fakeBlockHash 2) 800001] (SyncedBlock (fakeBlockHash 1) 800001) reached800001 (const utc) [datedAt lastOfNovember seenByPortfolio1] [november] own,
        statedFigures utc [reaching reached800001 (savings own), paidInBlock800001 (SyncedTo 800001 (fakeBlockHash 2) lastOfNovember)] november
        )
        `shouldBe` ( Left (failureBecause SyncFirst "The last syncs of portfolio0 and portfolio1 on btc saw two different blocks at height 800001: the chain changed between them, and the figures would mix its two states. Run hw sync first"),
                     Left (failureBecause SyncFirst "The last syncs of portfolio0 and portfolio1 on btc saw two different blocks at height 800001: the chain changed between them, and the statement would mix its two states. Run hw sync first")
                   )

    -- The statement is that of portfolio0 alone, for any period: the
    -- refusal for two states of the chain looks at no date
    prop "answers exactly when the account statement of the portfolio alone is not refused for two states of the chain, whatever blocks the last sync of another portfolio kept" $
      forAll syncedHistory $ \((own, others, reached), (settled, keptByPortfolio1)) ->
        isRight (activityBeside (keptBlocks keptByPortfolio1) settled reached (const cet) others months own)
          `shouldBe` isRight (refuseTwoChains (OnePortfolio mainPortfolioRef) (AnyNetwork btc) (historiesOf reached settled keptByPortfolio1 own others))

    -- The months are those the activity gives as whole. Which months are
    -- whole is stated above, month by month.
    prop "gives a month that it knows whole the figures of the account statement of that month, whatever the dates of the blocks and of the last sync" $
      forAll syncedHistory $ \((own, others, reached), (settled, keptByPortfolio1)) ->
        let wholeMonths = fmap (\activity -> [(listed.month, figures) | listed@(MonthActivity _ (Just (WholeMonth, figures))) <- activity.months]) (activityBeside (keptBlocks keptByPortfolio1) settled reached (const cet) others months own)
         in fmap (map (fmap Right)) wholeMonths `shouldBe` fmap (map (\(month, _) -> (month, statedFigures cet (historiesOf reached settled keptByPortfolio1 own others) month))) wholeMonths

    -- The statement is that of portfolio0 alone, so nothing but the last
    -- sync of portfolio0, and the blocks that the last syncs kept,
    -- refuses it
    prop "knows a month whole exactly when the account statement of that month is not refused, whatever the dates of the blocks, with blocks of another portfolio above the last sync too, and answers with no month when that statement is refused for two states of the chain" $
      forAll syncedHistory $ \((own, others, reached), (settled, keptByPortfolio1)) ->
        let made = [(month, isRight (statedFigures cet (historiesOf reached settled keptByPortfolio1 own others) month)) | month <- months]
         in case activityBeside (keptBlocks keptByPortfolio1) settled reached (const cet) others months own of
              Right activity -> [(listed.month, fmap fst listed.figures == Just WholeMonth) | listed <- activity.months] `shouldBe` made
              Left _ -> made `shouldBe` [(month, False) | month <- months]
  where
    months = [october, november, december, january, february]
    -- portfolio1 with the 40000 that portfolio0 paid it in the block
    -- 800001, dated 30 Nov 2023 at 23:59 UTC, after a sync that reached
    -- the block given
    paidInBlock800001 reached = reaching reached (PortfolioHistory (PortfolioRef 0 1) "" "Spending" [On btc (PoolHistory PoolNeverSynced [ListedTx (datedAt lastOfNovember seenByPortfolio1) Nothing])])
    -- The two blocks a last sync kept, the block it reached first, or
    -- none for a portfolio that never synced
    keptBlocks = maybe [] (\(reachedBlock, settledBlock) -> [reachedBlock, settledBlock])

-- | A history ('datedHistory') with the blocks that the two last syncs
-- kept beside the block that portfolio0 reached: the settled block of
-- portfolio0, and for portfolio1 the block it reached and its settled
-- block, or nothing when it never synced.
--
-- The chain that portfolio0 read has the hash 9 at every height here,
-- as the block it reached has. Its settled block is a hundred blocks
-- below that block. The last sync of portfolio1 reached the same height,
-- the height a hundred blocks below or above it, where one of its two
-- blocks meets one of portfolio0, or the next height, where none does.
-- Each of its two blocks is of the chain of portfolio0, or of another
-- state of the chain, with the hash 7.
syncedHistory :: Gen (([TxInfo 'Btc], [TxInfo 'Btc], SyncedTo), (SyncedBlock, Maybe (SyncedBlock, SyncedBlock)))
syncedHistory = do
  history@(_, _, reached) <- datedHistory
  let height = syncedToHeight reached
      blockAtHeight at = (`SyncedBlock` at) <$> elements [fakeBlockHash 9, fakeBlockHash 7]
  reachedByPortfolio1 <- elements [height - 100, height, height + 1, height + 100]
  keptByPortfolio1 <- oneof [return Nothing, Just <$> ((,) <$> blockAtHeight reachedByPortfolio1 <*> blockAtHeight (reachedByPortfolio1 - 100))]
  return (history, (SyncedBlock (fakeBlockHash 9) (height - 100), keptByPortfolio1))

-- | A history of portfolio0, the newest first, the confirmed
-- transactions of another portfolio, and the block that the last sync
-- of portfolio0 reached.
--
-- portfolio0 receives 50000 up to five times, each in a block of its
-- own, and spends 41000 after each but the last in the next block. The
-- other portfolio has up to three transactions in blocks between those,
-- or in one of the two blocks after them. Each block is dated at any
-- minute from 25 Oct 2023 to 5 Feb 2024, whatever its height, so the
-- dates do not follow the order of the blocks. The last sync of
-- portfolio0 reached the block right above its own transactions, which
-- leaves those two blocks of the other portfolio above it, or the block
-- 800100, above them all. That block is dated on any day from 1 Nov
-- 2023 to 5 Mar 2024.
datedHistory :: Gen ([TxInfo 'Btc], [TxInfo 'Btc], SyncedTo)
datedHistory = do
  receipts <- choose (1, 5)
  let own = take (2 * receipts - 1) (cycle [paymentSummary, spendSummary])
  ownTimes <- vectorOf (length own) anyMinute
  otherCount <- choose (0, 3)
  otherBlocks <- vectorOf otherCount (elements [0 .. length own + 2])
  otherTimes <- vectorOf otherCount anyMinute
  reachedHeight <- elements [800000 + 2 * fromIntegral (length own), 800100]
  syncedDays <- choose (0, 125)
  return
    ( reverse [datedAt time (txOnChain summary (fromIntegral number) (Store.BlockRef (800000 + 2 * fromIntegral number) 1) 2 False "") | (number, summary, time) <- zip3 [0 :: Int ..] own ownTimes],
      [datedAt time (txOnChain paymentSummary (100 + fromIntegral number) (Store.BlockRef (799999 + 2 * fromIntegral block) 1) 2 False "") | (number, block, time) <- zip3 [0 :: Int ..] otherBlocks otherTimes],
      SyncedTo reachedHeight (fakeBlockHash 9) (UTCTime (toEnum (fromEnum (fromGregorian 2023 11 1) + syncedDays)) (12 * 3600))
    )
  where
    -- 104 days of 1440 minutes from 25 Oct 2023 at 00:00 UTC
    anyMinute = do
      minutes <- choose (0, 104 * 1440 - 1 :: Integer)
      return (UTCTime (fromGregorian 2023 10 25) (fromInteger (60 * minutes)))

-- | The histories of every portfolio as a statement reads them:
-- portfolio0 with its transactions, after a sync that reached the block
-- given first and kept the settled block given after it, and portfolio1
-- with the transactions of the other portfolio, after a sync that
-- reached the first block given for it, on 5 Mar 2024, and kept the
-- second as its settled block, or never synced
historiesOf :: SyncedTo -> SyncedBlock -> Maybe (SyncedBlock, SyncedBlock) -> [TxInfo 'Btc] -> [TxInfo 'Btc] -> [PortfolioHistory]
historiesOf reached settled keptByPortfolio1 own others =
  [ reachingAbove settled reached (savings own),
    maybe id (\(reachedBlock, settledBlock) -> reachingAbove settledBlock (SyncedTo reachedBlock.syncedHeight reachedBlock.syncedHash inMarch)) keptByPortfolio1 $
      PortfolioHistory (PortfolioRef 0 1) "" "Spending" [On btc (PoolHistory PoolNeverSynced [ListedTx info Nothing | info <- others])]
  ]

-- | What the account statement of report says of a month for
-- portfolio0 alone, from the first day of the month to its last day, as
-- activity gives the figures of a month, on a clock that stays in the
-- zone given and from the histories of every portfolio: or why the
-- statement is refused
statedFigures :: TimeZone -> [PortfolioHistory] -> CalendarMonth -> Either Failure MonthFigures
statedFigures zone histories month = do
  statement <- accountStatement (OnePortfolio mainPortfolioRef) (const zone) (PeriodStart (firstDayOf month) zone) (AtEndOf (lastDayOf month) zone) histories
  case concatMap activityPortfolios (accountsAssets statement) of
    [account] ->
      Right
        MonthFigures
          { transactions = fromIntegral (length (activityLines account)),
            incoming = fromInteger (activityReceived account),
            outgoing = fromInteger (activitySent account),
            fees = sum [fee | line <- activityLines account, Just fee <- [lineFee line]],
            closing = activityClosing account
          }
    accounts -> error ("Not the one account of portfolio0: " <> show (length accounts))

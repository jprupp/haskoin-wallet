{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What activity answers from a database: the months up to the one of
-- the clock, the figures of the active portfolio alone, what the
-- unconfirmed transactions would change, the networks it shows, the
-- zone of the clock at the time of each block, where the figures stop
-- for each of two portfolios whose last syncs differ, and the refusal
-- when their last syncs saw two states of the chain. Each test has a
-- database of its own in a file, and a clock of its own.
-- "Haskoin.Wallet.ActivitySpec" has the rules of the figures.
module Haskoin.Wallet.Commands.ActivitySpec (spec) where

import Control.Monad (void, when)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Trans.Class (lift)
import Data.Default (def)
import Data.Time (Day, TimeZone (..), UTCTime (..), fromGregorian, utc)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Activity
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Commands.Activity (Clock (..), activityAnswer)
import Haskoin.Wallet.Database (DB, Pool (..))
import Haskoin.Wallet.Database.Address (genExtAddress)
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.TxInfo (markTxInfoDead, repsertSummary)
import Haskoin.Wallet.Failure (Failure, Reason (SyncFirst), failureBecause, failureText)
import Haskoin.Wallet.Keys (AccountKind (..))
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.Report.Statement (SyncedTo (..))
import Haskoin.Wallet.Report.TestUtils (syncedInJanuary, upToSync, whole)
import Haskoin.Wallet.TestUtils
import Numeric.Natural (Natural)
import Test.Hspec

-- The story is that of the shared summaries. portfolio0 of wallet0
-- receives 50000 in block 800000, and spends 41000 of it in block
-- 800001: 40000 to another address and 1000 of fee. It then holds 9000.
-- Both blocks are dated 14 Nov 2023 at 22:13:20 UTC unless a test dates
-- them otherwise. The last sync reached the block 800002, dated 2 Jan
-- 2024 at 12:00 UTC ('syncedInJanuary').

-- | portfolio0 of the test wallet with its first receiving address on
-- btc, the payment received and the payment made at the times given,
-- synced in January 2024 ('syncedInJanuary')
paidAndSpentAt :: UTCTime -> UTCTime -> ExceptT Failure (DB IO) (Pool 'Btc)
paidAndSpentAt paidTime spentTime = do
  pool <- testPool
  (account, _) <- testNewAcc
  _ <- genExtAddress def account ""
  _ <- lift $ repsertSummary pool (fakeTxHash 1) (Store.BlockRef 800000 1) paidTime paymentSummary Nothing
  _ <- lift $ repsertSummary pool (fakeTxHash 2) (Store.BlockRef 800001 1) spentTime spendSummary Nothing
  poolSyncedTo syncedInJanuary pool
  return pool

-- | That portfolio with both payments dated at 'seenTime'
paidAndSpent :: ExceptT Failure (DB IO) (Pool 'Btc)
paidAndSpent = paidAndSpentAt seenTime seenTime

-- | What activity answers in the wallet the action prepares, for as many
-- months as given up to the day given, on a clock of Central Europe in
-- winter, on every shown network or on the one given
activityOn :: Day -> Natural -> Maybe AnyNetwork -> ExceptT Failure (DB IO) a -> IO Response
activityOn = activityAt (const cet)

-- | That answer on a clock whose zone at a time is given
activityAt :: (UTCTime -> TimeZone) -> Day -> Natural -> Maybe AnyNetwork -> ExceptT Failure (DB IO) a -> IO Response
activityAt zoneAt today months netM prepare = either (fail . failureText) return =<< answeredAt zoneAt today months netM prepare

-- | That answer, or the failure of the command
answeredAt :: (UTCTime -> TimeZone) -> Day -> Natural -> Maybe AnyNetwork -> ExceptT Failure (DB IO) a -> IO (Either Failure Response)
answeredAt zoneAt today months netM prepare =
  inScratchDirectory $ \dir -> do
    wallet <- walletInDirectory dir prepare
    inDatabaseFile (dir <> "/portfolios.sqlite") (runExceptT (activityAnswer wallet (Clock today (return . zoneAt)) netM months))

-- | The months of the answer for btc, each with its figures, when the
-- answer is about btc alone
monthsOf :: Response -> Either String [MonthActivity]
monthsOf (ResponseActivity [(place, Just activity)]) | place == mainPlace = Right activity.months
monthsOf other = Left (show other)

spec :: Spec
spec =
  describe "The command activity" $ do
    -- On 15 Jan 2024, three months are November, December and January.
    -- The sync of 2 Jan knows January in part. 50000 - 41000 = 9000.
    it "answers with the months up to the one of the clock, the day the figures stop, and the balance of each day" $
      activityOn (fromGregorian 2024 1 15) 3 Nothing paidAndSpent
        `shouldReturn` ResponseActivity
          [ ( mainPlace,
              Just
                Activity
                  { months =
                      [ MonthActivity (CalendarMonth 2023 11) (whole 2 50000 41000 1000 9000),
                        MonthActivity (CalendarMonth 2023 12) (whole 0 0 0 0 9000),
                        MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 9000)
                      ],
                    through = fromGregorian 2024 1 2,
                    unconfirmed = LeftOut 0 0,
                    balances = [BalancePoint (fromGregorian 2023 11 14) 9000]
                  }
            )
          ]

    it "has no figures for the months after the last sync, in a wallet that is behind" $
      (monthsOf <$> activityOn (fromGregorian 2024 3 15) 3 Nothing paidAndSpent)
        `shouldReturn` Right [MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 9000), MonthActivity (CalendarMonth 2024 2) Nothing, MonthActivity (CalendarMonth 2024 3) Nothing]

    -- A second payment of 50000 that no block holds yet
    it "counts the unconfirmed transactions of the portfolio as left out, with what they would change, and no figure counts them" $ do
      answered <-
        activityOn (fromGregorian 2024 1 15) 1 Nothing $ do
          pool <- paidAndSpent
          lift $ repsertSummary pool (fakeTxHash 3) (Store.MemRef 1704196900) (noonOf 2024 1 2) paymentSummary Nothing
      case answered of
        ResponseActivity [(_, Just activity)] ->
          (activity.unconfirmed, activity.months, activity.balances)
            `shouldBe` (LeftOut 1 50000, [MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 9000)], [BalancePoint (fromGregorian 2023 11 14) 9000])
        other -> expectationFailure (show other)

    -- portfolio0 of wallet1 has an unconfirmed payment of its own
    it "leaves the unconfirmed transactions of another portfolio out of that count" $ do
      answered <-
        activityOn (fromGregorian 2024 1 15) 1 Nothing $ do
          _ <- paidAndSpent
          otherPool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
          lift $ repsertSummary otherPool (fakeTxHash 8) (Store.MemRef 1704196900) (noonOf 2024 1 2) paymentSummary Nothing
      case answered of
        ResponseActivity [(_, Just activity)] -> activity.unconfirmed `shouldBe` LeftOut 0 0
        other -> expectationFailure (show other)

    -- The payment received is in the block 800000, dated 1 Dec. The block
    -- 800001 holds a transaction of wallet1 alone, and is dated 30 Nov:
    -- the chain had both blocks at the end of November.
    it "cuts a month with the blocks of every portfolio on the network" $
      ( monthsOf
          <$> activityOn
            (fromGregorian 2024 1 15)
            3
            Nothing
            ( do
                pool <- testPool
                (account, _) <- testNewAcc
                _ <- genExtAddress def account ""
                _ <- lift $ repsertSummary pool (fakeTxHash 1) (Store.BlockRef 800000 1) (noonOf 2023 12 1) paymentSummary Nothing
                poolSyncedTo syncedInJanuary pool
                otherPool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
                lift $ repsertSummary otherPool (fakeTxHash 8) (Store.BlockRef 800001 1) (noonOf 2023 11 30) paymentSummary Nothing
            )
      )
        `shouldReturn` Right
          [ MonthActivity (CalendarMonth 2023 11) (whole 1 50000 0 0 50000),
            MonthActivity (CalendarMonth 2023 12) (whole 0 0 0 0 50000),
            MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 50000)
          ]

    -- The clock is two hours ahead of UTC in summer and one in winter.
    -- 30 Sep at 22:30 UTC is then 1 Oct at 00:30, and 30 Nov at 23:30 UTC
    -- is 1 Dec at 00:30.
    it "reads the day of each block with the zone the clock had at the time of that block" $ do
      let summerUntilNovember time = if time < noonOf 2023 10 29 then TimeZone 120 True "CEST" else cet
      ( monthsOf
          <$> activityAt
            summerUntilNovember
            (fromGregorian 2024 1 15)
            5
            Nothing
            (paidAndSpentAt (UTCTime (fromGregorian 2023 9 30) (22 * 3600 + 30 * 60)) (UTCTime (fromGregorian 2023 11 30) (23 * 3600 + 30 * 60)))
        )
        `shouldReturn` Right
          [ MonthActivity (CalendarMonth 2023 9) (whole 0 0 0 0 0),
            MonthActivity (CalendarMonth 2023 10) (whole 1 50000 0 0 50000),
            MonthActivity (CalendarMonth 2023 11) (whole 0 0 0 0 50000),
            MonthActivity (CalendarMonth 2023 12) (whole 1 0 41000 1000 9000),
            MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 9000)
          ]

    -- The portfolio has an address on bch, and never synced there
    it "says of a network where the portfolio has an address and never synced that it is not synced, with no figure" $ do
      answered <-
        activityOn (fromGregorian 2024 1 15) 1 Nothing $ do
          _ <- paidAndSpent
          (account, _) <- testNewAccBch
          genExtAddress def account ""
      case answered of
        ResponseActivity [(first, Just _), (second, Nothing)] -> (first, second) `shouldBe` (mainPlace, Place mainPortfolioRef (AnyNetwork bch))
        other -> expectationFailure (show other)

    it "answers about the one network of --network" $ do
      answered <-
        activityOn (fromGregorian 2024 1 15) 1 (Just (AnyNetwork bch)) $ do
          _ <- paidAndSpent
          (account, _) <- testNewAccBch
          genExtAddress def account ""
      answered `shouldBe` ResponseActivity [(Place mainPortfolioRef (AnyNetwork bch), Nothing)]

    -- portfolio1 is the active one. It has an address on btc, synced as
    -- portfolio0 did, and received the 40000 that portfolio0 paid.
    it "answers about the active portfolio alone" $
      activityOn
        (fromGregorian 2024 1 15)
        1
        Nothing
        ( do
            _ <- paidAndSpent
            second <- activeSecondPortfolio
            lift $ repsertSummary (portfolioPool second btc) (fakeTxHash 2) (Store.BlockRef 800001 1) seenTime spendSeenByPortfolio1 Nothing
        )
        `shouldReturn` ResponseActivity
          [ ( Place (PortfolioRef 0 1) (AnyNetwork btc),
              Just (Activity [MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 40000)] (fromGregorian 2024 1 2) (LeftOut 0 0) [BalancePoint (fromGregorian 2023 11 14) 40000])
            )
          ]

    -- portfolio1 is the active one, synced, and has no transaction
    it "leaves out a network where the portfolio synced and has no transaction, as a listing does" $
      activityOn (fromGregorian 2024 1 15) 1 Nothing (paidAndSpent >> activeSecondPortfolio) `shouldReturn` ResponseActivity []

    -- The one payment of 50000 is in no block
    it "gives the months of a network where the one transaction of the portfolio is unconfirmed, with zeros" $
      activityOn
        (fromGregorian 2024 1 15)
        1
        Nothing
        ( do
            pool <- testPool
            (account, _) <- testNewAcc
            _ <- genExtAddress def account ""
            poolSyncedTo syncedInJanuary pool
            lift $ repsertSummary pool (fakeTxHash 1) (Store.MemRef 1704196900) (noonOf 2024 1 2) paymentSummary Nothing
        )
        `shouldReturn` ResponseActivity
          [(mainPlace, Just (Activity [MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 0)] (fromGregorian 2024 1 2) (LeftOut 1 50000) []))]

    -- The payment of 50000 was in the block 800000, and is dead
    it "gives the months of a network where the one transaction of the portfolio is dead, with zeros, as txs lists it" $
      activityOn
        (fromGregorian 2024 1 15)
        1
        Nothing
        ( do
            pool <- testPool
            (account, _) <- testNewAcc
            _ <- genExtAddress def account ""
            _ <- lift $ repsertSummary pool (fakeTxHash 1) (Store.BlockRef 800000 1) seenTime paymentSummary Nothing
            lift $ markTxInfoDead pool 800002 (fakeTxHash 1)
            poolSyncedTo syncedInJanuary pool
        )
        `shouldReturn` ResponseActivity
          [(mainPlace, Just (Activity [MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 0)] (fromGregorian 2024 1 2) (LeftOut 0 0) []))]

    -- The last sync of portfolio0 reached the block 800001, dated 20 Nov
    -- 2023. A sync of portfolio1 then reached the block 800002, dated
    -- 15 Jan 2024, today, which is the best block of btc since.
    it "stops the figures of a portfolio at its own last sync, two months old, when another portfolio of the network synced today: the month of that sync is partial, and the later months have no figure" $
      activityOn (fromGregorian 2024 1 15) 3 Nothing oneSyncedInNovember
        `shouldReturn` ResponseActivity
          [ ( mainPlace,
              Just
                Activity
                  { months =
                      [ MonthActivity (CalendarMonth 2023 11) (upToSync 2 50000 41000 1000 9000),
                        MonthActivity (CalendarMonth 2023 12) Nothing,
                        MonthActivity (CalendarMonth 2024 1) Nothing
                      ],
                    through = fromGregorian 2023 11 20,
                    unconfirmed = LeftOut 0 0,
                    balances = [BalancePoint (fromGregorian 2023 11 14) 9000]
                  }
            )
          ]

    -- The clock is at UTC, and reads 15 Dec 2023. portfolio0 received
    -- 50000 in the block 800000, dated 1 Dec 2023 at 00:01, where its
    -- last sync stopped. portfolio1 synced after it: the 40000 that
    -- portfolio0 paid it are in the block 800001, dated 30 Nov 2023 at
    -- 23:59, which portfolio0 has yet to read.
    it "stops the figures of a portfolio on the day of a block above its last sync, which holds a transaction of another portfolio and is dated the day before its own block: that month is partial, and the next one has no figure" $
      activityAt (const utc) (fromGregorian 2023 12 15) 2 Nothing stoppedUnderEarlierBlock
        `shouldReturn` ResponseActivity
          [ ( mainPlace,
              Just
                Activity
                  { months =
                      [ MonthActivity (CalendarMonth 2023 11) (upToSync 1 50000 0 0 50000),
                        MonthActivity (CalendarMonth 2023 12) Nothing
                      ],
                    through = fromGregorian 2023 11 30,
                    unconfirmed = LeftOut 0 0,
                    balances = [BalancePoint (fromGregorian 2023 11 30) 50000]
                  }
            )
          ]

    -- The clock is at UTC, and reads 15 Dec 2023. portfolio0 received
    -- 50000 in the block 800000, dated 1 Dec 2023 at 00:01, and its last
    -- sync reached the block 800002, dated 00:05. portfolio1 has the
    -- 40000 of a block 800001 dated 30 Nov 2023 at 23:59, where its own
    -- last sync stopped. The chain replaced that block before the sync
    -- of portfolio0, which no longer found it: it is stale.
    it "is refused, as the account statement of the portfolio is, when the last sync of another portfolio that has a confirmed transaction reached a block that is stale" $
      answeredAt (const utc) (fromGregorian 2023 12 15) 2 Nothing (reached800002Beside True (\pool -> stoppedAt800001 pool >> poolStale pool))
        `shouldReturn` Left (failureBecause SyncFirst "The block that the last sync of portfolio1 on btc reached, at height 800001, was not in the chain at a later sync of another portfolio: the figures would count blocks that the chain may have replaced. Run hw sync first")

    -- Here it is the block 800002 of portfolio0 that a sync of
    -- portfolio1 no longer found
    it "is refused when the last sync of the portfolio itself reached a block that is stale" $
      answeredAt (const utc) (fromGregorian 2023 12 15) 2 Nothing (reached800002Beside True stoppedAt800001 >> testPool >>= poolStale)
        `shouldReturn` Left (failureBecause SyncFirst "The block that the last sync of portfolio0 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the figures would count blocks that the chain may have replaced. Run hw sync first")

    -- The block 800001 of portfolio1 is in the chain that portfolio0
    -- read. Dated 30 Nov, it makes the block 800000 count for 30 Nov:
    -- the receipt of portfolio0 is of November.
    it "answers when no block is stale, and the block of that other portfolio says which day a block counts for" $
      answeredAt (const utc) (fromGregorian 2023 12 15) 2 Nothing (reached800002Beside True stoppedAt800001)
        `shouldReturn` Right
          ( ResponseActivity
              [ ( mainPlace,
                  Just
                    Activity
                      { months =
                          [ MonthActivity (CalendarMonth 2023 11) (whole 1 50000 0 0 50000),
                            MonthActivity (CalendarMonth 2023 12) (upToSync 0 0 0 0 50000)
                          ],
                        through = fromGregorian 2023 12 1,
                        unconfirmed = LeftOut 0 0,
                        balances = [BalancePoint (fromGregorian 2023 11 30) 50000]
                      }
                )
              ]
          )

    -- portfolio1 has no transaction here: its block dates nothing, and
    -- the receipt of portfolio0 stays on 1 Dec
    it "answers when the other portfolio reached a block that is stale and has no confirmed transaction on the network" $
      answeredAt (const utc) (fromGregorian 2023 12 15) 2 Nothing (reached800002Beside False (\pool -> stoppedAt800001 pool >> poolStale pool))
        `shouldReturn` Right
          ( ResponseActivity
              [ ( mainPlace,
                  Just
                    Activity
                      { months =
                          [ MonthActivity (CalendarMonth 2023 11) (whole 0 0 0 0 0),
                            MonthActivity (CalendarMonth 2023 12) (upToSync 1 50000 0 0 50000)
                          ],
                        through = fromGregorian 2023 12 1,
                        unconfirmed = LeftOut 0 0,
                        balances = [BalancePoint (fromGregorian 2023 12 1) 50000]
                      }
                )
              ]
          )

    -- The same wallet, with portfolio1 active: it received the 40000 that
    -- portfolio0 paid, and its own sync is of today, 15 Jan 2024
    it "gives the portfolio that synced today its figures up to today, whatever the last sync of the other portfolio" $
      activityOn (fromGregorian 2024 1 15) 3 Nothing (oneSyncedInNovember >>= lift . setActivePortfolio . (.portfolioId))
        `shouldReturn` ResponseActivity
          [ ( Place (PortfolioRef 0 1) (AnyNetwork btc),
              Just
                Activity
                  { months =
                      [ MonthActivity (CalendarMonth 2023 11) (whole 1 40000 0 0 40000),
                        MonthActivity (CalendarMonth 2023 12) (whole 0 0 0 0 40000),
                        MonthActivity (CalendarMonth 2024 1) (upToSync 0 0 0 0 40000)
                      ],
                    through = fromGregorian 2024 1 15,
                    unconfirmed = LeftOut 0 0,
                    balances = [BalancePoint (fromGregorian 2023 11 14) 40000]
                  }
            )
          ]

    -- The last sync of portfolio0 reached the block 800002, dated 31 Jan
    -- 2024 at 22:50 UTC, which is 23:50 on the clock. The block 800001
    -- under it, which holds the payment made, is dated 1 Feb at 00:10 on
    -- the clock: the payment counts on 31 Jan.
    it "counts a transaction whose block is dated after the block of the last sync on the day of that sync" $
      activityOn
        (fromGregorian 2024 2 15)
        2
        Nothing
        ( do
            pool <- paidAndSpentAt seenTime (UTCTime (fromGregorian 2024 1 31) (23 * 3600 + 10 * 60))
            poolSyncedTo (SyncedTo 800002 (fakeBlockHash 2) (UTCTime (fromGregorian 2024 1 31) (22 * 3600 + 50 * 60))) pool
        )
        `shouldReturn` ResponseActivity
          [ ( mainPlace,
              Just
                Activity
                  { months =
                      [ MonthActivity (CalendarMonth 2024 1) (upToSync 1 0 41000 1000 9000),
                        MonthActivity (CalendarMonth 2024 2) Nothing
                      ],
                    through = fromGregorian 2024 1 31,
                    unconfirmed = LeftOut 0 0,
                    balances = [BalancePoint (fromGregorian 2023 11 14) 50000, BalancePoint (fromGregorian 2024 1 31) 9000]
                  }
            )
          ]
  where
    -- portfolio1 of the test wallet, with an address on btc, synced in
    -- January 2024, as the active portfolio
    activeSecondPortfolio = do
      second <- nextPortfolioOf testMnemonic
      (account, _) <- accountOf second btc Bip44
      _ <- genExtAddress def account ""
      poolSyncedTo syncedInJanuary (portfolioPool second btc)
      lift $ setActivePortfolio second.portfolioId
      return second
    -- portfolio0, with the payment received and the payment made, whose
    -- last sync reached the block 800001, dated 20 Nov 2023 at 12:00 UTC.
    -- Then portfolio1 of the test wallet, with the 40000 that portfolio0
    -- paid, whose sync reached the block 800002, dated 15 Jan 2024 at
    -- 12:00 UTC. portfolio0 stays the active one.
    oneSyncedInNovember = do
      pool <- paidAndSpent
      poolSyncedTo (SyncedTo 800001 (fakeBlockHash 1) (noonOf 2023 11 20)) pool
      second <- nextPortfolioOf testMnemonic
      (account, _) <- accountOf second btc Bip44
      _ <- genExtAddress def account ""
      _ <- lift $ repsertSummary (portfolioPool second btc) (fakeTxHash 2) (Store.BlockRef 800001 1) seenTime spendSeenByPortfolio1 Nothing
      poolSyncedTo (SyncedTo 800002 (fakeBlockHash 2) (noonOf 2024 1 15)) (portfolioPool second btc)
      return second
    -- portfolio0, with the payment received in the block 800000, dated
    -- 1 Dec 2023 at 00:01 UTC, which its last sync reached. Then
    -- portfolio1 of the test wallet, with the 40000 that portfolio0 paid
    -- in the block 800001, dated 30 Nov 2023 at 23:59 UTC, which its own
    -- sync reached. portfolio0 stays the active one.
    stoppedUnderEarlierBlock = do
      pool <- testPool
      (account, _) <- testNewAcc
      _ <- genExtAddress def account ""
      _ <- lift $ repsertSummary pool (fakeTxHash 1) (Store.BlockRef 800000 1) justInDecember paymentSummary Nothing
      poolSyncedTo (SyncedTo 800000 (fakeBlockHash 0) justInDecember) pool
      second <- nextPortfolioOf testMnemonic
      (secondAccount, _) <- accountOf second btc Bip44
      _ <- genExtAddress def secondAccount ""
      _ <- lift $ repsertSummary (portfolioPool second btc) (fakeTxHash 2) (Store.BlockRef 800001 1) lastOfNovember spendSeenByPortfolio1 Nothing
      poolSyncedTo (SyncedTo 800001 (fakeBlockHash 1) lastOfNovember) (portfolioPool second btc)
    -- 1 Dec 2023 at 00:01 UTC, and 30 Nov 2023 at 23:59 UTC
    justInDecember = UTCTime (fromGregorian 2023 12 1) 60
    lastOfNovember = UTCTime (fromGregorian 2023 11 30) (23 * 3600 + 59 * 60)
    -- portfolio0, with the payment received in the block 800000, dated
    -- 1 Dec 2023 at 00:01 UTC, whose last sync reached the block 800002,
    -- dated 00:05 UTC. Then portfolio1 of the test wallet, with the
    -- 40000 of a block 800001 dated 30 Nov 2023 at 23:59 UTC when asked,
    -- after a last sync that the function given stores. portfolio0 stays
    -- the active one.
    reached800002Beside :: Bool -> (Pool 'Btc -> ExceptT Failure (DB IO) ()) -> ExceptT Failure (DB IO) ()
    reached800002Beside paid syncPortfolio1 = do
      pool <- testPool
      (account, _) <- testNewAcc
      _ <- genExtAddress def account ""
      _ <- lift $ repsertSummary pool (fakeTxHash 1) (Store.BlockRef 800000 1) justInDecember paymentSummary Nothing
      poolSyncedTo (SyncedTo 800002 (fakeBlockHash 2) (UTCTime (fromGregorian 2023 12 1) 300)) pool
      second <- nextPortfolioOf testMnemonic
      (secondAccount, _) <- accountOf second btc Bip44
      _ <- genExtAddress def secondAccount ""
      when paid . void . lift $ repsertSummary (portfolioPool second btc) (fakeTxHash 2) (Store.BlockRef 800001 1) lastOfNovember spendSeenByPortfolio1 Nothing
      syncPortfolio1 (portfolioPool second btc)
    -- A last sync that reached the block 800001, dated 30 Nov 2023 at
    -- 23:59 UTC
    stoppedAt800001 :: Pool 'Btc -> ExceptT Failure (DB IO) ()
    stoppedAt800001 = poolSyncedTo (SyncedTo 800001 (fakeBlockHash 1) lastOfNovember)

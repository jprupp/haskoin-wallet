{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | activity as a user runs it: hw itself, against a fake store. The
-- months it answers with end with the month of the clock of the computer,
-- which no test sets, so each test here states what holds on any day and
-- at any time. The transactions of the fake store are dated 14 Nov 2023
-- at 22:13:20 UTC, years before the months asked for: these months have
-- no transaction, and the balance that the confirmed transactions left.
--
-- The best block of the fake store is dated three minutes before the
-- test. The months before the running one then have figures. The running
-- month has figures too, but for the first three minutes of a month, so
-- no test here reads it. A test that reads the day the figures stop on
-- first dates the last sync of each portfolio on 2 Jan 2024
-- ('lastSyncInJanuary').
--
-- "Haskoin.Wallet.Workflow.JsonActivitySpec" has whole answers on a clock
-- that the test sets, "Haskoin.Wallet.Commands.ActivitySpec" what the
-- command reads from a database, and "Haskoin.Wallet.ActivitySpec" the
-- rules of the figures.
module Haskoin.Wallet.Workflow.ActivitySpec (spec) where

import Data.IORef (writeIORef)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin
import Haskoin.Wallet.Activity
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Database.Portfolio (Place (..), PortfolioRef (..))
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import Numeric.Natural (Natural)
import System.Exit (ExitCode (..))
import Test.Hspec

-- | The activity of portfolio0 on btc, when the answer is about btc alone
activityOnBtc :: Response -> Either String Activity
activityOnBtc (ResponseActivity [(place, Just activity)]) | place == mainPlace = Right activity
activityOnBtc other = Left (show other)

-- | The activity of the portfolio given on btc, when the answer is about
-- it alone
activityOf :: PortfolioRef -> Response -> Either String Activity
activityOf ref (ResponseActivity [(place, Just activity)]) | place == Place ref (AnyNetwork btc) = Right activity
activityOf _ other = Left (show other)

-- | What activity answers in a home with the options given, about btc
-- alone
activityIn :: FilePath -> [String] -> IO (Either String Activity)
activityIn home options = activityOnBtc <$> hwJson home ("activity" : options) []

-- | The balance at the end of each month that has figures
closings :: Activity -> [Natural]
closings activity = [figures.closing | MonthActivity _ (Just (_, figures)) <- activity.months]

-- | The transactions counted in each month that has figures
counts :: Activity -> [Natural]
counts activity = [figures.transactions | MonthActivity _ (Just (_, figures)) <- activity.months]

-- | The lines activity prints in a home, as in a file, on a clock in UTC
linesIn :: FilePath -> [String] -> IO [Text]
linesIn home options = Text.lines . runOut <$> hwWithEnv [("TZ", "UTC0")] home ("activity" : options) []

-- | The lines without the name of the month that starts each line of a
-- month, as in "Dec 2026": the months are those of the clock
withoutMonths :: [Text] -> [Text]
withoutMonths = map (Text.drop 8)

spec :: Spec
spec = do
  monthsSpec
  figuresSpec
  syncSpec
  portfolioSpec
  olderSyncSpec
  twoStatesSpec
  givenOutLaterSpec
  transferNotReadSpec

monthsSpec :: Spec
monthsSpec =
  describe "The months of activity" $ do
    it "are six without --months" $
      withChain ledgerChain $ \home _ -> do
        fundedLedger home
        (fmap (length . (.months)) <$> activityIn home []) `shouldReturn` Right 6

    it "are as many as --months gives: one, the running month, or fourteen" $
      withChain ledgerChain $ \home _ -> do
        fundedLedger home
        (fmap (length . (.months)) <$> activityIn home ["--months", "1"]) `shouldReturn` Right 1
        (fmap (length . (.months)) <$> activityIn home ["--months", "14"]) `shouldReturn` Right 14

    it "are refused when --months gives none, and hw exits with 1" $
      withChain ledgerChain $ \home _ -> do
        fundedLedger home
        refusalOf <$> hw home ["activity", "--months", "0"] []
          `shouldReturn` (ExitFailure 1, "Error: option --months: 0 is not a number from 1 to 1200")

    it "are refused when --months gives more than 1200, and hw exits with 1" $
      withChain ledgerChain $ \home _ -> do
        fundedLedger home
        refusalOf <$> hw home ["activity", "--months", "4000000000"] []
          `shouldReturn` (ExitFailure 1, "Error: option --months: 4000000000 is not a number from 1 to 1200")
  where
    -- How hw ended, and the first paragraph of what it wrote as an error
    refusalOf run = (runExit run, Text.unwords (Text.words (foldr const "" (Text.splitOn "\n\n" (runErr run)))))

-- The confirmed payments of 'ledgerChain' leave 50000 - 41000 + 30000 +
-- 25000 + 15000 = 79000. The payment of 20000 is in no block.
figuresSpec :: Spec
figuresSpec =
  describe "The figures of activity in a funded portfolio" $ do
    it "count the confirmed transactions alone: the two months before the running one end with 79000, and the unconfirmed payment of 20000 is left out" $
      withChain ledgerChain $ \home _ -> do
        fundedLedger home
        answered <- activityIn home ["--months", "3"]
        (fmap (take 2 . closings) answered, fmap (take 2 . counts) answered, fmap (.unconfirmed) answered)
          `shouldBe` (Right [79000, 79000], Right [0, 0], Right (LeftOut 1 20000))

    -- 14 Nov 2023 at 22:13:20 UTC is 15 Nov at 07:13:20 on a clock nine
    -- hours ahead
    it "give the balance at the end of the day it changed, a day of the clock of the computer" $
      withChain ledgerChain $ \home _ -> do
        fundedLedger home
        inUtc <- hwWithEnv [("TZ", "UTC0")] home ["activity", "--json"] []
        nineAhead <- hwWithEnv [("TZ", "JST-9")] home ["activity", "--json"] []
        (balancesIn (runOut inUtc), balancesIn (runOut nineAhead))
          `shouldBe` ("\"balances\": [ { \"balance\": 79000, \"day\": \"2023-11-14\" } ],", "\"balances\": [ { \"balance\": 79000, \"day\": \"2023-11-15\" } ],")

    it "show as a line for each month under the line of the network: the two months before the running one have no transaction and a balance of 79000" $
      withChain ledgerChain $ \home _ -> do
        fundedLedger home
        shown <- linesIn home ["--months", "3"]
        (take 1 shown, withoutMonths (take 2 (drop 1 shown)))
          `shouldBe` ( ["portfolio0  btc"],
                       replicate 2 "  no transactions      0.00000000 btc      0.00000000 btc  fees 0.00000000 btc  balance 0.00079000 btc"
                     )

    -- The clock is years after 2 Jan 2024: the running month has no figure
    it "say under the months on which day they stop, then what the unconfirmed payment would change" $
      withChain ledgerChain $ \home _ -> do
        fundedLedger home
        lastSyncInJanuary home
        shown <- linesIn home ["--months", "1"]
        (take 1 shown, withoutMonths (take 1 (drop 1 shown)), drop 2 shown)
          `shouldBe` ( ["portfolio0  btc"],
                       ["  after the last sync"],
                       [ "The figures stop at the last sync, on 2 January 2024.",
                         "1 unconfirmed transaction is left out, which would change the balance by",
                         "+0.00020000 btc."
                       ]
                     )
  where
    -- The balances of the answer, on one line
    balancesIn out = Text.unwords (Text.words (fst (Text.breakOn "\"months\"" (snd (Text.breakOn "\"balances\"" out)))))

syncSpec :: Spec
syncSpec =
  describe "The activity of a portfolio that is not synced, or was long ago" $ do
    it "says that the network is not synced, with no month, before the first sync" $
      withChain ledgerChain $ \home _ -> do
        homeToRead home
        hwJson home ["activity"] [] `shouldReturn` ResponseActivity [(mainPlace, Nothing)]
        linesIn home [] `shouldReturn` ["portfolio0  btc  not synced"]

    it "says so of bch, in a group after the month of btc, when a sync read btc alone" $
      withBchDown paidChain $ \home -> do
        _ <- hw home ["sync"] []
        answered <- hwJson home ["activity", "--months", "1"] []
        case answered of
          ResponseActivity [(first, Just held), (second, Nothing)] ->
            (first, length held.months, second) `shouldBe` (mainPlace, 1, Place mainPortfolioRef (AnyNetwork bch))
          other -> expectationFailure (show other)

    -- The clock is years after 2 Jan 2024: the running month has no figure
    it "shows the line of bch that is not synced under the lines of btc, after an empty line" $
      withBchDown paidChain $ \home -> do
        _ <- hw home ["sync"] []
        lastSyncInJanuary home
        shown <- linesIn home ["--months", "1"]
        (take 1 shown, withoutMonths (take 1 (drop 1 shown)), drop 2 shown)
          `shouldBe` ( ["portfolio0  btc"],
                       ["  after the last sync"],
                       [ "The figures stop at the last sync, on 2 January 2024.",
                         "",
                         "portfolio0  bch  not synced"
                       ]
                     )

    it "answers about the one network of --network" $
      withBchDown paidChain $ \home -> do
        _ <- hw home ["sync"] []
        hwJson home ["activity", "--network", "bch"] [] `shouldReturn` ResponseActivity [(Place mainPortfolioRef (AnyNetwork bch), Nothing)]

    it "says that there is no activity when the portfolio synced and has no transaction" $
      withChain (Chain 800002 []) $ \home _ -> do
        synced home
        hwJson home ["activity"] [] `shouldReturn` ResponseActivity []
        linesIn home [] `shouldReturn` ["There is no activity to display"]

    -- The best block is 70 days old: 6048000 seconds. It is dated before
    -- the month that precedes the running one, which has 31 days at most.
    it "has no figure for the running month and the one before it, when the last sync reached a block 70 days old" $
      withChainMinedAgo [] 6048000 ledgerChain $ \home _ -> do
        fundedLedger home
        answered <- activityIn home ["--months", "2"]
        fmap (map (isNothing . (.figures)) . (.months)) answered `shouldBe` Right [True, True]
        shown <- linesIn home ["--months", "2"]
        withoutMonths (take 2 (drop 1 shown)) `shouldBe` replicate 2 "  after the last sync"

-- portfolio0 received 50000, then paid 40000 to portfolio1 with a fee of
-- 1000: it keeps 9000, and portfolio1 holds 40000. The month before the
-- running one has figures at any time.
portfolioSpec :: Spec
portfolioSpec =
  describe "The activity after a payment between two portfolios" $
    it "is that of the active portfolio: 9000 left in the one that paid, 40000 in the one that was paid" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        (fmap (take 1 . closings) <$> activityIn home ["--months", "2"]) `shouldReturn` Right [9000]
        switchTo home 0 1
        (fmap (take 1 . closings) . activityOf (PortfolioRef 0 1) <$> hwJson home ["activity", "--months", "2"] []) `shouldReturn` Right [40000]

-- A block is mined after the sync of both portfolios, and portfolio0 then
-- pays another wallet: the sync that follows the sending reads portfolio0
-- alone ('portfolio1LeftOut'). The last sync of portfolio1 is dated 20 Nov
-- 2023 here ('portfolio1SyncInNovember'), and that of portfolio0 three
-- minutes before the test.
olderSyncSpec :: Spec
olderSyncSpec =
  describe "The activity of a portfolio whose last sync is older than that of another portfolio on the network" $ do
    it "stops on the day of its own last sync, and not on the day of the sync of the other portfolio" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        portfolio1SyncInNovember home
        switchTo home 0 1
        shown <- linesIn home ["--months", "1"]
        (take 1 shown, withoutMonths (take 1 (drop 1 shown)), drop 2 shown)
          `shouldBe` ( ["portfolio1  btc"],
                       ["  after the last sync"],
                       ["The figures stop at the last sync, on 20 November 2023."]
                     )

    -- The confirmed transactions of portfolio0 left it 50000 - 41000 =
    -- 9000. Its payment of 5000 is in no block.
    it "leaves the other portfolio its figures up to its own sync: the month before the running one ends with its 9000" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        portfolio1SyncInNovember home
        (fmap (take 1 . closings) <$> activityIn home ["--months", "2"]) `shouldReturn` Right [9000]

-- One sync brought portfolio0 and portfolio1 to the block 800002, and
-- portfolio1 holds the 40000 that portfolio0 paid it. The block of
-- portfolio1 is stale here ('portfolio1Stale'): the account statement of
-- portfolio0 is refused, and its figures with it.
twoStatesSpec :: Spec
twoStatesSpec =
  describe "The activity of a portfolio when the last sync of another portfolio reached a block that the chain replaced since" $ do
    it "is refused, names that portfolio and the height of its block, and says to sync first" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        run <- hw home ["activity"] []
        run.runExit `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the figures would count blocks that the chain may have replaced. Run hw sync first"

    -- 50000 - 41000 = 9000 in portfolio0
    it "is answered again after the sync that the refusal asks for" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        _ <- answer home ["sync"] []
        (fmap (take 1 . closings) <$> activityIn home ["--months", "2"]) `shouldReturn` Right [9000]

-- A transaction in the block 800001 paid an address that portfolio0 gave
-- out after its last sync, which reached the block 800002. hw knows whose
-- the address is, and the history of portfolio0 does not count it.
givenOutLaterSpec :: Spec
givenOutLaterSpec =
  describe "The activity of a portfolio when a payment paid an address that the portfolio gave out after its last sync" $ do
    -- portfolio0 received 50000 and paid 49000 of them to itself. It would
    -- show 50000 sent and nothing left.
    it "is refused when the portfolio made the payment, names the portfolio, and says to sync first" $
      withChain paidToItself $ \home _ -> do
        ownAddressGivenOutAfterSync home
        isRefused home "The transaction 9fd654b3 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the figures would count it as an address of somebody else. Run hw sync first"

    it "is refused with the reason syncfirst in JSON" $
      withChain paidToItself $ \home _ -> do
        ownAddressGivenOutAfterSync home
        run <- hw home ["activity", "--json"] []
        (runExit run, Text.isInfixOf "\"reason\": \"syncfirst\"" (runOut run)) `shouldBe` (ExitFailure 1, True)

    -- 50000 - 1000 of fee = 49000
    it "has the 49000 after the sync that the refusal asks for" $
      withChain paidToItself $ \home _ -> do
        ownAddressGivenOutAfterSync home
        _ <- answer home ["sync"] []
        (fmap (take 1 . closings) <$> activityIn home ["--months", "2"]) `shouldReturn` Right [49000]

    -- What the unconfirmed payment would change is not -50000
    it "is refused when that payment waits for a confirmation" $
      withChain (Chain 800002 [(payment, Just 800000), (paymentToOwnLaterAddress, Nothing)]) $ \home _ -> do
        ownAddressGivenOutAfterSync home
        isRefused home "The transaction 9fd654b3 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the figures would count it as an address of somebody else. Run hw sync first"

    -- portfolio0 has no transaction of its own yet
    it "is refused when another portfolio made the payment" $
      withChain (chainPaidByPortfolio1 transferToLaterAddress) $ \home _ -> do
        addressGivenOutAfterSync home
        isRefused home "The transaction 6b7eadc7 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the figures would count it as an address of somebody else. Run hw sync first"

    -- portfolio1 paid 49000 and 1000 of fee from its 50000
    it "is still answered for the portfolio that made the payment" $
      withChain (chainPaidByPortfolio1 transferToLaterAddress) $ \home _ -> do
        addressGivenOutAfterSync home
        switchTo home 0 1
        (fmap (take 1 . closings) . activityOf (PortfolioRef 0 1) <$> hwJson home ["activity", "--months", "2"] []) `shouldReturn` Right [0]

    -- Somebody else paid both portfolios in one transaction. portfolio1
    -- has it as a payment received.
    it "is refused when another portfolio received a part of the payment" $
      withChain (Chain 800002 [(fundingTx 1 [(account1Addr, 50000), (externalAddr 1, 30000)], Just 800001)]) $ \home _ -> do
        addressGivenOutAfterSync home
        run <- hw home ["activity"] []
        run.runExit `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence " on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the figures would count it as an address of somebody else. Run hw sync first"

    -- 50000 were received, and nobody paid the second address
    it "is answered when no transaction has the address given out" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- receiveWith home []
        (fmap (take 1 . closings) <$> activityIn home ["--months", "2"]) `shouldReturn` Right [50000]
  where
    paidToItself = Chain 800002 [(payment, Just 800000), (paymentToOwnLaterAddress, Just 800001)]
    isRefused home sentence = do
      run <- hw home ["activity"] []
      run.runExit `shouldBe` ExitFailure 1
      run `shouldSatisfy` printedSentence sentence

-- portfolio0 pays 40000 of its 50000 to the first address of portfolio1,
-- with 1000 of fee, and the payment waits for a confirmation. Both
-- portfolios had synced before, with the block 800002.
transferNotReadSpec :: Spec
transferNotReadSpec =
  describe "The activity of a portfolio when one of two portfolios has not read an unconfirmed payment between them" $ do
    it "is refused for the portfolio that was paid and did not read it, which it names, and says to sync first" $
      withTransferReadByPayer $ \home -> do
        switchTo home 0 1
        run <- hw home ["activity", "--json"] []
        run.runExit `shouldBe` ExitFailure 1
        run `shouldSatisfy` printed "The transaction def7e21b on btc has an address of portfolio1, which the last sync of portfolio1 did not count as its own: the figures would count it as an address of somebody else. Run hw sync first"
        Text.isInfixOf "\"reason\": \"syncfirst\"" (runOut run) `shouldBe` True

    -- 40000 + 1000 = 41000 less, in one payment
    it "is answered for the portfolio that paid, with the payment and its fee" $
      withTransferReadByPayer $ \home ->
        (fmap (.unconfirmed) <$> activityIn home []) `shouldReturn` Right (LeftOut 1 (-41000))

    -- The two portfolios have the payment, and it is confirmed in the block
    -- 800003. portfolio1 then pays 5000 to another wallet, and the sync that
    -- follows reads portfolio1 alone. portfolio0 still has the payment as
    -- unconfirmed.
    it "is answered for the portfolio that was paid when it read the payment in a block, and the one that paid did not" $
      withChain transferWaitsChain $ \home chain -> do
        syncedTwoPortfolios home
        writeIORef chain (Chain 800003 [(payment, Just 800000), (paymentToPortfolio1, Just 800003)])
        switchTo home 0 1
        _ <- paidWith WithSend home [fixedTo (otherAddr 0) "0.00005", "--fee-rate", "10"] []
        (fmap (take 1 . closings) . activityOf (PortfolioRef 0 1) <$> hwJson home ["activity"] []) `shouldReturn` Right [40000]

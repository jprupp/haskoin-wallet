{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Haskoin.Wallet.Tx.FeeRatesSpec where

import Control.Monad (forM)
import Control.Monad.Except (runExceptT, throwError)
import Data.Aeson (object, toJSON, (.=))
import Data.Time (addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word32, Word64, Word8)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Cli.PrettyPrinter (agoText)
import Haskoin.Wallet.Store (Store (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.FeeRates
import Test.Hspec

spec :: Spec
spec = do
  ratesSpec
  storeSpec
  choiceSpec
  questionSpec
  agoSpec

-- | The rates of blocks and their transactions, computed
ratesSpec :: Spec
ratesSpec =
  describe "The fee rates recent blocks paid" $ do
    -- The bytes sorted by rate: 300 at 10, 100 at 20, 100 at 50. A quarter
    -- of the 500 bytes is 125 and half is 250, both within the first 300:
    -- the low and the median rate are 10. Nine tenths is 450, reached by
    -- the last 100: the high rate is 50.
    it "weigh each rate by the bytes it bought" $
      feeRatesOf [(blockAt 800000 1, [txPaying 1 3000 1200, txPaying 2 2000 400, txPaying 3 5000 400])]
        `shouldBe` Just (FeeRates 10 10 50 800000 800000 seenTime)

    -- 1000 satoshis for 85 bytes is 11.76 per byte
    it "round a rate up to a whole satoshi, so that paying it pays at least as much" $
      feeRatesOf [(blockAt 800000 1, [txPaying 1 1000 340])]
        `shouldBe` Just (FeeRates 12 12 12 800000 800000 seenTime)

    -- A weight of 6 is 2 virtual bytes, not 1: 3 satoshis for 2 bytes is
    -- 1.5 per byte
    it "count the weight in quarters, rounded up, as Bitcoin Core does" $
      feeRatesOf [(blockAt 800000 1, [txPaying 1 3 6])]
        `shouldBe` Just (FeeRates 2 2 2 800000 800000 seenTime)

    it "are at least 1 satoshi per virtual byte" $
      feeRatesOf [(blockAt 800000 1, [txPaying 1 1 4000])]
        `shouldBe` Just (FeeRates 1 1 1 800000 800000 seenTime)

    it "leave the coinbase out, which pays no fee" $
      feeRatesOf [(blockAt 800000 1, [txPaying 1 0 1000, txPaying 2 500 400])]
        `shouldBe` Just (FeeRates 5 5 5 800000 800000 seenTime)

    it "are nothing for blocks without a transaction paying a fee" $ do
      feeRatesOf [(blockAt 800000 1, [txPaying 1 0 1000])] `shouldBe` Nothing
      feeRatesOf [] `shouldBe` Nothing

    -- 1700000300 is 300 seconds after 1700000000, the time of seenTime
    it "name the blocks they come from, and the time of the latest" $
      feeRatesOf [(blockMined 800003 1700000300, [txPaying 1 400 400]), (blockMined 800001 1700000100, [txPaying 2 400 400])]
        `shouldBe` Just (FeeRates 4 4 4 800001 800003 (addUTCTime 300 seenTime))

    it "are written in JSON with the time of the latest block as text in UTC, like every time of an answer" $
      toJSON (FeeRates 9 12 118 800000 800001 seenTime)
        `shouldBe` object
          [ "low" .= (9 :: Int),
            "median" .= (12 :: Int),
            "high" .= (118 :: Int),
            "fromheight" .= (800000 :: Int),
            "toheight" .= (800001 :: Int),
            "latesttime" .= ("2023-11-14T22:13:20Z" :: String)
          ]

-- | The rates read from the store
storeSpec :: Spec
storeSpec =
  describe "The fee rates read from the store" $ do
    -- The blocks 800009 to 800004 each hold one transaction of 100 bytes,
    -- at 9 to 4 satoshis per virtual byte. The block above them is empty and the
    -- one below, at 3 per byte, is the seventh with fees: neither counts.
    -- Of the 600 bytes, a quarter is reached at 5, half at 6 and nine
    -- tenths at 9.
    it "come from the newest six blocks holding fees, however many empty blocks are among them" $ do
      let blocks = [withFees 800010 0] <> [withFees height (fromIntegral height - 800000) | height <- [800009, 800008 .. 800002]]
          txs = [(hashOf block, [txPaying (fromIntegral block.height) (100 * block.fee) 400]) | block <- blocks, block.fee > 0]
      rates <- runExceptT $ recentFeeRates btc 2 (toStore emptyStore {fakeLatestBlocks = blocks, fakeBlockTxs = txs})
      rates `shouldBe` Right (FeeRates 5 6 9 800004 800009 seenTime)

    -- An hour is 3,600 ticks: six blocks of ten minutes, sixty of one
    -- minute. On this chain of Bitcoin Cash the switch is block 1005
    -- (bchTimeOf), so 1006 is the first block of one minute: at it, the
    -- hour is that block and six of ten minutes, and at 1007 two and six.
    -- Every block pays a fee.
    it "come from an hour of blocks counted in ticks: six, sixty once the chain switched to one-minute blocks, and seven at the first of them" $ do
      spans <- forM [1004, 1005, 1006, 1007, 1100] $ \tip -> do
        let blocks = [withFeesAt height (bchTimeOf height) 1 | height <- [tip, tip - 1 .. tip - 99]]
            txs = [(hashOf block, [txPaying (fromIntegral block.height) 100 400]) | block <- blocks]
        rates <- runExceptT $ recentFeeRates bch 2 (toStore emptyStore {fakeLatestBlocks = blocks, fakeBlockTxs = txs})
        return ((\r -> (r.ratesFromHeight, r.ratesToHeight)) <$> rates)
      spans `shouldBe` [Right (999, 1004), Right (1000, 1005), Right (1000, 1006), Right (1000, 1007), Right (1041, 1100)]

    it "fail when no recent block holds a fee" $ do
      rates <- runExceptT $ recentFeeRates btc 2 (toStore emptyStore {fakeLatestBlocks = [withFees 800010 0, withFees 800009 0]})
      rates `shouldBe` Left "No recent block of the store holds a transaction paying a fee: the chain is quiet, or the store is behind"

    it "fail as the store does when it cannot be reached" $ do
      rates <- runExceptT $ recentFeeRates btc 2 (toStore emptyStore) {storeLatestBlocks = throwError "The store could not be reached"}
      rates `shouldBe` Left "The store could not be reached"
  where
    -- A block whose fees, as the store sums them, are the given satoshis
    withFees :: BlockHeight -> Word64 -> Store.BlockData
    withFees height = withFeesAt height 1700000000
    withFeesAt :: BlockHeight -> Word32 -> Word64 -> Store.BlockData
    withFeesAt height = blockMinedAt height (fromIntegral height)
    -- The time of a block of a chain whose blocks come ten minutes apart
    -- and whose block 1000 was mined at the time of the upgrade: the
    -- median time past of block 1005 is the first to reach it
    bchTimeOf :: BlockHeight -> Word32
    bchTimeOf height = fromIntegral (1810382400 + 600 * (fromIntegral height - 1000 :: Integer))
    hashOf :: Store.BlockData -> BlockHash
    hashOf block = headerHash block.header

-- | The --fee-rate option, read
choiceSpec :: Spec
choiceSpec = do
  describe "A fee rate choice" $ do
    it "is a level by its name" $ do
      readFeeRateChoice "low" `shouldBe` Right (FeeLevelOf Low)
      readFeeRateChoice "median" `shouldBe` Right (FeeLevelOf Median)
      readFeeRateChoice "high" `shouldBe` Right (FeeLevelOf High)

    it "is a whole number of satoshis per virtual byte" $
      readFeeRateChoice "7" `shouldBe` Right (FeeRateOf 7)

    it "is not a number with a decimal, and the refusal says that a rate is a whole number" $
      readFeeRateChoice "1.5" `shouldBe` Left "Give a whole number of satoshis per virtual byte, or low, median or high"

    it "is nothing else" $
      readFeeRateChoice "fast" `shouldBe` Left "Give a whole number of satoshis per virtual byte, or low, median or high"

  describe "A fee rate in words" $ do
    it "says satoshi in the singular for a rate of 1" $
      rateWords "1" `shouldBe` "1 satoshi per virtual byte"

    it "says satoshis in the plural for any other rate, a rate with decimals too" $
      (rateWords "2", rateWords "8.6", rateWords "0.5")
        `shouldBe` ("2 satoshis per virtual byte", "8.6 satoshis per virtual byte", "0.5 satoshis per virtual byte")

-- | The question of the fee rate when none is given, on rates of low 9,
-- median 12 and high 118. The lowest rate is 1 for a new transaction, and
-- one more than the stuck transaction pays for a replacement.
questionSpec :: Spec
questionSpec = do
  let rates = FeeRates 9 12 118 800000 800001 seenTime
  describe "The question of the fee rate" $ do
    it "offers every level and a number, the median by default" $
      feeRateQuestion 1 rates `shouldBe` "Which fee rate? Type low, median, high or a whole number of satoshis per virtual byte [median] "

    -- 9 is below 11
    it "offers only the levels at or above the lowest rate" $
      feeRateQuestion 11 rates `shouldBe` "Which fee rate? Type median, high or a whole number of satoshis per virtual byte [median] "

    -- 9 and 12 are below 13
    it "takes the lowest level offered as the default when the median is too low" $
      feeRateQuestion 13 rates `shouldBe` "Which fee rate? Type high or a whole number of satoshis per virtual byte [high] "

    -- 118 is below 119
    it "asks for a number alone, without a default, when every level is too low" $
      feeRateQuestion 119 rates `shouldBe` "Which fee rate? Type a whole number of satoshis per virtual byte, at least 119: "

  describe "An answer to the question of the fee rate" $ do
    it "takes a level by its name" $
      feeRateAnswer 1 rates "high" `shouldBe` Right (LevelRate High 118)

    it "takes a whole number of satoshis per virtual byte" $
      feeRateAnswer 11 rates "15" `shouldBe` Right (TypedRate 15)

    it "takes the median when empty" $
      feeRateAnswer 1 rates "" `shouldBe` Right (LevelRate Median 12)

    -- The median, 12, is below 13
    it "takes the default the question shows when empty: high when the median is too low" $
      feeRateAnswer 13 rates "" `shouldBe` Right (LevelRate High 118)

    it "refuses a number below the lowest rate" $
      feeRateAnswer 11 rates "10" `shouldBe` Left "The fee rate must be at least 11 satoshis per virtual byte"

    it "refuses a rate of zero" $
      feeRateAnswer 1 rates "0" `shouldBe` Left "The fee rate must be at least 1 satoshi per virtual byte"

    -- 2^32 = 4294967296, one more than hw builds with
    it "refuses a number above the highest rate hw builds a transaction at" $
      feeRateAnswer 1 rates "4294967296" `shouldBe` Left "The fee rate must be at most 4294967295 satoshis per virtual byte"

    it "refuses a level below the lowest rate, and tells its rate" $
      feeRateAnswer 11 rates "low" `shouldBe` Left "The low rate is 9 satoshis per virtual byte, and the fee rate must be at least 11"

    it "tells what to type when the answer is neither a level nor a number" $
      feeRateAnswer 11 rates "fast" `shouldBe` Left "Type median, high, a whole number of satoshis per virtual byte, or nothing for median"

    it "tells that a rate is a whole number when the answer has a decimal" $
      feeRateAnswer 1 rates "1.5" `shouldBe` Left "Type low, median, high, a whole number of satoshis per virtual byte, or nothing for median"

    it "refuses an empty answer when every level is too low" $
      feeRateAnswer 119 rates "" `shouldBe` Left "Type a whole number of satoshis per virtual byte, at least 119"

-- | How long ago a block was mined, in words
agoSpec :: Spec
agoSpec =
  describe "The age of a block, in words" $ do
    it "counts minutes up to two hours, hours up to two days, then days" $ do
      ago 30 `shouldBe` "less than a minute ago"
      ago 60 `shouldBe` "1 minute ago"
      ago 180 `shouldBe` "3 minutes ago"
      ago 7199 `shouldBe` "119 minutes ago"
      ago 7200 `shouldBe` "2 hours ago"
      ago 172799 `shouldBe` "47 hours ago"
      ago 172800 `shouldBe` "2 days ago"

    it "reads a time to come as just past" $
      ago (-60) `shouldBe` "less than a minute ago"
  where
    now = posixSecondsToUTCTime 1700000000
    ago seconds = agoText now (addUTCTime (negate seconds) now)

{- Fixtures -}

-- | A transaction of a block paying the fee, of the weight. The rest of it
-- does not matter to the rates.
txPaying :: Word8 -> Word64 -> Word32 -> Store.Transaction
txPaying n fee weight =
  Store.Transaction
    { Store.block = Store.BlockRef 800000 0,
      Store.version = 1,
      Store.locktime = 0,
      Store.inputs = [],
      Store.outputs = [],
      Store.deleted = False,
      Store.rbf = False,
      Store.timestamp = 0,
      Store.txid = fakeTxHash n,
      Store.size = weight `div` 4,
      Store.weight = weight,
      Store.fee = fee
    }

-- | A block of the main chain mined at the Unix time
blockMined :: BlockHeight -> Word32 -> Store.BlockData
blockMined height time = blockMinedAt height (fromIntegral height) time 0

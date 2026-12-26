{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The version, the lock time and the input sequences of the transactions
-- hw builds, which make them look like those of Bitcoin Core and Electrum,
-- when a wallet counts as behind the chain, and what the sequences of any
-- transaction mean for its lock time and for a relative lock.
module Haskoin.Wallet.Tx.LockTimeSpec (spec) where

import Data.List (unfoldr)
import qualified Data.Set as Set
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word32)
import Haskoin
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Haskoin.Wallet.Tx.LockTime
import System.Random (StdGen, mkStdGen)
import Test.Hspec

spec :: Spec
spec = do
  headerSpec
  lockTimeSpec
  staleSpec
  sequencesSpec

{- The header -}

headerSpec :: Spec
headerSpec =
  describe "The header of the transactions hw builds" $ do
    it "is version 2, the version of Bitcoin Core, Electrum and the Bitcoin Cash Node wallet" $
      txVersion `shouldBe` 2

    -- 0xfffffffd, the highest sequence BIP 125 reads as replaceable
    it "marks a transaction of Bitcoin, or of its test networks, replaceable" $
      inputSequence <$> [AnyNetwork btc, AnyNetwork btcTestnet3, AnyNetwork btcRegTest] `shouldBe` [0xfffffffd, 0xfffffffd, 0xfffffffd]

    -- 0xfffffffe, the highest sequence that lets a lock time apply, which
    -- Electron Cash and the Bitcoin Cash Node wallet write
    it "marks a transaction of Bitcoin Cash not replaceable, with a sequence the lock time applies under" $
      inputSequence <$> [AnyNetwork bch, AnyNetwork bchTest3, AnyNetwork bchRegTest] `shouldBe` [0xfffffffe, 0xfffffffe, 0xfffffffe]

    it "replaces the version, the lock time and the sequence of every input of a transaction, which keeps all the rest" $ do
      let built = Tx 1 [TxIn (OutPoint (fakeTxHash 1) 0) "\x51" finalSequence, TxIn (OutPoint (fakeTxHash 2) 3) "" finalSequence] [TxOut (Satoshi 1000) "\x6a"] [] (LockTime 0)
      withHeader btc 814037 built
        `shouldBe` Tx 2 [TxIn (OutPoint (fakeTxHash 1) 0) "\x51" (Sequence 0xfffffffd), TxIn (OutPoint (fakeTxHash 2) 3) "" (Sequence 0xfffffffd)] [TxOut (Satoshi 1000) "\x6a"] [] (LockTime 814037)

{- The lock time -}

-- | The lock times drawn one after the other from the same generator
drawn :: Int -> Maybe BlockHeight -> StdGen -> [Word32]
drawn n height gen = take n $ unfoldr (Just . lockTimeFor height) gen

lockTimeSpec :: Spec
lockTimeSpec =
  describe "The lock time of a new transaction" $ do
    it "is 0 without a best block to draw it from" $
      drawn 10 Nothing (mkStdGen 1) `shouldBe` replicate 10 0

    it "is the height of the best block, or up to 99 blocks below it, never above" $ do
      let lockTimes = drawn 10000 (Just 814037) (mkStdGen 1)
      maximum lockTimes `shouldBe` 814037
      minimum lockTimes `shouldSatisfy` (>= 814037 - 99)

    -- One draw in ten goes back, by up to 99 blocks: of 10000 draws, about
    -- 1000, and about 10 of them by 0, which cannot be told apart from the
    -- draws that stay
    it "goes below the best block about one time in ten, as Electrum and Bitcoin Core draw it" $ do
      let lockTimes = drawn 10000 (Just 814037) (mkStdGen 1)
          below = length (filter (< 814037) lockTimes)
      below `shouldSatisfy` (\n -> n > 850 && n < 1150)

    -- About 1000 draws go back, by 0 to 99 blocks: each of the 99 heights
    -- below the best block, 813938 to 814036, is drawn, and none lower
    it "spreads the draws that go below over the 99 blocks" $ do
      let lockTimes = drawn 10000 (Just 814037) (mkStdGen 1)
      Set.fromList (filter (< 814037) lockTimes) `shouldBe` Set.fromList [813938 .. 814036]

    it "never goes below 0 from a best block near the start of the chain" $ do
      let lockTimes = drawn 10000 (Just 50) (mkStdGen 1)
      minimum lockTimes `shouldSatisfy` (>= 0)
      maximum lockTimes `shouldBe` 50
      minimum lockTimes `shouldBe` 0

{- Behind the chain -}

staleSpec :: Spec
staleSpec =
  describe "A wallet behind the chain" $ do
    -- 1800000000 is 2027-01-15 08:00:00 UTC; 8 hours are 28800 seconds
    it "has a best block mined more than eight hours before, by its header" $ do
      let now = posixSecondsToUTCTime 1800000000
      isStale now (Just (1800000000 - 28800)) `shouldBe` False
      isStale now (Just (1800000000 - 28801)) `shouldBe` True

    it "is one whose best block was mined at a time it does not know, as an older hw stored it" $
      isStale (posixSecondsToUTCTime 1800000000) Nothing `shouldBe` True

    it "is not one whose best block is dated after now, which a miner's clock allows" $
      isStale (posixSecondsToUTCTime 1800000000) (Just 1800003600) `shouldBe` False

{- The sequences of any transaction -}

sequencesSpec :: Spec
sequencesSpec =
  describe "The sequences of a transaction" $ do
    it "let its lock time apply when one input is not final" $
      lockTimeApplies [0xffffffff, 0xfffffffe] `shouldBe` True

    it "leave its lock time with no effect when every input is final" $
      lockTimeApplies [0xffffffff, 0xffffffff] `shouldBe` False

    it "hold no relative lock when they are those that wallets write" $
      relativeLock 2 <$> [0xffffffff, 0xfffffffe, 0xfffffffd] `shouldBe` [Nothing, Nothing, Nothing]

    it "count the confirmations that the coin needs, up to 65535" $
      relativeLock 2 <$> [1, 1000, 65535] `shouldBe` [Just (Confirmations 1), Just (Confirmations 1000), Just (Confirmations 65535)]

    -- 0x00400000 is bit 22. One unit is 512 seconds, and 65535 units are
    -- 33553920 seconds, 388 days.
    it "count a time since the coin was confirmed, in units of 512 seconds, when bit 22 is set" $
      relativeLock 2 <$> [0x00400001, 0x0040ffff] `shouldBe` [Just (ConfirmedFor 512), Just (ConfirmedFor 33553920)]

    -- 0x000103e8 is 1000 with bit 16 set, which BIP 68 does not read
    it "count from their low 16 bits alone" $
      relativeLock 2 0x000103e8 `shouldBe` Just (Confirmations 1000)

    it "hold no relative lock when they count nothing" $
      relativeLock 2 <$> [0, 0x00400000] `shouldBe` [Nothing, Nothing]

    it "hold no relative lock in a transaction of version 1" $
      relativeLock 1 <$> [1000, 0x0040ffff] `shouldBe` [Nothing, Nothing]

    -- 0x00400002 is 2 units of 512 seconds
    it "give the longest lock of each sort, the confirmations first" $
      longestLocks 2 [10, 1000, 0x00400002, 0x00400001, 0xfffffffd] `shouldBe` [Confirmations 1000, ConfirmedFor 1024]

    it "give no lock for a transaction as hw writes it" $
      longestLocks 2 [0xfffffffd, 0xfffffffd] `shouldBe` []

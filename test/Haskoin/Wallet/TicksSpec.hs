{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the wallet counts in ticks on Bitcoin Cash once its blocks are
-- one minute apart: the confirmations a coinbase needs, the lock time of a
-- new transaction, and how the wallet finds the height where the chain
-- switched. Bitcoin, which does not switch, is the control of each.
module Haskoin.Wallet.TicksSpec (spec) where

import Control.Monad (forM_)
import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Word (Word32)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Store (Store (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Ticks
import Numeric.Natural (Natural)
import Test.Hspec

spec :: Spec
spec = do
  maturitySpec
  lockTimeSpec
  switchSpec

{- The confirmations a coinbase needs -}

-- | The first count of confirmations after which the ticks of the chain, from
-- the block of a coin to the best block, reach the given ticks: the
-- definition, counted block by block
slowly :: Word -> Maybe BlockHeight -> BlockHeight -> Natural
slowly ticks switch height =
  case [n | n <- [1 ..], blockTicks switch (height + fromIntegral n) - blockTicks switch height >= fromIntegral ticks] of
    n : _ -> n
    [] -> error "slowly: the chain has no end"

maturitySpec :: Spec
maturitySpec =
  describe "The confirmations a coinbase needs" $ do
    it "are 100 on a chain that has not switched, at any height" $
      [maturityConfirmations Nothing height | height <- [0, 1, 800000, 5000000]] `shouldBe` replicate 4 100

    -- The first block of one minute is the one after the height of the switch
    it "are 100 for a coin mined a hundred blocks or more before the switch, and 1,000 from the switch on" $
      [maturityConfirmations (Just 900000) height | height <- [1, 899900, 899899, 900000, 900001, 950000]]
        `shouldBe` [100, 100, 100, 1000, 1000, 1000]

    it "fall from 1,000 to 100 for a coin mined in the last blocks before the switch" $
      [maturityConfirmations (Just 900000) height | height <- [899901, 899950, 899999]]
        `shouldBe` [1000 - 9 * 99, 1000 - 9 * 50, 1000 - 9]

    -- 60,000 ticks, counted block by block
    it "are what the ticks of the chain say, for every block around the switch" $
      [maturityConfirmations (Just 1000) height | height <- [0 .. 1200]]
        `shouldBe` [slowly 60000 (Just 1000) height | height <- [0 .. 1200]]

    it "count an hour as six blocks before the switch and sixty after it" $
      [confirmationsFor 3600 (Just 1000) height | height <- [900, 994, 995, 1000, 1001]]
        `shouldBe` [slowly 3600 (Just 1000) height | height <- [900, 994, 995, 1000, 1001]]

    it "are for a coin in the mempool those of a coinbase in the block after the best one, whatever its height" $ do
      [nextMaturityConfirmations Nothing, nextMaturityConfirmations (Just 900000)] `shouldBe` [100, 1000]
      [nextMaturityConfirmations (Just 900000) == maturityConfirmations (Just 900000) (best + 1) | best <- [900000, 900001, 950000]]
        `shouldBe` replicate 3 True

{- The lock time of a new transaction -}

lockTimeSpec :: Spec
lockTimeSpec =
  describe "The lock time a new transaction takes from the best block" $ do
    it "is its height on a chain that has not switched" $
      lockTimeValue Nothing 800000 `shouldBe` 800000

    it "is its height up to the switch" $
      [lockTimeValue (Just 800000) height | height <- [799999, 800000]] `shouldBe` [799999, 800000]

    -- The ticks of the block 100 after the switch are 6000 more than those of
    -- the switch, ten blocks of ten minutes
    it "counts blocks of ten minutes after the switch, not the blocks of the chain" $
      [lockTimeValue (Just 800000) height | height <- [800001, 800010, 800100, 806000]]
        `shouldBe` [800000, 800001, 800010, 800600]

{- Finding the switch in a store -}

-- | The time of the block at a height, in a chain whose blocks come ten
-- minutes apart and whose block 1000 was mined at the time of the upgrade:
-- the median time past of block 1005 is that of block 1000, the first of
-- the blocks that reach the time, so the chain switches at 1005
timeOf :: BlockHeight -> Word32
timeOf height = fromIntegral (1810382400 + 600 * (fromIntegral height - 1000 :: Integer))

-- | A store of a chain with blocks up to a height, and the heights asked
-- of it one request at a time, in the order of the requests
chainStore :: BlockHeight -> IO (Store, IO [[BlockHeight]])
chainStore tip = do
  asked <- newIORef []
  let block height = blockMinedAt height 0 (timeOf height) 0
      store =
        (toStore emptyStore)
          { storeBestBlock = return (block tip),
            storeLatestBlocks = return [block height | height <- [tip, tip - 1 .. tip - min tip 99]],
            storeBlocksAtHeights = \heights -> do
              liftIO (modifyIORef' asked (<> [heights]))
              return [block height | height <- heights, height <= tip]
          }
  return (store, readIORef asked)

switched :: Network -> BlockHeight -> IO (Either String (Maybe BlockHeight), [[BlockHeight]])
switched net tip = do
  (store, requests) <- chainStore tip
  found <- runExceptT $ switchHeight net store (blockMinedAt tip 0 (timeOf tip) 0)
  asked <- requests
  return (found, asked)

switchSpec :: Spec
switchSpec =
  describe "Finding where the chain of a store switched to one-minute blocks" $ do
    it "finds none on Bitcoin, without a question to the store" $ do
      (found, asked) <- switched btc 5000
      found `shouldBe` Right Nothing
      asked `shouldBe` []

    it "finds none on Bitcoin Cash while the median time past of the best block is before the time of the upgrade" $ do
      (found, asked) <- switched bch 1004
      found `shouldBe` Right Nothing
      asked `shouldBe` []

    -- A search by halves reads the median time past of a few blocks, one
    -- request of eleven blocks for each below the latest hundred
    it "finds the first block whose median time past reaches the time of the upgrade, at once or deep in the chain" $ do
      results <- traverse (switched bch) [1005, 1090, 5000]
      (fst <$> results) `shouldBe` replicate 3 (Right (Just 1005))
      forM_ (snd <$> results) $ \asked ->
        asked `shouldSatisfy` (\requests -> length requests <= 15 && all ((<= 11) . length) requests)

    -- The latest hundred blocks of chainStore. A block is one of one
    -- minute when its parent is the switch or after it: 1006 is the first.
    -- Below tip - 88, the latest blocks lack the times of the eleven
    -- blocks a median time past needs.
    it "tells from the latest blocks alone which of them are one minute apart" $ do
      let intervals :: Network -> BlockHeight -> [(BlockHeight, Word32)]
          intervals net tip = [(b.height, interval) | (b, interval) <- latestIntervals net [blockMinedAt height 0 (timeOf height) 0 | height <- [tip, tip - 1 .. tip - 99]]]
      intervals btc 1100 `shouldBe` [(height, 600) | height <- [1100, 1099 .. 1001]]
      intervals bch 1005 `shouldBe` [(height, 600) | height <- [1005, 1004 .. 906]]
      intervals bch 1006 `shouldBe` (1006, 60) : [(height, 600) | height <- [1005, 1004 .. 907]]
      intervals bch 1100 `shouldBe` [(height, 60) | height <- [1100, 1099 .. 1012]]

    it "gives the same answer on the networks of Bitcoin Cash that do not have a time of their own" $ do
      found <- traverse (\net -> fst <$> switched net 1005) [bchTest3, bchTest4, bchRegTest]
      found `shouldBe` replicate 3 (Right (Just 1005))

    it "is an error, and never a height assumed, when the store lacks a block of the chain" $ do
      (store, _) <- chainStore 5000
      let missing = store {storeBlocksAtHeights = \_ -> return []}
      found <- runExceptT $ switchHeight bch missing (blockMinedAt 5000 0 (timeOf 5000) 0)
      either id (const "") found `shouldContain` "The store has no block of the main chain of bch at height"

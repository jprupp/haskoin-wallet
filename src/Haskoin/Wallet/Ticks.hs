{-# LANGUAGE OverloadedRecordDot #-}

-- | What the chain counts in blocks, and Bitcoin Cash counts in ticks
-- after its blocks become one minute apart (CHIP-2025-03, May 2027).
--
-- = The problem
--
-- A /tick/ is a second of the target time between blocks: a block of ten
-- minutes adds 600 ticks to its chain, a block of one minute adds 60.
-- Bitcoin Cash states in ticks what it stated in blocks: a coinbase can
-- be spent 60,000 ticks after its own block, which is 100 blocks of ten
-- minutes and 1,000 of one minute, and a lock time or a relative lock that
-- counts blocks counts units of 600 ticks. What a wallet counts in blocks
-- and means as a time, it must count in ticks too, or it says the wrong
-- thing about a coin ten times too early or a transaction that waits ten
-- times too long.
--
-- What the user chooses stays a count: @--min-conf 3@ asks for three
-- blocks, whatever the time between blocks.
--
-- = Where the chain switched
--
-- The switch is at no height known in advance: it is the first block
-- whose median time past reaches 'fasterBlocksTime' of the network, and
-- haskoin-core finds it from the times of the blocks
-- ('Haskoin.Network.Ticks.fasterBlocksHeight'). The wallet keeps that
-- height beside its best block (@Haskoin.Wallet.Database.BestBlock@), so
-- that an offline computer, which asks no store, counts the same way. Here
-- @Maybe BlockHeight@ is that height: 'Nothing' when the chain has not
-- switched as of the best block, and always on Bitcoin.
--
-- The sync reads it from the store ('switchHeight'). It costs one read of
-- the latest blocks while the chain has not switched. To find a switch it
-- reads the times of the blocks around the few heights that a search by
-- halves tries, eleven blocks to the request, about twenty requests on a
-- main network (2^20 is just above the height of both chains). The sync
-- does that once: it keeps the height as long as it lies below the
-- settled block of the chain ("Haskoin.Wallet.Sync"), where no
-- reorganisation reaches. In the first hundred blocks after the switch it
-- asks again each time. A sweep, which is prepared online, takes the
-- height the sync kept when it is settled, and asks the store otherwise.
--
-- The fee rates need no height: they read the latest blocks of the store,
-- and the times of those blocks tell which of them are one minute apart
-- ('latestIntervals').
module Haskoin.Wallet.Ticks
  ( -- * Counting in ticks
    maturityTicks,
    confirmationsFor,
    maturityConfirmations,
    nextMaturityConfirmations,
    lockTimeValue,

    -- * Reading the switch from a store
    switchHeight,
    latestIntervals,
  )
where

import Control.Monad (forM_)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Ord (Down (..))
import Data.Word (Word32, Word64)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Store
import Numeric.Natural (Natural)

-- | The ticks a coinbase must wait before it can be spent: 100 blocks of
-- ten minutes, 1,000 of one minute (@COINBASE_MATURITY@ of the CHIP,
-- counted in ticks)
maturityTicks :: Word64
maturityTicks = 60000

-- | The confirmations a coin in the block at a height needs for the chain
-- to have added the given ticks since that block: the smallest @n@ for
-- which the block @n@ above it has a tick at least the given ticks higher
-- than its own. A coin has @n@ confirmations when the best block is the
-- block @n - 1@ above its own, so the next block, which is the one that
-- spends the coin, is the block @n@ above it. Before the switch @n@ is
-- the given ticks over 600, rounded up: 100 for a coinbase, as the chain
-- has always counted.
--
-- The ticks are those of 'maturityTicks' for a coinbase
-- ('maturityConfirmations'), and 3,600, six blocks of ten minutes, for the
-- height of a record of BIP 329 and the sample of fee rates.
confirmationsFor :: Word64 -> Maybe BlockHeight -> BlockHeight -> Natural
confirmationsFor ticks switch height = case switch of
  Just a
    | height < a ->
        let before = fromIntegral (a - height) :: Word64
         in if ticks <= 600 * before
              then ceilDiv ticks 600
              else fromIntegral before + ceilDiv (ticks - 600 * before) 60
    | otherwise -> ceilDiv ticks 60
  Nothing -> ceilDiv ticks 600
  where
    ceilDiv :: Word64 -> Word64 -> Natural
    ceilDiv n d = fromIntegral ((n + d - 1) `div` d)

-- | The confirmations a coinbase in the block at the height needs before
-- it can be spent: 100 until the chain switches, 1,000 for a coinbase
-- after the switch, and between the two for one before it
-- ('confirmationsFor', 'maturityTicks'). A coin in the mempool takes the
-- height given, that of the block it will most likely be in.
maturityConfirmations :: Maybe BlockHeight -> BlockHeight -> Natural
maturityConfirmations = confirmationsFor maturityTicks

-- | The confirmations a coinbase in the next block of the chain would
-- need, which is what a coin in the mempool needs: 1,000 when the chain
-- has switched as of its best block, and 100 when it has not. It needs no
-- height. The switch is never above the best block, so the next block is
-- past it, and a chain that has not switched counts 100 at every height.
nextMaturityConfirmations :: Maybe BlockHeight -> Natural
nextMaturityConfirmations switch = case switch of
  Just a -> maturityConfirmations switch (a + 1)
  Nothing -> maturityConfirmations Nothing 0

-- | The lock time that a transaction takes to be final in the next block
-- of the chain, given the height of its best block: that height until the
-- chain switches, then the ticks of the best block over 600, rounded
-- down. A lock time that counts blocks counts ticks of 600 after the
-- switch (CHIP-2025-03): the height itself would be a lock far in the
-- future, since the chain has fewer ticks than ten blocks of ten minutes
-- would hold. Rounded down, the next block is past it in every case: its
-- ticks are more than those of the best block.
lockTimeValue :: Maybe BlockHeight -> BlockHeight -> BlockHeight
lockTimeValue switch best = fromIntegral (blockTicks switch best `div` 600)

{- Reading the switch from a store -}

-- | The height where the chain of a store switched to one-minute blocks,
-- as of the given best block, from the latest blocks it has: none on a
-- network without the upgrade, and none while the median time past of
-- the best block has not reached the time of the upgrade. The times of
-- the latest blocks are read from them, and the others the search needs
-- from the store, eleven at a time
-- ('Haskoin.Network.Ticks.fasterBlocksHeight' reads them in a run of
-- eleven for each block it tries). A store that has not the blocks it
-- must have is an error, never a switch assumed.
switchHeight :: Network -> Store -> Store.BlockData -> ExceptT String IO (Maybe BlockHeight)
switchHeight net store best = case net.fasterBlocksTime of
  Nothing -> return Nothing
  Just _ -> do
    latest <- storeLatestBlocks store
    known <- liftIO $ newIORef (Map.fromList [(b.height, b.header.timestamp) | b <- latest, b.main])
    let timeAt height = do
          seen <- liftIO (readIORef known)
          case Map.lookup height seen of
            Just time -> return time
            Nothing -> do
              let from = height - min height 10
              blocks <- storeBlocksAtHeights store [from .. height]
              liftIO $ forM_ [b | b <- blocks, b.main] $ \b -> modifyIORef' known (Map.insert b.height b.header.timestamp)
              seen' <- liftIO (readIORef known)
              maybe (throwError ("The store has no block of the main chain of " <> net.name <> " at height " <> show height)) return (Map.lookup height seen')
    fasterBlocksHeight net timeAt best.height

-- | The blocks of the main chain among the latest blocks of a store,
-- newest first, each with its target time in seconds: 600, or 60 for a
-- block after the switch to one-minute blocks. The fee rates read the
-- latest hour of blocks in ticks with it ("Haskoin.Wallet.Tx.FeeRates"),
-- with no request of their own and no search for the height of the
-- switch.
--
-- A block is one of one minute when the median time past of its parent,
-- the eleven blocks ending at the one before it, has reached the time of
-- the upgrade: its parent is the switch or a block after it. The latest
-- blocks hold those times for all but their oldest eleven or so. As the
-- median time past never goes down, a block below one of ten minutes is
-- one of ten minutes too, and a block above one of one minute is one of
-- one minute too. The list ends at the first block whose target time the
-- latest blocks do not tell: in practice never on a chain that has not
-- switched, and some ninety blocks down on one that has.
latestIntervals :: Network -> [Store.BlockData] -> [(Store.BlockData, Word32)]
latestIntervals net latest = case net.fasterBlocksTime of
  Nothing -> [(b, 600) | b <- newest]
  Just time ->
    let pastSwitch :: Store.BlockData -> Maybe Bool
        pastSwitch b
          | b.height == 0 = Just False
          | otherwise = (>= time) . medianTimePast <$> traverse (`Map.lookup` times) (parents b.height)
        told = [(b.height, past) | b <- newest, Just past <- [pastSwitch b]]
        lowestOneMinute = minimumMaybe [h | (h, True) <- told]
        highestTenMinutes = maximumMaybe [h | (h, False) <- told]
        interval :: Store.BlockData -> Maybe Word32
        interval b
          | Just h <- highestTenMinutes, b.height <= h = Just 600
          | Just h <- lowestOneMinute, b.height >= h = Just 60
          | otherwise = Nothing
     in [(b, i) | (b, Just i) <- takeWhile (isJust . snd) [(b, interval b) | b <- newest]]
  where
    newest = sortOn (Down . (.height)) [b | b <- latest, b.main]
    times = Map.fromList [(b.height, b.header.timestamp) | b <- newest]
    -- the heights of the eleven blocks ending at the parent of a block,
    -- fewer near the genesis block
    parents height = (height - 1) NE.:| [height - 1 - k | k <- [1 .. min (height - 1) 10]]
    minimumMaybe hs = if null hs then Nothing else Just (minimum hs)
    maximumMaybe hs = if null hs then Nothing else Just (maximum hs)

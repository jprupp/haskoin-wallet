{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The best block of each network, as the database keeps it from one sync
-- to the next, and the confirmations counted from it: those of the
-- transactions txs lists, and those of the coins coins lists and the
-- builder spends. Also the block the last sync of each pool reached, a
-- portfolio on a network, which the best block of the network cannot
-- stand for: each pool is synced apart. The settled block stored with
-- it, a hundred blocks below. And whether a later sync of another pool
-- still found the block of a pool in the chain, and the height that the
-- confirmations of a pool are counted up to, which goes by it.
module Haskoin.Wallet.Database.BestBlockSpec (spec) where

import Control.Monad.Trans (lift)
import Data.List (sortOn)
import Data.Time (UTCTime (..), fromGregorian)
import Data.Word (Word32)
import qualified Database.Persist as P
import Database.Persist.Sql (PersistValue (..))
import Haskoin
import qualified Haskoin.Store.Data as BlockData (BlockData (..))
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.BestBlock
import Haskoin.Wallet.Database.Portfolio (portfolioPool)
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Test.Hspec

spec :: Spec
spec = do
  storedSpec
  syncedSpec
  staleSpec
  lastSyncSpec
  settledSpec
  blocksReadSpec
  confirmationsHeightSpec
  confirmationsSpec

{- Fixtures -}

-- | The hash of the Bitcoin best block, stored at height 814037
bitcoinBlock :: BlockHash
bitcoinBlock = "00000000000000000004727b3cc0946dc2054f59e362369e0437325c0a992efb"

-- | The next best block of Bitcoin, stored at height 814038: a hash made
-- up for the tests, which the wallet stores without checking it
nextBitcoinBlock :: BlockHash
nextBitcoinBlock = fakeBlockHash 2

-- | The hash of the Bitcoin testnet best block, stored at height 2535443
testnetBlock :: BlockHash
testnetBlock = "000000000000001400d91785c92efc15ccfc1949e8581f06db7914a707c3f81d"

-- | The Bitcoin block a sync reached
reachedBitcoin :: SyncedBlock
reachedBitcoin = SyncedBlock bitcoinBlock 814037

-- | The settled block stored with it, a hundred blocks below: its hash is
-- that of another block, which the wallet stores without checking it
settledBitcoin :: SyncedBlock
settledBitcoin = SyncedBlock "000000000003ba27aa200b1cecaad478d2b00432346c3f1f3986da1afd33e506" 813937

{- The best block in the database -}

storedSpec :: Spec
storedSpec =
  describe "The best block of a network" $ do
    it "is unknown before the first sync" $
      inDatabaseE $
        getBest btc `dbShouldBeE` Nothing

    -- Block 814037 was mined on 2023-10-28 at 19:47:43 UTC
    it "is read back as it was stored, with the time its header gives" $
      inDatabaseE $ do
        lift $ updateBest btc bitcoinBlock 814037 1698522463
        getBest btc `dbShouldBeE` Just (BestBlock bitcoinBlock 814037 (Just 1698522463))

    it "gives its height alone, which the confirmations are counted from" $
      inDatabaseE $ do
        bestHeight btc `dbShouldBeE` Nothing
        lift $ updateBest btc bitcoinBlock 814037 1698522463
        bestHeight btc `dbShouldBeE` Just 814037

    it "is replaced by the next one, a single row for the network" $
      inDatabaseE $ do
        lift $ updateBest btc bitcoinBlock 814037 1698522463
        lift $ updateBest btc nextBitcoinBlock 814038 1698523063
        getBest btc `dbShouldBeE` Just (BestBlock nextBitcoinBlock 814038 (Just 1698523063))
        lift (P.count ([] :: [P.Filter DBBest])) `dbShouldBeE` 1

    it "is kept for each network apart" $
      inDatabaseE $ do
        lift $ updateBest btc bitcoinBlock 814037 1698522463
        lift $ updateBest btcTestnet3 testnetBlock 2535443 1698522000
        getBest btc `dbShouldBeE` Just (BestBlock bitcoinBlock 814037 (Just 1698522463))
        getBest btcTestnet3 `dbShouldBeE` Just (BestBlock testnetBlock 2535443 (Just 1698522000))
        getBest bch `dbShouldBeE` Nothing

    it "is stored under the name of its network, with the hash as it is displayed and the time in seconds" $
      inDatabase $ do
        updateBest btc bitcoinBlock 814037 1698522463
        tableRows "d_b_best"
          `dbShouldBe` [[PersistText "btc", PersistText "00000000000000000004727b3cc0946dc2054f59e362369e0437325c0a992efb", PersistInt64 814037, PersistInt64 1698522463]]

    -- The hw of before 2026-11 kept no time: the next sync stores one
    it "reads a block stored without its time, by an older hw, as a block whose time is unknown" $
      inDatabaseE $ do
        lift $ P.insert_ $ DBBest "btc" "00000000000000000004727b3cc0946dc2054f59e362369e0437325c0a992efb" 814037 Nothing
        getBest btc `dbShouldBeE` Just (BestBlock bitcoinBlock 814037 Nothing)

    it "is refused when its stored hash does not read, rather than taken for no block" $
      inDatabase $ do
        P.insert_ $ DBBest "btc" "nonsense" 814037 Nothing
        dbShouldFailWith "The stored best block of btc does not read: sync stores it again" $ getBest btc

    it "is refused when its stored height is no block height" $
      inDatabase $ do
        P.insert_ $ DBBest "btc" "00000000000000000004727b3cc0946dc2054f59e362369e0437325c0a992efb" (-1) Nothing
        dbShouldFailWith "The stored best block of btc does not read: sync stores it again" $ getBest btc

    it "is refused when its stored time is no Unix time" $
      inDatabase $ do
        P.insert_ $ DBBest "btc" "00000000000000000004727b3cc0946dc2054f59e362369e0437325c0a992efb" 814037 (Just (-1))
        dbShouldFailWith "The stored best block of btc does not read: sync stores it again" $ getBest btc

{- The block of a pool -}

-- The pool is what portfolio 0 of the test wallet holds on Bitcoin
syncedSpec :: Spec
syncedSpec =
  describe "The block the last sync of a pool reached" $ do
    it "is unknown before the first sync of the pool" $
      inDatabaseE $ do
        pool <- testPool
        syncedBlock pool `dbShouldBeE` Nothing

    it "is read back as it was stored" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        syncedBlock pool `dbShouldBeE` Just (SyncedBlock bitcoinBlock 814037)

    it "is replaced by the next one, a single row for the pool" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift $ updateSyncedBlock pool (SyncedBlock nextBitcoinBlock 814038) 1698523063 (SyncedBlock (fakeBlockHash 3) 813938) seenTime
        syncedBlock pool `dbShouldBeE` Just (SyncedBlock nextBitcoinBlock 814038)
        lift (P.count ([] :: [P.Filter DBSyncedBlock])) `dbShouldBeE` 1

    it "is kept apart for each network of a portfolio" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        lift $ updateSyncedBlock (portfolioPool portfolio btc) reachedBitcoin 1698522463 settledBitcoin seenTime
        lift $ updateSyncedBlock (portfolioPool portfolio btcTestnet3) (SyncedBlock testnetBlock 2535443) 1698522000 (SyncedBlock (fakeBlockHash 4) 2535343) seenTime
        syncedBlock (portfolioPool portfolio btc) `dbShouldBeE` Just (SyncedBlock bitcoinBlock 814037)
        syncedBlock (portfolioPool portfolio btcTestnet3) `dbShouldBeE` Just (SyncedBlock testnetBlock 2535443)
        syncedBlock (portfolioPool portfolio bch) `dbShouldBeE` Nothing

    -- Portfolio 1 of the wallet has not synced yet: the block portfolio 0
    -- reached says nothing of it
    it "is kept apart for each portfolio on a network" $
      inDatabaseE $ do
        first <- testPortfolio
        second <- nextPortfolioOf testMnemonic
        lift $ updateSyncedBlock (portfolioPool first btc) reachedBitcoin 1698522463 settledBitcoin seenTime
        syncedBlock (portfolioPool first btc) `dbShouldBeE` Just (SyncedBlock bitcoinBlock 814037)
        syncedBlock (portfolioPool second btc) `dbShouldBeE` Nothing

    it "tells that the pool was never synced until a sync stores it" $
      inDatabaseE $ do
        pool <- testPool
        lift (poolEverSynced pool) `dbShouldBeE` False
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift (poolEverSynced pool) `dbShouldBeE` True

    -- Portfolio 1 of the wallet, and the same portfolio on Bitcoin Cash,
    -- have not synced
    it "tells so for its own pool only, not for another portfolio or another network" $
      inDatabaseE $ do
        first <- testPortfolio
        second <- nextPortfolioOf testMnemonic
        lift $ updateSyncedBlock (portfolioPool first btc) reachedBitcoin 1698522463 settledBitcoin seenTime
        lift (poolEverSynced (portfolioPool second btc)) `dbShouldBeE` False
        lift (poolEverSynced (portfolioPool first bch)) `dbShouldBeE` False

    -- The best block of the network is one row for every portfolio
    it "does not move with the best block of its network" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift $ updateBest btc nextBitcoinBlock 814038 1698523063
        syncedBlock pool `dbShouldBeE` Just (SyncedBlock bitcoinBlock 814037)

    -- A statement names the block and dates it, and rests on it only
    -- when it is not stale: it reads the three at once. Block 814037 was
    -- mined on 2023-10-28 at 19:47:43 UTC, which is 1698522463 seconds
    -- after 1970.
    it "is read with the time of its header at once, as they were stored, as a block that is in the chain, and is nothing before the first sync of the pool" $
      inDatabaseE $ do
        pool <- testPool
        lastReached pool `dbShouldBeE` Nothing
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lastReached pool `dbShouldBeE` Just (LastReached (SyncedBlock bitcoinBlock 814037) 1698522463 InMainChain)

    -- Portfolio 1 synced ten minutes after portfolio 0, at the next
    -- block, which is then the best block of the network
    it "keeps its own time when another portfolio of the network syncs later" $
      inDatabaseE $ do
        first <- testPortfolio
        second <- nextPortfolioOf testMnemonic
        lift $ updateSyncedBlock (portfolioPool first btc) reachedBitcoin 1698522463 settledBitcoin seenTime
        lift $ updateSyncedBlock (portfolioPool second btc) (SyncedBlock nextBitcoinBlock 814038) 1698523063 (SyncedBlock (fakeBlockHash 3) 813938) seenTime
        lift $ updateBest btc nextBitcoinBlock 814038 1698523063
        (fmap (.reachedTime) <$> lastReached (portfolioPool first btc)) `dbShouldBeE` Just 1698522463
        (fmap (.reachedTime) <$> lastReached (portfolioPool second btc)) `dbShouldBeE` Just 1698523063

    it "is refused when its stored time is no Unix time" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift $ P.update (DBSyncedBlockKey pool.poolPortfolio (poolNetworkName pool)) [DBSyncedBlockTime P.=. (-1)]
        lift $
          dbShouldFailWith "The block the last sync of the portfolio reached does not read: sync --full stores it again" $
            lastReached pool

    it "is stored under its portfolio and the name of its network, with the hash as it is displayed, the time of the block in seconds, the time the sync ended in UTC, and 0 for a block that is not stale" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift (tableRows "d_b_synced_block")
          `dbShouldBeE` [ [ PersistInt64 1,
                            PersistText "btc",
                            PersistText "00000000000000000004727b3cc0946dc2054f59e362369e0437325c0a992efb",
                            PersistInt64 814037,
                            PersistInt64 1698522463,
                            PersistText "000000000003ba27aa200b1cecaad478d2b00432346c3f1f3986da1afd33e506",
                            PersistInt64 813937,
                            PersistText "2023-11-14T22:13:20Z",
                            PersistInt64 0
                          ]
                        ]

{- Whether the block of a pool is stale -}

-- Portfolios 0, 1 and 2 of the test wallet synced on Bitcoin. The first
-- two reached the block 814037, and the third the block 814038.
staleSpec :: Spec
staleSpec =
  describe "Whether the block the last sync of a pool reached is stale" $ do
    let threeSynced = do
          first <- (`portfolioPool` btc) <$> testPortfolio
          second <- (`portfolioPool` btc) <$> nextPortfolioOf testMnemonic
          third <- (`portfolioPool` btc) <$> nextPortfolioOf testMnemonic
          lift $ updateSyncedBlock first reachedBitcoin 1698522463 settledBitcoin seenTime
          lift $ updateSyncedBlock second reachedBitcoin 1698522463 settledBitcoin seenTime
          lift $ updateSyncedBlock third (SyncedBlock nextBitcoinBlock 814038) 1698523063 (SyncedBlock (fakeBlockHash 3) 813938) seenTime
          return (first, second, third)
        staleness pool = fmap (.reachedStaleness) <$> lastReached pool

    it "is said of each other pool of the network that reached a block given, and of no other pool" $
      inDatabaseE $ do
        (first, second, third) <- threeSynced
        lift $ markOthers third [SyncedBlock bitcoinBlock 814037]
        staleness first `dbShouldBeE` Just Stale
        staleness second `dbShouldBeE` Just Stale
        staleness third `dbShouldBeE` Just InMainChain

    -- The block 814038 is the block of the third pool, the one that says
    -- it of the others
    it "is not said of the pool whose sync says it of the others, though its own block is given" $
      inDatabaseE $ do
        (first, _, third) <- threeSynced
        lift $ markOthers third [SyncedBlock nextBitcoinBlock 814038]
        staleness third `dbShouldBeE` Just InMainChain
        staleness first `dbShouldBeE` Just InMainChain

    it "ends for every other pool whose block is no longer given, whatever was said before" $
      inDatabaseE $ do
        (first, second, third) <- threeSynced
        lift $ markOthers third [SyncedBlock bitcoinBlock 814037]
        lift $ markOthers first []
        staleness second `dbShouldBeE` Just InMainChain
        staleness third `dbShouldBeE` Just InMainChain

    it "ends for a pool when its own sync stores the block it reached" $
      inDatabaseE $ do
        (first, _, third) <- threeSynced
        lift $ markOthers third [SyncedBlock bitcoinBlock 814037]
        lift $ updateSyncedBlock first (SyncedBlock nextBitcoinBlock 814038) 1698523063 (SyncedBlock (fakeBlockHash 3) 813938) seenTime
        staleness first `dbShouldBeE` Just InMainChain

    -- Portfolio 0 reached a block with the same hash and height on
    -- Bitcoin Cash, which is another chain
    it "is said on the network of the sync alone" $
      inDatabaseE $ do
        (_, _, third) <- threeSynced
        cashPool <- (`portfolioPool` bch) <$> testPortfolio
        lift $ updateSyncedBlock cashPool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift $ markOthers third [SyncedBlock bitcoinBlock 814037]
        staleness cashPool `dbShouldBeE` Just InMainChain

    -- The block 814037 at the height 814038 is no block that a pool reached
    it "is said of a block by its hash and its height together" $
      inDatabaseE $ do
        (first, _, third) <- threeSynced
        lift $ markOthers third [SyncedBlock bitcoinBlock 814038]
        staleness first `dbShouldBeE` Just InMainChain

    it "is asked about the blocks that the other pools of the network reached, each once, and not about the block of the pool itself" $
      inDatabaseE $ do
        (first, _, third) <- threeSynced
        cashPool <- (`portfolioPool` bch) <$> testPortfolio
        lift $ updateSyncedBlock cashPool (SyncedBlock (fakeBlockHash 9) 800000) 1698522463 settledBitcoin seenTime
        (sortOn (.syncedHeight) <$> lift (reachedByOthers first)) `dbShouldBeE` [SyncedBlock bitcoinBlock 814037, SyncedBlock nextBitcoinBlock 814038]
        lift (reachedByOthers third) `dbShouldBeE` [SyncedBlock bitcoinBlock 814037]

    it "is asked about no block when no other pool of the network synced" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift (reachedByOthers pool) `dbShouldBeE` []

{- The last sync of a pool -}

-- The block 814037 was mined at 1698522463, 28 Oct 2023 at 19:47:43 UTC,
-- and the syncs of these tests end at noon on a later day
lastSyncSpec :: Spec
lastSyncSpec =
  describe "The last sync of a pool" $ do
    it "is none before the first sync of the pool" $
      inDatabaseE $ do
        pool <- testPool
        lift (lastSync pool) `dbShouldBeE` Nothing

    it "gives the time the sync ended apart from the time of the block it reached, with the hash and the height of the block" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin (noonOf 2023 10 30)
        lift (lastSync pool)
          `dbShouldBeE` Just (LastSync (noonOf 2023 10 30) "00000000000000000004727b3cc0946dc2054f59e362369e0437325c0a992efb" 814037 (UTCTime (fromGregorian 2023 10 28) (19 * 3600 + 47 * 60 + 43)) InMainChain)

    -- A chain finds no block for a while, and the user syncs again
    it "has the time of the newest sync when two of them reached the same block" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin (noonOf 2023 10 30)
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin (noonOf 2023 10 31)
        lift (fmap lastSyncTime <$> lastSync pool) `dbShouldBeE` Just (noonOf 2023 10 31)

    -- Another portfolio synced since, with a store whose main chain has
    -- another block at that height
    it "is stale once a later sync of another pool no longer finds its block in the chain, and is otherwise as it was" $
      inDatabaseE $ do
        pool <- testPool
        other <- (`portfolioPool` btc) <$> nextPortfolioOf testMnemonic
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin (noonOf 2023 10 30)
        lift $ markOthers other [reachedBitcoin]
        lift (lastSync pool)
          `dbShouldBeE` Just (LastSync (noonOf 2023 10 30) "00000000000000000004727b3cc0946dc2054f59e362369e0437325c0a992efb" 814037 (UTCTime (fromGregorian 2023 10 28) (19 * 3600 + 47 * 60 + 43)) Stale)

{- The settled block of a pool -}

settledSpec :: Spec
settledSpec =
  describe "The settled block of a pool, a hundred blocks below the one its last sync reached" $ do
    it "is unknown before the first sync of the pool" $
      inDatabaseE $ do
        pool <- testPool
        settledBlock pool `dbShouldBeE` Nothing

    it "is read back as it was stored with the block the sync reached" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        settledBlock pool `dbShouldBeE` Just (SyncedBlock "000000000003ba27aa200b1cecaad478d2b00432346c3f1f3986da1afd33e506" 813937)

    it "is replaced by the next one with the block the next sync reached" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift $ updateSyncedBlock pool (SyncedBlock nextBitcoinBlock 814038) 1698523063 (SyncedBlock (fakeBlockHash 3) 813938) seenTime
        settledBlock pool `dbShouldBeE` Just (SyncedBlock (fakeBlockHash 3) 813938)

    it "is refused when its stored height is no height" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
        lift $ P.update (DBSyncedBlockKey pool.poolPortfolio (poolNetworkName pool)) [DBSyncedBlockSettledHeight P.=. (-1)]
        lift $
          dbShouldFailWith "The block the last sync of the portfolio reached does not read: sync --full stores it again" $
            settledBlock pool

    -- 814037 - 100 = 813937
    it "stands a hundred blocks below the block a sync reaches" $
      settledHeightBelow 814037 `shouldBe` 813937

    -- A chain of 101 blocks has the heights 0 to 100
    it "is the first block of a chain that has a hundred blocks or fewer above it" $
      (settledHeightBelow <$> [0, 40, 100, 101]) `shouldBe` [0, 0, 0, 1]

{- The blocks of a store that a sync read -}

-- A report asks the server for the hash of a block by its height. The
-- chain may have replaced the block since the last sync.
blocksReadSpec :: Spec
blocksReadSpec =
  describe "The blocks of a store that a sync read, at the heights asked" $ do
    -- The newest sync reached the block 800002, whose nonce is 2 here. The
    -- hash of a block depends on its nonce.
    let hashOf height nonce = headerHash (mined height nonce).header
        mined :: BlockHeight -> Word32 -> Store.BlockData 'Btc
        mined = blockAt
        best = BestBlock (hashOf 800002 2) 800002 (Just 1700000000)
        readAt heights blocks = blocksReadAt best heights blocks

    it "are those of its main chain when that chain still has the best block" $
      readAt [800000, 800001] [mined 800000 0, mined 800001 1, mined 800002 2]
        `shouldBe` [SyncedBlock (hashOf 800000 0) 800000, SyncedBlock (hashOf 800001 1) 800001]

    it "are none when another block took the place of the best one" $
      readAt [800001] [mined 800001 7, mined 800002 8] `shouldBe` []

    it "are none when the store no longer has a block as high as the best one" $
      readAt [800001] [mined 800001 1] `shouldBe` []

    it "are none when the best block is no longer in the main chain" $
      readAt [800001] [mined 800001 1, (mined 800002 2) {BlockData.main = False}] `shouldBe` []

    it "leave out a block that the store has beside its main chain" $
      readAt [800001] [(mined 800001 7) {BlockData.main = False}, mined 800001 1, mined 800002 2]
        `shouldBe` [SyncedBlock (hashOf 800001 1) 800001]

    it "leave out a block above the best one, which the sync did not read" $
      readAt [800003] [mined 800002 2, mined 800003 3] `shouldBe` []

    it "are the best block itself when its height is asked" $
      readAt [800002] [mined 800002 2] `shouldBe` [SyncedBlock (hashOf 800002 2) 800002]

{- The height the confirmations of a pool are counted up to -}

-- Portfolio 0 reached the block 814037. A later sync of another portfolio
-- wrote the best block of Bitcoin, 814038.
confirmationsHeightSpec :: Spec
confirmationsHeightSpec =
  describe "The height that the confirmations of a pool are counted up to" $ do
    let behindBest = do
          pool <- testPool
          lift $ updateSyncedBlock pool reachedBitcoin 1698522463 settledBitcoin seenTime
          lift $ updateBest btc nextBitcoinBlock 814038 1698523063
          return pool

    it "is unknown before the first sync of the network" $
      inDatabaseE $ do
        pool <- testPool
        confirmationsHeight pool `dbShouldBeE` Nothing

    it "is that of the best block of the network for a pool that is behind it on the same chain" $
      inDatabaseE $ do
        pool <- behindBest
        confirmationsHeight pool `dbShouldBeE` Just 814038

    it "is that of the block its own last sync reached for a pool that is stale" $
      inDatabaseE $ do
        pool <- behindBest
        poolStale pool
        confirmationsHeight pool `dbShouldBeE` Just 814037

    -- The pool reached the block 814038, and the server of a later sync of
    -- another portfolio was behind, at the block 814037
    it "is that of the best block of the network for a pool that is stale above it" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateSyncedBlock pool (SyncedBlock nextBitcoinBlock 814038) 1698523063 settledBitcoin seenTime
        lift $ updateBest btc bitcoinBlock 814037 1698522463
        poolStale pool
        confirmationsHeight pool `dbShouldBeE` Just 814037

    it "is that of the best block of the network for a pool that never synced there" $
      inDatabaseE $ do
        pool <- testPool
        lift $ updateBest btc nextBitcoinBlock 814038 1698523063
        confirmationsHeight pool `dbShouldBeE` Just 814038

    it "is that of the best block of the network again once the block of the pool is found in the chain again" $
      inDatabaseE $ do
        pool <- behindBest
        other <- (`portfolioPool` btc) <$> nextPortfolioOf testMnemonic
        poolStale pool
        lift $ markOthers other []
        confirmationsHeight pool `dbShouldBeE` Just 814038

{- Confirmations -}

confirmationsSpec :: Spec
confirmationsSpec =
  describe "The confirmations of a transaction or a coin" $ do
    it "are none in the mempool, whatever the best block" $ do
      getConfirmations (Just 800002) (Store.MemRef 1700000000) `shouldBe` 0
      getConfirmations Nothing (Store.MemRef 1700000000) `shouldBe` 0

    it "are one in the best block itself" $
      getConfirmations (Just 800000) (Store.BlockRef 800000 3) `shouldBe` 1

    it "count the blocks from the transaction's to the best one, both included" $ do
      getConfirmations (Just 800002) (Store.BlockRef 800000 3) `shouldBe` 3
      getConfirmations (Just 800099) (Store.BlockRef 800000 3) `shouldBe` 100

    it "count up to the highest heights without overflowing" $
      getConfirmations (Just 4294967295) (Store.BlockRef 0 0) `shouldBe` 4294967296

    it "are one while the best block is unknown, before the first sync" $
      getConfirmations Nothing (Store.BlockRef 800000 3) `shouldBe` 1

    it "are one while the best block is behind the transaction's, until the next sync" $
      getConfirmations (Just 799990) (Store.BlockRef 800000 3) `shouldBe` 1

    it "do not depend on the position of the transaction in its block" $
      getConfirmations (Just 800002) (Store.BlockRef 800000 0) `shouldBe` getConfirmations (Just 800002) (Store.BlockRef 800000 2500)

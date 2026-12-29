{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The synchronisation of a pool, what a portfolio holds on one network,
-- played against a scripted store: payments arriving, confirming, being
-- replaced or dropped, a payment the wallet made, the chain reorganising,
-- a wallet with many coins or many addresses, the raw transactions
-- fetched only when missing and dropped when no coin needs them, pending
-- transactions, two portfolios, another network; the two accounts of a
-- pool synced together; the pools of several networks, some of whose
-- stores are down or not served; the gap of addresses watched past the
-- ones the accounts have; the scan of a chain and the recovery of the
-- portfolios of a seed; and the decisions of a sync on their own: what to
-- fetch, what is dead, which balances changed
module Haskoin.Wallet.SyncSpec (spec) where

import Control.Concurrent (newEmptyMVar, readMVar, threadDelay, tryPutMVar)
import Control.Monad (forM_, replicateM_, void, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Trans (lift)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (find, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, getCurrentTime, utc)
import Data.Word (Word32, Word64, Word8)
import qualified Database.Persist as P
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Activity (Activity (..), BalancePoint (..), CalendarMonth (..), Coverage (..), LeftOut (..), MonthActivity (..), MonthFigures (..))
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Commands.Activity (Clock (..), activityAnswer)
import Haskoin.Wallet.Commands.Report (statementAt)
import Haskoin.Wallet.Config (Config (..), NetworkHost (..), Server (..), networkHost, withNetworkHost)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.BestBlock
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.RawTx (hasRawTx, insertRawTx, lookupRawTx)
import Haskoin.Wallet.Database.TxInfo (ChainStatus (..), ListedTx (..), MyInputs (..), MyOutputs (..), TxInfo (..), TxSummary (..), TxType (..), listedTxsAfter, markTxInfoDead, repsertSummary, summaryKinds, txInfoHash, txInfoKey, txsAfter)
import Haskoin.Wallet.Database.TxLabel (setTxLabel, txLabel)
import Haskoin.Wallet.Failure (Failure, FailureKind (..), Reason (Declined, SyncFirst), ServerReason (ServerNotReady), failureBecause, failureKind, failureSaying, orFail, serverFailure)
import Haskoin.Wallet.HwTestUtils (Chain (..), chainStore, inMempool, takingTx)
import Haskoin.Wallet.Keys (AccountKind (..), ForeignKind (..), legacyPath, networkForeignKinds)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), portfolioNetworks)
import Haskoin.Wallet.Report.BalanceStatement (AddressHolding (..), AssetHoldings (..), PortfolioHoldings (..), Statement (..), balanceStatement)
import Haskoin.Wallet.Report.Statement (StatementDate (..), StatementScope (..))
import Haskoin.Wallet.Store
import Haskoin.Wallet.Sync
import Haskoin.Wallet.Sync.Status
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Util (liftMaybe)
import Numeric.Natural (Natural)
import Test.Hspec
import UnliftIO (askRunInIO)

-- | The question of a scan answered yes the given number of times, then
-- no, each time noted
answering :: (MonadIO m) => IORef [String] -> Int -> Watcher m
answering asked yeses = answeringWith $ \found -> liftIO $ do
  modifyIORef asked (<> [found])
  (<= yeses) . length <$> readIORef asked

-- | A store that reports every address used, as one that lies does, made
-- fresh for each test. A correct scan asks about 2010 addresses at
-- most. If the scan question is gone, the scan never ends: the store fails
-- the test when it is asked about more than 'addressLimit' addresses.
everyAddressUsed :: (MonadIO m) => m (Store 'Btc)
everyAddressUsed = liftIO $ do
  askedAbout <- newIORef (0 :: Int)
  let report addrs = liftIO $ do
        total <- atomicModifyIORef' askedAbout (\n -> (n + length addrs, n + length addrs))
        when (total > addressLimit) $
          expectationFailure $
            "The test store was asked about more than " <> show addressLimit <> " addresses: the scan did not stop"
        return [Store.Balance addr (Satoshi 1000) (Satoshi 0) 1 1 (Satoshi 1000) | addr <- addrs]
  return $ (toStore emptyStore) {storeBalances = report}
  where
    addressLimit = 3000

-- | What sync says when the store ended at block 799901, below the block
-- 800002 of the last sync
storeBehindRefusal :: String
storeBehindRefusal =
  "The store at https://api.haskoin.com/btc/ has reached block 799901 of btc only, and the wallet synced as far as block 800002. "
    <> "A store that is new or still reads the chain is that far behind, and so is another server than the one of the last sync. "
    <> "hw did not sync btc with it. If the chain of this store is the right one, as after a test network was reset or when the server of the last sync was wrong, follow it with:\n  hw sync --network btc --new-chain"

spec :: Spec
spec = do
  -- btc at the public server, as the setup proposes. A message about the
  -- store of btc names that address. The tests hand sync a store of
  -- their own, so nothing is asked there.
  let cfg = withNetworkHost btc (ServedBy (ServerAt "https://api.haskoin.com/btc/")) newConfig
      -- Portfolio 0 of the test wallet on Bitcoin, its pool there, with the
      -- first receiving address of its bip44 account, externalAddr 0
      account = do
        pool <- testPool
        _ <- nextAddress pool
        return pool
      -- The same for portfolio 0 of the second test wallet, whose first
      -- receiving address is externalAddr2
      secondAccount = do
        pool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
        _ <- nextAddress pool
        return pool
      -- The next receiving address of the bip44 account of a pool
      nextAddress :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) DBAddress
      nextAddress pool = do
        accId <- bip44Id pool
        genExtAddress cfg accId ""
      syncWith store pool = sync cfg (toStore store) pool Incremental noQuestion
      -- The portfolios of 'account' and 'secondAccount', each synced with
      -- 'twoWalletsStore', at the block 800002: the first holds 50000 and
      -- the second 30000
      bothAt800002 = do
        mainPool <- account
        secondPool <- secondAccount
        _ <- syncWith twoWalletsStore mainPool
        _ <- syncWith twoWalletsStore secondPool
        return (mainPool, secondPool)
      -- The balance of each address that holds something on btc, for
      -- each portfolio that a balance statement of now covers
      balancesStated scope = do
        portfolios <- lift getAllPortfolios
        made <- lift . runExceptT $ statementAt cfg portfolios (\zoneAt -> balanceStatement scope zoneAt AtPreparation)
        return (map (map holdingBalance . holdingsAddresses) . concatMap assetPortfolios . take 1 . statementAssets <$> made)

  describe "Syncing a portfolio on a network" $ do
    it "stores a received payment, its coin and the best block" $
      inDatabaseE $ do
        pool <- account
        res <- syncWith paymentStore pool
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 1, 50000)]
        coins pool `dbShouldBeE` [OutPoint realPaymentId 0]
        getBest btc `dbShouldBeE` Just (BestBlock (headerHash (blockAt 800002 1).header) 800002 (Just 1700000000))
        balances pool `dbShouldBeE` (50000, 0, 1)
        rawTransactionCount `dbShouldBeE` 1
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (1, 1)

    it "stores the best block of the network again over one that does not read, on any sync" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        lift $ P.update (DBBestKey "btc") [DBBestBestBlock P.=. "nonsense"]
        _ <- syncWith paymentStore pool
        getBest btc `dbShouldBeE` Just (BestBlock (headerHash (blockAt 800002 1).header) 800002 (Just 1700000000))

    it "does nothing when nothing changed" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        res <- syncWith paymentStore pool
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (0, 0)
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 1, 50000)]

    it "stores the time the store gives each transaction" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        (map (chainTime . chainOf) <$> txsAfter pool Nothing Nothing) `dbShouldBeE` [Just seenTime]

    it "gives a coin the time the store gives the transaction that paid it" $
      inDatabaseE $ do
        pool <- account
        -- The store saw the payment 600 seconds after seenTime
        let paidLater = paymentStore {fakeTransactions = [seenAt 1700000600 (incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000)]}
        _ <- syncWith paidLater pool
        accIds <- accountIds pool
        -- 22:13:20 UTC + 600 seconds = 22:23:20 UTC
        (map jsonCoinTime <$> coinsAfter pool accIds AllCoins Nothing Nothing)
          `dbShouldBeE` [Just (UTCTime (fromGregorian 2023 11 14) (22 * 3600 + 23 * 60 + 20))]

    it "reports what the portfolio can spend on the network once synced" $
      inDatabaseE $ do
        pool <- account
        res <- syncWith paymentStore pool
        liftIO $ syncResSpendable res `shouldBe` 50000

    it "updates a payment when it confirms" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.MemRef 1700000000, 50000)]
        balances pool `dbShouldBeE` (0, 50000, 1)
        res <- syncWith paymentStore pool
        liftIO $ syncResTxUpdates res `shouldBe` 1
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 1, 50000)]
        balances pool `dbShouldBeE` (50000, 0, 1)

    it "finds an old payment to an address generated after newer transactions were synced" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        -- externalAddr 1 is generated now, but was paid long ago by someone
        -- deriving it from the public key
        _ <- nextAddress pool
        _ <- syncWith oldPaymentStore pool
        summaries pool
          `dbShouldBeE` [ (Just paid30000Id, Store.BlockRef 800001 1, 30000),
                          (Just oldPaymentId, Store.BlockRef 700000 1, 10000),
                          (Just paid20000Id, Store.BlockRef 800002 1, 20000)
                        ]
        coins pool `dbShouldBeE` [OutPoint paid30000Id 0, OutPoint oldPaymentId 0, OutPoint paid20000Id 0]

    it "rebuilds a known payment when a new address of ours turns out to be in it" $
      inDatabaseE $ do
        pool <- account
        -- Transaction 5 paid externalAddr 0 and externalAddr 1, but only the
        -- first exists yet: the second output looks like somebody else's
        _ <- syncWith payoutStore pool
        summaries pool `dbShouldBeE` [(Just payoutId, Store.BlockRef 800000 1, 30000)]
        paidAddresses pool `dbShouldBeE` [["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]]
        coins pool `dbShouldBeE` [OutPoint payoutId 0]
        _ <- nextAddress pool
        res <- syncWith payoutSeenStore pool
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (1, 1)
        summaries pool `dbShouldBeE` [(Just payoutId, Store.BlockRef 800000 1, 50000)]
        paidAddresses pool `dbShouldBeE` [["1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]]
        coins pool `dbShouldBeE` [OutPoint payoutId 0, OutPoint payoutId 1]
        balances pool `dbShouldBeE` (50000, 0, 2)

    it "marks a payment the store reports as replaced as dead, and keeps it" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        _ <- syncWith replacedStore pool
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.MemRef 1700000000, 50000)]
        deadSummaries pool `dbShouldBeE` [Just realPaymentId]
        coins pool `dbShouldBeE` []
        balances pool `dbShouldBeE` (0, 0, 0)

    it "marks a payment the store no longer knows as dead" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        _ <- syncWith forgottenStore pool
        deadSummaries pool `dbShouldBeE` [Just realPaymentId]
        coins pool `dbShouldBeE` []

    it "counts a payment it marks dead as a transaction updated" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        res <- syncWith forgottenStore pool
        -- The payment is dead, and its coin is gone
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (1, 1)

    -- The balance of externalAddr 0 is the same before and after the
    -- replacement: 50000 unconfirmed, 1 coin, 1 transaction
    it "takes in a replacement that pays an address the amount the payment it replaces paid, and marks that payment dead" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        _ <- syncWith sameAmountReplacedStore pool
        summaries pool
          `dbShouldBeE` [ (Just realPaymentId, Store.MemRef 1700000000, 50000),
                          (Just sameAmountId, Store.MemRef 1700000100, 50000)
                        ]
        deadSummaries pool `dbShouldBeE` [Just realPaymentId]

    it "puts the coin of a replacement that pays an address the same amount in the place of the coin of the payment it replaces" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        _ <- syncWith sameAmountReplacedStore pool
        coins pool `dbShouldBeE` [OutPoint sameAmountId 0]

    it "counts that replacement and the payment it marks dead as two transactions updated, and the coins that went and came as two" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        res <- syncWith sameAmountReplacedStore pool
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (2, 2)

    -- The balance of externalAddr 0 is the same before and after the
    -- replacement: nothing left, no coin, 2 transactions, 50000 received.
    -- The store lists each spending under the hash of its raw
    -- transaction, as a store does.
    it "takes in a replacement that spends the coin the spending it replaces spent, with no change, and marks that spending dead" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolSpentStore pool
        _ <- syncWith spendingReplacedStore pool
        -- 49000 paid + 1000 of fee = 50000 out, then 48000 paid + 2000 of
        -- fee = 50000 out
        stored <- summaries pool
        liftIO $
          stored
            `shouldMatchList` [ (Just realPaymentId, Store.BlockRef 800000 1, 50000),
                                (Just (txHash (coinSpendTx 49000)), Store.MemRef 1700000000, -50000),
                                (Just (txHash (coinSpendTx 48000)), Store.MemRef 1700000100, -50000)
                              ]
        deadSummaries pool `dbShouldBeE` [Just (txHash (coinSpendTx 49000))]

    it "brings a dead payment back when the store lists it again" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        _ <- syncWith replacedStore pool
        res <- syncWith paymentStore pool
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (1, 1)
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 1, 50000)]
        deadSummaries pool `dbShouldBeE` []
        coins pool `dbShouldBeE` [OutPoint realPaymentId 0]
        balances pool `dbShouldBeE` (50000, 0, 1)

    it "moves a payment to its new block after a reorganisation that kept the balances" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        res <- syncWith movedStore pool
        liftIO $ syncResTxUpdates res `shouldBe` 1
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800001 3, 50000)]
        getBest btc `dbShouldBeE` Just (BestBlock (headerHash (blockAt 800003 7).header) 800003 (Just 1700000000))

    it "marks a payment a reorganisation left out as dead" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        _ <- syncWith leftOutStore pool
        summaries pool
          `dbShouldBeE` [ (Just paid30000Id, Store.BlockRef 800001 1, 30000),
                          (Just paid20000Id, Store.BlockRef 800002 1, 20000)
                        ]
        deadSummaries pool `dbShouldBeE` [Just paid20000Id]
        coins pool `dbShouldBeE` [OutPoint paid30000Id 0]
        balances pool `dbShouldBeE` (30000, 0, 1)

    -- The best block of the store is 800002. The first sync has no block
    -- of its own, and asks for the block a hundred below, 799902. The
    -- next ones also ask for the block the sync before reached. Each ends
    -- with a question about 800002 alone, whether it is still there.
    it "asks the store about its blocks in one question, and at the end about its best block again, on an incremental sync and on a full one" $
      inDatabaseE $ do
        pool <- account
        asked <- liftIO $ newIORef []
        let store = notingBlockRequests asked $ toStore $ paymentStore
        _ <- sync cfg store pool Incremental noQuestion
        _ <- sync cfg store pool Full noQuestion
        _ <- sync cfg store pool Incremental noQuestion
        liftIO $ readIORef asked `shouldReturn` [[799902], [800002], [799902, 800002], [800002], [799902, 800002], [800002]]

    it "keeps every coin of an address with two hundred of them" $
      inDatabaseE $ do
        pool <- account
        res <- syncWith (manyCoinsStore 200) pool
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (200, 200)
        (length <$> coins pool) `dbShouldBeE` 200
        (length <$> summaries pool) `dbShouldBeE` 200
        balances pool `dbShouldBeE` (200000, 0, 200)

    -- The store notes how many summaries the database holds each time it
    -- is asked for transactions. The 250 payments come in three requests:
    -- 100, 100 and 50.
    it "stores the summaries of each hundred transactions it fetches before it asks for the next hundred" $
      inDatabaseE $ do
        pool <- account
        runInIO <- lift askRunInIO
        held <- liftIO $ newIORef []
        let store = toStore (manyCoinsStore 250)
            noting =
              store
                { storeTransactions = \tids -> do
                    count <- liftIO $ runInIO (P.count ([] :: [P.Filter DBTxInfo]))
                    liftIO $ modifyIORef held (<> [count])
                    storeTransactions store tids
                }
        _ <- sync cfg noting pool Incremental noQuestion
        liftIO $ readIORef held `shouldReturn` [0, 100, 200]

    -- The second request for transactions gets a transaction it did not
    -- ask for, once the summaries of the first hundred are written
    it "keeps none of the summaries of the first hundred transactions when it refuses the answer about the second hundred" $
      inDatabaseE $ do
        pool <- account
        asked <- liftIO $ newIORef (0 :: Int)
        let store = toStore (manyCoinsStore 200)
            stranger = incomingTx (fakeTxHash 9) (Store.BlockRef 800000 9) (otherAddr 0) 1000
            refusedSecond =
              store
                { storeTransactions = \tids -> do
                    times <- liftIO $ atomicModifyIORef' asked (\n -> (n + 1, n + 1))
                    txs <- storeTransactions store tids
                    return (if times == 2 then txs <> [stranger] else txs)
                }
        _ <- syncPools cfg (btcStores refusedSecond) [On btc pool] Incremental noQuestion
        summaries pool `dbShouldBeE` []

    -- The store answers too large a question about more than 30
    -- transactions, and notes how many it is asked about and how many
    -- summaries the database holds. The 100 payments are one batch:
    -- 100 is too large, then 50 and 50, then 25 and 25 of each.
    it "asks again in two halves a batch whose answer is too large, and stores each half before it asks the next" $
      inDatabaseE $ do
        pool <- account
        runInIO <- lift askRunInIO
        held <- liftIO $ newIORef []
        let store = tooLargeOver 30 (toStore (manyCoinsStore 100))
            noting =
              store
                { storeTransactions = \tids -> do
                    count <- liftIO $ runInIO (P.count ([] :: [P.Filter DBTxInfo]))
                    liftIO $ modifyIORef held (<> [(length tids, count)])
                    storeTransactions store tids
                }
        _ <- sync cfg noting pool Incremental noQuestion
        liftIO $ readIORef held `shouldReturn` [(100, 0), (50, 0), (25, 0), (25, 25), (50, 50), (25, 50), (25, 75)]
        (length <$> summaries pool) `dbShouldBeE` 100

    -- The two payments are asked together, then the first alone, which
    -- is stored, then the second alone, too large
    it "fails with the message of an answer too large, and keeps no summary, when the answer about one transaction is too large" $
      inDatabaseE $ do
        pool <- account
        let fake = manyCoinsStore 2
            second = (last fake.fakeTransactions).txid
            store = (toStore fake) {storeTransactions = \tids -> if second `elem` tids then throwError (TxsTooLarge tooLargeMessage) else storeTransactions (toStore fake) tids}
        synced <- syncPools cfg (btcStores store) [On btc pool] Incremental noQuestion
        liftIO $ syncedDown synced `shouldBe` [(AnyNetwork btc, "The store at http://store.test/ sent an answer of more than 64 MiB, which hw does not read")]
        summaries pool `dbShouldBeE` []

    it "lists the transactions of more addresses than it asks about at a time" $
      inDatabaseE $ do
        pool <- account
        -- externalAddr 1 to externalAddr 6 as well
        replicateM_ 6 $ nextAddress pool
        let twoAtATime = cfg {configParallelRequests = 2}
        res <- sync twoAtATime (toStore sevenAddressesStore) pool Incremental noQuestion
        -- Both lists are in the order of the transaction ids
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (7, 7)
        summaries pool
          `dbShouldBeE` [ (Just (fundingId 6 [(externalAddr 5, 1000)]), Store.BlockRef 800000 6, 1000),
                          (Just (fundingId 5 [(externalAddr 4, 1000)]), Store.BlockRef 800000 5, 1000),
                          (Just (fundingId 3 [(externalAddr 2, 1000)]), Store.BlockRef 800000 3, 1000),
                          (Just (fundingId 4 [(externalAddr 3, 1000)]), Store.BlockRef 800000 4, 1000),
                          (Just (fundingId 2 [(externalAddr 1, 1000)]), Store.BlockRef 800000 2, 1000),
                          (Just (fundingId 7 [(externalAddr 6, 1000)]), Store.BlockRef 800000 7, 1000),
                          (Just (fundingId 1 [(externalAddr 0, 1000)]), Store.BlockRef 800000 1, 1000)
                        ]
        paidAddresses pool
          `dbShouldBeE` [ ["1MZuimSXigp8oqxkVUvZofqHNtVjdcdAqc"],
                          ["1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx"],
                          ["1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr"],
                          ["1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1"],
                          ["1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg"],
                          ["1JReTkpFnsrMqhSEJwUNZXPAyeTo2HQfnE"],
                          ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]
                        ]
        balances pool `dbShouldBeE` (7000, 0, 7)

    it "fetches the raw transaction of a coin once, not again on a full sync" $
      inDatabaseE $ do
        pool <- account
        asked <- liftIO $ newIORef []
        let store = notingRawRequests asked $ toStore $ paymentStore
        _ <- sync cfg store pool Incremental noQuestion
        _ <- sync cfg store pool Full noQuestion
        liftIO $ readIORef asked `shouldReturn` [[realPaymentId]]
        rawTransactionCount `dbShouldBeE` 1

    it "fetches the raw transaction of a coin again when it is missing" $
      inDatabaseE $ do
        pool <- account
        asked <- liftIO $ newIORef []
        let store = notingRawRequests asked $ toStore $ paymentStore
        _ <- sync cfg store pool Incremental noQuestion
        lift $ P.deleteWhere ([] :: [P.Filter DBRawTx])
        _ <- sync cfg store pool Full noQuestion
        liftIO $ readIORef asked `shouldReturn` [[realPaymentId], [realPaymentId]]
        rawTransactionCount `dbShouldBeE` 1

    it "drops the raw transaction of a coin once the coin is spent" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        rawTransactionCount `dbShouldBeE` 1
        _ <- syncWith spentElsewhereStore pool
        coins pool `dbShouldBeE` []
        rawTransactionCount `dbShouldBeE` 0

    it "keeps the raw transaction of a spent coin while another coin comes from it" $
      inDatabaseE $ do
        pool <- account
        _ <- nextAddress pool
        _ <- syncWith realPayoutStore pool
        coins pool `dbShouldBeE` [OutPoint realPayoutId 0, OutPoint realPayoutId 1]
        rawTransactionCount `dbShouldBeE` 1
        _ <- syncWith realPayoutFirstSpentStore pool
        coins pool `dbShouldBeE` [OutPoint realPayoutId 1]
        rawTransactionCount `dbShouldBeE` 1
        _ <- syncWith realPayoutAllSpentStore pool
        coins pool `dbShouldBeE` []
        rawTransactionCount `dbShouldBeE` 0

    it "drops every raw transaction no coin comes from on a full sync" $
      inDatabaseE $ do
        pool <- account
        -- A raw transaction left behind by an older hw, which no coin comes from
        lift $ insertRawTx (spendingTx [(fakeTxHash 5, 0)] [(otherAddr 0, 1000)])
        _ <- syncWith paymentStore pool
        rawTransactionCount `dbShouldBeE` 2
        _ <- sync cfg (toStore paymentStore) pool Full noQuestion
        rawTransactionCount `dbShouldBeE` 1
        lift (hasRawTx realPaymentId) `dbShouldBeE` True

    it "refuses a store that does not return a raw transaction asked for" $
      inDatabaseE $ do
        pool <- account
        result <- lift $ runExceptT $ syncWith noRawStore pool
        liftIO $ result `shouldBe` Left "The store did not return the raw transaction a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e"

    -- The store lists the coin of payment a16ab47f...080e, and gives for
    -- its raw transaction another one, which pays externalAddr 0 40000:
    -- its txid, 8b9e5ad0...70b1, is the double SHA-256 of its bytes,
    -- worked out apart from hw
    it "refuses a store that answers the request for the raw transaction of a coin with another transaction, and stores no coin" $
      inDatabaseE $ do
        pool <- account
        let swapped = paymentStore {fakeRawTransactions = [(realPaymentId, fundingTx 1 [(externalAddr 0, 40000)])]}
        result <- lift $ runExceptT $ syncWith swapped pool
        liftIO $ result `shouldBe` Left "The store returned a raw transaction it was not asked for: 8b9e5ad01e8d9840988fc9f45a7e4dee6da6398e1e2316d7d8a24241f75370b1"
        coins pool `dbShouldBeE` []

    it "refuses a store that returns the raw transaction of a coin twice" $
      inDatabaseE $ do
        pool <- account
        let twice = paymentStore {fakeRawTransactions = [(realPaymentId, realPaymentTx), (realPaymentId, realPaymentTx)]}
        result <- lift $ runExceptT $ syncWith twice pool
        liftIO $ result `shouldBe` Left "The store returned the raw transaction a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e twice"
        coins pool `dbShouldBeE` []

    -- The raw transaction of the payment pays externalAddr 0 50000 at its
    -- output 0. Its txid, a16ab47f...080e, is the double SHA-256 of its
    -- bytes, worked out apart from hw.
    it "refuses a store that reports a coin worth less than its transaction pays, and stores none of its coins" $
      inDatabaseE $ do
        pool <- account
        let store = paymentStore {fakeUnspents = [coinOf realPaymentId (Just 800000) (externalAddr 0) 1100]}
        result <- lift $ runExceptT $ syncWith store pool
        liftIO $ result `shouldBe` Left "The store reports the coin a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e:0 as worth 1100 satoshis, but its transaction pays 50000"
        coins pool `dbShouldBeE` []

    it "refuses a store that reports a coin at another script than its transaction pays" $
      inDatabaseE $ do
        pool <- account
        let coin =
              Store.Unspent
                { Store.block = Store.BlockRef 800000 0,
                  Store.outpoint = OutPoint realPaymentId 0,
                  Store.value = Satoshi 50000,
                  Store.script = addressScript (externalAddr 1),
                  Store.address = Just (externalAddr 0)
                }
            store = paymentStore {fakeUnspents = [coin]}
        result <- lift $ runExceptT $ syncWith store pool
        liftIO $ result `shouldBe` Left "The store reports the coin a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e:0 at another script than its transaction pays"

    it "refuses a store that reports a coin at an output its transaction does not have" $
      inDatabaseE $ do
        pool <- account
        let store = paymentStore {fakeUnspents = [coinAt realPaymentId 1 (Just 800000) (externalAddr 0) 50000]}
        result <- lift $ runExceptT $ syncWith store pool
        liftIO $ result `shouldBe` Left "The store reports the coin a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e:1, but its transaction has 1 outputs"

    -- The fee rate of a summary is its fee divided by its size
    it "refuses a store that reports a transaction of weight 0, rather than dividing by it" $
      inDatabaseE $ do
        pool <- account
        let weightless (Store.Transaction b v l i o d r t x z _ f) = Store.Transaction b v l i o d r t x z 0 f
            store = paymentStore {fakeTransactions = weightless <$> paymentStore.fakeTransactions}
        result <- lift $ runExceptT $ syncWith store pool
        liftIO $ result `shouldBe` Left "The store reports a weight of 0 for the transaction a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e"

    -- 2^63 seconds is past any date the clock of the computer can show
    it "refuses a store that reports a transaction time past the latest a block can have, and stores nothing of it" $
      inDatabaseE $ do
        pool <- account
        let timeless = paymentStore {fakeTransactions = seenAt 9223372036854775808 <$> paymentStore.fakeTransactions}
        result <- lift $ runExceptT $ syncWith timeless pool
        liftIO $ result `shouldBe` Left "The store reports the time 9223372036854775808 for the transaction a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e, later than any block can be mined"
        summaries pool `dbShouldBeE` []
        coins pool `dbShouldBeE` []

    -- 4294967296 is 2^32, one second past the latest time a block header
    -- holds
    it "refuses a store that reports a transaction time of 4294967296, one second past the latest a block can have, and stores nothing of it" $
      inDatabaseE $ do
        pool <- account
        let late = paymentStore {fakeTransactions = seenAt 4294967296 <$> paymentStore.fakeTransactions}
        result <- lift $ runExceptT $ syncWith late pool
        liftIO $ result `shouldBe` Left "The store reports the time 4294967296 for the transaction a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e, later than any block can be mined"
        summaries pool `dbShouldBeE` []
        coins pool `dbShouldBeE` []

    -- 4294967295 is 2^32 - 1, the latest time a block header holds:
    -- 7 Feb 2106 06:28:15 UTC
    it "takes a transaction time of 4294967295, the latest a block can have" $
      inDatabaseE $ do
        pool <- account
        let latest = paymentStore {fakeTransactions = seenAt 4294967295 <$> paymentStore.fakeTransactions}
        _ <- syncWith latest pool
        (map (chainTime . chainOf) <$> txsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just (UTCTime (fromGregorian 2106 2 7) (6 * 3600 + 28 * 60 + 15))]

    -- The sync keeps such a payment as the store reports it, and may send
    -- it again under that id. Transaction 3 spends the coin of the
    -- payment.
    it "refuses a store that lists an unconfirmed payment of the portfolio under an id that its inputs and outputs do not hash to" $
      inDatabaseE $ do
        pool <- account
        let misnamed = spendingStoreTx (fakeTxHash 3) (Store.MemRef 1700000000) (realPaymentId, 0) (externalAddr 0) [(otherAddr 0, 49000)]
            store =
              mempoolSpentStore
                { fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.MemRef 1700000000) (fakeTxHash 3), Store.TxRef (Store.BlockRef 800000 1) realPaymentId])],
                  fakeTransactions = paymentStore.fakeTransactions <> [misnamed]
                }
        result <- lift $ runExceptT $ syncWith store pool
        liftIO $ result `shouldBe` Left "The store reports inputs and outputs for the transaction 0000000000000000000000000000000000000000000000000000000000000003 that do not hash to that id"

    it "refuses a store that lists fewer coins than it counts" $
      inDatabaseE $ do
        pool <- account
        result <- lift $ runExceptT $ syncWith fewerCoinsStore pool
        liftIO $ result `shouldBe` Left "The store counts 2 coins for the addresses to update but listed 1"

    -- The store says 60000 each time it is asked, and lists one coin of
    -- 50000. Nothing changed, so another sync would meet the same.
    it "goes by the coins of a store that counts another amount for the address, each time it is asked" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith (paymentStore {fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 60000) (Satoshi 0) 1 1 (Satoshi 60000)]}) pool
        balances pool `dbShouldBeE` (50000, 0, 1)

    it "refuses a store that lists fewer transactions than it counts" $
      inDatabaseE $ do
        pool <- account
        result <- lift $ runExceptT $ syncWith fewerTxsStore pool
        liftIO $
          result
            `shouldBe` Left "The store counts 2 transactions for 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj but listed 1"

    -- The store answers about the address of another wallet besides the
    -- ones asked: it must not reach the rows of another portfolio, nor
    -- plant coins at an address of nobody's
    it "refuses a store that answers about an address it was not asked about, on an incremental sync and on a full one" $
      inDatabaseE $ do
        pool <- account
        let store = toStore paymentStore
            tooMany = store {storeBalances = \addrs -> (<> [Store.Balance (otherAddr 0) (Satoshi 1000) (Satoshi 0) 1 1 (Satoshi 1000)]) <$> storeBalances store addrs}
        forM_ [Incremental, Full] $ \mode ->
          lift $ dbShouldFailWith "The store answered about other addresses than the ones asked" $ sync cfg tooMany pool mode noQuestion

    it "refuses a store that returns a transaction it was not asked for" $
      inDatabaseE $ do
        pool <- account
        let store = toStore paymentStore
            tooMany = store {storeTransactions = \tids -> (<> [incomingTx (fakeTxHash 9) (Store.BlockRef 800000 9) (otherAddr 0) 1000]) <$> storeTransactions store tids}
        lift $
          dbShouldFailWith "The store returned a transaction it was not asked for: 0000000000000000000000000000000000000000000000000000000000000009" $
            sync cfg tooMany pool Incremental noQuestion

    it "retires a pending transaction seen online" $
      inDatabaseE $ do
        pool <- account
        lift $ P.insert_ $ pendingRow pool pendingTx
        pendingHashes pool `dbShouldBeE` [txHash pendingTx]
        res <- syncWith sentStore pool
        pendingHashes pool `dbShouldBeE` []
        liftIO $ syncResRebroadcast res `shouldBe` 0

    -- An earlier sync stored the transaction in the history, in block
    -- 800000, before it became pending, as for the signed file of a
    -- payment the network had, imported by an hw that took such a file.
    -- The next sync finds nothing new to list.
    it "retires a pending transaction that an earlier sync stored in the history" $
      inDatabaseE $ do
        pool <- account
        let mined = txHash pendingTx
            minedStore =
              paymentStore
                { fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.BlockRef 800000 1) mined])],
                  fakeTransactions = [incomingTx mined (Store.BlockRef 800000 1) (externalAddr 0) 50000],
                  fakeUnspents = [coinOf mined (Just 800000) (externalAddr 0) 50000],
                  fakeRawTransactions = [(mined, pendingTx)]
                }
        _ <- syncWith minedStore pool
        lift $ P.insert_ $ pendingRow pool pendingTx
        _ <- syncWith minedStore pool
        pendingHashes pool `dbShouldBeE` []

    it "gives the label of a pending transaction it retires to that transaction in the history" $
      inDatabaseE $ do
        pool <- account
        lift $ P.insert_ $ pendingRow pool pendingTx
        held <- valueOn btc <$> requirePendingTx (txHash pendingTx)
        lift $ setPendingTxLabel held "Back to myself"
        _ <- syncWith sentStore pool
        (map txInfoLabel <$> txsAfter pool Nothing Nothing) `dbShouldBeE` ["Back to myself"]

    it "sends again a transaction the user sent that the store lost" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        -- The user sent the payment to otherAddr 0 but the store does not
        -- list it: the coin is still unspent
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        published <- liftIO $ newIORef []
        res <- sync cfg (takingPublished published $ toStore $ paymentStore) pool Incremental noQuestion
        liftIO $ (syncResRebroadcast res, syncResConflicted res) `shouldBe` (1, 0)
        liftIO $ readIORef published `shouldReturn` [txSignDataTx signedSpend]
        pendingHashes pool `dbShouldBeE` [txHash (txSignDataTx signedSpend)]
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]

    -- The store took the payment and does not list it afterwards. Its
    -- node may have refused the payment and given no reason, as a node of
    -- Bitcoin does to a peer, or the store may be late: the network may
    -- have the payment.
    it "does not count as sent again a transaction the store took and does not list" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        res <- sync cfg (toStore paymentStore) pool Incremental noQuestion
        liftIO $ syncResRebroadcast res `shouldBe` 0

    it "tells apart a transaction the store took again and does not list, and why it may be so" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        res <- sync cfg (toStore paymentStore) pool Incremental noQuestion
        liftIO $
          syncResNotListed res
            `shouldBe` [ ( txHash (txSignDataTx signedSpend),
                           "The transaction was handed to the network but the store has not seen it after 10 seconds"
                         )
                       ]

    -- The store did not say that it did not publish the payment
    it "does not tell a transaction the store took again and does not list as one the store did not publish" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        res <- sync cfg (toStore paymentStore) pool Incremental noQuestion
        liftIO $ syncResNotPublished res `shouldBe` []

    it "keeps pending and sent a transaction the store took and does not list" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        _ <- sync cfg (toStore paymentStore) pool Incremental noQuestion
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]

    -- The store says it did not publish the payment. That is the fate of
    -- one transaction: the sync keeps what it read, and the payment stays
    -- pending and sent, for the user to delete.
    it "goes on when the store says it did not publish a transaction sent again, and tells what the store said" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        let refusal = "The store at https://api.haskoin.com/ refused the transaction: The fee is too low"
        res <- sync cfg (refusingToPublish refusal $ toStore $ paymentStore) pool Incremental noQuestion
        liftIO $ syncResNotPublished res `shouldBe` [(txHash (txSignDataTx signedSpend), "The store at https://api.haskoin.com/ refused the transaction: The fee is too low")]
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]
        -- The payment received is still in the history, with its coin
        coins pool `dbShouldBeE` [OutPoint realPaymentId 0]

    it "does not count as sent again a transaction the store says it did not publish" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        res <- sync cfg (refusingToPublish "The fee is too low" $ toStore $ paymentStore) pool Incremental noQuestion
        liftIO $ syncResRebroadcast res `shouldBe` 0

    -- A store that gives no answer has failed, as on any other question
    it "fails when the store gives no answer about a transaction sent again" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        lift $
          dbShouldFailWith "The store at https://api.haskoin.com/ could not be reached: the connection failed" $
            sync cfg (failingToPublish "The store at https://api.haskoin.com/ could not be reached: the connection failed" $ toStore $ paymentStore) pool Incremental noQuestion

    -- The transaction is marked as sent already, and the store gave no
    -- answer about it: that is a failure of the store too
    it "fails when the store may have taken a transaction sent again and gave no answer that says so" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        lift $
          dbShouldFailWith "The store at https://api.haskoin.com/ could not be reached: it did not answer in time" $
            sync cfg (maybePublishing "The store at https://api.haskoin.com/ could not be reached: it did not answer in time" $ toStore $ paymentStore) pool Incremental noQuestion

    it "leaves alone a signed transaction the user has not sent" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        _ <- importPendingTx pool signedSpend
        published <- liftIO $ newIORef []
        res <- sync cfg (notingPublished published $ toStore $ paymentStore) pool Incremental noQuestion
        liftIO $ (syncResRebroadcast res, syncResConflicted res) `shouldBe` (0, 0)
        liftIO $ readIORef published `shouldReturn` []

    it "does not send again a sent transaction in conflict, which the network would refuse" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        published <- liftIO $ newIORef []
        res <- sync cfg (notingPublished published $ toStore $ spentElsewhereStore) pool Incremental noQuestion
        liftIO $ (syncResRebroadcast res, syncResConflicted res) `shouldBe` (0, 1)
        liftIO $ readIORef published `shouldReturn` []

    it "reports a pending transaction whose coin was spent by another transaction" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool unsignedSpend
        coins pool `dbShouldBeE` [OutPoint realPaymentId 0]
        res <- syncWith spentElsewhereStore pool
        liftIO $ (syncResRebroadcast res, syncResConflicted res) `shouldBe` (0, 1)
        coins pool `dbShouldBeE` []
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, False, False, True))]
        -- Nothing is left to free but the change address, which it had none of
        deleteTx (sameStores (toStore emptyStore)) pendingHash `dbShouldBeE` (0, 0)
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing) `dbShouldBeE` []

    -- A reorganisation replaced the payment received, and the store has
    -- nothing of it any more. The wallet had it, and saw it go.
    it "reports a pending transaction whose coin went with its transaction in a reorganisation" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool unsignedSpend
        res <- syncWith realPaymentGoneStore pool
        liftIO $ syncResConflicted res `shouldBe` 1
        coins pool `dbShouldBeE` []
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, False, False, True))]

    it "does not send again a sent transaction whose coin went with its transaction in a reorganisation" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        published <- liftIO $ newIORef []
        res <- sync cfg (notingPublished published $ toStore realPaymentGoneStore) pool Incremental noQuestion
        liftIO $ (syncResRebroadcast res, syncResConflicted res) `shouldBe` (0, 1)
        liftIO $ readIORef published `shouldReturn` []

    -- The first chain comes back, with the payment in it: the coin is
    -- there again, and the pending transaction can spend it
    it "takes the conflict away when the transaction its coin comes from is back" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool unsignedSpend
        _ <- syncWith realPaymentGoneStore pool
        res <- syncWith paymentStore pool
        liftIO $ syncResConflicted res `shouldBe` 0
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, False, False, False))]

    it "retires a sent transaction the network confirmed under another id, its signatures re-encoded by a miner" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        published <- liftIO $ newIORef []
        res <- sync cfg (notingPublished published $ toStore $ malleatedStore) pool Incremental noQuestion
        -- Neither in conflict nor sent again: the payment is on the chain
        liftIO $ (syncResRebroadcast res, syncResConflicted res) `shouldBe` (0, 0)
        liftIO $ readIORef published `shouldReturn` []
        pendingTxsAfter pool Nothing Nothing `dbShouldBeE` []
        -- The payment shows under the id the network gave it
        summaries pool
          `dbShouldBeE` [ (Just (fakeTxHash 9), Store.BlockRef 800001 1, -50000),
                          (Just realPaymentId, Store.BlockRef 800000 1, 50000)
                        ]

    it "gives the label of a transaction the network has under another id to that id" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool signedSpend {txSignDataLabel = "Rent"}
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        _ <- syncWith malleatedStore pool
        lift (txLabel pool (fakeTxHash 9)) `dbShouldBeE` "Rent"

    it "retires an unsigned pending transaction the network has, signed and sent elsewhere" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        _ <- importPendingTx pool unsignedSpend
        res <- syncWith malleatedStore pool
        liftIO $ syncResConflicted res `shouldBe` 0
        pendingTxsAfter pool Nothing Nothing `dbShouldBeE` []

    it "asks the store about the parents of the pending transactions, and about a rival only when there is one" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        _ <- importPendingTx pool unsignedSpend
        held <- pendingTxs pool
        free <- liftIO $ newIORef []
        _ <- recordStanding (notingTxRequests free $ toStore $ paymentStore) held
        liftIO $ readIORef free `shouldReturn` [[realPaymentId]]
        rivalled <- liftIO $ newIORef []
        _ <- recordStanding (notingTxRequests rivalled $ toStore $ spentElsewhereStore) held
        liftIO $ readIORef rivalled `shouldReturn` [[realPaymentId], [fakeTxHash 8]]

    it "clears the conflict once the transaction that spent the coin leaves the chain" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        pendingHash <- importPendingTx pool unsignedSpend
        _ <- syncWith spentElsewhereStore pool
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, False, False, True))]
        -- A reorganisation undoes transaction 8: the store lists the coin
        -- unspent again, and the full sync that follows finds it free
        res <- sync cfg (toStore paymentStore) pool Full noQuestion
        liftIO $ syncResConflicted res `shouldBe` 0
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, False, False, False))]
        coins pool `dbShouldBeE` [OutPoint realPaymentId 0]

    it "reports a sweep of another portfolio's coin once the coin is spent elsewhere" $
      inDatabaseE $ do
        pool <- account
        otherPool <- secondAccount
        _ <- syncWith paymentStore pool
        sweepHash <- importPendingTx otherPool sweepToOther
        -- The sync of the other portfolio is enough: the store is asked
        -- about the coin, whatever the portfolio it belongs to
        res <- syncWith spentElsewhereStore otherPool
        liftIO $ syncResConflicted res `shouldBe` 1
        ((pendingFlags <$>) <$> pendingTxsAfter otherPool Nothing Nothing)
          `dbShouldBeE` [Just ((sweepHash, False, False, True))]

    it "reports a sweep of a coin outside the wallet once that coin is spent elsewhere" $
      inDatabaseE $ do
        pool <- account
        sweepHash <- importPendingTx pool outsideSweep
        unspent <- syncWith outsideStore pool
        liftIO $ syncResConflicted unspent `shouldBe` 0
        spent <- syncWith outsideSpentStore pool
        liftIO $ syncResConflicted spent `shouldBe` 1
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just ((sweepHash, False, False, True))]

    it "follows a payment the wallet made: the coin goes, the change comes, the summary is outgoing" $
      inDatabaseE $ do
        pool <- account
        -- The change address, /1/0, and the coin to spend
        _ <- changeAddress cfg pool Bip44
        _ <- syncWith paymentStore pool
        -- The user prepared, signed and sent the payment, as broadcast leaves
        -- it: pending, online, its raw transaction stored
        lift $ P.insert_ $ pendingRow pool changeSpendTx
        lift (setPendingTxOnline (nosigHash changeSpendTx)) `dbShouldBeE` 1
        lift $ insertRawTx changeSpendTx
        -- The store lists it, confirmed
        res <- syncWith changeSpentStore pool
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (1, 2)
        -- An outgoing transaction of 41000: 40000 paid and 1000 of fee, 9000 of change to /1/0
        txInfos <- txsAfter pool Nothing Nothing
        spend <- liftMaybe (failureSaying "The payment has no summary") $ find ((== Just (txHash changeSpendTx)) . txInfoHash) txInfos
        let summary = txInfoSummary spend
        liftIO $ do
          summaryType summary `shouldBe` TxOutgoing
          summaryAmount summary `shouldBe` -41000
          summaryFee summary `shouldBe` 1000
          Map.toList (summaryOtherOutputs summary) `shouldBe` [(otherAddr 0, 40000)]
          Map.toList (Map.map myOutputsPath (summaryMyOutputs summary)) `shouldBe` [(internalAddr 0, legacyPath (Deriv :/ idx 1 :/ idx 0))]
          Map.keys (summaryMyInputs summary) `shouldBe` [externalAddr 0]
          pendingFlags spend `shouldBe` Nothing
        coins pool `dbShouldBeE` [OutPoint (txHash changeSpendTx) 1]
        balances pool `dbShouldBeE` (9000, 0, 1)
        pendingHashes pool `dbShouldBeE` []
        -- The parent of the spent coin is gone; the payment stays, for its change
        rawTransactionCount `dbShouldBeE` 1
        lift (hasRawTx (txHash changeSpendTx)) `dbShouldBeE` True

    it "syncs each portfolio on its own" $
      inDatabaseE $ do
        pool <- account
        pool2 <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
        addr2 <- nextAddress pool2
        liftIO $ dBAddressAddress addr2 `shouldBe` externalAddr2Text
        _ <- syncWith twoWalletsStore pool
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 1, 50000)]
        summaries pool2 `dbShouldBeE` []
        balances pool2 `dbShouldBeE` (0, 0, 0)
        _ <- syncWith twoWalletsStore pool2
        summaries pool2 `dbShouldBeE` [(Just secondWalletPaymentId, Store.BlockRef 800001 1, 30000)]
        coins pool2 `dbShouldBeE` [OutPoint secondWalletPaymentId 0]
        balances pool `dbShouldBeE` (50000, 0, 1)
        balances pool2 `dbShouldBeE` (30000, 0, 1)

    it "syncs a portfolio on another network, with the best block of that network" $
      inDatabaseE $ do
        (accId, acc) <- testNewAccBch
        liftIO $ dBAccountXPubKey acc `shouldBe` testAccountXPubBch
        let pool = valueOn bch (accountPool acc)
        addr <- nextAddress pool
        liftIO $ dBAddressAddress addr `shouldBe` bchExternalAddrText
        res <- sync cfg (toStore cashPaymentStore) pool Incremental noQuestion
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (1, 1)
        summaries pool `dbShouldBeE` [(Just cashPaymentId, Store.BlockRef 800000 1, 50000)]
        (map jsonCoinOutpoint <$> coinsAfter pool [accId] AllCoins Nothing Nothing) `dbShouldBeE` [OutPoint cashPaymentId 0]
        balances pool `dbShouldBeE` (50000, 0, 1)
        getBest bch `dbShouldBeE` Just (BestBlock (headerHash (blockAt 800002 1).header) 800002 (Just 1700000000))
        getBest btc `dbShouldBeE` Nothing

  -- A node drops a payment that no block holds yet when its mempool is
  -- full, when the payment is too old, or when it stops without saving its
  -- mempool, and the store then stops listing the payment. Other nodes may
  -- still hold it. The store of these tests serves a chain held in a
  -- reference ('chainStore'): it lists each transaction under the hash of
  -- its raw transaction, and takes into its mempool what it is handed.
  -- A store may say at the first health check of a command that its
  -- mempool lacks nothing, up to a second after it began to lack
  -- transactions. The wallet saw a payment of 50000 in the mempool, which
  -- the store then no longer returns.
  describe "The health checks of a sync that finds a transaction gone" $ do
    let -- The store, counting the times its health is asked again
        countingAgain asked store =
          (toStore store) {storeHealthAgain = MempoolGeneration [] <$ liftIO (modifyIORef asked (+ 1))}
        -- The store, saying when it is asked again that its mempool is short
        shortWhenAskedAgain store =
          (toStore store) {storeHealthAgain = throwError (Unhealthy (Just ServerNotReady) "The store is still loading")}
        -- How many times a sync of the pool with the second store asks
        -- its health again, after a sync with the first store
        askedAgain mode seenFirst seenThen = do
          pool <- account
          asked <- liftIO $ newIORef (0 :: Int)
          _ <- syncWith seenFirst pool
          _ <- sync cfg (countingAgain asked seenThen) pool mode noQuestion
          liftIO $ readIORef asked
        -- The sync of the pool with a store that no longer returns the
        -- payment, and that says when asked again that its mempool is
        -- short: the pool, and what the sync answers
        refusedWhenAskedAgain = do
          pool <- account
          _ <- syncWith mempoolStore pool
          synced <- syncPools cfg (btcStores (shortWhenAskedAgain forgottenStore)) [On btc pool] Incremental noQuestion
          return (pool, synced)

    it "are not asked for by a sync that finds no transaction gone from the store" $
      inDatabaseE $
        askedAgain Incremental mempoolStore mempoolStore `dbShouldBeE` 0

    it "are two for a sync that finds a payment the store no longer returns" $
      inDatabaseE $
        askedAgain Incremental mempoolStore forgottenStore `dbShouldBeE` 2

    it "are two for a sync that finds a payment the store reports as replaced" $
      inDatabaseE $
        askedAgain Incremental mempoolStore replacedStore `dbShouldBeE` 2

    it "are two for a full sync that finds a payment the store no longer lists" $
      inDatabaseE $
        askedAgain Full mempoolStore forgottenStore `dbShouldBeE` 2

    it "are told on the status line as the first one is: checking the store" $
      inDatabaseE $ do
        pool <- account
        steps <- liftIO $ newIORef []
        _ <- syncWith mempoolStore pool
        _ <- sync cfg (toStore forgottenStore) pool Incremental noQuestion {status = notingStepsOf steps}
        liftIO $
          (filter ((== CheckingStore) . snd) <$> readIORef steps)
            `shouldReturn` replicate 3 ("portfolio0 btc", CheckingStore)

    -- The store does not return the payment, then has it again when the
    -- sync reads it between the two checks: it was missing for a moment
    it "refuse the store when the reading between them finds the transaction, and leave it alive" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith mempoolStore pool
        reading <- liftIO $ newIORef False
        let back =
              (toStore forgottenStore)
                { storeHealthAgain = MempoolGeneration [] <$ liftIO (writeIORef reading True),
                  storeTransactions = \tids -> do
                    between <- liftIO $ readIORef reading
                    storeTransactions (toStore (if between then mempoolStore else forgottenStore)) tids
                }
        synced <- syncPools cfg (btcStores back) [On btc pool] Incremental noQuestion
        liftIO $
          syncedDown synced
            `shouldBe` [ ( AnyNetwork btc,
                           "The store did not have a transaction of the wallet, and a moment later it had it. \
                           \Try again in a few minutes"
                         )
                       ]
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.MemRef 1700000000, 50000)]
        deadSummaries pool `dbShouldBeE` []

    it "leaves the network out of the sync when it fails, with the failure of the store" $
      inDatabaseE $ do
        (_, synced) <- refusedWhenAskedAgain
        liftIO $ (syncedPools synced, syncedDown synced) `shouldBe` ([], [(AnyNetwork btc, serverFailure (AnyNetwork btc) (Just ServerNotReady) "The store is still loading")])

    it "leaves the payment alive in the history when it fails" $
      inDatabaseE $ do
        (pool, _) <- refusedWhenAskedAgain
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.MemRef 1700000000, 50000)]
        deadSummaries pool `dbShouldBeE` []

    it "leaves the coin of the payment and the balance when it fails" $
      inDatabaseE $ do
        (pool, _) <- refusedWhenAskedAgain
        coins pool `dbShouldBeE` [OutPoint realPaymentId 0]
        balances pool `dbShouldBeE` (0, 50000, 1)

  describe "A payment of the portfolio that the store stopped listing" $ do
    let syncOn chain pool = sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
        -- The pool with its first change address too, internalAddr 0,
        -- synced with the chain of 'realPaymentChain'
        paid = do
          pool <- account
          _ <- changeAddress cfg pool Bip44
          chain <- liftIO $ newIORef realPaymentChain
          _ <- syncOn chain pool
          return (pool, chain)
        -- The same, once the network took the payments given, in that
        -- order, and a sync saw them. The wallet never held them as
        -- pending: another computer with the same mnemonic made them.
        seen payments = do
          (pool, chain) <- paid
          liftIO $ forM_ payments $ modifyIORef chain . takingTx
          _ <- syncOn chain pool
          return (pool, chain)
        -- The node of the store forgets its mempool
        forgetting chain = liftIO $ writeIORef chain realPaymentChain

    it "is pending again, as sent, after the sync that no longer finds it" $
      inDatabaseE $ do
        (pool, chain) <- seen [changeSpendTx]
        forgetting chain
        _ <- syncOn chain pool
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just (nosigHash changeSpendTx, True, True, False)]

    it "is handed to the store again by the sync that makes it pending" $
      inDatabaseE $ do
        (pool, chain) <- seen [changeSpendTx]
        forgetting chain
        res <- syncOn chain pool
        liftIO $ syncResRebroadcast res `shouldBe` 1
        liftIO $ (inMempool <$> readIORef chain) `shouldReturn` [changeSpendTx]

    -- txs lists the payment received alone, in block 800000
    it "is out of the history while it is pending again, and not dead" $
      inDatabaseE $ do
        (pool, chain) <- seen [changeSpendTx]
        forgetting chain
        _ <- syncOn chain pool
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 0, 50000)]

    -- The sync that finds it gone takes it out of the history
    it "is counted as a transaction updated by the sync that makes it pending" $
      inDatabaseE $ do
        (pool, chain) <- seen [changeSpendTx]
        forgetting chain
        res <- syncOn chain pool
        liftIO $ syncResTxUpdates res `shouldBe` 1

    -- The coin of 50000 it spends is the portfolio's again, since the
    -- store lists it unspent, and the payment holds it
    it "holds the coin it spends, which the portfolio cannot spend" $
      inDatabaseE $ do
        (pool, chain) <- seen [changeSpendTx]
        forgetting chain
        res <- syncOn chain pool
        coins pool `dbShouldBeE` [OutPoint realPaymentId 0]
        liftIO $ syncResSpendable res `shouldBe` 0

    it "is pending again on a full sync too" $
      inDatabaseE $ do
        (pool, chain) <- seen [changeSpendTx]
        forgetting chain
        _ <- sync cfg (chainStore chain 1700000000) pool Full noQuestion
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just (nosigHash changeSpendTx, True, True, False)]

    -- The user sent it from this wallet, with a label. The first sync
    -- sees it, the second finds it gone and sends it again, and the third
    -- finds it listed. txs lists the newest first.
    it "is back in the history with its label once the store lists it again" $
      inDatabaseE $ do
        (pool, chain) <- paid
        lift $ P.insert_ $ pendingRow pool changeSpendTx
        lift (setPendingTxOnline (nosigHash changeSpendTx)) `dbShouldBeE` 1
        held <- valueOn btc <$> requirePendingTx (nosigHash changeSpendTx)
        lift $ setPendingTxLabel held "Rent"
        liftIO $ modifyIORef chain (takingTx changeSpendTx)
        _ <- syncOn chain pool
        forgetting chain
        _ <- syncOn chain pool
        _ <- syncOn chain pool
        (map txInfoLabel <$> txsAfter pool Nothing Nothing) `dbShouldBeE` ["Rent", ""]
        pendingHashes pool `dbShouldBeE` []

    -- The other computer of the wallet replaced the payment by one that
    -- spends the same coin, and the network took that one. No node takes
    -- the first again.
    it "stays dead when another transaction spends its coin" $
      inDatabaseE $ do
        (pool, chain) <- seen [txSignDataTx signedSpend]
        liftIO $ modifyIORef chain (takingTx changeSpendTx)
        _ <- syncOn chain pool
        deadSummaries pool `dbShouldBeE` [Just (txHash (txSignDataTx signedSpend))]
        pendingHashes pool `dbShouldBeE` []

    -- The network dropped the second payment with the first, whose
    -- change it spends. That change no longer exists.
    it "stays dead when it spent the change of a payment that another transaction replaced" $
      inDatabaseE $ do
        (pool, chain) <- seen [changeSpendTx, changeSpentAgainTx]
        liftIO $ modifyIORef chain (takingTx (txSignDataTx signedSpend))
        _ <- syncOn chain pool
        dead <- deadSummaries pool
        liftIO $ dead `shouldMatchList` [Just (txHash changeSpendTx), Just (txHash changeSpentAgainTx)]
        pendingHashes pool `dbShouldBeE` []

    -- No node takes the second payment without the first
    it "is sent again before the payment that spends its change" $
      inDatabaseE $ do
        (pool, chain) <- seen [changeSpendTx, changeSpentAgainTx]
        forgetting chain
        published <- liftIO $ newIORef []
        _ <- sync cfg (notingPublished published (chainStore chain 1700000000)) pool Incremental noQuestion
        liftIO $ readIORef published `shouldReturn` [changeSpendTx, changeSpentAgainTx]

    -- A block held the payment, and a reorganisation left it out: block
    -- 800002 is another one, and the chain is one block longer. The store
    -- lists the payment again if the network still has it. The sync does
    -- not send it from here.
    it "stays dead when a block held it and a reorganisation left it out" $
      inDatabaseE $ do
        pool <- account
        _ <- changeAddress cfg pool Bip44
        _ <- syncWith changeSpentStore pool
        published <- liftIO $ newIORef []
        let leftOut = paymentStore {fakeBest = blockAt 800003 7, fakeBlocks = [blockAt 800002 9, blockAt 800003 7]}
        _ <- sync cfg (notingPublished published (toStore leftOut)) pool Incremental noQuestion
        deadSummaries pool `dbShouldBeE` [Just (txHash changeSpendTx)]
        pendingHashes pool `dbShouldBeE` []
        liftIO $ readIORef published `shouldReturn` []

  describe "The balances of txs when the history changes in the middle" $ do
    -- The payment of 10000 lands between the 30000 and the 20000:
    -- 30000 + 10000 = 40000, and 40000 + 20000 = 60000
    it "takes in an old payment found late, and changes only the balances above it" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        listedBalances pool `dbShouldBeE` [(Just paid20000Id, Just 50000), (Just paid30000Id, Just 30000)]
        _ <- nextAddress pool
        _ <- syncWith latePaymentStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just paid20000Id, Just 60000),
                          (Just oldPaymentId, Just 40000),
                          (Just paid30000Id, Just 30000)
                        ]

    -- 90000 was there with the middle payment of 40000, 50000 without it
    it "drops a payment in the middle a reorganisation left out, and changes only the balances above it" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith threePaymentsStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just paid20000Id, Just 90000),
                          (Just paid40000Id, Just 70000),
                          (Just paid30000Id, Just 30000)
                        ]
        _ <- syncWith middleLeftOutStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just paid20000Id, Just 50000),
                          (Just paid40000Id, Nothing),
                          (Just paid30000Id, Just 30000)
                        ]

    -- 50000 confirmed + 15000 unconfirmed = 65000 before, and
    -- 50000 + 5000 = 55000 once the 10000 is replaced
    it "drops an unconfirmed payment replaced in the middle of the mempool, on an incremental sync" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoUnconfirmedStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just unconfirmed5000Id, Just 65000),
                          (Just unconfirmed10000Id, Just 60000),
                          (Just paid20000Id, Just 50000),
                          (Just paid30000Id, Just 30000)
                        ]
        _ <- syncWith oneReplacedStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just unconfirmed5000Id, Just 55000),
                          (Just unconfirmed10000Id, Nothing),
                          (Just paid20000Id, Just 50000),
                          (Just paid30000Id, Just 30000)
                        ]

    -- The wallet saw the payment, then its replacement, while the chain
    -- was at block 799999. Block 800000 then confirmed the payment after
    -- all, and the replacement died.
    it "lists a payment a later block confirmed after all above its replacement that died" $
      inDatabaseE $ do
        pool <- account
        let at799999 store = store {fakeBest = blockAt 799999 1, fakeBlocks = [blockAt 799999 1]}
        _ <- syncWith (at799999 mempoolStore) pool
        _ <- syncWith (at799999 sameAmountReplacedStore) pool
        _ <- syncWith (replacementLostStore {fakeBlocks = [blockAt 799999 1, blockAt 800002 1]}) pool
        listedBalances pool `dbShouldBeE` [(Just realPaymentId, Just 50000), (Just sameAmountId, Nothing)]

    -- The block puts the spending of the 20000, transaction 8, at
    -- position 1, before the payment it spends, transaction 3, at position
    -- 5, as a block of Bitcoin Cash may. 30000 + 20000 = 50000 after the
    -- payment, and 50000 - 20000 = 30000 after its spending.
    it "lists a spending above the payment it spends in its block, though the block puts it first" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith spentBeforePaidStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just (fakeTxHash 8), Just 30000),
                          (Just paid20000Id, Just 50000),
                          (Just paid30000Id, Just 30000)
                        ]

    -- One chain serves both portfolios, so its reorganisation concerns both
    it "marks a payment a reorganisation left out as dead in every portfolio hw sync goes through" $
      inDatabaseE $ do
        mainPool <- account
        secondPool <- secondAccount
        _ <- syncPools cfg (storesOf btc twoWalletsStore) [On btc mainPool, On btc secondPool] Incremental noQuestion
        _ <- syncPools cfg (storesOf btc secondLeftOutStore) [On btc mainPool, On btc secondPool] Incremental noQuestion
        listedBalances secondPool `dbShouldBeE` [(Just secondWalletPaymentId, Nothing)]

    it "marks a payment a reorganisation left out as dead in a portfolio synced after another one" $
      inDatabaseE $ do
        mainPool <- account
        secondPool <- secondAccount
        _ <- syncWith twoWalletsStore mainPool
        _ <- syncWith twoWalletsStore secondPool
        _ <- syncWith secondLeftOutStore mainPool
        _ <- syncWith secondLeftOutStore secondPool
        listedBalances secondPool `dbShouldBeE` [(Just secondWalletPaymentId, Nothing)]

    it "marks a payment a reorganisation left out as dead in that portfolio on a full sync, whatever came before" $
      inDatabaseE $ do
        mainPool <- account
        secondPool <- secondAccount
        _ <- syncWith twoWalletsStore mainPool
        _ <- syncWith twoWalletsStore secondPool
        _ <- syncWith secondLeftOutStore mainPool
        _ <- syncWith secondLeftOutStore secondPool
        _ <- sync cfg (toStore secondLeftOutStore) secondPool Full noQuestion
        listedBalances secondPool `dbShouldBeE` [(Just secondWalletPaymentId, Nothing)]

  describe "The block the last sync of a portfolio on a network reached" $ do
    let twoAccounts = do
          mainPool <- account
          secondPool <- secondAccount
          return (mainPool, secondPool)
        syncedBlockKey pool = DBSyncedBlockKey pool.poolPortfolio (poolNetworkName pool)

    it "is stored for the portfolio that synced, and for no other" $
      inDatabaseE $ do
        (mainPool, secondPool) <- twoAccounts
        _ <- syncWith twoWalletsStore mainPool
        syncedBlock mainPool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800002 1).header) 800002)
        syncedBlock secondPool `dbShouldBeE` Nothing

    -- The block 800002 was mined at 1700000000, 14 Nov 2023 at 22:13:20
    -- UTC, and the block 800003 at 1704196800, 2 Jan 2024 at 12:00 UTC
    it "is stored with the time of its header for each portfolio: a later sync of another portfolio leaves the time of the first" $
      inDatabaseE $ do
        (mainPool, secondPool) <- twoAccounts
        let laterChain = twoWalletsStore {fakeBest = blockMinedAt 800003 7 1704196800 0, fakeBlocks = [blockAt 800002 1, blockMinedAt 800003 7 1704196800 0]}
        _ <- syncWith twoWalletsStore mainPool
        _ <- syncWith laterChain secondPool
        (fmap (.reachedTime) <$> lastReached mainPool) `dbShouldBeE` Just 1700000000
        (fmap (.reachedTime) <$> lastReached secondPool) `dbShouldBeE` Just 1704196800

    -- The hash is that of the 80 bytes of the header of the block 800002,
    -- computed apart from hw. The block was mined at 'seenTime'.
    it "is given with its hash, its height and the time it was mined, beside the time the sync ended by the clock" $
      inDatabaseE $ do
        pool <- account
        start <- liftIO getCurrentTime
        _ <- syncWith paymentStore pool
        end <- liftIO getCurrentTime
        found <- lift $ lastSync pool
        liftIO $ do
          [(reached.lastSyncBlock, reached.lastSyncHeight, reached.lastSyncBlockTime) | Just reached <- [found]]
            `shouldBe` [("bae41a8b76810d8c25e298dc9dc91f9ee1a78f7862de94cc6797b8864c614422", 800002, seenTime)]
          [reached.lastSyncTime | Just reached <- [found]] `shouldSatisfy` all (\ended -> start <= ended && ended <= end)

    it "is what the incremental sync of each portfolio asks the store about" $
      inDatabaseE $ do
        (mainPool, secondPool) <- twoAccounts
        let laterChain = twoWalletsStore {fakeBest = blockAt 800003 7, fakeBlocks = [blockAt 800002 1, blockAt 800003 7]}
        _ <- syncWith twoWalletsStore mainPool
        _ <- syncWith laterChain secondPool
        asked <- liftIO $ newIORef []
        let store = notingBlockRequests asked (toStore laterChain)
        _ <- sync cfg store mainPool Incremental noQuestion
        _ <- sync cfg store secondPool Incremental noQuestion
        -- Each asks about the block it reached and the one a hundred
        -- below, and about the block a hundred below the best one,
        -- 799903. The first also asks about the block 800003 that the
        -- other portfolio reached, which it has reached itself when the
        -- second asks. Each sync ends with a question about the best block
        -- alone, whether it is still there.
        liftIO $ readIORef asked `shouldReturn` [[799902, 799903, 800002, 800003], [800003], [799903, 800003], [800003]]

    -- No reorganisation tells of it: only looking at every address does
    it "makes a sync look at every address when the portfolio has no block it last synced to" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        lift $ P.delete (syncedBlockKey pool)
        _ <- syncWith (leftOutStore {fakeBest = blockAt 800002 1, fakeBlocks = [blockAt 800002 1]}) pool
        deadSummaries pool `dbShouldBeE` [Just paid20000Id]

    it "refuses an incremental sync when it does not read, and a full sync stores it again" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        lift $ P.update (syncedBlockKey pool) [DBSyncedBlockBlock P.=. "nonsense"]
        lift $
          dbShouldFailWith "The block the last sync of the portfolio reached does not read: sync --full stores it again" $
            syncWith paymentStore pool
        _ <- sync cfg (toStore paymentStore) pool Full noQuestion
        syncedBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800002 1).header) 800002)

  describe "The settled block of a portfolio on a network, a hundred blocks below the one its last sync reached" $ do
    let outOfMain (Store.BlockData h _ w hd z wt t o f s) = Store.BlockData h False w hd z wt t o f s
        syncedBlockKey pool = DBSyncedBlockKey pool.poolPortfolio (poolNetworkName pool)
        -- The store of the last sync was at block 800002: the wallet keeps
        -- block 799902 of it
        syncedTo800002 = do
          pool <- account
          _ <- syncWith paymentStore pool
          return pool
        -- A store at the same height, with another block at height 799902
        otherChain = emptyStore {fakeBlocks = [blockAt 799902 5, blockAt 800002 1]}
        -- The refusal names the block the wallet keeps, by the hash of
        -- 'deepBlock'
        otherChainRefused =
          "The store at https://api.haskoin.com/btc/ is on another chain of btc than the wallet synced with: it does not have the block "
            <> "ef0f4a242609c480d56f34b0547417e5a81f50d7204e9a2629b34fec5793de53 at height 799902, which is too deep for a reorganization to replace. "
            <> "hw did not sync btc with it. If the chain of this store is the right one, as after a test network was reset or when the server of the last sync was wrong, follow it with:\n  hw sync --network btc --new-chain"

    -- 800002 - 100 = 799902
    it "is stored by the sync, with the block it reached" $
      inDatabaseE $ do
        pool <- syncedTo800002
        settledBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (deepBlock 799902).header) 799902)

    -- 800003 - 100 = 799903
    it "moves up with the chain at the next sync" $
      inDatabaseE $ do
        pool <- syncedTo800002
        _ <- syncWith (paymentStore {fakeBest = blockAt 800003 7, fakeBlocks = [blockAt 800002 1, blockAt 800003 7]}) pool
        settledBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (deepBlock 799903).header) 799903)

    it "is the first block of a chain that is not a hundred blocks long" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith (emptyStore {fakeBest = blockAt 40 1, fakeBlocks = [blockAt 40 1]}) pool
        settledBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (deepBlock 0).header) 0)

    -- The store is at block 799901, one block short of the settled block
    it "refuses a store whose chain ends below it, and tells how to follow that store" $
      inDatabaseE $ do
        pool <- syncedTo800002
        lift $
          dbShouldFailWith storeBehindRefusal $
            syncWith (emptyStore {fakeBest = blockAt 799901 1, fakeBlocks = [blockAt 799901 1]}) pool

    -- The store lists no payment: a sync that followed it would mark the
    -- payment of the wallet dead
    it "leaves the wallet as it was when it refuses a store" $
      inDatabaseE $ do
        pool <- syncedTo800002
        lift $ dbShouldFailWith storeBehindRefusal $ syncWith (emptyStore {fakeBest = blockAt 799901 1, fakeBlocks = [blockAt 799901 1]}) pool
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 1, 50000)]
        deadSummaries pool `dbShouldBeE` []
        syncedBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800002 1).header) 800002)

    -- The store is at block 799950, 52 blocks behind the wallet: it has
    -- block 799902, and the sync takes it as it takes a reorganisation
    it "follows a store that is behind the wallet and still has it" $
      inDatabaseE $ do
        pool <- syncedTo800002
        _ <- syncWith (paymentStore {fakeBest = blockAt 799950 1, fakeBlocks = [blockAt 799950 1]}) pool
        syncedBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 799950 1).header) 799950)

    it "refuses a store that has another block at its height" $
      inDatabaseE $ do
        pool <- syncedTo800002
        lift $ dbShouldFailWith otherChainRefused $ syncWith otherChain pool

    it "refuses a store that has it out of its main chain" $
      inDatabaseE $ do
        pool <- syncedTo800002
        lift $
          dbShouldFailWith otherChainRefused $
            syncWith (emptyStore {fakeBlocks = [outOfMain (deepBlock 799902), blockAt 799902 5, blockAt 800002 1]}) pool

    it "refuses such a store on a full sync too" $
      inDatabaseE $ do
        pool <- syncedTo800002
        lift $ dbShouldFailWith otherChainRefused $ sync cfg (toStore otherChain) pool Full noQuestion

    -- The payment of the wallet is not on the new chain
    it "follows such a store on a sync told to take a new chain, which keeps the block of that chain" $
      inDatabaseE $ do
        pool <- syncedTo800002
        _ <- sync cfg (toStore otherChain) pool NewChain noQuestion
        settledBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 799902 5).header) 799902)
        deadSummaries pool `dbShouldBeE` [Just realPaymentId]

    it "takes the chain of any store on the first sync of a portfolio" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith otherChain pool
        settledBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 799902 5).header) 799902)

    -- The store has no block of its main chain at height 799902, below
    -- its best block 800002
    it "refuses a store that has no block of its chain a hundred below its best block" $
      inDatabaseE $ do
        pool <- account
        lift $
          dbShouldFailWith "The store at https://api.haskoin.com/btc/ has no block of btc at height 799902, which is below its best block" $
            syncWith (emptyStore {fakeBlocks = [outOfMain (deepBlock 799902), blockAt 800002 1]}) pool

    it "refuses an incremental sync when it does not read, and a full sync stores it again" $
      inDatabaseE $ do
        pool <- syncedTo800002
        lift $ P.update (syncedBlockKey pool) [DBSyncedBlockSettledBlock P.=. "nonsense"]
        lift $
          dbShouldFailWith "The block the last sync of the portfolio reached does not read: sync --full stores it again" $
            syncWith paymentStore pool
        _ <- sync cfg (toStore paymentStore) pool Full noQuestion
        settledBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (deepBlock 799902).header) 799902)

  describe "A reorganisation of the chain" $ do
    -- After a reorganisation the store still knows the block the last sync
    -- reached, at its height, out of the main chain. The balances stay as
    -- they were, and transaction 3 is listed no more.
    it "looks at every address when the block the last sync reached is at its height but out of the main chain" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        let outOfMain (Store.BlockData h _ w hd z wt t o f s) = Store.BlockData h False w hd z wt t o f s
        _ <- syncWith (leftOutStore {fakeBlocks = [outOfMain (blockAt 800002 1), blockAt 800002 9, blockAt 800003 7]}) pool
        deadSummaries pool `dbShouldBeE` [Just paid20000Id]

    it "moves a payment to its new block in a portfolio synced after another one" $
      inDatabaseE $ do
        mainPool <- account
        secondPool <- secondAccount
        _ <- syncWith twoWalletsStore mainPool
        _ <- syncWith twoWalletsStore secondPool
        _ <- syncWith secondMovedStore mainPool
        _ <- syncWith secondMovedStore secondPool
        summaries secondPool `dbShouldBeE` [(Just secondWalletPaymentId, Store.BlockRef 800003 3, 30000)]

    -- The 40000 goes to the top of the list, and the rows it left go down:
    -- 30000 + 20000 = 50000, and 50000 + 40000 = 90000
    it "puts a payment that goes back to the mempool at the top of the list, with the balances that follow" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith threePaymentsStore pool
        _ <- syncWith backInMempoolStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just paid40000Id, Just 90000),
                          (Just paid20000Id, Just 50000),
                          (Just paid30000Id, Just 30000)
                        ]
        balances pool `dbShouldBeE` (50000, 40000, 3)

    it "drops a payment and the spending of its coin when it leaves both out" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith spentPaymentStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just (fakeTxHash 8), Just 30000),
                          (Just paid20000Id, Just 50000),
                          (Just paid30000Id, Just 30000)
                        ]
        _ <- syncWith leftOutStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just (fakeTxHash 8), Nothing),
                          (Just paid20000Id, Nothing),
                          (Just paid30000Id, Just 30000)
                        ]
        balances pool `dbShouldBeE` (30000, 0, 1)

    it "gives back the coin of a spending it leaves out" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith spentPaymentStore pool
        _ <- syncWith middleLeftOutStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just (fakeTxHash 8), Nothing),
                          (Just paid20000Id, Just 50000),
                          (Just paid30000Id, Just 30000)
                        ]
        coins pool `dbShouldBeE` [OutPoint paid30000Id 0, OutPoint paid20000Id 0]
        balances pool `dbShouldBeE` (50000, 0, 2)

    -- Both sit at the same place in the chain, so they go by their ids.
    -- 30000 + 15000 = 45000.
    it "takes in the rival it puts in the place of a payment" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        _ <- syncWith rivalStore pool
        listedBalances pool
          `dbShouldBeE` [ (Just paid20000Id, Nothing),
                          (Just rivalId, Just 45000),
                          (Just paid30000Id, Just 30000)
                        ]
        balances pool `dbShouldBeE` (45000, 0, 2)

    it "follows a chain that got shorter than the block the portfolio reached" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        _ <- syncWith (leftOutStore {fakeBest = blockAt 800001 9, fakeBlocks = [blockAt 800001 9]}) pool
        deadSummaries pool `dbShouldBeE` [Just paid20000Id]
        syncedBlock pool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800001 9).header) 800001)
        getBest btc `dbShouldBeE` Just (BestBlock (headerHash (blockAt 800001 9).header) 800001 (Just 1700000000))

    it "fetches only the transactions that moved: it cannot change what a transaction holds" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        asked <- liftIO $ newIORef []
        _ <- sync cfg (notingTxRequests asked (toStore oneMovedStore)) pool Incremental noQuestion
        liftIO $ (concat <$> readIORef asked) `shouldReturn` [paid20000Id]

  describe "Telling the blocks of the other portfolios of a network that are stale" $ do
    -- The store is at the block 800003. Another portfolio reached the
    -- block 800002 with the nonce 1, whose hash is computed apart from
    -- hw, from the 80 bytes of its header.
    let outOfMain (Store.BlockData h _ w hd z wt t o f s) = Store.BlockData h False w hd z wt t o f s
        reachedByAnother = SyncedBlock (headerHash (blockAt 800002 1).header) 800002
        staleAt best blocks = fmap (.staleElsewhere) (chainSeen Incremental Nothing Nothing [reachedByAnother] best blocks)

    it "takes a block that is in the main chain of the store for one that is not stale" $
      staleAt (blockAt 800003 7) [deepBlock 799903, blockAt 800002 1, blockAt 800003 7] `shouldBe` Right []

    it "takes a block for stale when the main chain of the store has another block at its height" $
      staleAt (blockAt 800003 7) [deepBlock 799903, blockAt 800002 9, blockAt 800003 7]
        `shouldBe` Right [SyncedBlock "bae41a8b76810d8c25e298dc9dc91f9ee1a78f7862de94cc6797b8864c614422" 800002]

    it "takes a block for stale when the store still has it at its height, out of its main chain" $
      staleAt (blockAt 800003 7) [deepBlock 799903, outOfMain (blockAt 800002 1), blockAt 800002 9, blockAt 800003 7]
        `shouldBe` Right [SyncedBlock "bae41a8b76810d8c25e298dc9dc91f9ee1a78f7862de94cc6797b8864c614422" 800002]

    -- The store is at the block 800001, and has no block at the height
    -- 800002. 800001 - 100 = 799901.
    it "takes a block above the best block of the store for stale" $
      staleAt (blockAt 800001 4) [deepBlock 799901, blockAt 800001 4]
        `shouldBe` Right [SyncedBlock "bae41a8b76810d8c25e298dc9dc91f9ee1a78f7862de94cc6797b8864c614422" 800002]

    -- The store said that its best block was 800001, and has the block
    -- 800002 by the time it is asked about the heights: it went on
    -- between the two questions. The sync vouches for the chain up to its
    -- best block only.
    it "takes a block above the best block of the sync for stale, though the store has it by then" $
      staleAt (blockAt 800001 4) [deepBlock 799901, blockAt 800001 4, blockAt 800002 1]
        `shouldBe` Right [SyncedBlock "bae41a8b76810d8c25e298dc9dc91f9ee1a78f7862de94cc6797b8864c614422" 800002]

    it "tells nothing when no other portfolio of the network synced" $
      fmap (.staleElsewhere) (chainSeen Incremental Nothing Nothing [] (blockAt 800003 7) [deepBlock 799903, blockAt 800003 7]) `shouldBe` Right []

    -- The pool reached the block 800002 and keeps the block 799902. Two
    -- other portfolios reached two blocks at the height 800005, and a
    -- third the block 800002. 800003 - 100 = 799903.
    it "asks the store about the height of each block another portfolio reached, once, with the heights of its own blocks" $
      chainHeights
        (Just (SyncedBlock (fakeBlockHash 1) 800002))
        (Just (SyncedBlock (fakeBlockHash 0) 799902))
        [SyncedBlock (fakeBlockHash 5) 800005, SyncedBlock (fakeBlockHash 6) 800005, SyncedBlock (fakeBlockHash 1) 800002]
        (blockAt 800003 7 :: Store.BlockData 'Btc)
        `shouldBe` [799902, 799903, 800002, 800005]

  describe "A portfolio whose last sync reached a block that the chain replaced" $ do
    -- Portfolio 0 of each of the two test wallets synced with a store at
    -- the block 800002: wallet0 holds the 50000 of the block 800000, and
    -- wallet1 the 30000 of the block 800001. The store then replaces its
    -- block 800002 and goes on to the block 800003, and no longer lists
    -- the payment to wallet1 ('secondLeftOutStore'): on that chain the
    -- wallets hold 50000, and they held 80000 on the first.
    let staleness pool = fmap (.reachedStaleness) <$> lastReached pool
        unreachable = "The store at https://api.haskoin.com/ could not be reached: the connection failed"
        failsOnCoins store = store {storeUnspents = \_ -> throwError unreachable}
        -- What activity answers on btc for the active portfolio on 15
        -- Dec 2023, on a clock at UTC, for November and December
        activityOnBtc = lift . runExceptT $ activityAnswer cfg (Clock (fromGregorian 2023 12 15) (const (return utc))) (Just (AnyNetwork btc)) 2
        refusalOf counting =
          failureBecause SyncFirst $
            "The block that the last sync of portfolio0 of wallet1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the "
              <> counting
              <> " would count blocks that the chain may have replaced. Run hw sync first"

    it "is stale once another portfolio syncs after that, and the portfolio that synced is not" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        _ <- syncWith secondLeftOutStore mainPool
        staleness mainPool `dbShouldBeE` Just InMainChain
        staleness secondPool `dbShouldBeE` Just Stale

    it "is in the chain again once its own sync ends, and so is the block of the other portfolio" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        _ <- syncWith secondLeftOutStore mainPool
        _ <- syncWith secondLeftOutStore secondPool
        staleness mainPool `dbShouldBeE` Just InMainChain
        staleness secondPool `dbShouldBeE` Just InMainChain

    -- The store fails when the sync of wallet1 asks for the coins, and
    -- that sync is undone
    it "stays stale when its own sync is undone, since the store failed partway" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        _ <- syncWith secondLeftOutStore mainPool
        synced <- syncPools cfg (btcStores (failsOnCoins (toStore secondLeftOutStore))) [On btc secondPool] Incremental noQuestion
        liftIO $ (fst <$> syncedDown synced) `shouldBe` [AnyNetwork btc]
        staleness mainPool `dbShouldBeE` Just InMainChain
        staleness secondPool `dbShouldBeE` Just Stale

    -- The sync of wallet0 is the one that would find the block of
    -- wallet1 replaced, and it is undone
    it "is not said stale by a sync of another portfolio that is undone" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        synced <- syncPools cfg (btcStores (failsOnCoins (toStore secondLeftOutStore))) [On btc mainPool] Incremental noQuestion
        liftIO $ (fst <$> syncedDown synced) `shouldBe` [AnyNetwork btc]
        staleness mainPool `dbShouldBeE` Just InMainChain
        staleness secondPool `dbShouldBeE` Just InMainChain

    -- wallet0 is covered or has a confirmed transaction in each case, and
    -- so has wallet1
    it "refuses a statement of every wallet, and of either wallet alone, with the portfolio that was left behind and the height of its block" $
      inDatabaseE $ do
        (mainPool, _) <- bothAt800002
        _ <- syncWith secondLeftOutStore mainPool
        balancesStated EveryWallet `dbShouldBeE` Left (refusalOf "statement")
        balancesStated (OneWallet 0) `dbShouldBeE` Left (refusalOf "statement")
        balancesStated (OneWallet 1) `dbShouldBeE` Left (refusalOf "statement")

    it "refuses the figures of activity for either portfolio, with the same portfolio and height" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        _ <- syncWith secondLeftOutStore mainPool
        activityOnBtc `dbShouldBeE` Left (refusalOf "figures")
        lift $ setActivePortfolio secondPool.poolPortfolio
        activityOnBtc `dbShouldBeE` Left (refusalOf "figures")

    -- On the chain that stands, wallet0 holds its 50000 and wallet1
    -- nothing. The block 800003 is dated 14 Nov 2023 at 22:13:20 UTC, as
    -- the payment is: the figures of November stop on that day.
    it "refuses nothing once the portfolio that was left behind has synced, and the statement and the figures are those of the chain that stands" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        _ <- syncWith secondLeftOutStore mainPool
        _ <- syncWith secondLeftOutStore secondPool
        balancesStated EveryWallet `dbShouldBeE` Right [[50000], []]
        activityOnBtc
          `dbShouldBeE` Right
            ( ResponseActivity
                [ ( Place (PortfolioRef 0 0) (AnyNetwork btc),
                    Just
                      Activity
                        { months = [MonthActivity (CalendarMonth 2023 11) (Just (UpToSync, MonthFigures 1 50000 0 0 50000)), MonthActivity (CalendarMonth 2023 12) Nothing],
                          through = fromGregorian 2023 11 14,
                          unconfirmed = LeftOut 0 0,
                          balances = [BalancePoint (fromGregorian 2023 11 14) 50000]
                        }
                  )
                ]
            )

    -- The chain goes on to the block 800003 above the block 800002 that
    -- both reached, and a sync ends for wallet0 alone: wallet1 is behind,
    -- on the same chain. 50000 for wallet0 and 30000 for wallet1.
    it "is not stale, and refuses nothing, when the chain only went on above it: two portfolios at two heights of one chain make a statement" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        _ <- syncWith (twoWalletsStore {fakeBest = blockAt 800003 7, fakeBlocks = [blockAt 800002 1, blockAt 800003 7]}) mainPool
        syncedBlock mainPool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800003 7).header) 800003)
        staleness secondPool `dbShouldBeE` Just InMainChain
        balancesStated EveryWallet `dbShouldBeE` Right [[50000], [30000]]

    -- The store of the next sync is at the block 799950, 52 blocks under
    -- the block that both portfolios reached: it knows less than wallet1
    -- read, and hw does not add the two up either
    it "is stale when the store of a later sync of another portfolio has not reached its block, until its own sync with that store" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        let behind = twoWalletsStore {fakeBest = blockAt 799950 1, fakeBlocks = [blockAt 799950 1]}
        _ <- syncWith behind mainPool
        staleness secondPool `dbShouldBeE` Just Stale
        _ <- syncWith behind secondPool
        staleness mainPool `dbShouldBeE` Just InMainChain
        staleness secondPool `dbShouldBeE` Just InMainChain

    -- Portfolio 0 of the test wallet on bch reached a block of the store
    -- of bch, which the store of btc does not have
    it "is told for its own network alone: a sync on another network says nothing of it" $
      inDatabaseE $ do
        mainPool <- account
        cashPool <- (`portfolioPool` bch) <$> testPortfolio
        _ <- nextAddress cashPool
        _ <- sync cfg (toStore (cashPaymentStore {fakeBest = blockAt 800005 3, fakeBlocks = [blockAt 800005 3]})) cashPool Incremental noQuestion
        _ <- syncWith paymentStore mainPool
        staleness cashPool `dbShouldBeE` Just InMainChain

  describe "A sync during which the chain of the store changes" $ do
    -- Portfolio 0 of each of the two test wallets synced with a store at
    -- the block 800002: wallet0 holds 50000, and wallet1 30000. The store
    -- replaces its block 800002 during the next sync of wallet1. In the
    -- new one, wallet0 paid its 50000 to wallet1, less a fee of 1000:
    -- wallet0 holds nothing, and wallet1 30000 + 49000 = 79000. The two
    -- branches mixed would give 50000 + 79000 = 129000, which no chain had.
    let syncOf store pools = syncPools cfg (btcStores store) (On btc <$> pools) Incremental noQuestion
        changedRefusal =
          serverFailure (AnyNetwork btc) (Just ServerNotReady) $
            "The chain of btc changed during the sync: the store at https://api.haskoin.com/btc/ no longer has the block it had at height 800002. "
              <> "What hw read could mix two states of the chain, so hw did not keep it. Run hw sync"

    it "leaves the network out, not ready, with a sentence that says what changed, when the chain changes before the balances are read" $
      inDatabaseE $ do
        (_, secondPool) <- bothAt800002
        store <- liftIO $ changingChain whenAskedForBalances (toStore twoWalletsStore) (toStore paidAcrossStore)
        synced <- syncOf store [secondPool]
        liftIO $ (syncedPools synced, syncedDown synced) `shouldBe` ([], [(AnyNetwork btc, changedRefusal)])

    -- The block 800002 of the first branch has the nonce 1
    it "keeps the block and the balances of the sync before, and a statement does not add up the two branches" $
      inDatabaseE $ do
        (_, secondPool) <- bothAt800002
        store <- liftIO $ changingChain whenAskedForBalances (toStore twoWalletsStore) (toStore paidAcrossStore)
        _ <- syncOf store [secondPool]
        syncedBlock secondPool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800002 1).header) 800002)
        balancesStated EveryWallet `dbShouldBeE` Right [[50000], [30000]]

    -- wallet0 was never synced, so its coins are asked for. It holds the
    -- same 50000 on both branches: nothing but the block tells the change.
    it "leaves the network out when the chain changes later, before the coins are read" $
      inDatabaseE $ do
        mainPool <- account
        store <- liftIO $ changingChain whenAskedForCoins (toStore twoWalletsStore) (toStore secondLeftOutStore)
        synced <- syncOf store [mainPool]
        liftIO $ (syncedPools synced, syncedDown synced) `shouldBe` ([], [(AnyNetwork btc, changedRefusal)])

    it "works when the chain only goes on above the block it began with, which is the block the portfolio reaches" $
      inDatabaseE $ do
        (_, secondPool) <- bothAt800002
        let longer = twoWalletsStore {fakeBest = blockAt 800003 7, fakeBlocks = [blockAt 800002 1, blockAt 800003 7]}
        store <- liftIO $ changingChain whenAskedForBalances (toStore twoWalletsStore) (toStore longer)
        synced <- syncOf store [secondPool]
        liftIO $ (length (syncedPools synced), syncedDown synced) `shouldBe` (1, [])
        syncedBlock secondPool `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800002 1).header) 800002)

    it "is made good by the next sync: the statement is then that of the new branch" $
      inDatabaseE $ do
        (mainPool, secondPool) <- bothAt800002
        store <- liftIO $ changingChain whenAskedForBalances (toStore twoWalletsStore) (toStore paidAcrossStore)
        _ <- syncOf store [secondPool]
        synced <- syncOf store [mainPool, secondPool]
        liftIO $ syncedDown synced `shouldBe` []
        balancesStated EveryWallet `dbShouldBeE` Right [[], [79000]]

  -- Another wallet pays the first receiving address 30000, and the
  -- portfolio syncs. That wallet then replaces its payment with one of the
  -- same 30000 and a higher fee, while the next sync reads
  -- ('unsettledPayment', 'raisedFeePayment'). The store of these tests
  -- serves a chain held in a reference ('chainStore').
  describe "A sync during which a payment received is replaced" $ do
    let syncOn chain pool = sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
        -- A sync of the pool, the payment replaced at a question of it:
        -- 'whenAskedForTransactions' or 'whenAskedForCoins'
        syncReplacedAt moment chain pool =
          syncPools cfg (btcStores (moment (writeIORef chain (Chain 800002 [(raisedFeePayment, Nothing)])) (chainStore chain 1700000000))) [On btc pool] Incremental noQuestion
        -- The pool synced with the first payment, and its chain
        paidPool = do
          pool <- account
          chain <- liftIO $ newIORef (Chain 800002 [(unsettledPayment, Nothing)])
          _ <- syncOn chain pool
          return (pool, chain)
        -- The transactions that txs lists, the dead ones too, in the
        -- order of their ids
        listedIds pool = map (\(tid, _, _) -> tid) <$> summaries pool
        firstId = "73d619a7cd7c03ce17c9e22a6a7d2e5790a773f588c68e0f82290d8aa46e2480"
        secondId = "58465f2b9fcc370bf71736de2fd325605d717c956db3aad3d3ec893736cc0094"

    -- The listing of the address names the first payment, and the store
    -- no longer returns it
    it "leaves the network out, not ready, when the payment is replaced after the addresses were listed" $
      inDatabaseE $ do
        (pool, chain) <- paidPool
        synced <- syncReplacedAt whenAskedForTransactions chain pool
        liftIO $
          (syncedPools synced, syncedDown synced)
            `shouldBe` ( [],
                         [ ( AnyNetwork btc,
                             serverFailure (AnyNetwork btc) (Just ServerNotReady) $
                               "The unconfirmed transactions of btc changed during the sync: the store at https://api.haskoin.com/btc/ no longer has the transaction "
                                 <> "73d619a7cd7c03ce17c9e22a6a7d2e5790a773f588c68e0f82290d8aa46e2480 that it listed. "
                                 <> "What hw read could mix two states of these transactions, so hw did not keep it. Run hw sync"
                           )
                         ]
                       )

    -- The store returned the first payment, and its coin is of the second
    it "leaves the network out, not ready, when the payment is replaced after the transactions were fetched" $
      inDatabaseE $ do
        (pool, chain) <- paidPool
        synced <- syncReplacedAt whenAskedForCoins chain pool
        liftIO $
          (syncedPools synced, syncedDown synced)
            `shouldBe` ( [],
                         [ ( AnyNetwork btc,
                             serverFailure (AnyNetwork btc) (Just ServerNotReady) $
                               "The unconfirmed transactions of btc changed during the sync: the store at https://api.haskoin.com/btc/ lists the coin "
                                 <> "58465f2b9fcc370bf71736de2fd325605d717c956db3aad3d3ec893736cc0094:0, and did not list its transaction before. "
                                 <> "What hw read could mix two states of these transactions, so hw did not keep it. Run hw sync"
                           )
                         ]
                       )

    forM_ [("the addresses were listed", whenAskedForTransactions), ("the transactions were fetched", whenAskedForCoins)] $ \(name, moment) -> do
      it ("keeps the history and the coin of the sync before, when the payment is replaced after " <> name) $
        inDatabaseE $ do
          (pool, chain) <- paidPool
          _ <- syncReplacedAt moment chain pool
          listedIds pool `dbShouldBeE` [Just firstId]
          deadSummaries pool `dbShouldBeE` []
          coins pool `dbShouldBeE` [OutPoint firstId 0]

      it ("has the second payment alive after the next sync, and the first one dead, when the payment is replaced after " <> name) $
        inDatabaseE $ do
          (pool, chain) <- paidPool
          _ <- syncReplacedAt moment chain pool
          _ <- syncOn chain pool
          listedIds pool `dbShouldBeE` [Just secondId, Just firstId]
          deadSummaries pool `dbShouldBeE` [Just firstId]
          coins pool `dbShouldBeE` [OutPoint secondId 0]

    -- The portfolio of the second test wallet was never synced. The
    -- store lists its payment of the block 800001, then replaces its
    -- block 800002 and no longer has the payment ('secondLeftOutStore').
    it "says that the chain changed when a transaction is gone because it did" $
      inDatabaseE $ do
        secondPool <- secondAccount
        store <- liftIO $ changingChain whenAskedForTransactions (toStore twoWalletsStore) (toStore secondLeftOutStore)
        synced <- syncPools cfg (btcStores store) [On btc secondPool] Incremental noQuestion
        liftIO $
          (syncedPools synced, syncedDown synced)
            `shouldBe` ( [],
                         [ ( AnyNetwork btc,
                             serverFailure (AnyNetwork btc) (Just ServerNotReady) $
                               "The chain of btc changed during the sync: the store at https://api.haskoin.com/btc/ no longer has the block it had at height 800002. "
                                 <> "What hw read could mix two states of the chain, so hw did not keep it. Run hw sync"
                           )
                         ]
                       )

  -- Another wallet pays the first receiving address 30000, and the
  -- portfolio syncs. That wallet then raises the fee of its payment during
  -- the next sync, and the portfolio pays for it: the new payment is one of
  -- 29000. It comes after the balances were read, and before the
  -- transactions of the address are listed. There is one transaction and
  -- one coin at the address all along.
  describe "A sync during which a payment received is replaced by one of another amount" $ do
    let syncOn chain pool = sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
        lessPaid = fundingTx 9 [(externalAddr 0, 29000), (otherAddr 0, 69000)]
        replacedMeanwhile = do
          pool <- account
          chain <- liftIO $ newIORef (Chain 800002 [(unsettledPayment, Nothing)])
          _ <- syncOn chain pool
          synced <- syncPools cfg (btcStores (whenAskedForListings (writeIORef chain (Chain 800002 [(lessPaid, Nothing)])) (chainStore chain 1700000000))) [On btc pool] Incremental noQuestion
          return (pool, chain, synced)
        -- The amount of each transaction alive, and what the first address
        -- received
        received pool = do
          amounts <- alive pool
          accId <- bip44Id pool
          rows <- lift $ P.selectList [DBAddressAccount P.==. accId, DBAddressInternal P.==. False, DBAddressIndex P.==. 0] []
          return (amounts, [dBAddressBalanceReceived row | P.Entity _ row <- rows])

    it "leaves the network out, not ready, and names the address" $
      inDatabaseE $ do
        (_, _, synced) <- replacedMeanwhile
        liftIO $
          (syncedPools synced, syncedDown synced)
            `shouldBe` ( [],
                         [ ( AnyNetwork btc,
                             serverFailure (AnyNetwork btc) (Just ServerNotReady) $
                               "The unconfirmed transactions of btc changed during the sync: the store at https://api.haskoin.com/btc/ no longer gives the address "
                                 <> "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj the balance that it gave before. "
                                 <> "What hw read could mix two states of these transactions, so hw did not keep it. Run hw sync"
                           )
                         ]
                       )

    it "keeps the first payment, and the address received its amount" $
      inDatabaseE $ do
        (pool, _, _) <- replacedMeanwhile
        received pool `dbShouldBeE` ([30000], [30000])

    it "has the second payment after the next sync, and the address received its amount" $
      inDatabaseE $ do
        (pool, chain, _) <- replacedMeanwhile
        _ <- syncOn chain pool
        received pool `dbShouldBeE` ([29000], [29000])

  -- The portfolio paid 40000 from its coin of 50000 at the first receiving
  -- address, with 1000 of fee and 9000 of change, and synced. The node of
  -- the store drops the payment while the next sync reads. The coin of
  -- 50000 is then unspent again, and the change is gone: one coin before
  -- and one after.
  describe "A sync during which the network drops the unconfirmed payment of the portfolio" $ do
    let syncOn chain pool = sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
        droppedAt moment = do
          pool <- account
          _ <- changeAddress cfg pool Bip44
          chain <- liftIO $ newIORef (Chain 800002 [(realPaymentTx, Just 800000), (changeSpendTx, Nothing)])
          _ <- syncOn chain pool
          synced <- syncPools cfg (btcStores (moment (writeIORef chain realPaymentChain) (chainStore chain 1700000000))) [On btc pool] Incremental noQuestion
          return (pool, chain, synced)

    forM_ [("the balances were read", whenAskedForListings), ("the transactions were fetched", whenAskedForCoins)] $ \(name, moment) -> do
      it ("leaves the network out, not ready, when the payment goes after " <> name) $
        inDatabaseE $ do
          (_, _, synced) <- droppedAt moment
          liftIO $ (length (syncedPools synced), [(net, failureKind failure) | (net, failure) <- syncedDown synced]) `shouldBe` (0, [(AnyNetwork btc, OfServer ServerNotReady (AnyNetwork btc))])

      -- 9000 of change, and not the 50000 that the payment spends
      it ("keeps the payment with its change alone, when the payment goes after " <> name) $
        inDatabaseE $ do
          (pool, _, _) <- droppedAt moment
          summaries pool `dbShouldBeE` [(Just (txHash changeSpendTx), Store.MemRef 1700000000, -41000), (Just realPaymentId, Store.BlockRef 800000 0, 50000)]
          coins pool `dbShouldBeE` [OutPoint (txHash changeSpendTx) 1]
          balances pool `dbShouldBeE` (0, 9000, 1)

      -- The coin of 50000 is back, and the pending payment holds it
      it ("has the payment pending again, as sent, after the next sync, when the payment goes after " <> name) $
        inDatabaseE $ do
          (pool, chain, _) <- droppedAt moment
          _ <- syncOn chain pool
          ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
            `dbShouldBeE` [Just (nosigHash changeSpendTx, True, True, False)]
          balances pool `dbShouldBeE` (50000, 0, 1)

    -- The first address has two coins of 50000. The payment spends the
    -- first one whole, and another copy of the wallet replaces it with one
    -- that spends the second. The address has three transactions and one
    -- coin of 50000 before and after.
    it "leaves the network out when the payment is replaced by one of another coin of the same amount, and names the coin that it spent" $
      inDatabaseE $ do
        pool <- account
        let secondCoin = fundingTx 2 [(externalAddr 0, 50000)]
            chainWith spend = Chain 800002 [(realPaymentTx, Just 800000), (secondCoin, Just 800001), (spend, Nothing)]
            first = coinSpendTx 49000
        chain <- liftIO $ newIORef (chainWith first)
        _ <- syncOn chain pool
        synced <- syncPools cfg (btcStores (whenAskedForCoins (writeIORef chain (chainWith (spendingTx [(txHash secondCoin, 0)] [(otherAddr 0, 48000)]))) (chainStore chain 1700000000))) [On btc pool] Incremental noQuestion
        liftIO $
          (syncedPools synced, syncedDown synced)
            `shouldBe` ( [],
                         [ ( AnyNetwork btc,
                             serverFailure (AnyNetwork btc) (Just ServerNotReady) $
                               "The unconfirmed transactions of btc changed during the sync: the store at https://api.haskoin.com/btc/ lists the coin "
                                 <> "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e:0, which the transaction "
                                 <> "99d17f0d7d9f0ffacb5befd61ff9c733885849017e8035eff2e0ddea61923a59 that it gave before spends. "
                                 <> "What hw read could mix two states of these transactions, so hw did not keep it. Run hw sync"
                           )
                         ]
                       )
        coins pool `dbShouldBeE` [OutPoint (txHash secondCoin) 0]

  -- Two copies of the wallet hold 50000 at the first receiving address and
  -- 30000 at the second. The other copy pays 48080 with the first coin, for
  -- a fee of 1920, and this copy syncs. The other copy then raises the fee
  -- to 7480 during the next sync of this one: the payment takes the coin of
  -- 30000 too, and gives 50000 + 30000 - 48080 - 7480 = 24440 of change. It
  -- comes after the balances were read, so the second address looked
  -- unchanged, and this copy has not given out the change address yet.
  describe "A sync during which another copy of the wallet raises the fee of a payment with the coin of a second address" $ do
    let syncOn chain pool = sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
        bothCoins = fundingTx 7 [(externalAddr 0, 50000), (externalAddr 1, 30000)]
        firstPaid = spendingTx [(txHash bothCoins, 0)] [(otherAddr 0, 48080)]
        raised = spendingTx [(txHash bothCoins, 0), (txHash bothCoins, 1)] [(otherAddr 0, 48080), (internalAddr 0, 24440)]
        chainWith spend = Chain 800002 [(bothCoins, Just 800000), (spend, Nothing)]
        raisedMeanwhile = do
          pool <- account
          chain <- liftIO $ newIORef (chainWith firstPaid)
          _ <- syncOn chain pool
          synced <- syncPools cfg (btcStores (whenAskedForListings (writeIORef chain (chainWith raised)) (chainStore chain 1700000000))) [On btc pool] Incremental noQuestion
          return (pool, chain, synced)

    it "leaves the network out, not ready, and names the second address" $
      inDatabaseE $ do
        (_, _, synced) <- raisedMeanwhile
        liftIO $
          (syncedPools synced, syncedDown synced)
            `shouldBe` ( [],
                         [ ( AnyNetwork btc,
                             serverFailure (AnyNetwork btc) (Just ServerNotReady) $
                               "The unconfirmed transactions of btc changed during the sync: the store at https://api.haskoin.com/btc/ no longer gives the address "
                                 <> "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg the balance that it gave before. "
                                 <> "What hw read could mix two states of these transactions, so hw did not keep it. Run hw sync"
                           )
                         ]
                       )

    it "keeps the first payment, and the coin of 30000 that it does not spend" $
      inDatabaseE $ do
        (pool, _, _) <- raisedMeanwhile
        alive pool `dbShouldBeE` [-50000, 80000]
        coins pool `dbShouldBeE` [OutPoint (txHash bothCoins) 1]
        balances pool `dbShouldBeE` (30000, 0, 1)

    -- 48080 + 7480 = 55560 less
    it "has the raised payment after the next sync, and its change of 24440 as the one coin" $
      inDatabaseE $ do
        (pool, chain, _) <- raisedMeanwhile
        _ <- syncOn chain pool
        alive pool `dbShouldBeE` [-55560, 80000]
        coins pool `dbShouldBeE` [OutPoint (txHash raised) 1]
        balances pool `dbShouldBeE` (0, 24440, 1)

  -- The transaction paid 50000 to the first receiving address and 30000 to
  -- the second. The portfolio has the balance of the second one, and not
  -- the transaction. The store says the same of the second address each
  -- time it is asked: nothing changed, and another sync would meet the same.
  it "reads a transaction that the store counted all along at an address whose balance the portfolio has already" $
    inDatabaseE $ do
      pool <- account
      chain <- liftIO $ newIORef (Chain 800002 [(fundingTx 7 [(externalAddr 0, 50000), (externalAddr 1, 30000)], Just 800000)])
      _ <- sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
      accId <- bip44Id pool
      lift $ P.deleteWhere ([] :: [P.Filter DBTxInfo])
      lift $ P.updateWhere [DBAddressAccount P.==. accId, DBAddressIndex P.==. 0] [DBAddressBalanceTxs P.=. 0]
      _ <- sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
      alive pool `dbShouldBeE` [80000]

  -- Another copy of the wallet pays 40000 from the coin of 50000, with
  -- 1000 of fee and 9000 of change at the first change address, which this
  -- copy has not given out. The payment comes once this copy has scanned
  -- for used addresses, and before it reads the balances of its own.
  describe "A sync during which another copy of the wallet makes a payment, after the scan for used addresses" $ do
    let syncOn chain pool = sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
        -- The scan asks one question for each of the two chains of the
        -- bip44 and of the bip84 account, and the balances come fifth
        paidMeanwhile = do
          pool <- account
          chain <- liftIO $ newIORef realPaymentChain
          _ <- syncOn chain pool
          asked <- liftIO $ newIORef (0 :: Int)
          let payAtFifth = do
                modifyIORef asked (+ 1)
                questions <- readIORef asked
                when (questions == 5) $ writeIORef chain (Chain 800002 [(realPaymentTx, Just 800000), (changeSpendTx, Nothing)])
          synced <- syncPools cfg (btcStores (whenAskedForBalances payAtFifth (chainStore chain 1700000000))) [On btc pool] Incremental noQuestion
          return (pool, chain, synced)

    it "leaves the network out, not ready, and names the change address" $
      inDatabaseE $ do
        (_, _, synced) <- paidMeanwhile
        liftIO $
          (syncedPools synced, syncedDown synced)
            `shouldBe` ( [],
                         [ ( AnyNetwork btc,
                             serverFailure (AnyNetwork btc) (Just ServerNotReady) $
                               "The unconfirmed transactions of btc changed during the sync: the store at https://api.haskoin.com/btc/ no longer gives the address "
                                 <> "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn the balance that it gave before. "
                                 <> "What hw read could mix two states of these transactions, so hw did not keep it. Run hw sync"
                           )
                         ]
                       )

    -- 50000 - 40000 - 1000 = 9000
    it "has the payment after the next sync, with its change of 9000" $
      inDatabaseE $ do
        (pool, chain, _) <- paidMeanwhile
        _ <- syncOn chain pool
        alive pool `dbShouldBeE` [-41000, 50000]
        balances pool `dbShouldBeE` (0, 9000, 1)

  -- The wallet is synced as far as the block 800002, and the block 800003
  -- comes during a sync, which began with 800002 as the best block. The
  -- store of these tests serves a chain held in a reference
  -- ('chainStore'), whose blocks are named by their heights: a later
  -- chain without the payment of 800003 is one that replaced that block
  -- and still has 800002.
  describe "A payment in a block that comes while a sync reads" $ do
    let syncOn chain pool = sync cfg (chainStore chain 1700000000) pool Incremental noQuestion
        -- The store of a chain that becomes the one given at a question:
        -- 'whenAskedForBalances' or 'whenAskedForCoins'
        turning moment later chain = moment (writeIORef chain later) (chainStore chain 1700000000)
        syncMeanwhile later chain pool = sync cfg (turning whenAskedForBalances later chain) pool Incremental noQuestion
        received = fundingTx 2 [(externalAddr 0, 30000)]
        withoutPayment = Chain 800002 []
        withPayment = Chain 800003 [(received, Just 800003)]
        -- The pool, synced while the block of the payment came, and the
        -- chain, which has it from then on
        receivedMeanwhile = do
          pool <- account
          chain <- liftIO $ newIORef withoutPayment
          _ <- syncOn chain pool
          res <- syncMeanwhile withPayment chain pool
          return (pool, chain, res)
        -- The same for a payment of the pool from its coin of 50000,
        -- which leaves the pool the amounts given
        spentMeanwhile spend = do
          pool <- account
          _ <- changeAddress cfg pool Bip44
          chain <- liftIO $ newIORef realPaymentChain
          _ <- syncOn chain pool
          _ <- syncMeanwhile (Chain 800003 [(realPaymentTx, Just 800000), (spend, Just 800003)]) chain pool
          return (pool, chain)
        -- The blocks of the coins of the pool
        coinBlocks pool = do
          accIds <- accountIds pool
          map jsonCoinBlock <$> coinsAfter pool accIds AllCoins Nothing Nothing

    it "is unconfirmed after that sync, which reached the block it began with" $
      inDatabaseE $ do
        (pool, _, _) <- receivedMeanwhile
        summaries pool `dbShouldBeE` [(Just paid30000Id, Store.MemRef 1700000000, 30000)]
        (fmap (.syncedHeight) <$> syncedBlock pool) `dbShouldBeE` Just 800002

    it "leaves an unconfirmed coin and an unconfirmed balance, of the address and of the portfolio" $
      inDatabaseE $ do
        (pool, _, _) <- receivedMeanwhile
        coinBlocks pool `dbShouldBeE` [Store.MemRef 1700000000]
        accId <- bip44Id pool
        addressBalances accId `dbShouldBeE` [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 0, 30000, 1)]
        balances pool `dbShouldBeE` (0, 30000, 1)

    -- Its sender could still replace it, if its block went
    it "cannot be spent yet, and the answer of the sync counts it as unconfirmed" $
      inDatabaseE $ do
        (_, _, res) <- receivedMeanwhile
        liftIO $ (syncResConfirmed res, syncResUnconfirmed res, syncResSpendable res) `shouldBe` (0, 30000, 0)

    it "is confirmed by the next sync, with its coin and its balance" $
      inDatabaseE $ do
        (pool, chain, _) <- receivedMeanwhile
        _ <- syncOn chain pool
        summaries pool `dbShouldBeE` [(Just paid30000Id, Store.BlockRef 800003 0, 30000)]
        coinBlocks pool `dbShouldBeE` [Store.BlockRef 800003 0]
        balances pool `dbShouldBeE` (30000, 0, 1)

    -- The payment spends the whole coin of 50000 and leaves no change:
    -- the balance is zero, with two transactions, after both syncs
    it "is confirmed by the next sync when the balance of its address does not change" $
      inDatabaseE $ do
        let spend = coinSpendTx 49000
            standing pool = lookup (Just (txHash spend)) . map (\(tid, block, _) -> (tid, block)) <$> summaries pool
        (pool, chain) <- spentMeanwhile spend
        accId <- bip44Id pool
        standing pool `dbShouldBeE` Just (Store.MemRef 1700000000)
        addressBalances accId `dbShouldBeE` [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 0, 0, 0)]
        _ <- syncOn chain pool
        standing pool `dbShouldBeE` Just (Store.BlockRef 800003 0)
        addressBalances accId `dbShouldBeE` [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 0, 0, 0)]

    it "is dead after the next sync when the chain replaced its block without it, and its coin and its balance are gone" $
      inDatabaseE $ do
        (pool, chain, _) <- receivedMeanwhile
        liftIO $ writeIORef chain (Chain 800004 [])
        _ <- syncOn chain pool
        deadSummaries pool `dbShouldBeE` [Just paid30000Id]
        coins pool `dbShouldBeE` []
        balances pool `dbShouldBeE` (0, 0, 0)

    -- The payment is one of 40000, with 9000 of change and a fee of 1000.
    -- The coin of 50000 is back, and the payment holds it.
    it "is pending again, as sent, after the next sync when the wallet made it and the chain replaced its block without it" $
      inDatabaseE $ do
        (pool, chain) <- spentMeanwhile changeSpendTx
        balances pool `dbShouldBeE` (0, 9000, 1)
        liftIO $ writeIORef chain (realPaymentChain {chainHeight = 800004})
        _ <- syncOn chain pool
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just (nosigHash changeSpendTx, True, True, False)]
        summaries pool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 0, 50000)]
        balances pool `dbShouldBeE` (50000, 0, 1)

    it "does not fail the sync" $
      inDatabaseE $ do
        pool <- account
        chain <- liftIO $ newIORef withoutPayment
        synced <- syncPools cfg (btcStores (turning whenAskedForBalances withPayment chain)) [On btc pool] Incremental noQuestion
        liftIO $ (length (syncedPools synced), syncedDown synced) `shouldBe` (1, [])

    -- The sync read the balance and the history while the payment was in
    -- the mempool, and the block comes before it reads the coins
    it "is unconfirmed, and so are its coin and its balance, when its block comes after the balances were read" $
      inDatabaseE $ do
        pool <- account
        chain <- liftIO $ newIORef (Chain 800002 [(received, Nothing)])
        _ <- sync cfg (turning whenAskedForCoins withPayment chain) pool Incremental noQuestion
        summaries pool `dbShouldBeE` [(Just paid30000Id, Store.MemRef 1700000000, 30000)]
        coinBlocks pool `dbShouldBeE` [Store.MemRef 1700000000]
        balances pool `dbShouldBeE` (0, 30000, 1)

    forM_ [("a full sync", Full), ("a sync that follows a new chain", NewChain)] $ \(name, mode) ->
      it ("is unconfirmed after " <> name <> " too") $
        inDatabaseE $ do
          pool <- account
          chain <- liftIO $ newIORef withoutPayment
          _ <- sync cfg (turning whenAskedForBalances withPayment chain) pool mode noQuestion
          summaries pool `dbShouldBeE` [(Just paid30000Id, Store.MemRef 1700000000, 30000)]
          balances pool `dbShouldBeE` (0, 30000, 1)

    -- The pending payment was made to replace another payment of the
    -- wallet, which the store then has in the block that came: nothing
    -- can replace it any more
    it "puts the pending payment that was to replace it in conflict, in that same sync" $
      inDatabaseE $ do
        pool <- account
        _ <- changeAddress cfg pool Bip44
        let stuck = txSignDataTx signedSpend
            chainWith height block = Chain height [(realPaymentTx, Just 800000), (stuck, block)]
        chain <- liftIO $ newIORef (chainWith 800002 Nothing)
        _ <- syncOn chain pool
        let replacement = TxSignData changeSpendTx [realPaymentTx] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath (Deriv :/ idx 1 :/ idx 0)] Nothing Nothing [txHash stuck] noLabel
        _ <- importPendingTx pool replacement
        _ <- syncMeanwhile (chainWith 800003 (Just 800003)) chain pool
        ((pendingFlags <$>) <$> pendingTxsAfter pool Nothing Nothing)
          `dbShouldBeE` [Just (nosigHash changeSpendTx, True, False, True)]

    -- wallet0 holds 50000. It pays 40000 of them to wallet1 in the block
    -- 800003, with 9000 of change and a fee of 1000, after its own sync
    -- and during the one of wallet1.
    describe "from one portfolio to another" $ do
      let transfer = spendingTx [(realPaymentId, 0)] [(externalAddr2, 40000), (internalAddr 0, 9000)]
          withTransfer = Chain 800003 [(realPaymentTx, Just 800000), (transfer, Just 800003)]
          paidAcross = do
            mainPool <- account
            _ <- changeAddress cfg mainPool Bip44
            secondPool <- secondAccount
            chain <- liftIO $ newIORef realPaymentChain
            _ <- syncOn chain mainPool
            _ <- syncMeanwhile withTransfer chain secondPool
            return (mainPool, secondPool, chain)

      it "is not counted twice: the payer still has its 50000, and the 40000 of the payee are unconfirmed" $
        inDatabaseE $ do
          (mainPool, secondPool, _) <- paidAcross
          balances mainPool `dbShouldBeE` (50000, 0, 1)
          balances secondPool `dbShouldBeE` (0, 40000, 1)

      -- The statement also says what the unconfirmed transactions would
      -- change: 1000 less, the fee. With the side of the payee alone, it
      -- would say 40000 more.
      it "holds a statement of now back until the payer has read it" $
        inDatabaseE $ do
          _ <- paidAcross
          balancesStated EveryWallet `dbShouldBeE` Left (failureBecause SyncFirst "The transaction f763201b on btc has an address of portfolio0 of wallet0, which the last sync of portfolio0 of wallet0 did not count as its own: the statement would count it as an address of somebody else. Run hw sync first")

      it "is not counted after the next sync of both when the chain replaced its block without it" $
        inDatabaseE $ do
          (mainPool, secondPool, chain) <- paidAcross
          liftIO $ writeIORef chain (realPaymentChain {chainHeight = 800004})
          _ <- syncOn chain mainPool
          _ <- syncOn chain secondPool
          balancesStated EveryWallet `dbShouldBeE` Right [[50000], []]

      it "is counted once after the next sync of both on the same chain: 9000 for the payer and 40000 for the payee" $
        inDatabaseE $ do
          (mainPool, secondPool, chain) <- paidAcross
          _ <- syncOn chain mainPool
          _ <- syncOn chain secondPool
          balancesStated EveryWallet `dbShouldBeE` Right [[9000], [40000]]

  -- Two stores behind one address: the first is at the block 800002 when
  -- the wallet syncs. The next sync takes its best block, 800001, from
  -- the second, and everything else from the first, on the same chain.
  describe "A sync whose best block is below the block of the last sync, on the same chain" $
    it "keeps no payment as confirmed above the block it reached: the 20000 of the block 800002 are unconfirmed" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith twoPaymentsStore pool
        _ <- syncWith (twoPaymentsStore {fakeBest = blockAt 800001 4, fakeBlocks = [blockAt 800001 4, blockAt 800002 1]}) pool
        (fmap (.syncedHeight) <$> syncedBlock pool) `dbShouldBeE` Just 800001
        summaries pool
          `dbShouldBeE` [ (Just paid30000Id, Store.BlockRef 800001 1, 30000),
                          (Just paid20000Id, Store.MemRef 1700000000, 20000)
                        ]
        balances pool `dbShouldBeE` (30000, 20000, 2)

  describe "A full sync, over a database gone wrong" $ do
    let -- The pool with the two payments, and the store that has them
        syncedAccount = do
          pool <- account
          _ <- syncWith twoPaymentsStore pool
          return pool
        fullSync pool = sync cfg (toStore twoPaymentsStore) pool Full noQuestion
        -- The row of the coin of a payment in an account
        coinKey accId tid = DBCoinKey accId (outpointBytes (OutPoint tid 0))
        rightSummaries =
          [ (Just paid30000Id, Store.BlockRef 800001 1, 30000),
            (Just paid20000Id, Store.BlockRef 800002 1, 20000)
          ]
        rightBalances = [(Just paid20000Id, Just 50000), (Just paid30000Id, Just 30000)]

    it "fetches every transaction the store lists, though no block moved" $
      inDatabaseE $ do
        pool <- syncedAccount
        asked <- liftIO $ newIORef []
        _ <- sync cfg (notingTxRequests asked (toStore twoPaymentsStore)) pool Full noQuestion
        liftIO $ (sort . concat <$> readIORef asked) `shouldReturn` [paid30000Id, paid20000Id]

    it "reports no update over a database that was right" $
      inDatabaseE $ do
        pool <- syncedAccount
        res <- fullSync pool
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (0, 0)

    -- The spending stands after the payment it spends, not at its own
    -- position in the block: writing it again must not count as a change
    it "reports no update over a database that was right, though a block puts a spending before its payment" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith spentBeforePaidStore pool
        res <- sync cfg (toStore spentBeforePaidStore) pool Full noQuestion
        liftIO $ (syncResTxUpdates res, syncResCoinUpdates res) `shouldBe` (0, 0)
        listedBalances pool
          `dbShouldBeE` [ (Just (fakeTxHash 8), Just 30000),
                          (Just paid20000Id, Just 50000),
                          (Just paid30000Id, Just 30000)
                        ]

    it "writes the amount of a summary again, which --after adds up" $
      inDatabaseE $ do
        pool <- syncedAccount
        lift $ P.update (txInfoKey pool paid20000Id) [DBTxInfoAmount P.=. 1]
        _ <- fullSync pool
        (fmap dBTxInfoAmount <$> lift (P.get (txInfoKey pool paid20000Id))) `dbShouldBeE` Just 20000

    it "writes again a summary that reads but says the wrong thing" $
      inDatabaseE $ do
        pool <- syncedAccount
        _ <- lift $ repsertSummary pool paid20000Id (Store.BlockRef 800002 1) fixtureTime paymentSummary Nothing
        _ <- fullSync pool
        summaries pool `dbShouldBeE` rightSummaries

    it "writes again a summary that does not read" $
      inDatabaseE $ do
        pool <- syncedAccount
        lift $ P.update (txInfoKey pool paid20000Id) [DBTxInfoBlob P.=. "nonsense"]
        _ <- fullSync pool
        summaries pool `dbShouldBeE` rightSummaries

    it "writes again a block reference that does not read, which would stop any other sync" $
      inDatabaseE $ do
        pool <- syncedAccount
        lift $ P.update (txInfoKey pool paid20000Id) [DBTxInfoBlockRef P.=. "nonsense"]
        _ <- fullSync pool
        summaries pool `dbShouldBeE` rightSummaries

    it "brings back a summary that went missing, and the balances below it are right again" $
      inDatabaseE $ do
        pool <- syncedAccount
        lift $ P.delete (txInfoKey pool paid20000Id)
        -- With the 20000 gone from the list, the older row takes all that
        -- the portfolio holds: 20000 too much
        listedBalances pool `dbShouldBeE` [(Just paid30000Id, Just 50000)]
        _ <- fullSync pool
        listedBalances pool `dbShouldBeE` rightBalances

    it "brings back to life a transaction the store lists" $
      inDatabaseE $ do
        pool <- syncedAccount
        lift $ markTxInfoDead pool 800002 paid20000Id
        _ <- fullSync pool
        listedBalances pool `dbShouldBeE` rightBalances

    it "marks dead a transaction no address lists, and keeps it for the history" $
      inDatabaseE $ do
        pool <- syncedAccount
        _ <- lift $ repsertSummary pool (fakeTxHash 9) (Store.BlockRef 800001 5) fixtureTime paymentSummary Nothing
        _ <- fullSync pool
        -- It keeps the place of its block: position 5 of block 800001,
        -- above the payment at position 1
        listedBalances pool
          `dbShouldBeE` [ (Just paid20000Id, Just 50000),
                          (Just (fakeTxHash 9), Nothing),
                          (Just paid30000Id, Just 30000)
                        ]

    -- txs refuses a row that does not read, and nothing can write this one
    it "deletes a dead summary that does not read, which would stop txs for good" $
      inDatabaseE $ do
        pool <- syncedAccount
        _ <- lift $ repsertSummary pool (fakeTxHash 9) (Store.BlockRef 800001 5) fixtureTime paymentSummary Nothing
        lift $ markTxInfoDead pool 800002 (fakeTxHash 9)
        lift $ P.update (txInfoKey pool (fakeTxHash 9)) [DBTxInfoBlob P.=. "nonsense"]
        _ <- fullSync pool
        listedBalances pool `dbShouldBeE` rightBalances

    it "deletes a live summary that does not read and that no address lists" $
      inDatabaseE $ do
        pool <- syncedAccount
        _ <- lift $ repsertSummary pool (fakeTxHash 9) (Store.BlockRef 800001 5) fixtureTime paymentSummary Nothing
        lift $ P.update (txInfoKey pool (fakeTxHash 9)) [DBTxInfoBlockRef P.=. "nonsense"]
        _ <- fullSync pool
        listedBalances pool `dbShouldBeE` rightBalances

    it "writes the balances of the addresses and of the account again" $
      inDatabaseE $ do
        pool <- syncedAccount
        accId <- bip44Id pool
        lift $ P.update accId [DBAccountBalanceConfirmed P.=. 7, DBAccountBalanceUnconfirmed P.=. 8, DBAccountBalanceCoins P.=. 9]
        lift $ P.updateWhere [DBAddressAccount P.==. accId] [DBAddressBalanceConfirmed P.=. 7]
        _ <- fullSync pool
        balances pool `dbShouldBeE` (50000, 0, 2)

    it "brings back a coin that went missing" $
      inDatabaseE $ do
        pool <- syncedAccount
        accId <- bip44Id pool
        lift $ P.delete (coinKey accId paid20000Id)
        _ <- fullSync pool
        coins pool `dbShouldBeE` [OutPoint paid30000Id 0, OutPoint paid20000Id 0]

    it "deletes a coin the store does not list" $
      inDatabaseE $ do
        pool <- syncedAccount
        accId <- bip44Id pool
        lift $ P.insert_ $ DBCoin accId (outpointBytes (OutPoint (fakeTxHash 9) 0)) "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj" 1000 (encodeSerial (Store.BlockRef 800000 1)) seenTime False False fixtureTime
        _ <- fullSync pool
        coins pool `dbShouldBeE` [OutPoint paid30000Id 0, OutPoint paid20000Id 0]

    it "writes the value of a coin again" $
      inDatabaseE $ do
        pool <- syncedAccount
        accId <- bip44Id pool
        lift $ P.update (coinKey accId paid20000Id) [DBCoinValue P.=. 1]
        _ <- fullSync pool
        (fmap dBCoinValue <$> lift (P.get (coinKey accId paid20000Id))) `dbShouldBeE` Just 20000

    it "writes the block of a coin again" $
      inDatabaseE $ do
        pool <- syncedAccount
        accId <- bip44Id pool
        lift $ P.update (coinKey accId paid20000Id) [DBCoinBlockRef P.=. "nonsense"]
        _ <- fullSync pool
        coins pool `dbShouldBeE` [OutPoint paid30000Id 0, OutPoint paid20000Id 0]

    -- Whichever address comes first, its coin is stored under the other
    it "gives each coin its address again when two coins stand under each other's address" $
      inDatabaseE $ do
        pool <- account
        accId <- bip44Id pool
        _ <- nextAddress pool
        _ <- syncWith oldPaymentStore pool
        lift $ P.update (coinKey accId paid20000Id) [DBCoinAddress P.=. "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg"]
        lift $ P.update (coinKey accId oldPaymentId) [DBCoinAddress P.=. "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]
        _ <- sync cfg (toStore oldPaymentStore) pool Full noQuestion
        (fmap dBCoinAddress <$> lift (P.get (coinKey accId paid20000Id))) `dbShouldBeE` Just "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"
        (fmap dBCoinAddress <$> lift (P.get (coinKey accId oldPaymentId))) `dbShouldBeE` Just "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg"

    it "takes back a coin stored under another account" $
      inDatabaseE $ do
        pool <- syncedAccount
        accId <- bip44Id pool
        (otherId, _) <- testNewAcc2
        lift $ P.update (coinKey accId paid20000Id) [DBCoinAccount P.=. otherId]
        _ <- fullSync pool
        coins pool `dbShouldBeE` [OutPoint paid30000Id 0, OutPoint paid20000Id 0]

    it "fetches again a raw transaction that does not read" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        lift $ P.update (DBRawTxKey (hashBytes realPaymentId)) [DBRawTxBlob P.=. "nonsense"]
        _ <- sync cfg (toStore paymentStore) pool Full noQuestion
        lookupRawTx realPaymentId `dbShouldBeE` Just realPaymentTx

    it "fetches again a raw transaction that reads but holds another transaction" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith paymentStore pool
        lift $ P.update (DBRawTxKey (hashBytes realPaymentId)) [DBRawTxBlob P.=. encodeSerial (spendingTx [(fakeTxHash 5, 0)] [(otherAddr 0, 1000)])]
        _ <- sync cfg (toStore paymentStore) pool Full noQuestion
        lookupRawTx realPaymentId `dbShouldBeE` Just realPaymentTx

    it "keeps the labels and the coins the user locked: the store cannot tell them" $
      inDatabaseE $ do
        pool <- syncedAccount
        accId <- bip44Id pool
        lift $ setTxLabel pool paid20000Id "Rent"
        _ <- lockCoin =<< walletCoin cfg (AtActive Nothing) Nothing (OutPoint paid20000Id 0)
        lift $ P.update (coinKey accId paid20000Id) [DBCoinValue P.=. 1]
        _ <- fullSync pool
        lift (txLabel pool paid20000Id) `dbShouldBeE` "Rent"
        (fmap dBCoinLockedByUser <$> lift (P.get (coinKey accId paid20000Id))) `dbShouldBeE` Just True

  describe "A full sync of a pool with a bip44 and a bip84 account" $ do
    -- The first receiving address of the bip44 account was paid 50000,
    -- and that of the bip84 account 30000. A first sync stores it all.
    let syncedBoth = do
          pool <- account
          _ <- syncWith bothAccountsStore pool
          return pool
        fullSync pool = sync cfg (toStore bothAccountsStore) pool Full noQuestion
        -- What the server can tell again, gone from the database
        wipe pool = do
          accIds <- accountIds pool
          lift $ do
            P.deleteWhere [DBTxInfoPortfolio P.==. pool.poolPortfolio, DBTxInfoNetwork P.==. poolNetworkName pool]
            P.deleteWhere [DBCoinAccount P.<-. accIds]
            P.updateWhere
              [DBAddressAccount P.<-. accIds]
              [DBAddressBalanceConfirmed P.=. 0, DBAddressBalanceUnconfirmed P.=. 0, DBAddressBalanceCoins P.=. 0, DBAddressBalanceTxs P.=. 0, DBAddressBalanceReceived P.=. 0]
            P.updateWhere [DBAccountId P.<-. accIds] [DBAccountBalanceConfirmed P.=. 0, DBAccountBalanceUnconfirmed P.=. 0, DBAccountBalanceCoins P.=. 0]
        bothSummaries =
          [ (Just segwitPaymentId, Store.BlockRef 800001 1, 30000),
            (Just realPaymentId, Store.BlockRef 800000 1, 50000)
          ]
        -- The two accounts of the pool: bip44, then bip84
        bothIds pool = (,) <$> bip44Id pool <*> (fst <$> poolAccountOf pool Bip84)

    it "brings back the summaries of the pool after they were wiped, as the first sync stored them" $
      inDatabaseE $ do
        pool <- syncedBoth
        summaries pool `dbShouldBeE` bothSummaries
        wipe pool
        summaries pool `dbShouldBeE` []
        _ <- fullSync pool
        summaries pool `dbShouldBeE` bothSummaries

    it "brings back the coins of both accounts after they were wiped, each in its account" $
      inDatabaseE $ do
        pool <- syncedBoth
        (legacyId, segwitId) <- bothIds pool
        wipe pool
        coins pool `dbShouldBeE` []
        _ <- fullSync pool
        coinsOfAccount legacyId `dbShouldBeE` [(OutPoint realPaymentId 0, 50000)]
        coinsOfAccount segwitId `dbShouldBeE` [(OutPoint segwitPaymentId 0, 30000)]

    it "brings back the balances of the addresses of both accounts after they were wiped" $
      inDatabaseE $ do
        pool <- syncedBoth
        (legacyId, segwitId) <- bothIds pool
        wipe pool
        _ <- fullSync pool
        addressBalances legacyId `dbShouldBeE` [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 50000, 0, 1)]
        addressBalances segwitId `dbShouldBeE` [("bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc", 30000, 0, 1)]

    -- 50000 + 30000 = 80000 in 2 coins
    it "brings back what each account holds after it was wiped, and reports what the pool holds" $
      inDatabaseE $ do
        pool <- syncedBoth
        (legacyId, segwitId) <- bothIds pool
        wipe pool
        balances pool `dbShouldBeE` (0, 0, 0)
        res <- fullSync pool
        balancesOfAccount legacyId `dbShouldBeE` (50000, 0, 1)
        balancesOfAccount segwitId `dbShouldBeE` (30000, 0, 1)
        liftIO $ (syncResConfirmed res, syncResUnconfirmed res, syncResCoins res) `shouldBe` (80000, 0, 2)

    -- The summary of the payment to the bip84 account says 1, its coin is
    -- worth 1, and the bip84 account claims 7
    it "writes over summaries, coins and balances that say the wrong thing, in both accounts" $
      inDatabaseE $ do
        pool <- syncedBoth
        (legacyId, segwitId) <- bothIds pool
        lift $ P.update (txInfoKey pool segwitPaymentId) [DBTxInfoAmount P.=. 1]
        lift $ P.update (DBCoinKey segwitId (outpointBytes (OutPoint segwitPaymentId 0))) [DBCoinValue P.=. 1]
        lift $ P.update segwitId [DBAccountBalanceConfirmed P.=. 7]
        _ <- fullSync pool
        listedBalances pool `dbShouldBeE` [(Just segwitPaymentId, Just 80000), (Just realPaymentId, Just 50000)]
        coinsOfAccount legacyId `dbShouldBeE` [(OutPoint realPaymentId 0, 50000)]
        coinsOfAccount segwitId `dbShouldBeE` [(OutPoint segwitPaymentId 0, 30000)]
        balancesOfAccount segwitId `dbShouldBeE` (30000, 0, 1)

    -- The server knows nothing of the labels: they are the user's
    it "keeps the labels the user gave to an address of each account and to a transaction, though all the rest was wiped" $
      inDatabaseE $ do
        pool <- syncedBoth
        (legacyId, segwitId) <- bothIds pool
        _ <- setAddrLabel legacyId 0 "Salary"
        _ <- setAddrLabel segwitId 0 "Tips"
        lift $ setTxLabel pool segwitPaymentId "First tip"
        wipe pool
        _ <- fullSync pool
        (map dBAddressLabel <$> lift (labelledAddresses legacyId)) `dbShouldBeE` ["Salary"]
        (map dBAddressLabel <$> lift (labelledAddresses segwitId)) `dbShouldBeE` ["Tips"]
        lift (txLabel pool segwitPaymentId) `dbShouldBeE` "First tip"
        (map txInfoLabel <$> txsAfter pool Nothing Nothing) `dbShouldBeE` ["First tip", ""]

    it "generates no address again, and none anew: the addresses of both accounts are as they were" $
      inDatabaseE $ do
        pool <- syncedBoth
        wipe pool
        res <- fullSync pool
        liftIO $ syncResNewAddrs res `shouldBe` 0
        addressCounts pool Bip44 `dbShouldBeE` (1, 0)
        addressCounts pool Bip84 `dbShouldBeE` (1, 0)

  describe "The two accounts of a pool, synced together" $ do
    -- The portfolio has generated no address. With a gap of 3, the scan
    -- finds the third receiving address of the bip44 account and the
    -- second of the bip84 account, which the chain paid.
    let smallGap = cfg {configGap = 3}
        discoverBoth = do
          pool <- testPool
          res <- sync smallGap (toStore (paidStore [(externalAddr 2, 50000), (segwitExternalAddr 1, 30000)])) pool Incremental noQuestion
          return (pool, res)
        -- The ids of the two payments of that store
        toLegacyId = paidStoreId 1 (externalAddr 2) 50000
        toSegwitId = paidStoreId 2 (segwitExternalAddr 1) 30000

    -- 3 addresses of the bip44 account and 2 of the bip84 one: 5
    it "finds the used addresses past those of each account, and generates up to them in both" $
      inDatabaseE $ do
        (pool, res) <- discoverBoth
        liftIO $ syncResNewAddrs res `shouldBe` 5
        addressCounts pool Bip44 `dbShouldBeE` (3, 0)
        addressCounts pool Bip84 `dbShouldBeE` (2, 0)

    -- 50000 + 30000 = 80000, in 2 coins
    it "counts what both accounts hold" $
      inDatabaseE $ do
        (pool, res) <- discoverBoth
        liftIO $ (syncResConfirmed res, syncResUnconfirmed res, syncResCoins res) `shouldBe` (80000, 0, 2)
        balances pool `dbShouldBeE` (80000, 0, 2)

    it "gives each account the balance and the coins of its own addresses" $
      inDatabaseE $ do
        (pool, _) <- discoverBoth
        legacyId <- bip44Id pool
        (segwitId, _) <- poolAccountOf pool Bip84
        balancesOfAccount legacyId `dbShouldBeE` (50000, 0, 1)
        balancesOfAccount segwitId `dbShouldBeE` (30000, 0, 1)
        coinsOfAccount legacyId `dbShouldBeE` [(OutPoint toLegacyId 0, 50000)]
        coinsOfAccount segwitId `dbShouldBeE` [(OutPoint toSegwitId 0, 30000)]

    it "stores the transactions of both accounts in the one history of the pool" $
      inDatabaseE $ do
        (pool, _) <- discoverBoth
        summaries pool
          `dbShouldBeE` [ (Just toSegwitId, Store.BlockRef 800000 2, 30000),
                          (Just toLegacyId, Store.BlockRef 800000 1, 50000)
                        ]

    it "gives an address of the portfolio in a transaction the path of its own account" $
      inDatabaseE $ do
        (pool, _) <- discoverBoth
        toLegacy <- summaryOf pool toLegacyId
        toSegwit <- summaryOf pool toSegwitId
        liftIO $ do
          Map.toList (Map.map myOutputsPath (summaryMyOutputs toLegacy)) `shouldBe` [(externalAddr 2, legacyPath (Deriv :/ idx 0 :/ idx 2))]
          Map.toList (Map.map myOutputsPath (summaryMyOutputs toSegwit)) `shouldBe` [(segwitExternalAddr 1, segwitPath (Deriv :/ idx 0 :/ idx 1))]

    -- The 50000 of the bip44 address go to the bip84 address, less a fee
    -- of 1000: nothing leaves the portfolio but the fee
    it "stores a payment from a bip44 address to a bip84 address of the portfolio as one internal transaction, which costs its fee" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith movedToSegwitStore pool
        summaries pool
          `dbShouldBeE` [ (Just movedToSegwitId, Store.BlockRef 800001 1, -1000),
                          (Just realPaymentId, Store.BlockRef 800000 1, 50000)
                        ]
        moved <- summaryOf pool movedToSegwitId
        liftIO $ (summaryType moved, summaryAmount moved, summaryFee moved) `shouldBe` (TxInternal, -1000, 1000)

    it "names both types of the portfolio's addresses in that internal transaction, the coin spent and the address paid" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith movedToSegwitStore pool
        moved <- summaryOf pool movedToSegwitId
        liftIO $ do
          summaryKinds moved `shouldBe` [Bip44, Bip84]
          Map.toList (Map.map myInputsPath (summaryMyInputs moved)) `shouldBe` [(externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0))]
          Map.toList (Map.map myOutputsPath (summaryMyOutputs moved)) `shouldBe` [(segwitExternalAddr 0, segwitPath (Deriv :/ idx 0 :/ idx 0))]
          Map.toList (summaryOtherOutputs moved) `shouldBe` []

    -- 50000 - 1000 of fee = 49000, now in the bip84 account
    it "leaves the pool with what it held less the fee, after that internal transaction" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith movedToSegwitStore pool
        legacyId <- bip44Id pool
        (segwitId, _) <- poolAccountOf pool Bip84
        balancesOfAccount legacyId `dbShouldBeE` (0, 0, 0)
        balancesOfAccount segwitId `dbShouldBeE` (49000, 0, 1)
        listedBalances pool `dbShouldBeE` [(Just movedToSegwitId, Just 49000), (Just realPaymentId, Just 50000)]

    -- A coin of 50000 of the bip44 account and one of 30000 of the bip84
    -- account pay 70000 to another wallet, with 9000 of change and a fee
    -- of 1000: 70000 + 1000 = 71000 leave the portfolio
    it "stores a payment that spends coins of both accounts as one outgoing transaction" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith spentTogetherStore pool
        summaries pool
          `dbShouldBeE` [ (Just segwitPaymentId, Store.BlockRef 800000 2, 30000),
                          (Just spentTogetherId, Store.BlockRef 800001 1, -71000),
                          (Just realPaymentId, Store.BlockRef 800000 1, 50000)
                        ]
        spent <- summaryOf pool spentTogetherId
        liftIO $ (summaryType spent, summaryAmount spent, summaryFee spent) `shouldBe` (TxOutgoing, -71000, 1000)

    it "names in that outgoing transaction the coin of each account it spends, and the change" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith spentTogetherStore pool
        spent <- summaryOf pool spentTogetherId
        liftIO $ do
          summaryKinds spent `shouldBe` [Bip44, Bip84]
          Map.toList (Map.map myInputsPath (summaryMyInputs spent))
            `shouldMatchList` [(externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0)), (segwitExternalAddr 0, segwitPath (Deriv :/ idx 0 :/ idx 0))]
          Map.toList (Map.map myOutputsPath (summaryMyOutputs spent)) `shouldBe` [(internalAddr 0, legacyPath (Deriv :/ idx 1 :/ idx 0))]
          Map.toList (summaryOtherOutputs spent) `shouldBe` [(otherAddr 0, 70000)]

    -- 50000 + 30000 - 71000 = 9000, the change
    it "leaves the pool with the change of that payment alone" $
      inDatabaseE $ do
        pool <- account
        _ <- syncWith spentTogetherStore pool
        balances pool `dbShouldBeE` (9000, 0, 1)
        coins pool `dbShouldBeE` [OutPoint spentTogetherId 1]

  describe "Two test networks that share their keys" $ do
    -- Portfolio 0 on btctest and on btctest4: the bip44 account of each has
    -- the key at m/44'/1'/0'. The store of btctest pays its first
    -- receiving address 50000, and that of btctest4 its second one 30000.
    let smallGap = cfg {configGap = 3}
        pools = do
          portfolio <- testPortfolio
          return (portfolioPool portfolio btcTestnet3, portfolioPool portfolio btcTest4)
        stores = storeAmong btcTestnet3 (toStore testnetStore) (storesOf btcTest4 testnet4Store)
        syncBoth = do
          (test, test4) <- pools
          _ <- syncPools smallGap stores [On btcTestnet3 test, On btcTest4 test4] Incremental noQuestion
          return (test, test4)

    it "have the same key on both networks" $
      inDatabaseE $ do
        (test, test4) <- pools
        (dBAccountXPubKey . snd <$> poolAccountOf test Bip44) `dbShouldBeE` testAccountXPubTest
        (dBAccountXPubKey . snd <$> poolAccountOf test4 Bip44) `dbShouldBeE` testAccountXPubTest

    it "are synced each with the store of its own network" $
      inDatabaseE $ do
        (test, test4) <- pools
        synced <- syncPools smallGap stores [On btcTestnet3 test, On btcTest4 test4] Incremental noQuestion
        liftIO $ map syncResPlace (syncedPools synced) `shouldBe` [Place (PortfolioRef 0 0) (AnyNetwork btcTestnet3), Place (PortfolioRef 0 0) (AnyNetwork btcTest4)]
        liftIO $ map syncResConfirmed (syncedPools synced) `shouldBe` [50000, 30000]

    -- The scan finds /0/0 on btctest, and /0/1 on btctest4
    it "generate the addresses each network found used, and no more on the other" $
      inDatabaseE $ do
        (test, test4) <- syncBoth
        addressCounts test Bip44 `dbShouldBeE` (1, 0)
        addressCounts test4 Bip44 `dbShouldBeE` (2, 0)

    it "keep the coins of each network apart" $
      inDatabaseE $ do
        (test, test4) <- syncBoth
        testId <- bip44Id test
        test4Id <- bip44Id test4
        coinsOfAccount testId `dbShouldBeE` [(OutPoint testnetPaymentId 0, 50000)]
        coinsOfAccount test4Id `dbShouldBeE` [(OutPoint testnet4PaymentId 0, 30000)]

    it "keep the transactions of each network apart" $
      inDatabaseE $ do
        (test, test4) <- syncBoth
        summaries test `dbShouldBeE` [(Just testnetPaymentId, Store.BlockRef 800000 1, 50000)]
        summaries test4 `dbShouldBeE` [(Just testnet4PaymentId, Store.BlockRef 800001 1, 30000)]

    it "keep the balances of each network apart" $
      inDatabaseE $ do
        (test, test4) <- syncBoth
        balances test `dbShouldBeE` (50000, 0, 1)
        balances test4 `dbShouldBeE` (30000, 0, 1)

    -- The chain of btctest4 is one block ahead
    it "keep the best block of each network, and the block the sync of each reached" $
      inDatabaseE $ do
        (test, test4) <- syncBoth
        getBest btcTestnet3 `dbShouldBeE` Just (BestBlock (headerHash (blockAt 800002 1).header) 800002 (Just 1700000000))
        getBest btcTest4 `dbShouldBeE` Just (BestBlock (headerHash (blockAt 800003 7).header) 800003 (Just 1700000000))
        syncedBlock test `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800002 1).header) 800002)
        syncedBlock test4 `dbShouldBeE` Just (SyncedBlock (headerHash (blockAt 800003 7).header) 800003)

    -- A store that serves both networks the same chain reports the coin
    -- and the transaction on both
    it "keep a row of their own for a coin and a transaction that the stores of both report" $
      inDatabaseE $ do
        (test, test4) <- pools
        _ <- syncPools smallGap (paidEverywhere [(asBitcoin testnetExternalAddr, 50000)]) [On btcTestnet3 test, On btcTest4 test4] Incremental noQuestion
        testId <- bip44Id test
        test4Id <- bip44Id test4
        coinsOfAccount testId `dbShouldBeE` [(OutPoint testnetPaymentId 0, 50000)]
        coinsOfAccount test4Id `dbShouldBeE` [(OutPoint testnetPaymentId 0, 50000)]
        summaries test `dbShouldBeE` [(Just testnetPaymentId, Store.BlockRef 800000 1, 50000)]
        summaries test4 `dbShouldBeE` [(Just testnetPaymentId, Store.BlockRef 800000 1, 50000)]

    it "leave the pool of one alone when the other is synced" $
      inDatabaseE $ do
        (test, test4) <- pools
        _ <- sync smallGap (toStore testnetStore) test Incremental noQuestion
        summaries test4 `dbShouldBeE` []
        balances test4 `dbShouldBeE` (0, 0, 0)
        addressCounts test4 Bip44 `dbShouldBeE` (0, 0)
        syncedBlock test4 `dbShouldBeE` Nothing

  describe "Syncing the pools of several networks" $ do
    -- Portfolio 0 of the test wallet on btc and on bch, each pool with the
    -- first receiving address of its bip44 account
    let twoNetworks = do
          mainPool <- account
          cashPool <- (`portfolioPool` bch) <$> testPortfolio
          _ <- nextAddress cashPool
          return (mainPool, cashPool)
        places synced = map syncResPlace (syncedPools synced)
        placeOn = Place (PortfolioRef 0 0)
        -- The store of btc pays the first address 50000, and that of bch
        -- the first address there 50000
        bothUp = bitcoinAndCash (toStore paymentStore) (toStore cashPaymentStore)

    it "syncs every pool given, each with the store of its network, in their order" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        synced <- syncPools cfg bothUp [On btc mainPool, On bch cashPool] Incremental noQuestion
        liftIO $ synced {syncedPools = []} `shouldBe` Synced [] [] []
        liftIO $ places synced `shouldBe` [placeOn (AnyNetwork btc), placeOn (AnyNetwork bch)]
        summaries mainPool `dbShouldBeE` [(Just realPaymentId, Store.BlockRef 800000 1, 50000)]
        summaries cashPool `dbShouldBeE` [(Just cashPaymentId, Store.BlockRef 800000 1, 50000)]

    it "syncs a portfolio on every one of its networks, the test networks included" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        pools <- lift $ portfolioPools portfolio.portfolioId
        synced <- syncPools cfg (sameStores (toStore emptyStore)) pools Incremental noQuestion
        liftIO $
          places synced
            `shouldBe` [placeOn (AnyNetwork btc), placeOn (AnyNetwork bch), placeOn (AnyNetwork btcTestnet3), placeOn (AnyNetwork btcTest4), placeOn (AnyNetwork btcRegTest), placeOn (AnyNetwork bchTest3), placeOn (AnyNetwork bchTest4), placeOn (AnyNetwork bchRegTest)]

    it "syncs the pools of every portfolio given" $
      inDatabaseE $ do
        first <- testPortfolio
        second <- nextPortfolioOf testMnemonic
        synced <- syncPools cfg (sameStores (toStore emptyStore)) [On btc (portfolioPool first btc), On btc (portfolioPool second btc), On bch (portfolioPool first bch), On bch (portfolioPool second bch)] Incremental noQuestion
        liftIO $
          places synced
            `shouldBe` [Place (PortfolioRef 0 0) (AnyNetwork btc), Place (PortfolioRef 0 1) (AnyNetwork btc), Place (PortfolioRef 0 0) (AnyNetwork bch), Place (PortfolioRef 0 1) (AnyNetwork bch)]

    -- The store of bch pays 50000 in block 800000, and that of btc is down
    it "syncs the pools of the networks whose store is up when the store of another is down" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        let stores = bitcoinAndCash (unhealthy (toStore paymentStore)) (toStore cashPaymentStore)
        synced <- syncPools cfg stores [On btc mainPool, On bch cashPool] Incremental noQuestion
        liftIO $ places synced `shouldBe` [placeOn (AnyNetwork bch)]
        summaries cashPool `dbShouldBeE` [(Just cashPaymentId, Store.BlockRef 800000 1, 50000)]

    it "names a network whose store is down with the failure of its store" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        let stores = bitcoinAndCash (unhealthy (toStore paymentStore)) (toStore cashPaymentStore)
        synced <- syncPools cfg stores [On btc mainPool, On bch cashPool] Incremental noQuestion
        liftIO $ (syncedDown synced, syncedNotServed synced) `shouldBe` ([(AnyNetwork btc, serverFailure (AnyNetwork btc) (Just ServerNotReady) "The store is down")], [])

    it "leaves the pools of a network whose store is down as they were" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        let stores = bitcoinAndCash (unhealthy (toStore paymentStore)) (toStore cashPaymentStore)
        _ <- syncPools cfg stores [On btc mainPool, On bch cashPool] Incremental noQuestion
        summaries mainPool `dbShouldBeE` []
        syncedBlock mainPool `dbShouldBeE` Nothing

    -- The store of btc answers its health check, then fails when the sync
    -- asks for the coins, once the summaries are written. The store of bch
    -- pays 50000 in block 800000.
    let unreachable = "The store at https://api.haskoin.com/ could not be reached: the connection failed"
        failsOnCoins store = store {storeUnspents = \_ -> throwError unreachable}
        bitcoinFailsLater = bitcoinAndCash (failsOnCoins (toStore paymentStore)) (toStore cashPaymentStore)

    it "syncs the pools of the other networks when the store of one fails after its health check" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        synced <- syncPools cfg bitcoinFailsLater [On btc mainPool, On bch cashPool] Incremental noQuestion
        liftIO $ places synced `shouldBe` [placeOn (AnyNetwork bch)]
        summaries cashPool `dbShouldBeE` [(Just cashPaymentId, Store.BlockRef 800000 1, 50000)]

    it "names a network whose store fails after its health check with that failure" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        synced <- syncPools cfg bitcoinFailsLater [On btc mainPool, On bch cashPool] Incremental noQuestion
        liftIO $ syncedDown synced `shouldBe` [(AnyNetwork btc, "The store at https://api.haskoin.com/ could not be reached: the connection failed")]

    -- Both pools synced with stores at block 800002. The store of btc is
    -- then at block 799901, below block 799902 that the wallet keeps.
    it "leaves out a network whose store is far behind the wallet, and syncs the others" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        _ <- syncPools cfg bothUp [On btc mainPool, On bch cashPool] Incremental noQuestion
        let bitcoinBehind = bitcoinAndCash (toStore (emptyStore {fakeBest = blockAt 799901 1, fakeBlocks = [blockAt 799901 1]})) (toStore cashPaymentStore)
        synced <- syncPools cfg bitcoinBehind [On btc mainPool, On bch cashPool] Incremental noQuestion
        liftIO $ places synced `shouldBe` [placeOn (AnyNetwork bch)]
        liftIO $ (fst <$> syncedDown synced) `shouldBe` [AnyNetwork btc]
        deadSummaries mainPool `dbShouldBeE` []

    -- The summary of the payment and the balance of its address were
    -- written before the store failed
    it "undoes what the sync of a pool wrote before the store of its network failed" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        _ <- syncPools cfg bitcoinFailsLater [On btc mainPool, On bch cashPool] Incremental noQuestion
        summaries mainPool `dbShouldBeE` []
        balances mainPool `dbShouldBeE` (0, 0, 0)
        syncedBlock mainPool `dbShouldBeE` Nothing

    -- Both pools synced once. The store of btc then fails in the middle of
    -- the next sync, and that of bch does not. The next sync is a full one:
    -- with nothing new, another asks for no coins, and does not fail.
    it "leaves the last sync of a network as it was when its store fails, and gives the other network the time of the new one" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        _ <- syncPools cfg bothUp [On btc mainPool, On bch cashPool] Incremental noQuestion
        earlier <- lift $ lastSync mainPool
        between <- liftIO getCurrentTime
        second <- syncPools cfg bitcoinFailsLater [On btc mainPool, On bch cashPool] Full noQuestion
        later <- lift $ lastSync mainPool
        cashSync <- lift $ lastSync cashPool
        liftIO $ do
          (fst <$> syncedDown second) `shouldBe` [AnyNetwork btc]
          later `shouldBe` earlier
          (lastSyncHeight <$> earlier) `shouldBe` Just 800002
          (lastSyncTime <$> cashSync) `shouldSatisfy` maybe False (>= between)

    -- Portfolios 0 and 1 of the test wallet on btc, each with its first
    -- receiving address: account1Addr is that of portfolio 1
    it "does not ask the store of a network that failed about the other pools of the network" $
      inDatabaseE $ do
        first <- account
        second <- (`portfolioPool` btc) <$> nextPortfolioOf testMnemonic
        _ <- nextAddress second
        asked <- liftIO $ newIORef []
        let stores = btcStores (notingBalanceRequests asked (failsOnCoins (toStore paymentStore)))
        synced <- syncPools cfg stores [On btc first, On btc second] Incremental noQuestion
        liftIO $ (places synced, syncedDown synced) `shouldBe` ([], [(AnyNetwork btc, "The store at https://api.haskoin.com/ could not be reached: the connection failed")])
        liftIO $ (any (account1Addr `elem`) <$> readIORef asked) `shouldReturn` False

    -- The store of btc reports every address used, as one that lies does,
    -- and the user answers no at the limit of the scan. The pool of bch
    -- is synced first. The scan of btc asks about 20 addresses at a time
    -- from address 0, and has found 1020 used when it asks: 1019 past the
    -- one address the account has.
    it "fails when the user answers no to a question, though the store of another network was synced" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        lyingStore <- everyAddressUsed
        let stores = bitcoinAndCash lyingStore (toStore cashPaymentStore)
        lift $
          dbShouldFailWith "The store reports used addresses as far as 1019 past the 1 receiving address the bip44 account of portfolio0 on btc has, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time." $
            syncPools cfg stores [On bch cashPool, On btc mainPool] Incremental stopLooking

    -- Few users have a server for every network: the public one has no
    -- regtest chain
    it "names a network without a server apart, which is no failure" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        let stores = bitcoinAndCash (toStore paymentStore) (withoutServer (toStore emptyStore))
        synced <- syncPools cfg stores [On btc mainPool, On bch cashPool] Incremental noQuestion
        liftIO $ (places synced, syncedNotServed synced, syncedDown synced) `shouldBe` ([placeOn (AnyNetwork btc)], [AnyNetwork bch], [])

    it "tells a network that is down from one without a server, in one sync" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        let stores = storeAmong btc (toStore emptyStore) (storeAmong bch (unhealthy (toStore emptyStore)) (sameStores (withoutServer (toStore emptyStore))))
        synced <- syncPools cfg stores [On net (portfolioPool portfolio net) | AnyNetwork net <- [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTestnet3, AnyNetwork btcRegTest]] Incremental noQuestion
        liftIO $ (places synced, syncedNotServed synced, syncedDown synced) `shouldBe` ([placeOn (AnyNetwork btc)], [AnyNetwork btcTestnet3, AnyNetwork btcRegTest], [(AnyNetwork bch, serverFailure (AnyNetwork bch) (Just ServerNotReady) "The store is down")])

    it "asks the store of a network once whether it is up, however many pools the network has" $
      inDatabaseE $ do
        first <- testPortfolio
        second <- nextPortfolioOf testMnemonic
        checks <- liftIO $ newIORef (0 :: Int)
        let down = (toStore emptyStore) {storeHealth = liftIO (modifyIORef checks (+ 1)) >> throwError (NoServer "The network has no server")}
            stores = bitcoinAndCash (toStore emptyStore) down
        _ <- syncPools cfg stores [On btc (portfolioPool first btc), On bch (portfolioPool first bch), On bch (portfolioPool second bch)] Incremental noQuestion
        liftIO $ readIORef checks `shouldReturn` 1

    -- Both stores are up
    it "tells on the line that it checks the health of the store of each network, before it syncs" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        steps <- liftIO $ newIORef []
        _ <- syncPools cfg (sameStores (toStore emptyStore)) [On btc mainPool, On bch cashPool] Incremental noQuestion {status = notingStepsOf steps}
        liftIO $ (take 2 <$> readIORef steps) `shouldReturn` [("sync", CheckingHealth (AnyNetwork btc)), ("sync", CheckingHealth (AnyNetwork bch))]

    it "fails with the failure of the first store when the store of every network is down" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        lift $
          dbShouldFailWith "The store is down" $
            syncPools cfg (sameStores (unhealthy (toStore emptyStore))) [On btc mainPool, On bch cashPool] Incremental noQuestion

    it "fails when none of the networks has a server, naming them and the command that sets one" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        lift $
          dbShouldFailWith "None of the networks btc and bch has a server to ask about its chain. To set one, give the address of a haskoin-store of the network:\n  hw setconfig --host NETWORK=URL" $
            syncPools cfg (sameStores (withoutServer (toStore emptyStore))) [On btc mainPool, On bch cashPool] Incremental noQuestion

    it "fails with the failure of the store that is down when no other network has a server" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        let stores = bitcoinAndCash (unhealthy (toStore emptyStore)) (withoutServer (toStore emptyStore))
        lift $ dbShouldFailWith "The store is down" $ syncPools cfg stores [On btc mainPool, On bch cashPool] Incremental noQuestion

    it "syncs nothing, and does not fail, when no pool is given" $
      inDatabaseE $
        syncPools cfg (sameStores (unhealthy (toStore emptyStore))) [] Incremental noQuestion `dbShouldBeE` Synced [] [] []

    it "syncs each pool in full when told to" $
      inDatabaseE $ do
        (mainPool, cashPool) <- twoNetworks
        _ <- syncPools cfg bothUp [On btc mainPool, On bch cashPool] Incremental noQuestion
        asked <- liftIO $ newIORef []
        _ <- syncPools cfg (Stores (notingTxRequests asked . storeOn bothUp)) [On btc mainPool, On bch cashPool] Full noQuestion
        liftIO $ (concat <$> readIORef asked) `shouldReturn` [realPaymentId, cashPaymentId]

  describe "Scanning a chain for used addresses" $ do
    -- The scan behind the watch of the gap, on the external chain of an
    -- account that has no address yet, with a gap of 3 instead of the
    -- default 20: the ten written-out addresses of the test wallet are
    -- enough
    let scanOf store = runExceptT $ scanChain store Bip44 testAccountPub extDeriv 3 newChain "on the chain" noQuestion
        scan = scanOf . toStore
        -- A store where the given addresses each have one transaction
        used addrs = emptyStore {fakeBalances = [Store.Balance addr (Satoshi 1000) (Satoshi 0) 1 1 (Satoshi 1000) | addr <- addrs]}
        -- The scan of the store, and the addresses of each of its requests
        requestsOf store = do
          asked <- newIORef []
          result <- scanOf (notingBalanceRequests asked (toStore store))
          (,) result <$> readIORef asked

    it "finds nothing in an empty store, after it asked about as many addresses as the gap" $
      requestsOf emptyStore `shouldReturn` (Right 0, [take 3 externalAddrs])

    -- Addresses 1 and 2 were never used: two in a row, less than the gap
    it "counts the addresses up to the last used one" $
      scan (used [externalAddr 0, externalAddr 3]) `shouldReturn` Right 4

    it "stops at as many unused addresses in a row as the gap, so a gap of three hides address 3" $
      scan (used [externalAddr 3]) `shouldReturn` Right 0

    -- Addresses 1, 2 and 3 were never used: three in a row, the gap
    it "counts the unused addresses from the last used one, so a gap of three after address 0 hides address 4" $
      scan (used [externalAddr 0, externalAddr 4]) `shouldReturn` Right 1

    it "looks as far as the gap past the last used address" $
      requestsOf (used [externalAddr 2]) `shouldReturn` (Right 3, [take 3 externalAddrs, take 3 (drop 3 externalAddrs)])

    -- Address 0 moves the end of the scan from address 2 to address 3
    it "asks about each address once: after address 0, only about the one address the gap gained" $
      requestsOf (used [externalAddr 0]) `shouldReturn` (Right 1, [take 3 externalAddrs, [externalAddr 3]])

    it "counts an address whose coins are all spent as used" $
      scan (emptyStore {fakeBalances = [Store.Balance (externalAddr 1) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 1000)]}) `shouldReturn` Right 2

    it "ignores an address the store lists without transactions" $
      scan (emptyStore {fakeBalances = [Store.Balance (externalAddr 1) (Satoshi 0) (Satoshi 0) 0 0 (Satoshi 0)]}) `shouldReturn` Right 0

    it "fails when the store fails" $
      scanOf ((toStore emptyStore) {storeBalances = \_ -> throwError "The store is down"} :: Store 'Btc) `shouldReturn` Left "The store is down"

    -- With a gap of 3, the scan asks about three addresses at a time: it
    -- has found 1002 used ones when it asks, and 1002 more when it asks
    -- again. The first answer goes on, the second stops.
    it "asks whether to go on after a thousand addresses the store reports used in a row, saying where, and asks again as many further" $ do
      asked <- newIORef []
      store <- everyAddressUsed
      result <- runExceptT $ scanChain store Bip44 testAccountPub extDeriv 3 newChain "on the receiving chain of the bip44 account of portfolio0 on btc" (answering asked 1)
      readIORef asked
        `shouldReturn` [ "The store reports used addresses as far as 1002 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond.",
                         "The store reports used addresses as far as 2004 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond."
                       ]
      result `shouldBe` Left (failureBecause Declined "The store reports used addresses as far as 2004 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time.")

    it "stops at the limit when the answer is no" $ do
      store <- everyAddressUsed
      runExceptT (scanChain store Bip44 testAccountPub extDeriv 3 newChain "on the chain" stopLooking)
        `shouldReturn` Left (failureBecause Declined "The store reports used addresses as far as 1002 on the chain, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time.")

    it "recovers a portfolio on its first sync, as a restored one is: every used address, its transactions and coins" $
      inDatabaseE $ do
        pool <- testPool
        res <- sync cfg {configGap = 3} (toStore discoveredStore) pool Incremental noQuestion
        -- 4 receiving addresses and 2 change addresses: 6
        liftIO $ syncResNewAddrs res `shouldBe` 6
        addressCounts pool Bip44 `dbShouldBeE` (4, 2)
        found <- summaries pool
        liftIO $ found `shouldMatchList` [(Just (txHash tx), Store.BlockRef height 1, fromIntegral amount) | (_, amount, height, tx) <- discoveredPayments]
        held <- coins pool
        liftIO $ held `shouldMatchList` [OutPoint (txHash tx) 0 | (_, _, _, tx) <- discoveredPayments]
        balances pool `dbShouldBeE` (80000, 0, 3)
        rawTransactionCount `dbShouldBeE` 3

  describe "The steps a sync tells" $ do
    let watching steps = noQuestion {status = notingStepsOf steps}
        -- What a sync tells of the pool, in the order told
        toldOf steps = map snd <$> readIORef steps
        -- A request of the scan of each chain that finds nothing: the
        -- receiving and the change chain of the bip44 account, then those
        -- of the bip84 account
        fourChains = replicate 4 (LookingForAddresses 0)
        -- The steps of a task on a single item
        oneOf task = [Counted task 0 1, Counted task 1 1]

    -- The pool has one address, paid once, which the wallet does not know
    -- used yet. The scan of its chain finds it used in a first request,
    -- and a second one finds nothing in the gap past it. Each of the other
    -- three chains takes one request, which finds nothing.
    it "tells every step of a sync that finds a payment, each counting its one item" $
      inDatabaseE $ do
        pool <- account
        steps <- liftIO $ newIORef []
        _ <- sync cfg (toStore paymentStore) pool Incremental (watching steps)
        liftIO $
          toldOf steps
            `shouldReturn` [CheckingStore, LookingForAddresses 0]
              <> replicate 4 (LookingForAddresses 1)
              <> oneOf ReadingBalances
              <> oneOf ListingTransactions
              <> oneOf FetchingTransactions
              <> oneOf ReadingCoins
              <> oneOf FetchingRawTransactions

    it "tells a sync that finds nothing new, which only reads the balances" $
      inDatabaseE $ do
        pool <- account
        let store = toStore paymentStore
        _ <- sync cfg store pool Incremental noQuestion
        steps <- liftIO $ newIORef []
        _ <- sync cfg store pool Incremental (watching steps)
        liftIO $ toldOf steps `shouldReturn` [CheckingStore] <> fourChains <> oneOf ReadingBalances

    it "names the portfolio and its network in every step" $
      inDatabaseE $ do
        pool <- account
        steps <- liftIO $ newIORef []
        _ <- sync cfg (toStore paymentStore) pool Incremental (watching steps)
        names <- liftIO $ map fst <$> readIORef steps
        liftIO $ names `shouldSatisfy` all (== "portfolio0 btc")

    -- A sync goes over the portfolios of every wallet: the label names the
    -- wallet as the lines of the answers do, when the database has
    -- several. The database has wallet0 and wallet1 here.
    it "names the wallet of the portfolio in every step when the database has several wallets" $
      inDatabaseE $ do
        _ <- testPool
        pool <- secondAccount
        steps <- liftIO $ newIORef []
        _ <- sync cfg (toStore emptyStore) pool Incremental (watching steps)
        names <- liftIO $ map fst <$> readIORef steps
        liftIO $ names `shouldSatisfy` all (== "portfolio0 of wallet1 btc")

    -- portfolio0 alone could be that of either wallet
    it "names wallet0 too in every step when the database has several wallets" $
      inDatabaseE $ do
        pool <- testPool
        _ <- secondAccount
        steps <- liftIO $ newIORef []
        _ <- sync cfg (toStore emptyStore) pool Incremental (watching steps)
        names <- liftIO $ map fst <$> readIORef steps
        liftIO $ names `shouldSatisfy` all (== "portfolio0 of wallet0 btc")

    it "names a pool by its portfolio and its network in a database of one wallet" $
      poolLabel WithoutWallets (Place (PortfolioRef 0 0) (AnyNetwork btc)) `shouldBe` "portfolio0 btc"

    it "names the wallet of a pool after its portfolio in a database of several wallets, wallet0 too" $ do
      poolLabel WithWallets (Place (PortfolioRef 0 0) (AnyNetwork btc)) `shouldBe` "portfolio0 of wallet0 btc"
      poolLabel WithWallets (Place (PortfolioRef 1 2) (AnyNetwork bch)) `shouldBe` "portfolio2 of wallet1 bch"

    -- With a gap of 3, the receiving chain of the bip44 account takes
    -- three requests: the first finds address 0, the second address 3,
    -- the third nothing. Its change chain takes two: the first finds
    -- address 1, the second nothing. Each chain of the bip84 account
    -- takes one, which finds nothing. Each request tells what the ones
    -- before it found.
    it "tells the used addresses a scan finds, counting on from one chain to the next, and from one account to the other" $
      inDatabaseE $ do
        pool <- testPool
        steps <- liftIO $ newIORef []
        _ <- sync cfg {configGap = 3} (toStore discoveredStore) pool Incremental (watching steps)
        told <- liftIO $ toldOf steps
        liftIO $ [found | LookingForAddresses found <- told] `shouldBe` [0, 1, 2, 2, 3, 3, 3]

    -- The sync makes two requests at a time, and the count still reaches
    -- all seven addresses
    it "counts every address listed, whatever the requests at a time" $
      inDatabaseE $ do
        pool <- account
        -- externalAddr 1 to externalAddr 6 as well
        replicateM_ 6 $ nextAddress pool
        let twoAtATime = cfg {configParallelRequests = 2}
        steps <- liftIO $ newIORef []
        _ <- sync twoAtATime (toStore sevenAddressesStore) pool Incremental (watching steps)
        told <- liftIO $ toldOf steps
        liftIO $ [done | Counted ListingTransactions done _ <- told] `shouldBe` [0, 1, 2, 3, 4, 5, 6, 7]

    -- 250 payments, fetched and stored a hundred at a time
    it "counts the transactions fetched once for the whole sync, as each hundred is stored, from none to all" $
      inDatabaseE $ do
        pool <- account
        steps <- liftIO $ newIORef []
        _ <- sync cfg (toStore (manyCoinsStore 250)) pool Incremental (watching steps)
        told <- liftIO $ toldOf steps
        liftIO $ [(done, total) | Counted FetchingTransactions done total <- told] `shouldBe` [(0, 250), (100, 250), (200, 250), (250, 250)]

    -- 100 payments, one batch asked again in halves of 25 ('tooLargeOver')
    it "counts each transaction fetched once when its batch is asked again in halves" $
      inDatabaseE $ do
        pool <- account
        steps <- liftIO $ newIORef []
        _ <- sync cfg (tooLargeOver 30 (toStore (manyCoinsStore 100))) pool Incremental (watching steps)
        told <- liftIO $ toldOf steps
        liftIO $ [(done, total) | Counted FetchingTransactions done total <- told] `shouldBe` [(0, 100), (100, 100)]

  describe "Recovering the portfolios of a seed" $ do
    -- Portfolios 0 and 2 of the test seed were paid at the first receiving
    -- address of their bip44 account on Bitcoin; portfolio 1 and the ones
    -- after 2 never were
    let paidAccounts = paidEverywhere [(externalAddr 0, 50000), (account2Addr, 20000)]
        -- A recovery on the networks, each asked of the same store
        recoverOn networks stores seed gap = recoverSeed cfg stores networks seed gap noQuestion
        found networks stores seed gap = recoveredPortfolios <$> recoverOn networks stores seed gap
        nothingRecovered = Recovered Nothing [] [] []
        placeOf portfolio = Place (PortfolioRef 0 portfolio)

    it "finds the portfolios that were paid, looking past a run of unpaid ones shorter than the gap" $
      inDatabaseE $
        found [AnyNetwork btc] paidAccounts testSeed 2 `dbShouldBeE` [0, 2]

    it "stops after as many unpaid portfolios in a row as the gap: with a gap of 1, portfolio 2 is not found" $
      inDatabaseE $
        found [AnyNetwork btc] paidAccounts testSeed 1 `dbShouldBeE` [0]

    -- Portfolios 0 and 10 were paid. The nine between them never were.
    it "finds, with the default gap of 10, a paid portfolio after nine that were never paid" $
      inDatabaseE $
        found [AnyNetwork btc] (paidEverywhere [(externalAddr 0, 50000), (account10Addr, 20000)]) testSeed 10 `dbShouldBeE` [0, 10]

    -- Portfolios 0 and 11 were paid. The ten between them never were.
    it "does not find, with the default gap of 10, a paid portfolio after ten that were never paid" $
      inDatabaseE $
        found [AnyNetwork btc] (paidEverywhere [(externalAddr 0, 50000), (account11Addr, 20000)]) testSeed 10 `dbShouldBeE` [0]

    -- Portfolios 0 and 1 make the gap of 2 before portfolio 2 is looked at
    it "finds nothing when the first portfolios, as many as the gap, were never paid, though a later one was" $
      inDatabaseE $ do
        recoverOn [AnyNetwork btc] (paidEverywhere [(account2Addr, 20000)]) testSeed 2 `dbShouldBeE` nothingRecovered
        walletsHeld `dbShouldBeE` []

    it "looks at portfolio 0, then at portfolio 1, on every network given: one window of the receiving chain of each account" $ do
      asked <- newIORef []
      inDatabaseE $ recoverSeed cfg (notingEverywhere asked) [AnyNetwork btc, AnyNetwork bch] testSeed 2 noQuestion `dbShouldBeE` nothingRecovered
      windows <- readIORef asked
      map length windows `shouldBe` [20, 20, 20, 20, 20, 20]
      map (take 1) windows
        `shouldBe` [[externalAddr 0], [segwitExternalAddr 0], [asBitcoin bchExternalAddr], [account1Addr], [segwitAccount1Addr], [asBitcoin bchAccount1Addr]]

    -- The twelve accounts of portfolio 0. The test networks share their
    -- keys, so each is asked about the same addresses.
    it "looks at every account of a portfolio on the eight networks, the test networks included" $ do
      asked <- newIORef []
      inDatabaseE $ recoverSeed cfg (notingEverywhere asked) portfolioNetworks testSeed 1 noQuestion `dbShouldBeE` nothingRecovered
      windows <- readIORef asked
      map (take 1) windows
        `shouldBe` [ [externalAddr 0],
                     [segwitExternalAddr 0],
                     [asBitcoin bchExternalAddr],
                     [asBitcoin testnetExternalAddr],
                     [asBitcoin testnetSegwitAddr],
                     [asBitcoin testnetExternalAddr],
                     [asBitcoin testnetSegwitAddr],
                     [asBitcoin testnetExternalAddr],
                     [asBitcoin testnetSegwitAddr],
                     [asBitcoin testnetExternalAddr],
                     [asBitcoin testnetExternalAddr],
                     [asBitcoin testnetExternalAddr]
                   ]

    it "creates the whole portfolio, with its twelve accounts, when one account of it was paid on Bitcoin Cash alone" $
      inDatabaseE $ do
        found portfolioNetworks (paidEverywhere [(asBitcoin bchExternalAddr, 50000)]) testSeed 1 `dbShouldBeE` [0]
        accountsHeld `dbShouldBeE` twelveOf 0

    it "creates the whole portfolio when one account of it was paid on a test network alone" $
      inDatabaseE $ do
        found portfolioNetworks (paidEverywhere [(asBitcoin testnetExternalAddr, 50000)]) testSeed 1 `dbShouldBeE` [0]
        accountsHeld `dbShouldBeE` twelveOf 0

    it "creates the whole portfolio when its bip84 account alone was paid" $
      inDatabaseE $ do
        found portfolioNetworks (paidEverywhere [(segwitExternalAddr 0, 30000)]) testSeed 1 `dbShouldBeE` [0]
        accountsHeld `dbShouldBeE` twelveOf 0

    it "creates every account of each portfolio found, the test networks included" $
      inDatabaseE $ do
        _ <- recoverOn portfolioNetworks paidAccounts testSeed 2
        accountsHeld `dbShouldBeE` (twelveOf 0 <> twelveOf 2)

    -- Portfolio 2 alone was paid. A wallet always has portfolio 0.
    it "gives the wallet found its portfolio 0, whole, though that one was never paid" $
      inDatabaseE $ do
        found [AnyNetwork btc] (paidEverywhere [(account2Addr, 20000)]) testSeed 3 `dbShouldBeE` [2]
        accountsHeld `dbShouldBeE` (twelveOf 0 <> twelveOf 2)

    it "creates the wallet of the seed for the portfolios found, with the fingerprint of the seed" $
      inDatabaseE $ do
        recovered <- recoverOn [AnyNetwork btc] paidAccounts testSeed 2
        liftIO $ recoveredWallet recovered `shouldBe` Just 0
        walletsHeld `dbShouldBeE` [(0, "bc560f95")]

    -- Each portfolio is synced on the networks searched. The first
    -- receiving address of each was found used on Bitcoin, and generated.
    it "syncs the portfolios found on the networks searched, and says what each holds" $
      inDatabaseE $ do
        recovered <- recoverOn [AnyNetwork btc, AnyNetwork bch] paidAccounts testSeed 2
        let syncs = recoveredSyncs recovered
        liftIO $ do
          map syncResPlace syncs `shouldBe` [placeOf 0 (AnyNetwork btc), placeOf 0 (AnyNetwork bch), placeOf 2 (AnyNetwork btc), placeOf 2 (AnyNetwork bch)]
          map syncResConfirmed syncs `shouldBe` [50000, 0, 20000, 0]
          map syncResNewAddrs syncs `shouldBe` [1, 0, 1, 0]

    it "stores the transactions and the coins of the portfolios found" $
      inDatabaseE $ do
        _ <- recoverOn [AnyNetwork btc] paidAccounts testSeed 2
        portfolios <- lift getAllPortfolios
        let pools = [portfolioPool portfolio btc | portfolio <- portfolios]
        mapM summaries pools
          `dbShouldBeE` [ [(Just (paidStoreId 1 (externalAddr 0) 50000), Store.BlockRef 800000 1, 50000)],
                          [(Just (paidStoreId 2 account2Addr 20000), Store.BlockRef 800000 2, 20000)]
                        ]
        mapM coins pools `dbShouldBeE` [[OutPoint (paidStoreId 1 (externalAddr 0) 50000) 0], [OutPoint (paidStoreId 2 account2Addr 20000) 0]]

    it "creates nothing for a seed that was never paid" $
      inDatabaseE $ do
        recoverOn portfolioNetworks (sameStores (toStore emptyStore)) testSeed 2 `dbShouldBeE` nothingRecovered
        walletsHeld `dbShouldBeE` []
        accountsHeld `dbShouldBeE` []

    -- Portfolio 2 alone was paid, and the new wallet gets its portfolio 0
    -- first, as every wallet has it
    it "makes portfolio 0 of the new wallet the active portfolio, in a database without a portfolio, though portfolio 2 alone was paid" $
      inDatabaseE $ do
        _ <- recoverOn [AnyNetwork btc] (paidEverywhere [(account2Addr, 20000)]) testSeed 3
        activePortfolioRef `dbShouldBeE` Just (PortfolioRef 0 0)

    -- wallet0 is of the second test mnemonic; the test mnemonic recovers
    -- wallet1 with its portfolios 0 and 2
    it "leaves the active portfolio of the database as it is when it creates the portfolios of another wallet" $
      inDatabaseE $ do
        _ <- portfolioOf testMnemonic2
        _ <- recoverOn [AnyNetwork btc] paidAccounts testSeed 2
        activePortfolioRef `dbShouldBeE` Just (PortfolioRef 0 0)
        (map portfolioRef <$> lift getAllPortfolios) `dbShouldBeE` [PortfolioRef 0 0, PortfolioRef 1 0, PortfolioRef 1 2]

    it "makes no portfolio active for a seed that was never paid" $
      inDatabaseE $ do
        _ <- recoverOn portfolioNetworks (sameStores (toStore emptyStore)) testSeed 2
        activePortfolioRef `dbShouldBeE` Nothing

    -- The wallet has portfolio 0, whole. Portfolio 2 alone was paid: were
    -- portfolio 0 counted as never paid, it would make the gap of 2 with
    -- portfolio 1, and portfolio 2 would not be found.
    it "passes over a portfolio the wallet has whole already, without counting it" $
      inDatabaseE $ do
        _ <- testPortfolio
        recovered <- recoverOn [AnyNetwork btc] (paidEverywhere [(account2Addr, 20000)]) testSeed 2
        liftIO $ (recoveredWallet recovered, recoveredPortfolios recovered) `shouldBe` (Just 0, [2])

    -- wallet0 is of the second test mnemonic, 4435aa1c, and wallet1 of the
    -- test mnemonic, bc560f95. Portfolio 2 of the test mnemonic was paid.
    it "adds the portfolios found to the wallet with the fingerprint of the seed, among the wallets of other seeds" $
      inDatabaseE $ do
        _ <- portfolioOf testMnemonic2
        _ <- testPortfolio
        recovered <- recoverOn [AnyNetwork btc] (paidEverywhere [(account2Addr, 20000)]) testSeed 3
        liftIO $ (recoveredWallet recovered, recoveredPortfolios recovered) `shouldBe` (Just 1, [2])
        portfolios <- lift getAllPortfolios
        liftIO $
          [(walletIndex portfolio.portfolioWallet, portfolioIndex portfolio.portfolioRow) | portfolio <- portfolios]
            `shouldBe` [(0, 0), (1, 0), (1, 2)]

    -- The wallet bears the fingerprint of the test mnemonic, and holds the
    -- portfolio 0 of the second one: a fingerprint is 32 bits of a hash
    it "refuses a wallet with the fingerprint of the seed and the keys of another seed" $
      inDatabase $ do
        dbShouldFailWith
          "wallet0 has the fingerprint of this seed and other keys: it is of another seed with the same fingerprint. Nothing was changed"
          $ do
            held <- lift $ insertWallet testFingerprint
            _ <- createPortfolio testSeed2 held 0
            recoverOn [AnyNetwork btc] paidAccounts testSeed 2

    -- Portfolio 0 is paid, 1 is not, 2 is, and 3 and 4 are not, which ends
    -- the search with a gap of 2. Each line tells what came before it.
    it "tells each portfolio it looks at, with the portfolios found paid so far" $
      inDatabaseE $ do
        steps <- liftIO $ newIORef []
        _ <- recoverSeed cfg paidAccounts [AnyNetwork btc] testSeed 2 noQuestion {status = notingStepsOf steps}
        told <- liftIO $ readIORef steps
        liftIO $
          [statusText name step | (name, step) <- told, name == "recover"]
            `shouldBe` [ "recover: looking at portfolio0, 0 portfolios paid so far",
                         "recover: looking at portfolio1, 1 portfolio paid so far",
                         "recover: looking at portfolio2, 1 portfolio paid so far",
                         "recover: looking at portfolio3, 2 portfolios paid so far",
                         "recover: looking at portfolio4, 2 portfolios paid so far"
                       ]

    it "passes over an index whose child key is invalid, without counting it" $
      inDatabaseE $
        found [AnyNetwork btc] paidAccounts seedWithoutIndex1 1 `dbShouldBeE` [0, 2]

    it "asks on the receiving chain of an account of the seed, named by its path and its network" $
      inDatabaseE $ do
        store <- everyAddressUsed
        lift $
          dbShouldFailWith "The store reports used addresses as far as 1000 on the receiving chain of the account /44'/0'/0' of the seed on btc, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time." $
            recoverSeed cfg (btcStores store) [AnyNetwork btc] testSeed 1 stopLooking

    -- The store reports the portfolios 0 to 39 of the seed paid at the
    -- first receiving address of their bip44 account on Bitcoin. The
    -- first answer goes on, the second stops.
    it "asks whether to go on after 20 portfolios the store reports paid, naming the last one, and asks again 20 portfolios further" $
      inDatabaseE $ do
        let firstAddrs = firstAddrsOfAccounts 40
        asked <- liftIO $ newIORef []
        lift $
          dbShouldFailWith "The store reports payments to 40 portfolios of the seed, as far as portfolio39. The search stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time." $
            recoverSeed cfg (storesOf btc (paidStore [(addr, 1000) | addr <- firstAddrs])) [AnyNetwork btc] testSeed 1 (answering asked 1)
        liftIO $
          readIORef asked
            `shouldReturn` [ "The store reports payments to 20 portfolios of the seed, as far as portfolio19.",
                             "The store reports payments to 40 portfolios of the seed, as far as portfolio39."
                           ]

    -- A store that lies reports a payment at every index, without end
    it "creates nothing when the answer is no" $
      inDatabaseE $ do
        let firstAddrs = firstAddrsOfAccounts 20
        lift $ dbShouldFailWith "The store reports payments to 20 portfolios of the seed, as far as portfolio19. The search stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time." $ recoverSeed cfg (storesOf btc (paidStore [(addr, 1000) | addr <- firstAddrs])) [AnyNetwork btc] testSeed 1 stopLooking
        walletsHeld `dbShouldBeE` []

    -- The store reports the portfolios 0 to 20 of the seed paid: 21, one
    -- more than the search finds before it asks
    it "finds every paid portfolio when the answer is yes, those before the question and those after" $
      inDatabaseE $ do
        let firstAddrs = firstAddrsOfAccounts 21
        let store = toStore (paidStore [(addr, 1000) | addr <- firstAddrs])
        (recoveredPortfolios <$> recoverSeed cfg (btcStores store) [AnyNetwork btc] testSeed 1 keepLooking)
          `dbShouldBeE` [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20]

  describe "Recovering a seed when the store of a network cannot be asked" $ do
    -- As recover does: the store of each network is asked whether it is
    -- up, and the networks whose store is are searched. Portfolio 0 was
    -- paid on Bitcoin Cash alone, and portfolio 1 on Bitcoin alone.
    let paidOnCash = toStore (paidStore [(bchExternalAddr, 50000)])
        paidOnBitcoin = toStore (paidStore [(account1Addr, 20000)])
        cashDown = bitcoinAndCash paidOnBitcoin (unhealthy paidOnCash)
        cashNotServed = bitcoinAndCash paidOnBitcoin (withoutServer paidOnCash)
        -- The recovery of the test seed on the networks whose store is up
        recoverWhereUp stores gap = do
          served <- liftIO $ servedNetworks (networkHost cfg) stores [AnyNetwork btc, AnyNetwork bch]
          recovered <- recoverSeed cfg stores (servedUp served) testSeed gap noQuestion
          return (served, recovered)

    it "leaves a network whose store is down out of those searched, with the failure of its store" $
      inDatabaseE $ do
        (served, _) <- recoverWhereUp cashDown 2
        liftIO $ served `shouldBe` Served {servedUp = [AnyNetwork btc], servedNot = [], servedDown = [(AnyNetwork bch, serverFailure (AnyNetwork bch) (Just ServerNotReady) "The store is down")]}

    it "searches the other networks, and finds the portfolio paid there" $
      inDatabaseE $ do
        (_, recovered) <- recoverWhereUp cashDown 2
        liftIO $ recoveredPortfolios recovered `shouldBe` [1]

    -- Portfolio 0 is of the wallet found, and was not found paid: what it
    -- holds on Bitcoin Cash is not seen
    it "syncs the portfolios of the wallet on the networks searched alone" $
      inDatabaseE $ do
        (_, recovered) <- recoverWhereUp cashDown 2
        liftIO $ map syncResPlace (recoveredSyncs recovered) `shouldBe` [Place (PortfolioRef 0 0) (AnyNetwork btc), Place (PortfolioRef 0 1) (AnyNetwork btc)]
        portfolio <- testPortfolio
        balances (portfolioPool portfolio bch) `dbShouldBeE` (0, 0, 0)

    -- With a gap of 1, the search on Bitcoin ends at portfolio 0, which
    -- was paid on Bitcoin Cash alone
    it "does not find a portfolio that was paid only on the network left out" $
      inDatabaseE $ do
        (_, recovered) <- recoverWhereUp cashDown 1
        liftIO $ recovered `shouldBe` Recovered Nothing [] [] []
        walletsHeld `dbShouldBeE` []

    it "finds that portfolio once the store of the network is up" $
      inDatabaseE $ do
        let bothUp = bitcoinAndCash paidOnBitcoin paidOnCash
        (served, recovered) <- recoverWhereUp bothUp 1
        liftIO $ servedUp served `shouldBe` [AnyNetwork btc, AnyNetwork bch]
        liftIO $ recoveredPortfolios recovered `shouldBe` [0, 1]

    it "asks the store of the network left out about no address" $
      inDatabaseE $ do
        asked <- liftIO $ newIORef []
        let stores = bitcoinAndCash paidOnBitcoin (unhealthy (notingBalanceRequests asked paidOnCash))
        _ <- recoverWhereUp stores 2
        liftIO $ readIORef asked `shouldReturn` []

    it "leaves a network the host does not serve out of those searched, named apart, which is no failure" $
      inDatabaseE $ do
        (served, recovered) <- recoverWhereUp cashNotServed 1
        liftIO $ served `shouldBe` Served {servedUp = [AnyNetwork btc], servedNot = [AnyNetwork bch], servedDown = []}
        liftIO $ recovered `shouldBe` Recovered Nothing [] [] []

    -- The store of Bitcoin Cash answers its health check, then fails on
    -- the first addresses it is asked about
    let unreachable = "The store at https://api.haskoin.com/ could not be reached: the connection failed"
        cashFailsLater = bitcoinAndCash paidOnBitcoin (paidOnCash {storeBalances = \_ -> throwError unreachable})

    it "names a network whose store fails during the search with that failure" $
      inDatabaseE $ do
        (_, recovered) <- recoverWhereUp cashFailsLater 2
        liftIO $ recoveredDown recovered `shouldBe` [(AnyNetwork bch, "The store at https://api.haskoin.com/ could not be reached: the connection failed")]

    it "goes on searching the other networks when the store of one fails during the search, and finds the portfolio paid there" $
      inDatabaseE $ do
        (_, recovered) <- recoverWhereUp cashFailsLater 2
        liftIO $ recoveredPortfolios recovered `shouldBe` [1]

    it "asks the store of a network that failed during the search nothing more" $
      inDatabaseE $ do
        asked <- liftIO $ newIORef []
        let stores = bitcoinAndCash paidOnBitcoin (notingBalanceRequests asked (storeOn cashFailsLater bch))
        _ <- recoverWhereUp stores 2
        liftIO $ (length <$> readIORef asked) `shouldReturn` 1

    -- Both stores answer the search: portfolio 0 was paid on Bitcoin Cash,
    -- and portfolio 1 on Bitcoin. The store of Bitcoin then fails when the
    -- sync of portfolio 1 there asks for the coins of its paid address.
    -- Portfolio 0 has no address on Bitcoin, so its sync there asks for no
    -- coin, and is done before.
    let bitcoinFailsInSync = bitcoinAndCash (paidOnBitcoin {storeUnspents = \_ -> throwError unreachable}) paidOnCash

    it "keeps the portfolios found when the store of a network fails during their syncs" $
      inDatabaseE $ do
        (_, recovered) <- recoverWhereUp bitcoinFailsInSync 2
        liftIO $ (recoveredWallet recovered, recoveredPortfolios recovered) `shouldBe` (Just 0, [0, 1])

    it "names a network whose store fails during the syncs with that failure" $
      inDatabaseE $ do
        (_, recovered) <- recoverWhereUp bitcoinFailsInSync 2
        liftIO $ recoveredDown recovered `shouldBe` [(AnyNetwork btc, "The store at https://api.haskoin.com/ could not be reached: the connection failed")]

    it "keeps the syncs done before the store of a network fails during the syncs, and goes on with the other networks" $
      inDatabaseE $ do
        (_, recovered) <- recoverWhereUp bitcoinFailsInSync 2
        liftIO $ map syncResPlace (recoveredSyncs recovered) `shouldBe` [Place (PortfolioRef 0 0) (AnyNetwork btc), Place (PortfolioRef 0 0) (AnyNetwork bch), Place (PortfolioRef 0 1) (AnyNetwork bch)]

  describe "The funds of a seed at accounts hw does not hold" $ do
    -- The chain pays the bip49 account 0 of the seed at its first
    -- receiving address, confirmed, and at its second change address,
    -- unconfirmed, and the bip86 account 0 at its second receiving address
    let elsewhere =
          emptyStore
            { fakeBalances =
                [ Store.Balance (wrappedExternalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000),
                  Store.Balance (wrappedInternalAddr 1) (Satoshi 0) (Satoshi 20000) 1 1 (Satoshi 20000),
                  Store.Balance (taprootExternalAddr 1) (Satoshi 7000) (Satoshi 0) 1 1 (Satoshi 7000)
                ]
            }
        -- A gap of 2 instead of the default 20: the five written-out
        -- addresses of each chain are enough for two windows
        smallGap = cfg {configGap = 2}
        found store net gap = runExceptT $ foreignFunds smallGap (toStore store) (networkForeignKinds net) net testSeed gap noQuestion

    it "finds the bip49 and bip86 accounts paid on Bitcoin, with their used addresses and the balance of both chains, unconfirmed included" $
      -- 50000 confirmed + 20000 unconfirmed = 70000
      found elsewhere btc 1 `shouldReturn` Right [ForeignFunds Bip49 0 2 70000, ForeignFunds Bip86 0 1 7000]

    it "finds nothing for a seed never paid there, after one window of the receiving chain of each kind" $ do
      asked <- newIORef []
      let store = notingBalanceRequests asked (toStore emptyStore)
      runExceptT (foreignFunds smallGap store (networkForeignKinds btc) btc testSeed 1 noQuestion) `shouldReturn` Right []
      readIORef asked `shouldReturn` [[wrappedExternalAddr 0, wrappedExternalAddr 1], [taprootExternalAddr 0, taprootExternalAddr 1]]

    -- The bip49 account 0 was paid at its first receiving address, and
    -- the search moves on to its account 1
    it "scans the change chain of an account found, and only then" $ do
      asked <- newIORef []
      let store = notingBalanceRequests asked (toStore (emptyStore {fakeBalances = [Store.Balance (wrappedExternalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)]}))
      runExceptT (foreignFunds smallGap store (networkForeignKinds btc) btc testSeed 1 noQuestion) `shouldReturn` Right [ForeignFunds Bip49 0 1 50000]
      windows <- readIORef asked
      map (take 1) windows `shouldBe` [[wrappedExternalAddr 0], [wrappedExternalAddr 2], [wrappedInternalAddr 0], [wrappedAccount1Addr], [taprootExternalAddr 0]]

    it "looks past unpaid accounts as far as the gap allows, as for the portfolios of the seed" $ do
      let paidAccount1 = emptyStore {fakeBalances = [Store.Balance wrappedAccount1Addr (Satoshi 1000) (Satoshi 0) 1 1 (Satoshi 1000)]}
      found paidAccount1 btc 1 `shouldReturn` Right []
      found paidAccount1 btc 2 `shouldReturn` Right [ForeignFunds Bip49 1 1 1000]

    -- The chain pays the first receiving address of account 0 of the seed
    -- on Bitcoin, m/44'/0'/0', whose keys hold Bitcoin Cash as well
    it "finds the Bitcoin Cash at the bip44 accounts of Bitcoin, and looks for no SegWit account there" $ do
      asked <- newIORef []
      let store = notingBalanceRequests asked (toStore (emptyStore {fakeBalances = [Store.Balance (keyHashOn (externalAddr 0)) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)]}))
      runExceptT (foreignFunds smallGap store (networkForeignKinds bch) bch testSeed 1 noQuestion) `shouldReturn` Right [ForeignFunds Bip44OfBitcoin 0 1 50000]
      windows <- readIORef asked
      map (take 1) windows `shouldBe` (map keyHashOn <$> [[externalAddr 0], [externalAddr 2], [internalAddr 0], [account1Addr]])

    it "asks nothing on the test networks of Bitcoin Cash, whose coin type is that of the test networks of Bitcoin" $ do
      asked <- newIORef []
      let store = notingBalanceRequests asked (toStore (emptyStore {fakeBalances = [Store.Balance (keyHashOn (externalAddr 0)) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)]}))
      runExceptT (foreignFunds smallGap store (networkForeignKinds bchTest3) bchTest3 testSeed 1 noQuestion) `shouldReturn` Right []
      readIORef asked `shouldReturn` []

    it "fails when the store fails" $
      runExceptT (foreignFunds smallGap ((toStore emptyStore) {storeBalances = \_ -> throwError "The store is down"}) (networkForeignKinds btc) btc testSeed 1 noQuestion)
        `shouldReturn` Left "The store is down"

    it "asks on the chains of an account of a kind hw does not hold, named by its path and its network" $ do
      store <- everyAddressUsed
      runExceptT (foreignFunds cfg store (networkForeignKinds btc) btc testSeed 1 stopLooking)
        `shouldReturn` Left (failureBecause Declined "The store reports used addresses as far as 1000 on the receiving chain of the account /49'/0'/0' of the seed on btc, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time.")

    -- The store reports the bip49 accounts 0 to 19 of the seed paid at
    -- their first receiving address
    it "asks whether to go on after 20 accounts of a kind the store reports paid, as for the portfolios of the seed, and stops when the answer is no" $ do
      let firstAddrs = firstAddrsOfWrappedAccounts 20
      runExceptT (foreignFunds cfg (toStore (paidStore [(addr, 1000) | addr <- firstAddrs])) (networkForeignKinds btc) btc testSeed 1 stopLooking)
        `shouldReturn` Left (failureBecause Declined "The store reports payments to 20 accounts of the seed on btc, as far as the account /49'/0'/19'. The search stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time.")

  -- The addresses of the bip44 accounts of Bitcoin are the Bitcoin
  -- addresses of the seed: the server of bch learns them by the search
  describe "The kinds of accounts hw does not hold that recover searches" $ do
    let servers btcHost bchHost = withNetworkHost btc btcHost (withNetworkHost bch bchHost newConfig)
        at = ServedBy . ServerAt
        public = at "https://api.haskoin.com/bch/"
        searched = ([Bip44OfBitcoin], [])
        leftOut = ([], [Bip44OfBitcoin])

    it "include the bip44 accounts of Bitcoin on bch when the server of bch is the indexer of hw" $
      recoverForeignKinds (servers (at "https://api.haskoin.com/btc/") (ServedBy LocalIndexer)) False bch `shouldBe` searched

    it "include them when btc and bch have one server, at two paths" $
      recoverForeignKinds (servers (at "https://api.haskoin.com/btc/") public) False bch `shouldBe` searched

    it "leave them out when the server of bch has another name than the server of btc" $
      recoverForeignKinds (servers (at "https://btc.example.com/") (at "https://bch.example.com/")) False bch `shouldBe` leftOut

    it "leave them out when the server of bch has another port than the server of btc" $
      recoverForeignKinds (servers (at "http://127.0.0.1:3001/btc/") (at "http://127.0.0.1:3002/bch/")) False bch `shouldBe` leftOut

    it "leave them out when btc has no server" $
      recoverForeignKinds (servers OfflineNetwork public) False bch `shouldBe` leftOut

    it "leave them out when btc is hidden" $
      recoverForeignKinds (servers HiddenNetwork public) False bch `shouldBe` leftOut

    -- The indexer of hw is on this computer, the server of bch is not
    it "leave them out when btc has the indexer of hw and bch a server" $
      recoverForeignKinds (servers (ServedBy LocalIndexer) public) False bch `shouldBe` leftOut

    it "include them with --bitcoin-accounts though the server of bch is not the server of btc" $
      recoverForeignKinds (servers (at "https://btc.example.com/") (at "https://bch.example.com/")) True bch `shouldBe` searched

    it "include bip49 and bip86 on btc whatever the server of bch is" $
      recoverForeignKinds (servers (at "https://btc.example.com/") (at "https://bch.example.com/")) False btc `shouldBe` ([Bip49, Bip86], [])

    -- Its coin type is that of the test networks of Bitcoin
    it "are none on bchtest4, with servers apart" $
      recoverForeignKinds (withNetworkHost bchTest4 (at "https://bch.example.com/") (servers (at "https://btc.example.com/") OfflineNetwork)) False bchTest4 `shouldBe` ([], [])

  describe "Watching the gap of addresses" $ do
    -- A gap of 3 instead of the default 20: on each chain, the sync looks
    -- at the three addresses past the last used one. The account has its
    -- first receiving address, which was never paid.
    let smallGap = cfg {configGap = 3}
        watchWith store pool = sync smallGap (toStore store) pool Incremental noQuestion

    it "finds a payment to an address past the ones generated, and generates up to it" $
      inDatabaseE $ do
        pool <- account
        res <- watchWith (paidStore [(externalAddr 2, 50000)]) pool
        liftIO $ syncResNewAddrs res `shouldBe` 2
        addressCounts pool Bip44 `dbShouldBeE` (3, 0)
        (fmap snd <$> poolAddressPath pool (externalAddr 2)) `dbShouldBeE` Just (legacyPath (Deriv :/ idx 0 :/ idx 2))
        summaries pool `dbShouldBeE` [(Just (paidStoreId 1 (externalAddr 2) 50000), Store.BlockRef 800000 1, 50000)]
        coins pool `dbShouldBeE` [OutPoint (paidStoreId 1 (externalAddr 2) 50000) 0]
        balances pool `dbShouldBeE` (50000, 0, 1)

    it "keeps looking while it finds a used address within the gap of the one before" $
      inDatabaseE $ do
        pool <- account
        res <- watchWith (paidStore [(externalAddr 2, 20000), (externalAddr 5, 30000)]) pool
        liftIO $ syncResNewAddrs res `shouldBe` 5
        addressCounts pool Bip44 `dbShouldBeE` (6, 0)
        summaries pool
          `dbShouldBeE` [ (Just (paidStoreId 1 (externalAddr 2) 20000), Store.BlockRef 800000 1, 20000),
                          (Just (paidStoreId 2 (externalAddr 5) 30000), Store.BlockRef 800000 2, 30000)
                        ]
        balances pool `dbShouldBeE` (50000, 0, 2)

    -- Addresses 0, 1 and 2 were never used: three in a row, the gap. The
    -- account has address 0, and that does not move the gap further.
    it "counts the gap from the last used address, not from the last address the account has" $
      inDatabaseE $ do
        pool <- account
        res <- watchWith (paidStore [(externalAddr 3, 50000)]) pool
        liftIO $ syncResNewAddrs res `shouldBe` 0
        addressCounts pool Bip44 `dbShouldBeE` (1, 0)
        summaries pool `dbShouldBeE` []
        balances pool `dbShouldBeE` (0, 0, 0)

    -- The chain paid 40000 to address 0 and 60000 to address 4, with
    -- three unused addresses between them: the gap. One wallet gave out
    -- address 0 before the payments, and the other gave out none.
    it "finds the same payments on a wallet that gave out an address and on one that gave out none" $ do
      let foundBy wallet = inDatabaseE $ do
            pool <- wallet
            _ <- watchWith (paidStore [(externalAddr 0, 40000), (externalAddr 4, 60000)]) pool
            addressCounts pool Bip44 `dbShouldBeE` (1, 0)
            balances pool `dbShouldBeE` (40000, 0, 1)
      foundBy account
      foundBy testPool

    -- The account has addresses 0 to 5, none of them paid at the last
    -- sync. The chain then paid address 5, which the account has, and
    -- address 7, one unused address after it.
    it "counts the gap from an address of the account paid since the last sync, in the same sync" $
      inDatabaseE $ do
        pool <- account
        replicateM_ 5 $ nextAddress pool
        res <- watchWith (paidStore [(externalAddr 5, 20000), (externalAddr 7, 30000)]) pool
        liftIO $ syncResNewAddrs res `shouldBe` 2
        addressCounts pool Bip44 `dbShouldBeE` (8, 0)
        balances pool `dbShouldBeE` (50000, 0, 2)

    -- The first sync finds address 2 used. The second one asks about the
    -- three receiving addresses after it.
    it "asks only about the addresses past the last used one it knows" $
      inDatabaseE $ do
        pool <- account
        let store = toStore (paidStore [(externalAddr 2, 50000)])
        _ <- sync smallGap store pool Incremental noQuestion
        asked <- liftIO $ newIORef []
        _ <- sync smallGap (notingBalanceRequests asked store) pool Incremental noQuestion
        liftIO $ (take 1 <$> readIORef asked) `shouldReturn` [take 3 (drop 3 externalAddrs)]

    it "finds change made by another wallet of the same seed" $
      inDatabaseE $ do
        pool <- account
        res <- watchWith (paidStore [(internalAddr 1, 10000)]) pool
        liftIO $ syncResNewAddrs res `shouldBe` 2
        addressCounts pool Bip44 `dbShouldBeE` (1, 2)
        summaries pool `dbShouldBeE` [(Just (paidStoreId 1 (internalAddr 1) 10000), Store.BlockRef 800000 1, 10000)]
        balances pool `dbShouldBeE` (10000, 0, 1)
        -- /1/0 was never used: it is the next change address
        (dBAddressIndex <$> changeAddress cfg pool Bip44) `dbShouldBeE` 0

    -- The bip44 account has one receiving address, never paid, and the
    -- bip84 account none: the gap of each of the four chains from its
    -- start, then the balance of the one address the pool has
    it "asks about the gap of each chain of both accounts once when nothing is in it" $
      inDatabaseE $ do
        pool <- account
        asked <- liftIO $ newIORef []
        _ <- sync smallGap (notingBalanceRequests asked (toStore emptyStore)) pool Incremental noQuestion
        liftIO $
          readIORef asked
            `shouldReturn` [ take 3 externalAddrs,
                             take 3 internalAddrs,
                             map segwitExternalAddr [0, 1, 2],
                             map segwitInternalAddr [0, 1, 2],
                             [externalAddr 0]
                           ]

    -- The second receiving address of the bip84 account, of which the
    -- portfolio has generated none
    it "finds a payment to an address of the bip84 account past the ones generated, and generates up to it" $
      inDatabaseE $ do
        pool <- account
        res <- watchWith (paidStore [(segwitExternalAddr 1, 30000)]) pool
        liftIO $ syncResNewAddrs res `shouldBe` 2
        addressCounts pool Bip84 `dbShouldBeE` (2, 0)
        (fmap snd <$> poolAddressPath pool (segwitExternalAddr 1)) `dbShouldBeE` Just (segwitPath (Deriv :/ idx 0 :/ idx 1))
        balances pool `dbShouldBeE` (30000, 0, 1)

    -- The store reports every address used, as one that lies does: the
    -- sync asks before it generates a thousand addresses, and a no leaves
    -- the account as it was
    it "asks before generating a thousand addresses the store reports used past the ones an account has, naming the account, and generates none when the answer is no" $
      inDatabaseE $ do
        pool <- account
        store <- everyAddressUsed
        asked <- liftIO $ newIORef []
        lift $
          -- The scan has asked about the addresses 0 to 1001: 1001 past
          -- the one the account has
          dbShouldFailWith "The store reports used addresses as far as 1001 past the 1 receiving address the bip44 account of portfolio0 on btc has, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time." $
            sync smallGap store pool Incremental (answering asked 0)
        liftIO $ readIORef asked `shouldReturn` ["The store reports used addresses as far as 1001 past the 1 receiving address the bip44 account of portfolio0 on btc has, and more beyond."]
        addressCounts pool Bip44 `dbShouldBeE` (1, 0)

  describe "Choosing the transactions to fetch" $ do
    -- The store lists the payment of 50000 to an address as transaction 1
    -- in block 800000; the wallet stores a balance with a transaction count
    let payment = Store.TxRef (Store.BlockRef 800000 1) (fakeTxHash 1)
        listing addr count refs = (Store.Balance addr (Satoshi 50000) (Satoshi 0) 1 count (Satoshi 50000), refs)
        stored addr count = Map.fromList [(addr, AddressBalance 50000 0 1 count 50000)]
        knownIn block = Map.fromList [(fakeTxHash 1, block)]

    it "fetches a listed transaction it does not know" $
      transactionsToFetch Map.empty (stored (externalAddr 0) 1) [listing (externalAddr 0) 1 [payment]]
        `shouldBe` [fakeTxHash 1]

    it "leaves alone a known transaction listed in its block" $
      transactionsToFetch (knownIn (Store.BlockRef 800000 1)) (stored (externalAddr 0) 1) [listing (externalAddr 0) 1 [payment]]
        `shouldBe` []

    it "fetches a known transaction again when it moved to another block" $
      transactionsToFetch (knownIn (Store.BlockRef 800001 3)) (stored (externalAddr 0) 1) [listing (externalAddr 0) 1 [payment]]
        `shouldBe` [fakeTxHash 1]

    it "fetches the unconfirmed transactions again, listed or not" $
      transactionsToFetch (knownIn (Store.MemRef 1700000000)) Map.empty []
        `shouldBe` [fakeTxHash 1]

    it "fetches every transaction of an address that has transactions for the first time" $
      -- The known payment also paid this address, which its summary does
      -- not show yet: it is rebuilt along with the new transaction
      transactionsToFetch (knownIn (Store.BlockRef 800000 1)) (stored (externalAddr 1) 0) [listing (externalAddr 1) 2 [payment, Store.TxRef (Store.BlockRef 800001 1) (fakeTxHash 3)]]
        `shouldMatchList` [fakeTxHash 1, fakeTxHash 3]

    it "names a transaction once when two addresses list it" $
      transactionsToFetch Map.empty (stored (externalAddr 0) 1 <> stored (externalAddr 1) 1) [listing (externalAddr 0) 1 [payment], listing (externalAddr 1) 1 [payment]]
        `shouldBe` [fakeTxHash 1]

  describe "Telling the dead transactions" $ do
    -- Two known transactions; the store still lists the second
    let known = Set.fromList [fakeTxHash 1, fakeTxHash 2]
        returned = incomingTx (fakeTxHash 1) (Store.BlockRef 800000 1) (externalAddr 0) 50000
        listedRef = Store.TxRef (Store.BlockRef 800001 1) (fakeTxHash 2)

    it "counts a fetched transaction the store reports deleted as dead" $
      deadTransactions False known [fakeTxHash 1] (aliveIds [replaced returned]) [listedRef] `shouldBe` [fakeTxHash 1]

    it "counts a fetched transaction the store does not return as dead" $
      deadTransactions False known [fakeTxHash 1] (aliveIds []) [listedRef] `shouldBe` [fakeTxHash 1]

    it "leaves alone a transaction the store returns alive" $
      deadTransactions False known [fakeTxHash 1] (aliveIds [returned]) [listedRef] `shouldBe` []

    it "ignores a fetched transaction it never knew" $
      deadTransactions False known [fakeTxHash 9] (aliveIds []) [listedRef] `shouldBe` []

    it "counts a known transaction no address lists any more as dead, when the sync looked at every address only" $ do
      deadTransactions True known [] (aliveIds []) [listedRef] `shouldBe` [fakeTxHash 1]
      deadTransactions False known [] (aliveIds []) [listedRef] `shouldBe` []

  describe "Telling answers of the store that do not agree" $ do
    -- The listing of the first receiving address names transaction 1, in
    -- the mempool. The sync asks for transactions 1 and 2: the second is
    -- one that the pool holds unconfirmed, and that no listing names.
    let listedRef = Store.TxRef (Store.MemRef 0) (fakeTxHash 1)
        balance = Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 50000) 1 1 (Satoshi 50000)
        listings = [(balance, [listedRef])]

    it "takes the transactions for agreeing with the listings when the store returns alive each one listed" $
      returnedAsListed [listedRef] [fakeTxHash 1, fakeTxHash 2] (Set.fromList [fakeTxHash 1, fakeTxHash 2]) `shouldBe` Right ()

    it "refuses a transaction that a listing names and that the store does not return alive" $
      returnedAsListed [listedRef] [fakeTxHash 1, fakeTxHash 2] (Set.fromList [fakeTxHash 2]) `shouldBe` Left (ListedNotReturned (fakeTxHash 1))

    -- The store lost it before this sync: the sync marks it dead
    it "does not refuse a transaction that is gone and that no listing names" $
      returnedAsListed [listedRef] [fakeTxHash 1, fakeTxHash 2] (Set.fromList [fakeTxHash 1]) `shouldBe` Right ()

    it "takes a coin for agreeing with the listings when the listing of its address names its transaction" $
      coinsAsListed listings [storeCoin (fakeTxHash 1, 0) Nothing (externalAddr 0) 50000] `shouldBe` Right ()

    it "refuses a coin of a transaction that the listing of its address does not name" $
      coinsAsListed listings [storeCoin (fakeTxHash 3, 0) Nothing (externalAddr 0) 50000] `shouldBe` Left (CoinNotListed (OutPoint (fakeTxHash 3) 0))

    it "takes a coin for agreeing with the live transactions when none in the mempool spends it" $
      coinsUnspent (Map.fromList [(OutPoint (fakeTxHash 1) 1, fakeTxHash 2)]) [storeCoin (fakeTxHash 1, 0) Nothing (externalAddr 0) 50000] `shouldBe` Right ()

    it "refuses a coin that a live transaction in the mempool spends" $
      coinsUnspent (Map.fromList [(OutPoint (fakeTxHash 1) 0, fakeTxHash 2)]) [storeCoin (fakeTxHash 1, 0) Nothing (externalAddr 0) 50000] `shouldBe` Left (CoinSpent (OutPoint (fakeTxHash 1) 0) (fakeTxHash 2))

    -- A block came with the payment of 50000
    it "takes a balance for unchanged when its amount went from unconfirmed to confirmed" $
      balancesUnchanged [balance] [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)] `shouldBe` Right ()

    -- The address received 60000 and spent 10000
    it "refuses a balance that received more, though it holds the same amount" $
      balancesUnchanged [balance] [Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 50000) 1 1 (Satoshi 60000)] `shouldBe` Left (BalanceChanged "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj")

    -- The listing of another address names the transaction
    it "refuses a coin at an address that has no listing" $
      coinsAsListed listings [storeCoin (fakeTxHash 1, 1) Nothing (externalAddr 1) 50000] `shouldBe` Left (CoinNotListed (OutPoint (fakeTxHash 1) 1))

  -- The payment spends the coin of the first receiving address and gives
  -- its change to the first change address
  describe "The addresses that a sync counted without a transaction" $ do
    let receiving = Set.fromList [externalAddr 0]
        change = Set.fromList [internalAddr 0]
        both = receiving <> change

    it "are none when the sync looks at every address of the portfolio that a new transaction has" $
      missedAddresses Set.empty both Set.empty (fakeTxHash 2) spendSummary `shouldBe` Set.empty

    it "are those of the portfolio that a new transaction has and that the sync does not look at" $ do
      missedAddresses Set.empty receiving Set.empty (fakeTxHash 2) spendSummary `shouldBe` change
      missedAddresses Set.empty change Set.empty (fakeTxHash 2) spendSummary `shouldBe` receiving

    it "are none for a transaction that the portfolio had before the sync" $
      missedAddresses (Set.fromList [fakeTxHash 2]) receiving Set.empty (fakeTxHash 2) spendSummary `shouldBe` Set.empty

    -- The payment pays 40000 to otherAddr 0. An address found unused that
    -- it does not pay says nothing.
    it "are those that the scan found unused and that a new transaction pays" $
      missedAddresses Set.empty both (Set.fromList [otherAddr 0, otherAddr 1]) (fakeTxHash 2) spendSummary `shouldBe` Set.fromList [otherAddr 0]

    it "had the balance that the store gave, or nothing when the scan found them unused" $ do
      let held = Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)
          untouched = Store.Balance (externalAddr 1) (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000)
      countedBefore [held, untouched] (Set.fromList [externalAddr 0, internalAddr 0])
        `shouldBe` [held, Store.Balance (internalAddr 0) (Satoshi 0) (Satoshi 0) 0 0 (Satoshi 0)]

  describe "The balances to update" $ do
    -- externalAddr 0 holds 50000 as stored; externalAddr 1 was empty and
    -- the store now reports 30000 unconfirmed
    let stored = Map.fromList [(externalAddr 0, AddressBalance 50000 0 1 1 50000), (externalAddr 1, AddressBalance 0 0 0 0 0)]
        unchanged = Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)
        paid = Store.Balance (externalAddr 1) (Satoshi 0) (Satoshi 30000) 1 1 (Satoshi 30000)

    it "are the addresses whose balance the store reports changed" $
      balancesToLookAt Set.empty [unchanged, paid] stored `shouldBe` [paid]

    it "include an address a transaction in the mempool touches, though its balance did not change" $
      balancesToLookAt (Set.fromList [externalAddr 0]) [unchanged, paid] stored `shouldBe` [unchanged, paid]

    it "are refused when the store answered about other addresses than asked, more or fewer" $ do
      answeredAbout [externalAddr 0, externalAddr 1] [unchanged] `shouldBe` Left "The store answered about other addresses than the ones asked"
      answeredAbout [externalAddr 0] [unchanged, paid] `shouldBe` Left "The store answered about other addresses than the ones asked"
      answeredAbout [externalAddr 0, externalAddr 1] [paid, unchanged] `shouldBe` Right ()

  describe "Asking the store in parallel" $ do
    it "answers in the order asked, even when later questions finish first" $ do
      -- Question 1 takes 25 milliseconds, question 5 takes 5
      let slowQuestion n = liftIO (threadDelay ((6 - n) * 5000)) >> return n
      answers <- runExceptT $ inParallel 3 [slowQuestion n | n <- [1 .. 5 :: Int]]
      answers `shouldBe` Right [1, 2, 3, 4, 5]

    it "asks at most the given number of questions at a time" $ do
      running <- newIORef (0 :: Int)
      most <- newIORef (0 :: Int)
      -- No question is answered before three are asked at once
      threeAsked <- newEmptyMVar
      let countedQuestion = liftIO $ do
            now <- atomicModifyIORef' running $ \n -> (n + 1, n + 1)
            atomicModifyIORef' most $ \m -> (max m now, ())
            when (now == 3) $ void (tryPutMVar threeAsked ())
            readMVar threeAsked
            atomicModifyIORef' running $ \n -> (n - 1, ())
      _ <- unlessHung . runExceptT $ inParallel 3 $ replicate 7 countedQuestion
      readIORef most `shouldReturn` 3

    it "fails with the first failed question" $ do
      answers <-
        runExceptT $
          inParallel 2 [return 1, throwError "The store is down", throwError "Not this one", return (4 :: Int)]
      answers `shouldBe` Left "The store is down"

{- The stores -}

-- | The coin of a payment: output 0 of the transaction, at the given block
coinOf :: TxHash -> Maybe Natural -> Address n -> Natural -> Store.Unspent n
coinOf tid = coinAt tid 0

-- | The coin of an output of a transaction, at the given block
coinAt :: TxHash -> Word32 -> Maybe Natural -> Address n -> Natural -> Store.Unspent n
coinAt tid index = storeCoin (tid, index)

-- | The id of a payment from another wallet ('fundingTx') that pays the
-- outputs given: the hash of its raw transaction. A store lists every
-- transaction under its hash, and the sync checks the raw transaction of
-- each coin against it.
fundingId :: (HwNetwork n) => Word8 -> [(Address n, Natural)] -> TxHash
fundingId n = txHash . fundingTx n

-- | The ids of the payments of the stores below, from other wallets, each
-- named by what it pays: transaction 2 pays externalAddr 0 50000 in
-- 'sameAmountReplacedStore'; transactions 2, 3, 4, 6, 7 and 9 pay
-- externalAddr 0 30000 and 20000, externalAddr 1 10000, externalAddr 0
-- 40000, 10000 and 5000, and 15000, in the stores of the two payments
sameAmountId, paid30000Id, paid20000Id, oldPaymentId, paid40000Id, unconfirmed10000Id, unconfirmed5000Id, rivalId :: TxHash
sameAmountId = fundingId 2 [(externalAddr 0, 50000)]
paid30000Id = fundingId 2 [(externalAddr 0, 30000)]
paid20000Id = fundingId 3 [(externalAddr 0, 20000)]
oldPaymentId = fundingId 4 [(externalAddr 1, 10000)]
paid40000Id = fundingId 6 [(externalAddr 0, 40000)]
unconfirmed10000Id = fundingId 6 [(externalAddr 0, 10000)]
unconfirmed5000Id = fundingId 7 [(externalAddr 0, 5000)]
rivalId = fundingId 9 [(externalAddr 0, 15000)]

-- | The ids of the payments of the other stores below: transaction 5 of
-- 'payoutStore', transaction 2 of 'twoWalletsStore', transaction 1 of
-- 'cashPaymentStore', transaction 2 of 'bothAccountsStore', of
-- 'movedToSegwitStore' and transaction 3 of 'spentTogetherStore', and
-- transaction 7 of 'testnet4Store'
payoutId, secondWalletPaymentId, cashPaymentId, segwitPaymentId, movedToSegwitId, spentTogetherId, testnet4PaymentId :: TxHash
payoutId = fundingId 5 [(externalAddr 0, 30000), (externalAddr 1, 20000)]
secondWalletPaymentId = fundingId 2 [(externalAddr2, 30000)]
cashPaymentId = fundingId 1 [(bchExternalAddr, 50000)]
segwitPaymentId = fundingId 2 [(segwitExternalAddr 0, 30000)]
movedToSegwitId = fundingId 2 [(segwitExternalAddr 0, 49000)]
spentTogetherId = fundingId 3 [(otherAddr 0, 70000), (internalAddr 0, 9000)]
testnet4PaymentId = fundingId 7 [(testnetExternalAddr1, 30000)]

-- | externalAddr 0 paid 50000 by transaction 1, confirmed at height
-- 800000, listed under the hash of its raw transaction ('realPaymentId')
paymentStore :: FakeStore 'Btc
paymentStore =
  FakeStore
    { fakeBest = blockAt 800002 1,
      fakeBlocks = [blockAt 800002 1],
      fakeLatestBlocks = [],
      fakeBlockTxs = [],
      fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)],
      fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.BlockRef 800000 1) realPaymentId])],
      fakeTransactions = [incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000],
      fakeUnspents = [coinOf realPaymentId (Just 800000) (externalAddr 0) 50000],
      fakeRawTransactions = [(realPaymentId, realPaymentTx)]
    }

-- | The same payment, still in the mempool
mempoolStore :: FakeStore 'Btc
mempoolStore =
  paymentStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 50000) 1 1 (Satoshi 50000)],
      fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.MemRef 1700000000) realPaymentId])],
      fakeTransactions = [incomingTx realPaymentId (Store.MemRef 1700000000) (externalAddr 0) 50000],
      fakeUnspents = [coinOf realPaymentId Nothing (externalAddr 0) 50000]
    }

-- | The payment replaced: the store still has it, marked as deleted, and
-- the address is back to nothing
replacedStore :: FakeStore 'Btc
replacedStore =
  paymentStore
    { fakeBalances = [],
      fakeTxRefs = [],
      fakeTransactions = [replaced $ incomingTx realPaymentId (Store.MemRef 1700000000) (externalAddr 0) 50000],
      fakeUnspents = []
    }

-- | The payment dropped from the mempool and forgotten by the store
forgottenStore :: FakeStore 'Btc
forgottenStore =
  replacedStore {fakeTransactions = []}

-- | The payment of 'mempoolStore' replaced by transaction 2, which pays
-- externalAddr 0 the same 50000 and is in the mempool too. The store
-- still has transaction 1, marked as deleted, and the balance of the
-- address is the one 'mempoolStore' reports.
sameAmountReplacedStore :: FakeStore 'Btc
sameAmountReplacedStore =
  mempoolStore
    { fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.MemRef 1700000100) sameAmountId])],
      fakeTransactions =
        [ replaced $ incomingTx realPaymentId (Store.MemRef 1700000000) (externalAddr 0) 50000,
          incomingTx sameAmountId (Store.MemRef 1700000100) (externalAddr 0) 50000
        ],
      fakeUnspents = [coinOf sameAmountId Nothing (externalAddr 0) 50000],
      fakeRawTransactions = [(sameAmountId, fundingTx 2 [(externalAddr 0, 50000)])]
    }

-- | The payment of 'mempoolStore' confirmed in block 800000 after all, and
-- the replacement of 'sameAmountReplacedStore' gone from the store. The
-- store took the payment in again from the block, dated 1700003700.
replacementLostStore :: FakeStore 'Btc
replacementLostStore =
  paymentStore
    { fakeTransactions = [seenAt 1700003700 (incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000)]
    }

-- | The coin of 'paymentStore' spent in the mempool by a transaction that
-- pays otherAddr 0 49000 with a fee of 1000, and no change
mempoolSpentStore :: FakeStore 'Btc
mempoolSpentStore =
  paymentStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000)],
      fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.MemRef 1700000000) (txHash (coinSpendTx 49000)), paymentRef])],
      fakeTransactions = paymentStore.fakeTransactions <> [mempoolSpending 49000 1700000000],
      fakeUnspents = []
    }
  where
    paymentRef = Store.TxRef (Store.BlockRef 800000 1) realPaymentId

-- | That spending replaced by another one, which spends the same coin and
-- pays otherAddr 0 48000 with a fee of 2000. The store still has the
-- first spending, marked as deleted, and the balance of externalAddr 0 is
-- the one 'mempoolSpentStore' reports.
spendingReplacedStore :: FakeStore 'Btc
spendingReplacedStore =
  mempoolSpentStore
    { fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.MemRef 1700000100) (txHash (coinSpendTx 48000)), paymentRef])],
      fakeTransactions =
        paymentStore.fakeTransactions
          <> [replaced (mempoolSpending 49000 1700000000), mempoolSpending 48000 1700000100]
    }
  where
    paymentRef = Store.TxRef (Store.BlockRef 800000 1) realPaymentId

-- | The raw transaction that spends the coin of 'paymentStore' to pay
-- otherAddr 0 the amount given, with no change: the rest of the 50000 is
-- its fee
coinSpendTx :: Natural -> Tx 'Btc
coinSpendTx paid = spendingTx [(realPaymentId, 0)] [(otherAddr 0, paid)]

-- | The transaction of 'coinSpendTx' as the store reports it, in the
-- mempool since the given time, under the hash of its raw transaction
mempoolSpending :: Natural -> Word64 -> Store.Transaction 'Btc
mempoolSpending paid time =
  storeTx (txHash (coinSpendTx paid)) (Store.MemRef time) [inputFrom (realPaymentId, 0) (externalAddr 0) 50000] [outputTo (otherAddr 0) (fromIntegral paid)] (50000 - fromIntegral paid)

-- | externalAddr 0 paid 30000 by transaction 2 at height 800001 and 20000
-- by transaction 3 at height 800002
twoPaymentsStore :: FakeStore 'Btc
twoPaymentsStore =
  FakeStore
    { fakeBest = blockAt 800002 1,
      fakeBlocks = [blockAt 800002 1],
      fakeLatestBlocks = [],
      fakeBlockTxs = [],
      fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 2 2 (Satoshi 50000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.BlockRef 800002 1) paid20000Id,
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        [ incomingTx paid30000Id (Store.BlockRef 800001 1) (externalAddr 0) 30000,
          incomingTx paid20000Id (Store.BlockRef 800002 1) (externalAddr 0) 20000
        ],
      fakeUnspents =
        [ coinOf paid30000Id (Just 800001) (externalAddr 0) 30000,
          coinOf paid20000Id (Just 800002) (externalAddr 0) 20000
        ],
      fakeRawTransactions =
        [ (paid30000Id, fundingTx 2 [(externalAddr 0, 30000)]),
          (paid20000Id, fundingTx 3 [(externalAddr 0, 20000)])
        ]
    }

-- | The two payments, and externalAddr 1 paid 10000 by transaction 4 long
-- ago, at height 700000
oldPaymentStore :: FakeStore 'Btc
oldPaymentStore =
  twoPaymentsStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 2 2 (Satoshi 50000),
          Store.Balance (externalAddr 1) (Satoshi 10000) (Satoshi 0) 1 1 (Satoshi 10000)
        ],
      fakeTxRefs =
        fakeTxRefs twoPaymentsStore
          <> [(externalAddr 1, [Store.TxRef (Store.BlockRef 700000 1) oldPaymentId])],
      fakeTransactions =
        fakeTransactions twoPaymentsStore
          <> [incomingTx oldPaymentId (Store.BlockRef 700000 1) (externalAddr 1) 10000],
      fakeUnspents =
        fakeUnspents twoPaymentsStore
          <> [coinOf oldPaymentId (Just 700000) (externalAddr 1) 10000],
      fakeRawTransactions =
        fakeRawTransactions twoPaymentsStore
          <> [(oldPaymentId, fundingTx 4 [(externalAddr 1, 10000)])]
    }

-- | The old payment of 10000 to externalAddr 1 at a place between the two
-- payments: in block 800001, after the one of 30000
latePaymentStore :: FakeStore 'Btc
latePaymentStore =
  oldPaymentStore
    { fakeTxRefs =
        fakeTxRefs twoPaymentsStore
          <> [(externalAddr 1, [Store.TxRef lateBlock oldPaymentId])],
      fakeTransactions =
        fakeTransactions twoPaymentsStore
          <> [incomingTx oldPaymentId lateBlock (externalAddr 1) 10000]
    }
  where
    lateBlock = Store.BlockRef 800001 5

-- | The two payments, with transaction 6 between them: 40000 in block
-- 800001, after the one of 30000
threePaymentsStore :: FakeStore 'Btc
threePaymentsStore =
  twoPaymentsStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 90000) (Satoshi 0) 3 3 (Satoshi 90000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.BlockRef 800002 1) paid20000Id,
              Store.TxRef (Store.BlockRef 800001 5) paid40000Id,
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        fakeTransactions twoPaymentsStore
          <> [incomingTx paid40000Id (Store.BlockRef 800001 5) (externalAddr 0) 40000],
      fakeUnspents =
        fakeUnspents twoPaymentsStore
          <> [coinOf paid40000Id (Just 800001) (externalAddr 0) 40000],
      fakeRawTransactions =
        fakeRawTransactions twoPaymentsStore
          <> [(paid40000Id, fundingTx 6 [(externalAddr 0, 40000)])]
    }

-- | After a reorganisation that left transaction 6 out of the chain, and
-- kept the other two
middleLeftOutStore :: FakeStore 'Btc
middleLeftOutStore =
  twoPaymentsStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800002 9, blockAt 800003 7]
    }

-- | After a reorganisation that sent transaction 6 back to the mempool
backInMempoolStore :: FakeStore 'Btc
backInMempoolStore =
  threePaymentsStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800002 9, blockAt 800003 7],
      fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 40000) 3 3 (Satoshi 90000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.MemRef 1700000000) paid40000Id,
              Store.TxRef (Store.BlockRef 800002 1) paid20000Id,
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        fakeTransactions twoPaymentsStore
          <> [incomingTx paid40000Id (Store.MemRef 1700000000) (externalAddr 0) 40000],
      fakeUnspents =
        fakeUnspents twoPaymentsStore
          <> [coinOf paid40000Id Nothing (externalAddr 0) 40000]
    }

-- | The two payments, with transaction 8 spending the coin of the 20000 on
-- another wallet, 19000 and a fee of 1000, in the block of that payment
spentPaymentStore :: FakeStore 'Btc
spentPaymentStore =
  twoPaymentsStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 30000) (Satoshi 0) 1 3 (Satoshi 50000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.BlockRef 800002 5) (fakeTxHash 8),
              Store.TxRef (Store.BlockRef 800002 1) paid20000Id,
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        fakeTransactions twoPaymentsStore
          <> [spendingStoreTx (fakeTxHash 8) (Store.BlockRef 800002 5) (paid20000Id, 0) (externalAddr 0) [(otherAddr 0, 19000)]],
      fakeUnspents = [coinOf paid30000Id (Just 800001) (externalAddr 0) 30000]
    }

-- | 'spentPaymentStore' with the block in another order: the spending,
-- transaction 8, at position 1, and the payment it spends, transaction 3,
-- at position 5
spentBeforePaidStore :: FakeStore 'Btc
spentBeforePaidStore =
  spentPaymentStore
    { fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.BlockRef 800002 5) paid20000Id,
              Store.TxRef (Store.BlockRef 800002 1) (fakeTxHash 8),
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        [ incomingTx paid30000Id (Store.BlockRef 800001 1) (externalAddr 0) 30000,
          incomingTx paid20000Id (Store.BlockRef 800002 5) (externalAddr 0) 20000,
          spendingStoreTx (fakeTxHash 8) (Store.BlockRef 800002 1) (paid20000Id, 0) (externalAddr 0) [(otherAddr 0, 19000)]
        ]
    }

-- | After a reorganisation that put transaction 9, a payment of 15000, in
-- the place of the payment of 20000
rivalStore :: FakeStore 'Btc
rivalStore =
  leftOutStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 45000) (Satoshi 0) 2 2 (Satoshi 45000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.BlockRef 800002 1) rivalId,
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        fakeTransactions leftOutStore
          <> [incomingTx rivalId (Store.BlockRef 800002 1) (externalAddr 0) 15000],
      fakeUnspents =
        fakeUnspents leftOutStore
          <> [coinOf rivalId (Just 800002) (externalAddr 0) 15000],
      fakeRawTransactions =
        fakeRawTransactions twoPaymentsStore
          <> [(rivalId, fundingTx 9 [(externalAddr 0, 15000)])]
    }

-- | After a reorganisation that moved the payment of 20000 within its
-- block, with the balances unchanged
oneMovedStore :: FakeStore 'Btc
oneMovedStore =
  twoPaymentsStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800002 9, blockAt 800003 7],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.BlockRef 800002 4) paid20000Id,
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        [ incomingTx paid30000Id (Store.BlockRef 800001 1) (externalAddr 0) 30000,
          incomingTx paid20000Id (Store.BlockRef 800002 4) (externalAddr 0) 20000
        ]
    }

-- | The two payments and two unconfirmed ones: transaction 6 pays 10000,
-- then transaction 7 pays 5000
twoUnconfirmedStore :: FakeStore 'Btc
twoUnconfirmedStore =
  twoPaymentsStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 15000) 4 4 (Satoshi 65000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.MemRef 1700000100) unconfirmed5000Id,
              Store.TxRef (Store.MemRef 1700000000) unconfirmed10000Id,
              Store.TxRef (Store.BlockRef 800002 1) paid20000Id,
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        fakeTransactions twoPaymentsStore
          <> [ incomingTx unconfirmed10000Id (Store.MemRef 1700000000) (externalAddr 0) 10000,
               incomingTx unconfirmed5000Id (Store.MemRef 1700000100) (externalAddr 0) 5000
             ],
      fakeUnspents =
        fakeUnspents twoPaymentsStore
          <> [ coinOf unconfirmed10000Id Nothing (externalAddr 0) 10000,
               coinOf unconfirmed5000Id Nothing (externalAddr 0) 5000
             ],
      fakeRawTransactions =
        fakeRawTransactions twoPaymentsStore
          <> [ (unconfirmed10000Id, fundingTx 6 [(externalAddr 0, 10000)]),
               (unconfirmed5000Id, fundingTx 7 [(externalAddr 0, 5000)])
             ]
    }

-- | The unconfirmed transaction 6 replaced: the store still has it, marked
-- as deleted, and the address has lost its 10000
oneReplacedStore :: FakeStore 'Btc
oneReplacedStore =
  twoUnconfirmedStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 5000) 3 3 (Satoshi 55000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.MemRef 1700000100) unconfirmed5000Id,
              Store.TxRef (Store.BlockRef 800002 1) paid20000Id,
              Store.TxRef (Store.BlockRef 800001 1) paid30000Id
            ]
          )
        ],
      fakeTransactions =
        fakeTransactions twoPaymentsStore
          <> [ replaced $ incomingTx unconfirmed10000Id (Store.MemRef 1700000000) (externalAddr 0) 10000,
               incomingTx unconfirmed5000Id (Store.MemRef 1700000100) (externalAddr 0) 5000
             ],
      fakeUnspents =
        fakeUnspents twoPaymentsStore
          <> [coinOf unconfirmed5000Id Nothing (externalAddr 0) 5000]
    }

-- | Transaction 5 paid 30000 to externalAddr 0 and 20000 to externalAddr 1,
-- confirmed at height 800000, while the wallet knows externalAddr 0 only
payoutStore :: FakeStore 'Btc
payoutStore =
  FakeStore
    { fakeBest = blockAt 800002 1,
      fakeBlocks = [blockAt 800002 1],
      fakeLatestBlocks = [],
      fakeBlockTxs = [],
      fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000)],
      fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.BlockRef 800000 1) payoutId])],
      fakeTransactions = [payoutTx payoutId (Store.BlockRef 800000 1) [(externalAddr 0, 30000), (externalAddr 1, 20000)]],
      fakeUnspents = [coinAt payoutId 0 (Just 800000) (externalAddr 0) 30000],
      fakeRawTransactions = [(payoutId, fundingTx 5 [(externalAddr 0, 30000), (externalAddr 1, 20000)])]
    }

-- | The same store once the wallet asks about externalAddr 1 as well
payoutSeenStore :: FakeStore 'Btc
payoutSeenStore =
  payoutStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000),
          Store.Balance (externalAddr 1) (Satoshi 20000) (Satoshi 0) 1 1 (Satoshi 20000)
        ],
      fakeTxRefs =
        [ (externalAddr 0, [Store.TxRef (Store.BlockRef 800000 1) payoutId]),
          (externalAddr 1, [Store.TxRef (Store.BlockRef 800000 1) payoutId])
        ],
      fakeUnspents =
        [ coinAt payoutId 0 (Just 800000) (externalAddr 0) 30000,
          coinAt payoutId 1 (Just 800000) (externalAddr 1) 20000
        ]
    }

-- | After a reorganisation: the block at height 800002 is another one, the
-- chain is one block longer, and transaction 1 sits in block 800001 at
-- position 3 with the balances unchanged
movedStore :: FakeStore 'Btc
movedStore =
  paymentStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800002 9, blockAt 800003 7],
      fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.BlockRef 800001 3) realPaymentId])],
      fakeTransactions = [incomingTx realPaymentId (Store.BlockRef 800001 3) (externalAddr 0) 50000],
      fakeUnspents = [coinOf realPaymentId (Just 800001) (externalAddr 0) 50000]
    }

-- | After a reorganisation that left transaction 3 out of the chain
leftOutStore :: FakeStore 'Btc
leftOutStore =
  twoPaymentsStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800002 9, blockAt 800003 7],
      fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000)],
      fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.BlockRef 800001 1) paid30000Id])],
      fakeTransactions = [incomingTx paid30000Id (Store.BlockRef 800001 1) (externalAddr 0) 30000],
      fakeUnspents = [coinOf paid30000Id (Just 800001) (externalAddr 0) 30000]
    }

-- | The store, answering that the answer is too large to a question
-- about more transactions than the number given
tooLargeOver :: Int -> Store n -> Store n
tooLargeOver most store =
  store
    { storeTransactions = \tids ->
        if length tids > most then throwError (TxsTooLarge tooLargeMessage) else storeTransactions store tids
    }

-- | The message of an answer of the store that passes 64 MiB
tooLargeMessage :: String
tooLargeMessage = "The store at http://store.test/ sent an answer of more than 64 MiB, which hw does not read"

-- | externalAddr 0 paid 1000 by each of the given number of transactions,
-- all in block 800000
manyCoinsStore :: Word8 -> FakeStore 'Btc
manyCoinsStore count =
  FakeStore
    { fakeBest = blockAt 800002 1,
      fakeBlocks = [blockAt 800002 1],
      fakeLatestBlocks = [],
      fakeBlockTxs = [],
      fakeBalances = [Store.Balance (externalAddr 0) (Satoshi (1000 * total)) (Satoshi 0) total total (Satoshi (1000 * total))],
      fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.BlockRef 800000 (fromIntegral i)) (paymentId i) | i <- indexes])],
      fakeTransactions = [incomingTx (paymentId i) (Store.BlockRef 800000 (fromIntegral i)) (externalAddr 0) 1000 | i <- indexes],
      fakeUnspents = [coinOf (paymentId i) (Just 800000) (externalAddr 0) 1000 | i <- indexes],
      fakeRawTransactions = [(paymentId i, fundingTx i [(externalAddr 0, 1000)]) | i <- indexes]
    }
  where
    indexes = [1 .. count]
    total = fromIntegral count
    paymentId i = fundingId i [(externalAddr 0, 1000)]

-- | externalAddr 0 to externalAddr 6 each paid 1000, by transactions 1 to
-- 7 in block 800000: more addresses to list than the sync asks about at a
-- time
sevenAddressesStore :: FakeStore 'Btc
sevenAddressesStore =
  FakeStore
    { fakeBest = blockAt 800002 1,
      fakeBlocks = [blockAt 800002 1],
      fakeLatestBlocks = [],
      fakeBlockTxs = [],
      fakeBalances = [Store.Balance addr (Satoshi 1000) (Satoshi 0) 1 1 (Satoshi 1000) | (_, addr) <- payments],
      fakeTxRefs = [(addr, [Store.TxRef (Store.BlockRef 800000 (fromIntegral i)) (fundingId i [(addr, 1000)])]) | (i, addr) <- payments],
      fakeTransactions = [incomingTx (fundingId i [(addr, 1000)]) (Store.BlockRef 800000 (fromIntegral i)) addr 1000 | (i, addr) <- payments],
      fakeUnspents = [coinOf (fundingId i [(addr, 1000)]) (Just 800000) addr 1000 | (i, addr) <- payments],
      fakeRawTransactions = [(fundingId i [(addr, 1000)], fundingTx i [(addr, 1000)]) | (i, addr) <- payments]
    }
  where
    -- Transaction i paid externalAddr (i - 1)
    payments = [(i, externalAddr (fromIntegral i - 1)) | i <- [1 .. 7 :: Word8]]

-- | The raw transaction of the payment of 50000 to externalAddr 0, and
-- its hash: the id a real store lists the payment under
realPaymentTx :: Tx 'Btc
realPaymentTx = fundingTx 1 [(externalAddr 0, 50000)]

realPaymentId :: TxHash
realPaymentId = txHash realPaymentTx

-- | After a reorganisation that left the payment of 'paymentStore' out
-- of the chain for good. Block 800002 of the first chain is off the main
-- chain, and the store has nothing of the payment: a store forgets a
-- transaction that a reorganisation replaced.
realPaymentGoneStore :: FakeStore 'Btc
realPaymentGoneStore =
  emptyStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [outOfMain (blockAt 800002 1), blockAt 800002 9, blockAt 800003 7]
    }
  where
    outOfMain (Store.BlockData h _ w hd z wt t o f s) = Store.BlockData h False w hd z wt t o f s

-- | The raw transaction of a payout of 50000 to externalAddr 0 and 30000
-- to externalAddr 1, and its hash
realPayoutTx :: Tx 'Btc
realPayoutTx = fundingTx 2 [(externalAddr 0, 50000), (externalAddr 1, 30000)]

realPayoutId :: TxHash
realPayoutId = txHash realPayoutTx

-- | The payout listed under the hash of its raw transaction, confirmed at
-- height 800000, both coins unspent
realPayoutStore :: FakeStore 'Btc
realPayoutStore =
  emptyStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000),
          Store.Balance (externalAddr 1) (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000)
        ],
      fakeTxRefs = [(externalAddr 0, [payoutRef]), (externalAddr 1, [payoutRef])],
      fakeTransactions = [realPayout],
      fakeUnspents =
        [ coinAt tid 0 (Just 800000) (externalAddr 0) 50000,
          coinAt tid 1 (Just 800000) (externalAddr 1) 30000
        ],
      fakeRawTransactions = [(tid, realPayoutTx)]
    }
  where
    tid = realPayoutId
    payoutRef = Store.TxRef (Store.BlockRef 800000 1) tid
    realPayout = payoutTx tid (Store.BlockRef 800000 1) [(externalAddr 0, 50000), (externalAddr 1, 30000)]

-- | The payout with its first coin spent by transaction 8, at height 800001
realPayoutFirstSpentStore :: FakeStore 'Btc
realPayoutFirstSpentStore =
  realPayoutStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000),
          Store.Balance (externalAddr 1) (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000)
        ],
      fakeTxRefs = [(externalAddr 0, [spendRef 8, payoutRef]), (externalAddr 1, [payoutRef])],
      fakeTransactions =
        realPayoutStore.fakeTransactions
          <> [spendingStoreTx (fakeTxHash 8) (Store.BlockRef 800001 1) (tid, 0) (externalAddr 0) [(otherAddr 1, 49000)]],
      fakeUnspents = [coinAt tid 1 (Just 800000) (externalAddr 1) 30000]
    }
  where
    tid = realPayoutId
    payoutRef = Store.TxRef (Store.BlockRef 800000 1) tid
    spendRef n = Store.TxRef (Store.BlockRef 800001 1) (fakeTxHash n)

-- | The payout with both coins spent, by transactions 8 and 9, at height
-- 800001
realPayoutAllSpentStore :: FakeStore 'Btc
realPayoutAllSpentStore =
  realPayoutFirstSpentStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000),
          Store.Balance (externalAddr 1) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 30000)
        ],
      fakeTxRefs = [(externalAddr 0, [spendRef 8, payoutRef]), (externalAddr 1, [spendRef 9, payoutRef])],
      fakeTransactions =
        realPayoutFirstSpentStore.fakeTransactions
          <> [spendingStoreTx (fakeTxHash 9) (Store.BlockRef 800001 1) (tid, 1) (externalAddr 1) [(otherAddr 1, 29000)]],
      fakeUnspents = []
    }
  where
    tid = realPayoutId
    payoutRef = Store.TxRef (Store.BlockRef 800000 1) tid
    spendRef n = Store.TxRef (Store.BlockRef 800001 1) (fakeTxHash n)

-- | The wallet's own payment from the coin of 'paymentStore', signed:
-- 40000 to otherAddr 0 and 9000 of change to internalAddr 0, 1000 of fee
changeSpendTx :: Tx 'Btc
changeSpendTx =
  txSignDataTx $
    signedByWallet $
      TxSignData
        (spendingTx [(realPaymentId, 0)] [(otherAddr 0, 40000), (internalAddr 0, 9000)])
        [realPaymentTx]
        [legacyPath (Deriv :/ idx 0 :/ idx 0)]
        [legacyPath (Deriv :/ idx 1 :/ idx 0)]
        Nothing
        Nothing
        []
        noLabel

-- | The wallet's own payment from the change of 'changeSpendTx', signed:
-- 8000 of its 9000 to otherAddr 1, and 1000 of fee
changeSpentAgainTx :: Tx 'Btc
changeSpentAgainTx =
  txSignDataTx $
    signedByWallet $
      TxSignData
        (spendingTx [(txHash changeSpendTx, 1)] [(otherAddr 1, 8000)])
        [changeSpendTx]
        [legacyPath (Deriv :/ idx 1 :/ idx 0)]
        []
        Nothing
        Nothing
        []
        noLabel

-- | The chain of 'paymentStore', for a store that serves a chain
-- ('chainStore'): the payment of 50000 to externalAddr 0 in block 800000,
-- under the best block 800002, and an empty mempool
realPaymentChain :: Chain
realPaymentChain = Chain 800002 [(realPaymentTx, Just 800000)]

-- | The payment of 'paymentStore' spent by 'changeSpendTx', confirmed
-- at height 800001: the coin is gone, the change is a coin at internalAddr 0
changeSpentStore :: FakeStore 'Btc
changeSpentStore =
  paymentStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000),
          Store.Balance (internalAddr 0) (Satoshi 9000) (Satoshi 0) 1 1 (Satoshi 9000)
        ],
      fakeTxRefs =
        [ (externalAddr 0, [spendRef, paymentRef]),
          (internalAddr 0, [spendRef])
        ],
      fakeTransactions =
        [ incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000,
          spendingStoreTx spend (Store.BlockRef 800001 1) (realPaymentId, 0) (externalAddr 0) [(otherAddr 0, 40000), (internalAddr 0, 9000)]
        ],
      fakeUnspents = [coinAt spend 1 (Just 800001) (internalAddr 0) 9000],
      fakeRawTransactions = [(realPaymentId, realPaymentTx), (spend, changeSpendTx)]
    }
  where
    spend = txHash changeSpendTx
    spendRef = Store.TxRef (Store.BlockRef 800001 1) spend
    paymentRef = Store.TxRef (Store.BlockRef 800000 1) realPaymentId

-- | A payment of 50000 to externalAddr 0 of the test wallet, as transaction
-- 1 at height 800000, and one of 30000 to the first address of the second
-- wallet, as transaction 2 at height 800001
twoWalletsStore :: FakeStore 'Btc
twoWalletsStore =
  emptyStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000),
          Store.Balance externalAddr2 (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000)
        ],
      fakeTxRefs =
        [ (externalAddr 0, [Store.TxRef (Store.BlockRef 800000 1) realPaymentId]),
          (externalAddr2, [Store.TxRef (Store.BlockRef 800001 1) secondWalletPaymentId])
        ],
      fakeTransactions =
        [ incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000,
          incomingTx secondWalletPaymentId (Store.BlockRef 800001 1) externalAddr2 30000
        ],
      fakeUnspents =
        [ coinOf realPaymentId (Just 800000) (externalAddr 0) 50000,
          coinOf secondWalletPaymentId (Just 800001) externalAddr2 30000
        ],
      fakeRawTransactions =
        [ (realPaymentId, fundingTx 1 [(externalAddr 0, 50000)]),
          (secondWalletPaymentId, fundingTx 2 [(externalAddr2, 30000)])
        ]
    }

-- | The payments of the two wallets after a reorganisation that moved the
-- payment of the second wallet, transaction 2, to block 800003, with the
-- balances unchanged
secondMovedStore :: FakeStore 'Btc
secondMovedStore =
  twoWalletsStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800002 9, blockAt 800003 7],
      fakeTxRefs =
        [ (externalAddr 0, [Store.TxRef (Store.BlockRef 800000 1) realPaymentId]),
          (externalAddr2, [Store.TxRef (Store.BlockRef 800003 3) secondWalletPaymentId])
        ],
      fakeTransactions =
        [ incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000,
          incomingTx secondWalletPaymentId (Store.BlockRef 800003 3) externalAddr2 30000
        ],
      fakeUnspents =
        [ coinOf realPaymentId (Just 800000) (externalAddr 0) 50000,
          coinOf secondWalletPaymentId (Just 800003) externalAddr2 30000
        ]
    }

-- | The payments of the two wallets after a reorganisation that left the
-- payment of the second wallet, transaction 2, out of the chain
secondLeftOutStore :: FakeStore 'Btc
secondLeftOutStore =
  twoWalletsStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800002 9, blockAt 800003 7],
      fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)],
      fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.BlockRef 800000 1) realPaymentId])],
      fakeTransactions = [incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000],
      fakeUnspents = [coinOf realPaymentId (Just 800000) (externalAddr 0) 50000]
    }

-- | The payments of 'twoWalletsStore' after a reorganisation that replaced
-- the block 800002 and went on to 800003. In the new block 800002, the
-- test wallet pays its 50000 to the first address of the second wallet,
-- less a fee of 1000.
paidAcrossStore :: FakeStore 'Btc
paidAcrossStore =
  twoWalletsStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800002 9, blockAt 800003 7],
      fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000),
          Store.Balance externalAddr2 (Satoshi 79000) (Satoshi 0) 2 2 (Satoshi 79000)
        ],
      fakeTxRefs =
        [ (externalAddr 0, [acrossRef, Store.TxRef (Store.BlockRef 800000 1) realPaymentId]),
          (externalAddr2, [acrossRef, Store.TxRef (Store.BlockRef 800001 1) secondWalletPaymentId])
        ],
      fakeTransactions = spendingStoreTx across (Store.BlockRef 800002 1) (realPaymentId, 0) (externalAddr 0) [(externalAddr2, 49000)] : twoWalletsStore.fakeTransactions,
      fakeUnspents =
        [ coinOf across (Just 800002) externalAddr2 49000,
          coinOf secondWalletPaymentId (Just 800001) externalAddr2 30000
        ],
      fakeRawTransactions = (across, acrossTx) : twoWalletsStore.fakeRawTransactions
    }
  where
    acrossTx = spendingTx [(realPaymentId, 0)] [(externalAddr2, 49000)]
    across = txHash acrossTx
    acrossRef = Store.TxRef (Store.BlockRef 800002 1) across

-- | A payment of 50000 to the first address of the Bitcoin Cash account,
-- as transaction 1, confirmed at height 800000
cashPaymentStore :: FakeStore 'Bch
cashPaymentStore =
  emptyStore
    { fakeBalances = [Store.Balance bchExternalAddr (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000)],
      fakeTxRefs = [(bchExternalAddr, [Store.TxRef (Store.BlockRef 800000 1) cashPaymentId])],
      fakeTransactions = [incomingTx cashPaymentId (Store.BlockRef 800000 1) bchExternalAddr 50000],
      fakeUnspents = [coinOf cashPaymentId (Just 800000) bchExternalAddr 50000],
      fakeRawTransactions = [(cashPaymentId, fundingTx 1 [(bchExternalAddr, 50000)])]
    }

-- | The payments of 'discoveredStore': the address paid, the amount, the
-- height of the block, and the raw transaction, listed under its own hash
discoveredPayments :: [(Address 'Btc, Word64, Word32, Tx 'Btc)]
discoveredPayments =
  [ (externalAddr 0, 50000, 800000, fundingTx 1 [(externalAddr 0, 50000)]),
    (externalAddr 3, 20000, 800001, fundingTx 2 [(externalAddr 3, 20000)]),
    (internalAddr 1, 10000, 800001, fundingTx 3 [(internalAddr 1, 10000)])
  ]

-- | Payments to three addresses of a bip44 account that has not generated
-- any address yet: externalAddr 0 and 3, and internalAddr 1. No two of
-- them are three unused addresses apart, so a gap of 3 finds them all.
discoveredStore :: FakeStore 'Btc
discoveredStore =
  emptyStore
    { fakeBalances = [Store.Balance addr (Satoshi amount) (Satoshi 0) 1 1 (Satoshi amount) | (addr, amount, _, _) <- paid],
      fakeTxRefs = [(addr, [Store.TxRef (Store.BlockRef height 1) (txHash tx)]) | (addr, _, height, tx) <- paid],
      fakeTransactions = [incomingTx (txHash tx) (Store.BlockRef height 1) addr amount | (addr, amount, height, tx) <- paid],
      fakeUnspents = [coinOf (txHash tx) (Just (fromIntegral height)) addr (fromIntegral amount) | (addr, amount, height, tx) <- paid],
      fakeRawTransactions = [(txHash tx, tx) | (_, _, _, tx) <- paid]
    }
  where
    paid = discoveredPayments

-- | Payments of the given amounts to the given addresses, one transaction
-- each, numbered from 1, all confirmed in block 800000, each listed under
-- the hash of its raw transaction ('paidStoreId')
paidStore :: (HwNetwork n) => [(Address n, Word64)] -> FakeStore n
paidStore paid =
  emptyStore
    { fakeBalances = [Store.Balance addr (Satoshi amount) (Satoshi 0) 1 1 (Satoshi amount) | (addr, amount, _) <- numbered],
      fakeTxRefs = [(addr, [Store.TxRef (Store.BlockRef 800000 (fromIntegral n)) (paidStoreId n addr amount)]) | (addr, amount, n) <- numbered],
      fakeTransactions = [incomingTx (paidStoreId n addr amount) (Store.BlockRef 800000 (fromIntegral n)) addr amount | (addr, amount, n) <- numbered],
      fakeUnspents = [coinOf (paidStoreId n addr amount) (Just 800000) addr (fromIntegral amount) | (addr, amount, n) <- numbered],
      fakeRawTransactions = [(paidStoreId n addr amount, fundingTx n [(addr, fromIntegral amount)]) | (addr, amount, n) <- numbered]
    }
  where
    numbered = [(addr, amount, n) | ((addr, amount), n) <- zip paid [1 :: Word8 ..]]

-- | The stores of hw over one chain that every network shares: 'paidStore'
-- on each, with the addresses of that network that have the hashes given.
-- Bitcoin Cash has no SegWit address, and its store leaves such a payment
-- out.
paidEverywhere :: [(Address 'Btc, Word64)] -> Stores
paidEverywhere paid = Stores $ \_ -> toStore (paidStore [(there, amount) | (addr, amount) <- paid, Right there <- [scriptToAddressBS (addressScript addr)]])

-- | The stores of hw, empty on every network, noting every list of
-- addresses whose balances one of them is asked for: each address as the
-- one of Bitcoin with its hash
notingEverywhere :: IORef [[Address 'Btc]] -> Stores
notingEverywhere asked = Stores $ \_ -> (toStore emptyStore) {storeBalances = \addrs -> liftIO (modifyIORef asked (<> [map asBitcoin addrs])) >> return []}

-- | The stores of hw for a test on Bitcoin and Bitcoin Cash: the store of
-- each, in this order
bitcoinAndCash :: Store 'Btc -> Store 'Bch -> Stores
bitcoinAndCash onBitcoin onCash = storeAmong bch onCash (btcStores onBitcoin)

-- | The id of payment n of 'paidStore', which pays the address the amount
paidStoreId :: (HwNetwork n) => Word8 -> Address n -> Word64 -> TxHash
paidStoreId n addr amount = fundingId n [(addr, fromIntegral amount)]

-- | A store that lists the coin of the payment but has no raw transaction
-- for it
noRawStore :: FakeStore 'Btc
noRawStore = paymentStore {fakeRawTransactions = []}

-- | A store that counts two coins for the address but lists one
fewerCoinsStore :: FakeStore 'Btc
fewerCoinsStore =
  paymentStore {fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 2 1 (Satoshi 50000)]}

-- | A store that counts two transactions for the address but lists one
fewerTxsStore :: FakeStore 'Btc
fewerTxsStore =
  paymentStore {fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 2 (Satoshi 50000)]}

-- | The coin of 'pendingTx': 51000 paid to externalAddr 0
pendingParent :: Tx 'Btc
pendingParent = fundingTx 9 [(externalAddr 0, 51000)]

-- | A transaction of ours, signed and waiting to be sent: it moves the coin
-- of 'pendingParent' back to externalAddr 0, for a fee of 1000
pendingTx :: Tx 'Btc
pendingTx =
  txSignDataTx $
    signedByWallet $
      TxSignData
        (spendingTx [(txHash pendingParent, 0)] [(externalAddr 0, 50000)])
        [pendingParent]
        [legacyPath (Deriv :/ idx 0 :/ idx 0)]
        [legacyPath (Deriv :/ idx 0 :/ idx 0)]
        Nothing
        Nothing
        []
        noLabel

-- | The coin of 'paymentStore' spent to otherAddr 0, with its signing
-- data as the wallet keeps it, signed
signedSpend :: TxSignData 'Btc
signedSpend = signedByWallet unsignedSpend

unsignedSpend :: TxSignData 'Btc
unsignedSpend =
  TxSignData
    (spendingTx [(realPaymentId, 0)] [(otherAddr 0, 40000)])
    [realPaymentTx]
    [legacyPath (Deriv :/ idx 0 :/ idx 0)]
    []
    (Just 10)
    Nothing
    []
    noLabel

-- | The payment of 'paymentStore' spent by somebody else's transaction
-- 8, confirmed at height 800001: the coin is gone, and the store names
-- transaction 8 as the spender of the payment's output
spentElsewhereStore :: FakeStore 'Btc
spentElsewhereStore =
  paymentStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.BlockRef 800001 1) (fakeTxHash 8),
              Store.TxRef (Store.BlockRef 800000 1) realPaymentId
            ]
          )
        ],
      fakeTransactions =
        [ withSpender 0 (fakeTxHash 8, 0) $ incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000,
          spendingStoreTx (fakeTxHash 8) (Store.BlockRef 800001 1) (realPaymentId, 0) (externalAddr 0) [(otherAddr 1, 49000)]
        ],
      fakeUnspents = []
    }

-- | The pending transaction has reached the store
-- | The payment of 'paymentStore' spent by the transaction of
-- 'signedSpend' under another id, 9, confirmed at height 800001: a miner
-- re-encoded its signatures. Its inputs and outputs are those of the
-- transaction the wallet signed, and so is its nosigHash.
malleatedStore :: FakeStore 'Btc
malleatedStore =
  paymentStore
    { fakeBalances = [Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000)],
      fakeTxRefs =
        [ ( externalAddr 0,
            [ Store.TxRef (Store.BlockRef 800001 1) (fakeTxHash 9),
              Store.TxRef (Store.BlockRef 800000 1) realPaymentId
            ]
          )
        ],
      fakeTransactions =
        [ withSpender 0 (fakeTxHash 9, 0) $ incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000,
          storeTx (fakeTxHash 9) (Store.BlockRef 800001 1) [inputFrom (realPaymentId, 0) (externalAddr 0) 50000] [outputTo (otherAddr 0) 40000] 10000
        ],
      fakeUnspents = []
    }

-- | The coin of 'paymentStore' swept by the other portfolio, portfolio
-- 0 of the second test wallet, to its first receiving address, less a fee
-- of 1000
sweepToOther :: TxSignData 'Btc
sweepToOther =
  TxSignData (spendingTx [(realPaymentId, 0)] [(externalAddr2, 49000)]) [realPaymentTx] [] [legacyPath (Deriv :/ idx 0 :/ idx 0)] Nothing Nothing [] noLabel

-- | A payment of 10000 to somebody else's address, otherAddr 3: a coin
-- outside the wallet whose key the user holds, on a paper wallet for
-- instance
outsidePayment :: Tx 'Btc
outsidePayment = fundingTx 9 [(otherAddr 3, 10000)]

-- | The sweep of that coin to the first receiving address of the account,
-- less a fee of 1000
outsideSweep :: TxSignData 'Btc
outsideSweep =
  TxSignData (spendingTx [(txHash outsidePayment, 0)] [(externalAddr 0, 9000)]) [outsidePayment] [] [legacyPath (Deriv :/ idx 0 :/ idx 0)] Nothing Nothing [] noLabel

-- | A store that knows the payment to otherAddr 3, its coin unspent, and
-- nothing of the account
outsideStore :: FakeStore 'Btc
outsideStore = emptyStore {fakeTransactions = [incomingTx (txHash outsidePayment) (Store.BlockRef 800000 2) (otherAddr 3) 10000]}

-- | The same store once somebody else's transaction 8 spent that coin
outsideSpentStore :: FakeStore 'Btc
outsideSpentStore = emptyStore {fakeTransactions = withSpender 0 (fakeTxHash 8, 0) <$> outsideStore.fakeTransactions}

sentStore :: FakeStore 'Btc
sentStore =
  mempoolStore
    { fakeTxRefs = [(externalAddr 0, [Store.TxRef (Store.MemRef 1700000000) sent])],
      fakeTransactions = [incomingTx sent (Store.MemRef 1700000000) (externalAddr 0) 50000],
      fakeUnspents = [coinOf sent Nothing (externalAddr 0) 50000],
      fakeRawTransactions = [(sent, pendingTx)]
    }
  where
    sent = txHash pendingTx

{- The two accounts of a pool -}

-- | externalAddr 0, of the bip44 account, paid 50000 by transaction 1 at
-- height 800000, and segwitExternalAddr 0, of the bip84 account, paid
-- 30000 by transaction 2 at height 800001
bothAccountsStore :: FakeStore 'Btc
bothAccountsStore =
  emptyStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 50000) (Satoshi 0) 1 1 (Satoshi 50000),
          Store.Balance (segwitExternalAddr 0) (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000)
        ],
      fakeTxRefs =
        [ (externalAddr 0, [Store.TxRef (Store.BlockRef 800000 1) realPaymentId]),
          (segwitExternalAddr 0, [Store.TxRef (Store.BlockRef 800001 1) segwitPaymentId])
        ],
      fakeTransactions =
        [ incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000,
          incomingTx segwitPaymentId (Store.BlockRef 800001 1) (segwitExternalAddr 0) 30000
        ],
      fakeUnspents =
        [ coinOf realPaymentId (Just 800000) (externalAddr 0) 50000,
          coinOf segwitPaymentId (Just 800001) (segwitExternalAddr 0) 30000
        ],
      fakeRawTransactions =
        [ (realPaymentId, fundingTx 1 [(externalAddr 0, 50000)]),
          (segwitPaymentId, fundingTx 2 [(segwitExternalAddr 0, 30000)])
        ]
    }

-- | externalAddr 0 paid 50000 by transaction 1 at height 800000, then
-- that coin moved by transaction 2, at height 800001, to
-- segwitExternalAddr 0 of the same portfolio: 49000, and a fee of 1000
movedToSegwitStore :: FakeStore 'Btc
movedToSegwitStore =
  emptyStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000),
          Store.Balance (segwitExternalAddr 0) (Satoshi 49000) (Satoshi 0) 1 1 (Satoshi 49000)
        ],
      fakeTxRefs =
        [ (externalAddr 0, [moveRef, paymentRef]),
          (segwitExternalAddr 0, [moveRef])
        ],
      fakeTransactions =
        [ incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000,
          spendingStoreTx movedToSegwitId (Store.BlockRef 800001 1) (realPaymentId, 0) (externalAddr 0) [(segwitExternalAddr 0, 49000)]
        ],
      fakeUnspents = [coinOf movedToSegwitId (Just 800001) (segwitExternalAddr 0) 49000],
      fakeRawTransactions = [(movedToSegwitId, fundingTx 2 [(segwitExternalAddr 0, 49000)])]
    }
  where
    paymentRef = Store.TxRef (Store.BlockRef 800000 1) realPaymentId
    moveRef = Store.TxRef (Store.BlockRef 800001 1) movedToSegwitId

-- | externalAddr 0 paid 50000 by transaction 1 and segwitExternalAddr 0
-- paid 30000 by transaction 2, at height 800000, then both coins spent
-- together by transaction 3, at height 800001: 70000 to otherAddr 0, 9000
-- of change to internalAddr 0, and a fee of 1000
spentTogetherStore :: FakeStore 'Btc
spentTogetherStore =
  emptyStore
    { fakeBalances =
        [ Store.Balance (externalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 50000),
          Store.Balance (segwitExternalAddr 0) (Satoshi 0) (Satoshi 0) 0 2 (Satoshi 30000),
          Store.Balance (internalAddr 0) (Satoshi 9000) (Satoshi 0) 1 1 (Satoshi 9000)
        ],
      fakeTxRefs =
        [ (externalAddr 0, [spendRef, Store.TxRef (Store.BlockRef 800000 1) realPaymentId]),
          (segwitExternalAddr 0, [spendRef, Store.TxRef (Store.BlockRef 800000 2) segwitPaymentId]),
          (internalAddr 0, [spendRef])
        ],
      fakeTransactions =
        [ incomingTx realPaymentId (Store.BlockRef 800000 1) (externalAddr 0) 50000,
          incomingTx segwitPaymentId (Store.BlockRef 800000 2) (segwitExternalAddr 0) 30000,
          storeTx
            spentTogetherId
            (Store.BlockRef 800001 1)
            [inputFrom (realPaymentId, 0) (externalAddr 0) 50000, inputFrom (segwitPaymentId, 0) (segwitExternalAddr 0) 30000]
            [outputTo (otherAddr 0) 70000, outputTo (internalAddr 0) 9000]
            1000
        ],
      fakeUnspents = [coinAt spentTogetherId 1 (Just 800001) (internalAddr 0) 9000],
      fakeRawTransactions = [(spentTogetherId, fundingTx 3 [(otherAddr 0, 70000), (internalAddr 0, 9000)])]
    }
  where
    spendRef = Store.TxRef (Store.BlockRef 800001 1) spentTogetherId

{- The test networks -}

-- | The second receiving address of the bip44 account of portfolio 0 of
-- the test wallet on a test network of Bitcoin, m/44'/1'/0'/0/1, after
-- 'testnetExternalAddr'; and the first receiving address of its bip84
-- account there, m/84'/1'/0'/0/0. Derived apart from hw with the Python
-- tool of the message-signing vectors.
testnetExternalAddr1 :: Address 'BtcTest4
testnetExternalAddr1 = testnetAddress "mudmTKxupVTdez63WtFJ8A7zZfE4xL7E3U"

testnetSegwitAddr :: Address 'BtcTest
testnetSegwitAddr = testnetAddress "tb1qjngk945r5gv9pk0ur7uqz9c6ntngkmtvknp70r"

testnetAddress :: (HwNetwork n) => Text -> Address n
testnetAddress = fromMaybe (error "testnetAddress") . textToAddr

-- | The store of btctest: 'testnetExternalAddr' paid 50000 by transaction
-- 1, confirmed at height 800000, on a chain whose best block is at 800002
testnetStore :: FakeStore 'BtcTest
testnetStore = paidStore [(testnetExternalAddr, 50000)]

-- | The id of the payment of 'testnetStore'
testnetPaymentId :: TxHash
testnetPaymentId = paidStoreId 1 testnetExternalAddr 50000

-- | The store of btctest4: 'testnetExternalAddr1' paid 30000 by
-- transaction 7, confirmed at height 800001, on a chain whose best block
-- is at 800003
testnet4Store :: FakeStore 'BtcTest4
testnet4Store =
  emptyStore
    { fakeBest = blockAt 800003 7,
      fakeBlocks = [blockAt 800003 7],
      fakeBalances = [Store.Balance testnetExternalAddr1 (Satoshi 30000) (Satoshi 0) 1 1 (Satoshi 30000)],
      fakeTxRefs = [(testnetExternalAddr1, [Store.TxRef (Store.BlockRef 800001 1) testnet4PaymentId])],
      fakeTransactions = [incomingTx testnet4PaymentId (Store.BlockRef 800001 1) testnetExternalAddr1 30000],
      fakeUnspents = [coinOf testnet4PaymentId (Just 800001) testnetExternalAddr1 30000],
      fakeRawTransactions = [(testnet4PaymentId, fundingTx 7 [(testnetExternalAddr1, 30000)])]
    }

{- The portfolios of the test seed -}

-- | The first receiving address of the accounts of other portfolios of the
-- test seed, beside 'account1Addr' and 'account2Addr': that of the bip44
-- account of portfolios 10 and 11 on Bitcoin, m/44'/0'/10'/0/0 and
-- m/44'/0'/11'/0/0, of the bip84 account of portfolio 1 on Bitcoin,
-- m/84'/0'/1'/0/0, and of the account of portfolio 1 on Bitcoin Cash,
-- m/44'/145'/1'/0/0. Derived apart from hw with the Python tool of the
-- message-signing vectors, which gave back the addresses the fixtures
-- have first.
account10Addr, account11Addr, segwitAccount1Addr :: Address 'Btc
account10Addr = testAddress "18ccscEdR1rVwmHtDuMVhARsP2iFMT9huo"
account11Addr = testAddress "1CiqZ2WTvRdFm4ZAVyNC6L2KLLE6f2UDzP"
segwitAccount1Addr = testAddress "bc1qcrfx4ynj3g2hxhft27pweevdak3600hy0d5dx3"

bchAccount1Addr :: Address 'Bch
bchAccount1Addr = fromMaybe (error "bchAccount1Addr") (textToAddr "bitcoincash:qzmlqwm7ddxtz9gftwnnpjnxzykzagj0zvp947rlyx")

{- Reading the database back -}

-- | The bip44 account of a pool
bip44Id :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) DBAccountId
bip44Id pool = fst <$> poolAccountOf pool Bip44

-- | The accounts of a pool
accountIds :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [DBAccountId]
accountIds pool = map fst <$> lift (poolAccounts pool)

-- | The summaries of the pool: transaction id, block and amount, in the
-- order of the transaction ids
summaries :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [(Maybe TxHash, Store.BlockRef, Integer)]
summaries pool = do
  txInfos <- txsAfter pool Nothing Nothing
  return $ sortOn (\(h, _, _) -> txHashToHex <$> h) [(txInfoHash t, chainBlock (chainOf t), summaryAmount (txInfoSummary t)) | t <- txInfos]

-- | The amount of each transaction alive, the lowest first
alive :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [Integer]
alive pool = sort . map (summaryAmount . txInfoSummary) . filter (not . chainDead . chainOf) <$> txsAfter pool Nothing Nothing

-- | Each transaction txs lists, newest first, with the balance after it
listedBalances :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [(Maybe TxHash, Maybe Integer)]
listedBalances pool = do
  rows <- listedTxsAfter UsualOrder pool Nothing Nothing
  return [(txInfoHash (listedTxInfo listed), listedTxBalance listed) | (listed, _) <- rows]

-- | The dead summaries of the pool, by transaction id
deadSummaries :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [Maybe TxHash]
deadSummaries pool = do
  txInfos <- txsAfter pool Nothing Nothing
  return $ sortOn (fmap txHashToHex) [txInfoHash t | t <- txInfos, chainDead (chainOf t)]

-- | The addresses of ours each summary pays, as sorted texts, in the order
-- of the transaction ids
paidAddresses :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [[Text]]
paidAddresses pool = do
  txInfos <- txsAfter pool Nothing Nothing
  return
    [ sort (map addrToText (Map.keys (summaryMyOutputs (txInfoSummary t))))
    | t <- sortOn (fmap txHashToHex . txInfoHash) txInfos
    ]

-- | The summary of a transaction of the pool
summaryOf :: (HwNetwork n) => Pool n -> TxHash -> ExceptT Failure (DB IO) (TxSummary n)
summaryOf pool tid = do
  txInfos <- txsAfter pool Nothing Nothing
  txInfoSummary <$> liftMaybe "The transaction has no summary" (find ((== Just tid) . txInfoHash) txInfos)

-- | The coins of the pool, those of every account of it, in the order of
-- their outpoints
coins :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [OutPoint]
coins pool = do
  accIds <- accountIds pool
  sortOn show . map jsonCoinOutpoint <$> coinsAfter pool accIds AllCoins Nothing Nothing

-- | The coins of one account, by its rows: each outpoint with its value,
-- in the order of the outpoints
coinsOfAccount :: DBAccountId -> ExceptT Failure (DB IO) [(OutPoint, Word64)]
coinsOfAccount accId = do
  rows <- lift $ P.selectList [DBCoinAccount P.==. accId] []
  held <- orFail $ mapM (\(P.Entity _ row) -> (,) <$> coinOutpoint row <*> pure (dBCoinValue row)) rows
  return (sortOn (show . fst) held)

-- | What the pool holds, the balances of its accounts added up: confirmed,
-- unconfirmed, and the number of coins
balances :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) (Word64, Word64, Word64)
balances pool = do
  accounts <- lift $ poolAccounts pool
  return
    ( sum (dBAccountBalanceConfirmed . snd <$> accounts),
      sum (dBAccountBalanceUnconfirmed . snd <$> accounts),
      sum (dBAccountBalanceCoins . snd <$> accounts)
    )

-- | What one account holds: confirmed, unconfirmed, and the number of
-- coins
balancesOfAccount :: DBAccountId -> ExceptT Failure (DB IO) (Word64, Word64, Word64)
balancesOfAccount accId = do
  acc <- getAccountById accId
  return (dBAccountBalanceConfirmed acc, dBAccountBalanceUnconfirmed acc, dBAccountBalanceCoins acc)

-- | How many addresses an account of a pool has generated: receiving,
-- then change
addressCounts :: (HwNetwork n) => Pool n -> AccountKind -> ExceptT Failure (DB IO) (Int, Int)
addressCounts pool kind = do
  (_, acc) <- poolAccountOf pool kind
  return (dBAccountExternal acc, dBAccountInternal acc)

-- | The balance of each address of an account that has transactions, by
-- the text of the address: confirmed, unconfirmed, and the number of coins
addressBalances :: DBAccountId -> ExceptT Failure (DB IO) [(Text, Word64, Word64, Word64)]
addressBalances accId = do
  rows <- lift $ P.selectList [DBAddressAccount P.==. accId] [P.Asc DBAddressInternal, P.Asc DBAddressIndex]
  return [(dBAddressAddress a, dBAddressBalanceConfirmed a, dBAddressBalanceUnconfirmed a, dBAddressBalanceCoins a) | P.Entity _ a <- rows, dBAddressBalanceTxs a > 0]

rawTransactionCount :: ExceptT Failure (DB IO) Int
rawTransactionCount = lift $ P.count ([] :: [P.Filter DBRawTx])

-- | The hashes of the signed pending transactions of the pool
pendingHashes :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [TxHash]
pendingHashes pool = do
  rows <- pendingTxs pool
  return [txHash (txSignDataTx (pendingTxData p)) | p <- rows, isSigned (txSignDataTx (pendingTxData p))]

-- | The accounts of the database: the index of the portfolio of each, its
-- network and its purpose, in the order hw lists them
accountsHeld :: ExceptT Failure (DB IO) [(Natural, Text, Int)]
accountsHeld =
  map (\(portfolio, _, acc) -> (portfolioIndex portfolio.portfolioRow, dBAccountNetwork acc, dBAccountPurpose acc)) <$> lift getAccounts

-- | The twelve accounts of a whole portfolio, as 'accountsHeld' reads them
twelveOf :: Natural -> [(Natural, Text, Int)]
twelveOf portfolio =
  [ (portfolio, "btc", 44),
    (portfolio, "btc", 84),
    (portfolio, "bch", 44),
    (portfolio, "btctest", 44),
    (portfolio, "btctest", 84),
    (portfolio, "btctest4", 44),
    (portfolio, "btctest4", 84),
    (portfolio, "btcreg", 44),
    (portfolio, "btcreg", 84),
    (portfolio, "bchtest3", 44),
    (portfolio, "bchtest4", 44),
    (portfolio, "bchreg", 44)
  ]

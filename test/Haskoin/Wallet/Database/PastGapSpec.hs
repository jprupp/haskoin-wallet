{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The outputs of a transaction not sent yet that a wallet recovered from
-- the mnemonic would not find: those that pay an address of the portfolio
-- further than the gap past the last address in use before it.
module Haskoin.Wallet.Database.PastGapSpec (spec) where

import Control.Monad.Except (ExceptT)
import Control.Monad.Trans (lift)
import qualified Data.ByteString as BS
import qualified Data.Bytewise.Json as Json
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust)
import qualified Data.Set as Set
import qualified Database.Persist as P
import Haskoin hiding (onChain)
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account (accountPool)
import Haskoin.Wallet.Database.Address (AddrType (..), extendChainTo, updateAddressBalances)
import Haskoin.Wallet.Database.BestBlock (SyncedBlock (..), updateSyncedBlock)
import Haskoin.Wallet.Database.PastGap
import Haskoin.Wallet.Database.TxInfo (MyOutputs (..), PastGap (..), TxInfo (..), TxSummary (..))
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Keys (AccountKind (..), keyAddress, legacyPath)
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.SignData (TxSignData (..), noLabel)
import Test.Hspec

spec :: Spec
spec = do
  beyondGapSpec
  fillPastGapSpec

{- What a scan reaches -}

-- A scan with a gap of 20 asks about the 20 addresses after the last one
-- it found in use, and about the first 20 of a chain with none in use.
beyondGapSpec :: Spec
beyondGapSpec =
  describe "The addresses of a chain that a scan does not reach" $ do
    -- 2 in use: the scan asks about 3 to 22
    it "reaches the twentieth address after the last one in use" $
      beyondGap 20 (Set.fromList [0, 1, 2]) (Set.fromList [22]) `shouldBe` []
    it "misses the twenty-first address after the last one in use" $
      beyondGap 20 (Set.fromList [0, 1, 2]) (Set.fromList [23]) `shouldBe` [(23, Just 2)]
    -- Nothing in use: the scan asks about 0 to 19
    it "reaches the index 19 of a chain with no address in use" $
      beyondGap 20 Set.empty (Set.fromList [19]) `shouldBe` []
    it "misses the index 20 of a chain with no address in use" $
      beyondGap 20 Set.empty (Set.fromList [20]) `shouldBe` [(20, Nothing)]
    -- 15 is within 20 of 2, and 30 within 20 of 15
    it "reaches an address through another that a transaction pays within the gap" $
      beyondGap 20 (Set.fromList [2]) (Set.fromList [15, 30]) `shouldBe` []
    -- 510 is within 20 of 500, which the scan never reaches
    it "misses an address near another one that it misses" $
      beyondGap 20 (Set.fromList [2]) (Set.fromList [500, 510]) `shouldBe` [(500, Just 2), (510, Just 2)]
    it "takes an address in use as reached, however far it is" $
      beyondGap 20 (Set.fromList [2, 40]) (Set.fromList [40]) `shouldBe` []
    -- 2 in use and a gap of 5: the scan asks about 3 to 7
    it "counts with the gap it is given" $
      beyondGap 5 (Set.fromList [2]) (Set.fromList [8]) `shouldBe` [(8, Just 2)]

{- The outputs of a transaction that a recovery would not find -}

fillPastGapSpec :: Spec
fillPastGapSpec =
  describe "The outputs of a transaction that a recovery would not find" $ do
    it "names change 28 addresses past the last change address in use" $
      inDatabaseE $ do
        pool <- syncedWithChangeInUse
        (txInfoPastGap <$> fillPastGap 20 pool (paying [Deriv :/ idx 1 :/ idx 30]))
          `dbShouldBeE` [PastGap (legacyPath (Deriv :/ idx 1 :/ idx 30)) (Just (Deriv :/ idx 1 :/ idx 2)) 20]

    -- /1/2 in use: a recovery asks about /1/3 to /1/22
    it "names nothing for change within the gap of the last change address in use" $
      inDatabaseE $ do
        pool <- syncedWithChangeInUse
        (txInfoPastGap <$> fillPastGap 20 pool (paying [Deriv :/ idx 1 :/ idx 22])) `dbShouldBeE` []

    it "names nothing with a gap of 50, which reaches the change" $
      inDatabaseE $ do
        pool <- syncedWithChangeInUse
        (txInfoPastGap <$> fillPastGap 50 pool (paying [Deriv :/ idx 1 :/ idx 30])) `dbShouldBeE` []

    -- The receiving chain has no address in use: a recovery asks about
    -- /0/0 to /0/19
    it "names an output to a receiving address past the gap, with no address in use before it" $
      inDatabaseE $ do
        pool <- syncedWithChangeInUse
        (txInfoPastGap <$> fillPastGap 20 pool (paying [Deriv :/ idx 0 :/ idx 25]))
          `dbShouldBeE` [PastGap (legacyPath (Deriv :/ idx 0 :/ idx 25)) Nothing 20]

    it "names nothing on a computer that never synced the portfolio" $
      inDatabaseE $ do
        pool <- withChangeInUse
        (txInfoPastGap <$> fillPastGap 20 pool (paying [Deriv :/ idx 1 :/ idx 30])) `dbShouldBeE` []

    it "names nothing for a transaction on the chain" $
      inDatabaseE $ do
        pool <- syncedWithChangeInUse
        let onChain = txOnChain (farChange [Deriv :/ idx 1 :/ idx 30]) 2 (Store.BlockRef 800001 1) 2 False ""
        (txInfoPastGap <$> fillPastGap 20 pool onChain) `dbShouldBeE` []

    -- /1/15 is within 20 of /1/2, and /1/30 within 20 of /1/15
    it "names nothing when a pending payment of the portfolio pays an address in between" $
      inDatabaseE $ do
        pool <- syncedWithChangeInUse
        lift $ P.insert_ (pendingPaying pool (Deriv :/ idx 1 :/ idx 15))
        (txInfoPastGap <$> fillPastGap 20 pool (paying [Deriv :/ idx 1 :/ idx 30])) `dbShouldBeE` []

    it "does not count a pending payment in conflict, which is never sent" $
      inDatabaseE $ do
        pool <- syncedWithChangeInUse
        lift $ P.insert_ (pendingPaying pool (Deriv :/ idx 1 :/ idx 15)) {dBPendingTxConflicted = True}
        (txInfoPastGap <$> fillPastGap 20 pool (paying [Deriv :/ idx 1 :/ idx 30]))
          `dbShouldBeE` [PastGap (legacyPath (Deriv :/ idx 1 :/ idx 30)) (Just (Deriv :/ idx 1 :/ idx 2)) 20]

    it "names nothing when the same transaction pays an address in between" $
      inDatabaseE $ do
        pool <- syncedWithChangeInUse
        (txInfoPastGap <$> fillPastGap 20 pool (paying [Deriv :/ idx 1 :/ idx 15, Deriv :/ idx 1 :/ idx 30])) `dbShouldBeE` []
  where
    -- The bip44 account of the test wallet on Bitcoin, with its change
    -- addresses /1/0, /1/1 and /1/2 paid once each, and no receiving
    -- address in use
    withChangeInUse :: ExceptT Failure (DB IO) (Pool 'Btc)
    withChangeInUse = do
      (accId, acc) <- testNewAcc
      extendChainTo accId AddrInternal 3
      lift $ updateAddressBalances accId [paidOnce (internalAddr i) 1000 | i <- [0, 1, 2]]
      return (valueOn btc (accountPool acc))
    -- The same, after a sync
    syncedWithChangeInUse = do
      pool <- withChangeInUse
      lift $ updateSyncedBlock pool (SyncedBlock (fakeBlockHash 1) 800000) 1700000000 (SyncedBlock (fakeBlockHash 0) 799900) seenTime
      return pool
    addrAt :: SoftPath -> Address 'Btc
    addrAt path = fromJust (keyAddress Bip44 (pubAt path testAccountPub))
    -- The spend of 'spendSummary', paying 9000 to each of the paths of the
    -- account
    farChange paths =
      spendSummary {summaryMyOutputs = Map.fromList [(addrAt path, MyOutputs 9000 (legacyPath path) "") | path <- paths]}
    -- That spend, held as a pending transaction
    paying = txHeldPending . farChange
    -- A pending transaction of the pool whose change is at the path
    pendingPaying pool path =
      let tx = spendingTx [(fakeTxHash 5, 0)] [(addrAt path, 9000)]
       in (pendingRow pool tx) {dBPendingTxBlob = BS.toStrict (Json.encode (TxSignData tx [] [] [legacyPath path] Nothing Nothing [] noLabel))}

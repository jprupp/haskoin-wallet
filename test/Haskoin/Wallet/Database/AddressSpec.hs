{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- | The addresses of an account: the receiving addresses that `receive`
-- gives out and the change addresses the wallet pays itself at, generated
-- along the two chains of the account within the gap of BIP44, with their
-- labels, balances and derivation paths. The account of these tests is
-- the bip44 account of portfolio 0 of the test wallet on Bitcoin, whose
-- first ten addresses of each chain are written out in
-- "Haskoin.Wallet.TestUtils". The addresses of a pool, the accounts of a
-- portfolio on one network together, are read with the type of their
-- account. An address the user types names a row once its network is
-- known, since the test networks share their keys.
module Haskoin.Wallet.Database.AddressSpec (spec) where

import Control.Monad (forM_, replicateM_)
import Control.Monad.Except (ExceptT)
import Control.Monad.Trans (lift, liftIO)
import Data.Bytewise.Json (eitherDecode, parseEither, toJSON)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Database.Persist as P
import Database.Persist.Sql (toSqlKey)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Util.Arbitrary (IdentityTests (..), JsonBox (..), defaultIdentityTests, testIdentity)
import Haskoin.Wallet.Arbitrary (arbitraryAddressBalance, arbitraryAddressView)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Portfolio (PortfolioRef (..), portfolioPool, portfolioRef)
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Keys (AccountKind (..), ForeignKind (..), PoolPath (..), foreignAddress, legacyPath, pathStep)
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Numeric.Natural (Natural)
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  receivingSpec
  changeSpec
  restoringSpec
  databaseSpec
  poolSpec
  typedSpec
  pathSpec
  derivingSpec
  jsonSpec
  -- An address and its balance read back as they were written
  testIdentity defaultIdentityTests {jsonTests = [JsonBox (arbitraryAddressView btc), JsonBox arbitraryAddressBalance]}

-- | The account of these tests
account :: ExceptT Failure (DB IO) DBAccountId
account = fst <$> testNewAcc

-- | The next index of each chain of the account: external, then internal
nextIndices :: DBAccountId -> ExceptT Failure (DB IO) (Int, Int)
nextIndices accId = do
  acc <- getAccountById accId
  return (dBAccountExternal acc, dBAccountInternal acc)

-- | The indices of a page of a chain of the account, as `addresses` lists them
listed :: DBAccountId -> AddrType -> Maybe Int -> Maybe Natural -> ExceptT Failure (DB IO) [Int]
listed accId addrType afterM countM = map dBAddressIndex <$> lift (addressesAfter accId addrType afterM countM)

-- | The indices of a page of the receiving addresses of the account, as
-- `addresses --reverse` lists them
listedReversed :: DBAccountId -> Maybe Int -> Maybe Natural -> ExceptT Failure (DB IO) [Int]
listedReversed accId afterM countM = map dBAddressIndex <$> lift (listedAddressesAfter ReverseOrder accId AddrExternal afterM countM)

-- | The index, derivation path, text, label and chain of an address
addressRow :: DBAddress -> (Int, Text, Text, Text, Bool)
addressRow a = (dBAddressIndex a, pathText (addrPath a), dBAddressAddress a, dBAddressLabel a, dBAddressInternal a)

-- | The accounts that hold some of the addresses typed, by their keys, as
-- a command finds them: each address read on the network of each account
holders :: [Text] -> ExceptT Failure (DB IO) [DBAccountId]
holders typed = map (\(_, accId, _) -> accId) <$> accountsHolding (\_ -> mapMaybe textToAddr typed)

balanceOf :: DBAddress -> AddressBalance
balanceOf a =
  AddressBalance (dBAddressBalanceConfirmed a) (dBAddressBalanceUnconfirmed a) (dBAddressBalanceCoins a) (dBAddressBalanceTxs a) (dBAddressBalanceReceived a)

-- | The row of the receiving address /0/3 of the account, labelled, paid
-- three times for 9000 in all, with 5000 confirmed and 300 unconfirmed
-- left in two coins
fixtureRow :: DBAddress
fixtureRow = DBAddress (toSqlKey 1) False 3 "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1" "Savings" 5000 300 2 3 9000 fixtureTime

-- | The same address as an answer gives it
fixtureView :: AddressView
fixtureView = AddressView False 3 "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1" "Savings" (AddressBalance 5000 300 2 3 9000) fixtureTime

receivingGap, changeGap :: String
-- No receiving address is used: the twenty after the last used one are
-- the first twenty of the chain
receivingGap = "The 20 receiving addresses bip44/0/0 to bip44/0/19 of btc await a payment. Give one of them out again with hw show PATH (hw addresses lists them), or raise gap in the configuration file"
changeGap = "The last 20 change addresses of btc bip44 are held by pending transactions: send or delete some of them, or raise gap in the configuration file"

receivingSpec :: Spec
receivingSpec =
  describe "Receiving addresses" $ do
    let cfg = newConfig
    it "gives the addresses of the external chain in order, with their labels" $
      inDatabaseE $ do
        accId <- account
        first <- genExtAddress cfg accId "Rent"
        second <- genExtAddress cfg accId ""
        liftIO $ do
          addressRow first `shouldBe` (0, "/0/0", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent", False)
          addressRow second `shouldBe` (1, "/0/1", "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "", False)
          dBAddressAccount first `shouldBe` accId
          balanceOf first `shouldBe` AddressBalance 0 0 0 0 0
        nextIndices accId `dbShouldBeE` (2, 0)

    it "refuses the twenty-first address while the first twenty await a payment, and says so" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 20 $ genExtAddress cfg accId ""
        lift $ dbShouldFailWith receivingGap $ genExtAddress cfg accId ""
        nextIndices accId `dbShouldBeE` (20, 0)

    it "refuses a second address with a gap of one, and says so of the one address" $
      inDatabaseE $ do
        accId <- account
        _ <- genExtAddress cfg {configGap = 1} accId ""
        lift $ dbShouldFailWith "The receiving address bip44/0/0 of btc awaits a payment. Give it out again with hw show bip44/0/0, or raise gap in the configuration file" $ genExtAddress cfg {configGap = 1} accId ""

    -- hw show bip44/0/0 alone would show the address of btc, the default
    -- network, which has the same path
    it "gives the command that shows the one address of bch with its network, with a gap of one" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        (accId, _) <- accountOf portfolio bch Bip44
        _ <- genExtAddress cfg {configGap = 1} accId ""
        lift $ dbShouldFailWith "The receiving address bip44/0/0 of bch awaits a payment. Give it out again with hw show bip44/0/0 --network bch, or raise gap in the configuration file" $ genExtAddress cfg {configGap = 1} accId ""

    it "gives the command that shows an address of bch with its network, with the gap of twenty" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        (accId, _) <- accountOf portfolio bch Bip44
        replicateM_ 20 $ genExtAddress cfg accId ""
        lift $ dbShouldFailWith "The 20 receiving addresses bip44/0/0 to bip44/0/19 of bch await a payment. Give one of them out again with hw show PATH --network bch (hw addresses lists them), or raise gap in the configuration file" $ genExtAddress cfg accId ""

    it "refuses a second change address with a gap of one, and says so of the one address" $
      inDatabaseE $ do
        accId <- account
        _ <- nextChangeAddress cfg {configGap = 1} accId [Deriv :/ idx 1 :/ idx 0]
        lift $ dbShouldFailWith "The last change address of btc bip44 is held by a pending transaction: send or delete it, or raise gap in the configuration file" $ nextChangeAddress cfg {configGap = 1} accId [Deriv :/ idx 1 :/ idx 0]

    -- The chain holds 1000 addresses, as after a wallet file or a server
    -- made hw generate them, and /0/2 is the last one used. A restored
    -- wallet looks at /0/3 to /0/22: the last twenty, /0/980 to /0/999,
    -- are out of its reach.
    it "names the twenty addresses after the last used one, and not the last twenty of a chain generated further" $
      inDatabaseE $ do
        accId <- account
        extendChainTo accId AddrExternal 1000
        lift $ updateAddressBalances accId [paidOnce (externalAddr 2) 5000]
        lift $ dbShouldFailWith "The 20 receiving addresses bip44/0/3 to bip44/0/22 of btc await a payment. Give one of them out again with hw show PATH (hw addresses lists them), or raise gap in the configuration file" $ genExtAddress cfg accId ""

    it "allows twenty addresses past the highest one that was paid" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 20 $ genExtAddress cfg accId ""
        lift $ updateAddressBalances accId [paidOnce (externalAddr 2) 5000, paidOnce (externalAddr 4) 1000]
        lift (highestUsedIndex accId AddrExternal) `dbShouldBeE` Just 4
        -- Addresses 5 to 24 are the twenty unused ones past it
        replicateM_ 5 $ genExtAddress cfg accId ""
        lift $ dbShouldFailWith "The 20 receiving addresses bip44/0/5 to bip44/0/24 of btc await a payment. Give one of them out again with hw show PATH (hw addresses lists them), or raise gap in the configuration file" $ genExtAddress cfg accId ""
        nextIndices accId `dbShouldBeE` (25, 0)

    it "counts an address whose coins were all spent as paid" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 20 $ genExtAddress cfg accId ""
        lift $ updateAddressBalances accId [emptied (externalAddr 9) 5000]
        lift (highestUsedIndex accId AddrExternal) `dbShouldBeE` Just 9
        (dBAddressIndex <$> genExtAddress cfg accId "") `dbShouldBeE` 20

    it "counts the gap of each chain apart from the other's" $
      inDatabaseE $ do
        -- A paid change address does not extend the receiving gap
        accId <- account
        replicateM_ 20 $ genExtAddress cfg accId ""
        _ <- nextChangeAddress cfg accId []
        lift $ updateAddressBalances accId [paidOnce (internalAddr 0) 1000]
        lift (highestUsedIndex accId AddrInternal) `dbShouldBeE` Just 0
        lift (highestUsedIndex accId AddrExternal) `dbShouldBeE` Nothing
        lift $ dbShouldFailWith receivingGap $ genExtAddress cfg accId ""
        -- Nor does a paid receiving address extend the change gap, in the
        -- account of the second wallet
        (other, _) <- testNewAcc2
        _ <- genExtAddress cfg other ""
        lift $ updateAddressBalances other [paidOnce externalAddr2 1000]
        let held = [Deriv :/ idx 1 :/ pathStep i | i <- [0 .. 19 :: Int]]
        replicateM_ 20 $ nextChangeAddress cfg other held
        lift $ dbShouldFailWith changeGap $ nextChangeAddress cfg other held

    it "labels a receiving address by its index, as receive --label does" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 3 $ genExtAddress cfg accId ""
        labelled <- setAddrLabel accId 1 "Savings"
        liftIO $ addressRow labelled `shouldBe` (1, "/0/1", "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "Savings", False)
        (map dBAddressLabel <$> lift (addressesAfter accId AddrExternal Nothing Nothing)) `dbShouldBeE` ["", "Savings", ""]

    it "refuses to label an address the account has not reached" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 3 $ genExtAddress cfg accId ""
        lift $ dbShouldFailWith "Address 3 does not exist" $ setAddrLabel accId 3 "Savings"

    it "labels receiving addresses only: the index names the external chain" $
      inDatabaseE $ do
        accId <- account
        _ <- nextChangeAddress cfg accId []
        _ <- genExtAddress cfg accId ""
        _ <- setAddrLabel accId 0 "Rent"
        (map dBAddressLabel <$> lift (addressesAfter accId AddrExternal Nothing Nothing)) `dbShouldBeE` ["Rent"]
        (map dBAddressLabel <$> lift (addressesAfter accId AddrInternal Nothing Nothing)) `dbShouldBeE` [""]

    -- 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg is the receiving address /0/1
    it "labels a receiving address given by its text, as label does" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 3 $ genExtAddress cfg accId ""
        (_, _, typed) <- addressByText cfg Nothing "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg"
        labelled <- labelAddress typed "Savings"
        liftIO $ addressRow labelled `shouldBe` (1, "/0/1", "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "Savings", False)
        (map dBAddressLabel <$> lift (addressesAfter accId AddrExternal Nothing Nothing)) `dbShouldBeE` ["", "Savings", ""]

    -- 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn is the first change address
    it "refuses to label a change address given by its text" $
      inDatabaseE $ do
        accId <- account
        _ <- nextChangeAddress cfg accId []
        (_, _, typed) <- addressByText cfg Nothing "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"
        lift $ dbShouldFailWith "A change address takes no label. Only a receiving address does." $ labelAddress typed "Rent"

    it "gives a bip84 account its P2WPKH addresses, which start with bc1q, on both chains" $
      inDatabaseE $ do
        (accId, _) <- testNewSegwitAcc
        first <- genExtAddress cfg accId ""
        liftIO $ dBAddressAddress first `shouldBe` segwitExternalAddrsText !! 0
        change <- nextChangeAddress cfg accId []
        liftIO $ dBAddressAddress change `shouldBe` segwitInternalAddrsText !! 0

    it "gives a Bitcoin Cash account addresses in the cash address format" $
      inDatabaseE $ do
        (accId, _) <- testNewAccBch
        addr <- genExtAddress cfg accId ""
        liftIO $ addressRow addr `shouldBe` (0, "/0/0", "bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u", "", False)

changeSpec :: Spec
changeSpec =
  describe "Change addresses" $ do
    let cfg = newConfig
    it "gives the first change address when there is none, and the same one while nothing uses it" $
      inDatabaseE $ do
        accId <- account
        addr <- nextChangeAddress cfg accId []
        liftIO $ addressRow addr `shouldBe` (0, "/1/0", "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", "", True)
        nextChangeAddress cfg accId [] `dbShouldBeE` addr
        nextIndices accId `dbShouldBeE` (0, 1)

    it "skips a change address a pending transaction reserves, and generates the next" $
      inDatabaseE $ do
        accId <- account
        _ <- nextChangeAddress cfg accId []
        (dBAddressIndex <$> nextChangeAddress cfg accId [Deriv :/ idx 1 :/ idx 0]) `dbShouldBeE` 1
        nextIndices accId `dbShouldBeE` (0, 2)

    it "never gives again a change address paid on the chain, even once its coins are spent" $
      inDatabaseE $ do
        accId <- account
        _ <- nextChangeAddress cfg accId []
        lift $ updateAddressBalances accId [paidOnce (internalAddr 0) 11774]
        (dBAddressIndex <$> nextChangeAddress cfg accId []) `dbShouldBeE` 1
        lift $ updateAddressBalances accId [emptied (internalAddr 0) 11774]
        (dBAddressIndex <$> nextChangeAddress cfg accId []) `dbShouldBeE` 1

    it "counts an unconfirmed payment to a change address as using it" $
      inDatabaseE $ do
        accId <- account
        _ <- nextChangeAddress cfg accId []
        lift $ updateAddressBalances accId [paidInMempool (internalAddr 0) 11774]
        (dBAddressIndex <$> nextChangeAddress cfg accId []) `dbShouldBeE` 1

    it "fills the lowest unused address first, as a deleted transaction leaves one" $
      inDatabaseE $ do
        accId <- account
        -- Three change addresses: the first is paid, the other two were
        -- reserved by transactions that are gone
        _ <- nextChangeAddress cfg accId []
        _ <- nextChangeAddress cfg accId [Deriv :/ idx 1 :/ idx 0]
        _ <- nextChangeAddress cfg accId [Deriv :/ idx 1 :/ idx 0, Deriv :/ idx 1 :/ idx 1]
        lift $ updateAddressBalances accId [paidOnce (internalAddr 0) 1000]
        (dBAddressIndex <$> nextChangeAddress cfg accId []) `dbShouldBeE` 1
        (dBAddressIndex <$> nextChangeAddress cfg accId [Deriv :/ idx 1 :/ idx 2]) `dbShouldBeE` 1
        (dBAddressIndex <$> nextChangeAddress cfg accId [Deriv :/ idx 1 :/ idx 1]) `dbShouldBeE` 2
        nextIndices accId `dbShouldBeE` (0, 3)

    it "gives back a change address whose only payment the network dropped" $
      inDatabaseE $ do
        accId <- account
        _ <- nextChangeAddress cfg accId []
        lift $ updateAddressBalances accId [paidInMempool (internalAddr 0) 11774]
        (dBAddressIndex <$> nextChangeAddress cfg accId []) `dbShouldBeE` 1
        -- The store no longer counts the transaction: as BIP44 asks, an
        -- address with no transaction on the chain is unused
        lift $ updateAddressBalances accId [Store.Balance (internalAddr 0) (Satoshi 0) (Satoshi 0) 0 0 (Satoshi 0)]
        (dBAddressIndex <$> nextChangeAddress cfg accId []) `dbShouldBeE` 0

    it "refuses the twenty-first change address while pending transactions hold twenty, and says so" $
      inDatabaseE $ do
        accId <- account
        let held = [Deriv :/ idx 1 :/ pathStep i | i <- [0 .. 19 :: Int]]
        -- Every call finds its predecessors reserved and generates the next
        replicateM_ 20 $ nextChangeAddress cfg accId held
        lift $ dbShouldFailWith changeGap $ nextChangeAddress cfg accId held
        nextIndices accId `dbShouldBeE` (0, 20)

    it "allows twenty change addresses past the highest one that was paid" $
      inDatabaseE $ do
        accId <- account
        let held = [Deriv :/ idx 1 :/ pathStep i | i <- [0 .. 20 :: Int]]
        replicateM_ 20 $ nextChangeAddress cfg accId held
        lift $ updateAddressBalances accId [paidOnce (internalAddr 5) 1000]
        -- Addresses 6 to 25 are the twenty past it
        (dBAddressIndex <$> nextChangeAddress cfg accId held) `dbShouldBeE` 20

restoringSpec :: Spec
restoringSpec =
  describe "Generating the addresses a scan found used" $ do
    let cfg = newConfig
    it "generates the addresses of a chain up to an index, whatever the gap" $
      inDatabaseE $ do
        accId <- account
        extendChainTo accId AddrExternal 30
        extendChainTo accId AddrInternal 3
        listed accId AddrExternal Nothing Nothing `dbShouldBeE` [29, 28 .. 0]
        listed accId AddrInternal Nothing Nothing `dbShouldBeE` [2, 1, 0]
        lift (addressPath accId (externalAddr 9)) `dbShouldBeE` Just (Deriv :/ idx 0 :/ idx 9)
        lift (addressPath accId (internalAddr 2)) `dbShouldBeE` Just (Deriv :/ idx 1 :/ idx 2)
        nextIndices accId `dbShouldBeE` (30, 3)

    it "leaves alone a chain that already reaches the index" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 5 $ genExtAddress cfg accId ""
        extendChainTo accId AddrExternal 0
        extendChainTo accId AddrExternal 5
        nextIndices accId `dbShouldBeE` (5, 0)

    it "goes on receiving after the discovered addresses, within the gap" $
      inDatabaseE $ do
        accId <- account
        -- A discovery found address 9 used and generated up to it
        extendChainTo accId AddrExternal 10
        lift $ updateAddressBalances accId [paidOnce (externalAddr 9) 1000]
        (pathText . addrPath <$> genExtAddress cfg accId "") `dbShouldBeE` "/0/10"
        -- The discovered addresses count against the gap like the others,
        -- here in the bip84 account of the portfolio
        (accId2, _) <- testNewSegwitAcc
        extendChainTo accId2 AddrExternal 25
        lift $ dbShouldFailWith "The 20 receiving addresses bip84/0/0 to bip84/0/19 of btc await a payment. Give one of them out again with hw show PATH (hw addresses lists them), or raise gap in the configuration file" $ genExtAddress cfg accId2 ""

    it "lives with a hole in a chain, as an invalid child key leaves one" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 3 $ genExtAddress cfg accId ""
        extendChainTo accId AddrInternal 3
        -- The chains moved past index 1 but nothing was stored there
        lift $ P.delete $ DBAddressKey accId False 1
        lift $ P.delete $ DBAddressKey accId True 1
        listed accId AddrExternal Nothing Nothing `dbShouldBeE` [2, 0]
        listed accId AddrInternal Nothing Nothing `dbShouldBeE` [2, 0]
        (Map.size . fst <$> allAddressesMap btc accId) `dbShouldBeE` 4
        lift $ dbShouldFailWith "Address 1 does not exist" $ setAddrLabel accId 1 "gone"
        -- The chains go on after it, and the change skips to an address that exists
        (dBAddressIndex <$> genExtAddress cfg accId "") `dbShouldBeE` 3
        (dBAddressIndex <$> nextChangeAddress cfg accId [Deriv :/ idx 1 :/ idx 0]) `dbShouldBeE` 2
        nextIndices accId `dbShouldBeE` (4, 3)

databaseSpec :: Spec
databaseSpec =
  describe "Addresses in the database" $ do
    let cfg = newConfig
    it "stores the balances the store reports, address by address" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 2 $ genExtAddress cfg accId ""
        lift $ updateAddressBalances accId [Store.Balance (externalAddr 0) (Satoshi 5000) (Satoshi 300) 2 3 (Satoshi 9000)]
        -- An address the wallet does not have is passed over
        lift $ updateAddressBalances accId [paidOnce (otherAddr 0) 1000]
        rows <- lift $ addressesAfter accId AddrExternal Nothing Nothing
        liftIO $ map balanceOf rows `shouldBe` [AddressBalance 0 0 0 0 0, AddressBalance 5000 300 2 3 9000]

    it "sums the balances of the addresses into the account's" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 2 $ genExtAddress cfg accId ""
        _ <- nextChangeAddress cfg accId []
        lift $ updateAddressBalances accId [Store.Balance (externalAddr 1) (Satoshi 5000) (Satoshi 0) 1 1 (Satoshi 5000), Store.Balance (internalAddr 0) (Satoshi 2000) (Satoshi 700) 2 2 (Satoshi 2700)]
        acc <- lift $ updateAccountBalances accId
        liftIO $ (dBAccountBalanceConfirmed acc, dBAccountBalanceUnconfirmed acc, dBAccountBalanceCoins acc) `shouldBe` (7000, 700, 3)

    -- Five addresses asked two at a time take three queries: the account
    -- has the first three, and the last two are another wallet's. The
    -- order of the rows is the query's, so they are compared sorted.
    it "finds the addresses of an account among more than one query holds, a few at a time" $
      inDatabaseE $ do
        held <- testNewAcc
        replicateM_ 3 $ genExtAddress cfg (fst held) ""
        found <- lift $ storedAmongBy 2 [externalAddr 0, externalAddr 1, externalAddr 2, otherAddr 0, otherAddr 1] held
        liftIO $
          sort (map dBAddressAddress found)
            `shouldBe` ["1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    -- SQLite takes at most 32766 values in a query, and the first sync
    -- of a large pool asks about more addresses. The account is one value
    -- of the query too.
    it "puts no more addresses in one query than SQLite takes, with the account" $
      (inListBatch + 1) `shouldSatisfy` (<= 32766)

    it "finds an address of the wallet by its text, with its account and the portfolio of that account" $
      inDatabaseE $ do
        accId <- account
        _ <- genExtAddress cfg accId ""
        change <- nextChangeAddress cfg accId []
        (portfolio, holder, found) <- addressByText cfg Nothing "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"
        liftIO $ do
          found `shouldBe` change
          holder `shouldBe` accId
          portfolioRef portfolio `shouldBe` PortfolioRef 0 0

    it "knows no address the wallet does not have, and names it" $
      inDatabaseE $ do
        accId <- account
        _ <- genExtAddress cfg accId ""
        lift $
          dbShouldFailWith "The wallet has no address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" $
            addressByText cfg Nothing "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"

    -- bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u is the first
    -- receiving address of the account of portfolio 0 of the test wallet
    -- on Bitcoin Cash, as hw stores it. 1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ is the
    -- same address in the legacy form.
    it "finds an address of the wallet written without its prefix, or in the legacy form" $
      inDatabaseE $ do
        (cashId, _) <- testNewAccBch
        stored <- genExtAddress cfg cashId ""
        forM_ ["qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u", "1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ"] $ \written -> do
          (_, holder, found) <- addressByText cfg Nothing written
          liftIO $ do
            found `shouldBe` stored
            holder `shouldBe` cashId

    -- externalAddr2Text is the first receiving address of the second test
    -- wallet; 1JCq8Aa9 is no address of the wallet. The accounts come in
    -- the order of their wallets.
    it "finds the accounts of addresses by their text, each once, none for an address it does not have" $
      inDatabaseE $ do
        accId <- account
        (otherId, _) <- testNewAcc2
        _ <- genExtAddress cfg accId ""
        _ <- genExtAddress cfg otherId ""
        holders [externalAddr2Text, "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", externalAddr2Text]
          `dbShouldBeE` [accId, otherId]

    -- bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u is the first
    -- receiving address of the account of portfolio 0 of the test wallet
    -- on Bitcoin Cash, as hw stores it. 1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ is the
    -- same address in the legacy form.
    it "finds the account of a Bitcoin Cash address written without its prefix, or in the legacy form" $
      inDatabaseE $ do
        (cashId, _) <- testNewAccBch
        _ <- genExtAddress cfg cashId ""
        holders ["qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u"] `dbShouldBeE` [cashId]
        holders ["1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ"] `dbShouldBeE` [cashId]

    -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is the first receiving address of
    -- the account on Bitcoin, and
    -- bitcoincash:qryq64fz8ch3qcfk8twj57crv0pgt0ef353f374c3t the same
    -- address on Bitcoin Cash, which Bitcoin does not read. The account of
    -- the portfolio on Bitcoin Cash reads it, and has other keys.
    it "reads an address on the network of each account: a Bitcoin account has no Bitcoin Cash address" $
      inDatabaseE $ do
        accId <- account
        _ <- genExtAddress cfg accId ""
        holders ["bitcoincash:qryq64fz8ch3qcfk8twj57crv0pgt0ef353f374c3t"] `dbShouldBeE` []

    it "keeps those of the given addresses that have transactions" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 2 $ genExtAddress cfg accId ""
        lift $ updateAddressBalances accId [paidOnce (externalAddr 0) 1000]
        lift (usedAddresses [accId] ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"])
          `dbShouldBeE` ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    it "lists the addresses of a chain newest first, after a given one when asked" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 3 $ genExtAddress cfg accId ""
        _ <- nextChangeAddress cfg accId []
        listed accId AddrExternal Nothing Nothing `dbShouldBeE` [2, 1, 0]
        listed accId AddrExternal Nothing (Just 2) `dbShouldBeE` [2, 1]
        listed accId AddrExternal (Just 1) (Just 2) `dbShouldBeE` [0]
        listed accId AddrExternal (Just 0) Nothing `dbShouldBeE` []
        listed accId AddrInternal Nothing Nothing `dbShouldBeE` [0]

    -- Three receiving addresses, at the indices 0, 1 and 2
    it "lists the addresses of a chain from the first one with --reverse, after a given one when asked" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 3 $ genExtAddress cfg accId ""
        listedReversed accId Nothing Nothing `dbShouldBeE` [0, 1, 2]
        listedReversed accId Nothing (Just 2) `dbShouldBeE` [0, 1]
        -- After address 1 comes the newer address 2
        listedReversed accId (Just 1) (Just 2) `dbShouldBeE` [2]
        listedReversed accId (Just 2) Nothing `dbShouldBeE` []

    it "names the row of an address of the account on its chain, for --after, and refuses one of the other chain" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 2 $ genExtAddress cfg accId ""
        _ <- nextChangeAddress cfg accId []
        (dBAddressIndex <$> listedAddress btc accId AddrExternal "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg") `dbShouldBeE` 1
        lift $
          dbShouldFailWith "The address 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg is not a change address of the account" $
            listedAddress btc accId AddrInternal "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg"
        lift $
          dbShouldFailWith "The address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not a receiving address of the account" $
            listedAddress btc accId AddrExternal "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"
        lift $
          dbShouldFailWith "The address nothing is not valid on btc" $
            listedAddress btc accId AddrExternal "nothing"

    it "maps every address of the account to its path and its balance" $
      inDatabaseE $ do
        accId <- account
        replicateM_ 2 $ genExtAddress cfg accId ""
        _ <- nextChangeAddress cfg accId []
        lift $ updateAddressBalances accId [paidOnce (externalAddr 1) 5000]
        (paths, balances) <- allAddressesMap btc accId
        liftIO $ do
          paths `shouldBe` Map.fromList [(externalAddr 0, Deriv :/ idx 0 :/ idx 0), (externalAddr 1, Deriv :/ idx 0 :/ idx 1), (internalAddr 0, Deriv :/ idx 1 :/ idx 0)]
          balances
            `shouldBe` Map.fromList
              [ (externalAddr 0, AddressBalance 0 0 0 0 0),
                (externalAddr 1, AddressBalance 5000 0 1 1 5000),
                (internalAddr 0, AddressBalance 0 0 0 0 0)
              ]

    it "gives the path of an address of the account, and nothing for another account's or an outsider's" $
      inDatabaseE $ do
        accId <- account
        (otherId, _) <- testNewAcc2
        _ <- genExtAddress cfg accId ""
        _ <- nextChangeAddress cfg accId []
        _ <- genExtAddress cfg otherId ""
        lift (addressPath accId (externalAddr 0)) `dbShouldBeE` Just (Deriv :/ idx 0 :/ idx 0)
        lift (addressPath accId (internalAddr 0)) `dbShouldBeE` Just (Deriv :/ idx 1 :/ idx 0)
        lift (addressPath accId externalAddr2) `dbShouldBeE` Nothing
        lift (addressPath accId (otherAddr 0)) `dbShouldBeE` Nothing
        listed accId AddrExternal Nothing Nothing `dbShouldBeE` [0]

{- The addresses of a pool -}

-- The pool is what portfolio 0 of the test wallet holds on Bitcoin: its
-- bip44 account, with the receiving address /0/0 and the change address
-- /1/0, and its bip84 account, with the receiving address /0/0
poolSpec :: Spec
poolSpec =
  describe "The addresses of a pool" $ do
    let cfg = newConfig
        bothAccounts = do
          portfolio <- testPortfolio
          (legacyId, _) <- testNewAcc
          (segwitId, _) <- testNewSegwitAcc
          _ <- genExtAddress cfg legacyId "Rent"
          _ <- nextChangeAddress cfg legacyId []
          _ <- genExtAddress cfg segwitId "Salary"
          return (portfolioPool portfolio btc, legacyId, segwitId)
    it "are those of both of its accounts, each with the type of its account and its path there" $
      inDatabaseE $ do
        (pool, _, _) <- bothAccounts
        (fst <$> poolAddressesMap pool)
          `dbShouldBeE` Map.fromList
            [ (externalAddr 0, PoolPath Bip44 (Deriv :/ idx 0 :/ idx 0)),
              (internalAddr 0, PoolPath Bip44 (Deriv :/ idx 1 :/ idx 0)),
              (segwitExternalAddr 0, PoolPath Bip84 (Deriv :/ idx 0 :/ idx 0))
            ]

    it "come with the balance of each, whichever account has it" $
      inDatabaseE $ do
        (pool, legacyId, segwitId) <- bothAccounts
        lift $ updateAddressBalances legacyId [paidOnce (externalAddr 0) 5000]
        lift $ updateAddressBalances segwitId [paidOnce (segwitExternalAddr 0) 7000]
        (snd <$> poolAddressesMap pool)
          `dbShouldBeE` Map.fromList
            [ (externalAddr 0, AddressBalance 5000 0 1 1 5000),
              (internalAddr 0, AddressBalance 0 0 0 0 0),
              (segwitExternalAddr 0, AddressBalance 7000 0 1 1 7000)
            ]

    it "are found one by one with the account that has each, and none for an outsider's" $
      inDatabaseE $ do
        (pool, legacyId, segwitId) <- bothAccounts
        poolAddressPath pool (internalAddr 0) `dbShouldBeE` Just (legacyId, PoolPath Bip44 (Deriv :/ idx 1 :/ idx 0))
        poolAddressPath pool (segwitExternalAddr 0) `dbShouldBeE` Just (segwitId, PoolPath Bip84 (Deriv :/ idx 0 :/ idx 0))
        poolAddressPath pool (otherAddr 0) `dbShouldBeE` Nothing

    it "are kept among given addresses with their paths in the pool, once each" $
      inDatabaseE $ do
        (pool, _, _) <- bothAccounts
        poolPaths pool [externalAddr 0, otherAddr 0, externalAddr 0, segwitExternalAddr 0, internalAddr 0]
          `dbShouldBeE` Map.fromList
            [ (externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0)),
              (internalAddr 0, legacyPath (Deriv :/ idx 1 :/ idx 0)),
              (segwitExternalAddr 0, PoolPath Bip84 (Deriv :/ idx 0 :/ idx 0))
            ]

    it "give their rows, with their labels, whichever account has them" $
      inDatabaseE $ do
        (pool, _, _) <- bothAccounts
        (fmap dBAddressLabel <$> lift (poolAddressRow pool (externalAddr 0))) `dbShouldBeE` Just "Rent"
        (fmap dBAddressLabel <$> lift (poolAddressRow pool (segwitExternalAddr 0))) `dbShouldBeE` Just "Salary"
        lift (poolAddressRow pool (otherAddr 0)) `dbShouldBeE` Nothing

    it "give the rows of several addresses at once, whichever account has each, and none for an address of others" $
      inDatabaseE $ do
        (pool, _, _) <- bothAccounts
        (fmap dBAddressLabel <$> lift (poolAddressRows pool [externalAddr 0, otherAddr 0, segwitExternalAddr 0]))
          `dbShouldBeE` Map.fromList [(externalAddr 0, "Rent"), (segwitExternalAddr 0, "Salary")]

    it "tell an address of the pool from any other" $
      inDatabaseE $ do
        (pool, _, _) <- bothAccounts
        lift (inPool pool (segwitExternalAddr 0)) `dbShouldBeE` True
        lift (inPool pool (otherAddr 0)) `dbShouldBeE` False

    -- The first receiving address of the second test wallet, and that of
    -- portfolio 1 of the test wallet, are in the database, in other pools
    it "are those of its portfolio alone: not another wallet's, nor another portfolio's of the wallet" $
      inDatabaseE $ do
        (pool, _, _) <- bothAccounts
        (otherId, _) <- testNewAcc2
        _ <- genExtAddress cfg otherId ""
        second <- nextPortfolioOf testMnemonic
        (secondId, _) <- accountOf second btc Bip44
        _ <- genExtAddress cfg secondId ""
        lift (inPool pool externalAddr2) `dbShouldBeE` False
        lift (inPool pool account1Addr) `dbShouldBeE` False
        lift (inPool (portfolioPool second btc) account1Addr) `dbShouldBeE` True

    -- The bip44 account of the portfolio on bch has other keys
    it "are those of its network alone" $
      inDatabaseE $ do
        (pool, _, _) <- bothAccounts
        portfolio <- testPortfolio
        lift (inPool (portfolioPool portfolio bch) (keyHashOn (externalAddr 0))) `dbShouldBeE` False
        (Map.size . fst <$> poolAddressesMap (portfolioPool portfolio bch)) `dbShouldBeE` 0
        (Map.size . fst <$> poolAddressesMap pool) `dbShouldBeE` 3

{- An address the user types -}

-- btctest and btctest4 share the coin type 1, so the bip44 accounts of a
-- portfolio on them have the same key. The receiving address /0/0 of
-- both is mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih, generated on each.
typedSpec :: Spec
typedSpec =
  describe "An address the user types that two test networks share" $ do
    -- hw shows every network here, but for the tests of the hidden ones
    let cfg = showingEveryNetwork newConfig
        onBothTestnets = do
          portfolio <- testPortfolio
          (testnet3Id, _) <- accountOf portfolio btcTestnet3 Bip44
          (testnet4Id, _) <- accountOf portfolio btcTest4 Bip44
          first <- genExtAddress cfg testnet3Id ""
          second <- genExtAddress cfg testnet4Id ""
          return ((testnet3Id, first), (testnet4Id, second))
        rowOf (_, accId, row) = (accId, row)
    it "is the same text on both, in a row of each account" $
      inDatabaseE $ do
        ((testnet3Id, first), (testnet4Id, second)) <- onBothTestnets
        liftIO $ do
          dBAddressAddress first `shouldBe` "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"
          dBAddressAddress second `shouldBe` "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"
        (map rowOf <$> lift (findAddressByText "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih")) `dbShouldBeE` [(testnet3Id, first), (testnet4Id, second)]

    -- A recipient typed on a command is read on the network of each
    -- account
    it "is held by the accounts of both networks" $
      inDatabaseE $ do
        ((testnet3Id, _), (testnet4Id, _)) <- onBothTestnets
        holders ["mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"] `dbShouldBeE` [testnet3Id, testnet4Id]

    it "names the row on the --network" $
      inDatabaseE $ do
        (_, onTestnet4) <- onBothTestnets
        (rowOf <$> addressByText cfg (Just (AnyNetwork btcTest4)) "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih") `dbShouldBeE` onTestnet4

    it "names the row on the default network without --network" $
      inDatabaseE $ do
        (onTestnet3, _) <- onBothTestnets
        (rowOf <$> addressByText cfg {configDefaultNetwork = AnyNetwork btcTestnet3} Nothing "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih")
          `dbShouldBeE` onTestnet3

    it "takes --network over the default network" $
      inDatabaseE $ do
        (_, onTestnet4) <- onBothTestnets
        (rowOf <$> addressByText cfg {configDefaultNetwork = AnyNetwork btcTestnet3} (Just (AnyNetwork btcTest4)) "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih")
          `dbShouldBeE` onTestnet4

    -- The default network is btc, where the address is not
    it "is refused without --network when the default network has no row of it, naming the networks that have" $
      inDatabaseE $ do
        _ <- onBothTestnets
        lift $
          dbShouldFailWith "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest and btctest4: give the --network" $
            addressByText cfg Nothing "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"

    it "is refused on a --network that has no row of it, naming the networks that have" $
      inDatabaseE $ do
        _ <- onBothTestnets
        lift $
          dbShouldFailWith "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest and btctest4, not on the --network btcreg" $
            addressByText cfg (Just (AnyNetwork btcRegTest)) "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"

    -- Generated on btctest alone: the default network, btc, does not matter
    it "names its one row without --network when one network alone has it" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        (testnet3Id, _) <- accountOf portfolio btcTestnet3 Bip44
        row <- genExtAddress cfg testnet3Id ""
        (rowOf <$> addressByText cfg Nothing "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih") `dbShouldBeE` (testnet3Id, row)

    -- hw shows btc, bch and btctest4: btctest, which has the address
    -- too, is hidden, and is no candidate. The default network is btc.
    it "names its row on the one network hw shows that has it, without --network, though a hidden network has it too" $
      inDatabaseE $ do
        (_, onTestnet4) <- onBothTestnets
        (rowOf <$> addressByText (showingNetworks [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTest4] newConfig) Nothing "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih")
          `dbShouldBeE` onTestnet4

    -- The configuration shows btc and bch
    it "is refused when the networks that have it are all hidden, naming them, with the command that shows one" $
      inDatabaseE $ do
        _ <- onBothTestnets
        lift $
          dbShouldFailWith "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest and btctest4, which are hidden. To show one of them, such as btctest, run this command, with the address of its haskoin-store for URL, or offline to work on it without a server:\n  hw setconfig --host btctest=URL" $
            addressByText newConfig Nothing "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"

    -- addresses --after and balances --after: each section of the listing
    -- is given with its network and the row the address has in it
    it "starts a listing after it in the one section that holds it" $
      sectionOfAddress "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih" [(AnyNetwork btc, Nothing), (AnyNetwork btcTestnet3, Just "row on btctest"), (AnyNetwork btcRegTest, Nothing)]
        `shouldBe` Right (Just (1, "row on btctest" :: Text))

    -- Starting in the first section that holds it would loop: the last row
    -- of the next page would be the address again
    it "is refused as the start of a listing when several of its sections hold it, naming their networks" $
      sectionOfAddress "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih" [(AnyNetwork btcTestnet3, Just "a"), (AnyNetwork btcTest4, Just "b"), (AnyNetwork btcRegTest, Just "c")]
        `shouldBe` (Left "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest, btctest4 and btcreg: give the --network" :: Either String (Maybe (Int, Text)))

    it "gives no section to start a listing in when no section holds it" $
      sectionOfAddress "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih" [(AnyNetwork btcTestnet3, Nothing), (AnyNetwork btcTest4, Nothing)]
        `shouldBe` (Right Nothing :: Either String (Maybe (Int, Text)))

    it "is labelled on the network named alone" $
      inDatabaseE $ do
        ((testnet3Id, _), (testnet4Id, _)) <- onBothTestnets
        (_, _, typed) <- addressByText cfg (Just (AnyNetwork btcTest4)) "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"
        _ <- labelAddress typed "Faucet"
        (map dBAddressLabel <$> lift (addressesAfter testnet4Id AddrExternal Nothing Nothing)) `dbShouldBeE` ["Faucet"]
        (map dBAddressLabel <$> lift (addressesAfter testnet3Id AddrExternal Nothing Nothing)) `dbShouldBeE` [""]

pathSpec :: Spec
pathSpec =
  describe "Derivation paths" $ do
    it "tells the change paths from the receiving ones" $ do
      isIntPath (Deriv :/ idx 1 :/ idx 5) `shouldBe` True
      isIntPath (Deriv :/ idx 0 :/ idx 5) `shouldBe` False
      isIntPath (Deriv :/ idx 1) `shouldBe` False
      isIntPath (Deriv :/ idx 1 :/ idx 2 :/ idx 3) `shouldBe` False

    it "writes a path as JSON and the signing data carry it" $
      pathText (Deriv :/ idx 0 :/ idx 7) `shouldBe` "/0/7"

    it "goes from a chain and an index to the path and back, for the two chains only" $ do
      chainPath False 7 `shouldBe` Deriv :/ idx 0 :/ idx 7
      chainPath True 3 `shouldBe` Deriv :/ idx 1 :/ idx 3
      chainIndex (Deriv :/ idx 0 :/ idx 7) `shouldBe` Just (AddrExternal, 7)
      chainIndex (Deriv :/ idx 1 :/ idx 3) `shouldBe` Just (AddrInternal, 3)
      chainIndex (Deriv :/ idx 2 :/ idx 3) `shouldBe` Nothing
      chainIndex (Deriv :/ idx 0 :/ idx 3 :/ idx 1) `shouldBe` Nothing

    it "reads the path of an address as the user types it, on either chain, up to the last index before the hardened ones" $ do
      readChainPath "/0/3" `shouldBe` Right (AddrExternal, 3)
      readChainPath "/1/2" `shouldBe` Right (AddrInternal, 2)
      readChainPath "/0/0" `shouldBe` Right (AddrExternal, 0)
      -- 2^31 - 1: BIP32 keeps 2^31 and above for hardened steps
      readChainPath "/0/2147483647" `shouldBe` Right (AddrExternal, 2147483647)

    -- A hardened step, one step or three, a third chain, no leading slash,
    -- an index of 2^31 or more, and 4294967296, which is 0 in 32 bits
    it "refuses every other path, naming the two forms" $
      forM_ ["/2/3", "/0/3'", "/0", "/0/3/1", "0/3", "m/0/3", "M/0/3", "/0/-1", "/0/2147483648", "/0/4294967296", "/0/", "/00/3", "/0/3 ", "", "abc"] $ \typed ->
        readChainPath typed `shouldBe` Left ("The path " <> cs typed <> " is not that of an address: /0/i is the receiving address i, and /1/i the change address i, where i is 2147483647 at most")

    it "reads a path that starts with the type of its account, as the views write it, in any case" $ do
      readTypedChainPath "bip84/0/3" `shouldBe` Just (Right (Just Bip84, AddrExternal, 3))
      readTypedChainPath "bip44/1/2" `shouldBe` Just (Right (Just Bip44, AddrInternal, 2))
      readTypedChainPath "BIP84/0/3" `shouldBe` Just (Right (Just Bip84, AddrExternal, 3))

    it "reads a path without a type, and leaves the type to the command" $
      readTypedChainPath "/0/3" `shouldBe` Just (Right (Nothing, AddrExternal, 3))

    it "refuses a path of a type hw holds no account of, naming the types it holds" $
      readTypedChainPath "bip49/0/3" `shouldBe` Just (Left "The path bip49/0/3 is of no type of account hw holds: a path starts with bip44 or bip84, such as bip84/0/3, or with no type, such as /0/3")

    it "refuses a path after a type that is not that of an address, naming the path as typed" $
      readTypedChainPath "bip84/0/3'" `shouldBe` Just (Left "The path bip84/0/3' is not that of an address: /0/i is the receiving address i, and /1/i the change address i, where i is 2147483647 at most")

    -- A letter in front of a path is read as a type only in the form bipN
    -- and right before the first slash. Every other word names something
    -- else, such as a file.
    it "takes no other word for a path" $
      forM_ ["unsigned.psbt", "./bip84/0/3", "bip84", "bip/0/3", "bip84x/0/3", "bip84-0/3"] $ \typed ->
        readTypedChainPath typed `shouldBe` Nothing

    -- 1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1 is P2PKH, and
    -- bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc P2WPKH
    it "tells the type of the account of a row by the form of its address" $ do
      addrPoolPath (AnyNetwork btc) fixtureRow `shouldBe` Just (PoolPath Bip44 (Deriv :/ idx 0 :/ idx 3))
      addrPoolPath (AnyNetwork btc) fixtureRow {dBAddressAddress = "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"} `shouldBe` Just (PoolPath Bip84 (Deriv :/ idx 0 :/ idx 3))

    it "reads the path of a row from its chain and index" $ do
      addrPath fixtureRow `shouldBe` Deriv :/ idx 0 :/ idx 3
      addrPath fixtureRow {dBAddressInternal = True} `shouldBe` Deriv :/ idx 1 :/ idx 3
      fromDBAddr btc fixtureRow `shouldBe` Right (externalAddr 3, Deriv :/ idx 0 :/ idx 3)
      fromDBAddr btc fixtureRow {dBAddressAddress = "nonsense"} `shouldBe` Left "The address nonsense is not valid on btc"

derivingSpec :: Spec
derivingSpec =
  describe "Deriving addresses from the account key" $ do
    -- An invalid child key, which BIP32 says to skip, has odds of one in
    -- 2^127 per index and no known example, so that path is covered by
    -- the hole test above and by reasoning alone
    it "derives the address of a chain at an index" $ do
      deriveChainAddress Bip44 testAccountPub extDeriv 9 `shouldBe` Just (externalAddr 9)
      deriveChainAddress Bip44 testAccountPub intDeriv 0 `shouldBe` Just (internalAddr 0)

    it "lists a window of a chain with the indices" $ do
      chainAddresses Bip44 testAccountPub extDeriv 2 3
        `shouldBe` [(externalAddr 2, 2), (externalAddr 3, 3), (externalAddr 4, 4)]
      chainAddresses Bip44 testAccountPub intDeriv 5 0 `shouldBe` ([] :: [(Address 'Btc, KeyIndex)])

    -- The first ten addresses of each chain of the bip84 account, derived
    -- apart from hw with the Python tool of the message-signing vectors
    it "derives the P2WPKH addresses of a bip84 account from its key, on both chains" $ do
      deriveChainAddress Bip84 testSegwitAccountPub extDeriv 0 `shouldBe` Just (segwitExternalAddr 0)
      chainAddresses Bip84 testSegwitAccountPub extDeriv 0 10 `shouldBe` zip (segwitExternalAddr <$> [0 .. 9]) [0 .. 9]
      chainAddresses Bip84 testSegwitAccountPub intDeriv 0 10 `shouldBe` zip (segwitInternalAddr <$> [0 .. 9]) [0 .. 9]

    -- The first five addresses of each chain of the bip49 and bip86
    -- accounts 0 of the test wallet, derived apart from hw with the same
    -- Python tool
    it "derives the addresses of an account of a kind hw does not hold, given how its keys are addressed" $ do
      chainAddressesBy (foreignAddress Bip49) testWrappedAccountPub extDeriv 0 5 `shouldBe` zip (wrappedExternalAddr <$> [0 .. 4]) [0 .. 4]
      chainAddressesBy (foreignAddress Bip49) testWrappedAccountPub intDeriv 0 5 `shouldBe` zip (wrappedInternalAddr <$> [0 .. 4]) [0 .. 4]
      chainAddressesBy (foreignAddress Bip86) testTaprootAccountPub extDeriv 0 5 `shouldBe` zip (taprootExternalAddr <$> [0 .. 4]) [0 .. 4]
      chainAddressesBy (foreignAddress Bip86) testTaprootAccountPub intDeriv 0 5 `shouldBe` zip (taprootInternalAddr <$> [0 .. 4]) [0 .. 4]

jsonSpec :: Spec
jsonSpec =
  describe "Addresses in JSON" $ do
    it "prints an address as it stores it, and reads it back" $ do
      let json :: String
          json =
            [r|{
              "index": 3,
              "derivation": "/0/3",
              "address": "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1",
              "label": "Savings",
              "balance": {"confirmed": 5000, "unconfirmed": 300, "coins": 2, "txs": 3, "received": 9000},
              "internal": false,
              "created": "2023-11-01T00:00:00Z"
            }|]
      eitherDecode (cs json) `shouldBe` Right (toJSON (addressView fixtureRow))
      eitherDecode (cs json) `shouldBe` Right fixtureView

    -- 1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1 is P2PKH: an address of a bip44
    -- account
    -- The coins hold 5000 + 300 = 5300, of which 4800 can be spent
    it "prints an address with the type of its account and, among its balances, what its coins are worth and what it can spend of them, as hw addresses does, and reads it back" $ do
      let json :: String
          json =
            [r|{
              "index": 3,
              "type": "bip44",
              "derivation": "/0/3",
              "address": "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1",
              "label": "Savings",
              "synced": true,
              "tags": [],
              "balance": {"confirmed": 5000, "unconfirmed": 300, "coins": 2, "txs": 3, "received": 9000, "total": 5300, "spendable": 4800},
              "internal": false,
              "created": "2023-11-01T00:00:00Z"
            }|]
      eitherDecode (cs json) `shouldBe` Right (addressWithFunds (AnyNetwork btc) fixtureView (Holds (CoinTotals 5300 4800)) [])
      (parseEither parseAddressWithFunds =<< eitherDecode (cs json)) `shouldBe` Right (fixtureView, Holds (CoinTotals 5300 4800), [])

    -- 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg is /0/1 of the bip44 account.
    -- Its balances are those of its row, all zero, with the totals of
    -- its coins, zero too: "synced" tells a script that they say nothing
    -- of the chain.
    it "prints an address of a portfolio that never synced with \"synced\" false, and reads it back as not synced" $ do
      let json :: String
          json =
            [r|{
              "index": 1,
              "type": "bip44",
              "derivation": "/0/1",
              "address": "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
              "label": "",
              "synced": false,
              "tags": [],
              "balance": {"confirmed": 0, "unconfirmed": 0, "coins": 0, "txs": 0, "received": 0, "total": 0, "spendable": 0},
              "internal": false,
              "created": "2023-11-14T22:13:20Z"
            }|]
      eitherDecode (cs json) `shouldBe` Right (addressWithFunds (AnyNetwork btc) unusedAddressRow NotSynced [])
      (parseEither parseAddressWithFunds =<< eitherDecode (cs json)) `shouldBe` Right (unusedAddressRow, NotSynced, [])

    -- The two coins hold 5300: the 5000 confirmed can be spent, the 300
    -- unconfirmed cannot yet, and nothing locks them
    it "prints an address with the type of its account and the balance of its coins among its balances, as balances does, and reads it back" $ do
      let json :: String
          json =
            [r|{
              "index": 3,
              "type": "bip44",
              "derivation": "/0/3",
              "address": "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1",
              "label": "Savings",
              "tags": [],
              "balance": {"confirmed": 5000, "unconfirmed": 300, "coins": 2, "txs": 3, "received": 9000, "total": 5300, "spendable": 5000, "unspendable": 300, "lockedbytx": 0, "lockedbyuser": 0, "lockedbytag": 0, "lockedbytokens": 0, "notspendableyet": 300},
              "internal": false,
              "created": "2023-11-01T00:00:00Z"
            }|]
      eitherDecode (cs json) `shouldBe` Right (addressWithCoinBalance (AnyNetwork btc) fixtureView (CoinBalance 5300 5000 0 0 0 0) [])
      (parseEither parseAddressWithCoinBalance =<< eitherDecode (cs json)) `shouldBe` Right (fixtureView, CoinBalance 5300 5000 0 0 0 0, [])

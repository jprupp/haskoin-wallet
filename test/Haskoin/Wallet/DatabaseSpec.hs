{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The keys of the database, hashes and outpoints as the rows store them,
-- and the indexes that spare the queries of large wallets a read of a
-- whole table
module Haskoin.Wallet.DatabaseSpec (spec) where

import Conduit (runConduit, sinkList, (.|))
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.Functor.Identity (Identity (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Database.Esqueleto.Legacy (renderQuerySelect, val)
import qualified Database.Persist as P
import Database.Persist.Sql (PersistValue (..), rawExecute, rawQuery, toSqlKey)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Arbitrary (arbitraryKeyBytes)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Address (AddrType (..), chainAddressesQuery, givenOutAfterQuery, taggedAddressesQuery)
import Haskoin.Wallet.Database.Backup (copyDatabase)
import Haskoin.Wallet.Database.ChangeChain (txidsAtQuery)
import Haskoin.Wallet.Database.Coin (accountCoinsQuery)
import Haskoin.Wallet.Database.RawTx (insertRawTx, lookupRawTx, unsoundRawTxs)
import Haskoin.Wallet.Database.Tag (TagFilter (..), TxTagFilter (..), coinAtKept)
import Haskoin.Wallet.Database.TxInfo (Standing (..), amountsThroughQuery, blockSummariesQuery, confirmedBlocksQuery, liveAmountsQuery, liveSummariesQuery, settledSummariesQuery, standingBytes, unconfirmedSummariesQuery)
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.TestUtils
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (forAll)

spec :: Spec
spec = do
  keysSpec
  rawTxSpec
  indexesSpec
  attachedCopySpec
  batchSpec
  -- A key reads back as it was written, in its hexadecimal form
  -- (persistent writes the keys in the JSON of aeson)
  describe "JSON Encoding" $ do
    prop "JSON toJSON/fromJSON identity for KeyBytes" $
      forAll arbitraryKeyBytes $
        \key -> Aeson.fromJSON (Aeson.toJSON key) `shouldBe` Aeson.Success key
    prop "JSON toEncoding/fromJSON identity for KeyBytes" $
      forAll arbitraryKeyBytes $
        \key -> Aeson.decode (Aeson.encode key) `shouldBe` Just key

batchSpec :: Spec
batchSpec =
  describe "A question asked about each item of a long list" $ do
    it "is asked of each item in turn, and the answers come in the order of the items" $
      flatForM [1, 2, 3 :: Int] (\n -> Just (n * 10)) `shouldBe` Just [10, 20, 30]

    it "stops at the first item that fails" $
      flatForM [1, 2, 3 :: Int] (\n -> if n == 2 then Left ("no " <> show n) else Right n) `shouldBe` Left "no 2"

    -- 2500 values: 1000, 1000 and 500. Each query answers with its
    -- first value and with how many it was asked about.
    it "is asked about a thousand values at a time, in their order, and the answers are joined" $
      runIdentity (askInBatches [1 .. 2500 :: Int] (\some -> Identity [(take 1 some, length some)]))
        `shouldBe` [([1], 1000), ([1001], 1000), ([2001], 500)]

    it "is not asked at all about no value" $
      askInBatches ([] :: [Int]) (const (Left "asked")) `shouldBe` (Right [] :: Either String [Int])

keysSpec :: Spec
keysSpec =
  describe "The keys of the database" $ do
    it "store a transaction hash as the bytes of its hexadecimal form, and read it back" $ do
      encodeHex (keyBytes (hashBytes (fakeTxHash 1))) `shouldBe` "0000000000000000000000000000000000000000000000000000000000000001"
      bytesToHash (hashBytes (fakeTxHash 1)) `shouldBe` Right (fakeTxHash 1)

    it "store an outpoint as its 36 serialized bytes, the hash first, and read it back" $ do
      let outpoint = OutPoint (fakeTxHash 1) 7
      BS.length (keyBytes (outpointBytes outpoint)) `shouldBe` 36
      BS.take 32 (keyBytes (outpointBytes outpoint)) `shouldBe` encodeSerial (fakeTxHash 1)
      bytesToOutpoint (outpointBytes outpoint) `shouldBe` Right outpoint

    it "store the txid a1075db5...01 as those bytes, in the order hw shows them, and read it from them" $ do
      encodeHex (keyBytes (hashBytes a1075db5First)) `shouldBe` "a1075db5c0ffee00000000000000000000000000000000000000000000000001"
      bytesToHash (KeyBytes (hexBytes "a1075db5c0ffee00000000000000000000000000000000000000000000000001")) `shouldBe` Right a1075db5First

    -- The 32 bytes of the txid turned around, then the index in 4 bytes,
    -- the lowest first: 258 = 0x0102, so 02010000
    it "store the outpoint a1075db5...01:258 as the txid turned around, then the index with its lowest byte first, and read it from them" $ do
      encodeHex (keyBytes (outpointBytes (OutPoint a1075db5First 258))) `shouldBe` "01000000000000000000000000000000000000000000000000eeffc0b55d07a102010000"
      bytesToOutpoint (KeyBytes (hexBytes "01000000000000000000000000000000000000000000000000eeffc0b55d07a102010000")) `shouldBe` Right (OutPoint a1075db5First 258)

    it "put the outpoints of one transaction between its lowest and highest index" $ do
      let outpoint = OutPoint (fakeTxHash 1) 7
      outpointBytes outpoint `shouldSatisfy` (>= outpointBytes (OutPoint (fakeTxHash 1) minBound))
      outpointBytes outpoint `shouldSatisfy` (<= outpointBytes (OutPoint (fakeTxHash 1) maxBound))
      outpointBytes (OutPoint (fakeTxHash 2) 0) `shouldSatisfy` (> outpointBytes (OutPoint (fakeTxHash 1) maxBound))

-- | The transactions the coins come from. The transactions and their txids
-- are those of the vectors of Trezor.
rawTxSpec :: Spec
rawTxSpec =
  describe "The row of a raw transaction" $ do
    it "holds the txid as hw shows it, and the bytes the network has, for a legacy transaction" $
      inDatabase $ do
        insertRawTx (txOf trezorLegacyTx)
        tableRows "d_b_raw_tx"
          `dbShouldBe` [[PersistByteString (hexBytes "87be0736f202f7c2bff0781b42bad3e0cdcb54761939da69ea793a3735552c56"), PersistByteString (hexBytes trezorLegacyTx)]]

    it "holds the marker and the witness of a SegWit transaction too, which its txid leaves out" $
      inDatabase $ do
        insertRawTx (txOf trezorNativeTx)
        tableRows "d_b_raw_tx"
          `dbShouldBe` [[PersistByteString (hexBytes "65047a2b107d6301d72d4a1e49e7aea9cf06903fdc4ae74a4a9bba9bc1a414d2"), PersistByteString (hexBytes trezorNativeTx)]]

    it "is read back as the transaction, with its witness" $
      inDatabaseE $ do
        lift $ insertRawTx (txOf trezorNativeTx)
        lookupRawTx "65047a2b107d6301d72d4a1e49e7aea9cf06903fdc4ae74a4a9bba9bc1a414d2" `dbShouldBeE` Just (txOf trezorNativeTx)

    -- btctest and bchtest3 have the same keys, and share the chain before
    -- August 2017, which has SegWit transactions, and the row of one. The
    -- literal is trezorNativeTx without its marker, its flag and its witness.
    it "that a network with SegWit stored is read by a network of Bitcoin Cash as the same transaction, without its witness" $
      inDatabaseE $ do
        lift $ insertRawTx (txOf trezorNativeTx)
        readBack <- lookupRawTx "65047a2b107d6301d72d4a1e49e7aea9cf06903fdc4ae74a4a9bba9bc1a414d2" :: ExceptT Failure (DB IO) (Maybe (Tx 'BchTest3))
        liftIO $
          (encodeHex . encodeTx <$> readBack)
            `shouldBe` Just "01000000019e2123e595e20d6aa2c8d227b2b98c781b8b41fda635756eca0768b8ce8067b30000000000ffffffff02409c00000000000017a9147a55d61848e77ca266e79a39bfc85c580a6426c98750c3000000000000160014cd4ee15090b177f15ed0760d85956d93b5990d5f00000000"

    it "that a network with SegWit stored is not to be fetched again for a network of Bitcoin Cash" $
      inDatabase $ do
        insertRawTx (txOf trezorNativeTx)
        unsoundRawTxs bchTest3 ["65047a2b107d6301d72d4a1e49e7aea9cf06903fdc4ae74a4a9bba9bc1a414d2"] `dbShouldBe` []

    -- The SegWit transaction without its last byte. The words are those of
    -- haskoin-core, in the frame that its library bytewise gives an error.
    it "that no network reads is refused for the reason of the network that asks" $
      inDatabase $ do
        let key = hashBytes "65047a2b107d6301d72d4a1e49e7aea9cf06903fdc4ae74a4a9bba9bc1a414d2"
        P.insert_ (DBRawTx key (BS.dropEnd 1 (hexBytes trezorNativeTx)))
        dbShouldFailWith "Failed reading: Witness marker and flags after the version, on a network without SegWit (decodeLegacyTx reads a transaction with no inputs and one output) (at byte 0)" $
          (lookupRawTx "65047a2b107d6301d72d4a1e49e7aea9cf06903fdc4ae74a4a9bba9bc1a414d2" :: ExceptT Failure (DB IO) (Maybe (Tx 'BchTest3)))
  where
    txOf :: Text -> Tx 'Btc
    txOf = either error id . decodeSerial . hexBytes

-- | The rows of a copy that restoredatabase puts in place of those of
-- the database, through the copy attached to its connection
attachedCopySpec :: Spec
attachedCopySpec =
  describe "A copy attached to put its rows in place of those of the database" $ do
    -- A virtual table of FTS5 with the five columns of the table of the
    -- wallets, in their order. SQLite lists it as a table in sqlite_master,
    -- beside the tables of FTS5, whose names differ.
    it "is refused when a table of hw is a virtual table there, even with the same columns" $
      inScratchDirectory $ \dir -> do
        _ <- versionedWalletIn dir (return ())
        let copy = dir </> "copy.sqlite"
        preparedDatabase copy . lift $ do
          rawExecute "drop table d_b_wallet" []
          rawExecute "create virtual table d_b_wallet using fts5(id, \"index\", fingerprint, description, created)" []
        runDBWithAttached (dir </> "portfolios.sqlite") copy (runExceptT replaceRowsFromAttached)
          `shouldReturn` Left "its table \"d_b_wallet\" is not the one of this hw, so it was made by another build of hw"

    -- The name is of the author of the copy: a line break there must not
    -- start a line of the answer
    it "is refused with the name of a table it has and the database lacks, between quotes and with its line breaks written out" $
      inScratchDirectory $ \dir -> do
        _ <- versionedWalletIn dir (return ())
        let copy = dir </> "copy.sqlite"
        preparedDatabase copy (lift (rawExecute "create table \"zz\nError: fake\" (a)" []))
        runDBWithAttached (dir </> "portfolios.sqlite") copy (runExceptT replaceRowsFromAttached)
          `shouldReturn` Left "its table \"zz\\nError: fake\" is not the one of this hw, so it was made by another build of hw"

    -- Two restores of one backup, into two data directories: the second
    -- begins while the first is in its transaction
    it "is read by two transactions at the same time when it is a copy that hw wrote, which keeps a rollback journal" $
      inScratchDirectory $ \dir -> do
        _ <- versionedWalletIn dir (return ())
        let copy = dir </> "copy.sqlite"
            second = dir </> "second.sqlite"
        either fail return =<< copyDatabase (dir </> "portfolios.sqlite") copy
        preparedDatabase second (return ())
        runDBWithAttached (dir </> "portfolios.sqlite") copy (liftIO (tryDatabase (runDBWithAttached second copy (runExceptT replaceRowsFromAttached))))
          `shouldReturn` Right (Right ())

indexesSpec :: Spec
indexesSpec =
  describe "The indexes of the database" $ do
    it "find the coins of an address of an account, which the sync refreshes" $
      inMemory $ do
        globalMigration
        plan <- queryPlan "select * from d_b_coin where account = 1 and address = '1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj'"
        liftIO $ plan `shouldBe` ["SEARCH d_b_coin USING INDEX d_b_coin_account_address (account=? AND address=?)"]

    it "find the coins of the addresses hw addresses shows, for their spendable balances" $
      inMemory $ do
        globalMigration
        plan <- queryPlan "select outpoint, address, value, block_ref from d_b_coin where account = 1 and address in ('1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj', '1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg')"
        liftIO $ plan `shouldBe` ["SEARCH d_b_coin USING INDEX d_b_coin_account_address (account=? AND address=?)"]

    -- The order of balances needs the total of every address of the account.
    -- SQLite walks the coins by account or by address, as its statistics
    -- tell, from the index either way.
    it "add up the coins of each address of an account without reading the coins, as balances orders them" $
      inMemory $ do
        globalMigration
        plan <-
          queryPlan
            "select a.*, sum(c.value) from d_b_coin c inner join d_b_address a on c.account = a.account and c.address = a.address \
            \where c.account = 1 group by a.account, a.internal, a.\"index\" \
            \having sum(c.value) < 50000 or (sum(c.value) = 50000 and (a.internal > 0 or (a.internal = 0 and a.\"index\" > 1))) \
            \order by sum(c.value) desc, a.internal, a.\"index\" limit 100"
        liftIO $ plan `shouldSatisfy` any ("SEARCH c USING COVERING INDEX d_b_coin_account_address " `Text.isPrefixOf`)

    -- coins lists the coins of an account by their block references: the
    -- unconfirmed ones first, then the newest blocks first
    it "give the coins of an account in the order coins lists them, without sorting them" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (accountCoinsQuery UsualOrder (toSqlKey 1) (const (val True)) Nothing (Just 100))
        liftIO $ plan `shouldBe` ["SEARCH d_b_coin USING INDEX d_b_coin_account_block_ref (account=?)"]

    -- A chunk of coins starts where the one before ended: at its last
    -- block in the index, then past its last coin
    it "find the coins after a given one from the index, without sorting them" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (accountCoinsQuery UsualOrder (toSqlKey 1) (const (val True)) (Just (Store.BlockRef 800000 1, OutPoint (fakeTxHash 1) 0)) (Just 100))
        liftIO $ plan `shouldBe` ["SEARCH d_b_coin USING INDEX d_b_coin_account_block_ref (account=? AND block_ref>?)"]

    -- coins --reverse walks the same index from its other end: a sort
    -- would read every coin of the account for each chunk
    it "give the coins of an account in the reverse order from the same index, without sorting them" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (accountCoinsQuery ReverseOrder (toSqlKey 1) (const (val True)) Nothing (Just 100))
        liftIO $ plan `shouldBe` ["SEARCH d_b_coin USING INDEX d_b_coin_account_block_ref (account=?)"]

    it "find the coins after a given one in the reverse order from the index, without sorting them" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (accountCoinsQuery ReverseOrder (toSqlKey 1) (const (val True)) (Just (Store.BlockRef 800000 1, OutPoint (fakeTxHash 1) 0)) (Just 100))
        liftIO $ plan `shouldBe` ["SEARCH d_b_coin USING INDEX d_b_coin_account_block_ref (account=? AND block_ref<?)"]

    -- The transactions belong to a portfolio on a network. txs lists the
    -- unconfirmed ones first. They are few, and are sorted after the query.
    it "find the unconfirmed transactions of a portfolio on a network from the index on the block references" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (unconfirmedSummariesQuery pool)
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_block_ref (portfolio=? AND network=? AND block_ref<?)"]

    -- activity asks for the blocks of each other portfolio on a network.
    -- The transactions of the active portfolio, and the summaries of
    -- every other pool, stay unread.
    it "find the blocks of the confirmed transactions of a portfolio on a network from the index on the block references" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (confirmedBlocksQuery pool)
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_block_ref (portfolio=? AND network=? AND block_ref>?)"]

    -- activity looks at each run for the addresses that the portfolio gave
    -- out after its last sync. No transaction is read for the others.
    it "find the addresses given out after a time in those of the account, and the transactions at each from the index by address" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (givenOutAfterQuery seenTime (toSqlKey 1))
        liftIO $
          plan
            `shouldBe` [ "SEARCH d_b_address USING INDEX sqlite_autoindex_d_b_address_2 (account=?)",
                         "CORRELATED SCALAR SUBQUERY 1",
                         "SEARCH d_b_tx_address USING COVERING INDEX d_b_tx_address_address (account=? AND internal=? AND index=?)"
                       ]

    -- tag follows the payments of an address down to their change, and
    -- asks for the transactions of each address on the way. An address
    -- has few, and the history may hold a million.
    it "give the transactions of an address from the index by address, without reading the history" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (txidsAtQuery (DBAddress (toSqlKey 1) False 0 (externalAddrsText !! 0) "" 0 0 0 0 0 seenTime))
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_address USING COVERING INDEX d_b_tx_address_address (account=? AND internal=? AND index=?)"]

    -- A listing that keeps the rows of a tag asks about each row by an
    -- index of the tags, and still reads the rows in its own order
    it "give the tagged addresses of a chain from the key of their tags, which is in the order of addresses" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (taggedAddressesQuery UsualOrder (toSqlKey 1) AddrExternal [kycTag] Nothing (Just 100))
        liftIO $
          take 2 plan
            `shouldBe` [ "SEARCH d_b_address_tag USING COVERING INDEX sqlite_autoindex_d_b_address_tag_1 (account=? AND internal=?)",
                         "SEARCH d_b_address USING INDEX sqlite_autoindex_d_b_address_1 (account=? AND internal=? AND index=?)"
                       ]

    it "give the coins at tagged addresses in the order of coins, asking the index of the tags about each" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (accountCoinsQuery UsualOrder (toSqlKey 1) (coinAtKept (TagFilter [kycTag] False)) Nothing (Just 100))
        liftIO $
          plan
            `shouldBe` [ "SEARCH d_b_coin USING INDEX d_b_coin_account_block_ref (account=?)",
                         "CORRELATED SCALAR SUBQUERY 1",
                         "SEARCH d_b_address_tag USING COVERING INDEX d_b_address_tag_address (account=? AND address=? AND tag=?)"
                       ]

    it "give the transactions that have a tag in the order of txs, asking the key of the tags about each" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (settledSummariesQuery UsualOrder pool (Just (TxTagFilter [kycTag] [] False)) Nothing (Just 100))
        liftIO $
          plan
            `shouldBe` [ "SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_standing (portfolio=? AND network=? AND standing>?)",
                         "CORRELATED SCALAR SUBQUERY 1",
                         "SEARCH d_b_tx_tag USING COVERING INDEX sqlite_autoindex_d_b_tx_tag_1 (portfolio=? AND network=? AND txid=? AND tag=?)"
                       ]

    -- The addresses of the portfolio are asked first, then the contacts
    -- of the address book, each by the primary keys of two tables
    it "give the transactions at tagged addresses and at tagged contacts in the order of txs, asking the keys of their addresses and of the tags about each" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (settledSummariesQuery UsualOrder pool (Just (TxTagFilter [] [kycTag] False)) Nothing (Just 100))
        liftIO $
          plan
            `shouldBe` [ "SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_standing (portfolio=? AND network=? AND standing>?)",
                         "CORRELATED SCALAR SUBQUERY 1",
                         "SEARCH d_b_tx_address USING COVERING INDEX sqlite_autoindex_d_b_tx_address_1 (portfolio=? AND network=? AND txid=?)",
                         "SEARCH d_b_address_tag USING COVERING INDEX sqlite_autoindex_d_b_address_tag_1 (account=? AND internal=? AND index=? AND tag=?)",
                         "CORRELATED SCALAR SUBQUERY 2",
                         "SEARCH d_b_tx_other_address USING COVERING INDEX sqlite_autoindex_d_b_tx_other_address_1 (portfolio=? AND network=? AND txid=?)",
                         "SEARCH d_b_contact_tag USING COVERING INDEX sqlite_autoindex_d_b_contact_tag_1 (network=? AND address=? AND tag=?)"
                       ]

    -- A listing that keeps the rows without a tag has no row of a tag to
    -- start from: it walks its own index, and asks the key of the tags
    -- whether each row has any
    it "give the addresses without a tag in the order of addresses, asking the key of the tags about each" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (chainAddressesQuery UsualOrder (toSqlKey 1) AddrExternal (TagFilter [] True) Nothing (Just 100))
        liftIO $
          plan
            `shouldBe` [ "SEARCH d_b_address USING INDEX sqlite_autoindex_d_b_address_1 (account=? AND internal=?)",
                         "CORRELATED SCALAR SUBQUERY 1",
                         "SEARCH d_b_address_tag USING COVERING INDEX sqlite_autoindex_d_b_address_tag_1 (account=? AND internal=? AND index=?)"
                       ]

    it "give the coins at addresses without a tag in the order of coins, asking the index of the tags about each" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (accountCoinsQuery UsualOrder (toSqlKey 1) (coinAtKept (TagFilter [] True)) Nothing (Just 100))
        liftIO $
          plan
            `shouldBe` [ "SEARCH d_b_coin USING INDEX d_b_coin_account_block_ref (account=?)",
                         "CORRELATED SCALAR SUBQUERY 1",
                         "SEARCH d_b_address_tag USING COVERING INDEX d_b_address_tag_address (account=? AND address=?)"
                       ]

    -- The tags of the transaction are asked first. Then come the
    -- addresses of others it shows, and for each, inside that question,
    -- whether a contact with a tag is at it.
    it "give the transactions left to sort in the order of txs, asking the keys of the tags and of the contacts about each" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (settledSummariesQuery UsualOrder pool (Just (TxTagFilter [] [] True)) Nothing (Just 100))
        liftIO $
          plan
            `shouldBe` [ "SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_standing (portfolio=? AND network=? AND standing>?)",
                         "CORRELATED SCALAR SUBQUERY 1",
                         "SEARCH d_b_tx_tag USING COVERING INDEX sqlite_autoindex_d_b_tx_tag_1 (portfolio=? AND network=? AND txid=?)",
                         "CORRELATED SCALAR SUBQUERY 3",
                         "SEARCH d_b_tx_other_address USING COVERING INDEX sqlite_autoindex_d_b_tx_other_address_1 (portfolio=? AND network=? AND txid=?)",
                         "CORRELATED SCALAR SUBQUERY 2",
                         "SEARCH d_b_contact_tag USING COVERING INDEX sqlite_autoindex_d_b_contact_tag_1 (network=? AND address=?)"
                       ]

    it "give the other transactions of a portfolio on a network in the order txs lists them, without sorting them" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (settledSummariesQuery UsualOrder pool Nothing Nothing (Just 100))
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_standing (portfolio=? AND network=? AND standing>?)"]

    it "find the other transactions of a portfolio on a network after a given one from the index, without sorting them" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (settledSummariesQuery UsualOrder pool Nothing (Just (confirmedAt, fakeTxHash 1)) (Just 100))
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_standing (portfolio=? AND network=? AND standing>?)"]

    -- txs --reverse walks the index by standing from its other end, down
    -- to the standing of the unconfirmed transactions
    it "give the other transactions of a portfolio on a network in the reverse order from the same index, without sorting them" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (settledSummariesQuery ReverseOrder pool Nothing Nothing (Just 100))
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_standing (portfolio=? AND network=? AND standing>?)"]

    it "find the other transactions of a portfolio on a network after a given one in the reverse order from the index, without sorting them" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (settledSummariesQuery ReverseOrder pool Nothing (Just (confirmedAt, fakeTxHash 1)) (Just 100))
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_standing (portfolio=? AND network=? AND standing>? AND standing<?)"]

    -- txs --reverse starts from the balance before every transaction
    it "add up the amounts of every live transaction of a portfolio on a network from an index alone, without reading the rows" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (liveAmountsQuery pool)
        liftIO $ plan `shouldSatisfy` all ("SEARCH d_b_tx_info USING COVERING INDEX d_b_tx_info_pool_" `Text.isPrefixOf`)
        liftIO $ length plan `shouldBe` 1

    it "add up the amounts of the transactions down to a given one from the index alone, without reading the rows" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (amountsThroughQuery pool confirmedAt (fakeTxHash 1))
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_info USING COVERING INDEX d_b_tx_info_pool_standing (portfolio=? AND network=? AND standing<?)"]

    -- The sync gives the transactions of a block their turns again when it
    -- stores one of them
    it "find the transactions of a portfolio in one block from the index on the block references" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (blockSummariesQuery pool 800000)
        liftIO $ plan `shouldBe` ["SEARCH d_b_tx_info USING INDEX d_b_tx_info_pool_block_ref (portfolio=? AND network=? AND block_ref>? AND block_ref<?)"]

    -- lockcoin and show name a coin without its account, and the key of a
    -- coin starts with its account
    it "find the rows of a coin named by its outpoint alone, in whatever account" $
      inMemory $ do
        globalMigration
        plan <- queryPlan "select * from d_b_coin where outpoint = x'ff'"
        liftIO $ plan `shouldBe` ["SEARCH d_b_coin USING INDEX d_b_coin_outpoint (outpoint=?)"]

    -- trustedTx looks up the summaries of a transaction for each coin it
    -- judges. The key of a summary starts with its portfolio and its
    -- network, and no index starts with the txid.
    it "find the live summaries of a transaction on a network by the key of each portfolio, without reading every summary" $
      inMemory $ do
        globalMigration
        plan <- queryPlanOf =<< renderQuerySelect (liveSummariesQuery btc (fakeTxHash 1))
        liftIO $
          plan
            `shouldBe` [ "SCAN d_b_portfolio USING COVERING INDEX sqlite_autoindex_d_b_portfolio_1",
                         "SEARCH d_b_tx_info USING INDEX sqlite_autoindex_d_b_tx_info_1 (portfolio=? AND network=? AND txid=?)"
                       ]

    -- txs --address-tag looks the few transactions of the contacts of a
    -- tag up. The addresses of those contacts are read first, and the
    -- transactions of the pool at each come from the index of the
    -- addresses of others, by the address: no other row of the pool is
    -- read.
    it "find the transactions of a pool at the addresses of contacts by the address, without walking its history" $
      inMemory $ do
        globalMigration
        plan <-
          queryPlan
            "select txid from d_b_tx_other_address where portfolio = 1 and network = 'btc' \
            \and address in ('1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU', '1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ') limit 2001"
        liftIO $
          plan
            `shouldBe` ["SEARCH d_b_tx_other_address USING COVERING INDEX d_b_tx_other_address_address (portfolio=? AND network=? AND address=?)"]

    -- The key of a pending transaction is its nosigHash alone
    it "find the pending transactions of a portfolio on a network" $
      inMemory $ do
        globalMigration
        plan <- queryPlan "select * from d_b_pending_tx where portfolio = 1 and network = 'btc'"
        liftIO $ plan `shouldBe` ["SEARCH d_b_pending_tx USING INDEX d_b_pending_tx_pool (portfolio=? AND network=?)"]

-- | Portfolio 1 on Bitcoin, which the queries of the summaries name
pool :: Pool 'Btc
pool = Pool (toSqlKey 1) btc

-- | Where a confirmed transaction at position 1 of block 800000 stands in
-- txs, as its row keeps it
confirmedAt :: BS.ByteString
confirmedAt = standingBytes (InBlock 800000 1 0)

-- | The steps SQLite takes to answer a query
queryPlan :: Text -> DB IO [Text]
queryPlan query = do
  rows <- queryRows ("explain query plan " <> query)
  return [detail | [_, _, _, PersistText detail] <- rows]

-- | The steps SQLite takes to answer a query of hw, as esqueleto renders
-- it with its parameters, in their order
queryPlanOf :: (Text, [PersistValue]) -> DB IO [Text]
queryPlanOf (query, params) = do
  rows <- runConduit (rawQuery ("explain query plan " <> query) params .| sinkList)
  return [detail | [_, _, _, PersistText detail] <- rows]

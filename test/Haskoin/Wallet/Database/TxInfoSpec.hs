{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- | The transaction summaries: what a transaction of the store means to a
-- portfolio on its network, a pool, how hw writes a transaction as JSON,
-- and the summaries kept in the database and listed by txs. The pool is
-- what portfolio 0 of the test wallet holds on Bitcoin. The story of
-- these tests is a payment of 50000 received at the first receiving
-- address of its bip44 account, then spent: 40000 to an outside address,
-- 9000 of change to its first change address, and 1000 of fee.
module Haskoin.Wallet.Database.TxInfoSpec (spec) where

import Conduit (liftIO)
import Control.Monad (forM, forM_, void)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Trans (lift)
import qualified Data.ByteString as BS
import Data.Bytewise.Json (Object, Value (Array, Null, Object), decode, eitherDecode, encode, object, parseEither, parseJSON, toJSON, (.=))
import qualified Data.Bytewise.Json.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Data.Word (Word64)
import qualified Database.Persist as P
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Util.Arbitrary (IdentityTests (..), JsonBox (..), defaultIdentityTests, testIdentity)
import Haskoin.Wallet.Arbitrary (arbitraryMyInputs, arbitraryMyOutputs, arbitraryTxInfo, arbitraryTxSummary, arbitraryTxType)
import Haskoin.Wallet.Contacts (Contact (..))
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account (poolAccountOf)
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.BestBlock
import Haskoin.Wallet.Database.Contact (addContact, addContactDated)
import Haskoin.Wallet.Database.Portfolio (PortfolioRef (..), portfolioPool)
import Haskoin.Wallet.Database.Tag (setTagColor, tagAddress, tagTx)
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Database.TxLabel (setTxLabel)
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Keys (AccountKind (..), PoolPath (..), legacyPath)
import Haskoin.Wallet.Network (HwNetwork)
import Haskoin.Wallet.Tags (ShownTag (..), TagColor (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Haskoin.Wallet.Util (liftMaybe)
import Numeric.Natural (Natural)
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  summarySpec
  statusSpec
  jsonSpec
  storingSpec
  elsewhereSpec
  standingSpec
  listingSpec
  replacedSpec
  balanceSpec
  historySpec
  wholeHistorySpec
  summedHistorySpec
  -- A transaction, its summary and the parts of the summary read back as
  -- they were written
  testIdentity
    defaultIdentityTests
      { jsonTests = [JsonBox arbitraryTxType, JsonBox arbitraryMyOutputs, JsonBox arbitraryMyInputs, JsonBox (arbitraryTxSummary @'Btc), JsonBox (arbitraryTxInfo @'Btc)]
      }

{- The story -}

-- | The addresses of the pool with their paths, as the sync hands them
-- to the summary: the first receiving and the first change address of its
-- bip44 account
ourPaths :: Map (Address 'Btc) PoolPath
ourPaths = Map.fromList [(externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0)), (internalAddr 0, legacyPath (Deriv :/ idx 1 :/ idx 0))]

-- | The same addresses with the first receiving address of the bip84
-- account of the pool
bothTypesPaths :: Map (Address 'Btc) PoolPath
bothTypesPaths = Map.insert (segwitExternalAddr 0) (PoolPath Bip84 (Deriv :/ idx 0 :/ idx 0)) ourPaths

-- | The payment: 50000 to the first receiving address, transaction 1
paymentAt :: Store.BlockRef -> Store.Transaction 'Btc
paymentAt ref = incomingTx (fakeTxHash 1) ref (externalAddr 0) 50000

-- | The payment, at block 800000
payment :: Store.Transaction 'Btc
payment = paymentAt (Store.BlockRef 800000 1)

-- | The payment spent, transaction 2: 40000 to an outside address, 9000 of
-- change to the first change address, 1000 of fee
spendAt :: Store.BlockRef -> Store.Transaction 'Btc
spendAt ref = spendingStoreTx (fakeTxHash 2) ref (fakeTxHash 1, 0) (externalAddr 0) [(otherAddr 0, 40000), (internalAddr 0, 9000)]

-- | The spending, at block 800001
spend :: Store.Transaction 'Btc
spend = spendAt (Store.BlockRef 800001 1)

-- | A payment between two portfolios of the wallet, transaction 2: the
-- coin of the payment, of portfolio 0, pays 40000 to the first receiving
-- address of portfolio 1, with 9000 of change to the first change address
-- of portfolio 0 and 1000 of fee
betweenPortfolios :: Store.Transaction 'Btc
betweenPortfolios = spendingStoreTx (fakeTxHash 2) (Store.BlockRef 800001 1) (fakeTxHash 1, 0) (externalAddr 0) [(account1Addr, 40000), (internalAddr 0, 9000)]

-- | The replacement of the spending, transaction 3. It spends the coin of
-- the payment too, and pays the same 40000 to the outside address, with
-- 7000 of change to the first change address and 3000 of fee.
replacementAt :: Store.BlockRef -> Store.Transaction 'Btc
replacementAt ref =
  storeTx (fakeTxHash 3) ref [inputFrom (fakeTxHash 1, 0) (externalAddr 0) 50000] [outputTo (otherAddr 0) 40000, outputTo (internalAddr 0) 7000] 3000

-- | A payment that spends the change of the spending, transaction 4:
-- 8000 to an outside address, and 1000 of fee
spendOfChange :: Store.Transaction 'Btc
spendOfChange = spendingStoreTx (fakeTxHash 4) (Store.MemRef 1700000300) (fakeTxHash 2, 1) (internalAddr 0) [(otherAddr 1, 8000)]

-- What the payment and the spending mean to the portfolio are
-- 'paymentSummary' and 'spendSummary', shared in TestUtils

{- Helpers -}

-- | The summary of a transaction of the store, as the sync builds it
summarized :: Store.Transaction 'Btc -> TxSummary 'Btc
summarized = storeSummary ourPaths

-- | Store the summary of a transaction for the pool, as the sync does
record :: Pool 'Btc -> Store.Transaction 'Btc -> ExceptT Failure (DB IO) Bool
record pool tx = lift $ repsertSummary pool tx.txid tx.block (storeTime tx.timestamp) summary (rawToKeep tx.block summary (Store.transactionData tx))
  where
    summary = summarized tx

-- | The id of each listed transaction, in the order of the listing: those
-- after the transaction given, or from the top, up to the count
listedIds :: (HwNetwork n) => Pool n -> Maybe TxHash -> Maybe Natural -> ExceptT Failure (DB IO) [TxHash]
listedIds pool afterM countM = map (chainTxid . chainOf) <$> txsAfter pool afterM countM

-- | The balance txs goes on from after a transaction: the balance before
-- that transaction
balanceBefore :: Pool 'Btc -> TxHash -> ExceptT Failure (DB IO) Integer
balanceBefore pool tid = txsCursorBalance <$> txsCursorAt UsualOrder pool tid

-- | The block and the confirmations of each listed transaction
listedBlocks :: Pool 'Btc -> ExceptT Failure (DB IO) [(Store.BlockRef, Natural)]
listedBlocks pool = do
  infos <- txsAfter pool Nothing Nothing
  return [(chainBlock (chainOf info), chainConfirmations (chainOf info)) | info <- infos]

-- | Whether each listed transaction is dead
listedDead :: Pool 'Btc -> ExceptT Failure (DB IO) [Bool]
listedDead pool = map (chainDead . chainOf) <$> txsAfter pool Nothing Nothing

-- | The labels of the portfolio's inputs and of its outputs in each listed
-- transaction
listedLabels :: Pool 'Btc -> ExceptT Failure (DB IO) [([Text], [Text])]
listedLabels pool = do
  infos <- txsAfter pool Nothing Nothing
  return
    [ (myInputsLabel <$> Map.elems summary.summaryMyInputs, myOutputsLabel <$> Map.elems summary.summaryMyOutputs)
    | info <- infos,
      let summary = txInfoSummary info
    ]

-- | The balance after each listed transaction
listedBalances :: Pool 'Btc -> Maybe TxsCursor -> ExceptT Failure (DB IO) [Maybe Integer]
listedBalances pool afterM = map (listedTxBalance . fst) <$> listedTxsAfter UsualOrder pool afterM Nothing

-- | The id of each transaction as `txs --reverse` lists them: those after
-- the transaction given, or from the oldest, up to the count
reversedIds :: Pool 'Btc -> Maybe TxHash -> Maybe Natural -> ExceptT Failure (DB IO) [TxHash]
reversedIds pool afterM countM = do
  cursorM <- forM afterM $ txsCursorAt ReverseOrder pool
  map (chainTxid . chainOf . listedTxInfo . fst) <$> listedTxsAfter ReverseOrder pool cursorM countM

-- | The balance after each transaction, as `txs --reverse` lists them:
-- those after the cursor, or from the oldest
reversedBalances :: Pool 'Btc -> Maybe TxsCursor -> ExceptT Failure (DB IO) [Maybe Integer]
reversedBalances pool afterM = map (listedTxBalance . fst) <$> listedTxsAfter ReverseOrder pool afterM Nothing

-- | Give the bip44 account of the pool these confirmed and unconfirmed
-- balances, as a sync does
holding :: Pool 'Btc -> Word64 -> Word64 -> ExceptT Failure (DB IO) ()
holding pool = holdingIn pool Bip44

-- | Give the account of a type of the pool these confirmed and unconfirmed
-- balances, as a sync does
holdingIn :: Pool 'Btc -> AccountKind -> Word64 -> Word64 -> ExceptT Failure (DB IO) ()
holdingIn pool kind confirmed unconfirmed = do
  (accId, _) <- poolAccountOf pool kind
  lift $ P.update accId [DBAccountBalanceConfirmed P.=. confirmed, DBAccountBalanceUnconfirmed P.=. unconfirmed]

-- | Two transaction ids as hw shows them, which start with ab and with cd
idAb, idCd :: TxHash
idAb = typedTxid "ab00000000000000000000000000000000000000000000000000000000000000"
idCd = typedTxid "cd00000000000000000000000000000000000000000000000000000000000000"

-- | The lowest and the highest txids of the short id ab000000, and the
-- lowest of the next short id, ab000001
lowestAb, highestAb, nextAb :: TxHash
lowestAb = idAb
highestAb = typedTxid "ab000000ffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
nextAb = typedTxid "ab00000100000000000000000000000000000000000000000000000000000000"

-- | The row of a transaction of the pool
storedRow :: Pool 'Btc -> TxHash -> DB IO (Maybe DBTxInfo)
storedRow pool tid = P.get (txInfoKey pool tid)

summarySpec :: Spec
summarySpec =
  describe "Summarizing a transaction of the store" $ do
    it "describes a payment received as an incoming transaction of the amount" $
      summarized payment `shouldBe` paymentSummary

    it "describes a payment made as an outgoing transaction of the amount and the fee, with the coin spent and the change" $
      summarized spend `shouldBe` spendSummary

    it "describes a transfer between the portfolio's own addresses as internal, costing the fee" $ do
      let transfer = spendingStoreTx (fakeTxHash 3) (Store.BlockRef 800001 2) (fakeTxHash 1, 0) (externalAddr 0) [(internalAddr 0, 49000)]
          summary = summarized transfer
      (summaryType summary, summaryAmount summary, summaryFee summary) `shouldBe` (TxInternal, -1000, 1000)

    -- The coin of 50000 at the first receiving address of the bip44
    -- account goes to the first receiving address of the bip84 account of
    -- the same portfolio, less the fee of 1000
    it "describes a payment from a bip44 address to a bip84 address of the same portfolio as internal, costing the fee" $ do
      let transfer = spendingStoreTx (fakeTxHash 3) (Store.BlockRef 800001 2) (fakeTxHash 1, 0) (externalAddr 0) [(segwitExternalAddr 0, 49000)]
          summary = storeSummary bothTypesPaths transfer
      (summaryType summary, summaryAmount summary, summaryFee summary) `shouldBe` (TxInternal, -1000, 1000)

    it "gives each address of the portfolio in a transaction the type of its account" $ do
      let transfer = spendingStoreTx (fakeTxHash 3) (Store.BlockRef 800001 2) (fakeTxHash 1, 0) (externalAddr 0) [(segwitExternalAddr 0, 49000)]
          summary = storeSummary bothTypesPaths transfer
      (myInputsPath <$> summaryMyInputs summary) `shouldBe` Map.fromList [(externalAddr 0, PoolPath Bip44 (Deriv :/ idx 0 :/ idx 0))]
      (myOutputsPath <$> summaryMyOutputs summary) `shouldBe` Map.fromList [(segwitExternalAddr 0, PoolPath Bip84 (Deriv :/ idx 0 :/ idx 0))]

    -- Portfolio 0 spends its coin of 50000: 40000 to the first receiving
    -- address of portfolio 1, 9000 of change, 1000 of fee
    it "describes a payment from portfolio 0 to portfolio 1 as outgoing in portfolio 0" $ do
      let summary = storeSummary ourPaths betweenPortfolios
      -- 40000 paid + 1000 of fee = 41000
      (summaryType summary, summaryAmount summary) `shouldBe` (TxOutgoing, -41000)
      summaryOtherOutputs summary `shouldBe` Map.fromList [(account1Addr, 40000)]

    it "describes the same payment as incoming in portfolio 1" $ do
      let summary = storeSummary (Map.fromList [(account1Addr, legacyPath (Deriv :/ idx 0 :/ idx 0))]) betweenPortfolios
      (summaryType summary, summaryAmount summary) `shouldBe` (TxIncoming, 40000)
      summaryOtherInputs summary `shouldBe` Map.fromList [(externalAddr 0, 50000)]

    it "names the types of the portfolio's addresses a transaction involves, each once, bip44 first" $ do
      summaryKinds paymentSummary `shouldBe` [Bip44]
      summaryKinds spendSummary `shouldBe` [Bip44]
      let transfer = spendingStoreTx (fakeTxHash 3) (Store.BlockRef 800001 2) (fakeTxHash 1, 0) (externalAddr 0) [(segwitExternalAddr 0, 49000)]
      summaryKinds (storeSummary bothTypesPaths transfer) `shouldBe` [Bip44, Bip84]
      summaryKinds (storeSummary Map.empty payment) `shouldBe` []

    it "tells an incoming transaction from an outgoing one from an internal transfer by what the portfolio loses" $ do
      txType True 50000 1000 `shouldBe` TxIncoming
      txType True (-41000) 1000 `shouldBe` TxOutgoing
      txType True (-1000) 1000 `shouldBe` TxInternal

    -- Nothing moved inside the portfolio: what it lost went to the miners
    it "calls a transaction that costs the portfolio exactly its fee, and pays it nothing, outgoing" $
      txType False (-50000) 50000 `shouldBe` TxOutgoing

    -- The coin of 50000 at /0/0 is spent whole as fee, beside an output
    -- of 0 that pays no address, as a wallet that gets rid of dust writes
    it "calls a transaction of the store that leaves a coin of the portfolio whole to the miners outgoing" $ do
      let opReturn = Store.StoreOutput (Satoshi 0) (BS.pack [0x6a, 0x04, 0x74, 0x65, 0x73, 0x74]) Nothing Nothing
          burnt = summarized $ storeTx (fakeTxHash 8) (Store.BlockRef 800001 1) [inputFrom (fakeTxHash 1, 0) (externalAddr 0) 50000] [opReturn] 50000
      (summaryType burnt, summaryAmount burnt) `shouldBe` (TxOutgoing, -50000)

    -- The same coin is spent whole as fee, beside an output of 0 to the
    -- change address /1/0, which moves nothing inside the portfolio
    it "calls a transaction of the store that leaves a coin of the portfolio whole to the miners, beside an output of 0 to the portfolio, outgoing" $ do
      let burnt = summarized $ storeTx (fakeTxHash 8) (Store.BlockRef 800001 1) [inputFrom (fakeTxHash 1, 0) (externalAddr 0) 50000] [outputTo (internalAddr 0) 0] 50000
      (summaryType burnt, summaryAmount burnt) `shouldBe` (TxOutgoing, -50000)

    it "writes the type of a transaction in JSON as outgoing, internal, incoming or external" $ do
      toJSON [TxOutgoing, TxInternal, TxIncoming, TxExternal] `shouldBe` toJSON ["outgoing" :: Text, "internal", "incoming", "external"]

    -- The payment received spends 51000 at an address of another wallet,
    -- and the payment made spends a coin of the portfolio alone
    it "adds up what a transaction spends of coins that are not the portfolio's" $ do
      spentOfOthers paymentSummary `shouldBe` 51000
      spentOfOthers spendSummary `shouldBe` 0

    it "adds up several outputs to one address" $ do
      let twice = payoutTx (fakeTxHash 4) (Store.BlockRef 800000 2) [(externalAddr 0, 20000), (externalAddr 0, 30000)]
          summary = summarized twice
      summaryMyOutputs summary `shouldBe` Map.fromList [(externalAddr 0, MyOutputs 50000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")]
      summaryAmount summary `shouldBe` 50000

    -- 20000, then 30000, to /0/0
    it "keeps what each output pays an address that several outputs pay, in the order of the transaction" $ do
      let twice = payoutTx (fakeTxHash 4) (Store.BlockRef 800000 2) [(externalAddr 0, 20000), (externalAddr 0, 30000)]
      summaryRepeatedOutputs (summarized twice) `shouldBe` Map.fromList [(externalAddr 0, [20000, 30000])]

    -- The coin of 50000 at /0/0 pays 25000 and 15000 to one address of
    -- another wallet, with the change of 9000 between them and 1000 of fee
    it "summarizes a payment in two outputs to one address as the address paid their total, and keeps each output" $ do
      let outputs = [outputTo (otherAddr 0) 25000, outputTo (internalAddr 0) 9000, outputTo (otherAddr 0) 15000]
      summarized (storeTx (fakeTxHash 2) (Store.BlockRef 800001 1) [inputFrom (fakeTxHash 1, 0) (externalAddr 0) 50000] outputs 1000)
        `shouldBe` twoOutputsSummary

    it "adds up several coins of one address, keeping each coin" $ do
      let coins = [inputFrom (fakeTxHash 1, 0) (externalAddr 0) 30000, inputFrom (fakeTxHash 4, 1) (externalAddr 0) 20000]
          summary = summarized $ storeTx (fakeTxHash 5) (Store.BlockRef 800001 3) coins [outputTo (otherAddr 0) 49000] 1000
      summaryMyInputs summary
        `shouldBe` Map.fromList [(externalAddr 0, MyInputs 50000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "" [OutPoint (fakeTxHash 1) 0, OutPoint (fakeTxHash 4) 1])]
      (summaryType summary, summaryAmount summary) `shouldBe` (TxOutgoing, -50000)

    it "adds up the coins of others by address" $ do
      let coins =
            [ inputFrom (fakeTxHash 0xee, 0) (otherAddr 0) 30000,
              inputFrom (fakeTxHash 0xee, 1) (otherAddr 0) 21000,
              inputFrom (fakeTxHash 0xef, 0) (otherAddr 1) 10000
            ]
          summary = summarized $ storeTx (fakeTxHash 6) (Store.BlockRef 800000 3) coins [outputTo (externalAddr 0) 60000] 1000
      summaryOtherInputs summary `shouldBe` Map.fromList [(otherAddr 0, 51000), (otherAddr 1, 10000)]
      (summaryType summary, summaryAmount summary) `shouldBe` (TxIncoming, 60000)

    it "sets apart the coinbase input and an output that pays no address" $ do
      -- A mined reward paid to the account, with the OP_RETURN output
      -- miners add. A coinbase transaction pays no fee.
      let coinbase = Store.StoreCoinbase nullOutPoint (Sequence 0xffffffff) BS.empty []
          opReturn = Store.StoreOutput (Satoshi 0) (BS.pack [0x6a, 0x04, 0x74, 0x65, 0x73, 0x74]) Nothing Nothing
          reward = storeTx (fakeTxHash 7) (Store.BlockRef 800002 0) [coinbase] [outputTo (externalAddr 0) 625000000, opReturn] 0
          summary = summarized reward
      (summaryType summary, summaryAmount summary, summaryFee summary, feeRateText summary) `shouldBe` (TxIncoming, 625000000, 0, "0")
      summaryNonStdInputs summary `shouldBe` [coinbase]
      summaryNonStdOutputs summary `shouldBe` [opReturn]
      summaryOtherInputs summary `shouldBe` Map.empty

    it "carries the lock time of the transaction, as the store reports it" $ do
      let locked = storeTxLockedAt 814037 (fakeTxHash 1) (Store.BlockRef 800000 1) [inputFrom (fakeTxHash 0xee, 0) (otherAddr 0) 51000] [outputTo (externalAddr 0) 50000] 1000
      summaryLockTime (summarized locked) `shouldBe` 814037
      summaryLockTime (summarized payment) `shouldBe` 0

    it "carries the version of the transaction and the sequence of each input, in their order, as the store reports them" $ do
      let coin n = OutPoint (fakeTxHash 0xee) n
          spending inputSeq n = Store.StoreInput (coin n) inputSeq BS.empty (addressScript (otherAddr 0)) (Satoshi 25500) [] (Just (otherAddr 0))
          inVersion2 (Store.Transaction b _ l i o d rbf t x s w f) = Store.Transaction b 2 l i o d rbf t x s w f
          sent = inVersion2 (storeTx (fakeTxHash 1) (Store.BlockRef 800000 1) [spending (Sequence 1000) 0, spending (Sequence 0xfffffffd) 1] [outputTo (externalAddr 0) 50000] 1000)
      (summaryVersion (summarized sent), summarySequences (summarized sent)) `shouldBe` (2, [1000, 0xfffffffd])

    it "sees an address the portfolio does not have as an outsider's" $ do
      let summary = storeSummary Map.empty payment
      involvesWallet summary `shouldBe` False
      summaryAmount summary `shouldBe` 0
      summaryOtherOutputs summary `shouldBe` Map.fromList [(externalAddr 0, 50000)]
      involvesWallet paymentSummary `shouldBe` True

    it "sets apart an output at an address the network cannot write, a SegWit one on Bitcoin Cash, keeping no address for it" $ do
      -- Bitcoin Cash has no address for the script, so the store names none.
      -- The output is kept as one that pays no address.
      let txPaying from to = storeTx (fakeTxHash 9) (Store.BlockRef 800000 4) [inputFrom (fakeTxHash 0xee, 0) from 31000] [to] 1000
          onBch = storeSummary Map.empty (txPaying (keyHashOn (otherAddr 0)) toSegwitOnBch)
      summaryOtherOutputs onBch `shouldBe` Map.empty
      summaryNonStdOutputs onBch `shouldBe` [Store.StoreOutput (Satoshi 30000) (addressScript segwitAddr) Nothing Nothing]
      summaryOtherOutputs (storeSummary Map.empty (txPaying (otherAddr 0) (outputTo segwitAddr 30000))) `shouldBe` Map.fromList [(segwitAddr, 30000)]

    it "sets apart an input from an address the network cannot write, keeping no address for it" $ do
      let tx = storeTx (fakeTxHash 9) (Store.BlockRef 800000 4) [fromSegwitOnBch] [outputTo (keyHashOn (otherAddr 0)) 30000] 1000
          onBch = storeSummary Map.empty tx
      summaryOtherInputs onBch `shouldBe` Map.empty
      summaryNonStdInputs onBch `shouldBe` [Store.StoreInput (OutPoint (fakeTxHash 0xee) 0) (Sequence 0xffffffff) BS.empty (addressScript segwitAddr) (Satoshi 31000) [] Nothing]

    -- Bitcoin Cash has no address for a SegWit script
    it "writes the summary of such a transaction in JSON, the output and the input without an address" $ do
      let tx = storeTx (fakeTxHash 9) (Store.BlockRef 800000 4) [fromSegwitOnBch] [toSegwitOnBch] 1000
          json = encode (toJSON (storeSummary Map.empty tx))
          addressesOf key = case eitherDecode json of
            Right (Object o) | Just (Array items) <- KeyMap.lookup key o -> [KeyMap.lookup "address" item | Object item <- toList items]
            _ -> []
      addressesOf "nonstdoutputs" `shouldBe` [Just Null]
      addressesOf "nonstdinputs" `shouldBe` [Just Null]
  where
    -- An output that pays a SegWit script on Bitcoin Cash, and an input
    -- that spends one, as the store reports them: without an address
    toSegwitOnBch :: Store.StoreOutput 'Bch
    toSegwitOnBch = Store.StoreOutput (Satoshi 30000) (addressScript segwitAddr) Nothing Nothing
    fromSegwitOnBch :: Store.StoreInput 'Bch
    fromSegwitOnBch = Store.StoreInput (OutPoint (fakeTxHash 0xee) 0) finalSequence BS.empty (addressScript segwitAddr) (Satoshi 31000) [] Nothing

statusSpec :: Spec
statusSpec =
  describe "The status of a transaction" $ do
    it "knows the id of a transaction on the chain" $
      txInfoHash (TxInfo spendSummary (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []) `shouldBe` Just (fakeTxHash 2)

    it "gives a transaction in preparation its id once it is signed" $ do
      let unsigned = PendingStatus (fakeTxHash 7) Nothing False False Nothing []
          signed = PendingStatus (fakeTxHash 7) (Just (fakeTxHash 2)) False False Nothing []
      (pendingSigned unsigned, txInfoHash (TxInfo spendSummary (Pending unsigned) "" Map.empty Map.empty noTxTags Map.empty [] [])) `shouldBe` (False, Nothing)
      (pendingSigned signed, txInfoHash (TxInfo spendSummary (Pending signed) "" Map.empty Map.empty noTxTags Map.empty [] [])) `shouldBe` (True, Just (fakeTxHash 2))

-- | The pending status of a transaction as written in JSON
pendingOf :: Object -> Either String Object
pendingOf written = case KeyMap.lookup "pending" written of
  Just (Object status) -> Right status
  _ -> Left "No pending status"

-- | A transaction as written in JSON, without the creation time of its
-- pending status, as hw wrote it before it kept the time
withoutCreated :: Object -> Object
withoutCreated written = case KeyMap.lookup "pending" written of
  Just (Object status) -> KeyMap.insert "pending" (Object (KeyMap.delete "created" status)) written
  _ -> written

jsonSpec :: Spec
jsonSpec =
  describe "Transactions in JSON" $ do
    it "writes a transaction on the chain as txs prints it, and reads it back" $ do
      let info = TxInfo spendSummary (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
          json :: String
          json =
            [r|{
              "network": "btc",
              "types": ["bip44"],
              "txid": "0000000000000000000000000000000000000000000000000000000000000002",
              "type": "outgoing",
              "amount": -41000,
              "fee": 1000,
              "feebyte": 4.4,
              "changeinfee": null,
              "size": 226,
              "locktime": 0,
              "version": 1,
              "sequences": [4294967295],
              "myoutputs": {"17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn": {"value": 9000, "path": "/1/0", "type": "bip44", "label": "", "change": true}},
              "otheroutputs": {"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 40000},
              "repeatedoutputs": {},
              "nonstdoutputs": [],
              "myinputs": {
                "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj": {
                  "value": 50000,
                  "path": "/0/0",
                  "type": "bip44",
                  "label": "",
                  "outpoints": [{"txid": "0000000000000000000000000000000000000000000000000000000000000001", "index": 0}]
                }
              },
              "otherinputs": {},
              "nonstdinputs": [],
              "block": {"height": 800001, "position": 1},
              "time": "2023-11-14T22:13:20Z",
              "confirmations": 3,
              "dead": false,
              "replacedby": [],
              "pending": null,
              "label": "",
              "inputlabels": {},
              "otherportfolios": {},
              "tags": [],
              "addresstags": {},
              "keptaddresstags": [],
              "contacts": {},
              "pastgap": [],
              "rivals": []
            }|]
      eitherDecode (cs json) `shouldBe` Right (toJSON info)
      decode (cs json) `shouldBe` Just info

    -- The total of the address stays under otheroutputs, for a script
    -- that reads that key alone
    it "writes what each output pays an address paid in several outputs under repeatedoutputs, in the order of the transaction" $ do
      let info = TxInfo twoOutputsSummary (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
          written = eitherDecode (encode info) :: Either String Object
      (KeyMap.lookup "repeatedoutputs" <$> written)
        `shouldBe` Right (Just (object ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" .= [25000 :: Int, 15000]]))
      (KeyMap.lookup "otheroutputs" <$> written)
        `shouldBe` Right (Just (object ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" .= (40000 :: Int)]))
      decode (encode info) `shouldBe` Just info

    -- Stored before hw kept the time, until the next sync
    it "writes a transaction on the chain without its time as null" $ do
      let info = TxInfo spendSummary (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) Nothing 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
      decode (encode info) `shouldBe` Just info
      let written = eitherDecode (encode info) :: Either String Object
      (KeyMap.lookup "time" <$> written) `shouldBe` Right (Just Null)

    it "writes the transactions that replaced a dead transaction under replacedby, each by its txid in full" $ do
      let info = TxInfo spendSummary (OnChain (ChainStatus (fakeTxHash 2) (Store.MemRef 1700000000) (Just seenTime) 0 True [a1075db5First])) "" Map.empty Map.empty noTxTags Map.empty [] []
          written = eitherDecode (encode info) :: Either String Object
      (KeyMap.lookup "replacedby" <$> written)
        `shouldBe` Right (Just (toJSON ["a1075db5c0ffee00000000000000000000000000000000000000000000000001" :: Text]))
      decode (encode info) `shouldBe` Just info

    it "writes a transaction in preparation with its state, and the block of one that is nowhere yet" $ do
      let info = TxInfo paymentSummary (Pending (PendingStatus (fakeTxHash 7) (Just (fakeTxHash 1)) True False (Just seenTime) [])) "" Map.empty Map.empty noTxTags Map.empty [] []
          json :: String
          json =
            [r|{
              "network": "btc",
              "types": ["bip44"],
              "txid": "0000000000000000000000000000000000000000000000000000000000000001",
              "type": "incoming",
              "amount": 50000,
              "fee": 1000,
              "feebyte": 4.4,
              "changeinfee": null,
              "size": 226,
              "locktime": 0,
              "version": 1,
              "sequences": [4294967295],
              "myoutputs": {"1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj": {"value": 50000, "path": "/0/0", "type": "bip44", "label": "", "change": false}},
              "otheroutputs": {},
              "repeatedoutputs": {},
              "nonstdoutputs": [],
              "myinputs": {},
              "otherinputs": {"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 51000},
              "nonstdinputs": [],
              "block": {"mempool": 0},
              "time": null,
              "confirmations": 0,
              "dead": false,
              "replacedby": [],
              "pending": {
                "nosighash": "0000000000000000000000000000000000000000000000000000000000000007",
                "signed": true,
                "online": true,
                "conflicted": false,
                "created": "2023-11-14T22:13:20Z",
                "replaces": []
              },
              "label": "",
              "inputlabels": {},
              "otherportfolios": {},
              "tags": [],
              "addresstags": {},
              "keptaddresstags": [],
              "contacts": {},
              "pastgap": [],
              "rivals": []
            }|]
      eitherDecode (cs json) `shouldBe` Right (toJSON info)
      decode (cs json) `shouldBe` Just info

    it "writes the outputs that a recovery would not find under pastgap, each with its path, the last address in use before it and the gap" $ do
      let info = (txHeldPending spendSummary) {txInfoPastGap = [PastGap (legacyPath (Deriv :/ idx 1 :/ idx 30)) (Just (Deriv :/ idx 1 :/ idx 2)) 20, PastGap (segwitPath (Deriv :/ idx 0 :/ idx 25)) Nothing 20]}
          written = eitherDecode (encode info) :: Either String Object
      (KeyMap.lookup "pastgap" <$> written)
        `shouldBe` Right
          ( Just
              ( toJSON
                  [ object ["path" .= ("/1/30" :: Text), "type" .= ("bip44" :: Text), "after" .= ("/1/2" :: Text), "gap" .= (20 :: Int)],
                    object ["path" .= ("/0/25" :: Text), "type" .= ("bip84" :: Text), "after" .= Null, "gap" .= (20 :: Int)]
                  ]
              )
          )
      decode (encode info) `shouldBe` Just info

    -- The first is of the portfolio of the view, and the second of the
    -- portfolio 1 of the first wallet
    it "writes the pending transactions that hold a coin of the transaction under rivals, each with the coin, its portfolio, its hold and whether it was sent" $ do
      let info =
            (txOfFile spendSummary)
              { txInfoRivals =
                  [ Rival (OutPoint a1075db5First 0) True b2d4f6a8Txid Nothing SpendsCoin False,
                    Rival (OutPoint a1075db5Second 1) False b2d4f6a8Txid (Just (PortfolioRef 0 1)) ReplacesItsPayment True
                  ]
              }
          expected =
            [r|[ { "coin": {"txid": "a1075db5c0ffee00000000000000000000000000000000000000000000000001", "index": 0},
                   "inwallet": true,
                   "pending": "b2d4f6a8c0ffee00000000000000000000000000000000000000000000000001",
                   "portfolio": null,
                   "hold": "spends",
                   "sent": false
                 },
                 { "coin": {"txid": "a1075db5c0ffee00000000000000000000000000000000000000000000000002", "index": 1},
                   "inwallet": false,
                   "pending": "b2d4f6a8c0ffee00000000000000000000000000000000000000000000000001",
                   "portfolio": {"wallet": 0, "portfolio": 1},
                   "hold": "replaces",
                   "sent": true
                 }
               ]|]
      (KeyMap.lookup "rivals" <$> (eitherDecode (encode info) :: Either String Object))
        `shouldBe` (Just <$> eitherDecode (cs (expected :: String)))
      decode (encode info) `shouldBe` Just info

    -- The network is that of the pool the transaction is shown for
    it "writes the network of a transaction among its keys" $ do
      let info = TxInfo paymentSummary (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
      (KeyMap.lookup "network" <$> (eitherDecode (encode (infoOn info :: TxInfo 'Bch)) :: Either String Object)) `shouldBe` Right (Just "bch")
      (KeyMap.lookup "network" <$> (eitherDecode (encode (infoOn info :: TxInfo 'BtcTest4)) :: Either String Object)) `shouldBe` Right (Just "btctest4")

    it "writes the types of the portfolio's addresses a transaction involves among its keys, both for one between a bip44 and a bip84 address" $ do
      let transfer = spendingStoreTx (fakeTxHash 3) (Store.BlockRef 800001 2) (fakeTxHash 1, 0) (externalAddr 0) [(segwitExternalAddr 0, 49000)]
          info = TxInfo (storeSummary bothTypesPaths transfer) (OnChain (ChainStatus (fakeTxHash 3) (Store.BlockRef 800001 2) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
      (KeyMap.lookup "types" <$> (eitherDecode (encode info) :: Either String Object)) `shouldBe` Right (Just (toJSON ["bip44" :: Text, "bip84"]))
      decode (encode info) `shouldBe` Just info

    it "writes no type for a transaction that involves no address of the portfolio" $ do
      let info = TxInfo (storeSummary Map.empty payment) (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
      (KeyMap.lookup "types" <$> (eitherDecode (encode info) :: Either String Object)) `shouldBe` Right (Just (toJSON ([] :: [Text])))

    it "writes an address of a bip84 account of the portfolio with its type, and reads it back" $ do
      let output = MyOutputs 49000 (PoolPath Bip84 (Deriv :/ idx 0 :/ idx 0)) ""
          json :: String
          json = "{\"value\": 49000, \"path\": \"/0/0\", \"type\": \"bip84\", \"label\": \"\"}"
      eitherDecode (cs json) `shouldBe` Right (toJSON output)
      eitherDecode (cs json) `shouldBe` Right output

    it "writes an address of another portfolio with its wallet, its portfolio, its path, its type and its label, and reads it back" $ do
      let held = HeldElsewhere (PortfolioRef 0 1) (legacyPath (Deriv :/ idx 0 :/ idx 0)) "Savings"
          json :: String
          json = "{\"wallet\": 0, \"portfolio\": 1, \"path\": \"/0/0\", \"type\": \"bip44\", \"label\": \"Savings\"}"
      eitherDecode (cs json) `shouldBe` Right (toJSON held)
      eitherDecode (cs json) `shouldBe` Right held

    -- The spending pays 40000 to the first receiving address of portfolio
    -- 1 of the wallet, which stays among the outputs to others
    it "writes the addresses another portfolio holds by address under otherportfolios, and reads them back" $ do
      let toPortfolio1 = spendSummary {summaryOtherOutputs = Map.fromList [(account1Addr, 40000)]}
          held = Map.fromList [(account1Addr, HeldElsewhere (PortfolioRef 0 1) (legacyPath (Deriv :/ idx 0 :/ idx 0)) "Savings")]
          info = TxInfo toPortfolio1 (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 3 False [])) "" Map.empty held noTxTags Map.empty [] []
          written = eitherDecode (encode info) :: Either String Object
          json :: String
          json = "{\"17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo\": {\"wallet\": 0, \"portfolio\": 1, \"path\": \"/0/0\", \"type\": \"bip44\", \"label\": \"Savings\"}}"
          outputs :: String
          outputs = "{\"17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo\": 40000}"
      (KeyMap.lookup "otherportfolios" <$> written) `shouldBe` (Just <$> eitherDecode (cs json))
      (KeyMap.lookup "otheroutputs" <$> written) `shouldBe` (Just <$> eitherDecode (cs outputs))
      decode (encode info) `shouldBe` Just info

    it "writes the label of a transaction among its other keys" $ do
      let info = TxInfo paymentSummary (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 3 False [])) "Salary" Map.empty Map.empty noTxTags Map.empty [] []
      (KeyMap.lookup "label" <$> (eitherDecode (encode info) :: Either String Object)) `shouldBe` Right (Just "Salary")
      decode (encode info) `shouldBe` Just info

    -- 'internalSummary': /0/0 pays 40000 to /0/1 and 9000 to /1/0, the
    -- change address
    it "writes whether each address of the portfolio the transaction pays is its change, under change" $ do
      let info = TxInfo internalSummary (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
      ownOutputsIn (toJSON info)
        `shouldBe` [ [ ("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True),
                       ("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", 40000, Just False)
                     ]
                   ]

    -- As hw wrote it before an answer said which address is the change
    it "reads a transaction written without the key change of its addresses" $ do
      let info = TxInfo internalSummary (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
          withoutKey :: Value -> Value
          withoutKey (Object address) = Object (KeyMap.delete "change" address)
          withoutKey other = other
          eachWithoutKey :: Value -> Value
          eachWithoutKey (Object paid) = Object (KeyMap.map withoutKey paid)
          eachWithoutKey other = other
          written = KeyMap.adjust eachWithoutKey "myoutputs" <$> eitherDecode (encode info)
      (ownOutputsIn . Object <$> written)
        `shouldBe` Right
          [ [ ("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Nothing),
              ("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", 40000, Nothing)
            ]
          ]
      (decode . encode . Object <$> written) `shouldBe` Right (Just info)

    -- As hw wrote it before transactions had labels
    it "reads a transaction written without a label as one without a label" $ do
      let info = TxInfo paymentSummary (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
      (decode . encode . Object . KeyMap.delete "label" <$> eitherDecode (encode info)) `shouldBe` Right (Just info)

    -- One the wallet does not hold, read from a file, has none
    it "writes no creation time for a transaction in preparation that has none as null" $ do
      let info = TxInfo paymentSummary (Pending (PendingStatus (fakeTxHash 7) Nothing False False Nothing [])) "" Map.empty Map.empty noTxTags Map.empty [] []
      decode (encode info) `shouldBe` Just info
      (KeyMap.lookup "created" <$> (pendingOf =<< eitherDecode (encode info))) `shouldBe` Right (Just Null)

    -- As hw wrote it before it kept the time
    it "reads a transaction in preparation without its creation time" $ do
      let info = TxInfo paymentSummary (Pending (PendingStatus (fakeTxHash 7) Nothing False False Nothing [])) "" Map.empty Map.empty noTxTags Map.empty [] []
      (decode . encode . Object . withoutCreated <$> eitherDecode (encode info)) `shouldBe` Right (Just info)

    -- A database made before the fee rate had a decimal holds the rate cut
    -- to a whole number. The rate is the fee over the size, whatever was
    -- stored: 1000 / 226 = 4.42
    it "reads a summary stored with a whole fee rate, and still gives its rate with a decimal" $ do
      let json :: String
          json =
            [r|{
              "type": "incoming", "amount": 50000, "fee": 1000, "feebyte": 4, "size": 226, "locktime": 0, "version": 1, "sequences": [4294967295],
              "myoutputs": {"1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj": {"value": 50000, "path": "/0/0", "type": "bip44", "label": ""}},
              "otheroutputs": {}, "nonstdoutputs": [], "myinputs": {}, "otherinputs": {"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 51000}, "nonstdinputs": []
            }|]
          parsed :: Either String (TxSummary 'Btc)
          parsed = parseEither parseJSON =<< eitherDecode (cs json)
      parsed `shouldBe` Right paymentSummary
      (feeRateText <$> parsed) `shouldBe` Right "4.4"

    it "refuses a stored summary with an address that is not one of the network" $ do
      let json :: String
          json =
            [r|{
              "type": "incoming", "amount": 50000, "fee": 1000, "feebyte": 4.4, "size": 226, "locktime": 0, "version": 1, "sequences": [4294967295],
              "myoutputs": {"nonsense": {"value": 50000, "path": "/0/0", "type": "bip44", "label": ""}},
              "otheroutputs": {}, "nonstdoutputs": [], "myinputs": {}, "otherinputs": {}, "nonstdinputs": []
            }|]
          parsed :: Either String (TxSummary 'Btc)
          parsed = parseEither parseJSON =<< eitherDecode (cs json)
      parsed `shouldBe` Left "Error in $: Invalid address nonsense"

storingSpec :: Spec
storingSpec =
  describe "Storing summaries" $ do
    it "stores a summary at its block, alive" $
      inDatabaseE $ do
        pool <- testPool
        record pool payment `dbShouldBeE` True
        row <- lift (storedRow pool (fakeTxHash 1)) >>= liftMaybe "The summary is not stored"
        liftIO $ do
          dBTxInfoBlockRef row `shouldBe` encodeSerial (Store.BlockRef 800000 1)
          dBTxInfoDead row `shouldBe` False
        record pool (paymentAt (Store.MemRef 1700000000)) `dbShouldBeE` True
        (fmap dBTxInfoBlockRef <$> lift (storedRow pool (fakeTxHash 1))) `dbShouldBeE` Just (encodeSerial (Store.MemRef 1700000000))

    -- 01 for a block, then 0xffffffff - 800000 = 0xfff3caff and
    -- 0xffffffff - 1 = 0xfffffffe
    it "stores the block of a transaction as its height, then its position, each counted down from the highest" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        (fmap dBTxInfoBlockRef <$> lift (storedRow pool (fakeTxHash 1))) `dbShouldBeE` Just (hexBytes "01fff3cafffffffffe")

    -- 00 for the mempool, then 0xffffffffffffffff - 1700000000 =
    -- 0xffffffff9aac0eff
    it "stores the time an unconfirmed transaction was seen in place of a block, counted down from the highest" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.MemRef 1700000000))
        (fmap dBTxInfoBlockRef <$> lift (storedRow pool (fakeTxHash 1))) `dbShouldBeE` Just (hexBytes "00ffffffff9aac0eff")

    it "starts the blocks, among the stored places, at the highest height and position" $
      firstBlockRef `shouldBe` hexBytes "010000000000000000"

    -- 1000 / 226 = 4.42, cut to 4.4
    it "stores the summary of a payment received as this JSON, without a space, its keys sorted" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        (fmap dBTxInfoBlob <$> lift (storedRow pool (fakeTxHash 1)))
          `dbShouldBeE` Just
            "{\"amount\":50000,\"changeinfee\":null,\"fee\":1000,\"feebyte\":4.4,\"locktime\":0,\"myinputs\":{},\
            \\"myoutputs\":{\"1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\":{\"label\":\"\",\"path\":\"/0/0\",\"type\":\"bip44\",\"value\":50000}},\
            \\"nonstdinputs\":[],\"nonstdoutputs\":[],\"otherinputs\":{\"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\":51000},\"otheroutputs\":{},\
            \\"repeatedoutputs\":{},\"sequences\":[4294967295],\"size\":226,\"type\":\"incoming\",\"version\":1}"

    -- 40000 and the fee of 1000 leave the portfolio: -41000
    it "stores the summary of a payment made as this JSON, with the coins it spends" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool spend
        (fmap dBTxInfoBlob <$> lift (storedRow pool (fakeTxHash 2)))
          `dbShouldBeE` Just
            "{\"amount\":-41000,\"changeinfee\":null,\"fee\":1000,\"feebyte\":4.4,\"locktime\":0,\
            \\"myinputs\":{\"1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\":{\"label\":\"\",\"outpoints\":[{\"index\":0,\"txid\":\"0000000000000000000000000000000000000000000000000000000000000001\"}],\"path\":\"/0/0\",\"type\":\"bip44\",\"value\":50000}},\
            \\"myoutputs\":{\"17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn\":{\"label\":\"\",\"path\":\"/1/0\",\"type\":\"bip44\",\"value\":9000}},\
            \\"nonstdinputs\":[],\"nonstdoutputs\":[],\"otherinputs\":{},\"otheroutputs\":{\"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\":40000},\
            \\"repeatedoutputs\":{},\"sequences\":[4294967295],\"size\":226,\"type\":\"outgoing\",\"version\":1}"

    -- The output is OP_RETURN with the two bytes "hw", and the input has a
    -- script of one byte, OP_1, which pays no address. 500 of 1500 are the
    -- fee: 500 / 226 = 2.21.
    it "stores an input and an output without an address with their scripts, in hexadecimal" $
      inDatabaseE $ do
        pool <- testPool
        let noAddressIn = Store.StoreInput (OutPoint (fakeTxHash 9) 0) (Sequence 0xffffffff) BS.empty (hexBytes "51") (Satoshi 1500) [] Nothing
            noAddressOut = Store.StoreOutput (Satoshi 0) (hexBytes "6a026877") Nothing Nothing
        _ <- record pool (storeTx (fakeTxHash 5) (Store.BlockRef 800000 2) [noAddressIn] [outputTo (externalAddr 0) 1000, noAddressOut] 500)
        (fmap dBTxInfoBlob <$> lift (storedRow pool (fakeTxHash 5)))
          `dbShouldBeE` Just
            "{\"amount\":1000,\"changeinfee\":null,\"fee\":500,\"feebyte\":2.2,\"locktime\":0,\"myinputs\":{},\
            \\"myoutputs\":{\"1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\":{\"label\":\"\",\"path\":\"/0/0\",\"type\":\"bip44\",\"value\":1000}},\
            \\"nonstdinputs\":[{\"address\":null,\"coinbase\":false,\"output\":0,\"pkscript\":\"51\",\"sequence\":4294967295,\"sigscript\":\"\",\
            \\"txid\":\"0000000000000000000000000000000000000000000000000000000000000009\",\"value\":1500,\"witness\":[]}],\
            \\"nonstdoutputs\":[{\"address\":null,\"pkscript\":\"6a026877\",\"spender\":null,\"spent\":false,\"value\":0}],\
            \\"otherinputs\":{},\"otheroutputs\":{},\"repeatedoutputs\":{},\"sequences\":[4294967295],\"size\":226,\"type\":\"incoming\",\"version\":1}"

    it "reports no change when the same summary comes again, and a change when its block moves" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.MemRef 1700000000))
        first <- lift $ storedRow pool (fakeTxHash 1)
        record pool (paymentAt (Store.MemRef 1700000000)) `dbShouldBeE` False
        lift (storedRow pool (fakeTxHash 1)) `dbShouldBeE` first
        -- Confirmed in a block: the row keeps the time it was first stored
        record pool payment `dbShouldBeE` True
        (fmap dBTxInfoCreated <$> lift (storedRow pool (fakeTxHash 1))) `dbShouldBeE` (dBTxInfoCreated <$> first)
        listedBlocks pool `dbShouldBeE` [(Store.BlockRef 800000 1, 1)]

    it "stores the time the store gives the transaction" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        (fmap dBTxInfoTime <$> lift (storedRow pool (fakeTxHash 1))) `dbShouldBeE` Just seenTime

    it "maps the live transactions to their blocks, leaving the dead ones out" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool spend
        txInfoBlockRefs pool `dbShouldBeE` Map.fromList [(fakeTxHash 1, Store.BlockRef 800000 1), (fakeTxHash 2, Store.BlockRef 800001 1)]
        lift $ markTxInfoDead pool 800001 (fakeTxHash 2)
        txInfoBlockRefs pool `dbShouldBeE` Map.fromList [(fakeTxHash 1, Store.BlockRef 800000 1)]

    it "brings a dead summary back when the store lists the transaction again" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool spend
        lift $ markTxInfoDead pool 800001 (fakeTxHash 2)
        listedDead pool `dbShouldBeE` [True]
        record pool spend `dbShouldBeE` True
        listedDead pool `dbShouldBeE` [False]
        txInfoBlockRefs pool `dbShouldBeE` Map.fromList [(fakeTxHash 2, Store.BlockRef 800001 1)]

    it "marks nothing when the transaction to mark dead is not there" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        lift $ markTxInfoDead pool 800000 (fakeTxHash 9)
        listedDead pool `dbShouldBeE` [False]

    -- The spending is a payment of the pool: it spends the coin of 50000
    -- at the first receiving address. A node may drop it while no block
    -- holds it, and the sync then sends it again from this copy.
    it "keeps the transaction of an unconfirmed payment of the pool, as the store reported it" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (spendAt (Store.MemRef 1700000100))
        (fmap (.droppedTx) <$> droppedPayment pool (fakeTxHash 2))
          `dbShouldBeE` Just (spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 40000), (internalAddr 0, 9000)])

    it "gives an unconfirmed payment of the pool back with its summary and the time the store gave it" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (spendAt (Store.MemRef 1700000100))
        (fmap (\kept -> (kept.droppedSummary, kept.droppedTime)) <$> droppedPayment pool (fakeTxHash 2))
          `dbShouldBeE` Just (spendSummary, seenTime)

    -- The transaction is the vector of Trezor, with a witness: the row takes
    -- whatever transaction it is given with the summary
    it "keeps the transaction as the bytes the network has, its witness among them" $
      inDatabaseE $ do
        pool <- testPool
        tx <- liftMaybe "The vector is no transaction" (eitherToMaybe (decodeSerial (hexBytes trezorNativeTx)))
        _ <- lift $ repsertSummary pool (fakeTxHash 2) (Store.MemRef 1700000100) seenTime spendSummary (Just tx)
        (fmap dBTxInfoRawTx <$> lift (storedRow pool (fakeTxHash 2))) `dbShouldBeE` Just (Just (hexBytes trezorNativeTx))

    -- The payer of a payment received sends it again, not the wallet
    it "keeps no transaction of an unconfirmed payment that the pool received" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.MemRef 1700000000))
        (fmap dBTxInfoRawTx <$> lift (storedRow pool (fakeTxHash 1))) `dbShouldBeE` Just Nothing

    -- No node drops a transaction that a block holds
    it "keeps no transaction of a payment of the pool that a block holds" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool spend
        (fmap dBTxInfoRawTx <$> lift (storedRow pool (fakeTxHash 2))) `dbShouldBeE` Just Nothing

    it "drops the transaction it kept once a block holds the payment" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (spendAt (Store.MemRef 1700000100))
        _ <- record pool spend
        (fmap dBTxInfoRawTx <$> lift (storedRow pool (fakeTxHash 2))) `dbShouldBeE` Just Nothing

    it "drops the transaction it kept once the payment is marked dead" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (spendAt (Store.MemRef 1700000100))
        lift $ markTxInfoDead pool 800001 (fakeTxHash 2)
        (fmap dBTxInfoRawTx <$> lift (storedRow pool (fakeTxHash 2))) `dbShouldBeE` Just Nothing

    it "reports no change when the same unconfirmed payment of the pool comes again" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (spendAt (Store.MemRef 1700000100))
        record pool (spendAt (Store.MemRef 1700000100)) `dbShouldBeE` False

    -- The block puts the spending, at position 2, before the payment it
    -- spends, at position 5
    it "keeps the turn a transaction has in its block when its summary is stored again there" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.BlockRef 800000 5))
        _ <- record pool (spendAt (Store.BlockRef 800000 2))
        orderBlock pool 800000
        record pool (spendAt (Store.BlockRef 800000 2)) `dbShouldBeE` False
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1]

standingSpec :: Spec
standingSpec =
  describe "Where a transaction stands in txs" $ do
    it "moves no row when each spends from rows before it only" $
      spendersLast fst snd [('a', ""), ('b', "a"), ('c', "ab")] `shouldBe` [('a', ""), ('b', "a"), ('c', "ab")]

    it "moves a row that spends from a later one to right after it, and no other" $
      spendersLast fst snd [('b', "a"), ('c', ""), ('a', ""), ('d', "")] `shouldBe` [('c', ""), ('a', ""), ('b', "a"), ('d', "")]

    it "moves a row to after the last of the rows it spends from" $
      spendersLast fst snd [('c', "ab"), ('a', ""), ('d', ""), ('b', "")] `shouldBe` [('a', ""), ('d', ""), ('b', ""), ('c', "ab")]

    it "moves a row that spends from a moved one after it" $
      spendersLast fst snd [('c', "b"), ('b', "a"), ('a', "")] `shouldBe` [('a', ""), ('b', "a"), ('c', "b")]

    it "leaves a row that spends from none of the rows given where it is" $
      spendersLast fst snd [('b', "z"), ('a', "")] `shouldBe` [('b', "z"), ('a', "")]

    -- Position 1 pays, position 5 spends it: the order of a block of
    -- Bitcoin
    it "gives the transactions of a block their own positions when each comes after the ones it spends from" $
      blockStandings 800000 [(fakeTxHash 2, 5, [fakeTxHash 1]), (fakeTxHash 1, 1, [])]
        `shouldBe` [(fakeTxHash 1, InBlock 800000 1 0), (fakeTxHash 2, InBlock 800000 5 0)]

    -- Transaction 2, at position 2, spends transaction 1, at position 5.
    -- Transaction 3, at position 3, spends neither.
    it "gives a transaction the block puts before one it spends from the turn right after that one" $
      blockStandings 800000 [(fakeTxHash 2, 2, [fakeTxHash 1]), (fakeTxHash 3, 3, []), (fakeTxHash 1, 5, [])]
        `shouldBe` [(fakeTxHash 3, InBlock 800000 3 0), (fakeTxHash 1, InBlock 800000 5 0), (fakeTxHash 2, InBlock 800000 5 1)]

    -- Transaction 2 spends transaction 1, and transaction 3 spends
    -- transaction 2. Transaction 4, at position 7, comes after them all.
    it "gives each of a chain of moved transactions one step more, and the next transaction its own position" $
      blockStandings 800000 [(fakeTxHash 3, 1, [fakeTxHash 2]), (fakeTxHash 2, 2, [fakeTxHash 1]), (fakeTxHash 1, 5, []), (fakeTxHash 4, 7, [])]
        `shouldBe` [ (fakeTxHash 1, InBlock 800000 5 0),
                     (fakeTxHash 2, InBlock 800000 5 1),
                     (fakeTxHash 3, InBlock 800000 5 2),
                     (fakeTxHash 4, InBlock 800000 7 0)
                   ]

    it "gives a transaction that spends from another block its own position" $
      blockStandings 800000 [(fakeTxHash 2, 2, [fakeTxHash 9])] `shouldBe` [(fakeTxHash 2, InBlock 800000 2 0)]

    it "stores an unconfirmed transaction as one byte" $
      standingBytes InMempool `shouldBe` hexBytes "00"

    -- 0xffffffff - 800000 = 0xfff3caff, 0xffffffff - 1 = 0xfffffffe,
    -- 0xffffffff - 0 = 0xffffffff
    it "stores a confirmed transaction as its height, then its turn, each counted down from the highest" $
      standingBytes (InBlock 800000 1 0) `shouldBe` hexBytes "01fff3caff01fffffffeffffffff"

    -- 0xffffffffffffffff - 1700000000 = 0xffffffff9aac0eff
    it "stores a dead transaction as the height it died at, then its time, each counted down from the highest" $
      standingBytes (DiedAt 800000 seenTime) `shouldBe` hexBytes "01fff3caff00ffffffff9aac0eff"

    it "sorts the stored standings in the order of txs" $ do
      let inOrder =
            [ InMempool,
              -- Died once the sync had reached block 800001
              DiedAt 800001 (addingSeconds 600),
              DiedAt 800001 seenTime,
              -- The transactions of block 800001, the last turn first
              InBlock 800001 7 1,
              InBlock 800001 7 0,
              InBlock 800001 2 0,
              DiedAt 800000 seenTime,
              InBlock 800000 9 0
            ]
      sort (standingBytes <$> reverse inOrder) `shouldBe` (standingBytes <$> inOrder)

    it "stands a summary in the mempool, or at its own position in its block" $ do
      refStanding (Store.MemRef 1700000000) `shouldBe` InMempool
      refStanding (Store.BlockRef 800000 3) `shouldBe` InBlock 800000 3 0
  where
    -- 14 Nov 2023 22:13:20 UTC and the seconds given: 600 make 22:23:20
    addingSeconds seconds = UTCTime (fromGregorian 2023 11 14) (22 * 3600 + 13 * 60 + 20 + seconds)

listingSpec :: Spec
listingSpec =
  describe "Listing the transactions" $ do
    let cfg = newConfig
        -- Four payments: two in block 800000, one in block 800001, one in
        -- the mempool
        fourPayments pool = do
          _ <- record pool (incomingTx (fakeTxHash 1) (Store.BlockRef 800000 1) (externalAddr 0) 50000)
          _ <- record pool (incomingTx (fakeTxHash 2) (Store.BlockRef 800000 5) (externalAddr 0) 50000)
          _ <- record pool (incomingTx (fakeTxHash 3) (Store.BlockRef 800001 0) (externalAddr 0) 50000)
          _ <- record pool (incomingTx (fakeTxHash 4) (Store.MemRef 1700000000) (externalAddr 0) 50000)
          return ()
    it "lists the mempool first, then the newest blocks first, and within a block the last first" $
      inDatabaseE $ do
        pool <- testPool
        fourPayments pool
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 4, fakeTxHash 3, fakeTxHash 2, fakeTxHash 1]

    it "lists them a page at a time, each page after the last transaction of the one before" $
      inDatabaseE $ do
        pool <- testPool
        fourPayments pool
        listedIds pool Nothing (Just 2) `dbShouldBeE` [fakeTxHash 4, fakeTxHash 3]
        listedIds pool (Just (fakeTxHash 3)) (Just 2) `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1]
        listedIds pool (Just (fakeTxHash 1)) (Just 2) `dbShouldBeE` []

    it "goes on after the last unconfirmed transaction with the newest confirmed one" $
      inDatabaseE $ do
        pool <- testPool
        fourPayments pool
        listedIds pool (Just (fakeTxHash 4)) (Just 1) `dbShouldBeE` [fakeTxHash 3]

    it "lists the oldest block first with --reverse, within a block the first first, and the mempool last" $
      inDatabaseE $ do
        pool <- testPool
        fourPayments pool
        reversedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 1, fakeTxHash 2, fakeTxHash 3, fakeTxHash 4]

    it "lists them a page at a time with --reverse, each page after the last transaction of the one before" $
      inDatabaseE $ do
        pool <- testPool
        fourPayments pool
        reversedIds pool Nothing (Just 2) `dbShouldBeE` [fakeTxHash 1, fakeTxHash 2]
        reversedIds pool (Just (fakeTxHash 2)) (Just 2) `dbShouldBeE` [fakeTxHash 3, fakeTxHash 4]
        reversedIds pool (Just (fakeTxHash 4)) (Just 2) `dbShouldBeE` []

    it "goes on after the newest confirmed transaction with the unconfirmed ones, with --reverse" $
      inDatabaseE $ do
        pool <- testPool
        fourPayments pool
        reversedIds pool (Just (fakeTxHash 3)) (Just 1) `dbShouldBeE` [fakeTxHash 4]

    -- Three rows fill the page, so the unconfirmed payment 4 is left out
    it "stops a page of --reverse before the unconfirmed transactions when the confirmed ones fill it" $
      inDatabaseE $ do
        pool <- testPool
        fourPayments pool
        reversedIds pool Nothing (Just 3) `dbShouldBeE` [fakeTxHash 1, fakeTxHash 2, fakeTxHash 3]

    it "refuses to go on after a transaction the pool does not have" $
      inDatabaseE $ do
        pool <- testPool
        fourPayments pool
        lift $
          dbShouldFailWith "The transaction 0000000000000000000000000000000000000000000000000000000000000005 is not in the portfolio on btc" $
            txsCursorAt UsualOrder pool (fakeTxHash 5)

    -- Block 800000 is dated 1700000600, ten minutes after block 800001
    -- above it, dated 1700000000
    it "lists the confirmed transactions by their blocks, the newest first, whatever the times of the blocks" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.BlockRef 800001 1) (externalAddr 0) 50000)
        _ <- record pool (seenAt 1700000600 (incomingTx (fakeTxHash 2) (Store.BlockRef 800000 1) (externalAddr 0) 30000))
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 1, fakeTxHash 2]
        listedIds pool (Just (fakeTxHash 1)) Nothing `dbShouldBeE` [fakeTxHash 2]

    -- The block of payment 1 is dated an hour ahead, as miners of test
    -- networks date them: 1700000000 + 3600 = 1700003600. Payment 2 is in
    -- the mempool since 1700000600.
    it "lists the unconfirmed transactions first, though a confirmed one has a later time" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (seenAt 1700003600 (incomingTx (fakeTxHash 1) (Store.BlockRef 800001 1) (externalAddr 0) 50000))
        _ <- record pool (seenAt 1700000600 (incomingTx (fakeTxHash 2) (Store.MemRef 1700000600) (externalAddr 0) 30000))
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1]

    it "lists the unconfirmed transactions the newest first, by the time the store first saw each" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (seenAt 1700000600 (incomingTx (fakeTxHash 1) (Store.MemRef 1700000600) (externalAddr 0) 50000))
        _ <- record pool (incomingTx (fakeTxHash 2) (Store.MemRef 1700000000) (externalAddr 0) 30000)
        _ <- record pool (seenAt 1700001200 (incomingTx (fakeTxHash 3) (Store.MemRef 1700001200) (externalAddr 0) 20000))
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 3, fakeTxHash 1, fakeTxHash 2]

    -- The store saw the payment, transaction 1, and its spending,
    -- transaction 2, in the same second. By their ids alone the payment
    -- would come first.
    it "lists an unconfirmed transaction above the one it spends from, though the store saw both in one second" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.MemRef 1700000000))
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1]
        listedIds pool (Just (fakeTxHash 2)) Nothing `dbShouldBeE` [fakeTxHash 1]

    -- The store saw the payment, transaction 1, and its spending,
    -- transaction 2, in the same second
    it "lists an unconfirmed transaction below the one it spends from with --reverse" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.MemRef 1700000000))
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        reversedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 1, fakeTxHash 2]
        reversedIds pool (Just (fakeTxHash 1)) Nothing `dbShouldBeE` [fakeTxHash 2]

    -- Payments 1 and 2 are in the mempool, payment 1 the older. The
    -- listing stopped after payment 1. Then payment 1 confirmed, so it
    -- stands before every unconfirmed transaction.
    it "goes on with the transactions still unconfirmed after one that confirmed since, with --reverse" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.MemRef 1700000000) (externalAddr 0) 50000)
        _ <- record pool (seenAt 1700000600 (incomingTx (fakeTxHash 2) (Store.MemRef 1700000600) (externalAddr 0) 30000))
        cursor <- txsCursorAt ReverseOrder pool (fakeTxHash 1)
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.BlockRef 800001 1) (externalAddr 0) 50000)
        (map (chainTxid . chainOf . listedTxInfo . fst) <$> listedTxsAfter ReverseOrder pool (Just cursor) Nothing) `dbShouldBeE` [fakeTxHash 2]

    -- The store dates the spending ten minutes before the payment it
    -- spends, as a second store behind the same address may
    it "lists an unconfirmed transaction above the one it spends from, though the store dates it earlier" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (seenAt 1700000600 (paymentAt (Store.MemRef 1700000600)))
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1]

    -- A block of Bitcoin Cash is sorted by transaction id. This one puts
    -- the spending at position 2, an unrelated payment at position 3, and
    -- the payment the spending spends at position 5.
    it "lists a transaction above the one it spends from in its block, though the block puts it first, and moves no other" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (spendAt (Store.BlockRef 800000 2))
        _ <- record pool (incomingTx (fakeTxHash 3) (Store.BlockRef 800000 3) (externalAddr 0) 70000)
        _ <- record pool (paymentAt (Store.BlockRef 800000 5))
        orderBlock pool 800000
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1, fakeTxHash 3]
        listedIds pool (Just (fakeTxHash 2)) Nothing `dbShouldBeE` [fakeTxHash 1, fakeTxHash 3]

    it "moves the transactions of a block the pool has no other transaction in nowhere" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.BlockRef 800000 5))
        _ <- record pool (spendAt (Store.BlockRef 800001 2))
        orderBlock pool 800000
        orderBlock pool 800001
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1]

    -- Payment 2 was last seen alive, in the mempool, when the pool had
    -- reached block 800000, where payment 1 is. Payment 3 came later, in
    -- block 800001.
    it "lists a transaction that died in the mempool above the blocks the pool knew when it was last alive, and below the later ones" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.BlockRef 800000 1) (externalAddr 0) 50000)
        _ <- record pool (incomingTx (fakeTxHash 2) (Store.MemRef 1700000000) (externalAddr 0) 30000)
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (incomingTx (fakeTxHash 3) (Store.BlockRef 800001 1) (externalAddr 0) 20000)
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 3, fakeTxHash 2, fakeTxHash 1]
        listedIds pool (Just (fakeTxHash 2)) Nothing `dbShouldBeE` [fakeTxHash 1]

    -- Payment 1 is in block 800000. Payment 2 died in the mempool when
    -- the pool had reached that block. Payment 3 is in block 800001.
    it "lists a transaction that died in the mempool between the same blocks with --reverse" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.BlockRef 800000 1) (externalAddr 0) 50000)
        _ <- record pool (incomingTx (fakeTxHash 2) (Store.MemRef 1700000000) (externalAddr 0) 30000)
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (incomingTx (fakeTxHash 3) (Store.BlockRef 800001 1) (externalAddr 0) 20000)
        reversedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 1, fakeTxHash 2, fakeTxHash 3]
        reversedIds pool (Just (fakeTxHash 2)) Nothing `dbShouldBeE` [fakeTxHash 3]

    it "lists a dead transaction below the unconfirmed ones" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.MemRef 1700000000) (externalAddr 0) 50000)
        _ <- record pool (seenAt 1700000600 (incomingTx (fakeTxHash 2) (Store.MemRef 1700000600) (externalAddr 0) 30000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 1, fakeTxHash 2]

    -- Both were last seen alive when the pool had reached block 800000.
    -- The store first saw transaction 1 at 1700000000 and transaction 2 at
    -- 1700000600.
    it "lists the transactions that died in the mempool at one height the newest first" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.MemRef 1700000000) (externalAddr 0) 50000)
        _ <- record pool (seenAt 1700000600 (incomingTx (fakeTxHash 2) (Store.MemRef 1700000600) (externalAddr 0) 30000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 1)
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1]

    -- Payment 2 died at block 800000. Marked dead again at block 800005,
    -- it stays under payment 3 of block 800003.
    it "leaves a dead transaction where it first died when it is marked dead again" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 2) (Store.MemRef 1700000000) (externalAddr 0) 30000)
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (incomingTx (fakeTxHash 3) (Store.BlockRef 800003 1) (externalAddr 0) 20000)
        lift $ markTxInfoDead pool 800005 (fakeTxHash 2)
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 3, fakeTxHash 2]

    -- Payment 2, of block 800001, was left out by a reorganisation the
    -- pool saw at block 800005. It stays between payment 3 of block 800002
    -- and payment 1 of block 800000.
    it "leaves a confirmed transaction that dies at the place of its block" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.BlockRef 800000 1) (externalAddr 0) 50000)
        _ <- record pool (incomingTx (fakeTxHash 2) (Store.BlockRef 800001 1) (externalAddr 0) 30000)
        _ <- record pool (incomingTx (fakeTxHash 3) (Store.BlockRef 800002 1) (externalAddr 0) 20000)
        lift $ markTxInfoDead pool 800005 (fakeTxHash 2)
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 3, fakeTxHash 2, fakeTxHash 1]

    -- Payment 2 died at block 800000, then the store listed it again, in
    -- block 800002, above payment 3 of block 800001
    it "lists a transaction that comes back to life at its block" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 2) (Store.MemRef 1700000000) (externalAddr 0) 30000)
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (incomingTx (fakeTxHash 3) (Store.BlockRef 800001 1) (externalAddr 0) 20000)
        _ <- record pool (incomingTx (fakeTxHash 2) (Store.BlockRef 800002 1) (externalAddr 0) 30000)
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 3]

    it "counts the confirmations from the best block, one when it is unknown or behind, none in the mempool" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (incomingTx (fakeTxHash 1) (Store.BlockRef 800000 1) (externalAddr 0) 50000)
        _ <- record pool (incomingTx (fakeTxHash 2) (Store.BlockRef 800002 1) (externalAddr 0) 50000)
        _ <- record pool (incomingTx (fakeTxHash 3) (Store.MemRef 1700000000) (externalAddr 0) 50000)
        listedBlocks pool `dbShouldBeE` [(Store.MemRef 1700000000, 0), (Store.BlockRef 800002 1, 1), (Store.BlockRef 800000 1, 1)]
        lift $ updateBest btc (fakeBlockHash 0) 800002 1700000000
        listedBlocks pool `dbShouldBeE` [(Store.MemRef 1700000000, 0), (Store.BlockRef 800002 1, 1), (Store.BlockRef 800000 1, 3)]
        -- The best block of another network does not count
        lift $ updateBest btcTestnet3 (fakeBlockHash 0) 900000 1700000000
        listedBlocks pool `dbShouldBeE` [(Store.MemRef 1700000000, 0), (Store.BlockRef 800002 1, 1), (Store.BlockRef 800000 1, 3)]
        -- A best block behind a transaction's block still confirms it once
        lift $ updateBest btc (fakeBlockHash 0) 800001 1700000000
        listedBlocks pool `dbShouldBeE` [(Store.MemRef 1700000000, 0), (Store.BlockRef 800002 1, 1), (Store.BlockRef 800000 1, 2)]

    it "lists each transaction with the time the store gives it" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        (map (chainTime . chainOf) <$> txsAfter pool Nothing Nothing) `dbShouldBeE` [Just seenTime]

    it "gives a dead transaction no confirmations, and keeps its block" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        lift $ updateBest btc (fakeBlockHash 0) 800002 1700000000
        lift $ markTxInfoDead pool 800002 (fakeTxHash 1)
        (map chainOf <$> txsAfter pool Nothing Nothing) `dbShouldBeE` [ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 0 True []]

    it "fills in the labels of the portfolio's addresses as they are today" $
      inDatabaseE $ do
        pool <- testPool
        (accId, _) <- testNewAcc
        _ <- genExtAddress cfg accId "Rent"
        _ <- nextChangeAddress cfg accId []
        _ <- record pool spend
        listedLabels pool `dbShouldBeE` [(["Rent"], [""])]
        _ <- setAddrLabel accId 0 "Salary"
        listedLabels pool `dbShouldBeE` [(["Salary"], [""])]

    it "refuses a stored summary that does not decode, naming the transaction" $
      inDatabaseE $ do
        pool <- testPool
        lift $ P.insert_ $ DBTxInfo pool.poolPortfolio "btc" (hashBytes (fakeTxHash 9)) (encodeSerial (Store.BlockRef 800000 1)) (standingBytes (InBlock 800000 1 0)) seenTime 0 "nonsense" False fixtureTime Nothing
        lift $
          dbShouldFailWith "The stored summary of transaction 0000000000000000000000000000000000000000000000000000000000000009 does not decode" $
            txsAfter pool Nothing Nothing

    it "gives each transaction the label the portfolio gave it" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool spend
        lift $ setTxLabel pool (fakeTxHash 1) "Salary"
        -- The spending first: it is in the newer block
        (map txInfoLabel <$> txsAfter pool Nothing Nothing) `dbShouldBeE` ["", "Salary"]

    -- The spending spends the coin of the payment
    it "fills in the labels the coins each transaction spends show, by the transaction that paid them" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool spend
        lift $ setTxLabel pool (fakeTxHash 1) "Salary"
        (map txInfoInputLabels <$> txsAfter pool Nothing Nothing) `dbShouldBeE` [Map.fromList [(fakeTxHash 1, "Salary")], Map.empty]

    -- The page holds the spending alone: the payment that paid its coin
    -- is the newest transaction of the next page
    it "shows on a page the label of a coin whose payment is on another page" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool spend
        lift $ setTxLabel pool (fakeTxHash 1) "Salary"
        (map txInfoInputLabels <$> txsAfter pool Nothing (Just 1)) `dbShouldBeE` [Map.fromList [(fakeTxHash 1, "Salary")]]

    -- Transaction 1 is the payment, labelled. Transaction 2 spends it,
    -- with a label that shows on no coin. The pool has no transaction 3.
    it "gives the labels of the coins of several transactions at once, those that show one" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool spend
        lift $ setTxLabel pool (fakeTxHash 1) "Salary"
        lift $ setTxLabel pool (fakeTxHash 2) "Rent"
        lift $ setTxLabel pool (fakeTxHash 3) "Elsewhere"
        lift (coinLabels pool [fakeTxHash 1, fakeTxHash 2, fakeTxHash 3]) `dbShouldBeE` Map.fromList [(fakeTxHash 1, "Salary")]

    it "shows on a coin the label of the payment that paid it to the portfolio" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        lift $ setTxLabel pool (fakeTxHash 1) "Salary"
        lift $ coinLabel pool (fakeTxHash 1) `dbShouldBe` "Salary"

    -- The label says what the payment was for, not what its change is
    it "shows no label on the change of a payment the portfolio made" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool spend
        lift $ setTxLabel pool (fakeTxHash 2) "Rent"
        lift $ coinLabel pool (fakeTxHash 2) `dbShouldBe` ""

    it "shows no label on a coin of a transaction the portfolio has no label for, or does not have" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        lift $ coinLabel pool (fakeTxHash 1) `dbShouldBe` ""
        lift $ setTxLabel pool (fakeTxHash 3) "Elsewhere"
        lift $ coinLabel pool (fakeTxHash 3) `dbShouldBe` ""

    -- The sync rewrites a summary when its transaction moves to another
    -- block, and marks it dead when the transaction is replaced
    it "keeps the label of a transaction whose summary the sync rewrites, then marks dead" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool spend
        lift $ setTxLabel pool (fakeTxHash 2) "Rent"
        _ <- record pool (spendAt (Store.BlockRef 800002 4))
        (map txInfoLabel <$> txsAfter pool Nothing Nothing) `dbShouldBeE` ["Rent"]
        lift $ markTxInfoDead pool 800002 (fakeTxHash 2)
        (map txInfoLabel <$> txsAfter pool Nothing Nothing) `dbShouldBeE` ["Rent"]

    -- Without a best block, a transaction in a block has one confirmation
    it "gives one transaction of the portfolio as txs lists it, with its label" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        lift $ setTxLabel pool (fakeTxHash 1) "Salary"
        storedTxInfo pool (fakeTxHash 1)
          `dbShouldBeE` Just (TxInfo paymentSummary (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 1 False [])) "Salary" Map.empty Map.empty noTxTags Map.empty [] [])

    it "gives no transaction the portfolio does not have" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        storedTxInfo pool (fakeTxHash 9) `dbShouldBeE` Nothing

    -- The spending, with something of each kind that the database tells
    -- of a transaction: its label, the label Rent and the tag kyc of the
    -- address it spends from, the label of the payment on its coin, its
    -- own tag in red, and the contact it pays. The payment is listed
    -- below it.
    it "shows a transaction in a listing of several as it shows it alone" $
      inDatabaseE $ do
        pool <- testPool
        (accId, _) <- testNewAcc
        rentAddress <- genExtAddress cfg accId "Rent"
        _ <- record pool payment
        _ <- record pool spend
        lift $ setTxLabel pool (fakeTxHash 1) "Salary"
        lift $ setTxLabel pool (fakeTxHash 2) "March"
        lift $ tagAddress rentAddress [kycTag]
        lift $ tagTx pool (fakeTxHash 2) [rentTag]
        lift $ setTagColor rentTag (Just TagRed)
        addContactDated btc (otherAddr 0) "Landlord" seenTime
        let shown =
              TxInfo
                spendFromRent
                (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 1 False []))
                "March"
                (Map.fromList [(fakeTxHash 1, "Salary")])
                Map.empty
                (TxTags [ShownTag rentTag (Just TagRed)] (Map.fromList [(externalAddr 0, [ShownTag kycTag Nothing])]) [])
                (Map.fromList [(otherAddr 0, Contact "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" "Landlord" [] seenTime)])
                []
                []
        (take 1 <$> txsAfter pool Nothing Nothing) `dbShouldBeE` [shown]
        storedTxInfo pool (fakeTxHash 2) `dbShouldBeE` Just shown

    -- Each payment is labelled and spent by the transaction after it, so
    -- every second transaction shows the label of a coin: 4
    -- transactions, then 40. The statements: 2 for the rows, 1 for the
    -- best block, 1 for the block the pool reached, 1 for the labels, 3 for
    -- the rows of the addresses (the
    -- accounts of the pool, then the addresses of its bip44 account and
    -- of its bip84 one), 1 for the labels of the coins, 3 for the tags
    -- (those of the transactions, the accounts, those of the addresses),
    -- 3 for the accounts of the database (the wallet, its portfolio, its
    -- accounts), 1 for the contacts, 1 for the balance:
    -- 2 + 1 + 1 + 1 + 3 + 1 + 3 + 3 + 1 + 1 = 17.
    it "reads a listing of forty transactions in as many statements as one of four" $
      inDatabaseE $ do
        pool <- testPool
        let paidAndSpent n = do
              _ <- record pool (incomingTx (fakeTxHash (2 * n - 1)) (Store.BlockRef (800000 + fromIntegral n) 1) (externalAddr 0) 50000)
              _ <- record pool (spendingStoreTx (fakeTxHash (2 * n)) (Store.BlockRef (800000 + fromIntegral n) 2) (fakeTxHash (2 * n - 1), 0) (externalAddr 0) [(otherAddr 0, 49000)])
              lift $ setTxLabel pool (fakeTxHash (2 * n - 1)) "Salary"
            statementsOfListing = snd <$> lift (countingStatements (runExceptT (txsAfter pool Nothing Nothing)))
        mapM_ paidAndSpent [1, 2]
        statementsOfListing `dbShouldBeE` 17
        mapM_ paidAndSpent [3 .. 20]
        statementsOfListing `dbShouldBeE` 17

    it "gives the summary rows of the transactions the pool has, among those asked for" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool spend
        (sort . map dBTxInfoAmount <$> lift (summaryRowsAmong pool (hashBytes <$> [fakeTxHash 1, fakeTxHash 2, fakeTxHash 9]))) `dbShouldBeE` [-41000, 50000]

    it "finds the ids of the portfolio that start with the digits typed, in either case, for the shell" $
      inDatabaseE $ do
        pool <- testPool
        lift $ do
          _ <- repsertSummary pool idAb (Store.BlockRef 800000 1) seenTime paymentSummary Nothing
          _ <- repsertSummary pool idCd (Store.BlockRef 800000 2) seenTime paymentSummary Nothing
          txidsStarting pool "ab" 21 `dbShouldBe` [idAb]
          txidsStarting pool "AB" 21 `dbShouldBe` [idAb]
          txidsStarting pool "ef" 21 `dbShouldBe` []
          -- In the order of the ids, up to the count
          txidsStarting pool "" 21 `dbShouldBe` [idAb, idCd]
          txidsStarting pool "" 1 `dbShouldBe` [idAb]

    -- A short id names the txids that start with its 8 digits, ab000000
    -- here: the lowest and the highest of them, and not ab000001, the next
    -- short id
    it "finds the txids of the portfolio that have the short id, from the lowest to the highest, and no other" $
      inDatabaseE $ do
        pool <- testPool
        lift $ do
          forM_ [lowestAb, highestAb, nextAb, idCd] $ \tid ->
            repsertSummary pool tid (Store.BlockRef 800000 1) seenTime paymentSummary Nothing
          (sort . map txHashToHex <$> txidsWith pool (typedShortId "ab000000"))
            `dbShouldBe` [ "ab00000000000000000000000000000000000000000000000000000000000000",
                           "ab000000ffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
                         ]

    it "finds the txids that have the short id in every portfolio, a txid two portfolios hold once" $
      inDatabaseE $ do
        pool <- testPool
        otherPool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
        lift $ do
          _ <- repsertSummary pool lowestAb (Store.BlockRef 800000 1) seenTime paymentSummary Nothing
          _ <- repsertSummary otherPool lowestAb (Store.BlockRef 800000 1) seenTime paymentSummary Nothing
          _ <- repsertSummary otherPool highestAb (Store.BlockRef 800000 2) seenTime paymentSummary Nothing
          (sort . map txHashToHex <$> walletTxidsWith (typedShortId "ab000000"))
            `dbShouldBe` [ "ab00000000000000000000000000000000000000000000000000000000000000",
                           "ab000000ffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
                         ]

    it "lists the transactions of the pool alone" $
      inDatabaseE $ do
        pool <- testPool
        otherPool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
        _ <- record pool payment
        -- A payment to the second wallet's first address
        let otherPaths = Map.fromList [(externalAddr2, legacyPath (Deriv :/ idx 0 :/ idx 0))]
            otherPayment = incomingTx (fakeTxHash 8) (Store.BlockRef 800000 2) externalAddr2 70000
        _ <- lift $ repsertSummary otherPool (fakeTxHash 8) (Store.BlockRef 800000 2) seenTime (storeSummary otherPaths otherPayment) Nothing
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 1]
        listedIds otherPool Nothing Nothing `dbShouldBeE` [fakeTxHash 8]

    -- A transaction from before the fork of Bitcoin Cash has the same id
    -- on both chains
    it "keeps the transactions of each network of a portfolio apart" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        _ <- record (portfolioPool portfolio btc) payment
        listedIds (portfolioPool portfolio btc) Nothing Nothing `dbShouldBeE` [fakeTxHash 1]
        listedIds (portfolioPool portfolio bch) Nothing Nothing `dbShouldBeE` []

-- A transaction of a portfolio may pay, or spend from, an address of
-- another portfolio of the database. Its summary counts that address
-- among those of others, and the database tells where it is. The test
-- wallet is wallet 0. Its portfolio 0 holds the pool of these tests, and
-- its portfolio 1 has 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo, 'account1Addr',
-- as the first receiving address of its bip44 account on btc.
elsewhereSpec :: Spec
elsewhereSpec =
  describe "The addresses of a transaction that another portfolio holds" $ do
    let cfg = newConfig
        -- Portfolio 1 of the test wallet, created after portfolio 0, with
        -- its first receiving address given out under the label
        portfolio1GivesOut label = do
          portfolio1 <- nextPortfolioOf testMnemonic
          (accId, _) <- accountOf portfolio1 btc Bip44
          void $ genExtAddress cfg accId label

    it "are named with their portfolio, their path there and their label there" $
      inDatabaseE $ do
        pool <- testPool
        portfolio1GivesOut "Savings"
        lift (heldElsewhere pool [account1Addr])
          `dbShouldBeE` Map.fromList [(account1Addr, HeldElsewhere (PortfolioRef 0 1) (legacyPath (Deriv :/ idx 0 :/ idx 0)) "Savings")]

    it "leave out an address of another wallet, which no portfolio holds" $
      inDatabaseE $ do
        pool <- testPool
        portfolio1GivesOut ""
        (Map.keys <$> lift (heldElsewhere pool [account1Addr, otherAddr 0])) `dbShouldBeE` [account1Addr]

    -- The first receiving address of portfolio 0, which holds the pool
    it "leave out an address of the portfolio of the transaction itself" $
      inDatabaseE $ do
        pool <- testPool
        (accId, _) <- testNewAcc
        _ <- genExtAddress cfg accId ""
        lift (heldElsewhere pool [externalAddr 0]) `dbShouldBeE` Map.empty

    -- The database knows an address once its portfolio gave it out
    it "leave out an address the other portfolio has not given out" $
      inDatabaseE $ do
        pool <- testPool
        _ <- nextPortfolioOf testMnemonic
        lift (heldElsewhere pool [account1Addr]) `dbShouldBeE` Map.empty

    -- The second test wallet is created second, so it is wallet 1. Its
    -- first receiving address is 1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2.
    it "name an address of a portfolio of another wallet with that wallet" $
      inDatabaseE $ do
        pool <- testPool
        (accId, _) <- testNewAcc2
        _ <- genExtAddress cfg accId ""
        lift (heldElsewhere pool [externalAddr2])
          `dbShouldBeE` Map.fromList [(externalAddr2, HeldElsewhere (PortfolioRef 1 0) (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")]

    -- The test networks share their keys, so mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih
    -- is an address of portfolio 0 of the test wallet on each of them. It
    -- gave the address out on btctest alone. The transaction is of the
    -- second test wallet.
    it "are looked for on the network of the transaction alone" $
      inDatabaseE $ do
        (accId, _) <- newAccountOf testMnemonic btcTestnet3
        _ <- genExtAddress cfg accId ""
        portfolio2 <- portfolioOf testMnemonic2
        lift (heldElsewhere (portfolioPool portfolio2 btcTest4) [keyHashOn testnetExternalAddr]) `dbShouldBeE` Map.empty
        lift (heldElsewhere (portfolioPool portfolio2 btcTestnet3) [testnetExternalAddr])
          `dbShouldBeE` Map.fromList [(testnetExternalAddr, HeldElsewhere (PortfolioRef 0 0) (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")]

    -- Portfolio 0 pays 40000 to the address of portfolio 1
    it "are filled in for the address a payment of the history pays" $
      inDatabaseE $ do
        pool <- testPool
        portfolio1GivesOut "Savings"
        _ <- record pool betweenPortfolios
        (fmap txInfoElsewhere <$> storedTxInfo pool (fakeTxHash 2))
          `dbShouldBeE` Just (Map.fromList [(account1Addr, HeldElsewhere (PortfolioRef 0 1) (legacyPath (Deriv :/ idx 0 :/ idx 0)) "Savings")])

    -- Portfolio 1 receives the same payment, which spends the coin at the
    -- first receiving address of portfolio 0, labelled Rent there
    it "are filled in for the address a payment received was spent from" $
      inDatabaseE $ do
        _ <- testPool
        (accId, _) <- testNewAcc
        _ <- genExtAddress cfg accId "Rent"
        portfolio1 <- nextPortfolioOf testMnemonic
        let pool1 = portfolioPool portfolio1 btc
            tx = betweenPortfolios
            received = storeSummary (Map.fromList [(account1Addr, legacyPath (Deriv :/ idx 0 :/ idx 0))]) tx
        _ <- lift $ repsertSummary pool1 tx.txid tx.block (storeTime tx.timestamp) received Nothing
        (fmap txInfoElsewhere <$> storedTxInfo pool1 (fakeTxHash 2))
          `dbShouldBeE` Just (Map.fromList [(externalAddr 0, HeldElsewhere (PortfolioRef 0 0) (legacyPath (Deriv :/ idx 0 :/ idx 0)) "Rent")])

    it "are none for a payment to another wallet" $
      inDatabaseE $ do
        pool <- testPool
        portfolio1GivesOut ""
        _ <- record pool spend
        (fmap txInfoElsewhere <$> storedTxInfo pool (fakeTxHash 2)) `dbShouldBeE` Just Map.empty

    -- The newest first: the payment of portfolio 0 to the address of
    -- portfolio 1, then the payment it spends, which another wallet made
    it "are filled in for each transaction of a page of txs" $
      inDatabaseE $ do
        pool <- testPool
        portfolio1GivesOut "Savings"
        _ <- record pool payment
        _ <- record pool betweenPortfolios
        (map txInfoElsewhere <$> txsAfter pool Nothing Nothing)
          `dbShouldBeE` [ Map.fromList [(account1Addr, HeldElsewhere (PortfolioRef 0 1) (legacyPath (Deriv :/ idx 0 :/ idx 0)) "Savings")],
                          Map.empty
                        ]

-- The spending of the payment is transaction 2, and its replacement is
-- transaction 3: both spend the coin of the payment, transaction 1.
replacedSpec :: Spec
replacedSpec =
  describe "The transactions that replaced a dead one" $ do
    it "are the live transaction that spends the coin the dead one spent" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (replacementAt (Store.MemRef 1700000600))
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 2)) `dbShouldBeE` Just [fakeTxHash 3]

    it "are none when nothing spends the coin it spent: the network dropped it" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 2)) `dbShouldBeE` Just []

    it "are none for the replacement itself, which is alive" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (replacementAt (Store.MemRef 1700000600))
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 3)) `dbShouldBeE` Just []

    -- A miner that never saw the replacement puts the spending in block
    -- 800001, and the network drops the replacement
    it "turn around when the network confirms the first transaction after all" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (replacementAt (Store.MemRef 1700000600))
        _ <- record pool (spendAt (Store.BlockRef 800001 1))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 3)
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 3)) `dbShouldBeE` Just [fakeTxHash 2]
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 2)) `dbShouldBeE` Just []

    -- Transaction 4 spent the change of the spending, and fell with it
    it "are those of the dead transaction it spent from: a payment of the change of a replaced payment names the same replacement" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        _ <- record pool spendOfChange
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        lift $ markTxInfoDead pool 800000 (fakeTxHash 4)
        _ <- record pool (replacementAt (Store.MemRef 1700000600))
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 4)) `dbShouldBeE` Just [fakeTxHash 3]

    it "are none for a transaction that spent from a dropped one" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        _ <- record pool spendOfChange
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        lift $ markTxInfoDead pool 800000 (fakeTxHash 4)
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 4)) `dbShouldBeE` Just []

    -- Transaction 6 spent the coin of the payment and the coin of
    -- transaction 5 together. Transaction 3 now spends the first, and
    -- transaction 7 the second.
    it "are every live transaction that spends one of the coins it spent" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (incomingTx (fakeTxHash 5) (Store.BlockRef 800000 2) (externalAddr 0) 30000)
        _ <-
          record pool $
            storeTx
              (fakeTxHash 6)
              (Store.MemRef 1700000000)
              [inputFrom (fakeTxHash 1, 0) (externalAddr 0) 50000, inputFrom (fakeTxHash 5, 0) (externalAddr 0) 30000]
              [outputTo (otherAddr 0) 79000]
              1000
        lift $ markTxInfoDead pool 800000 (fakeTxHash 6)
        _ <- record pool (replacementAt (Store.MemRef 1700000600))
        _ <- record pool (spendingStoreTx (fakeTxHash 7) (Store.MemRef 1700000700) (fakeTxHash 5, 0) (externalAddr 0) [(otherAddr 1, 29000)])
        (fmap (sort . chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 6)) `dbShouldBeE` Just [fakeTxHash 3, fakeTxHash 7]

    -- A summary keeps the outpoints of the coins of the pool alone. The
    -- payer of the payment replaced it with transaction 8, which pays
    -- the same address: the pool sees both, and cannot tell that one
    -- spends the coins of the other.
    it "are none for a payment received that its payer replaced" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.MemRef 1700000000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 1)
        _ <- record pool (incomingTx (fakeTxHash 8) (Store.MemRef 1700000600) (externalAddr 0) 50000)
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 1)) `dbShouldBeE` Just []

    -- The pool received 150 payments, one a block from block 800001 on,
    -- before block 800200 confirmed the replacement
    it "are found however many transactions came between the dead one and its replacement" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        forM_ [1 .. 150] $ \n ->
          record pool (incomingTx (fakeTxHash (10 + n)) (Store.BlockRef (800000 + fromIntegral n) 0) (externalAddr 0) 1000)
        _ <- record pool (replacementAt (Store.BlockRef 800200 1))
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 2)) `dbShouldBeE` Just [fakeTxHash 3]

    -- The spending was in block 800002. A reorganisation left it out, and
    -- the blocks that came instead have the replacement in block 800001.
    it "are found below a transaction that a reorganisation left out, when the new blocks put its replacement lower" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.BlockRef 800002 1))
        lift $ markTxInfoDead pool 800002 (fakeTxHash 2)
        _ <- record pool (replacementAt (Store.BlockRef 800001 1))
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 2)) `dbShouldBeE` Just [fakeTxHash 3]

    -- The spending was at position 1 of block 800001. The block that came
    -- instead has the replacement at the same position.
    it "are found at the very place a reorganisation left the dead transaction" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.BlockRef 800001 1))
        lift $ markTxInfoDead pool 800001 (fakeTxHash 2)
        _ <- record pool (replacementAt (Store.BlockRef 800001 1))
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 2)) `dbShouldBeE` Just [fakeTxHash 3]

    -- The spending was in block 800200. A reorganisation left it out, and
    -- the blocks that came instead have the replacement in block 800000,
    -- under the 150 payments the pool received from block 800001 on.
    it "are found however many transactions stand between a dead one and a replacement below it" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.BlockRef 800200 1))
        lift $ markTxInfoDead pool 800200 (fakeTxHash 2)
        forM_ [1 .. 150] $ \n ->
          record pool (incomingTx (fakeTxHash (10 + n)) (Store.BlockRef (800000 + fromIntegral n) 0) (externalAddr 0) 1000)
        _ <- record pool (replacementAt (Store.BlockRef 800000 5))
        (fmap (chainReplacedBy . chainOf) <$> storedTxInfo pool (fakeTxHash 2)) `dbShouldBeE` Just [fakeTxHash 3]

    it "are listed by txs on the dead transaction, and on no other" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (replacementAt (Store.MemRef 1700000600))
        (map (\info -> (chainTxid (chainOf info), chainReplacedBy (chainOf info))) <$> txsAfter pool Nothing Nothing)
          `dbShouldBeE` [(fakeTxHash 3, []), (fakeTxHash 2, [fakeTxHash 3]), (fakeTxHash 1, [])]

balanceSpec :: Spec
balanceSpec =
  describe "The balances of txs" $ do
    -- The payment and its spending: 50000 - 41000 = 9000 left
    let paidAndSpent = do
          pool <- testPool
          _ <- record pool payment
          _ <- record pool spend
          holding pool 9000 0
          return pool
        -- A payment of 70000, one block above the spending
        laterPayment = incomingTx (fakeTxHash 3) (Store.BlockRef 800002 1) (externalAddr 0) 70000
        -- A payment of 70000 listed between the payment and its spending
        paymentBetween = incomingTx (fakeTxHash 3) (Store.BlockRef 800000 5) (externalAddr 0) 70000
        -- Three payments whose times and blocks disagree, and what the
        -- pool holds after them: payment 1 of 50000 in block 800001,
        -- dated 1700000000, payment 2 of 20000 in block 800000 under it,
        -- dated 1700000600, payment 3 of 30000 in the mempool
        timedPayments pool = do
          _ <- record pool (incomingTx (fakeTxHash 1) (Store.BlockRef 800001 1) (externalAddr 0) 50000)
          _ <- record pool (seenAt 1700000600 (incomingTx (fakeTxHash 2) (Store.BlockRef 800000 1) (externalAddr 0) 20000))
          _ <- record pool (seenAt 1700001200 (incomingTx (fakeTxHash 3) (Store.MemRef 1700001200) (externalAddr 0) 30000))
          holding pool 70000 30000

    it "gives the newest transaction what the portfolio holds, confirmed or not" $
      inDatabaseE $ do
        pool <- paidAndSpent
        holding pool 6000 3000
        -- 6000 + 3000 = 9000
        (take 1 <$> listedBalances pool Nothing) `dbShouldBeE` [Just 9000]

    -- 6000 in the bip44 account and 3000 in the bip84 one: 9000
    it "gives the newest transaction what both accounts of the pool hold together" $
      inDatabaseE $ do
        pool <- paidAndSpent
        holding pool 6000 0
        holdingIn pool Bip84 2000 1000
        (take 1 <$> listedBalances pool Nothing) `dbShouldBeE` [Just 9000]
        lift (poolTotal pool) `dbShouldBeE` 9000

    it "gives each older transaction the balance without the one above it" $
      inDatabaseE $ do
        pool <- paidAndSpent
        -- The spending took 41000: 9000 + 41000 = 50000
        listedBalances pool Nothing `dbShouldBeE` [Just 9000, Just 50000]

    -- 50000 + 20000 + 30000 = 100000 in all, listed as payment 3, then
    -- payment 1, then payment 2
    it "walks the balances down in the order of the blocks, whatever their times" $
      inDatabaseE $ do
        pool <- testPool
        timedPayments pool
        -- 100000 - 30000 = 70000, then 70000 - 50000 = 20000
        listedBalances pool Nothing `dbShouldBeE` [Just 100000, Just 70000, Just 20000]

    it "takes off the unconfirmed transactions and the confirmed ones of the blocks above for --after" $
      inDatabaseE $ do
        pool <- testPool
        timedPayments pool
        -- 100000 - 30000 - 50000 = 20000 after payment 2, and nothing
        -- before it
        balanceBefore pool (fakeTxHash 1) `dbShouldBeE` 20000
        balanceBefore pool (fakeTxHash 2) `dbShouldBeE` 0

    -- The payment of 50000 is in block 800000, dated 1700000420. Its
    -- spending, which takes 41000, is in block 800001, dated seven minutes
    -- before it, 1700000000. Listed by time, the spending would come
    -- under the payment, with 9000 - 50000 = -41000 beside it.
    it "shows no balance the portfolio never held when a block is dated before the one under it" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (seenAt 1700000420 payment)
        _ <- record pool spend
        holding pool 9000 0
        listedIds pool Nothing Nothing `dbShouldBeE` [fakeTxHash 2, fakeTxHash 1]
        -- 9000 + 41000 = 50000
        listedBalances pool Nothing `dbShouldBeE` [Just 9000, Just 50000]

    it "gives a dead transaction no balance, and takes nothing off for it" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool paymentBetween
        lift $ markTxInfoDead pool 800000 (fakeTxHash 3)
        listedBalances pool Nothing `dbShouldBeE` [Just 9000, Nothing, Just 50000]

    it "hands each transaction on with the balance before it, a dead one included" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool paymentBetween
        lift $ markTxInfoDead pool 800000 (fakeTxHash 3)
        (map (txsCursorBalance . snd) <$> listedTxsAfter UsualOrder pool Nothing Nothing) `dbShouldBeE` [50000, 50000, 0]

    it "goes on from the balance the cursor carries, for the next chunk" $
      inDatabaseE $ do
        pool <- paidAndSpent
        cursor <- txsCursorAt UsualOrder pool (fakeTxHash 2)
        listedBalances pool (Just cursor {txsCursorBalance = 12345}) `dbShouldBeE` [Just 12345]

    it "starts after a transaction with the balance before it, for --after" $
      inDatabaseE $ do
        pool <- paidAndSpent
        -- 9000 + 41000 = 50000
        balanceBefore pool (fakeTxHash 2) `dbShouldBeE` 50000

    it "takes off the transactions above the one --after names" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool laterPayment
        holding pool 79000 0
        -- 79000 - 70000 + 41000 = 50000
        balanceBefore pool (fakeTxHash 2) `dbShouldBeE` 50000

    it "takes off no dead transaction for --after" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool laterPayment
        lift $ markTxInfoDead pool 800002 (fakeTxHash 3)
        -- 9000 + 41000 = 50000, the dead 70000 left out
        balanceBefore pool (fakeTxHash 2) `dbShouldBeE` 50000

    it "takes off the transaction --after names even when it is dead: nothing" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool laterPayment
        lift $ markTxInfoDead pool 800002 (fakeTxHash 3)
        balanceBefore pool (fakeTxHash 3) `dbShouldBeE` 9000

    -- The store saw the payment and its spending in the same second. The
    -- spending is listed above the payment it spends.
    it "takes off the unconfirmed transactions as far as the one --after names, a spending before its payment" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.MemRef 1700000000))
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        holding pool 0 9000
        listedBalances pool Nothing `dbShouldBeE` [Just 9000, Just 50000]
        -- 9000 + 41000 = 50000
        balanceBefore pool (fakeTxHash 2) `dbShouldBeE` 50000
        -- 50000 - 50000 = 0
        balanceBefore pool (fakeTxHash 1) `dbShouldBeE` 0

    -- The block puts the spending, at position 2, before the payment it
    -- spends, at position 5, as a block of Bitcoin Cash may
    it "walks the balances of a block down from a spending to the payment it spends, though the block puts it first" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool (paymentAt (Store.BlockRef 800000 5))
        _ <- record pool (spendAt (Store.BlockRef 800000 2))
        orderBlock pool 800000
        holding pool 9000 0
        -- 9000 + 41000 = 50000
        listedBalances pool Nothing `dbShouldBeE` [Just 9000, Just 50000]
        balanceBefore pool (fakeTxHash 2) `dbShouldBeE` 50000

    it "gives the oldest transaction its own amount with --reverse, and each newer one the balance with it" $
      inDatabaseE $ do
        pool <- paidAndSpent
        -- The payment brought 50000, and the spending took 41000:
        -- 50000 - 41000 = 9000
        reversedBalances pool Nothing `dbShouldBeE` [Just 50000, Just 9000]

    -- Listed with --reverse as payment 2, then payment 1, then payment 3
    it "walks the balances up in the order of the blocks with --reverse, whatever their times" $
      inDatabaseE $ do
        pool <- testPool
        timedPayments pool
        -- 20000, then 20000 + 50000 = 70000, then 70000 + 30000 = 100000
        reversedBalances pool Nothing `dbShouldBeE` [Just 20000, Just 70000, Just 100000]

    -- The accounts hold 10000 while the transactions add up to 9000, as
    -- they may between two syncs. The usual order shows 10000 beside the
    -- spending, then 10000 + 41000 = 51000 beside the payment.
    it "gives each transaction the balance of the usual order with --reverse, the newest what the portfolio holds" $
      inDatabaseE $ do
        pool <- paidAndSpent
        holding pool 10000 0
        listedBalances pool Nothing `dbShouldBeE` [Just 10000, Just 51000]
        reversedBalances pool Nothing `dbShouldBeE` [Just 51000, Just 10000]

    it "gives a dead transaction no balance with --reverse, and adds nothing for it" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool paymentBetween
        lift $ markTxInfoDead pool 800000 (fakeTxHash 3)
        reversedBalances pool Nothing `dbShouldBeE` [Just 50000, Nothing, Just 9000]

    it "starts after a transaction with the balance after it, for --after with --reverse" $
      inDatabaseE $ do
        pool <- paidAndSpent
        -- After the payment of 50000 comes its spending: 50000 - 41000 = 9000
        cursor <- txsCursorAt ReverseOrder pool (fakeTxHash 1)
        liftIO $ txsCursorBalance cursor `shouldBe` 50000
        reversedBalances pool (Just cursor) `dbShouldBeE` [Just 9000]

    -- With --reverse: the payment of 50000, the dead payment, then the
    -- spending
    it "starts after a dead transaction with the balance before it, for --after with --reverse" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool paymentBetween
        lift $ markTxInfoDead pool 800000 (fakeTxHash 3)
        cursor <- txsCursorAt ReverseOrder pool (fakeTxHash 3)
        liftIO $ txsCursorBalance cursor `shouldBe` 50000
        reversedBalances pool (Just cursor) `dbShouldBeE` [Just 9000]

    it "shows the same balances with --reverse when the listing is read a page at a time" $
      inDatabaseE $ do
        pool <- testPool
        timedPayments pool
        firstPage <- listedTxsAfter ReverseOrder pool Nothing (Just 2)
        liftIO $ map (listedTxBalance . fst) firstPage `shouldBe` [Just 20000, Just 70000]
        -- 70000 + 30000 = 100000
        reversedBalances pool (snd <$> listToMaybe (reverse firstPage)) `dbShouldBeE` [Just 100000]

    it "leaves the transactions of other portfolios out of what --after adds up" $
      inDatabaseE $ do
        pool <- paidAndSpent
        otherPool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
        _ <- lift $ repsertSummary otherPool (fakeTxHash 8) (Store.BlockRef 800002 1) seenTime paymentSummary Nothing
        balanceBefore pool (fakeTxHash 2) `dbShouldBeE` 50000

    it "stores what a transaction adds or takes in its row, for --after to add up" $
      inDatabaseE $ do
        pool <- paidAndSpent
        (fmap dBTxInfoAmount <$> lift (storedRow pool (fakeTxHash 1))) `dbShouldBeE` Just 50000
        (fmap dBTxInfoAmount <$> lift (storedRow pool (fakeTxHash 2))) `dbShouldBeE` Just (-41000)

    it "stores the new amount when the sync rebuilds a summary" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- lift $ repsertSummary pool (fakeTxHash 2) (Store.BlockRef 800001 1) seenTime paymentSummary Nothing
        (fmap dBTxInfoAmount <$> lift (storedRow pool (fakeTxHash 2))) `dbShouldBeE` Just 50000

-- The story is the one above: the pool is paid 50000 at its first
-- receiving address in block 800000, and spends that coin in block
-- 800001, 40000 to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU with 1000 of fee.
-- 50000 - 41000 = 9000 are left.
wholeHistorySpec :: Spec
wholeHistorySpec =
  describe "The whole history of a pool, as the journal reads it" $ do
    let cfg = newConfig
        -- The pool with its first receiving address labelled "Rent", the
        -- payment and its spending, the 9000 left as the balance of its
        -- account, and the best block at 800002, as a sync leaves them
        paidAndSpentAtRent = do
          pool <- testPool
          (accId, _) <- testNewAcc
          _ <- genExtAddress cfg accId "Rent"
          _ <- nextChangeAddress cfg accId []
          _ <- record pool payment
          _ <- record pool spend
          holding pool 9000 0
          lift $ updateBest btc (fakeBlockHash 0) 800002 1700000000
          return pool

    it "is the transactions of the pool as txs lists them, the newest first, each with the labels of its addresses and the balance after it" $
      inDatabaseE $ do
        pool <- paidAndSpentAtRent
        wholeHistory pool
          `dbShouldBeE` [ ListedTx (TxInfo spendFromRent (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 2 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []) (Just 9000),
                          ListedTx (TxInfo paymentToRent (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []) (Just 50000)
                        ]

    it "gives each transaction the label the user gave it" $
      inDatabaseE $ do
        pool <- paidAndSpentAtRent
        lift $ setTxLabel pool (fakeTxHash 1) "Salary"
        (map (txInfoLabel . listedTxInfo) <$> wholeHistory pool) `dbShouldBeE` ["", "Salary"]

    it "gives each transaction its own tags, in the order of the alphabet" $
      inDatabaseE $ do
        pool <- paidAndSpentAtRent
        lift $ tagTx pool (fakeTxHash 2) [rentTag, kycTag]
        (map (txOwnTags . txInfoTags . listedTxInfo) <$> wholeHistory pool)
          `dbShouldBeE` [[ShownTag kycTag Nothing, ShownTag rentTag Nothing], []]

    -- The newest transaction is the spending, which pays the contact
    it "names the contact of the address book a payment pays" $
      inDatabaseE $ do
        pool <- paidAndSpentAtRent
        addContact btc (otherAddr 0) "Landlord"
        (map (map contactLabel . Map.elems . txInfoContacts . listedTxInfo) . take 1 <$> wholeHistory pool)
          `dbShouldBeE` [["Landlord"]]

    -- A reorganisation leaves the spending out: the payment of 50000
    -- stands, nothing was spent, and the account holds 50000 again
    it "gives a dead transaction no balance, and leaves it out of the balance of the others" $
      inDatabaseE $ do
        pool <- paidAndSpentAtRent
        lift $ markTxInfoDead pool 800002 (fakeTxHash 2)
        holding pool 50000 0
        (map listedTxBalance <$> wholeHistory pool) `dbShouldBeE` [Nothing, Just 50000]

    -- The spending, transaction 2, died in the mempool, and transaction 3
    -- spends the same coin. The journal and the statements leave a dead
    -- transaction out, so their read does not look for what replaced it.
    it "names no replacement of a dead transaction, which txs names" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool payment
        _ <- record pool (spendAt (Store.MemRef 1700000000))
        lift $ markTxInfoDead pool 800000 (fakeTxHash 2)
        _ <- record pool (replacementAt (Store.MemRef 1700000600))
        let replacements listed = Map.fromList [(chainTxid status, chainReplacedBy status) | status <- chainOf <$> listed]
        (replacements <$> txsAfter pool Nothing Nothing)
          `dbShouldBeE` Map.fromList [(fakeTxHash 1, []), (fakeTxHash 2, [fakeTxHash 3]), (fakeTxHash 3, [])]
        (replacements . map listedTxInfo <$> wholeHistory pool)
          `dbShouldBeE` Map.fromList [(fakeTxHash 1, []), (fakeTxHash 2, []), (fakeTxHash 3, [])]

-- The story is the one above: the pool is paid 50000 in block 800000, and
-- spends 41000 of it in block 800001, fee included.
summedHistorySpec :: Spec
summedHistorySpec =
  describe "The history of a pool, as a command that adds it up reads it" $ do
    let paidAndSpent = do
          pool <- testPool
          _ <- record pool payment
          _ <- record pool spend
          return pool
        -- A second payment of 70000 that no block holds yet
        unconfirmedPayment = incomingTx (fakeTxHash 3) (Store.MemRef 1700000600) (externalAddr 0) 70000
        amountOf = summaryAmount . txInfoSummary

    it "gives what is kept of each transaction, the newest first" $
      inDatabaseE $ do
        pool <- paidAndSpent
        settledHistoryWith (Just . amountOf) pool `dbShouldBeE` [-41000, 50000]

    it "gives each transaction with its block and the time of that block" $
      inDatabaseE $ do
        pool <- paidAndSpent
        settledHistoryWith (\info -> Just (chainBlock (chainOf info), chainTime (chainOf info))) pool
          `dbShouldBeE` [(Store.BlockRef 800001 1, Just seenTime), (Store.BlockRef 800000 1, Just seenTime)]

    it "leaves out a transaction that nothing is kept of" $
      inDatabaseE $ do
        pool <- paidAndSpent
        settledHistoryWith (\info -> if amountOf info > 0 then Just (amountOf info) else Nothing) pool `dbShouldBeE` [50000]

    it "leaves the unconfirmed transactions out, which are read apart" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool unconfirmedPayment
        settledHistoryWith (Just . amountOf) pool `dbShouldBeE` [-41000, 50000]
        (map amountOf <$> bareUnconfirmed pool) `dbShouldBeE` [70000]

    it "leaves the transactions of another portfolio out" $
      inDatabaseE $ do
        pool <- paidAndSpent
        otherPool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
        _ <- lift $ repsertSummary otherPool (fakeTxHash 8) (Store.BlockRef 800002 1) seenTime paymentSummary Nothing
        settledHistoryWith (Just . amountOf) pool `dbShouldBeE` [-41000, 50000]

    it "reads forty transactions in one statement, as it reads four" $
      inDatabaseE $ do
        pool <- testPool
        let paidAndSpentAgain n = do
              _ <- record pool (incomingTx (fakeTxHash (2 * n - 1)) (Store.BlockRef (800000 + fromIntegral n) 1) (externalAddr 0) 50000)
              record pool (spendingStoreTx (fakeTxHash (2 * n)) (Store.BlockRef (800000 + fromIntegral n) 2) (fakeTxHash (2 * n - 1), 0) (externalAddr 0) [(otherAddr 0, 49000)])
            statementsOfRead = snd <$> lift (countingStatements (runExceptT (settledHistoryWith (Just . amountOf) pool)))
        mapM_ paidAndSpentAgain [1, 2]
        statementsOfRead `dbShouldBeE` 1
        mapM_ paidAndSpentAgain [3 .. 20]
        statementsOfRead `dbShouldBeE` 1

    it "says that a pool has no transaction when another portfolio alone has one" $
      inDatabaseE $ do
        pool <- testPool
        otherPool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
        _ <- lift $ repsertSummary otherPool (fakeTxHash 8) (Store.BlockRef 800002 1) seenTime paymentSummary Nothing
        lift (poolHasTxs pool) `dbShouldBeE` False

    it "says that a pool has a transaction when its one transaction is dead, as txs lists it" $
      inDatabaseE $ do
        pool <- testPool
        _ <- record pool unconfirmedPayment
        lift $ markTxInfoDead pool 800002 (fakeTxHash 3)
        lift (poolHasTxs pool) `dbShouldBeE` True

    -- The block 800000 holds two transactions of the pool
    it "gives each block of the confirmed transactions of a pool once, with its time, the lowest first" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool (incomingTx (fakeTxHash 4) (Store.BlockRef 800000 2) (externalAddr 0) 70000)
        confirmedBlocksOf pool `dbShouldBeE` [(800000, seenTime), (800001, seenTime)]

    it "gives no block for an unconfirmed transaction, for a dead one, or for one of another portfolio" $
      inDatabaseE $ do
        pool <- paidAndSpent
        _ <- record pool unconfirmedPayment
        lift $ markTxInfoDead pool 800002 (fakeTxHash 2)
        otherPool <- (`portfolioPool` btc) <$> portfolioOf testMnemonic2
        _ <- lift $ repsertSummary otherPool (fakeTxHash 8) (Store.BlockRef 800002 1) seenTime paymentSummary Nothing
        confirmedBlocksOf pool `dbShouldBeE` [(800000, seenTime)]

historySpec :: Spec
historySpec =
  describe "The history of a coin" $ do
    let cfg = newConfig
    it "shows the payment to a labelled address and its spending, newest first, through a reorganisation" $
      inDatabaseE $ do
        pool <- testPool
        (accId, _) <- testNewAcc
        _ <- genExtAddress cfg accId "Rent"
        _ <- nextChangeAddress cfg accId []
        -- The sync records both transactions and the best block
        record pool payment `dbShouldBeE` True
        record pool spend `dbShouldBeE` True
        lift $ updateBest btc (fakeBlockHash 0) 800002 1700000000
        txsAfter pool Nothing Nothing
          `dbShouldBeE` [ TxInfo spendFromRent (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 2 False [])) "" Map.empty Map.empty noTxTags Map.empty [] [],
                          TxInfo paymentToRent (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
                        ]
        -- A reorganisation leaves the spending out: the payment stands
        lift $ markTxInfoDead pool 800002 (fakeTxHash 2)
        txsAfter pool Nothing Nothing
          `dbShouldBeE` [ TxInfo spendFromRent (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 0 True [])) "" Map.empty Map.empty noTxTags Map.empty [] [],
                          TxInfo paymentToRent (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
                        ]
        -- The spending is mined again, in the next block
        record pool (spendAt (Store.BlockRef 800002 4)) `dbShouldBeE` True
        txsAfter pool Nothing Nothing
          `dbShouldBeE` [ TxInfo spendFromRent (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800002 4) (Just seenTime) 1 False [])) "" Map.empty Map.empty noTxTags Map.empty [] [],
                          TxInfo paymentToRent (OnChain (ChainStatus (fakeTxHash 1) (Store.BlockRef 800000 1) (Just seenTime) 3 False [])) "" Map.empty Map.empty noTxTags Map.empty [] []
                        ]

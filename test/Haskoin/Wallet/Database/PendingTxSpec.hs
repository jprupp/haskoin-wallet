{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields -fno-warn-orphans #-}

-- | The pending transactions of a portfolio on a network, a pool:
-- imported, held, labelled, listed, signed in place, sent and deleted,
-- and the pool a transaction of a file is of. The pool of these tests is
-- what portfolio 0 of the test wallet holds on Bitcoin. Its bip44 account
-- holds a coin of 20000 at its first external address, and its payment is
-- 8000 to an outside address, with the change at its first internal
-- address. Some tests give it a second coin, of 10000 at its second
-- external address.
module Haskoin.Wallet.Database.PendingTxSpec (spec) where

import Conduit (MonadIO, liftIO)
import Control.Monad (forM_)
import Control.Monad.Except
import Control.Monad.Trans (lift)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Time (UTCTime)
import qualified Database.Persist as P
import Database.Persist.Sql (transactionSave, transactionUndo)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account (accountPool, getAccountById)
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.RawTx
import Haskoin.Wallet.Database.Rival (fillRivals)
import Haskoin.Wallet.Database.Tag (setTagLocksCoins, tagAddress, tagTx, txTags)
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Database.TxLabel (txLabel)
import Haskoin.Wallet.Failure (Failure, failureSaying, orFail)
import Haskoin.Wallet.Keys (AccountKind (..), keyAddress, legacyPath)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..))
import Haskoin.Wallet.ShortId (shortHashText, shortIdOf)
import Haskoin.Wallet.Store
import Haskoin.Wallet.Tags (ShownTag (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Haskoin.Wallet.Tx.Building (ChangeTo (..), CoinControl (..), PreparedPayment (..), buildTxSignData)
import Haskoin.Wallet.Tx.CoinSelection (CoinSelection (..), FeePayer (..))
import Haskoin.Wallet.Tx.PsbtFile (FileAccount (..), psbtTxFile)
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Signing (signWalletTx, verifySignedTx)
import Haskoin.Wallet.Util (liftMaybe)
import Numeric.Natural (Natural)
import System.Random (mkStdGen)
import Test.Hspec
import UnliftIO (askRunInIO)

spec :: Spec
spec = do
  signingDataSpec
  importingSpec
  namingSpec
  labellingSpec
  listingSpec
  sendingSpec
  sendingFileSpec
  deletingSpec
  conflictsSpec
  droppedSpec
  fingerprintSpec
  poolOfTxSpec
  rivalsSpec

-- | The signing data in the column of a row. It spends the coin of
-- 'funding', of 20000, and pays 10000 to another wallet and 9000 of
-- change. The hexadecimal of the two transactions was written by a script
-- of its own, from the layout of a transaction.
signingDataSpec :: Spec
signingDataSpec =
  describe "The signing data of a pending transaction, as its row holds it," $ do
    let paying = spendingTx [(txHash funding, 0)] [(otherAddr 0, 10000), (internalAddr 0, 9000)]
        plain = TxSignData paying [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath (Deriv :/ idx 1 :/ idx 0)] Nothing Nothing [] noLabel
        replacing = plain {txSignDataFeeRate = Just 10, txSignDataFingerprint = Just testFingerprint, txSignDataReplaces = [fakeTxHash 3, fakeTxHash 4], txSignDataLabel = "Caf\233 \"<R&D>\" /5"}
        theTx = "\"tx\":\"01000000010f61c6fe259f0964a15f2ad9b85199ac0fc53913742488c91097b37b552ae5140000000000ffffffff0210270000000000001976a914bcb6e2aa16a725659548910d7a020414cbfe65df88ac28230000000000001976a914455aa50c2663141771ebac2096e37833911227d688ac00000000\","
        itsInputs = "\"txinputs\":[\"010000000101000000000000000000000000000000000000000000000000000000000000000000000000ffffffff01204e0000000000001976a914c80d55223e2f1061363add2a7b0363c285bf298d88ac00000000\"]"
        itsPaths = "\"inputpaths\":[{\"path\":\"/0/0\",\"type\":\"bip44\"}],"
        outputPaths = "\"outputpaths\":[{\"path\":\"/1/0\",\"type\":\"bip44\"}],"

    it "is this JSON, without a space, its keys sorted, for a payment built without a fee rate" $
      blob plain `shouldBe` "{\"feerate\":null,\"fingerprint\":null," <> itsPaths <> outputPaths <> theTx <> itsInputs <> "}"

    it "is this JSON for a labelled replacement, its label in UTF-8" $
      blob replacing
        `shouldBe` "{\"feerate\":10,\"fingerprint\":\"bc560f95\","
          <> itsPaths
          <> "\"label\":\"Caf\xc3\xa9 \\\"<R&D>\\\" /5\","
          <> outputPaths
          <> "\"replaces\":[\"0000000000000000000000000000000000000000000000000000000000000003\",\"0000000000000000000000000000000000000000000000000000000000000004\"],"
          <> theTx
          <> itsInputs
          <> "}"

-- | Nothing before sending: the transaction goes on, as with broadcast --yes
withoutAsking :: (Monad m) => Network n -> Maybe (Pool n, Place) -> TxInfo n -> ExceptT Failure m (String -> String)
withoutAsking _ _ _ = return id

-- | A step before sending that refuses, as the user who answers no
refusing :: (Monad m) => Network n -> Maybe (Pool n, Place) -> TxInfo n -> ExceptT Failure m (String -> String)
refusing _ _ _ = throwError "The transaction was not sent"

-- | A step before sending that notes the network and the flags of the
-- transaction it is given, then lets it go
noting :: (MonadIO m, HwNetwork n) => IORef [(String, Maybe (TxHash, Bool, Bool, Bool))] -> Network n -> Maybe (Pool n, Place) -> TxInfo n -> ExceptT Failure m (String -> String)
noting seen net _ info = id <$ liftIO (modifyIORef seen (<> [(net.name, pendingFlags info)]))

-- | A store that knows the transaction of the signing data, in its mempool
storeKnowing :: TxSignData 'Btc -> FakeStore 'Btc
storeKnowing tsd =
  emptyStore {fakeTransactions = [incomingTx (txHash (txSignDataTx tsd)) (Store.MemRef 1700000000) (otherAddr 0) 1]}

-- | A store that saw the transaction of the signing data and then dropped
-- it, replaced in its mempool by another transaction: it still lists it,
-- as deleted
storeThatDropped :: TxSignData 'Btc -> FakeStore 'Btc
storeThatDropped tsd = known {fakeTransactions = replaced <$> fakeTransactions known}
  where
    known = storeKnowing tsd

-- | The transaction with the signature of its first input damaged: signed
-- to the eye, but no longer valid
withBrokenSignature :: Tx 'Btc -> Tx 'Btc
withBrokenSignature tx =
  case tx.inputs of
    first : rest ->
      Tx tx.version (TxIn first.outpoint (BS.reverse first.script) first.sequence : rest) tx.outputs tx.witness tx.locktime
    [] -> tx

-- | The store, failing every question about transactions
notAnswering :: Store n -> Store n
notAnswering store = store {storeTransactions = \_ -> throwError (TxsFailed "The store is down")}

-- | The store, counting the times it is asked for transactions
countingAsks :: IORef Int -> Store n -> Store n
countingAsks asks store =
  store
    { storeTransactions = \tids -> do
        liftIO $ modifyIORef asks (+ 1)
        storeTransactions store tids
    }

-- | The transaction paying 20000 to externalAddr 0: the one coin of the
-- account in these tests
funding :: Tx 'Btc
funding = spendingTx [(fakeTxHash 1, 0)] [(externalAddr 0, 20000)]

-- | The transaction paying 10000 to externalAddr 1: the second coin of the
-- account, in the tests that need two
secondFunding :: Tx 'Btc
secondFunding = spendingTx [(fakeTxHash 2, 0)] [(externalAddr 1, 10000)]

-- | A transaction that spends the coin of 'funding' whole: 19000 to
-- another wallet, and 1000 of fee. With the id of a payment from that
-- coin as the one it replaces, it is a replacement of that payment.
replacementOfFunding :: TxSignData 'Btc
replacementOfFunding = TxSignData (spendingTx [(txHash funding, 0)] [(otherAddr 3, 19000)]) [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel

-- | A command that ends while it waits for the store to list a
-- transaction: how the store of the command behaves, and what the end
-- left pending in the pool of the account, by the flags of each
-- transaction. The store lists no transaction. Asked whether it lists
-- one, it first undoes what the command has not saved, as the end of
-- the command would, and notes what is pending then. What the test
-- prepared so far is saved here: only the work of the command is undone.
endingAtListing :: DBAccountId -> ExceptT Failure (DB IO) (Store 'Btc -> Store 'Btc, IO [Maybe (TxHash, Bool, Bool, Bool)])
endingAtListing accId = do
  lift transactionSave
  runInIO <- lift askRunInIO
  left <- liftIO $ newIORef []
  let ended = do
        transactionUndo
        held <- runExceptT (pendingOf accId Nothing Nothing)
        liftIO $ writeIORef left (either (const []) (map pendingFlags) held)
  return (\store -> store {storeTransactions = \_ -> liftIO (runInIO ended) >> return []}, readIORef left)

-- | The pool an account is a part of: what its portfolio holds on its
-- network
poolOf :: DBAccountId -> ExceptT Failure (DB IO) (Pool 'Btc)
poolOf accId = valueOn btc . accountPool <$> getAccountById accId

-- | Store a transaction as pending in the pool of an account
importTo :: DBAccountId -> TxSignData 'Btc -> ExceptT Failure (DB IO) TxHash
importTo accId tsd = do
  pool <- poolOf accId
  importPendingTx pool tsd

-- | The pending transactions of the pool of an account as summaries,
-- newest first: those after the one given, up to the count
pendingOf :: DBAccountId -> Maybe (UTCTime, TxHash) -> Maybe Natural -> ExceptT Failure (DB IO) [TxInfo 'Btc]
pendingOf accId afterM countM = do
  pool <- poolOf accId
  pendingTxsAfter pool afterM countM

-- | The coins of an account, as coins lists them
coinsOfAccount :: DBAccountId -> ExceptT Failure (DB IO) [JsonCoin 'Btc]
coinsOfAccount accId = do
  pool <- poolOf accId
  coinsAfter pool [accId] AllCoins Nothing Nothing

-- | The change address a new transaction of the pool of an account takes
-- in its bip44 account
changeOf :: Config -> DBAccountId -> ExceptT Failure (DB IO) DBAddress
changeOf cfg accId = do
  pool <- poolOf accId
  changeAddress cfg pool Bip44

-- | Where the listing of the pools of the accounts goes on after a
-- pending transaction
cursorAmong :: [DBAccountId] -> TxHash -> ExceptT Failure (DB IO) (UTCTime, TxHash)
cursorAmong accIds hash = do
  pools <- mapM poolOf accIds
  pendingCursor (Just (On btc <$> pools)) hash

-- | The label of a transaction of the history of the pool of an account
labelOf :: DBAccountId -> TxHash -> ExceptT Failure (DB IO) Text
labelOf accId tid = do
  pool <- poolOf accId
  lift $ txLabel pool tid

-- | The row of a pending transaction of the pool of an account, holding
-- the signing data given, created at 'fixtureTime'
heldRow :: DBAccountId -> TxSignData 'Btc -> ExceptT Failure (DB IO) DBPendingTx
heldRow accId tsd = do
  pool <- poolOf accId
  return (pendingRow pool tsd.txSignDataTx) {dBPendingTxBlob = blob tsd}

-- | The account with its first external address, its first change address
-- and the coin of 'funding'
fundAccount :: Config -> DBAccountId -> ExceptT Failure (DB IO) ()
fundAccount cfg accId = do
  _ <- genExtAddress cfg accId ""
  _ <- changeOf cfg accId
  lift $ insertRawTx funding
  _ <- refreshCoins btc accId (const seenTime) externalAddrs [storeCoin (txHash funding, 0) (Just 0) (externalAddr 0) 20000]
  return ()

-- | Tag the first receiving address of the account kyc, and make kyc
-- lock its coins: the coin of 'funding' is then locked by a tag
kycLocksFunding :: DBAccountId -> ExceptT Failure (DB IO) ()
kycLocksFunding accId = do
  first <- liftMaybe "The account has no first receiving address" =<< lift (addressAt accId AddrExternal 0)
  lift $ tagAddress first [kycTag]
  lift $ setTagLocksCoins kycTag True

-- | The account funded as by 'fundAccount', with its second external
-- address and the coin of 'secondFunding' as well
fundAccountTwice :: Config -> DBAccountId -> ExceptT Failure (DB IO) ()
fundAccountTwice cfg accId = do
  fundAccount cfg accId
  _ <- genExtAddress cfg accId ""
  lift $ insertRawTx secondFunding
  _ <-
    refreshCoins
      btc
      accId
      (const seenTime)
      externalAddrs
      [ storeCoin (txHash funding, 0) (Just 0) (externalAddr 0) 20000,
        storeCoin (txHash secondFunding, 0) (Just 0) (externalAddr 1) 10000
      ]
  return ()

-- | An unsigned payment of the amount to the address, at 1 satoshi per
-- byte, from the given coins of the pool of the account, or from any of
-- its coins
payment :: Config -> DBAccountId -> [OutPoint] -> Address 'Btc -> Natural -> ExceptT Failure (DB IO) (TxSignData 'Btc)
payment cfg accId chosen to amount = do
  pool <- poolOf accId
  (.signData) <$> buildTxSignData cfg (mkStdGen 0) LeastWaste pool Nothing [(to, amount)] 1 800002 SenderPays 0 [] control (NewChangeAddress Nothing)
  where
    control = if null chosen then NoCoinControl else SpendChosen chosen

-- | An unsigned payment of 8000 to otherAddr 0 from the coin of the funded
-- account, with 11774 of change at internalAddr 0
unsignedPayment :: Config -> DBAccountId -> ExceptT Failure (DB IO) (TxSignData 'Btc)
unsignedPayment cfg accId = do
  fundAccount cfg accId
  payment cfg accId [] (otherAddr 0) 8000

-- | The payment, signed and stored as a pending transaction of the account
signedPending :: Config -> DBAccountId -> ExceptT Failure (DB IO) (TxHash, TxSignData 'Btc)
signedPending cfg accId = do
  unsigned <- unsignedPayment cfg accId
  (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
  pendingHash <- importTo accId signed
  return (pendingHash, signed)

-- | The account with two coins and two pending payments: 8000 to otherAddr 0
-- from the coin of 20000, with 11774 of change at internalAddr 0, then 7000
-- to otherAddr 1 from the coin of 10000, with 2774 of change at
-- internalAddr 1. Their hashes, in that order.
twoPending :: Config -> DBAccountId -> ExceptT Failure (DB IO) (TxHash, TxHash)
twoPending cfg accId = do
  fundAccountTwice cfg accId
  first <- payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
  firstHash <- importTo accId first
  second <- payment cfg accId [] (otherAddr 1) 7000
  secondHash <- importTo accId second
  return (firstHash, secondHash)

-- | The other account of these tests, in another portfolio: the bip44
-- account of portfolio 0 of the second test wallet on Bitcoin, with its
-- first external address
otherAccount :: Config -> ExceptT Failure (DB IO) DBAccountId
otherAccount cfg = do
  (otherId, _) <- testNewAcc2
  _ <- genExtAddress cfg otherId ""
  return otherId

-- | A sweep by the other account of the coin of 'funding': the 20000 at the
-- account's first external address go to the first external address of the
-- other account, less a fee of 1000
sweepOfFunding :: TxSignData 'Btc
sweepOfFunding =
  TxSignData (spendingTx [(txHash funding, 0)] [(externalAddr2, 19000)]) [funding] [] [legacyPath (Deriv :/ idx 0 :/ idx 0)] Nothing Nothing [] noLabel

-- | A sweep by the other account of the coin of 'secondFunding': the 10000
-- at the account's second external address go to the first external
-- address of the other account, less a fee of 1000
sweepOfSecondFunding :: TxSignData 'Btc
sweepOfSecondFunding =
  TxSignData (spendingTx [(txHash secondFunding, 0)] [(externalAddr2, 9000)]) [secondFunding] [] [legacyPath (Deriv :/ idx 0 :/ idx 0)] Nothing Nothing [] noLabel

-- | The transaction of a file that somebody else wrote: it pays 9000 to
-- the first receiving address of the account, from a coin of another
-- wallet, and names the transactions given as those it replaces
claimingToReplace :: [TxHash] -> TxSignData 'Btc
claimingToReplace claimed =
  TxSignData (spendingTx [(txHash outsideCoin, 0)] [(externalAddr 0, 9000)]) [outsideCoin] [] [legacyPath (Deriv :/ idx 0 :/ idx 0)] Nothing Nothing claimed noLabel
  where
    outsideCoin = spendingTx [(fakeTxHash 7, 0)] [(otherAddr 3, 10000)]

-- | When a transaction in preparation was created, if the wallet holds it
createdOf :: TxInfo 'Btc -> Maybe UTCTime
createdOf info = case txInfoStatus info of
  Pending status -> pendingCreated status
  OnChain _ -> Nothing

-- | A sweep on Bitcoin Cash of the outpoint of 'funding', to the first
-- receiving address of a Bitcoin Cash account of the test wallet: as if
-- 'funding' came from before the fork, when a transaction had the same id
-- on both chains
cashSweepOfFunding :: TxSignData 'Bch
cashSweepOfFunding =
  TxSignData (spendingTx [(txHash funding, 0)] [(bchExternalAddr, 19000)]) [retypedTx funding] [] [legacyPath (Deriv :/ idx 0 :/ idx 0)] Nothing Nothing [] noLabel

-- | Whether a pending transaction holds the coin
transactionLocked :: JsonCoin 'Btc -> Bool
transactionLocked c = jsonCoinLock c == Just LockedByTransaction

-- | The coins of the account, by address, and whether a pending transaction
-- holds each
lockedCoins :: DBAccountId -> ExceptT Failure (DB IO) [(Address 'Btc, Bool)]
lockedCoins accId = map (\c -> (jsonCoinAddress c, transactionLocked c)) <$> coinsOfAccount accId

-- | The payment of 'unsignedPayment' as Bitcoin Core signed and
-- finalized the file hw writes for it, in
-- test/data/psbt/core/pending-payment-finalized.psbt: another signer's
-- signature, which differs from the one hw makes, and no derivation record
-- on the input, which Core clears when it finalizes an input. The file is
-- read as importtx reads it, for the test account.
corePayment :: IO (TxSignData 'Btc)
corePayment = do
  text <- BS.readFile "test/data/psbt/core/pending-payment-finalized.psbt"
  file <- expectRight $ psbtTxFile @'Btc Nothing [[FileAccount testAccountPub Bip44 "m/44'/0'/0'" testFingerprint (AnyNetwork btc)]] =<< decodePsbtBase64 text
  return (txFileData (valueOn btc file))

importingSpec :: Spec
importingSpec =
  describe "Importing a pending transaction" $ do
    let cfg = newConfig
    -- The coin of 20000 pays 8000 to another wallet and 11774 of change
    -- to the key of the account at /1/2000000000, where no wallet looks
    it "refuses a transaction whose change lies beyond the index 1000000 of its chain" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        let farPath = Deriv :/ idx 1 :/ idx 2000000000 :: SoftPath
            farAddr = fromJust (keyAddress Bip44 (pubAt farPath testAccountPub))
            tx = spendingTx [(txHash funding, 0)] [(otherAddr 0, 8000), (farAddr, 11774)]
        lift $
          dbShouldFailWith "The path bip44/1/2000000000 of an output is beyond the index 1000000, the furthest that hw pays along a chain of an account" $
            importTo accId (TxSignData tx [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath farPath] Nothing Nothing [] noLabel)
    it "locks the coins it spends and leaves the others free" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccountTwice cfg accId
        first <- payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
        _ <- importTo accId first
        held <- lockedCoins accId
        liftIO $ held `shouldMatchList` [(externalAddr 0, True), (externalAddr 1, False)]
        -- Only the free coin of 10000 is left to build from
        lift $
          dbShouldFailWith "The coins do not cover the amount and the fee" $
            payment cfg accId [] (otherAddr 1) 12000
        second <- payment cfg accId [] (otherAddr 1) 7000
        liftIO $
          sortedOutputs (txSignDataTx second)
            `shouldBe` builtTx 800002 [(txHash secondFunding, 0)] [(internalAddr 1, 2774), (otherAddr 1, 7000)]
        _ <- importTo accId second
        bothHeld <- lockedCoins accId
        liftIO $ bothHeld `shouldMatchList` [(externalAddr 0, True), (externalAddr 1, True)]
        lift $
          dbShouldFailWith "The coins do not cover the amount and the fee" $
            payment cfg accId [] (otherAddr 2) 1000
    it "takes no change address for a transaction without change" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        -- 19808 to otherAddr 2 leaves exactly the fee of 192 for one input
        -- and one output at 1 satoshi per byte
        tsd <- payment cfg accId [] (otherAddr 2) 19808
        liftIO $ do
          txSignDataTx tsd `shouldBe` builtTx 800002 [(txHash funding, 0)] [(otherAddr 2, 19808)]
          txSignDataOutputPaths tsd `shouldBe` []
        -- One output, so nothing is shuffled and the hash is fixed. Computed
        -- apart from hw from the parts of the two transactions: version 2,
        -- lock time 800002. As a version 1 transaction with no lock time,
        -- the same computation gives afc69158…596c, and with final sequences
        -- as well 720a9cfe…696c.
        importTo accId tsd `dbShouldBeE` "43a4f39c6be9b7e98f1b2f1fca9b79f5af1adc07ffa14b42b82cc08b3c7b4a84"
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [True]
        (dBAddressIndex <$> changeOf cfg accId) `dbShouldBeE` 0
    it "holds a payment to an external address of the wallet as an internal transaction" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        _ <- genExtAddress cfg accId ""
        tsd <- payment cfg accId [] (externalAddr 1) 8000
        -- 8000 to the wallet's own /0/1 and the change to /1/0: 226 bytes at
        -- 1 satoshi per byte leave 11774
        liftIO $ do
          sortedOutputs (txSignDataTx tsd)
            `shouldBe` builtTx 800002 [(txHash funding, 0)] [(externalAddr 1, 8000), (internalAddr 0, 11774)]
          txSignDataInputPaths tsd `shouldBe` [legacyPath (Deriv :/ idx 0 :/ idx 0)]
          txSignDataOutputPaths tsd `shouldMatchList` [legacyPath (Deriv :/ idx 0 :/ idx 1), legacyPath (Deriv :/ idx 1 :/ idx 0)]
        pendingHash <- importTo accId tsd
        -- Only the fee leaves the wallet
        summaries <- pendingOf accId Nothing Nothing
        liftIO $ do
          map pendingFlags summaries `shouldBe` [Just ((pendingHash, False, False, False))]
          map (summaryType . txInfoSummary) summaries `shouldBe` [TxInternal]
          map (summaryAmount . txInfoSummary) summaries `shouldBe` [-226]
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [True]
        -- The change address is taken
        (dBAddressIndex <$> changeOf cfg accId) `dbShouldBeE` 1
    it "replaces the unsigned version with the signed one" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, False, False, False))]
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        importTo accId signed `dbShouldBeE` pendingHash
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, False, False))]
    -- A command that builds a transaction never builds one the wallet
    -- holds, but for a sweep: its coins are outside the wallet. 5da8fd65 is
    -- the short id of the unsigned payment, the start of its nosigHash.
    it "refuses a transaction just built that the wallet holds already, naming it, signtx and deletetx" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        pool <- poolOf accId
        unsigned <- unsignedPayment cfg accId
        _ <- importTo accId unsigned
        lift $
          dbShouldFailWith "The wallet holds this transaction already, as the pending transaction 5da8fd65. hw signtx 5da8fd65 signs it, and hw deletetx 5da8fd65 deletes it" $
            importPreparedTx pool Nothing [] unsigned
    it "says what it did: a transaction is newly pending, then a new version, then held already" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        pool <- poolOf accId
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        (snd <$> importedTx pool unsigned) `dbShouldBeE` NewlyPending
        (snd <$> importedTx pool signed) `dbShouldBeE` NewVersion
        (snd <$> importedTx pool signed) `dbShouldBeE` HeldAlready
    -- A user who imports a file a second time, to be sure, did nothing wrong
    it "changes nothing, with no error, when the file is the version held" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        pool <- poolOf accId
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        importedTx pool unsigned `dbShouldBeE` (pendingHash, HeldAlready)
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, False, False, False))]
    it "keeps the signed version, with no error, when the unsigned file comes after it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        pool <- poolOf accId
        unsigned <- unsignedPayment cfg accId
        (pendingHash, _) <- signedPending cfg accId
        importedTx pool unsigned `dbShouldBeE` (pendingHash, HeldAlready)
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, False, False))]
    it "replaces a signed version with one signed by another signer" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        (byWallet, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        byCore <- liftIO $ corePayment
        -- Both versions are valid, with different signatures, so different ids
        liftIO $ do
          verifySignedTx btc byCore `shouldBe` Right ()
          -- The id Bitcoin Core gives the signed transaction with decoderawtransaction
          txHash (txSignDataTx byCore) `shouldBe` "5e56f64882174577d459b3350a592658854a45813389796017e48a6abe94d584"
          txHash (txSignDataTx byCore) `shouldNotBe` txHash (txSignDataTx byWallet)
        importTo accId byWallet `dbShouldBeE` pendingHash
        importTo accId byCore `dbShouldBeE` pendingHash
        -- The wallet holds the version imported last: broadcast sends that one
        stored <- lookupPendingTx pendingHash
        liftIO $ (txSignDataTx . pendingTxData . valueOn btc <$> stored) `shouldBe` Just (txSignDataTx byCore)
    -- Core clears the derivation records of the input it finalized: the
    -- file names no path of the input, and the wallet knows it
    it "takes the signatures of a version finalized by other software, and keeps the paths and the label held" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned {txSignDataLabel = "Rent"}
        byCore <- liftIO $ corePayment
        liftIO $ txSignDataInputPaths byCore `shouldBe` []
        importTo accId byCore `dbShouldBeE` pendingHash
        held <- valueOn btc <$> requirePendingTx pendingHash
        liftIO $ do
          txSignDataTx held.pendingTxData `shouldBe` txSignDataTx byCore
          txSignDataInputPaths held.pendingTxData `shouldBe` [legacyPath (Deriv :/ idx 0 :/ idx 0)]
          txSignDataOutputPaths held.pendingTxData `shouldBe` [legacyPath (Deriv :/ idx 1 :/ idx 0)]
          txSignDataLabel held.pendingTxData `shouldBe` "Rent"
          txSignDataFingerprint held.pendingTxData `shouldBe` Just testFingerprint
        -- The payment is still the account's: 8000 sent and the fee of 226
        -- paid, 8226 out of the wallet
        summaries <- pendingOf accId Nothing Nothing
        liftIO $ map (summaryAmount . txInfoSummary) summaries `shouldBe` [-8226]
    -- The user may change the label while the file is away to be signed
    it "keeps the label held when a signed version comes in with another label" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned {txSignDataLabel = "Rent of October"}
        (signed, _) <- orFail $ signWalletTx btc unsigned {txSignDataLabel = "Rent"} [(Bip44, testAccountKey)]
        _ <- importTo accId signed
        ((.pendingTxData.txSignDataLabel) . valueOn btc <$> requirePendingTx pendingHash) `dbShouldBeE` "Rent of October"

    it "takes the label of a signed version when the version held has none" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        (signed, _) <- orFail $ signWalletTx btc unsigned {txSignDataLabel = "Rent"} [(Bip44, testAccountKey)]
        _ <- importTo accId signed
        ((.pendingTxData.txSignDataLabel) . valueOn btc <$> requirePendingTx pendingHash) `dbShouldBeE` "Rent"

    it "refuses a transaction pending in another portfolio, naming where it is" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (otherId, _) <- testNewAcc2
        unsigned <- unsignedPayment cfg accId
        _ <- importTo accId unsigned
        lift $
          dbShouldFailWith "The transaction is pending in portfolio0 of wallet0 on btc" $
            importTo otherId unsigned
    it "refuses a signed transaction whose signatures do not check out" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        let broken = signed {txSignDataTx = withBrokenSignature (txSignDataTx signed)}
        lift $
          dbShouldFailWith "Invalid signature for input 0 (1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj)" $
            importTo accId broken
        pendingOf accId Nothing Nothing `dbShouldBeE` []
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [False]
    it "keeps the unsigned version when the signed one does not check out" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        let broken = signed {txSignDataTx = withBrokenSignature (txSignDataTx signed)}
        lift $
          dbShouldFailWith "Invalid signature for input 0 (1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj)" $
            importTo accId broken
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, False, False, False))]
    -- The network has the signatures of the wallet. The version Bitcoin
    -- Core signed has another signature. fecdc9bb is the short id of the
    -- payment as the wallet signed it, the start of its txid.
    it "refuses another signed version of a transaction that was sent, by its short id" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        byCore <- liftIO corePayment
        lift $
          dbShouldFailWith "The wallet sent this transaction already, as fecdc9bb, and the network has its signatures: another signed version cannot take its place" $
            importTo accId byCore
    it "changes nothing, with no error, for the file of a transaction that was sent" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        pool <- poolOf accId
        (pendingHash, signed) <- signedPending cfg accId
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        importedTx pool signed `dbShouldBeE` (pendingHash, HeldAlready)
    -- The answer was "A coin referenced by the transaction is locked": no
    -- coin, no transaction, and a word that sent the user to unlockcoin.
    -- 14e52a55:0 is the coin of 20000 of the funded account, by its short
    -- id, and fecdc9bb the signed payment that spends it.
    it "refuses a transaction spending a coin another pending transaction holds, naming the coin, that transaction and deletetx" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- signedPending cfg accId
        let spend = spendingTx [(txHash funding, 0)] [(otherAddr 3, 19000)]
        lift $
          dbShouldFailWith "The transaction spends the coin 14e52a55:0, which the pending transaction fecdc9bb spends already. hw deletetx fecdc9bb deletes that transaction and frees the coin" $
            importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel)
    it "locks the coin of another portfolio it spends, in that portfolio too" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        otherId <- otherAccount cfg
        _ <- importTo otherId sweepOfFunding
        lockedCoins accId `dbShouldBeE` [(externalAddr 0, True)]
        lift $
          dbShouldFailWith "The coins do not cover the amount and the fee" $
            payment cfg accId [] (otherAddr 0) 8000
    -- pendingtxs of the active portfolio does not list that transaction
    it "refuses a transaction spending a coin a pending transaction of another portfolio holds, naming the portfolio" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- signedPending cfg accId
        otherId <- otherAccount cfg
        lift $
          dbShouldFailWith "The transaction spends the coin 14e52a55:0, which the pending transaction fecdc9bb of portfolio0 of wallet0 on btc spends already. hw deletetx fecdc9bb deletes that transaction and frees the coin" $
            importTo otherId sweepOfFunding
    it "takes a Bitcoin Cash sweep of an outpoint a Bitcoin payment holds: the chains keep their coins apart" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- signedPending cfg accId
        (cashId, _) <- testNewAccBch
        _ <- genExtAddress cfg cashId ""
        cashPool <- valueOn bch . accountPool <$> getAccountById cashId
        sweepHash <- importPendingTx cashPool cashSweepOfFunding
        -- It held no coin of the wallet on Bitcoin Cash, and the Bitcoin
        -- payment still holds its coin
        deleteTx (sameStores (toStore emptyStore)) sweepHash `dbShouldBeE` (0, 0)
        lockedCoins accId `dbShouldBeE` [(externalAddr 0, True)]
    -- A replacement spends a coin of the transaction it replaces (BIP
    -- 125). The file names the signed payment fecdc9bb, which spends the
    -- coin of 20000, and spends a coin of another wallet: held as its
    -- replacement, it would lock the coins of the payment, and delete
    -- the payment once sent.
    it "refuses a transaction that says it replaces a pending payment and spends none of its coins" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        lift $
          dbShouldFailWith "The transaction says that it replaces fecdc9bb, but it spends none of the coins that fecdc9bb spends" $
            importTo accId (claimingToReplace [txHash (txSignDataTx signed)])
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just (pendingHash, True, False, False)]
    -- The transaction spends the coin 1 of the transaction 9. The stuck
    -- payment 3 spends that coin too, and the payment 4 spends the
    -- change of the stuck one, its output 1.
    it "replaces the transaction whose coin it spends, and the one that spends an output of that transaction" $
      notReplaced
        (spendingTx [(fakeTxHash 9, 1)] [(otherAddr 0, 8000)])
        [(fakeTxHash 3, Set.fromList [OutPoint (fakeTxHash 9) 1]), (fakeTxHash 4, Set.fromList [OutPoint (fakeTxHash 3) 1])]
        `shouldBe` []
    -- The payment 3 spends another coin of the transaction 9, so both
    -- transactions stay on the network beside this one
    it "replaces neither a transaction none of whose coins it spends, nor the one that spends an output of that transaction" $
      notReplaced
        (spendingTx [(fakeTxHash 9, 1)] [(otherAddr 0, 8000)])
        [(fakeTxHash 3, Set.fromList [OutPoint (fakeTxHash 9) 0]), (fakeTxHash 4, Set.fromList [OutPoint (fakeTxHash 3) 1])]
        `shouldBe` [fakeTxHash 3, fakeTxHash 4]
    -- The sweep alone is imported, in the test above
    it "refuses a Bitcoin Cash transaction that names a transaction it replaces" $
      inDatabaseE $ do
        (cashId, _) <- testNewAccBch
        _ <- genExtAddress cfg cashId ""
        cashPool <- valueOn bch . accountPool <$> getAccountById cashId
        lift $
          dbShouldFailWith "The transaction says that it replaces another one, but Bitcoin Cash replaces no transaction: its nodes keep the first one they see" $
            importPendingTx cashPool cashSweepOfFunding {txSignDataReplaces = [fakeTxHash 3]}
    -- 14e52a55 is the short id of the funding transaction
    it "refuses a transaction spending a coin the user locked, and names the coin and unlockcoin" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        _ <- lockCoin =<< walletCoin newConfig (AtActive Nothing) Nothing (OutPoint (txHash funding) 0)
        let spend = spendingTx [(txHash funding, 0)] [(otherAddr 3, 19000)]
        lift $
          dbShouldFailWith "The transaction spends the coin 14e52a55:0, which is locked by you: unlockcoin 14e52a55:0 unlocks it" $
            importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel)
    it "refuses under coin control a coin the user locked" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        _ <- lockCoin =<< walletCoin newConfig (AtActive Nothing) Nothing (OutPoint (txHash funding) 0)
        lift $
          dbShouldFailWith "A chosen coin does not exist or is not spendable" $
            payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
    -- The coin of the funding is at the first receiving address, which has
    -- the tag kyc, and kyc locks its coins
    it "refuses a transaction spending a coin a tag locks, as a sweep or a transaction made elsewhere would, and names the coin and the tag" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        kycLocksFunding accId
        let spend = spendingTx [(txHash funding, 0)] [(otherAddr 3, 19000)]
        lift $
          dbShouldFailWith "The transaction spends the coin 14e52a55:0, which the tag kyc locks. A payment made with --spend-from-tag kyc spends it, and hw tag kyc --unlock-coins unlocks it" $
            importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel)
    -- The first receiving address has kyc and cold, which both lock
    -- their coins, and the payment named kyc alone
    it "refuses a transaction spending a coin two tags lock when the payment named one of them, and names the other" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        kycLocksFunding accId
        first <- liftMaybe "The account has no first receiving address" =<< lift (addressAt accId AddrExternal 0)
        lift $ tagAddress first [coldTag]
        lift $ setTagLocksCoins coldTag True
        pool <- poolOf accId
        let spend = spendingTx [(txHash funding, 0)] [(otherAddr 3, 19000)]
        lift $
          dbShouldFailWith "The transaction spends the coin 14e52a55:0, which the tag cold locks. A payment made with --spend-from-tag cold spends it, and hw tag cold --unlock-coins unlocks it" $
            importPreparedTx pool Nothing [kycTag] (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel)
    it "refuses a transaction spending a coin two tags lock, and names both" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        kycLocksFunding accId
        first <- liftMaybe "The account has no first receiving address" =<< lift (addressAt accId AddrExternal 0)
        lift $ tagAddress first [coldTag]
        lift $ setTagLocksCoins coldTag True
        let spend = spendingTx [(txHash funding, 0)] [(otherAddr 3, 19000)]
        lift $
          dbShouldFailWith "The transaction spends the coin 14e52a55:0, which the tags cold and kyc lock. A payment that names each of them with --spend-from-tag spends it, and hw tag TAG --unlock-coins unlocks the coins of a tag" $
            importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel)
    it "takes a payment spending a coin a tag locks when the payment named the tag, and the transaction then holds the coin" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        kycLocksFunding accId
        pool <- poolOf accId
        let spend = spendingTx [(txHash funding, 0)] [(otherAddr 3, 19000)]
        _ <- importPreparedTx pool Nothing [kycTag] (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel)
        lockedCoins accId `dbShouldBeE` [(externalAddr 0, True)]
    it "refuses under coin control a coin a tag locks" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        kycLocksFunding accId
        lift $
          dbShouldFailWith "A chosen coin does not exist or is not spendable" $
            payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
    -- The history knows nothing of the coin, so it is named in full
    it "refuses a transaction spending a coin the wallet does not have, naming the coin, the sync to run and signtx --input" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        -- A payment to the wallet's first address that the wallet never saw
        let unseen = spendingTx [(fakeTxHash 3, 0)] [(externalAddr 0, 5000)]
            spend = spendingTx [(txHash unseen, 0)] [(otherAddr 3, 4000)]
        lift $
          dbShouldFailWith "The transaction spends the coin 36894148e39582f551f4f967052c997ed72e0c5b9594eaa13a86fe8394eecbed:0, which the wallet does not have. hw sync finds the coins received since the last sync: run it, then import the file again. A computer that stays offline holds no coins, and importtx cannot work there: sign the file with hw signtx --input instead" $
            importTo accId (TxSignData spend [unseen] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel)
    -- The history has the transaction that made the coin, 'funding',
    -- whose short id is 14e52a55, and the network dropped it, as when
    -- its sender replaced it
    it "refuses a transaction spending a coin of a transaction the network dropped, and says that the coin does not exist" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- genExtAddress cfg accId ""
        pool <- poolOf accId
        _ <- lift $ repsertSummary pool (txHash funding) (Store.BlockRef 800000 1) fixtureTime paymentSummary Nothing
        lift $ markTxInfoDead pool 800000 (txHash funding)
        let spend = spendingTx [(txHash funding, 0)] [(otherAddr 3, 19000)]
        lift $
          dbShouldFailWith "The transaction spends the coin 14e52a55:0, but the network dropped the transaction that made this coin, so the coin does not exist. hw show 14e52a55 shows that transaction" $
            importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel)
    -- A payment prepared on another computer of the wallet pays its
    -- change to /1/1, when this one has generated /1/0 alone
    it "takes a transaction paying change to an address the wallet has not generated, and generates its chain up to it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        let spend = spendingTx [(txHash funding, 0)] [(internalAddr 1, 11774), (otherAddr 0, 8000)]
        _ <- importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath (Deriv :/ idx 1 :/ idx 1)] Nothing Nothing [] noLabel)
        (dBAccountInternal <$> getAccountById accId) `dbShouldBeE` 2
    -- It pays the receiving address /0/2, when this wallet has generated
    -- /0/0 alone
    it "takes a transaction paying a receiving address the wallet has not generated, and generates its chain up to it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        let spend = spendingTx [(txHash funding, 0)] [(externalAddr 2, 11774), (otherAddr 0, 8000)]
        _ <- importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath (Deriv :/ idx 0 :/ idx 2)] Nothing Nothing [] noLabel)
        (dBAccountExternal <$> getAccountById accId) `dbShouldBeE` 3
    -- 1KANnCm9fYm1z6A8o7hPMjsBCqgFWt9v8N is the receiving address /0/1000
    -- of the account, of which the store has reported no address as used:
    -- the thousand count from the start of the chain, /0/0 to /0/999
    it "refuses a transaction paying an address the wallet has not generated, over a thousand past the last used one of its chain" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        let spend = spendingTx [(txHash funding, 0)] [(testAddress "1KANnCm9fYm1z6A8o7hPMjsBCqgFWt9v8N", 11774), (otherAddr 0, 8000)]
        lift $
          dbShouldFailWith "The transaction pays the address at bip44/0/1000, which the wallet has not generated and which lies over a thousand past the last used address of its chain, further than hw generates on the word of a file. hw sync finds the addresses used since: run it, then import the file again" $
            importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath (Deriv :/ idx 0 :/ idx 1000)] Nothing Nothing [] noLabel)
    -- The change of the payment is at the first change address of the
    -- bip44 account, /1/0
    it "holds the change address of the type its change went to, and leaves the first one of the other type free" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- signedPending cfg accId
        pool <- poolOf accId
        (dBAddressAddress <$> changeAddress cfg pool Bip44) `dbShouldBeE` "1NqNFsuS7K3dfF8RnAVr9YYCMvJuF9GCn6"
        (dBAddressAddress <$> changeAddress cfg pool Bip84) `dbShouldBeE` "bc1ql5j70a05srlvee3ugweyqukdfwwaph4pwaup74"

    -- The pool holds 20000 at the first receiving address of its bip44
    -- account and 10000 at that of its bip84 account: a payment of 25000
    -- needs both
    it "holds a payment that spends a bip44 and a bip84 coin of the pool together, and locks both" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (segwitId, _) <- testNewSegwitAcc
        fundAccount cfg accId
        _ <- genExtAddress cfg segwitId ""
        let segwitFunding = spendingTx [(fakeTxHash 2, 0)] [(segwitExternalAddr 0, 10000)]
        lift $ insertRawTx segwitFunding
        _ <- refreshCoins btc segwitId (const seenTime) [segwitExternalAddr 0] [storeCoin (txHash segwitFunding, 0) (Just 0) (segwitExternalAddr 0) 10000]
        unsigned <- payment cfg accId [] (otherAddr 0) 25000
        pendingHash <- importTo accId (signedByWallet unsigned)
        summaries <- pendingOf accId Nothing Nothing
        liftIO $ do
          map pendingFlags summaries `shouldBe` [Just (pendingHash, True, False, False)]
          map (Map.keys . summaryMyInputs . txInfoSummary) summaries `shouldBe` [[externalAddr 0, segwitExternalAddr 0]]
          map (summaryKinds . txInfoSummary) summaries `shouldBe` [[Bip44, Bip84]]
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [True]
        (map transactionLocked <$> coinsOfAccount segwitId) `dbShouldBeE` [True]

    it "refuses a transaction whose change address another pending transaction holds" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccountTwice cfg accId
        first <- payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
        _ <- importTo accId first
        -- The change of the first payment went to /1/0
        let spend = spendingTx [(txHash secondFunding, 0)] [(internalAddr 0, 2774), (otherAddr 1, 7000)]
        lift $
          dbShouldFailWith "Some of the internal output addresses are not free" $
            importTo accId (TxSignData spend [secondFunding] [legacyPath (Deriv :/ idx 0 :/ idx 1)] [legacyPath (Deriv :/ idx 1 :/ idx 0)] Nothing Nothing [] noLabel)

    -- The first payment holds /1/0 for its change, and --change-back
    -- named /1/0 for the change of the second: the user chose it
    it "takes a transaction whose change goes back to the address --change-back named, though another pending transaction holds it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccountTwice cfg accId
        first <- payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
        _ <- importTo accId first
        pool <- poolOf accId
        let spend = spendingTx [(txHash secondFunding, 0)] [(internalAddr 0, 2774), (otherAddr 1, 7000)]
        _ <- importPreparedTx pool (Just (internalAddr 0)) [] (TxSignData spend [secondFunding] [legacyPath (Deriv :/ idx 0 :/ idx 1)] [legacyPath (Deriv :/ idx 1 :/ idx 0)] Nothing Nothing [] noLabel)
        (length <$> pendingTxs pool) `dbShouldBeE` 2

    -- --change-back named the receiving address /0/1, which the payment
    -- does not pay: its change at /1/0 is the builder's, and the first
    -- payment holds it
    it "refuses a change address another pending transaction holds, when --change-back named another address" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccountTwice cfg accId
        first <- payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
        _ <- importTo accId first
        pool <- poolOf accId
        let spend = spendingTx [(txHash secondFunding, 0)] [(internalAddr 0, 2774), (otherAddr 1, 7000)]
        lift $
          dbShouldFailWith "Some of the internal output addresses are not free" $
            importPreparedTx pool (Just (externalAddr 1)) [] (TxSignData spend [secondFunding] [legacyPath (Deriv :/ idx 0 :/ idx 1)] [legacyPath (Deriv :/ idx 1 :/ idx 0)] Nothing Nothing [] noLabel)

    -- The change address /1/0 has had a transaction
    it "refuses a transaction whose change goes to a used change address" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        lift $ updateAddressBalances accId [Store.Balance (internalAddr 0) (Satoshi 0) (Satoshi 0) 0 1 (Satoshi 5000)]
        let spend = spendingTx [(txHash funding, 0)] [(internalAddr 0, 11774), (otherAddr 0, 8000)]
        lift $
          dbShouldFailWith "Some of the internal output addresses are not free" $
            importTo accId (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath (Deriv :/ idx 1 :/ idx 0)] Nothing Nothing [] noLabel)

    it "takes a transaction whose change goes back to a used change address --change-back named" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        lift $ updateAddressBalances accId [Store.Balance (internalAddr 0) (Satoshi 0) (Satoshi 0) 0 1 (Satoshi 5000)]
        pool <- poolOf accId
        let spend = spendingTx [(txHash funding, 0)] [(internalAddr 0, 11774), (otherAddr 0, 8000)]
        _ <- importPreparedTx pool (Just (internalAddr 0)) [] (TxSignData spend [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath (Deriv :/ idx 1 :/ idx 0)] Nothing Nothing [] noLabel)
        (length <$> pendingTxs pool) `dbShouldBeE` 1

listingSpec :: Spec
listingSpec =
  describe "Listing the pending transactions" $ do
    let cfg = newConfig
    it "lists them newest first, and after a given one when asked" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (first, second) <- twoPending cfg accId
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((second, False, False, False)), Just ((first, False, False, False))]
        cursor <- cursorAmong [accId] second
        ((pendingFlags <$>) <$> pendingOf accId (Just cursor) (Just 1))
          `dbShouldBeE` [Just ((first, False, False, False))]

    it "tells where --after goes on after a transaction, and refuses one that is not among those listed" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        otherId <- otherAccount cfg
        (first, _) <- twoPending cfg accId
        cursor <- cursorAmong [accId] first
        pendingCursor Nothing first `dbShouldBeE` cursor
        lift $ dbShouldFailWith "The pending transaction is not among those listed" $ cursorAmong [otherId] first
        lift $ dbShouldFailWith "The pending transaction does not exist" $ pendingCursor Nothing (fakeTxHash 9)

    -- The listing is ordered by the nosigHash, whichever hash names the
    -- transaction
    it "goes on after a signed transaction named by its txid, at its creation time and its nosigHash" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        let key = nosigHash unsigned.txSignDataTx
        lift . P.insert_ =<< heldRow accId signed
        cursorAmong [accId] (txHash signed.txSignDataTx) `dbShouldBeE` (fixtureTime, key)
    it "lists nothing for an account without any" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        pendingOf accId Nothing Nothing `dbShouldBeE` []

    -- Portfolio 0 of wallet0 pays from its first coin, then portfolio 0
    -- of wallet1 holds a sweep of the second coin of the first to its
    -- first address
    it "lists those of every portfolio, newest first, each with where it is" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        otherId <- otherAccount cfg
        fundAccountTwice cfg accId
        paid <- importTo accId =<< payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
        swept <- importTo otherId sweepOfSecondFunding
        (map (fmap pendingFlags . placedOnBtc) <$> pendingAfter Nothing Nothing Nothing)
          `dbShouldBeE` [(Place (PortfolioRef 1 0) (AnyNetwork btc), Just (swept, False, False, False)), (mainPlace, Just (paid, False, False, False))]
        otherPool <- poolOf otherId
        (map (fmap pendingFlags . placedOnBtc) <$> pendingAfter (Just [On btc otherPool]) Nothing Nothing)
          `dbShouldBeE` [(Place (PortfolioRef 1 0) (AnyNetwork btc), Just (swept, False, False, False))]

    it "gives each the time it was created" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        lift . P.insert_ =<< heldRow accId unsigned
        (map createdOf <$> pendingOf accId Nothing Nothing) `dbShouldBeE` [Just fixtureTime]

    it "keeps the time it was created when a signed version takes its place" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        lift . P.insert_ =<< heldRow accId unsigned
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        _ <- importTo accId signed
        (map createdOf <$> pendingOf accId Nothing Nothing) `dbShouldBeE` [Just fixtureTime]

    -- As a file of an offline signer would be
    it "knows no creation time for signing data the wallet does not hold" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pool <- poolOf accId
        (createdOf <$> txInfoOf pool unsigned) `dbShouldBeE` Nothing
    it "reports a row whose signing data does not decode, instead of hiding it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        pool <- poolOf accId
        lift $ P.insert_ $ DBPendingTx pool.poolPortfolio "btc" (hashBytes (fakeTxHash 7)) "not signing data" False False fixtureTime ""
        listed <- lift $ runExceptT $ pendingOf accId Nothing Nothing
        deleted <- lift $ runExceptT $ deleteTx (sameStores (toStore emptyStore)) (fakeTxHash 7)
        liftIO $ do
          listed `shouldSatisfy` isLeft
          deleted `shouldSatisfy` isLeft
          deleted `shouldNotBe` Left (failureSaying noPendingTx)

-- pendingtxs shows an unsigned transaction by its nosigHash, and a signed
-- one by its txid. The commands take either.
namingSpec :: Spec
namingSpec =
  describe "A pending transaction named by a command" $ do
    let cfg = newConfig
    it "is found by its txid once signed" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (_, signed) <- signedPending cfg accId
        ((.pendingTxData) . valueOn btc <$> requirePendingTx (txHash signed.txSignDataTx)) `dbShouldBeE` signed
    it "is still found by its nosigHash once signed" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        ((.pendingTxData) . valueOn btc <$> requirePendingTx pendingHash) `dbShouldBeE` signed

    -- The short id of a hash is its first 8 digits
    it "is found by the short id of either of its hashes once signed" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        let txid = txHash signed.txSignDataTx
        pendingHashesWith (shortIdOf pendingHash) `dbShouldBeE` [pendingHash]
        pendingHashesWith (shortIdOf txid) `dbShouldBeE` [txid]

    -- The hashes of the pending transaction are real ones, which do not
    -- start with 00000000
    it "is not found by a short id neither of its hashes has" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- signedPending cfg accId
        pendingHashesWith (typedShortId "00000000") `dbShouldBeE` []

labellingSpec :: Spec
labellingSpec =
  describe "Labelling a transaction" $ do
    let cfg = newConfig
        -- Where the transactions of a labelling answer are, each with the
        -- label of its transaction
        labelsOf answered = [txInfoLabel <$> placedOnBtc held | held <- answered]
        otherPlace = Place (PortfolioRef 1 0) (AnyNetwork btc)
    it "keeps the label of a pending transaction in its signing data, which its file carries" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        (labelsOf <$> labelTransaction pendingHash "Rent") `dbShouldBeE` [(mainPlace, "Rent")]
        ((.pendingTxData.txSignDataLabel) . valueOn btc <$> requirePendingTx pendingHash) `dbShouldBeE` "Rent"

    it "finds a signed pending transaction by its txid" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        _ <- labelTransaction (txHash signed.txSignDataTx) "Rent"
        ((.pendingTxData.txSignDataLabel) . valueOn btc <$> requirePendingTx pendingHash) `dbShouldBeE` "Rent"

    it "removes the label of a pending transaction with an empty one" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned {txSignDataLabel = "Rent"}
        (labelsOf <$> labelTransaction pendingHash "") `dbShouldBeE` [(mainPlace, "")]
        ((.pendingTxData.txSignDataLabel) . valueOn btc <$> requirePendingTx pendingHash) `dbShouldBeE` ""

    -- A payment from one portfolio to another is in the history of both
    it "labels a transaction of the history in every portfolio that has it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (otherId, _) <- testNewAcc2
        forM_ [accId, otherId] $ \holder -> do
          pool <- poolOf holder
          lift $ repsertSummary pool (fakeTxHash 5) (Store.BlockRef 800000 1) fixtureTime paymentSummary Nothing
        labelled <- labelTransaction (fakeTxHash 5) "To savings"
        liftIO $ labelsOf labelled `shouldMatchList` [(mainPlace, "To savings"), (otherPlace, "To savings")]
        labelOf accId (fakeTxHash 5) `dbShouldBeE` "To savings"
        labelOf otherId (fakeTxHash 5) `dbShouldBeE` "To savings"

    it "labels a transaction of the history in no portfolio that does not have it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (otherId, _) <- testNewAcc2
        pool <- poolOf accId
        _ <- lift $ repsertSummary pool (fakeTxHash 5) (Store.BlockRef 800000 1) fixtureTime paymentSummary Nothing
        (labelsOf <$> labelTransaction (fakeTxHash 5) "Salary") `dbShouldBeE` [(mainPlace, "Salary")]
        labelOf otherId (fakeTxHash 5) `dbShouldBeE` ""

    it "refuses a transaction the wallet does not have" $
      inDatabase $ do
        _ <- runExceptT $ testNewAcc
        dbShouldFailWith "The wallet has no transaction 0000000000000000000000000000000000000000000000000000000000000005" $
          labelTransaction (fakeTxHash 5) "Rent"

sendingSpec :: Spec
sendingSpec =
  describe "Sending a pending transaction" $ do
    let cfg = newConfig
    it "marks it online once the store took it, and stores its raw transaction" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        (On _ (Placed _ sent), _) <- sendPending (btcStores (toStore (storeKnowing signed))) withoutAsking pendingHash
        liftIO $ pendingFlags sent `shouldBe` Just ((pendingHash, True, True, False))
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]
        lift (hasRawTx (txHash (txSignDataTx signed))) `dbShouldBeE` True
    it "says that the store lists it, when the store does" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        (_, listing) <- sendPending (btcStores (toStore (storeKnowing signed))) withoutAsking pendingHash
        liftIO $ listing `shouldBe` Listed
    -- The row is keyed by the nosigHash, which marking it online must use
    it "marks a transaction named by its txid online" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        _ <- sendPending (btcStores (toStore (storeKnowing signed))) withoutAsking (txHash signed.txSignDataTx)
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]
    it "sends again a transaction that is already online" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        -- As if sent once, then lost by the store
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        lift $ insertRawTx (txSignDataTx signed)
        published <- liftIO $ newIORef []
        (On _ (Placed _ sent), _) <- sendPending (btcStores (notingPublished published (toStore (storeKnowing signed)))) withoutAsking pendingHash
        liftIO $ readIORef published `shouldReturn` [txSignDataTx signed]
        liftIO $ pendingFlags sent `shouldBe` Just ((pendingHash, True, True, False))
        -- The raw transaction is stored once, next to the parent of its coin
        lift (P.count ([] :: [P.Filter DBRawTx])) `dbShouldBeE` 2
    -- The store took the transaction, so the network may have it: the
    -- wallet can no longer call it not sent, and the sync follows it
    it "marks it online when the store took it and does not list it, and stores its raw transaction" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        _ <- sendPending (sameStores (toStore emptyStore)) withoutAsking pendingHash
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]
        lift (hasRawTx (txHash (txSignDataTx signed))) `dbShouldBeE` True
    -- No failure: what the wallet keeps of the transaction, and what the
    -- user must know, is for the command to say
    it "says that the store does not list it, when the store took it and does not" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        (_, listing) <- sendPending (sameStores (toStore emptyStore)) withoutAsking pendingHash
        liftIO $ listing `shouldBe` NotListed "The transaction was handed to the network but the store has not seen it after 10 seconds"
    it "says that the store does not list it, with the failure of the store, when the store fails after it took it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        (_, listing) <- sendPending (sameStores (notAnswering (toStore emptyStore))) withoutAsking pendingHash
        liftIO $ listing `shouldBe` NotListed "The transaction was handed to the network, and the store then failed before it said whether it has seen it. The store is down"
    it "records nothing when the store did not take it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        lift $
          dbShouldFailWith "The store at https://api.haskoin.com/ refused the transaction: The fee is too low" $
            sendPending (btcStores (refusingToPublish "The store at https://api.haskoin.com/ refused the transaction: The fee is too low" (toStore emptyStore))) withoutAsking pendingHash
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, False, False))]
    it "records nothing when the transaction did not get to the store" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        lift $
          dbShouldFailWith "The store at https://api.haskoin.com/ could not be reached: the connection failed" $
            sendPending (btcStores (failingToPublish "The store at https://api.haskoin.com/ could not be reached: the connection failed" (toStore emptyStore))) withoutAsking pendingHash
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, False, False))]
    -- The request went, and the answer was lost: the store may have
    -- taken the transaction, so the wallet cannot call it not sent
    it "marks it online when the request went and no answer says that the store took it, and stores its raw transaction" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        _ <- sendPending (btcStores (maybePublishing "The store at https://api.haskoin.com/ could not be reached: it did not answer in time" (toStore emptyStore))) withoutAsking pendingHash
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]
        lift (hasRawTx (txHash (txSignDataTx signed))) `dbShouldBeE` True
    it "says that the store does not list it, with what hw got instead of an answer, when no answer says that the store took it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        (_, listing) <- sendPending (btcStores (maybePublishing "The store at https://api.haskoin.com/ could not be reached: it did not answer in time" (toStore emptyStore))) withoutAsking pendingHash
        liftIO $ listing `shouldBe` NotListed "The store at https://api.haskoin.com/ could not be reached: it did not answer in time. The transaction may have been handed to the network all the same"
    -- The answer alone was lost
    it "says that the store lists it, when no answer says that the store took it and the store lists it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        (_, listing) <- sendPending (btcStores (maybePublishing "The store at https://api.haskoin.com/ could not be reached: it did not answer in time" (toStore (storeKnowing signed)))) withoutAsking pendingHash
        liftIO $ listing `shouldBe` Listed
    -- The wait lasts seconds, and the transaction has left by then
    it "has saved that the transaction was sent before it waits for the store to list it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        (ending, leftPending) <- endingAtListing accId
        _ <- sendPending (btcStores (ending (toStore emptyStore))) withoutAsking pendingHash
        liftIO $ leftPending `shouldReturn` [Just (pendingHash, True, True, False)]
    it "sends nothing when the store is not healthy" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        published <- liftIO $ newIORef []
        lift $
          dbShouldFailWith "The store is down" $
            sendPending (btcStores (notingPublished published (unhealthy (toStore emptyStore)))) withoutAsking pendingHash
        liftIO $ readIORef published `shouldReturn` []
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, False, False))]
    -- The step before the sending gives what a failure after it adds
    it "adds to a failure of the sending itself what the step before the sending gave" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        lift $
          dbShouldFailWith "The store is down. The transaction stays" $
            sendPending (sameStores (unhealthy (toStore emptyStore))) (\_ _ _ -> return (<> ". The transaction stays")) pendingHash
    it "refuses a transaction that is not signed, with nothing added: the step before the sending was not reached" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        lift $
          dbShouldFailWith "The transaction is not signed" $
            sendPending (sameStores (toStore emptyStore)) (\_ _ _ -> return (<> ". The transaction stays")) pendingHash
    it "refuses a transaction that is not signed" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        lift $
          dbShouldFailWith "The transaction is not signed" $
            sendPending (sameStores (toStore emptyStore)) withoutAsking pendingHash
    it "refuses a transaction the wallet does not hold" $
      inDatabaseE $
        lift $
          dbShouldFailWith "The pending transaction does not exist" $
            sendPending (sameStores (toStore emptyStore)) withoutAsking (fakeTxHash 7)
    -- What broadcast shows the user, before it asks: signed, and not online yet
    it "gives the step before sending the transaction as it is held, on the network of its pool" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        seen <- liftIO $ newIORef []
        _ <- sendPending (btcStores (toStore (storeKnowing signed))) (noting seen) pendingHash
        liftIO $ readIORef seen `shouldReturn` [("btc", Just (pendingHash, True, False, False))]
    it "sends nothing and records nothing when the step before sending refuses" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        published <- liftIO $ newIORef []
        lift $
          dbShouldFailWith "The transaction was not sent" $
            sendPending (btcStores (notingPublished published (toStore (storeKnowing signed)))) refusing pendingHash
        liftIO $ readIORef published `shouldReturn` []
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, False, False))]
    it "gives up after the asks it is allowed" $ do
      asks <- newIORef 0
      let tx = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 8000)]
      listingWithin 1000 2000 (countingAsks asks (toStore emptyStore)) Taken tx
        `shouldReturn` NotListed "The transaction was handed to the network but the store has not seen it after 10 seconds"
      readIORef asks `shouldReturn` 3
    it "sees the transaction on the first ask" $ do
      asks <- newIORef 0
      let tsd = TxSignData (spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 8000)]) [] [] [] Nothing Nothing [] noLabel
      listingWithin 1000 2000 (countingAsks asks (toStore (storeKnowing tsd))) Taken (txSignDataTx tsd)
        `shouldReturn` Listed
      readIORef asks `shouldReturn` 1

sendingFileSpec :: Spec
sendingFileSpec =
  describe "Sending a signed transaction from a file" $ do
    let cfg = newConfig
    it "sends the signed version of a transaction the wallet holds, and marks it online" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        pendingHash <- importTo accId unsigned
        -- The file the offline signer returns
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        (sent, _) <- sendSigned cfg (btcStores (toStore (storeKnowing signed))) withoutAsking (AtActive Nothing) Nothing signed
        liftIO $ case sent of
          SentPending (On _ (Placed _ info)) -> pendingFlags info `shouldBe` Just ((pendingHash, True, True, False))
          SentOutside _ _ -> expectationFailure "A transaction of the wallet was sent as an outside one"
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]
        held <- valueOn btc <$> requirePendingTx pendingHash
        liftIO $ held.pendingTxData `shouldBe` signed
        lift (hasRawTx (txHash (txSignDataTx signed))) `dbShouldBeE` True
    -- The user may change the label while the file is away to be signed
    it "sends a file whose label differs from the one held, keeping the label held" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        pendingHash <- importTo accId signed {txSignDataLabel = "Rent of October"}
        (sent, _) <- sendSigned cfg (btcStores (toStore (storeKnowing signed))) withoutAsking (AtActive Nothing) Nothing signed {txSignDataLabel = "Rent"}
        liftIO $ case sent of
          SentPending (On _ (Placed _ info)) -> (pendingFlags info, txInfoLabel info) `shouldBe` (Just (pendingHash, True, True, False), "Rent of October")
          SentOutside _ _ -> expectationFailure "A transaction of the wallet was sent as an outside one"

    -- As a file of another wallet, which names no network: --network or
    -- the configuration file says it
    it "hands a transaction the wallet does not hold to the store of the network given for a file that names none" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        (sent, _) <- sendSigned cfg (btcStores (toStore (storeKnowing signed))) withoutAsking (AtActive Nothing) Nothing signed
        liftIO $ case sent of
          SentOutside net txid -> (net.name, txid) `shouldBe` ("btc", txHash (txSignDataTx signed))
          SentPending _ -> expectationFailure "A transaction the wallet does not hold was sent as pending"

    it "refuses a network other than the one it is pending on" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        _ <- importTo accId unsigned
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        lift $
          dbShouldFailWith "The transaction is pending on another network" $
            sendSigned cfg (sameStores (toStore emptyStore)) withoutAsking (AtActive Nothing) (Just (AnyNetwork bch)) signed
    -- The payment is built but never held, as a file prepared elsewhere
    -- would be. The sync that follows the sending retires it, which
    -- brings it into the history.
    it "hands a transaction the wallet does not hold to the store of the given network, and answers as for one it does not hold when the store lists it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        published <- liftIO $ newIORef []
        (sent, listing) <- sendSigned cfg (btcStores (notingPublished published (toStore (storeKnowing signed)))) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ listing `shouldBe` Listed
        liftIO $ case sent of
          SentOutside net txid -> (net.name, txid) `shouldBe` ("btc", txHash (txSignDataTx signed))
          SentPending _ -> expectationFailure "A transaction the wallet does not hold was sent as pending"
        liftIO $ readIORef published `shouldReturn` [txSignDataTx signed]
    -- The wait lasts seconds, and the transaction has left by then: a
    -- command that ends there must not leave its coin free
    it "has saved a transaction of the wallet that it does not hold as pending and sent before it waits for the store to list it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        (ending, leftPending) <- endingAtListing accId
        _ <- sendSigned cfg (btcStores (ending (toStore emptyStore))) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ leftPending `shouldReturn` [Just (nosigHash (txSignDataTx signed), True, True, False)]
    -- The other payment spends the coin of the file, which holds it
    -- first: the file cannot become pending beside it
    it "has saved that the pending payment whose coin the file spends is in conflict before it waits for the store to list the file" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        other <- importTo accId =<< payment cfg accId [] (otherAddr 1) 7000
        (ending, leftPending) <- endingAtListing accId
        _ <- sendSigned cfg (btcStores (ending (toStore emptyStore))) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ leftPending `shouldReturn` [Just (other, False, False, True)]
    -- The request went, and the answer was lost
    it "keeps as pending and sent a transaction of the wallet that it does not hold, when no answer says that the store took it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        (sent, listing) <- sendSigned cfg (btcStores (maybePublishing "The store at https://api.haskoin.com/ could not be reached: it did not answer in time" (toStore emptyStore))) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ listing `shouldBe` NotListed "The store at https://api.haskoin.com/ could not be reached: it did not answer in time. The transaction may have been handed to the network all the same"
        liftIO $ case sent of
          SentPending (On _ (Placed _ info)) -> pendingFlags info `shouldBe` Just ((nosigHash (txSignDataTx signed), True, True, False))
          SentOutside _ _ -> expectationFailure "A transaction of the wallet that the store may have taken was not kept"
    it "keeps nothing of a transaction the wallet does not hold when the transaction did not get to the store" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        lift $
          dbShouldFailWith "The store at https://api.haskoin.com/ could not be reached: the connection failed" $
            sendSigned cfg (btcStores (failingToPublish "The store at https://api.haskoin.com/ could not be reached: the connection failed" (toStore emptyStore))) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        pendingOf accId Nothing Nothing `dbShouldBeE` []
        lift (hasRawTx (txHash (txSignDataTx signed))) `dbShouldBeE` False
    -- The network may have the payment, and the wallet would have no
    -- trace of it: its coin free for a second payment
    it "keeps as pending and sent a transaction of the wallet that it does not hold, when the store took it and does not list it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        (sent, listing) <- sendSigned cfg (sameStores (toStore emptyStore)) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ listing `shouldBe` NotListed "The transaction was handed to the network but the store has not seen it after 10 seconds"
        liftIO $ case sent of
          SentPending (On _ (Placed _ info)) -> pendingFlags info `shouldBe` Just ((nosigHash (txSignDataTx signed), True, True, False))
          SentOutside _ _ -> expectationFailure "A transaction of the wallet that the store does not list was not kept"
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((nosigHash (txSignDataTx signed), True, True, False))]
        lift (hasRawTx (txHash (txSignDataTx signed))) `dbShouldBeE` True
    -- Another pending payment holds the coin: the file cannot become
    -- pending beside it. The transaction left all the same, so the
    -- sending answers, and does not fail on what importtx would refuse.
    -- The network may have the transaction of the file, which spends
    -- the coin of that payment: the payment is in conflict from then on.
    it "keeps nothing of such a transaction that cannot become pending, marks the pending payment whose coin it spends as in conflict, and still says that the store does not list it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        other <- importTo accId =<< payment cfg accId [] (otherAddr 1) 7000
        (sent, listing) <- sendSigned cfg (sameStores (toStore emptyStore)) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ listing `shouldBe` NotListed "The transaction was handed to the network but the store has not seen it after 10 seconds"
        liftIO $ sent `shouldBe` SentOutside (AnyNetwork btc) (txHash (txSignDataTx signed))
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((other, False, False, True))]
    -- The file spends the coin of 20000, and names as replaced a pending
    -- payment that spends the coin of 10000 whole: 9808 and 192 of fee,
    -- with no change. importtx refuses such a file. The store took the
    -- transaction all the same, so the wallet keeps it, without the claim.
    it "keeps such a transaction without the payment it wrongly says it replaces, and leaves that payment as it was" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccountTwice cfg accId
        unsigned <- payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
        other <- payment cfg accId [OutPoint (txHash secondFunding) 0] (otherAddr 1) 9808
        otherHash <- importTo accId other
        (signed, _) <- orFail $ signWalletTx btc unsigned {txSignDataReplaces = [txHash (txSignDataTx other)]} [(Bip44, testAccountKey)]
        let pendingHash = nosigHash (txSignDataTx signed)
        (sent, _) <- sendSigned cfg (sameStores (toStore emptyStore)) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ case sent of
          SentPending (On _ (Placed _ info)) -> pendingFlags info `shouldBe` Just (pendingHash, True, True, False)
          SentOutside _ _ -> expectationFailure "A transaction of the wallet that the store does not list was not kept"
        ((.pendingTxData.txSignDataReplaces) . valueOn btc <$> requirePendingTx pendingHash) `dbShouldBeE` []
        (pendingFlags <$> (requirePendingTx otherHash >>= pendingSummary . valueOn btc))
          `dbShouldBeE` Just (otherHash, False, False, False)
    -- The pending payment spends the coin of 20000 and was sent. The file
    -- spends that coin whole, 19000 to another wallet, and names the
    -- payment as replaced: a replacement made on another computer. Left
    -- pending, the payment would be sent again by the sync.
    it "retires the pending payment that such a transaction replaces, as a sending by its hash does" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (paidHash, paid) <- signedPending cfg accId
        lift (setPendingTxOnline paidHash) `dbShouldBeE` 1
        (signed, _) <- orFail $ signWalletTx btc replacementOfFunding {txSignDataReplaces = [txHash (txSignDataTx paid)]} [(Bip44, testAccountKey)]
        _ <- sendSigned cfg (sameStores (toStore emptyStore)) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) signed
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just (nosigHash (txSignDataTx signed), True, True, False)]
    -- The payment is never held, as a file prepared elsewhere: its nosigHash
    -- is that of its transaction
    it "gives the step before sending a transaction the wallet does not hold, on the network of its file" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        seen <- liftIO $ newIORef []
        _ <- sendSigned cfg (btcStores (toStore (storeKnowing signed))) (noting seen) (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ readIORef seen `shouldReturn` [("btc", Just (nosigHash (txSignDataTx signed), True, False, False))]
    it "sends nothing when the step before sending refuses a transaction the wallet does not hold" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        published <- liftIO $ newIORef []
        lift $
          dbShouldFailWith "The transaction was not sent" $
            sendSigned cfg (btcStores (notingPublished published (toStore (storeKnowing signed)))) refusing (AtActive Nothing) (Just (AnyNetwork btc)) signed
        liftIO $ readIORef published `shouldReturn` []
    it "refuses a transaction the wallet does not hold whose signatures do not check out" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        (signed, _) <- orFail $ signWalletTx btc unsigned [(Bip44, testAccountKey)]
        let broken = signed {txSignDataTx = withBrokenSignature (txSignDataTx signed)}
        lift $
          dbShouldFailWith "Invalid signature for input 0 (1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj)" $
            sendSigned cfg (sameStores (toStore emptyStore)) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) broken
    it "refuses an unsigned file" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        lift $
          dbShouldFailWith "The transaction is not signed" $
            sendSigned cfg (sameStores (toStore emptyStore)) withoutAsking (AtActive Nothing) (Just (AnyNetwork btc)) unsigned

deletingSpec :: Spec
deletingSpec =
  describe "Deleting a pending transaction" $ do
    let cfg = newConfig
    it "abandons a sent transaction the store does not know, freeing its coin" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        -- As if sent: online, with its raw transaction stored next to the
        -- parent of its coin
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        lift $ insertRawTx (txSignDataTx signed)
        lift (P.count ([] :: [P.Filter DBRawTx])) `dbShouldBeE` 2
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [True]
        deleteTx (sameStores (toStore emptyStore)) pendingHash `dbShouldBeE` (1, 1)
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [False]
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing) `dbShouldBeE` []
        -- Its raw transaction went with it; the parent of the coin stays
        lift (P.count ([] :: [P.Filter DBRawTx])) `dbShouldBeE` 1
    it "abandons a sent transaction the network dropped" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        -- As if sent, then replaced in the mempool by another transaction
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        lift $ insertRawTx (txSignDataTx signed)
        deleteTx (btcStores (toStore (storeThatDropped signed))) pendingHash `dbShouldBeE` (1, 1)
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [False]
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing) `dbShouldBeE` []
        lift (hasRawTx (txHash (txSignDataTx signed))) `dbShouldBeE` False
    it "keeps a sent transaction when the store cannot be asked" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        lift $ insertRawTx (txSignDataTx signed)
        lift $
          dbShouldFailWith "The store is down" $
            deleteTx (sameStores (notAnswering (toStore emptyStore))) pendingHash
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [True]
        lift (hasRawTx (txHash (txSignDataTx signed))) `dbShouldBeE` True
    it "deletes a transaction that was never sent without asking the store" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        deleteTx (sameStores (notAnswering (unhealthy (toStore emptyStore)))) pendingHash `dbShouldBeE` (1, 1)
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing) `dbShouldBeE` []
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [False]
    it "keeps a sent transaction the store still lists" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        lift $
          dbShouldFailWith "The transaction is in the network's mempool or in the chain: sync retires it once it is listed" $
            deleteTx (btcStores (toStore (storeKnowing signed))) pendingHash
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just ((pendingHash, True, True, False))]
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [True]
    -- The coin of 20000 it spends, and its change address
    it "deletes a signed transaction named by its txid" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (_, signed) <- signedPending cfg accId
        deleteTx (sameStores (toStore emptyStore)) (txHash signed.txSignDataTx) `dbShouldBeE` (1, 1)
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing) `dbShouldBeE` []
    it "frees the change address for the next transaction" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        -- The change went to /1/0
        (dBAddressIndex <$> changeOf cfg accId) `dbShouldBeE` 1
        deleteTx (sameStores (toStore emptyStore)) pendingHash `dbShouldBeE` (1, 1)
        (dBAddressIndex <$> changeOf cfg accId) `dbShouldBeE` 0
    it "retiring a sent transaction, as the sync does, frees its coin but keeps its change address" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        held <- valueOn btc <$> requirePendingTx pendingHash
        lift $ retirePendingTx held (txHash (txSignDataTx held.pendingTxData))
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing) `dbShouldBeE` []
        (map transactionLocked <$> coinsOfAccount accId) `dbShouldBeE` [False]
        -- The sync that retires it also records the change paid to /1/0,
        -- and an address paid on the chain is never used again
        lift $ updateAddressBalances accId [Store.Balance (internalAddr 0) (Satoshi 11774) (Satoshi 0) 1 1 (Satoshi 11774)]
        (dBAddressIndex <$> changeOf cfg accId) `dbShouldBeE` 1
    -- A miner may re-encode the signatures: the network has it as 9
    it "retiring a labelled transaction gives its label to the id the network has it under" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        _ <- labelTransaction pendingHash "Rent"
        held <- valueOn btc <$> requirePendingTx pendingHash
        lift $ retirePendingTx held (fakeTxHash 9)
        labelOf accId (fakeTxHash 9) `dbShouldBeE` "Rent"

    it "retiring a transaction without a label labels nothing" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        held <- valueOn btc <$> requirePendingTx pendingHash
        lift $ retirePendingTx held (txHash signed.txSignDataTx)
        lift (tableRows "d_b_tx_label") `dbShouldBeE` []

    it "counts and frees the coin of another portfolio it held" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        otherId <- otherAccount cfg
        sweepHash <- importTo otherId sweepOfFunding
        deleteTx (sameStores (toStore emptyStore)) sweepHash `dbShouldBeE` (1, 0)
        lockedCoins accId `dbShouldBeE` [(externalAddr 0, False)]
    it "refuses a transaction the wallet does not hold" $
      inDatabaseE $
        lift $
          dbShouldFailWith "The pending transaction does not exist" $
            deleteTx (sameStores (toStore emptyStore)) (fakeTxHash 7)

conflictsSpec :: Spec
conflictsSpec =
  describe "The conflicts of a transaction, from what the store reports of the coins it spends" $ do
    -- The coin of 'funding', as the store reports its transaction, and a
    -- payment from it
    let parent = incomingTx (txHash funding) (Store.BlockRef 800000 1) (externalAddr 0) 20000
        coin = OutPoint (txHash funding) 0
        spend = spendingTx [(txHash funding, 0)] [(otherAddr 0, 19000)]
    it "are none while the coins it spends are unspent" $
      conflictedInputs [parent] Set.empty spend `shouldBe` []
    it "are the coins another transaction spends" $
      conflictedInputs [withSpender 0 (fakeTxHash 8, 0) parent] Set.empty spend `shouldBe` [coin]
    it "leave out a coin the transaction itself spends, once the network has it" $
      conflictedInputs [withSpender 0 (txHash spend, 0) parent] Set.empty spend `shouldBe` []
    it "are the coins of a transaction the store dropped" $
      conflictedInputs [replaced parent] Set.empty spend `shouldBe` [coin]
    -- A replacement spends the coins of the transaction it replaces
    it "leave out a coin spent by a transaction it replaces" $
      conflictedInputs [withSpender 0 (fakeTxHash 8, 0) parent] (Set.singleton (fakeTxHash 8)) spend `shouldBe` []
    it "leave out the coins of a transaction the store has not seen, which proves nothing yet" $
      conflictedInputs [] Set.empty spend `shouldBe` []
    it "name the other transactions that spend its coins, each once" $ do
      let twoCoins = spendingTx [(txHash funding, 0), (txHash funding, 1)] [(otherAddr 0, 19000)]
          bothSpent =
            withSpender 1 (fakeTxHash 8, 1) $
              withSpender 0 (fakeTxHash 8, 0) $
                payoutTx (txHash funding) (Store.BlockRef 800000 1) [(externalAddr 0, 20000), (externalAddr 1, 10000)]
      rivalSpenders [bothSpent] twoCoins `shouldBe` [fakeTxHash 8]
    it "name no rival while the coins are unspent, or spent by the transaction itself" $ do
      rivalSpenders [parent] spend `shouldBe` []
      rivalSpenders [withSpender 0 (txHash spend, 0) parent] spend `shouldBe` []
    it "are the coins past the outputs of their transaction" $
      conflictedInputs [parent] Set.empty (spendingTx [(txHash funding, 1)] [(otherAddr 0, 19000)])
        `shouldBe` [OutPoint (txHash funding) 1]

{- A payment that the store stopped listing -}

-- A node drops a payment that no block holds yet when its mempool is
-- full, when the payment is too old, or when it stops without saving its
-- mempool. The store then stops listing the payment. Other nodes may still
-- hold it, so the wallet keeps it as a payment that was sent, and its
-- coins with it.
droppedSpec :: Spec
droppedSpec =
  describe "A payment of the pool that the store stopped listing" $ do
    let cfg = newConfig
        -- 'funding' as the store reports it, in block 800000: somebody
        -- else paid 20000 to the first receiving address
        listed = storeTx (txHash funding) (Store.BlockRef 800000 1) [inputFrom (fakeTxHash 1, 0) (otherAddr 0) 21000] [outputTo (externalAddr 0) 20000] 1000
        spend = spendingTx [(txHash funding, 0)] [(otherAddr 0, 19000)]
        -- The payment of 'signedPending', sent, as the sync that saw it
        -- on the network left it: no block holds it, the history has its
        -- summary with the transaction itself, and it is no longer
        -- pending. The store first saw it at 'seenTime'.
        seenByASync accId = do
          (pendingHash, signed) <- signedPending cfg accId
          lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
          pool <- poolOf accId
          info <- checkedForPool pool signed
          let tx = signed.txSignDataTx
          _ <- lift $ repsertSummary pool (txHash tx) (Store.MemRef 1700000000) seenTime (txInfoSummary info) (Just tx)
          held <- valueOn btc <$> requirePendingTx pendingHash
          lift $ retirePendingTx held (txHash tx)
          return tx
        -- Make the payment pending again, as the sync that no longer
        -- finds it does, with the transaction its coin comes from
        again accId tx = do
          pool <- poolOf accId
          dropped <- liftMaybe "The history keeps no transaction of the payment" =<< droppedPayment pool (txHash tx)
          pendingAgain pool dropped [funding]

    it "spends from the transactions the store reports, when nothing else spends its coins" $
      droppedParents [listed] [] spend `shouldBe` Just [funding]

    -- Transaction 8 replaced it: no node takes it again
    it "has no transaction to spend from when another transaction spends one of its coins" $
      droppedParents [withSpender 0 (fakeTxHash 8, 0) listed] [] spend `shouldBe` Nothing

    -- Nothing says what its coin is worth, nor whether the coin exists
    it "has no transaction to spend from when a coin comes from a transaction neither listed nor held" $
      droppedParents [] [] spend `shouldBe` Nothing

    -- It spends the change of another payment the wallet sent, which the
    -- store stopped listing too
    it "spends from a payment the wallet holds as sent, when the store does not list that one" $
      droppedParents [] [funding] spend `shouldBe` Just [funding]

    -- The wallet sent another payment of the same coin in its place, as
    -- bumpfee does, and the store lists neither yet
    it "has no transaction to spend from when a payment the wallet holds as sent spends one of its coins" $
      droppedParents [listed] [spendingTx [(txHash funding, 0)] [(otherAddr 0, 18000)]] spend `shouldBe` Nothing

    it "is pending again as a signed transaction that was sent" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        tx <- seenByASync accId
        again accId tx `dbShouldBeE` True
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing) `dbShouldBeE` [Just (nosigHash tx, True, True, False)]

    it "holds its coin once it is pending again" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        tx <- seenByASync accId
        lockedCoins accId `dbShouldBeE` [(externalAddr 0, False)]
        _ <- again accId tx
        lockedCoins accId `dbShouldBeE` [(externalAddr 0, True)]

    -- pendingtxs lists it where the user knows it, not at the time of
    -- the sync that made it pending again
    it "keeps the time the store first saw it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        tx <- seenByASync accId
        _ <- again accId tx
        (map createdOf <$> pendingOf accId Nothing Nothing) `dbShouldBeE` [Just seenTime]

    it "takes its label back from the history" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        tx <- seenByASync accId
        _ <- labelTransaction (txHash tx) "Rent"
        _ <- again accId tx
        (map txInfoLabel <$> pendingOf accId Nothing Nothing) `dbShouldBeE` ["Rent"]
        labelOf accId (txHash tx) `dbShouldBeE` ""

    -- The tags of a pending transaction are kept under its nosigHash
    it "takes its tags back from the history" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        tx <- seenByASync accId
        pool <- poolOf accId
        lift $ tagTx pool (txHash tx) [rentTag]
        _ <- again accId tx
        (map shownTag <$> lift (txTags pool (nosigHash tx))) `dbShouldBeE` [rentTag]
        lift (txTags pool (txHash tx)) `dbShouldBeE` []

    -- txs lists no payment that is pending: it would read as dropped
    -- while the wallet still sends it
    it "is no longer in the history" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        tx <- seenByASync accId
        pool <- poolOf accId
        _ <- again accId tx
        (length <$> txsAfter pool Nothing Nothing) `dbShouldBeE` 0

    -- The user made kyc lock its coins after the payment was sent. No
    -- lock stops a payment that the network had.
    it "is sent by broadcast when a tag has locked the coin it spends since" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        tx <- seenByASync accId
        kycLocksFunding accId
        _ <- again accId tx
        (On _ (Placed _ sent), _) <- sendPending (sameStores (toStore emptyStore)) withoutAsking (txHash tx)
        liftIO $ pendingFlags sent `shouldBe` Just (nosigHash tx, True, True, False)

    -- The store reported a transaction with a signature that does not
    -- verify: pendingtxs would fail on such a row
    it "stays in the history when its signatures are not valid" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        tx <- seenByASync accId
        pool <- poolOf accId
        dropped <- liftMaybe "The history keeps no transaction of the payment" =<< droppedPayment pool (txHash tx)
        pendingAgain pool dropped {droppedTx = withBrokenSignature tx} [funding] `dbShouldBeE` False
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing) `dbShouldBeE` []
        (length <$> txsAfter pool Nothing Nothing) `dbShouldBeE` 1

{- The fingerprint a signed transaction names -}

-- A wallet has the fingerprint of its seed from the seed, or from a file
-- of the wallet. A signed transaction names the seed that signed it,
-- which the wallet cannot check against its keys.
fingerprintSpec :: Spec
fingerprintSpec =
  describe "The seed a signed transaction names" $ do
    let cfg = newConfig
        -- The payment of these tests, signed, its file naming the seed
        signedNaming fingerprint accId = do
          unsigned <- unsignedPayment cfg accId
          fst <$> orFail (signWalletTx btc unsigned {txSignDataFingerprint = Just fingerprint} [(Bip44, testAccountKey)])
    it "does not change the fingerprint of the wallet, which its seed gave" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- importTo accId =<< signedNaming testFingerprint2 accId
        (fmap (dBWalletFingerprint . snd) <$> lift (walletAt 0)) `dbShouldBeE` Just "bc560f95"

    -- A counterparty names the seed 4435aa1c in a file the user signed,
    -- and hands it over first: the next genuine file, of another payment,
    -- is not refused for it
    it "does not stand in the way of the next signed transaction, which names another seed" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccountTwice cfg accId
        let signedBy :: Fingerprint -> TxSignData 'Btc -> ExceptT Failure (DB IO) (TxSignData 'Btc)
            signedBy fingerprint unsigned = fst <$> orFail (signWalletTx btc unsigned {txSignDataFingerprint = Just fingerprint} [(Bip44, testAccountKey)])
        first <- importTo accId =<< signedBy testFingerprint2 =<< payment cfg accId [OutPoint (txHash funding) 0] (otherAddr 0) 8000
        second <- importTo accId =<< signedBy testFingerprint =<< payment cfg accId [] (otherAddr 1) 7000
        ((pendingFlags <$>) <$> pendingOf accId Nothing Nothing)
          `dbShouldBeE` [Just (second, True, False, False), Just (first, True, False, False)]

    it "stays in the signing data held, as the signer wrote it" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        pendingHash <- importTo accId =<< signedNaming testFingerprint accId
        ((.pendingTxData.txSignDataFingerprint) . valueOn btc <$> requirePendingTx pendingHash) `dbShouldBeE` Just testFingerprint

{- The pool of a transaction -}

-- | A transaction between two addresses outside the wallet, as a sweep of
-- keys kept elsewhere to another wallet is: it involves no portfolio
outsideTx :: TxSignData 'Btc
outsideTx = TxSignData (spendingTx [(txHash parent, 0)] [(otherAddr 0, 9000)]) [parent] [] [] Nothing Nothing [] noLabel
  where
    parent = spendingTx [(fakeTxHash 9, 0)] [(otherAddr 1, 10000)]

-- | The signing data without the paths of the addresses of any portfolio,
-- as a file of other software names them: the wallet finds them itself
withoutPaths :: TxSignData 'Btc -> TxSignData 'Btc
withoutPaths tsd = tsd {txSignDataInputPaths = [], txSignDataOutputPaths = []}

-- | A transaction from outside the wallet that pays 9000 to the first
-- receiving address of the test wallet. It names no path.
incoming :: TxSignData 'Btc
incoming = TxSignData (spendingTx [(txHash parent, 0)] [(externalAddr 0, 9000)]) [parent] [] [] Nothing Nothing [] noLabel
  where
    parent = spendingTx [(fakeTxHash 9, 0)] [(otherAddr 1, 10000)]

-- | A transaction from outside the wallet that pays 9000 to the first
-- receiving address of portfolio 1 of the test wallet. It names no path.
incomingToPortfolio1 :: TxSignData 'Btc
incomingToPortfolio1 = TxSignData (spendingTx [(txHash parent, 0)] [(account1Addr, 9000)]) [parent] [] [] Nothing Nothing [] noLabel
  where
    parent = spendingTx [(fakeTxHash 9, 0)] [(otherAddr 1, 10000)]

-- | A transfer between two portfolios of the test wallet: portfolio 0,
-- funded as by 'fundAccount', pays 8000 to the first receiving address of
-- portfolio 1, which the wallet has generated. The transfer is unsigned,
-- with the paths of portfolio 0 that a file of portfolio 0 names. Gives
-- the pool of portfolio 0 on Bitcoin, which pays, portfolio 1, and the
-- transfer.
transferToPortfolio1 :: Config -> ExceptT Failure (DB IO) (Pool 'Btc, Portfolio, TxSignData 'Btc)
transferToPortfolio1 cfg = do
  (accId, _) <- testNewAcc
  second <- nextPortfolioOf testMnemonic
  (secondId, _) <- accountOf second btc Bip44
  _ <- genExtAddress cfg secondId ""
  fundAccount cfg accId
  transfer <- payment cfg accId [] account1Addr 8000
  payer <- poolOf accId
  return (payer, second, transfer)

-- | The transaction paying 15000 to the first receiving address of the
-- second test wallet: the coin of the other portfolio of these tests
otherFunding :: Tx 'Btc
otherFunding = spendingTx [(fakeTxHash 3, 0)] [(externalAddr2, 15000)]

-- | A transaction two portfolios pay together: it spends the coin of
-- 'funding', of the test wallet, and that of 'otherFunding', of the second
-- test wallet, 35000 in all, and pays 34000 to an outside address. It
-- names no path.
jointSpend :: TxSignData 'Btc
jointSpend =
  TxSignData
    (spendingTx [(txHash funding, 0), (txHash otherFunding, 0)] [(otherAddr 0, 34000)])
    [funding, otherFunding]
    []
    []
    Nothing
    Nothing
    []
    noLabel

-- | A transaction from outside the wallet that pays two portfolios: 5000
-- to the first receiving address of the test wallet and 4000 to that of
-- the second test wallet. It names no path.
jointPayout :: TxSignData 'Btc
jointPayout =
  TxSignData (spendingTx [(txHash parent, 0)] [(externalAddr 0, 5000), (externalAddr2, 4000)]) [parent] [] [] Nothing Nothing [] noLabel
  where
    parent = spendingTx [(fakeTxHash 9, 0)] [(otherAddr 1, 10000)]

-- | A payment of the bip44 account of portfolio 0 of the test wallet on a
-- test network: 30000 at its first receiving address, of which 29000 go
-- to an outside address. It names the path of its input, and no network.
testnetSpend :: TxSignData 'BtcTest
testnetSpend =
  TxSignData (spendingTx [(txHash parent, 0)] [(keyHashOn (otherAddr 0), 29000)]) [parent] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel
  where
    parent = spendingTx [(fakeTxHash 4, 0)] [(testnetExternalAddr, 30000)]

-- The payment is from portfolio 0 of the test wallet, wallet0, on
-- Bitcoin, the active portfolio as the first one created. The other
-- portfolio is portfolio 0 of the second test wallet, wallet1. poolFound
-- takes the network of the file or of --network, then the default
-- network of the configuration, which shows every network.
poolOfTxSpec :: Spec
poolOfTxSpec =
  describe "The pool of a transaction to sign, show or import" $ do
    let cfg = newConfig
        found :: (Functor f) => f (On PoolOfTx) -> f (Maybe (On Pool))
        found = fmap (\(On net chosen) -> On net <$> txPool chosen)
        -- The pool as the commands look for it, with the active portfolio
        -- of the database
        poolFound netM fallback tsd = do
          work <- workplace Nothing
          transactionPool (showingEveryNetwork cfg {configDefaultNetwork = fallback}) work PayerOrPayee netM tsd
    it "is the pool that holds it pending" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- testNewAcc2
        unsigned <- unsignedPayment cfg accId
        _ <- importTo accId unsigned
        pool <- poolOf accId
        found (poolFound Nothing (AnyNetwork btc) unsigned) `dbShouldBeE` Just (On btc pool)

    it "is the pool that holds it pending, though another portfolio is active" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        other <- portfolioOf testMnemonic2
        unsigned <- unsignedPayment cfg accId
        _ <- importTo accId unsigned
        lift $ setActivePortfolio other.portfolioId
        pool <- poolOf accId
        found (poolFound Nothing (AnyNetwork btc) unsigned) `dbShouldBeE` Just (On btc pool)

    it "refuses a file of another network than the one it is pending on" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        _ <- importTo accId unsigned
        lift $
          dbShouldFailWith "The transaction is pending on another network" $
            found $
              poolFound (Just (AnyNetwork bch)) (AnyNetwork btc) unsigned

    it "is the pool whose keys derive the addresses it spends, when it is not pending" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- testNewAcc2
        unsigned <- unsignedPayment cfg accId
        pool <- poolOf accId
        found (poolFound Nothing (AnyNetwork btc) unsigned) `dbShouldBeE` Just (On btc pool)

    -- As a file signed and finalized by other software, which names no key
    -- of its signed inputs, or a file another wallet prepared, which may
    -- name no key of an output
    it "is the pool whose addresses it spends when it names no path of its inputs, and fills the paths in from the wallet" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- testNewAcc2
        unsigned <- unsignedPayment cfg accId
        pool <- poolOf accId
        PoolOfTx {txPool = chosen, txPoolData = completed} <- valueOn btc <$> poolFound Nothing (AnyNetwork btc) (withoutPaths unsigned)
        liftIO $ do
          chosen `shouldBe` Just pool
          txSignDataInputPaths completed `shouldBe` [legacyPath (Deriv :/ idx 0 :/ idx 0)]
          txSignDataOutputPaths completed `shouldBe` [legacyPath (Deriv :/ idx 1 :/ idx 0)]

    -- Portfolio 0 of the test wallet pays 8000 to the first receiving
    -- address of its portfolio 1, which the wallet has generated
    it "is the pool of the portfolio that pays, when the transaction moves funds between two portfolios" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        second <- nextPortfolioOf testMnemonic
        (secondId, _) <- accountOf second btc Bip44
        _ <- genExtAddress cfg secondId ""
        fundAccount cfg accId
        transfer <- payment cfg accId [] account1Addr 8000
        pool <- poolOf accId
        found (poolFound Nothing (AnyNetwork btc) (withoutPaths transfer)) `dbShouldBeE` Just (On btc pool)

    it "is the pool of the portfolio that pays a transfer, though the file names its paths" $
      inDatabaseE $ do
        (payer, _, transfer) <- transferToPortfolio1 cfg
        found (poolFound Nothing (AnyNetwork btc) transfer) `dbShouldBeE` Just (On btc payer)

    -- The portfolio that pays locks the coins and signs, so the active
    -- portfolio does not take a transfer from it
    it "is the pool of the portfolio that pays a transfer, though the portfolio it pays is the active one" $
      inDatabaseE $ do
        (payer, second, transfer) <- transferToPortfolio1 cfg
        lift $ setActivePortfolio second.portfolioId
        found (poolFound Nothing (AnyNetwork btc) transfer) `dbShouldBeE` Just (On btc payer)

    -- Portfolio 1 of wallet0 is paid; portfolio 0 is the active one
    it "is the pool of the portfolio it pays, though another portfolio is active" $
      inDatabaseE $ do
        _ <- testPortfolio
        second <- nextPortfolioOf testMnemonic
        (secondId, _) <- accountOf second btc Bip44
        _ <- genExtAddress cfg secondId ""
        found (poolFound Nothing (AnyNetwork btc) incomingToPortfolio1) `dbShouldBeE` Just (On btc (portfolioPool second btc))

    it "is the pool of the portfolio it pays, when no portfolio of the wallet pays" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- testNewAcc2
        fundAccount cfg accId
        pool <- poolOf accId
        found (poolFound Nothing (AnyNetwork btc) incoming) `dbShouldBeE` Just (On btc pool)

    -- Portfolio 0 of wallet0 is the active one
    it "is the pool of the active portfolio, among several that pay" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        _ <- otherAccount cfg
        pool <- poolOf accId
        found (poolFound Nothing (AnyNetwork btc) jointSpend) `dbShouldBeE` Just (On btc pool)

    it "is the pool of the active portfolio among several that pay, after a switch to the other one" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        otherId <- otherAccount cfg
        other <- portfolioOf testMnemonic2
        lift $ setActivePortfolio other.portfolioId
        otherPool <- poolOf otherId
        found (poolFound Nothing (AnyNetwork btc) jointSpend) `dbShouldBeE` Just (On btc otherPool)

    -- Portfolio 1 of wallet0, which pays nothing, is made the active one
    it "is refused when several portfolios pay and the active one is none of them, naming them and saying to switch" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        _ <- otherAccount cfg
        third <- nextPortfolioOf testMnemonic
        lift $ setActivePortfolio third.portfolioId
        lift $
          dbShouldFailWith "The transaction spends from several portfolios, portfolio0 of wallet0 on btc and portfolio0 of wallet1 on btc: switch to the one to use first" $
            found $
              poolFound Nothing (AnyNetwork btc) jointSpend

    it "is the pool of the active portfolio when no portfolio pays and it pays several" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        _ <- otherAccount cfg
        pool <- poolOf accId
        found (poolFound Nothing (AnyNetwork btc) jointPayout) `dbShouldBeE` Just (On btc pool)

    it "is refused when no portfolio pays, it pays several and the active one is none of them, naming them and saying to switch" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        fundAccount cfg accId
        _ <- otherAccount cfg
        third <- nextPortfolioOf testMnemonic
        lift $ setActivePortfolio third.portfolioId
        lift $
          dbShouldFailWith "The transaction pays several portfolios, portfolio0 of wallet0 on btc and portfolio0 of wallet1 on btc: switch to the one to use first" $
            found $
              poolFound Nothing (AnyNetwork btc) jointPayout

    it "refuses a network other than that of the account it involves" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        unsigned <- unsignedPayment cfg accId
        lift $
          dbShouldFailWith "The transaction involves an account of another network" $
            found $
              poolFound (Just (AnyNetwork bch)) (AnyNetwork btc) unsigned

    -- A whole portfolio has accounts on Bitcoin and on Bitcoin Cash: on
    -- either network, and without one
    it "is none when it involves no portfolio" $
      inDatabaseE $ do
        _ <- testPortfolio
        found (poolFound (Just (AnyNetwork bch)) (AnyNetwork btc) outsideTx) `dbShouldBeE` Nothing
        found (poolFound Nothing (AnyNetwork btc) outsideTx) `dbShouldBeE` Nothing

    it "leaves the signing data of a transaction that involves no portfolio as it is" $
      inDatabaseE $ do
        _ <- testPortfolio
        (txPoolData . valueOn btc <$> poolFound Nothing (AnyNetwork btc) outsideTx) `dbShouldBeE` outsideTx

    it "is none in a database without a wallet" $
      inDatabaseE $
        found (poolFound (Just (AnyNetwork btcTestnet3)) (AnyNetwork btc) outsideTx) `dbShouldBeE` Nothing

    -- Every test network has the coin type 1: the key that derives the
    -- address the transaction spends is that of the portfolio on each
    it "is on the default network when the file names none and the test networks share its keys" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        found (poolFound Nothing (AnyNetwork btcTest4) testnetSpend) `dbShouldBeE` Just (On btcTest4 (portfolioPool portfolio btcTest4))

    it "is on the network of the file, or of --network, whatever the default network" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        found (poolFound (Just (AnyNetwork btcRegTest)) (AnyNetwork btcTest4) testnetSpend) `dbShouldBeE` Just (On btcRegTest (portfolioPool portfolio btcRegTest))

    it "is refused when the file names no network, the test networks share its keys, and the default network is none of them" $
      inDatabaseE $ do
        _ <- testPortfolio
        lift $
          dbShouldFailWith "The transaction names no network, and the test networks share their keys: it could be on btctest, btctest4, btcreg, bchtest3, bchtest4 and bchreg. Set the network to read it on with setconfig --network" $
            found $
              poolFound Nothing (AnyNetwork btc) testnetSpend

    -- hw shows btc, bch and btctest4. The five other test networks share
    -- the keys of the transaction, and are hidden: they are no candidates.
    -- The default network is btc.
    it "is on the one network hw shows among the test networks that share its keys, whatever the default network" $
      inDatabaseE $ do
        portfolio <- testPortfolio
        work <- workplace Nothing
        found (transactionPool (showingNetworks [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTest4] cfg) work PayerOrPayee Nothing testnetSpend)
          `dbShouldBeE` Just (On btcTest4 (portfolioPool portfolio btcTest4))

    -- The default configuration shows btc and bch. Read as a transaction
    -- outside the wallet, it would be signed or sent as somebody else's.
    it "is refused when the transaction involves hidden networks alone, naming them, with the command that shows one" $
      inDatabaseE $ do
        _ <- testPortfolio
        work <- workplace Nothing
        lift $
          dbShouldFailWith "The transaction is on btctest, btctest4, btcreg, bchtest3, bchtest4 and bchreg, which are hidden. To show one of them, such as btctest, run this command, with the address of its haskoin-store for URL, or offline to work on it without a server:\n  hw setconfig --host btctest=URL" $
            found $
              transactionPool cfg work PayerOrPayee Nothing testnetSpend

    it "is refused when the file, or --network, names a hidden network, with the command that shows it" $
      inDatabaseE $ do
        _ <- testPortfolio
        work <- workplace Nothing
        lift $
          dbShouldFailWith "The transaction is on btctest4, which is hidden. To show btctest4, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\n  hw setconfig --host btctest4=URL" $
            found $
              transactionPool cfg work PayerOrPayee (Just (AnyNetwork btcTest4)) testnetSpend

    -- A transaction between addresses of no portfolio stays outside the
    -- wallet, with the test networks hidden
    it "is no pool for a transaction that involves no portfolio, though hw hides networks" $
      inDatabaseE $ do
        _ <- testPortfolio
        work <- workplace Nothing
        found (transactionPool cfg work PayerOrPayee Nothing outsideTx) `dbShouldBeE` Nothing

-- The pending payment fecdc9bb spends the coin of 20000 of the funded
-- account, 14e52a55:0. The file spends that coin whole: 19000 to another
-- wallet.
rivalsSpec :: Spec
rivalsSpec =
  describe "The pending transactions that hold a coin of a transaction read from a file" $ do
    let cfg = newConfig
        ofFile = replacementOfFunding
        -- Another transaction that spends the coin whole: 18000 to
        -- another wallet
        thirdOfFunding = replacementOfFunding {txSignDataTx = spendingTx [(txHash funding, 0)] [(otherAddr 4, 18000)]}
        rivalsOf accId tsd = do
          pool <- poolOf accId
          info <- fillRivals btc (Just pool) tsd =<< txInfoOf pool tsd
          return [(rivalCoin r, rivalCoinInWallet r, shortHashText (rivalTx r), rivalPortfolio r, rivalHold r, rivalSent r) | r <- txInfoRivals info]
    it "are the pending payment that spends the coin, by the hash pendingtxs shows" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- signedPending cfg accId
        rivalsOf accId ofFile
          `dbShouldBeE` [(OutPoint (txHash funding) 0, True, "fecdc9bb", Nothing, SpendsCoin, False)]
    it "say that the pending payment was sent" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        _ <- lift $ setPendingTxOnline pendingHash
        rivalsOf accId ofFile
          `dbShouldBeE` [(OutPoint (txHash funding) 0, True, "fecdc9bb", Nothing, SpendsCoin, True)]
    it "leave out the pending transaction that the file is of" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (_, signed) <- signedPending cfg accId
        rivalsOf accId signed `dbShouldBeE` []
    -- It can no longer be sent, so the file takes nothing from it
    it "leave out a pending transaction in conflict" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, _) <- signedPending cfg accId
        held <- valueOn btc <$> requirePendingTx pendingHash
        lift $ setPendingTxConflicted held True
        rivalsOf accId ofFile `dbShouldBeE` []
    -- The view says so on its line "Replaces"
    it "leave out a pending transaction that the file names as replaced" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (_, signed) <- signedPending cfg accId
        rivalsOf accId ofFile {txSignDataReplaces = [txHash (txSignDataTx signed)]} `dbShouldBeE` []
    -- The payment fecdc9bb was sent, and bumpfee left its replacement
    -- pending: the replacement is sent after the payment, in its place
    it "leave out a pending transaction that names the transaction of the file as the one it replaces" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        _ <- importTo accId ofFile {txSignDataReplaces = [txHash (txSignDataTx signed)]}
        rivalsOf accId signed `dbShouldBeE` []
    -- The payment fecdc9bb was sent, and its replacement 56d55883 is
    -- pending: both spend the coin of the file, a third transaction
    it "are every pending transaction that spends the coin: a payment that was sent, then its pending replacement" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        (pendingHash, signed) <- signedPending cfg accId
        lift (setPendingTxOnline pendingHash) `dbShouldBeE` 1
        _ <- importTo accId ofFile {txSignDataReplaces = [txHash (txSignDataTx signed)]}
        rivalsOf accId thirdOfFunding
          `dbShouldBeE` [ (OutPoint (txHash funding) 0, True, "fecdc9bb", Nothing, SpendsCoin, True),
                          (OutPoint (txHash funding) 0, True, "56d55883", Nothing, SpendsCoin, False)
                        ]
    -- The sweep is of the second wallet, and the payment of portfolio0 of
    -- the first, which pendingtxs of the second does not list
    it "name the portfolio of a pending transaction of another portfolio than the one of the file" $
      inDatabaseE $ do
        (accId, _) <- testNewAcc
        _ <- signedPending cfg accId
        otherId <- otherAccount cfg
        rivalsOf otherId sweepOfFunding
          `dbShouldBeE` [(OutPoint (txHash funding) 0, True, "fecdc9bb", Just (PortfolioRef 0 0), SpendsCoin, False)]

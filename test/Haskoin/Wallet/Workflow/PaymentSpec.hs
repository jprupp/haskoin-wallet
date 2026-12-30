{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A payment as the user prepares it with preparetx, after a sync: the
-- fee rates recent blocks paid, the coins received and locked, the amount
-- and the fee, the confirmations asked of the coins, a fee rate too high,
-- coin control, the bip44 and the bip84 coins of a portfolio spent
-- together, the type of the change, and the change sent back to an
-- address of the portfolio.
module Haskoin.Wallet.Workflow.PaymentSpec (spec) where

import Control.Monad (forM_, void)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Bytewise.Json as Json
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import qualified Database.Persist as P
import Haskoin hiding (network)
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Database (DBRawTx, DBTxInfo, EntityField (DBTxInfoBlob), runDBWith)
import Haskoin.Wallet.Database.Coin (CoinLock (..), LeftReason (..))
import Haskoin.Wallet.Database.Portfolio (Place (..), PortfolioRef (..), placedAt)
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.Store (PublishFailure (..), Store (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.FeeRates (FeeRates (..))
import Haskoin.Wallet.Tx.SignData (TxFile (..), TxSignData (..))
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import qualified Toml

spec :: Spec
spec = do
  feesSpec
  storeCheckSpec
  receivingSpec
  droppedSpec
  paymentSpec
  minConfSpec
  beforeSyncSpec
  highFeeSpec
  coinControlSpec
  bothTypesSpec
  changeTypeSpec
  changeBackSpec
  repeatedAddressSpec
  bitcoinCashSpec

{- A payment before the sync that follows another -}

-- | The wallet learns what a payment it sent left from the next sync:
-- until then it lists the coins the payment spent, and not its change. A
-- payment made in between finds too few coins. Its refusal names the
-- cause and the command that brings the change.
--
-- The payment sent is of 20000 satoshis at 10 satoshis a byte, from the
-- coin of 50000 of the paid chain: it leaves 27740 of change.
beforeSyncSpec :: Spec
beforeSyncSpec = do
  -- The command that sends syncs the wallet. The payment sent left
  -- 27740 of change at /1/0, which the wallet spends before it has a
  -- block, since it made the payment.
  describe "A payment made right after another one was sent" $
    it "spends the change of the first, with no sync run by the user" $
      withChain paidChain $ \home _ -> do
        _ <- sentPayment home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 27740)]

  -- The store was away for the sync that follows each sending
  -- ('withChainAwayAfterSending'), so the wallet still lists the coins
  -- the payment spent, and not its change
  describe "A payment made after another one was sent, and before a sync has seen that one" $ do
    it "is refused with what the payment sent took, and with the command that brings its change" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        _ <- sentPayment home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00010000 btc, and it may spend no coin. A transaction sent from this wallet took 0.00050000 btc of the portfolio on btc, in 1 coin: run hw sync to get its change"

    it "is refused the same way when it is a payment of everything" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        _ <- sentPayment home
        (errorOf <$> hwJson home ["preparesendall", textOf (otherAddr 1), "--fee-rate", "10"] [])
          `shouldReturn` Right "There are no coins to send. A transaction sent from this wallet took 0.00050000 btc of the portfolio on btc, in 1 coin: run hw sync to get its change"

    -- Nothing was sent: the coin is still the portfolio's, and deleting
    -- the pending payment frees it. A sync would change nothing.
    it "is not told to sync when the other payment is signed and not sent" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00010000 btc, and it may spend no coin. The portfolio holds 0.00050000 btc more on btc, in 1 coin it cannot spend now: hw coins says why"

    -- A payment of everything pays no address of the portfolio
    it "is not promised a change when the payment sent left none" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        synced home
        _ <- answer home ["sendall", textOf (otherAddr 0), "--fee-rate", "10"] seedOnce
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00010000 btc, and it may spend no coin. A transaction sent from this wallet took 0.00050000 btc of the portfolio on btc, in 1 coin: run hw sync to bring the coins up to date"

    -- The user locked the coin of 30000, so the payment sent spent the
    -- coin of 50000
    it "is told apart the coins it cannot spend and those a payment sent took" $
      withChainAwayAfterSending (confirmedChain twoCoinsTx) $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg twoCoinsTx 1] []
        _ <- answer home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] seedOnce
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00010000 btc, and it may spend no coin. The portfolio holds 0.00030000 btc more on btc, in 1 coin it cannot spend now: hw coins says why. A transaction sent from this wallet took 0.00050000 btc of the portfolio on btc, in 1 coin: run hw sync to get its change"

    -- Each payment spends the coin its --coin names: 50000 + 30000 = 80000
    it "is told how many payments were sent, and the coins of all of them" $
      withChainAwayAfterSending (confirmedChain twoCoinsTx) $ \home _ -> do
        synced home
        _ <- answer home ["send", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg twoCoinsTx 0, "--fee-rate", "10"] seedOnce
        _ <- answer home ["send", fixedTo (otherAddr 0) "0.0001", "--coin", coinArg twoCoinsTx 1, "--fee-rate", "10"] seedOnce
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00010000 btc, and it may spend no coin. 2 transactions sent from this wallet took 0.00080000 btc of the portfolio on btc, in 2 coins: run hw sync to get their change"

    -- The payment sent spends both coins. Another transaction then spends
    -- the coin of 50000, and the network keeps that one. The sync marks
    -- the payment as in conflict, and the coin of 30000 is still the
    -- portfolio's: deletetx frees it, and no sync does.
    it "is not told to sync for a payment sent that a sync found in conflict" $
      withChainAwayAfterSending (confirmedChain twoCoinsTx) $ \home chain -> do
        synced home
        _ <- answer home ["send", fixedTo (otherAddr 0) "0.0006", "--fee-rate", "10"] seedOnce
        modifyIORef chain (takingTx (spendingTx [(txHash twoCoinsTx, 0)] [(otherAddr 1, 40000)]))
        _ <- answer home ["sync"] []
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00010000 btc, and it may spend no coin. The portfolio holds 0.00030000 btc more on btc, in 1 coin it cannot spend now: hw coins says why"

{- Fee rates -}

feesSpec :: Spec
feesSpec =
  describe "The fee rates recent blocks paid" $ do
    it "are listed by fees, with the blocks they come from and the age of the latest" $
      withChain feesChain $ \home _ -> do
        run <- hw home ["fees"] []
        forM_
          [ "Fee rates of btc, from blocks 800000 to 800001\n",
            "  low 9, median 12, high 118 sat/vB\n",
            "  the latest block was mined 3 minutes ago\n"
          ]
          $ \line -> run `shouldSatisfy` printed line
        answered <- answer home ["fees"] []
        case answered of
          ResponseFees net rates ->
            (net.name, rates.rateLow, rates.rateMedian, rates.rateHigh, rates.ratesFromHeight, rates.ratesToHeight)
              `shouldBe` ("btc", 9, 12, 118, 800000, 800001)
          other -> expectationFailure $ "Not a fees answer: " <> show other

    -- A test chain where nobody pays, or a store behind its network
    it "are refused when no recent block paid a fee, with the way a payment goes on" $
      withChain (Chain 800002 []) $ \home _ ->
        (errorOf <$> hwJson home ["fees"] [])
          `shouldReturn` Right "No recent block of the store holds a transaction paying a fee: the chain is quiet, or the store is behind. A payment can still name its rate with --fee-rate"

    -- The configuration file of the test home names btc, and the fake store
    -- serves the same chain on every network
    it "are those of the --network given" $
      withChain feesChain $ \home _ -> do
        answered <- answer home ["fees", "--network", "bch"] []
        case answered of
          ResponseFees net _ -> net.name `shouldBe` "bch"
          other -> expectationFailure $ "Not a fees answer: " <> show other

    it "are shown by preparetx without --fee-rate, which asks which to take, the median by default" $
      withChain feesChain $ \home _ -> do
        synced home
        let file = home </> "unsigned.psbt"
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", file] [""]
        run `shouldSatisfy` printed "low 9, median 12, high 118 sat/vB"
        run `shouldSatisfy` printed "Which fee rate? Type low, median, high or a whole number of satoshis per virtual byte [median]"
        (txSignDataFeeRate . txFileData <$> readTxFile file) `shouldReturn` Just 12

    it "are taken at the level typed" $
      withChain feesChain $ \home _ -> do
        synced home
        let file = home </> "unsigned.psbt"
        _ <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", file] ["high", "y"]
        (txSignDataFeeRate . txFileData <$> readTxFile file) `shouldReturn` Just 118

    it "are not the only answer: a number typed is the fee rate taken" $
      withChain feesChain $ \home _ -> do
        synced home
        let file = home </> "unsigned.psbt"
        _ <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", file] ["15"]
        (txSignDataFeeRate . txFileData <$> readTxFile file) `shouldReturn` Just 15

    it "are taken at the level of --fee-rate without asking" $
      withChain feesChain $ \home _ -> do
        synced home
        let file = home </> "unsigned.psbt"
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", file, "--fee-rate", "low"] []
        run `shouldSatisfy` printed "The low rate recent blocks paid: 9 satoshis per virtual byte"
        run `shouldNotSatisfy` printed "Which fee rate?"
        (txSignDataFeeRate . txFileData <$> readTxFile file) `shouldReturn` Just 9

    it "stop preparetx without --fee-rate when the store cannot be reached: hw never guesses a rate" $
      withHome $ \home -> do
        newTestPortfolio home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002"] [])
          `shouldReturn` Right "The store at http://127.0.0.1:1/btc/ could not be reached: the connection failed. Give a --fee-rate to go on without the rates recent blocks paid"

    -- The key host-btc names the store of bch, as a mistake in the
    -- configuration file does. Its blocks are not those of btc.
    it "are not read from a store of another network, which fees names with the key to check" $
      withChain feesChain $ \home _ -> do
        store <- misnameStore home "btc" "bch"
        (errorOf <$> hwJson home ["fees"] [])
          `shouldReturn` Right ("The store at " <> store <> " serves \"bch\", not btc. Check the key host-btc of the configuration file")

    it "are not read from a store of another network by preparetx, which still takes a number" $
      withChain feesChain $ \home _ -> do
        synced home
        store <- misnameStore home "btc" "bch"
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "median"] [])
          `shouldReturn` Right ("The store at " <> store <> " serves \"bch\", not btc. Check the key host-btc of the configuration file. Give a --fee-rate to go on without the rates recent blocks paid")
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "12"] []
        feeRateText (txInfoSummary prepared) `shouldBe` "12"

    it "are offered to bumpfee only above what a replacement must pay" $
      withChain feesChain $ \home _ -> do
        stuck <- sentPayment home
        let file = home </> "replacement.json"
        run <- hw home ["bumpfee", stuck, "--output", file] [""]
        run `shouldSatisfy` printed "The transaction pays 10 satoshis per virtual byte: a replacement must pay at least 11"
        run `shouldSatisfy` printed "Which fee rate? Type median, high or a whole number of satoshis per virtual byte [median]"
        (txSignDataFeeRate . txFileData <$> readTxFile file) `shouldReturn` Just 12

    it "are offered to bumpfee beside a number, asked again when below what a replacement must pay" $
      withChain feesChain $ \home _ -> do
        stuck <- sentPayment home
        let file = home </> "replacement.json"
        run <- hw home ["bumpfee", stuck, "--output", file] ["10", "11"]
        run `shouldSatisfy` printed "The fee rate must be at least 11 satoshis per virtual byte"
        (txSignDataFeeRate . txFileData <$> readTxFile file) `shouldReturn` Just 11

    -- The one transaction of the paid chain pays 1000 satoshis for 85
    -- bytes, 11.76 per byte: every level is 12. The payment pays 20 per
    -- byte, so a replacement must pay 21.
    it "leave bumpfee asking for a number when all are below what a replacement must pay" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "20"] []
        _ <- answer home ["signtx", nosig] seedOnce
        stuck <- txidOf =<< txOf =<< answer home ["broadcast", nosig, "--yes"] []
        let file = home </> "replacement.json"
        run <- hw home ["bumpfee", stuck, "--output", file] ["25"]
        run `shouldSatisfy` printed "Which fee rate? Type a whole number of satoshis per virtual byte, at least 21:"
        (txSignDataFeeRate . txFileData <$> readTxFile file) `shouldReturn` Just 25

{- The health check of the store -}

-- | hw asks a store nothing before the store passed its health check,
-- which it asks once in a run. The fee rates above are one case, and
-- these are the others. The key host-btc names the store of bch, as a
-- mistake in the configuration file does: a store that answers every
-- question, about another chain.
storeCheckSpec :: Spec
storeCheckSpec = do
  describe "A store of another network, named by mistake as the server of btc" $ do
    it "is not asked by bumpfee about the payment to replace" $
      withChain paidChain $ \home _ -> do
        stuck <- sentPayment home
        store <- misnameStore home "btc" "bch"
        (errorOf <$> hwJson home ["bumpfee", stuck, "--fee-rate", "20"] [])
          `shouldReturn` Right ("The store at " <> store <> " serves \"bch\", not btc. Check the key host-btc of the configuration file")

    -- The payment was sent, and no sync has seen it. deletetx deletes
    -- such a payment once the store says that the network does not have
    -- it, and the store of another chain would say so of any payment.
    it "is not asked by deletetx whether the network has a payment sent, which stays pending" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        stuck <- sentPayment home
        store <- misnameStore home "btc" "bch"
        (errorOf <$> hwJson home ["deletetx", stuck, "--yes"] [])
          `shouldReturn` Right ("The store at " <> store <> " serves \"bch\", not btc. Check the key host-btc of the configuration file")
        (fmap length . txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right 1

  describe "The store of a payment" $
    -- send reads the fee rates of the store, checks the store before it
    -- asks for the mnemonic, sends the payment, and syncs
    it "is asked about its health once by send, whatever send asks it after" $ do
      asked <- newIORef (0 :: Int)
      let counting store = store {storeHealth = liftIO (modifyIORef asked (+ 1)) >> storeHealth store}
      withChainStore counting [] 180 feesChain $ \home _ -> do
        synced home
        writeIORef asked 0
        _ <- answer home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "median"] seedOnce
        readIORef asked `shouldReturn` 1

{- Receiving -}

-- | A payment of 50000 satoshis from another wallet to the first
-- receiving address of the bip44 account of portfolio1 of the test wallet
-- on btc, 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo
portfolio1Payment :: Tx 'Btc
portfolio1Payment = fundingTx 1 [(account1Addr, 50000)]

receivingSpec :: Spec
receivingSpec = do
  describe "A payment to the wallet" $ do
    it "is found by sync, which tells what the portfolio can spend on the network" $
      withChain paidChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]
        (spendableOn (AnyNetwork btc) <$> hwJson home ["portfolios"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]

    -- 50000 satoshis are 0.0005 bitcoins and 500 bits
    it "is shown by portfolios in bitcoins, or in the unit of --unit" $
      withChain paidChain $ \home _ -> do
        synced home
        (printed "0.00050000 btc" <$> hw home ["portfolios"] []) `shouldReturn` True
        (printed "50000 sats" <$> hw home ["portfolios", "--unit", "sat"] []) `shouldReturn` True
        (printed "500.00 bits" <$> hw home ["portfolios", "--unit", "bit"] []) `shouldReturn` True

    -- The help says the two options go before or after the command
    it "is shown in the unit of --unit given before the command" $
      withChain paidChain $ \home _ -> do
        synced home
        (printed "50000 sats" <$> hw home ["--unit", "sat", "portfolios"] []) `shouldReturn` True

    it "is shown in the unit of the configuration file when --unit is not given" $
      withChain paidChain $ \home _ -> do
        synced home
        setUnit home "sat"
        (printed "50000 sats" <$> hw home ["portfolios"] []) `shouldReturn` True

    -- 50000 satoshis are 500 bits
    it "is shown in the unit of --unit, even when the configuration file names another" $
      withChain paidChain $ \home _ -> do
        synced home
        setUnit home "sat"
        (printed "500.00 bits" <$> hw home ["portfolios", "--unit", "bit"] []) `shouldReturn` True

    -- A script that reads the JSON answers is not affected by the unit
    it "is answered in JSON in satoshis, whatever the unit of the configuration file" $
      withChain paidChain $ \home _ -> do
        synced home
        setUnit home "bit"
        (spendableOn (AnyNetwork btc) <$> hwJson home ["portfolios"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]

    it "is answered in JSON with --json given before the command" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["--json", "portfolios"] []
        (spendableOn (AnyNetwork btc) <$> Json.eitherDecodeStrict (encodeUtf8 (runOut run))) `shouldBe` Right (Right [(mainPortfolioRef, 50000)])

    it "is listed by txs, with its confirmations" $
      withChain paidChain $ \home _ -> do
        synced home
        (txsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [(TxIncoming, 50000, Just 3)]

    it "gives a coin, which coins lists" $
      withChain paidChain $ \home _ -> do
        synced home
        (coinsShown <$> hwJson home ["coins"] []) `shouldReturn` Right [(OutPoint (txHash payment) 0, 50000, 3, Nothing, True)]

    -- Another wallet can replace a payment it has not yet seen confirmed
    it "can be spent once confirmed, not while in the mempool" $
      withChain (Chain 800002 [(payment, Nothing)]) $ \home chain -> do
        synced home
        (coinsShown <$> hwJson home ["coins"] []) `shouldReturn` Right [(OutPoint (txHash payment) 0, 50000, 0, Nothing, False)]
        (spendableOn (AnyNetwork btc) <$> hwJson home ["portfolios"] []) `shouldReturn` Right [(mainPortfolioRef, 0)]
        modifyIORef chain mine
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]
        (coinsShown <$> hwJson home ["coins"] []) `shouldReturn` Right [(OutPoint (txHash payment) 0, 50000, 1, Nothing, True)]

  -- Only this wallet can replace the payment, which spends the coin of
  -- portfolio0. At 10 satoshis a byte, its 226 bytes cost 2260, so
  -- portfolio0 keeps 50000 - 30000 - 2260 = 17740 of change.
  describe "A payment from another portfolio of the wallet" $
    it "can be spent while in the mempool, like the change of the portfolio that paid it" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo account1Addr "0.0003", "--fee-rate", "10"] []
        _ <- answer home ["signtx", nosig] seedOnce
        _ <- answer home ["broadcast", nosig, "--yes"] []
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(PortfolioRef 0 0, 17740), (PortfolioRef 0 1, 30000)]
        switchTo home 0 1
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(account1Addr, 30000)]

  describe "A payment from the active portfolio" $ do
    -- portfolio0 holds the coin of 50000 the chain pays, and portfolio1
    -- holds nothing. portfolio0, the first portfolio created, is active.
    it "is from portfolio0, the first portfolio created, in a wallet of several portfolios" $
      withChain paidChain $ \home _ -> do
        synced home
        newTestPortfolio home
        prepared <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        placeOf prepared `shouldBe` Right mainPlace
        spentFromWallet <$> txOf prepared `shouldReturn` Map.fromList [(externalAddr 0, 50000)]

    -- The chain pays portfolio1 alone
    it "is from the portfolio switch made active" $
      withChain (confirmedChain portfolio1Payment) $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        prepared <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        placeOf prepared `shouldBe` Right portfolio1Place
        spentFromWallet <$> txOf prepared `shouldReturn` Map.fromList [(account1Addr, 50000)]

  describe "A coin locked by the user" $ do
    let twoCoins = fundingTx 1 [(externalAddr 0, 50000), (externalAddr 0, 20000)]
        chain = Chain 800002 [(twoCoins, Just 800000)]
        firstCoin = OutPoint (txHash twoCoins) 0
        coinArgs = [Text.unpack (txHashToHex (txHash twoCoins)) <> ":0"]
        locks = fmap (fmap (\(outpoint, _, _, lock, _) -> (outpoint, lock)))
        coin = shortCoinArg twoCoins 0
        unsigned home = home </> "unsigned.psbt"
        signed home = home </> "signed.psbt"
        -- A payment of 40000 from the coin of 50000, written to its file:
        -- its nosigHash
        prepared home =
          nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0004", "--coin", coin, "--fee-rate", "10", "--output", unsigned home] []
        lockedByYou = Text.pack ("The transaction spends the coin " <> coin <> ", which is locked by you: unlockcoin " <> coin <> " unlocks it")
    it "is locked by lockcoin and freed by unlockcoin, which refuses it then" $
      withChain chain $ \home _ -> do
        synced home
        (locks . coinsShown <$> hwJson home ("lockcoin" : coinArgs) []) `shouldReturn` Right [(firstCoin, Just LockedByUser)]
        (locks . coinsShown <$> hwJson home ("unlockcoin" : coinArgs) []) `shouldReturn` Right [(firstCoin, Nothing)]
        (errorOf <$> hwJson home ("unlockcoin" : coinArgs) []) `shouldReturn` Right "The coin is not locked"

    it "is unlocked by its short id" $
      withChain chain $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg twoCoins 0] []
        (locks . coinsShown <$> hwJson home ["unlockcoin", shortCoinArg twoCoins 0] []) `shouldReturn` Right [(firstCoin, Nothing)]

    -- The payment of the wallet in block 800001, a94ab55b, spent the coin
    -- of the payment to the wallet, a16ab47f:0
    it "is not locked once spent, and the refusal names the transaction that spent it" $
      withChain spentChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["lockcoin", "a16ab47f:0"] []) `shouldReturn` Right "The coin a16ab47f:0 was spent by the transaction a94ab55b. hw show a94ab55b shows it"

    -- The payment to the wallet, a16ab47f, is unconfirmed, and the network
    -- forgets it, as when its sender replaced it: the next sync sees it go
    it "is not locked once the network dropped the transaction that made it, and the refusal says so" $
      withChain (Chain 800002 [(payment, Nothing)]) $ \home served -> do
        synced home
        writeIORef served (Chain 800002 [])
        _ <- answer home ["sync"] []
        (errorOf <$> hwJson home ["lockcoin", "a16ab47f:0"] [])
          `shouldReturn` Right "The coin a16ab47f:0 does not exist: the network dropped the transaction that made it. hw show a16ab47f shows that transaction"

    -- No transaction of the wallet has a txid that starts with 00000000
    it "is not found by a short id that matches no coin of the wallet" $
      withChain chain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["lockcoin", "00000000:0"] []) `shouldReturn` Right "The wallet has no coin 00000000:0"

    -- Copied from the listing, as the user would
    it "is written by coins by its short id, the first 8 digits of its txid and its index, which lockcoin takes" $
      withChain chain $ \home _ -> do
        synced home
        listed <- hw home ["coins"] []
        let written = shortCoinArg twoCoins 0
        Text.lines (runOut listed) `shouldSatisfy` any (Text.isPrefixOf (Text.pack written <> "  "))
        (locks . coinsShown <$> hwJson home ["lockcoin", written] []) `shouldReturn` Right [(firstCoin, Just LockedByUser)]

    it "is listed alone by coins --locked" $
      withChain chain $ \home _ -> do
        synced home
        _ <- answer home ("lockcoin" : coinArgs) []
        (locks . coinsShown <$> hwJson home ["coins", "--locked"] []) `shouldReturn` Right [(firstCoin, Just LockedByUser)]
        (fmap length . coinsShown <$> hwJson home ["coins"] []) `shouldReturn` Right 2

    -- The coin is of portfolio0, at its first receiving address, and
    -- portfolio1 is active
    it "is shown by lockcoin with its account, which says it is not of the active portfolio" $
      withChain chain $ \home _ -> do
        synced home
        newTestPortfolio home
        switchTo home 0 1
        run <- hw home ("lockcoin" : coinArgs) []
        runOut run `shouldSatisfy` Text.isInfixOf "\n  Account  : portfolio0, not the active portfolio1  btc  bip44\n"

    it "is not spent by preparetx" $
      withChain chain $ \home _ -> do
        synced home
        _ <- answer home ("lockcoin" : coinArgs) []
        -- The refusal says what the portfolio holds and cannot spend: the
        -- coin of 50000 satoshis, which is locked
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0004", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00040000 btc, and the coins it may spend hold 0.00020000 btc. The portfolio holds 0.00050000 btc more on btc, in 1 coin it cannot spend now: hw coins says why"

    -- A payment of 40000 spends the coin of 50000, which --coin names, and
    -- its file is written before lockcoin locks the coin. Once deletetx
    -- has deleted the payment, the wallet no longer holds it, and the file
    -- is as one made on another computer.
    it "is not spent by the file of a payment prepared before the lock: signtx refuses it before the mnemonic, and names the coin" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        _ <- answer home ["deletetx", nosig, "--yes"] []
        _ <- answer home ["lockcoin", coin] []
        run <- hw home ["signtx", "--input", unsigned home, "--output", signed home] seedOnce
        run `shouldSatisfy` printedSentence lockedByYou
        run `shouldNotSatisfy` askedMnemonic
        doesFileExist (signed home) `shouldReturn` False

    it "is not spent by the file of a payment signed before the lock: broadcast refuses it, and sends nothing" $
      withChain chain $ \home published -> do
        synced home
        nosig <- prepared home
        _ <- answer home ["signtx", nosig, "--output", signed home] seedOnce
        _ <- answer home ["deletetx", nosig, "--yes"] []
        _ <- answer home ["lockcoin", coin] []
        (errorOf <$> hwJson home ["broadcast", "--input", signed home, "--yes"] []) `shouldReturn` Right lockedByYou
        (inMempool <$> readIORef published) `shouldReturn` []

    it "is spent by the file of a payment again once unlockcoin unlocks it" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        _ <- answer home ["deletetx", nosig, "--yes"] []
        _ <- answer home ["lockcoin", coin] []
        _ <- answer home ["unlockcoin", coin] []
        signedTx <- txOf =<< answer home ["signtx", "--input", unsigned home, "--output", signed home] seedOnce
        spentFromWallet signedTx `shouldBe` Map.fromList [(externalAddr 0, 50000)]

    it "is not locked while a pending payment spends it: lockcoin names the payment, and deletetx, which frees the coin" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        (errorOf <$> hwJson home ["lockcoin", coin] [])
          `shouldReturn` Right (Text.pack ("The pending transaction " <> shortOf nosig <> " spends the coin already: deletetx " <> shortOf nosig <> " frees it"))

    -- "The coin is locked by a pending transaction" named none: with
    -- several pending, the user read each one for the coin
    it "is not unlocked while a pending payment spends it: unlockcoin names the payment, and deletetx, which frees the coin" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        (errorOf <$> hwJson home ["unlockcoin", coin] [])
          `shouldReturn` Right (Text.pack ("The coin is locked by the pending transaction " <> shortOf nosig <> ", which spends it, not by lockcoin: deletetx " <> shortOf nosig <> " frees it"))

    it "names the pending payment that spends it: show gives the nosigHash of the payment in full, in the field Locked by" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        shown <- hw home ["show", coin] []
        Text.lines (runOut shown) `shouldContain` [Text.pack ("  Locked by: " <> nosig)]

    it "names the pending payment that spends it in coins --verbose too, and no payment for the coin that is free" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        listing <- hw home ["coins", "--verbose"] []
        filter (Text.isInfixOf "Locked by") (Text.lines (runOut listing)) `shouldBe` [Text.pack ("  Locked by: " <> nosig)]

    -- pendingtxs shows a signed payment by its txid, which broadcast and
    -- deletetx take
    it "names the pending payment by its txid once the payment is signed" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        txid <- txidOf =<< txOf =<< answer home ["signtx", nosig] seedOnce
        shown <- hw home ["show", coin] []
        Text.lines (runOut shown) `shouldContain` [Text.pack ("  Locked by: " <> txid)]

    it "names no payment once deletetx freed it" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        _ <- answer home ["deletetx", nosig, "--yes"] []
        shown <- hw home ["show", coin] []
        runOut shown `shouldNotSatisfy` Text.isInfixOf "Locked by"

    it "is refused to a second payment that names it with --coin, which names the pending payment" $
      withChain chain $ \home _ -> do
        synced home
        nosig <- prepared home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10", "--coin", coin] [])
          `shouldReturn` Right (Text.pack ("None of the coins chosen can be spent now: " <> coinArg twoCoins 0 <> ", the pending transaction " <> shortOf nosig <> " spends it"))

    -- The file of the wallet was written while the coin was locked, and
    -- is read once the coin is unlocked and the payment prepared
    it "is locked by importwallet though a pending payment spends it: importwallet says that the payment can no longer be signed or sent, and signtx refuses it" $
      withChain chain $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coin] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        _ <- answer home ["unlockcoin", coin] []
        nosig <- prepared home
        run <- hw home ["importwallet", home </> "wallet.jsonl"] []
        run
          `shouldSatisfy` printedSentence
            (Text.pack ("The pending transaction " <> shortOf nosig <> " spends the coin " <> coin <> ", which is locked now. It can no longer be signed or sent: deletetx " <> shortOf nosig <> " deletes it"))
        (errorOf <$> hwJson home ["signtx", nosig] seedOnce) `shouldReturn` Right lockedByYou

  -- The payment of 30000 has no block yet when the user locks its coin.
  -- Its sender then raises the fee: the same 30000 arrive at the same
  -- address under another txid, and the coin the user locked is gone.
  describe "A locked coin of a payment that its sender replaces to raise the fee" $ do
    let chain = Chain 800002 [(unsettledPayment, Nothing)]
        newCoin = OutPoint (txHash raisedFeePayment) 0
        locks = fmap (fmap (\(outpoint, _, _, lock, _) -> (outpoint, lock)))
        replacedAfterLock home network = do
          synced home
          _ <- answer home ["lockcoin", coinArg unsettledPayment 0] []
          modifyIORef network (takingTx raisedFeePayment)
    it "leaves its lock to the coin of the replacement" $
      withChain chain $ \home network -> do
        replacedAfterLock home network
        _ <- answer home ["sync"] []
        (locks . coinsShown <$> hwJson home ["coins"] []) `shouldReturn` Right [(newCoin, Just LockedByUser)]

    it "leaves the coin of the replacement locked once a block confirms it" $
      withChain chain $ \home network -> do
        replacedAfterLock home network
        _ <- answer home ["sync"] []
        modifyIORef network mine
        _ <- answer home ["sync"] []
        (coinsShown <$> hwJson home ["coins", "--locked"] []) `shouldReturn` Right [(newCoin, 30000, 1, Just LockedByUser, False)]

    -- The portfolio holds the 30000 of the replacement and nothing else
    it "is not spent by the next payment, once a block confirms the replacement" $
      withChain chain $ \home network -> do
        replacedAfterLock home network
        modifyIORef network mine
        _ <- answer home ["sync"] []
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00020000 btc, and it may spend no coin. The portfolio holds 0.00030000 btc more on btc, in 1 coin it cannot spend now: hw coins says why"

    it "is named by sync with the coin that took its lock, each by its short id" $
      withChain chain $ \home network -> do
        replacedAfterLock home network
        run <- hw home ["sync"] []
        Text.lines (runOut run)
          `shouldContain` [Text.pack ("           lock moved from " <> shortCoinArg unsettledPayment 0 <> " to " <> shortCoinArg raisedFeePayment 0 <> ", the coin that replaced it")]

    it "is given by sync in JSON with the coin that took its lock" $
      withChain chain $ \home network -> do
        replacedAfterLock home network
        (locksMovedOf <$> hwJson home ["sync"] []) `shouldReturn` Right [(OutPoint (txHash unsettledPayment) 0, newCoin)]

    it "is freed by unlockcoin under the id of the replacement" $
      withChain chain $ \home network -> do
        replacedAfterLock home network
        _ <- answer home ["sync"] []
        (locks . coinsShown <$> hwJson home ["unlockcoin", shortCoinArg raisedFeePayment 0] []) `shouldReturn` Right [(newCoin, Nothing)]

  describe "A sync" $ do
    -- The store reports every address used, as one that lies does: after
    -- a thousand on the receiving chain of the first account the sync
    -- looks at, sync asks, and a no leaves the portfolio as it was,
    -- without an address
    it "asks whether to keep looking when the store reports used addresses a thousand deep, and generates none of them when the answer is no" $
      withLyingChain paidChain $ \home _ -> do
        newTestPortfolio home
        run <- hw home ["sync"] ["n"]
        run `shouldSatisfy` printed "Keep looking? [y/N] "
        runExit run `shouldBe` ExitFailure 1
        (addressesOf <$> hwJson home ["receive"] []) `shouldReturn` Right [(externalAddrsText !! 0, "")]

    -- The question reads as "is this enough?" without them: the user must
    -- know that a store can lie, when to say yes, and what a no costs
    it "says before its question what the store reports, that a store can lie, and that a no keeps nothing" $
      withLyingChain paidChain $ \home _ -> do
        newTestPortfolio home
        run <- hw home ["sync"] ["n"]
        run `shouldSatisfy` printed "The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond. A store that lies can report this without end. If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept. Keep looking? [y/N] "

    it "says after a no that nothing was kept, and to answer yes the next time if the report is right" $
      withLyingChain paidChain $ \home _ -> do
        newTestPortfolio home
        (errorOf <$> hwJson home ["sync"] ["n"])
          `shouldReturn` Right "The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time."

    it "stops at the question when the input has ended, as a sync nobody watches does" $
      withLyingChain paidChain $ \home _ -> do
        newTestPortfolio home
        run <- hw home ["sync"] []
        run `shouldSatisfy` printed "Keep looking? [y/N] "
        run `shouldSatisfy` printed "Cancelled: the input ended before the answer. No option answers this question: it needs a person at a terminal, to see what the store reports."
        runExit run `shouldBe` ExitFailure 1

    -- The database lost the transaction the coin of the payment comes
    -- from, which signing needs. No balance changed, so only a full sync
    -- looks at the coin again.
    it "fetches with --full the raw transaction of a coin the database lost, as preparetx asks" $
      withChain paidChain $ \home _ -> do
        synced home
        dropRawTxs home
        let missing = "The raw transaction " <> txHashToHex (txHash payment) <> " of a coin is missing: sync --full fetches it"
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []) `shouldReturn` Right missing
        _ <- answer home ["sync", "--full"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 50000)]

    -- Another build of hw wrote the summary of the payment in words this
    -- one does not read. The chain did not change, so only a full sync
    -- writes the summary again. The payment brings 50000 satoshis in, and
    -- is 3 blocks deep: 800000 under the best block 800002.
    it "writes again with --full a stored summary that hw cannot read, which txs refuses" $
      withChain paidChain $ \home _ -> do
        synced home
        unreadableSummaries home
        (errorOf <$> hwJson home ["txs"] [])
          `shouldReturn` Right ("The stored summary of transaction " <> txHashToHex (txHash payment) <> " does not decode")
        _ <- answer home ["sync", "--full"] []
        (txsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [(TxIncoming, 50000, Just 3)]

    -- The payment was sent, and the network forgot it: its node dropped
    -- it, and the store no longer takes it. A sync hands the store every
    -- payment the network lacks.
    describe "that hands the store a sent payment the network forgot, which the store refuses" $ do
      let refusal = NotPublished "bad-txns-inputs-missingorspent"
          forgotten home chain = do
            txid <- sentPayment home
            modifyIORef chain withoutMempool
            return txid

      it "syncs the network all the same" $
        withChainNotPublishingAgain refusal paidChain $ \home chain -> do
          _ <- forgotten home chain
          (notSyncedOf <$> hwJson home ["sync"] []) `shouldReturn` Right []

      it "names the payment that was not sent again" $
        withChainNotPublishingAgain refusal paidChain $ \home chain -> do
          txid <- forgotten home chain
          (fmap (map fst) . notPublishedOf <$> hwJson home ["sync"] []) `shouldReturn` Right [txid]

      it "gives what the store said of the payment" $
        withChainNotPublishingAgain refusal paidChain $ \home chain -> do
          _ <- forgotten home chain
          reasons <- fmap (map snd) . notPublishedOf <$> hwJson home ["sync"] []
          reasons `shouldSatisfy` either (const False) (all (" refused the transaction: \"bad-txns-inputs-missingorspent\"" `isSuffixOf`))

      -- The coin of 50000 is still held by the payment, which the wallet
      -- keeps: only the user knows whether to give it up
      it "keeps the payment pending, and its coin held, until the user deletes it" $
        withChainNotPublishingAgain refusal paidChain $ \home chain -> do
          _ <- forgotten home chain
          (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 0)]

      it "says how to delete the payment, to free its coin" $
        withChainNotPublishingAgain refusal paidChain $ \home chain -> do
          txid <- forgotten home chain
          run <- hw home ["sync"] []
          run `shouldSatisfy` printedSentence "Next, delete the pending transaction that was not sent again, to free its coins"
          run `shouldSatisfy` printed (Text.pack ("hw deletetx " <> shortOf txid))

      -- The server not listing it does not say that the network lacks
      -- it: whoever has the payment can send it again
      it "asks before the payment is deleted, and says that it was sent, that it may still be confirmed, and what a new payment then risks" $
        withChainNotPublishingAgain refusal paidChain $ \home chain -> do
          txid <- forgotten home chain
          _ <- answer home ["sync"] []
          run <- hw home ["deletetx", txid] ["n"]
          run `shouldSatisfy` printedSentence "It was sent, and the server does not list it. It may still be confirmed: a new payment that spends none of its coins would then pay twice. The coins it spends can be spent again"

      -- 50000 received, and nothing spent
      it "gives the coin back once the user deletes the payment" $
        withChainNotPublishingAgain refusal paidChain $ \home chain -> do
          txid <- forgotten home chain
          _ <- answer home ["sync"] []
          _ <- answer home ["deletetx", txid, "--yes"] []
          (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]

-- | Drop every raw transaction from the database of a home, as a database
-- that lost them
dropRawTxs :: FilePath -> IO ()
dropRawTxs home = runDBWith 100 (home </> ".hw" </> "portfolios.sqlite") $ P.deleteWhere ([] :: [P.Filter DBRawTx])

-- | Make every stored summary of the database of a home one that hw
-- cannot read, as a build of hw with other words for a summary left them
unreadableSummaries :: FilePath -> IO ()
unreadableSummaries home =
  runDBWith 100 (home </> ".hw" </> "portfolios.sqlite") $
    P.updateWhere ([] :: [P.Filter DBTxInfo]) [DBTxInfoBlob P.=. encodeUtf8 "{\"type\": \"word of another build\"}"]

{- A payment that the network forgot -}

-- | A node drops a payment that no block holds yet when its mempool is
-- full, when the payment is too old, or when it stops without saving its
-- mempool. The server then stops listing the payment. Other nodes may
-- still hold it, and it may still be confirmed. So the sync that finds it
-- gone makes it pending again, marked as sent, and sends it again: it
-- holds its coins until it is confirmed, replaced or deleted.
--
-- The payment is the one of 'forgottenPayment': 20000 satoshis from the
-- coin of 50000, at 10 satoshis a byte.
droppedSpec :: Spec
droppedSpec = do
  -- The store takes the payment back when it is handed it again
  describe "A payment that a sync saw and that the network then forgot" $ do
    it "is sent again by the next sync" $
      withChain paidChain $ \home chain -> do
        txid <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        (map txidArg . inMempool <$> readIORef chain) `shouldReturn` [txid]

    it "is pending, as signed and sent, after the sync that sent it again" $
      withChain paidChain $ \home chain -> do
        _ <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        onePendingState home `shouldReturn` Just (True, True)

    -- The payment received is 3 blocks deep: 800000 under 800002
    it "is not in txs while it is pending again" $
      withChain paidChain $ \home chain -> do
        _ <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        (txsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [(TxIncoming, 50000, Just 3)]

    -- 20000 and 226 bytes × 10 = 2260 of fee leave the portfolio: 22260
    it "is in txs again, unconfirmed, after the sync that follows" $
      withChain paidChain $ \home chain -> do
        _ <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        _ <- answer home ["sync"] []
        (txsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [(TxOutgoing, -22260, Just 0), (TxIncoming, 50000, Just 3)]

    it "is no longer pending after the sync that follows" $
      withChain paidChain $ \home chain -> do
        _ <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        _ <- answer home ["sync"] []
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    it "shows the label the user gave it in the history, while it is pending again" $
      withChain paidChain $ \home chain -> do
        txid <- forgottenPayment home chain
        _ <- answer home ["label", txid, "Rent"] []
        _ <- answer home ["sync"] []
        (txInfoLabel <$> onePendingTx home) `shouldReturn` "Rent"

    it "shows the tag the user gave it in the history, while it is pending again" $
      withChain paidChain $ \home chain -> do
        txid <- forgottenPayment home chain
        _ <- answer home ["tag", txid, "rent"] []
        _ <- answer home ["sync"] []
        (ownTagsOf <$> onePendingTx home) `shouldReturn` ["rent"]

    it "has its label in the history again once the server lists it" $
      withChain paidChain $ \home chain -> do
        txid <- forgottenPayment home chain
        _ <- answer home ["label", txid, "Rent"] []
        _ <- answer home ["sync"] []
        _ <- answer home ["sync"] []
        (txInfoLabel <$> latestTx home) `shouldReturn` "Rent"

  -- The store took the payment once, and refuses it when the sync hands
  -- it again: the network no longer takes it
  describe "A payment that a sync saw, that the network then forgot, and that the server refuses when sync sends it again" $ do
    let refusal = NotPublished "bad-txns-inputs-missingorspent"

    it "is named by sync as not sent again, with what the server said" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        txid <- forgottenPayment home chain
        refused <- notPublishedOf <$> hwJson home ["sync"] []
        fmap (map fst) refused `shouldBe` Right [txid]
        refused `shouldSatisfy` either (const False) (all ((" refused the transaction: \"bad-txns-inputs-missingorspent\"" `isSuffixOf`) . snd))

    it "is shown by pendingtxs as signed and sent" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        _ <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        onePendingState home `shouldReturn` Just (True, True)

    it "is not listed by txs" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        _ <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        (txsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [(TxIncoming, 50000, Just 3)]

    -- The coin of 50000 is the portfolio's again, since the server lists
    -- it unspent, and the payment holds it
    it "locks the coin it spends" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        _ <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        (fmap (map (\(outpoint, _, _, lock, _) -> (outpoint, lock))) . coinsShown <$> hwJson home ["coins"] [])
          `shouldReturn` Right [(OutPoint (txHash payment) 0, Just LockedByTransaction)]

    it "leaves the portfolio nothing to spend" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        _ <- forgottenPayment home chain
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 0)]

    -- Other nodes may still hold it: whoever has the payment can send it
    it "is deleted by deletetx after a question that says it was sent, and that it may still be confirmed" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        txid <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        run <- hw home ["deletetx", txid] ["n"]
        run `shouldSatisfy` printedSentence "It was sent, and the server does not list it. It may still be confirmed: a new payment that spends none of its coins would then pay twice. The coins it spends can be spent again"

    -- 50000 received, and nothing spent
    it "gives its coin back once the user deletes it" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        txid <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        _ <- answer home ["deletetx", txid, "--yes"] []
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]

  -- portfolio0 pays 30000 to the first receiving address of portfolio1.
  -- The payment spends a coin of portfolio0 alone, so portfolio0 sends it
  -- again. portfolio1 only received it.
  describe "A payment between two portfolios that a sync saw, that the network then forgot, and that the server refuses when sync sends it again" $ do
    let refusal = NotPublished "bad-txns-inputs-missingorspent"
        forgottenTransfer home chain = do
          syncedTwoPortfolios home
          txid <- txidOf =<< txOf =<< answer home ["send", fixedTo account1Addr "0.0003", "--fee-rate", "10"] seedOnce
          _ <- answer home ["sync"] []
          modifyIORef chain withoutMempool
          _ <- answer home ["sync"] []
          return txid

    it "is pending again, as signed and sent, in the portfolio that paid" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        _ <- forgottenTransfer home chain
        listed <- hwJson home ["pendingtxs"] []
        case listed of
          ResponsePendingTxs _ held -> [(placedAt value, pendingState (placedInfo value)) | value <- held] `shouldBe` [(mainPlace, Just (True, True))]
          other -> expectationFailure ("Not the pending transactions: " <> show other)

    it "is dead in the history of the portfolio that was paid" $
      withChainNotPublishingAgain refusal paidChain $ \home chain -> do
        txid <- forgottenTransfer home chain
        switchTo home 0 1
        (fmap (map (Text.unpack . txHashToHex)) . deadTxsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [txid]

{- Amounts and fees -}

paymentSpec :: Spec
paymentSpec =
  describe "A payment prepared by preparetx" $ do
    -- The default unit is the bitcoin; --unit changes it, and a unit after
    -- the amount wins over both
    it "takes its amount in the unit of --unit, or in the one typed after it" $
      withChain paidChain $ \home _ -> do
        synced home
        forM_ [("0.0002", []), ("20000", ["--unit", "sat"]), ("0.0002btc", []), ("200bits", []), ("0.0002btc", ["--unit", "sat"])] $ \(amount, unit) -> do
          prepared <- txOf =<< answer home (["preparetx", fixedTo (otherAddr 0) amount, "--fee-rate", "10"] <> unit) []
          paidToOthers prepared `shouldBe` Map.fromList [(otherAddr 0, 20000)]
          nosig <- nosigOf prepared
          void $ answer home ["deletetx", nosig, "--yes"] []

    -- The address is a legacy one, valid on Bitcoin Cash too: the unit
    -- alone says that the user means to pay the other coin
    it "is refused an amount typed in bch, the unit of Bitcoin Cash" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002bch", "--fee-rate", "10"] [])
          `shouldReturn` Right "The amount 0.0002bch is in bch, the unit of Bitcoin Cash, and the network is btc: give it in btc, bit or sat"

    it "is refused --unit bch, though its amount names its own unit" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "20000sat", "--fee-rate", "10", "--unit", "bch"] [])
          `shouldReturn` Right "The unit bch, given with --unit, is the unit of Bitcoin Cash, and the network is btc: give --unit btc, bit or sat"

    -- The configuration is one for every network: bch there asks for
    -- whole coins, which are bitcoins on btc. 20000 and the fee of 2260
    -- leave the portfolio: 22260.
    it "is prepared and shown in btc when the configuration file says bch" $
      withChain paidChain $ \home _ -> do
        synced home
        setUnit home "bch"
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run `shouldSatisfy` printed "-0.00022260 btc"
        paidToOthers <$> onePendingTx home `shouldReturn` Map.fromList [(otherAddr 0, 20000)]

    -- The answer of preparetx is the transaction as the wallet holds it
    -- from then on
    it "has the time it was prepared, the one pendingtxs gives from then on" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        held <- onePendingTx home
        createdOf prepared `shouldSatisfy` isJust
        createdOf prepared `shouldBe` createdOf held

    it "shows the time it was prepared, not that its time is unknown" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run `shouldNotSatisfy` printed "time unknown"

    it "takes an amount typed without a unit in the unit of the configuration file" $
      withChain paidChain $ \home _ -> do
        synced home
        setUnit home "sat"
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "20000", "--fee-rate", "10"] []
        paidToOthers prepared `shouldBe` Map.fromList [(otherAddr 0, 20000)]

    it "pays each recipient the amount after its address" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] []
        paidToOthers prepared `shouldBe` Map.fromList [(otherAddr 0, 20000), (otherAddr 1, 10000)]

    -- The best block of the chain is 800002, mined three minutes before the
    -- test. One time in ten the lock time is below it, by up to 99 blocks.
    it "has the lock time of the best block the wallet knows, or one up to 99 blocks below it" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        summaryLockTime (txInfoSummary prepared) `shouldSatisfy` (\lockTime -> lockTime <= 800002 && lockTime >= 800002 - 99)

    -- The best block was mined nine hours before the test: more than the
    -- eight hours after which the wallet counts as behind the chain
    it "is not prepared while the wallet is behind the chain, unless the user agrees to a lock time of 0" $
      withChainMinedAgo [] (9 * 3600) paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] ["n"]
        runErr run `shouldSatisfy` Text.isInfixOf "Prepare the transaction anyway, with a lock time of 0?"
        run `shouldSatisfy` printed "The transaction was not prepared: run sync first"
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] ["y"]
        summaryLockTime (txInfoSummary prepared) `shouldBe` 0

    -- One sentence a line, so that no line runs past the width of a
    -- terminal: the fact, the block that shows it, what a sync may change,
    -- and the question, where the answer is typed
    it "asks about a wallet behind the chain on four short lines, the question last" $
      withChainMinedAgo [] (9 * 3600) paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] ["n"]
        runErr run
          `shouldSatisfy` Text.isInfixOf
            "The wallet is behind the chain.\nIts best block, 800002, was mined 9 hours ago.\nA sync may find coins spent or received since.\nPrepare the transaction anyway, with a lock time of 0? [y/N] "

    it "is prepared with a lock time of 0 while the wallet is behind the chain by --yes, without asking" $
      withChainMinedAgo [] (9 * 3600) paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--yes"] []
        runErr run `shouldNotSatisfy` Text.isInfixOf "behind the chain"
        prepared <- onePendingTx home
        summaryLockTime (txInfoSummary prepared) `shouldBe` 0

    -- portfolio0 synced since, up to the block 800003, and that sync no
    -- longer found the block 800002 in the chain. The best block of the
    -- network was mined a moment ago: the block named is the one where
    -- the last sync of portfolio1 stopped.
    it "asks on four short lines when the chain may have replaced the block where the last sync of the portfolio stopped, the question last" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        portfolio1Stale home
        switchTo home 0 1
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] ["n"]
        runErr run
          `shouldSatisfy` Text.isInfixOf
            "The portfolio may be behind the chain.\nThe chain may have replaced block 800002, where its last sync stopped.\nA sync may find coins spent or received since.\nPrepare the transaction anyway, with a lock time of 0? [y/N] "

    it "is not prepared from a portfolio that may be behind the chain when the user says no" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        portfolio1StaleActive home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] ["n"]
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printed "The transaction was not prepared: run sync first"
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    it "is prepared with a lock time of 0 from a portfolio that may be behind the chain when the user says yes" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        portfolio1StaleActive home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] ["y"]
        summaryLockTime (txInfoSummary prepared) `shouldBe` 0

    it "is prepared with a lock time of 0 from a portfolio that may be behind the chain by --yes, without asking" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        portfolio1StaleActive home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--yes"] []
        runErr run `shouldNotSatisfy` Text.isInfixOf "behind the chain"
        prepared <- onePendingTx home
        summaryLockTime (txInfoSummary prepared) `shouldBe` 0

    -- The best block, 800002, was mined nine hours before the test, and
    -- the last sync of portfolio1 stopped there too
    it "asks once, about the age of the best block, when the wallet is behind the chain and the portfolio may be too" $
      withChainMinedAgo [] (9 * 3600) paidToPortfolio1Chain $ \home _ -> do
        portfolio1StaleActive home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] ["y"]
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldSatisfy` Text.isInfixOf "The wallet is behind the chain.\nIts best block, 800002, was mined 9 hours ago.\nA sync may find coins spent or received since.\nPrepare the transaction anyway, with a lock time of 0? [y/N] "
        runErr run `shouldNotSatisfy` Text.isInfixOf "The portfolio may be behind the chain."

    -- portfolio0 holds the 9000 of its change
    it "is prepared without that question from a portfolio beside the one that may be behind the chain" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        portfolio1StaleActive home
        switchTo home 0 0
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.00005", "--fee-rate", "10"] []
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldNotSatisfy` Text.isInfixOf "behind the chain"

    it "is prepared without that question again once the portfolio synced" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        portfolio1StaleActive home
        _ <- answer home ["sync"] []
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldNotSatisfy` Text.isInfixOf "behind the chain"

    -- As the recipients were typed before, the amount in a word of its own
    it "is refused a recipient without an amount, with how to write one" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", textOf (otherAddr 0), "0.0002", "--fee-rate", "10"] [])
          `shouldReturn` Right "The recipient 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU has no amount: write it ADDRESS:AMOUNT, as in 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.001"
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- 226 bytes at 20 satoshis a byte
    it "pays the fee rate of --fee for each byte" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "20"] []
        let summary = txInfoSummary prepared
        (summaryFee summary, feeRateText summary, summarySize summary) `shouldBe` (4520, "20", 226)

    -- The fee of 2260 comes out of the 20000 the recipient gets
    it "takes the fee from the recipient with --recipients-pay" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--recipients-pay", "--fee-rate", "10"] []
        paidToOthers prepared `shouldBe` Map.fromList [(otherAddr 0, 17740)]
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 30000)]

    -- 545 satoshis are less than the 546 nodes relay for a P2PKH output
    it "is refused a payment below the dust limit" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "545sat", "--fee-rate", "10"] [])
          `shouldReturn` Right "A recipient would get 545 satoshis, less than the dust limit of 546 satoshis for its kind of address. Nodes do not relay an output that small"

    -- A payment of 47400 from the coin of 50000 leaves 50000 - 47400 - 2260
    -- = 340 of change, less than the 546 nodes relay: the fee is all the
    -- rest, 50000 - 47400 = 2600
    it "gives the fee a change below the dust limit" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "47400sat", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.empty
        feeOf prepared `shouldBe` 2600

    -- The coins of 50000 and 30000 are both at /0/0, and either pays 20000
    -- alone. Each payment is deleted, which frees its coin for the next.
    it "spends the coins in the order of --strategy" $
      withChain (confirmedChain twoCoinsTx) $ \home _ -> do
        synced home
        forM_ [("largest-first", 50000), ("smallest-first", 30000)] $ \(strategy, spent) -> do
          prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--strategy", strategy, "--fee-rate", "10"] []
          spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, spent)]
          nosig <- nosigOf prepared
          void $ answer home ["deletetx", nosig, "--yes"] []

    it "is refused a --strategy it does not know, with the ones it knows" $
      withHome $ \home -> do
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--strategy", "biggest", "--fee-rate", "10"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "option --strategy: Invalid strategy. Select one of the following: least-waste, random-draw, largest-first, smallest-first"

    it "is refused for more than the coins of the portfolio" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00100000 btc, and the coins it may spend hold 0.00050000 btc"

    -- The coin is of portfolio1, which switch made active
    it "is from the active portfolio with a --coin of it" $
      withChain (confirmedChain portfolio1Payment) $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        (placeOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg portfolio1Payment 0, "--fee-rate", "10"] [])
          `shouldReturn` Right portfolio1Place

    -- The coin is of portfolio1, and portfolio0 is active: a payment from
    -- another portfolio than the one the user works in would surprise.
    -- The coin is named by its short id.
    it "is refused a --coin of another portfolio than the active one, naming the portfolio that holds it and the switch to it" $
      withChain (confirmedChain portfolio1Payment) $ \home _ -> do
        syncedTwoPortfolios home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg portfolio1Payment 0, "--fee-rate", "10"] [])
          `shouldReturn` Right ("The coin " <> Text.pack (shortCoinArg portfolio1Payment 0) <> " is in portfolio1 of wallet0, not in the active portfolio: run switch 1 --wallet 0 first")
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    it "is refused a --spend-from address of another portfolio than the active one, naming the portfolio that holds it and the switch to it" $
      withChain (confirmedChain portfolio1Payment) $ \home _ -> do
        syncedTwoPortfolios home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf account1Addr, "--fee-rate", "10"] [])
          `shouldReturn` Right "The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is in portfolio1 of wallet0, not in the active portfolio: run switch 1 --wallet 0 first"

    -- The coin of the payment is on btc
    it "is refused a --network that holds none of the coins of --coin, naming the network they are on" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--network", "bch", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins, addresses or tags given are on btc, not on the --network bch"

    it "is written to its --output file with the network of its portfolio" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", home </> "unsigned.psbt", "--fee-rate", "10"] []
        (txFileNetwork <$> readTxFile (home </> "unsigned.psbt")) `shouldReturn` Just btc

    -- The path is checked first: the coins would not cover these 100000
    -- satoshis either
    it "is refused an --output file that exists, before it is built" $
      withChain paidChain $ \home _ -> do
        synced home
        writeFile (home </> "taken.json") ""
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.001", "--output", home </> "taken.json", "--fee-rate", "10"] [])
          `shouldReturn` Right (alreadyExists (home </> "taken.json"))
        readFile (home </> "taken.json") `shouldReturn` ""

{- The confirmations of the coins spent -}

-- A payment of 20000 from the coin of 50000 makes one input and two
-- outputs, 226 bytes: a fee of 2260 at 10 satoshis a byte, and 27740 of
-- change. The coin of the paid chain is in block 800000, two below the best
-- block: 3 confirmations.
minConfSpec :: Spec
minConfSpec =
  describe "The confirmations preparetx asks of its coins with --min-conf" $ do
    it "spends a coin with as many confirmations as --min-conf asks" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--min-conf", "3", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 50000)]

    it "is refused when no coin has as many confirmations as --min-conf asks, and prepares nothing" $
      withChain paidChain $ \home _ -> do
        synced home
        -- The refusal says what --min-conf leaves out: the coin of 50000
        -- satoshis, which has 3 confirmations. coins shows that coin as
        -- spendable, so the refusal does not point to it.
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--min-conf", "4", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00020000 btc, and it may spend no coin. The portfolio holds 0.00050000 btc more on btc, in 1 coin with fewer confirmations than --min-conf asks for"
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- Smallest first would spend the coin of 30000 alone, but it has 1
    -- confirmation
    it "chooses only among the coins with as many confirmations as --min-conf asks" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--min-conf", "2", "--strategy", "smallest-first", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 50000)]

    -- The payment sent spends the coin of 50000 and leaves 27740 of change
    -- in the mempool, the only coin of the portfolio
    it "spends the unconfirmed change of the wallet's own payment without --min-conf" $
      withChain paidChain $ \home _ -> do
        _ <- sentPayment home
        _ <- answer home ["sync"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 27740)]

    it "does not spend the unconfirmed change of the wallet's own payment with --min-conf 1" $
      withChain paidChain $ \home _ -> do
        _ <- sentPayment home
        _ <- answer home ["sync"] []
        -- The refusal says what --min-conf leaves out: the unconfirmed
        -- change, 27740 satoshis, which a payment without the option spends
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--min-conf", "1", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00010000 btc, and it may spend no coin. The portfolio holds 0.00027740 btc more on btc, in 1 coin with fewer confirmations than --min-conf asks for"

    it "lists a coin of --coin with fewer confirmations than --min-conf asks, with that reason" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        prepared <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--coin", coinArg newerPayment 0, "--min-conf", "2", "--fee-rate", "10"] []
        spentFromWallet <$> txOf prepared `shouldReturn` Map.fromList [(externalAddr 0, 50000)]
        leftOf prepared `shouldBe` Right [(OutPoint (txHash newerPayment) 0, 30000, BelowMinConf)]

    -- The coin of 30000 has 1 confirmation: coins shows it as spendable,
    -- and the reason below it must not say the contrary. The payment
    -- leaves other coins in the portfolio too, so the heading counts the
    -- chosen coins alone.
    it "shows that coin below the payment as a chosen coin that is not spent, with the reason below it" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        run <- hwWithEnv [("TZ", centralEurope)] home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--coin", coinArg newerPayment 0, "--min-conf", "2", "--fee-rate", "10"] []
        runOut run
          `shouldSatisfy` Text.isInfixOf
            ( "1 of the coins chosen is not spent:\n\n"
                <> Text.pack (shortCoinArg newerPayment 0)
                <> "  14 Nov 2023 23:13      0.00030000 btc  spendable, 1 confirmation\n"
                <> "  at 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  bip44/0/1\n"
                <> "  fewer confirmations than --min-conf asks for\n"
            )

    it "is refused when --min-conf leaves out every coin of --coin, and the refusal names the option" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg newerPayment 0, "--min-conf", "5", "--fee-rate", "10"] [])
          `shouldReturn` Right ("None of the coins chosen can be spent now: " <> Text.pack (coinArg newerPayment 0) <> ", fewer confirmations than --min-conf asks for")

    -- The coin of 50000 is locked, and coins says so. The coin of 30000
    -- has 1 confirmation, and coins shows it as spendable.
    it "tells apart, in a refusal for want of coins, the coins that wait and the coins --min-conf leaves out" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg payment 0] []
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--min-conf", "2", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00020000 btc, and it may spend no coin. The portfolio holds 0.00050000 btc more on btc, in 1 coin it cannot spend now: hw coins says why. It holds 0.00030000 btc in 1 coin with fewer confirmations than --min-conf asks for"

    it "is refused a --min-conf that is not a whole number" $
      withHome $ \home -> do
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--min-conf", "1.5", "--fee-rate", "10"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "option --min-conf: 1.5 is not a number of confirmations: give a whole number, 0 or more"

{- A high fee rate -}

-- The payment of 20000 satoshis is 226 bytes: its fee is 22600 at 100
-- satoshis a byte, and 22826 at 101. The sweep of the coin of 30000 of the
-- old key is 192 bytes: its fee is 19392 at 101, which leaves 10608 for the
-- destination. Where nothing is typed, a question would cancel the command.
highFeeSpec :: Spec
highFeeSpec =
  describe "A fee rate above 100 satoshis per virtual byte" $ do
    it "is not asked about at 100, the highest rate taken without asking" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "100"] []
        let summary = txInfoSummary prepared
        (summaryFee summary, feeRateText summary) `shouldBe` (22600, "100")

    it "is asked about by preparetx on stderr" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "101"] ["y"]
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf highFeeQuestion

    it "is taken by preparetx when the user answers yes" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "101"] ["y"]
        let summary = txInfoSummary prepared
        (summaryFee summary, feeRateText summary) `shouldBe` (22826, "101")

    it "makes preparetx prepare nothing when the user answers anything else" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "101"] ["n"])
          `shouldReturn` Right highFeeRefused
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    it "is taken by preparetx without asking with --yes" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "101", "--yes"] []
        feeRateText (txInfoSummary prepared) `shouldBe` "101"

    -- The high rate of the chain is 118. It is a number of the server,
    -- which hw cannot check, and with --yes nobody reads it before the
    -- payment is signed and sent.
    it "is refused with --yes when it is the rate of a level, with the number to give" $
      withChain feesChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "high", "--yes"] [])
          `shouldReturn` Right "The high rate recent blocks paid, 118 satoshis per virtual byte, is above 100, the most that --yes takes from the server. To pay it, give the number: --fee-rate 118"
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    it "is refused with --yes when the level is typed at the question of the rate" $
      withChain feesChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--yes"] ["high"])
          `shouldReturn` Right "The high rate recent blocks paid, 118 satoshis per virtual byte, is above 100, the most that --yes takes from the server. To pay it, give the number: --fee-rate 118"

    -- The median rate of the chain is 12
    it "leaves --yes taking a level of 100 or less" $
      withChain feesChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "median", "--yes"] []
        feeRateText (txInfoSummary prepared) `shouldBe` "12"

    -- The mnemonic is on the input, and no question is: a script. The
    -- coin of 50000 is still the whole of the portfolio.
    it "makes send --fee-rate high --yes send nothing" $
      withChain feesChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "high", "--yes"] seedOnce)
          `shouldReturn` Right "The high rate recent blocks paid, 118 satoshis per virtual byte, is above 100, the most that --yes takes from the server. To pay it, give the number: --fee-rate 118"
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]

    it "makes sendall --fee-rate high --yes send nothing" $
      withChain feesChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["sendall", textOf (otherAddr 0), "--fee-rate", "high", "--yes"] seedOnce)
          `shouldReturn` Right "The high rate recent blocks paid, 118 satoshis per virtual byte, is above 100, the most that --yes takes from the server. To pay it, give the number: --fee-rate 118"
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]

    -- The payment sent pays 10 satoshis a byte
    it "makes bumpfee --fee-rate high --yes replace nothing" $
      withChain feesChain $ \home _ -> do
        stuck <- sentPayment home
        (errorOf <$> hwJson home ["bumpfee", stuck, "--fee-rate", "high", "--yes"] [])
          `shouldReturn` Right "The high rate recent blocks paid, 118 satoshis per virtual byte, is above 100, the most that --yes takes from the server. To pay it, give the number: --fee-rate 118"

    -- The second output of the block 800001 pays 70000 to the address
    it "makes preparesweep --fee-rate high --yes prepare nothing" $
      withChain feesChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparesweep", "--sweep-from", textOf (otherAddr 1), "--sweep-to", textOf (externalAddr 0), "--fee-rate", "high", "--yes"] [])
          `shouldReturn` Right "The high rate recent blocks paid, 118 satoshis per virtual byte, is above 100, the most that --yes takes from the server. To pay it, give the number: --fee-rate 118"

    -- The keys would be typed for nothing
    it "is asked about by preparesweep before the private keys are typed" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        run <- hw home ["preparesweep", "--key-file", "-", "--sweep-to", textOf (otherAddr 0), "--network", "btc", "--output", home </> "sweep.json", "--fee-rate", "101"] ["n"]
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf highFeeQuestion
        run `shouldSatisfy` printed highFeeRefused
        runErr run `shouldNotSatisfy` Text.isInfixOf "Private keys"
        doesFileExist (home </> "sweep.json") `shouldReturn` False

    it "is taken by preparesweep when the user answers yes" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        keys <- writeKeyFile home
        prepared <- txOf =<< answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (externalAddr 0), "--fee-rate", "101"] ["y"]
        paidToWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 10608)]

    it "is taken by preparesweep without asking with --yes" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        keys <- writeKeyFile home
        prepared <- txOf =<< answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (externalAddr 0), "--fee-rate", "101", "--yes"] []
        paidToWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 10608)]

{- Coin control -}

-- A payment of 20000 from the coin of 50000 makes one input and two
-- outputs, 226 bytes: a fee of 2260, and 27740 of change. Sending all of the
-- coin of 50000 makes 192 bytes: a fee of 1920, and 48080 for the address.
coinControlSpec :: Spec
coinControlSpec =
  describe "Coin control" $ do
    -- The coin of 50000 at /0/0 pays 20000: a fee of 2260, and 27740 of
    -- change
    it "spends the coin --coin names by its short id" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", shortCoinArg twoAddressesTx 0, "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 50000)]

    it "spends the coins at the address of --spend-from, and only them" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        prepared <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (externalAddr 0), "--fee-rate", "10"] []
        paidToWallet <$> txOf prepared `shouldReturn` Map.fromList [(internalAddr 0, 27740)]
        leftOf prepared `shouldBe` Right []

    -- The choosers add up. --coin names the coin of 30000 at /0/1, and
    -- --spend-from the address /0/0, which holds the coin of 50000. Either
    -- coin would cover 20000, yet both are spent.
    it "spends the coins of --coin and those at the --spend-from address together" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", shortCoinArg twoAddressesTx 1, "--spend-from", textOf (externalAddr 0), "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 50000), (externalAddr 1, 30000)]

    -- A filter narrows the coins chosen, and adds none. Both coins are
    -- bip44, and --spend-from names /0/1, which holds the coin of 30000.
    -- The coin of 50000 at /0/0 is of the type --coin-type keeps, but it
    -- was not chosen.
    it "spends only the coins at the --spend-from address under --coin-type of their type, not every coin of that type" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin-type", "bip44", "--spend-from", textOf (externalAddr 1), "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 1, 30000)]

    -- Both coins at the address, 80000: two inputs and two outputs make 374
    -- bytes, a fee of 3740, and 56260 of change. Smallest first would spend
    -- the coin of 30000 alone.
    it "spends every coin at the --spend-from address, whatever --strategy says" $
      withChain (confirmedChain twoCoinsTx) $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (externalAddr 0), "--strategy", "smallest-first", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 80000)]
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 56260)]

    -- The coin of 30000 pays 20000 alone: 226 bytes, a fee of 2260, and
    -- 7740 of change. The coin of 50000 stays, and is not listed.
    it "spends only what the payment needs among them with --select, as --strategy says" $
      withChain (confirmedChain twoCoinsTx) $ \home _ -> do
        synced home
        answered <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (externalAddr 0), "--select", "--strategy", "smallest-first", "--fee-rate", "10"] []
        prepared <- txOf answered
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 30000)]
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 7740)]
        leftOf answered `shouldBe` Right []

    -- The coin of 30000 is locked, so smallest first spends the one of
    -- 50000: 27740 of change. The list says why the one of 30000 was not
    -- taken.
    it "lists the chosen coins that cannot be spent with --select too, with why" $
      withChain (confirmedChain twoCoinsTx) $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg twoCoinsTx 1] []
        answered <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (externalAddr 0), "--select", "--strategy", "smallest-first", "--fee-rate", "10"] []
        paidToWallet <$> txOf answered `shouldReturn` Map.fromList [(internalAddr 0, 27740)]
        leftOf answered `shouldBe` Right [(OutPoint (txHash twoCoinsTx) 1, 30000, Locked LockedByUser)]

    it "refuses --select without --coin or --spend-from" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--select", "--fee-rate", "10"] [])
          `shouldReturn` Right "--select needs coins to select among: give --coin, --spend-from or --spend-from-tag"

    -- 1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ is the first receiving address of
    -- the bip44 account of portfolio0 on bch in the legacy form; hw stores
    -- it as bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u. The
    -- default network is btc: the address names the network.
    it "finds the portfolio and the network of a --spend-from address however it is written" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        _ <- answer home ["sync"] []
        prepared <- answer home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--spend-from", "1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ", "--fee-rate", "10"] []
        placeOf prepared `shouldBe` Right (Place mainPortfolioRef (AnyNetwork bch))
        paidToOthers <$> txOf prepared `shouldReturn` Map.fromList [(otherAddr 0, 20000)]

    it "spends the coins chosen that can be spent, and lists the others with why" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg twoAddressesTx 1] []
        prepared <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg twoAddressesTx 0, "--coin", coinArg twoAddressesTx 1, "--fee-rate", "10"] []
        paidToWallet <$> txOf prepared `shouldReturn` Map.fromList [(internalAddr 0, 27740)]
        leftOf prepared `shouldBe` Right [(OutPoint (txHash twoAddressesTx) 1, 30000, Locked LockedByUser)]

    -- 30000 satoshis are 0.0003 bitcoins. The coin is 3 confirmations
    -- deep, its transaction seen at 1700000000, 23:13 in Central Europe.
    it "shows the coins chosen that cannot be spent after the transaction, each as coins shows it, then why it stays" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg twoAddressesTx 1] []
        run <- hwWithEnv [("TZ", centralEurope)] home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg twoAddressesTx 0, "--coin", coinArg twoAddressesTx 1, "--fee-rate", "10"] []
        let (transaction, staying) = Text.breakOn "1 of the coins chosen is not spent:" (runOut run)
        transaction `shouldSatisfy` Text.isInfixOf "NoSigHash"
        staying
          `shouldSatisfy` Text.isInfixOf
            ( "\n"
                <> Text.pack (shortCoinArg twoAddressesTx 1)
                <> "  14 Nov 2023 23:13      0.00030000 btc  locked by you, 3 confirmations\n"
                <> "  at 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  bip44/0/1\n"
                <> "  you locked it\n"
            )

    it "prepares nothing when none of the coins chosen can be spent, and tells why" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg twoAddressesTx 1] []
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg twoAddressesTx 1, "--fee-rate", "10"] [])
          `shouldReturn` Right ("None of the coins chosen can be spent now: " <> Text.pack (coinArg twoAddressesTx 1) <> ", you locked it")
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- The coin of 50000 is locked, and the coin of 30000 cannot pay
    -- 40000 alone
    it "is refused with the chosen coins it cannot spend and why, when the others do not cover it" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg twoAddressesTx 0] []
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0004", "--coin", coinArg twoAddressesTx 0, "--coin", coinArg twoAddressesTx 1, "--fee-rate", "10"] [])
          `shouldReturn` Right ("The chosen coins do not cover the amount and the fee: the payment sends 0.00040000 btc, and the chosen coins it may spend hold 0.00030000 btc. Other chosen coins cannot be spent now: " <> Text.pack (coinArg twoAddressesTx 0) <> ", you locked it")

    -- The coin chosen holds 30000, and the payment sends 40000: the
    -- refusal shows both, as the refusal of a payment without coin
    -- control does
    it "is refused with what it sends and what the chosen coins hold, when they do not cover it" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0004", "--coin", coinArg twoAddressesTx 1, "--fee-rate", "10"] [])
          `shouldReturn` Right "The chosen coins do not cover the amount and the fee: the payment sends 0.00040000 btc, and the chosen coins it may spend hold 0.00030000 btc"

    -- The coin chosen holds the 30000 that the payment sends, and
    -- nothing for the fee
    it "is told how to take the fee out of the amount, when the chosen coins hold the amount alone" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0003", "--coin", coinArg twoAddressesTx 1, "--fee-rate", "10"] [])
          `shouldReturn` Right "The chosen coins do not cover the amount and the fee: the payment sends 0.00030000 btc, and the chosen coins it may spend hold 0.00030000 btc. To take the fee out of the amount, give --recipients-pay, or send everything with sendall"

    it "is refused a --spend-from address that is not in the portfolio" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (otherAddr 1), "--fee-rate", "10"] [])
          `shouldReturn` Right "The address 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ is not in portfolio0 of wallet0 on btc"

    -- The payment of the wallet in block 800001, a94ab55b, spent the coin
    -- of the payment to the wallet, a16ab47f:0
    it "is refused a --coin that was spent, with the transaction that spent it" $
      withChain spentChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", "a16ab47f:0", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coin a16ab47f:0 was spent by the transaction a94ab55b. hw show a94ab55b shows it"

    -- The txid of fakeTxHash 9 starts with 00000000
    it "is refused a --coin the wallet does not have, with the same words for its full txid and its short id" $
      withChain paidChain $ \home _ -> do
        synced home
        let unknown = Text.unpack (txHashToHex (fakeTxHash 9)) <> ":0"
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", unknown, "--fee-rate", "10"] [])
          `shouldReturn` Right ("The wallet has no coin " <> Text.pack unknown)
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", "00000000:0", "--fee-rate", "10"] [])
          `shouldReturn` Right "The wallet has no coin 00000000:0"

    it "lists nothing left in the portfolio without coin control" $
      withChain paidChain $ \home _ -> do
        synced home
        (leftOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []) `shouldReturn` Right []

    it "makes preparesendall send the coins at --spend-from, listing the others as not chosen" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        sendAll <- answer home ["preparesendall", textOf (otherAddr 0), "--spend-from", textOf (externalAddr 0), "--fee-rate", "10"] []
        paidToOthers <$> txOf sendAll `shouldReturn` Map.fromList [(otherAddr 0, 48080)]
        leftOf sendAll `shouldBe` Right [(OutPoint (txHash twoAddressesTx) 1, 30000, NotGiven)]

    -- bip44/0/0 is 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, which holds the coin
    -- of 50000; the coin of 30000 is at bip44/0/1
    it "spends the coins at the address at a --spend-from path, and only them" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", "bip44/0/0", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 50000)]

    -- The payment sent left 50000 - 20000 - 2260 = 27740 at the change
    -- address bip44/1/0, mined since
    it "spends the coins at the change address at a --spend-from path" $
      withChain paidChain $ \home chain -> do
        _ <- sentPayment home
        modifyIORef chain mine
        _ <- answer home ["sync"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--spend-from", "bip44/1/0", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 27740)]

    -- The portfolio has an address at bip44/0/0 on bch alone, and the
    -- default network is btc
    it "pays on the only network where the portfolio has an address at the --spend-from path" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        _ <- answer home ["sync"] []
        prepared <- answer home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--spend-from", "bip44/0/0", "--fee-rate", "10"] []
        placeOf prepared `shouldBe` Right (Place mainPortfolioRef (AnyNetwork bch))

    -- The portfolio has an address at bip44/0/0 on btc and on btctest
    it "pays on the default network when the portfolio has an address at the --spend-from path on several, the default one among them" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive", "--network", "btctest"] []
        prepared <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", "bip44/0/0", "--fee-rate", "10"] []
        placeOf prepared `shouldBe` Right (Place mainPortfolioRef (AnyNetwork btc))

    it "is refused a --spend-from path the portfolio has no address at on the network of the payment" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", "bip44/0/5", "--fee-rate", "10"] [])
          `shouldReturn` Right "portfolio0 of wallet0 on btc has no address at bip44/0/5"

    -- The coin of 50000 at bip44/0/0, one input and one output: 192 bytes,
    -- a fee of 1920, and 50000 - 1920 = 48080 sent
    it "makes preparesendall send the coins at a --spend-from path" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        sendAll <- answer home ["preparesendall", textOf (otherAddr 0), "--spend-from", "bip44/0/0", "--fee-rate", "10"] []
        paidToOthers <$> txOf sendAll `shouldReturn` Map.fromList [(otherAddr 0, 48080)]

{- The coins of both types of a portfolio -}

-- The coins of 'bothTypesTx': 50000 at the first receiving address of the
-- bip44 account of portfolio0 on btc, a P2PKH input of 148 bytes, and
-- 30000 at the first receiving address of its bip84 account, a P2WPKH
-- input of 68 virtual bytes. A transaction with a SegWit input has 10.5
-- virtual bytes of its own, where one without has 10. A P2PKH output, to
-- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU or to bip44 change, is 34 bytes, and
-- a P2WPKH output, to bip84 change, 31.
--
-- A payment of 60000 needs both coins, 80000. With bip44 change: 10.5 +
-- 148 + 68 + 34 + 34 = 294.5, so 295 virtual bytes, a fee of 2950 at 10
-- satoshis a virtual byte, and 80000 - 60000 - 2950 = 17050 of change.
bothTypesSpec :: Spec
bothTypesSpec =
  describe "A payment from the bip44 and the bip84 coins of a portfolio" $ do
    it "spends coins of both accounts in one transaction" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 50000), (segwitExternalAddr 0, 30000)]

    it "pays the fee of each input at its own size, the bip84 one less than the bip44 one" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--fee-rate", "10"] []
        let summary = txInfoSummary prepared
        (summaryFee summary, summarySize summary) `shouldBe` (2950, 295)
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 17050)]

    -- The inputs are compared sorted: their order is drawn at random
    it "is signed with the mnemonic typed once, for both accounts, and sent" $
      withChain (confirmedChain bothTypesTx) $ \home chain -> do
        syncedBothTypes home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--fee-rate", "10"] []
        signed <- txOf =<< answer home ["signtx", nosig] seedOnce
        pendingState signed `shouldBe` Just (True, False)
        _ <- answer home ["broadcast", nosig, "--yes"] []
        published <- inMempool <$> readIORef chain
        ((\(spent, paid) -> (sort spent, paid)) . spendsAndPays <$> published)
          `shouldBe` [(sort [OutPoint (txHash bothTypesTx) 0, OutPoint (txHash bothTypesTx) 1], [(17050, Right (internalAddr 0)), (60000, Right (otherAddr 0))])]

    it "leaves the change once mined, which the portfolio can spend" $
      withChain (confirmedChain bothTypesTx) $ \home chain -> do
        syncedBothTypes home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--fee-rate", "10"] []
        _ <- answer home ["signtx", nosig] seedOnce
        _ <- answer home ["broadcast", nosig, "--yes"] []
        modifyIORef chain mine
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 17050)]

    -- 10.5 + 68 + 34 + 31 = 143.5, so 144 virtual bytes, a fee of 1440, and
    -- 30000 - 20000 - 1440 = 8560 of change, bip84 as the coin
    it "spends the bip84 coins alone with --coin-type bip84" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin-type", "bip84", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(segwitExternalAddr 0, 30000)]
        paidToWallet prepared `shouldBe` Map.fromList [(segwitInternalAddr 0, 8560)]

    -- 10 + 148 + 34 + 34 = 226 bytes, a fee of 2260, and 50000 - 20000 -
    -- 2260 = 27740 of change, bip44 as the coin
    it "spends the bip44 coins alone with --coin-type bip44" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin-type", "bip44", "--fee-rate", "10"] []
        spentFromWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 50000)]
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 27740)]

    -- The bip84 coin holds 30000: both coins would cover 40000
    it "is refused with --coin-type when the coins of that type do not cover it" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0004", "--coin-type", "bip84", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00040000 btc, and the coins it may spend hold 0.00030000 btc"

    it "refuses a coin of the other type chosen with --coin under --coin-type, naming it" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg bothTypesTx 0, "--coin-type", "bip84", "--fee-rate", "10"] [])
          `shouldReturn` Right ("The coin " <> Text.pack (shortCoinArg bothTypesTx 0) <> " is a bip44 coin, and --coin-type bip84 spends bip84 coins only")

{- The type of the change -}

-- | A coin of 50000 satoshis at the first receiving address of the bip84
-- account of portfolio0 on btc, bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc
segwitPayment :: Tx 'Btc
segwitPayment = fundingTx 11 [(segwitExternalAddr 0, 50000)]

-- The rule of the specification: the type --change-type names; else the
-- type of the coins spent, when they are all of one type; else, for coins
-- of both types, the default-type of the configuration file; else bip44.
-- The sizes are those above.
changeTypeSpec :: Spec
changeTypeSpec =
  describe "The type of the change of preparetx" $ do
    -- 10 + 148 + 34 + 31 = 223 bytes, a fee of 2230, and 50000 - 20000 -
    -- 2230 = 27770 of change
    it "is the type --change-type names, bip84 for a payment of bip44 coins" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-type", "bip84", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(segwitInternalAddr 0, 27770)]

    -- 10.5 + 68 + 34 + 34 = 146.5, so 147 virtual bytes, a fee of 1470,
    -- and 50000 - 20000 - 1470 = 28530 of change
    it "is the type --change-type names, bip44 for a payment of bip84 coins" $
      withChain (confirmedChain segwitPayment) $ \home _ -> do
        syncedBothTypes home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-type", "bip44", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 28530)]

    -- 10.5 + 68 + 34 + 31 = 143.5, so 144 virtual bytes, a fee of 1440, and
    -- 50000 - 20000 - 1440 = 28560 of change
    it "is bip84 for a payment of bip84 coins alone" $
      withChain (confirmedChain segwitPayment) $ \home _ -> do
        syncedBothTypes home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(segwitInternalAddr 0, 28560)]

    it "is the type of the coins spent, bip44, though the default-type of the configuration file is bip84" $
      withChain paidChain $ \home _ -> do
        synced home
        setConfigKey home "default-type" (Toml.Text "bip84")
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 27740)]

    -- Smallest first spends the coin of 30000 alone, a bip84 coin: 144
    -- virtual bytes, a fee of 1440, and 30000 - 20000 - 1440 = 8560 of
    -- change. Largest first spends the coin of 50000 alone, a bip44 coin:
    -- 226 bytes, a fee of 2260, and 27740 of change. Each payment is
    -- deleted, which frees its coin for the next.
    it "is the type of the coins the selection spends, among coins of both types" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        forM_ [("smallest-first", segwitInternalAddr 0, 8560), ("largest-first", internalAddr 0, 27740)] $ \(strategy, change, amount) -> do
          prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--strategy", strategy, "--fee-rate", "10"] []
          paidToWallet prepared `shouldBe` Map.fromList [(change, amount)]
          nosig <- nosigOf prepared
          void $ answer home ["deletetx", nosig, "--yes"] []

    -- 10.5 + 148 + 68 + 34 + 31 = 291.5, so 292 virtual bytes, a fee of
    -- 2920, and 80000 - 60000 - 2920 = 17080 of change
    it "is the default-type of the configuration file for coins of both types, bip84" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        setConfigKey home "default-type" (Toml.Text "bip84")
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(segwitInternalAddr 0, 17080)]

    -- 295 virtual bytes, a fee of 2950, and 17050 of change, as above
    it "is bip44 for coins of both types when the configuration file names no default-type" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 17050)]

{- The change sent back -}

-- A payment of 20000 from the coin of 50000 makes one input and two P2PKH
-- outputs, 226 bytes: a fee of 2260 at 10 satoshis a byte, and 50000 -
-- 20000 - 2260 = 27740 of change. With a P2WPKH output for the change, 10
-- + 148 + 34 + 31 = 223 bytes: a fee of 2230, and 27770 of change.
changeBackSpec :: Spec
changeBackSpec = do
  describe "The change of preparetx sent back with --change-back" $ do
    it "goes to the address it names, one the payment spends from" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (externalAddr 0), "--change-back", textOf (externalAddr 0), "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 27740)]

    -- receive hands out /0/1 after the /0/0 the payment spends from
    it "goes to the receiving address of the portfolio it names, which the payment does not spend from" $
      withChain paidChain $ \home _ -> do
        synced home
        second <- receiveWith home []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", second, "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(externalAddr 1, 27740)]

    it "goes to a bip84 address of the portfolio it names, with the size of that type" $
      withChain paidChain $ \home _ -> do
        synced home
        segwit <- receiveWith home ["--type", "bip84"]
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", segwit, "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(segwitExternalAddr 0, 27770)]
        summarySize (txInfoSummary prepared) `shouldBe` 223

    -- The payment sent left 27740 at the change address /1/0, mined since.
    -- Paying 10000 of it: 226 bytes, a fee of 2260, and 27740 - 10000 -
    -- 2260 = 15480 of change.
    it "goes to a used change address it names" $
      withChain paidChain $ \home chain -> do
        _ <- sentPayment home
        modifyIORef chain mine
        _ <- answer home ["sync"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--change-back", textOf (internalAddr 0), "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 15480)]

    -- The first payment, from the coin at /0/0, takes the change address
    -- /1/0. The second spends the coin of 30000 at /0/1: 30000 - 10000 -
    -- 2260 = 17740 of change.
    it "goes to the change address of another pending transaction it names" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (externalAddr 0), "--fee-rate", "10"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--spend-from", textOf (externalAddr 1), "--change-back", textOf (internalAddr 0), "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 17740)]

    it "is refused an address outside the wallet, and nothing is prepared" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", textOf (otherAddr 1), "--fee-rate", "10"] [])
          `shouldReturn` Right "The change can only go back to an address of portfolio0 of wallet0 on btc, and 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ is not one"
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is the first receiving address of
    -- portfolio1, which receive handed out
    it "is refused an address of another portfolio of the wallet" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", textOf account1Addr, "--fee-rate", "10"] [])
          `shouldReturn` Right "The change can only go back to an address of portfolio0 of wallet0 on btc, and 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not one"

    -- 1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ is the first receiving address of
    -- portfolio0 on bch, in the legacy form, which btc reads too
    it "is refused an address of the portfolio on another network than the payment's" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive", "--network", "bch"] []
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", "1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ", "--fee-rate", "10"] [])
          `shouldReturn` Right "The change can only go back to an address of portfolio0 of wallet0 on btc, and 1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ is not one"

    it "is refused with --change-type, since the address has a type" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", textOf (externalAddr 0), "--change-type", "bip84", "--fee-rate", "10"] [])
          `shouldReturn` Right "--change-back ADDRESS names the address of the change, which has a type: it takes no --change-type. --change-back largest and smallest do."

    -- The coins of 50000 at /0/0 and 30000 at /0/1 pay 60000 together: 374
    -- bytes, a fee of 3740, and 80000 - 60000 - 3740 = 16260 of change
    it "goes back to the address of the largest coin the payment spends, with largest" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--change-back", "largest", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 16260)]

    -- The same payment. The smallest coin spent is the one of 30000, at
    -- /0/1.
    it "goes back to the address of the smallest coin the payment spends, with smallest" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--change-back", "smallest", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(externalAddr 1, 16260)]

    -- The payment sent left 27740 at the change address /1/0, mined since,
    -- and it is the only coin. Paying 10000 of it: 27740 - 10000 - 2260 =
    -- 15480 of change.
    it "goes back with largest to the used change address of the coin spent" $
      withChain paidChain $ \home chain -> do
        _ <- sentPayment home
        modifyIORef chain mine
        _ <- answer home ["sync"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--change-back", "largest", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 15480)]

    -- The bip44 coin of 50000 and the bip84 coin of 30000 pay 60000
    -- together. With a P2WPKH change output: 292 virtual bytes, a fee of
    -- 2920, and 80000 - 60000 - 2920 = 17080 of change.
    it "goes back with largest to the largest coin of the type --change-type asks for, though a coin of the other type is larger" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0006", "--change-back", "largest", "--change-type", "bip84", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(segwitExternalAddr 0, 17080)]

    -- The paid chain holds one bip44 coin
    it "is refused with largest when the payment spends no coin of the type --change-type asks for, and nothing is prepared" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", "largest", "--change-type", "bip84", "--fee-rate", "10"] [])
          `shouldReturn` Right "The payment spends no bip84 coin, so --change-back largest has no address of the type --change-type asks for. Add --coin-type bip84 to spend only bip84 coins, or leave out --change-type."
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- receive hands out bip44/0/1, 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg
    it "goes to the receiving address at the path it names" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", "bip44/0/1", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(externalAddr 1, 27740)]

    -- The payment sent left 27740 at the change address bip44/1/0, mined
    -- since. Paying 10000 of it: 27740 - 10000 - 2260 = 15480 of change.
    it "goes to the used change address at the path it names" $
      withChain paidChain $ \home chain -> do
        _ <- sentPayment home
        modifyIORef chain mine
        _ <- answer home ["sync"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--change-back", "bip44/1/0", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 15480)]

    -- The bip84 account took no change address yet
    it "is refused a path the portfolio has no address at on the network of the payment" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", "bip84/1/0", "--fee-rate", "10"] [])
          `shouldReturn` Right "The change can only go back to an address of portfolio0 of wallet0 on btc, and it has none at bip84/1/0"

  -- Without --change-back, the change goes to a new change address: one
  -- no pending transaction pays, and that was never used
  describe "The change address preparetx takes" $ do
    it "is not the change address of another pending transaction" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (externalAddr 0), "--fee-rate", "10"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--spend-from", textOf (externalAddr 1), "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 1, 17740)]

    it "is not a change address used before" $
      withChain paidChain $ \home chain -> do
        _ <- sentPayment home
        modifyIORef chain mine
        _ <- answer home ["sync"] []
        prepared <- txOf =<< answer home ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 1, 15480)]

{- Bitcoin Cash -}

-- The payment of 20000 from the coin of 50000 of 'cashCoinTx': 226 bytes,
-- a fee of 2260 at 10 satoshis a byte, and 27740 of change
{- An address paid in several outputs -}

-- | A payment that names an address twice, or whose change goes to an
-- address it pays. The coin of 50000 of the paid chain, at /0/0, pays at
-- 10 satoshis a byte. 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is an address of
-- another wallet, and 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is /0/0.
--
-- 20000 and 10000 to one address, with change: one input and three
-- outputs, 10 + 148 + 3 × 34 = 260 bytes, a fee of 2600.
repeatedAddressSpec :: Spec
repeatedAddressSpec =
  describe "A payment that would pay an address in several outputs" $ do
    it "is refused when an address is given twice, and nothing is prepared" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", fixedTo (otherAddr 0) "0.0001", "--fee-rate", "10"] [])
          `shouldReturn` Right (givenTwice "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU")
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- No fee rate is given and nothing is typed: a question asked first
    -- would end the command on an input that ended
    it "is refused for an address given twice before the fee rate is asked" $
      withChain feesChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", fixedTo (otherAddr 0) "0.0001"] [])
          `shouldReturn` Right (givenTwice "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU")

    it "is prepared with --repeat-address, and shown with a line for each output" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", fixedTo (otherAddr 0) "0.0001", "--repeat-address", "--fee-rate", "10"] []
        shownAfter "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" (runOut run) `shouldBe` ["0.00010000 btc", "0.00020000 btc"]
        runOut run `shouldSatisfy` Text.isInfixOf "  Fee      : 0.00002600 btc, 10 sat/vB\n"

    it "is shown by signtx with a line for each output, before the mnemonic" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", fixedTo (otherAddr 0) "0.0001", "--repeat-address", "--fee-rate", "10"] []
        run <- hw home ["signtx", nosig] seedOnce
        let beforeMnemonic = fst (Text.breakOn "Mnemonic" (runErr run))
        shownAfter "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" beforeMnemonic `shouldBe` ["0.00010000 btc", "0.00020000 btc"]

    -- The wallet deleted the payment after writing its file, as a second
    -- computer with the same wallet never held it
    it "is shown with a line for each output when it is read from a file" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", fixedTo (otherAddr 0) "0.0001", "--repeat-address", "--output", home </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer home ["deletetx", nosig, "--yes"] []
        run <- hw home ["show", home </> "unsigned.psbt"] []
        shownAfter "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" (runOut run) `shouldBe` ["0.00010000 btc", "0.00020000 btc"]

    -- 20000 and 10000 to /0/0, the address the coin of 50000 is at, which
    -- the view also lists under From
    it "is shown with a line for each output to an address of the wallet, by signtx reading its file, and is signed" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (externalAddr 0) "0.0002", fixedTo (externalAddr 0) "0.0001", "--repeat-address", "--output", home </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer home ["deletetx", nosig, "--yes"] []
        run <- hw home ["signtx", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"] seedOnce
        let beforeMnemonic = fst (Text.breakOn "Mnemonic" (runErr run))
        [paid | paid <- shownAfter "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj" beforeMnemonic, not ("0.00050000 btc" `Text.isPrefixOf` paid)]
          `shouldBe` ["0.00010000 btc  bip44/0/0", "0.00020000 btc  bip44/0/0"]
        doesFileExist (home </> "signed.psbt") `shouldReturn` True

    -- The command that sends syncs the wallet, so the payment is in the
    -- history, as the store reports it
    it "is listed in the history with a line for each output, once it is sent" $
      withChain paidChain $ \home _ -> do
        synced home
        txid <- txidOf =<< txOf =<< answer home ["send", fixedTo (otherAddr 0) "0.0002", fixedTo (otherAddr 0) "0.0001", "--repeat-address", "--fee-rate", "10"] seedOnce
        sent <- latestTx home
        (sort <$> summaryRepeatedOutputs (txInfoSummary sent)) `shouldBe` Map.fromList [(otherAddr 0, [10000, 20000])]
        paidToOthers sent `shouldBe` Map.fromList [(otherAddr 0, 30000)]
        run <- hw home ["show", txid] []
        shownAfter "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" (runOut run) `shouldBe` ["0.00010000 btc", "0.00020000 btc"]

    it "is refused when its change goes back to an address it pays, and nothing is prepared" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (externalAddr 0) "0.0002", "--change-back", textOf (externalAddr 0), "--fee-rate", "10"] [])
          `shouldReturn` Right "The change goes to the address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, which the payment also pays. To pay it in several outputs, each a coin of its own, add --repeat-address."
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- 20000 to /0/0 and the change of 27740 back to /0/0, each on a line
    it "pays an address and sends its change back to it with --repeat-address, each in an output of its own" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (externalAddr 0) "0.0002", "--change-back", textOf (externalAddr 0), "--repeat-address", "--fee-rate", "10"] []
        [paid | paid <- shownAfter "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj" (runOut run), not ("0.00050000 btc" `Text.isPrefixOf` paid)]
          `shouldBe` ["0.00020000 btc  bip44/0/0", "0.00027740 btc  bip44/0/0"]

    -- The coin of 50000 pays 48080 and the fee of one input and one
    -- output, 192 bytes × 10 = 1920: nothing is left for change
    it "is not refused for --change-back to an address it pays when it has no change" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- txOf =<< answer home ["preparetx", fixedTo (externalAddr 0) "0.0004808", "--change-back", textOf (externalAddr 0), "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(externalAddr 0, 48080)]
        summaryRepeatedOutputs (txInfoSummary prepared) `shouldBe` Map.empty

bitcoinCashSpec :: Spec
bitcoinCashSpec =
  describe "A payment on Bitcoin Cash" $ do
    let cashSynced home = do
          newTestPortfolio home
          _ <- answer home ["receive", "--network", "bch"] []
          void $ answer home ["sync"] []
    it "sends its change to the bip44 account of the portfolio there" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        prepared <- answer home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] []
        placeOf prepared `shouldBe` Right (Place mainPortfolioRef (AnyNetwork bch))
        paidToWallet <$> txOf prepared `shouldReturn` Map.fromList [(cashChangeAddr, 27740)]

    it "sends its change to a bip44 address, though the default-type of the configuration file is bip84" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        setConfigKey home "default-type" (Toml.Text "bip84")
        prepared <- txOf =<< answer home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] []
        paidToWallet prepared `shouldBe` Map.fromList [(cashChangeAddr, 27740)]

    -- 20000 and the fee of 2260 leave the portfolio: 22260. The
    -- configuration says nothing of the unit, so it is btc, which stands
    -- for whole coins on every network.
    it "shows its amounts in bch, with the unit of the configuration file left at btc" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        run <- hw home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] []
        run `shouldSatisfy` printed "-0.00022260 bch"
        run `shouldNotSatisfy` printed " btc"

    it "takes its amount in bch, typed after the amount or named by --unit" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        forM_ [("0.0002bch", []), ("0.0002", ["--unit", "bch"]), ("20000", ["--unit", "sat"])] $ \(amount, unit) -> do
          prepared <- txOf =<< answer home (["preparetx", cashFixedTo (otherAddr 0) amount, "--network", "bch", "--fee-rate", "10"] <> unit) []
          paidToOthers prepared `shouldBe` Map.fromList [(otherAddr 0, 20000)]
          nosig <- nosigOf prepared
          void $ answer home ["deletetx", nosig, "--yes"] []

    -- No payment is replaced on Bitcoin Cash, and a node drops one as on
    -- Bitcoin. The payment of 20000 spends the coin of 50000.
    it "is pending again, as signed and sent, once a sync saw it, the network forgot it and the next sync found it gone" $
      withChain (confirmedChain cashCoinTx) $ \home chain -> do
        cashSynced home
        _ <- answer home ["send", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] seedOnce
        modifyIORef chain withoutMempool
        _ <- answer home ["sync"] []
        onePendingState home `shouldReturn` Just (True, True)

    it "holds its coin while it is pending again, when the server refuses it" $
      withChainNotPublishingAgain (NotPublished "bad-txns-inputs-missingorspent") (confirmedChain cashCoinTx) $ \home chain -> do
        cashSynced home
        _ <- answer home ["send", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] seedOnce
        _ <- answer home ["sync"] []
        modifyIORef chain withoutMempool
        (spendableOn (AnyNetwork bch) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 0)]

    -- The example of the CashAddr specification, in its legacy form
    -- 1BpEi6…, which is a valid address of Bitcoin too, and does not say
    -- which chain the payee uses (finding PAY-04 of the usability review)
    it "is refused a recipient in the legacy form, with the CashAddr form to give" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        (errorOf <$> hwJson home ["preparetx", "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu:0.0002", "--network", "bch", "--fee-rate", "10"] [])
          `shouldReturn` Right "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu is a legacy address, which is valid on btc too. To pay it on btc, give --network btc. To pay it on bch, give its CashAddr form: bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"

    -- The portfolio holds a coin of 50000. ADDRESS:1000 asks for 1000
    -- bitcoins, as the unit of the command is btc.
    it "is refused with what it sends, in the unit of the command, and what the coins it may spend hold" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "1000", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 1000.00000000 btc, and the coins it may spend hold 0.00050000 btc"

    -- The coin of 50000 is the whole amount, and leaves nothing for the fee
    it "is refused with the two ways to pay the fee from the amount, when the coins hold the amount and not the fee" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0005", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00050000 btc, and the coins it may spend hold 0.00050000 btc. To take the fee out of the amount, give --recipients-pay, or send everything with sendall"

    -- The default network is btc, and the only coin of the wallet is on
    -- bch: the coin sets the network of the payment, which nothing typed
    -- names. The address is the example of BIP 173, on btc.
    it "is refused an address of the default network, when --coin chose another network, naming the network of the payment and why" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        (errorOf <$> hwJson home ["preparetx", "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4:0.0002", "--coin", coinArg cashCoinTx 0, "--fee-rate", "10"] [])
          `shouldReturn` Right "The address bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4 is not valid on bch. The payment is on bch, the network of the coins, addresses or tags given"

    -- The default network is btc: the coin sets the network
    it "is refused an address of the default network when it pays everything, if --coin chose another network, naming the network of the payment and why" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        (errorOf <$> hwJson home ["preparesendall", "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4", "--coin", coinArg cashCoinTx 0, "--fee-rate", "10"] [])
          `shouldReturn` Right "The address bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4 is not valid on bch. The payment is on bch, the network of the coins, addresses or tags given"

    it "is refused the same way when it pays everything to a recipient in the legacy form" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        (errorOf <$> hwJson home ["preparesendall", "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu", "--network", "bch", "--fee-rate", "10"] [])
          `shouldReturn` Right "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu is a legacy address, which is valid on btc too. To pay it on btc, give --network btc. To pay it on bch, give its CashAddr form: bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"

    -- The user checks the address before signing: it must be the text
    -- the payee gave
    it "shows the address of a recipient as it was typed, in the CashAddr form" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        run <- hw home ["preparetx", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a:0.0002", "--network", "bch", "--fee-rate", "10"] []
        run `shouldSatisfy` printed "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"

    -- The unit says that the user means to pay bitcoins
    it "is refused an amount typed in btc" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        (errorOf <$> hwJson home ["preparetx", cashFixedTo (otherAddr 0) "0.0002btc", "--network", "bch", "--fee-rate", "10"] [])
          `shouldReturn` Right "The amount 0.0002btc is in btc, the unit of Bitcoin, and the network is bch: give it in bch, bit or sat"

    it "is refused --unit btc" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        (errorOf <$> hwJson home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10", "--unit", "btc"] [])
          `shouldReturn` Right "The unit btc, given with --unit, is the unit of Bitcoin, and the network is bch: give --unit bch, bit or sat"

    -- A wallet with both chains has one configuration file
    it "is prepared when the configuration file says btc, which is one unit for every network" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        setUnit home "btc"
        prepared <- txOf =<< answer home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] []
        paidToOthers prepared `shouldBe` Map.fromList [(otherAddr 0, 20000)]

    -- A command that reads no amount takes btc and bch alike, for whole
    -- coins: only a payment holds --unit against its network
    it "leaves a coin that balances shows in bch, whichever of btc and bch --unit names" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        forM_ ["btc", "bch"] $ \unit -> do
          run <- hw home ["balances", "--network", "bch", "--unit", unit] []
          run `shouldSatisfy` printed "total 0.00050000 bch, spendable 0.00050000 bch"

    it "refuses bip84 for its change or its coins, which Bitcoin Cash does not have" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashSynced home
        forM_ ["--change-type", "--coin-type"] $ \option ->
          (errorOf <$> hwJson home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", option, "bip84", "--fee-rate", "10"] [])
            `shouldReturn` Right "A bip84 account needs SegWit, which bch does not have"

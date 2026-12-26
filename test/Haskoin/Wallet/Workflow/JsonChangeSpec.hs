{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The change of a transaction in an answer with --json: the key
-- "change" of each address of the portfolio that the transaction pays,
-- under "myoutputs". A program that draws a transaction from the JSON, as
-- the desktop app does, lists the change apart from the addresses paid by
-- that key alone. So it must say what the screen says, for a transaction
-- that is pending as for one in the history, from the side of each
-- portfolio.
--
-- Each test names the outputs of its transaction and states what the key
-- says of each address of the portfolio: the address, what it receives,
-- and true or false ('ownOutputsIn'). The addresses of the test wallet:
--
-- * 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is \/0\/0 of portfolio0, which holds
--   the coin of 50000 that each transaction spends
-- * 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg is \/0\/1 of portfolio0
-- * 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn is \/1\/0 of portfolio0, its first
--   change address
-- * 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is \/0\/0 of portfolio1
-- * 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is of another wallet
module Haskoin.Wallet.Workflow.JsonChangeSpec (spec) where

import qualified Data.Bytewise.Json as Json
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Keys (legacyPath)
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.SignData (TxSignData (..), noLabel)
import Haskoin.Wallet.Workflow.TestUtils
import Numeric.Natural (Natural)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  transferSpec
  shapesSpec
  commandsSpec
  screenSpec

-- | What the answer of a command says of the addresses of the portfolio
-- that its transactions pay ('ownOutputsIn')
ownOutputsOf :: FilePath -> [String] -> [Text] -> IO [[(Text, Natural, Maybe Bool)]]
ownOutputsOf home args typed = ownOutputsIn <$> hwJsonValue home args typed

-- | What show says, with --json, of the transaction that spends the coin
-- of 50000 at \/0\/0 and pays the outputs given, once a block holds it, in
-- a home with portfolio0 alone
shownSpending :: [(Address 'Btc, Natural)] -> IO [[(Text, Natural, Maybe Bool)]]
shownSpending outputs =
  withChain (chainSpending outputs) $ \home _ -> do
    synced home
    ownOutputsOf home ["show", txidArg (spendingTx [(txHash payment, 0)] outputs)] []

-- | The payment of 'paymentToPortfolio1' as a file that is not signed:
-- portfolio0 spends its coin of 50000 at \/0\/0, pays 40000 to \/0\/0 of
-- portfolio1 and takes 9000 back at \/1\/0, its change address
transferFile :: TxSignData 'Btc
transferFile =
  TxSignData paymentToPortfolio1 [payment] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath (Deriv :/ idx 1 :/ idx 0)] Nothing Nothing [] noLabel

-- | A home with portfolio0 and portfolio1, synced before the payment
-- between them, which portfolio0 holds as a pending transaction, imported
-- from its file: its nosigHash
transferPending :: FilePath -> IO String
transferPending home = do
  syncedTwoPortfolios home
  writeTxFile (home </> "transfer.psbt") transferFile
  nosigOf =<< txOf =<< answer home ["importtx", home </> "transfer.psbt"] []

-- The request of the desktop app: portfolio0 spends 50000, pays 40000 to
-- portfolio1 and a fee of 1000, and gets 50000 - 40000 - 1000 = 9000 back.
transferSpec :: Spec
transferSpec =
  describe "A payment of 40000 from portfolio0 to portfolio1 that returns 9000, with --json" $ do
    -- txs lists the payment first, then the 50000 that portfolio0 received
    -- before it
    it "says true for the 9000 returned, in the history of the payer, and false for the 50000 it received before" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        ownOutputsOf home ["txs"] []
          `shouldReturn` [ [("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True)],
                           [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 50000, Just False)]
                         ]

    -- The 9000 are an output to others for the receiver: its "myoutputs"
    -- does not hold them
    it "says false for the 40000 received, in the history of the receiver, and nothing of the 9000 of the payer" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        ownOutputsOf home ["txs"] []
          `shouldReturn` [[("17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", 40000, Just False)]]

    -- show answers in the order of the portfolios: the view of portfolio0,
    -- which pays, then that of portfolio1, which receives
    it "says each of the two in show, which answers with the view of each portfolio" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        ownOutputsOf home ["show", txidArg paymentToPortfolio1] []
          `shouldReturn` [ [("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True)],
                           [("17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", 40000, Just False)]
                         ]

    it "says true for the 9000 returned while the payment is pending, in pendingtxs" $
      withChain paidChain $ \home _ -> do
        _ <- transferPending home
        ownOutputsOf home ["pendingtxs"] []
          `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True)]]

    it "says true for the 9000 returned while the payment is pending, in show" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPending home
        ownOutputsOf home ["show", nosig] []
          `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True)]]

    it "says true for the 9000 returned in the answer of importtx, which holds the payment as pending" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        writeTxFile (home </> "transfer.psbt") transferFile
        ownOutputsOf home ["importtx", home </> "transfer.psbt"] []
          `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True)]]

    it "says true for the 9000 returned in show of the file of the payment" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        writeTxFile (home </> "transfer.psbt") transferFile
        ownOutputsOf home ["show", home </> "transfer.psbt"] []
          `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True)]]

-- Each transaction spends the coin of 50000 at /0/0 and pays a fee of
-- 1000. The rule is that of the screen ("Haskoin.Wallet.Tx.Change"): the
-- change is what a transaction pays a change address of the portfolio, or
-- sends back to an address it spends from, and it is one address at most.
shapesSpec :: Spec
shapesSpec =
  describe "The key change of an address of the portfolio that a transaction pays, with --json" $ do
    -- 10000 to /0/1 and 39000 to /1/0: the larger amount is the change
    it "is true for the change address of a move between two addresses of the portfolio, even when it takes more than the address paid" $
      shownSpending [(externalAddr 1, 10000), (internalAddr 0, 39000)]
        `shouldReturn` [ [ ("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 39000, Just True),
                           ("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", 10000, Just False)
                         ]
                       ]

    -- 40000 to another wallet, and 9000 back to /0/0
    it "is true for the address a payment spends from, when the rest comes back to it" $
      shownSpending [(otherAddr 0, 40000), (externalAddr 0, 9000)]
        `shouldReturn` [[("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 9000, Just True)]]

    -- 30000 to another wallet, 10000 back to /0/0 and 9000 to /1/0
    it "is true for the change address alone when a payment also pays an address it spends from" $
      shownSpending [(otherAddr 0, 30000), (externalAddr 0, 10000), (internalAddr 0, 9000)]
        `shouldReturn` [ [ ("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True),
                           ("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 10000, Just False)
                         ]
                       ]

    -- 49000 to /1/0 and nothing else: the address is what the transaction
    -- pays, and nothing is left over
    it "is false for a change address that is the one address a transaction pays" $
      shownSpending [(internalAddr 0, 49000)]
        `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 49000, Just False)]]

    -- 30000 to another wallet, 5000 then 4000 to /0/1, 10000 to /1/0. The
    -- address paid twice comes with its total: 5000 + 4000 = 9000.
    it "is false for an address that two outputs pay, and true for the change address beside it" $
      shownSpending [(otherAddr 0, 30000), (externalAddr 1, 5000), (externalAddr 1, 4000), (internalAddr 0, 10000)]
        `shouldReturn` [ [ ("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 10000, Just True),
                           ("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", 9000, Just False)
                         ]
                       ]

    -- 40000 to another wallet, 5000 then 4000 to /1/0: nothing tells
    -- which of the two outputs is the change, if any
    it "is false for a change address that two outputs pay" $
      shownSpending [(otherAddr 0, 40000), (internalAddr 0, 5000), (internalAddr 0, 4000)]
        `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just False)]]

    -- Another wallet pays 50000 to /0/0 and 30000 to /1/0: the change of
    -- a payment received is that of its payer
    it "is false for every address of a payment received, a change address too" $
      withChain (confirmedChain received) $ \home _ -> do
        synced home
        ownOutputsOf home ["show", txidArg received] []
          `shouldReturn` [ [ ("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 30000, Just False),
                             ("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 50000, Just False)
                           ]
                         ]
  where
    received :: Tx 'Btc
    received = fundingTx 14 [(externalAddr 0, 50000), (internalAddr 0, 30000)]

-- The payment of 20000 to another wallet at 10 satoshis a byte pays
-- 226 bytes × 10 = 2260 of fee, and leaves 50000 - 20000 - 2260 = 27740
-- of change at /1/0.
commandsSpec :: Spec
commandsSpec =
  describe "The answer of a command that holds a payment, with --json" $ do
    it "says true for the change in the answers of preparetx, signtx and broadcast, one after the other" $
      withChain paidChain $ \home _ -> do
        synced home
        prepared <- hwJsonValue home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        nosig <- nosigOf =<< txOf =<< either fail return (Json.parseEither Json.parseJSON prepared)
        signed <- hwJsonValue home ["signtx", nosig] seedOnce
        sent <- hwJsonValue home ["broadcast", nosig, "--yes"] []
        (ownOutputsIn <$> [prepared, signed, sent])
          `shouldBe` replicate 3 [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 27740, Just True)]]

    it "says true for the change in the answer of send" $
      withChain paidChain $ \home _ -> do
        synced home
        ownOutputsOf home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] seedOnce
          `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 27740, Just True)]]

    -- At 20 satoshis a byte the replacement pays 226 × 20 = 4520, and
    -- leaves 50000 - 20000 - 4520 = 25480
    it "says true for the change in the answer of bumpfee, which takes the higher fee from it" $
      withChain paidChain $ \home _ -> do
        stuck <- sentPayment home
        ownOutputsOf home ["bumpfee", stuck, "--fee-rate", "20"] []
          `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 25480, Just True)]]

    -- A send-all of the coin of 50000 to /0/1 of the portfolio, which
    -- receive hands out first: 192 bytes × 10 = 1920 of fee, and
    -- 50000 - 1920 = 48080 at the one address paid
    it "says false for the one address a send-all to the portfolio pays" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        ownOutputsOf home ["preparesendall", textOf (externalAddr 1), "--fee-rate", "10"] []
          `shouldReturn` [[("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", 48080, Just False)]]

    -- The coin of 30000 of an old key, swept at 10 satoshis a byte: 192
    -- bytes × 10 = 1920 of fee, and 30000 - 1920 = 28080 for the portfolio
    it "says false for the address a sweep pays the portfolio, in the answer of preparesweep" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        keys <- writeKeyFile home
        ownOutputsOf home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (externalAddr 0), "--fee-rate", "10"] []
          `shouldReturn` [[("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 28080, Just False)]]

    it "says true for the change in the answer of label, which holds the transaction it labelled" $
      withChain spentChain $ \home _ -> do
        synced home
        ownOutputsOf home ["label", txidArg paymentSpent, "rent"] []
          `shouldReturn` [[("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", 9000, Just True)]]

-- | The addresses that the screen lists under Change in a view of a
-- transaction: the first word after the colon of each line that starts
-- with that title
underChangeOnScreen :: Text -> [Text]
underChangeOnScreen shown =
  [address | line <- Text.lines shown, ["Change", ":", address] <- [take 3 (Text.words line)]]

-- | The addresses that an answer in JSON says true for under "change"
trueInJson :: Json.Value -> [Text]
trueInJson value = [address | (address, _, Just True) <- concat (ownOutputsIn value)]

screenSpec :: Spec
screenSpec =
  describe "The address with a true key change, with --json" $ do
    -- The payment of 'spentChain': 40000 to another wallet, 9000 to /1/0
    it "is the address that show lists under Change on the screen, for a payment in the history" $
      withChain spentChain $ \home _ -> do
        synced home
        onScreen <- underChangeOnScreen . runOut <$> hw home ["show", txidArg paymentSpent] []
        inJson <- trueInJson <$> hwJsonValue home ["show", txidArg paymentSpent] []
        (onScreen, inJson) `shouldBe` (["17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"], ["17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"])

    it "is the address that show lists under Change on the screen, for a pending payment" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPending home
        onScreen <- underChangeOnScreen . runOut <$> hw home ["show", nosig] []
        inJson <- trueInJson <$> hwJsonValue home ["show", nosig] []
        (onScreen, inJson) `shouldBe` (["17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"], ["17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"])

    -- 49000 to /1/0 and nothing else
    it "is no address when show lists none under Change on the screen" $
      withChain (chainSpending [(internalAddr 0, 49000)]) $ \home _ -> do
        synced home
        let txid = txidArg (spendingTx [(txHash payment, 0)] [(internalAddr 0, 49000 :: Natural)] :: Tx 'Btc)
        onScreen <- underChangeOnScreen . runOut <$> hw home ["show", txid] []
        inJson <- trueInJson <$> hwJsonValue home ["show", txid] []
        (onScreen, inJson) `shouldBe` ([], [])

{-# LANGUAGE OverloadedStrings #-}

-- | Payments on live regtest chains: a node checks every signature hw
-- makes, on both chains and for both types of address, whether the
-- payment is made with preparetx, signtx and broadcast, or with send
-- alone, and a payment of everything with preparesendall, signtx and
-- broadcast, or with sendall alone. See "Haskoin.Wallet.RegtestUtils" for the chains and the
-- histories.
--
-- The sizes are those of the network: 10 bytes for a transaction, 148 for
-- a legacy input, 34 for a legacy output and 31 for a native SegWit one. A
-- payment from one legacy coin to a legacy address, with legacy change,
-- is 10 + 148 + 34 + 34 = 226 bytes. A transaction with a witness takes
-- 10.5 virtual bytes, and a native SegWit input 68. The sum is rounded
-- up.
module Haskoin.Wallet.Regtest.PaymentSpec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import Haskoin.Wallet.Database.TxInfo (TxType (..))
import Haskoin.Wallet.HwTestUtils (Run (..), hw, hwJson)
import Haskoin.Wallet.RegtestUtils
import Haskoin.Wallet.TestUtils (pdfTexts, testMnemonic)
import Haskoin.Wallet.Workflow.TestUtils (answer, newTestPortfolio, switchTo)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  forM_ [Btc, Bch] $ \chain -> do
    let net = networkOf chain
        -- 30000 satoshis to nobody at 10 satoshis per byte: 226 × 10 =
        -- 2260 of fee, so the wallet gives up 32260 of its 100000 and
        -- keeps 67740
        payNobody chains home = pay chains chain home testMnemonic [outsideAddress chain <> ":0.0003", "--fee-rate", "10"]
        -- The unit of the amounts of the network in a report
        unit = case chain of
          Btc -> "BTCREG"
          Bch -> "BCHREG"
        -- The whole coin of the network, as hw names it after an amount
        coin = case chain of
          Btc -> "btc"
          Bch -> "bch"

    describe ("A payment from a legacy coin on " <> net) $ do
      it "is taken by the node, which checks its signature" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            txid <- payNobody chains home
            mempoolOf chains chain `shouldReturn` [Text.pack txid]

      -- Bitcoin Cash Node reads no PSBT of hw, and reads this
      it "is taken by the node from the file of exporttx --raw" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            txid <- signedBy home testMnemonic =<< prepared home chain [outsideAddress chain <> ":0.0003", "--fee-rate", "10"]
            let file = home </> "signed.hex"
            _ <- answer home ["exporttx", txid, file, "--raw"] []
            sendRawTx chains chain . Text.strip . Text.pack =<< readFile file
            mempoolOf chains chain `shouldReturn` [Text.pack txid]

      it "takes its amount and its fee from the portfolio, unconfirmed, after a sync" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- payNobody chains home
            _ <- syncNow home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 0), (TxIncoming, 100000, Just 1)]

      -- Nobody else can replace a payment the wallet made
      it "leaves change that can be spent before it has a block" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- payNobody chains home
            _ <- syncNow home
            coinsOn home chain `shouldReturn` [(67740, 0, True)]

      it "is no longer pending once a sync has seen it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- payNobody chains home
            _ <- syncNow home
            pendingOf home `shouldReturn` []

      -- broadcast syncs the portfolio once the store lists the payment
      it "is no longer pending once broadcast has sent it, with no sync run by the user" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- payNobody chains home
            pendingOf home `shouldReturn` []

      it "leaves change that can be spent once broadcast has sent it, with no sync run by the user" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- payNobody chains home
            coinsOn home chain `shouldReturn` [(67740, 0, True)]

      it "has one confirmation once it has a block" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- payNobody chains home
            mine chains chain 1
            _ <- syncNow home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 1), (TxIncoming, 100000, Just 2)]

      -- The statement adds up the transactions the wallet synced, and
      -- takes no balance from the server: the 100000 received less the
      -- 32260 the payment took are 67740, at the one change address
      it "leaves what the portfolio kept in the balance statement of report, once it has a block" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- payNobody chains home
            mine chains chain 1
            _ <- syncNow home
            let file = home </> "balances.pdf"
            _ <- answer home ["report", file, "--balances"] []
            texts <- pdfTexts <$> BS.readFile file
            -- The row of the network in the summary: its name, its unit,
            -- how many addresses hold coins, and the balance
            take 4 (dropWhile (/= Text.pack ("Test network " <> net)) (dropWhile (/= "BALANCE") texts))
              `shouldBe` [Text.pack ("Test network " <> net), unit, "1", "0.00067740"]

      -- 10 + 148 + 34 = 192 bytes × 10 = 1920 of fee, and the address
      -- gets the rest: the portfolio gives up all of its 100000
      it "of everything leaves no coin, and the node takes it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            txid <- payAll chains chain home testMnemonic [outsideAddress chain, "--fee-rate", "10"]
            _ <- syncNow home
            mempoolOf chains chain `shouldReturn` [Text.pack txid]
            txsOn home chain `shouldReturn` [(TxOutgoing, -100000, Just 0), (TxIncoming, 100000, Just 1)]
            coinsOn home chain `shouldReturn` []

    -- The same payment as above, made with send alone: 2260 of fee, so
    -- the wallet gives up 32260 of its 100000 and keeps 67740
    describe ("A payment made with send on " <> net) $ do
      let sendNobody chains home = payWithSend chains chain home testMnemonic [outsideAddress chain <> ":0.0003", "--fee-rate", "10"]

      it "is taken by the node, which checks its signature" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            txid <- sendNobody chains home
            mempoolOf chains chain `shouldReturn` [Text.pack txid]

      it "takes its amount and its fee from the portfolio, unconfirmed, after a sync" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendNobody chains home
            _ <- syncNow home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 0), (TxIncoming, 100000, Just 1)]

      it "leaves change that can be spent before it has a block" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendNobody chains home
            _ <- syncNow home
            coinsOn home chain `shouldReturn` [(67740, 0, True)]

      it "is no longer pending once a sync has seen it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendNobody chains home
            _ <- syncNow home
            pendingOf home `shouldReturn` []

      -- send syncs the portfolio once the store lists the payment
      it "is no longer pending once it is sent, with no sync run by the user" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendNobody chains home
            pendingOf home `shouldReturn` []

      it "leaves change that can be spent once it is sent, with no sync run by the user" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendNobody chains home
            coinsOn home chain `shouldReturn` [(67740, 0, True)]

      -- The second payment spends the change of the first: 67740 - 30000
      -- - 2260 = 35480
      it "is followed by a second payment that spends its change, with no sync between them" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendNobody chains home
            _ <- sendNobody chains home
            coinsOn home chain `shouldReturn` [(35480, 0, True)]

    -- The same payment of everything as above, made with sendall alone:
    -- 1920 of fee, and the portfolio gives up all of its 100000
    describe ("A payment of everything made with sendall on " <> net) $ do
      let sendAllNobody chains home = payAllWithSendAll chains chain home testMnemonic [outsideAddress chain, "--fee-rate", "10"]

      it "is taken by the node, which checks its signature" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            txid <- sendAllNobody chains home
            mempoolOf chains chain `shouldReturn` [Text.pack txid]

      it "takes everything from the portfolio, unconfirmed, after a sync" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendAllNobody chains home
            _ <- syncNow home
            txsOn home chain `shouldReturn` [(TxOutgoing, -100000, Just 0), (TxIncoming, 100000, Just 1)]

      it "leaves no coin" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendAllNobody chains home
            _ <- syncNow home
            coinsOn home chain `shouldReturn` []

      it "is no longer pending once a sync has seen it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- sendAllNobody chains home
            _ <- syncNow home
            pendingOf home `shouldReturn` []

    describe ("A pending transaction on " <> net) $ do
      it "locks the coin it spends" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- prepared home chain [outsideAddress chain <> ":0.0003", "--fee-rate", "10"]
            coinsOn home chain `shouldReturn` [(100000, 1, False)]

      it "shows the time it was prepared, as pendingtxs shows it from then on" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            run <- hw home ["preparetx", "--network", net, "--yes", outsideAddress chain <> ":0.0003", "--fee-rate", "10"] []
            runOut run `shouldSatisfy` (not . Text.isInfixOf "time unknown")

      it "frees its coin when it is deleted" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            nosig <- prepared home chain [outsideAddress chain <> ":0.0003", "--fee-rate", "10"]
            _ <- answer home ["deletetx", nosig, "--yes"] []
            coinsOn home chain `shouldReturn` [(100000, 1, True)]

    describe ("A payment received on " <> net <> " that has no block yet") $ do
      -- The sender can still replace it, so the wallet holds it back. The
      -- refusal says what the portfolio holds and cannot spend.
      it "cannot pay for a payment, and the refusal says what the portfolio holds" $
        onChain chain $ \chains -> do
          mine chains chain 101
          withWallet chains testMnemonic $ \home -> do
            address <- receiveOn home chain "bip44"
            _ <- payFromNode chains chain address 100000
            _ <- syncNow home
            (errorOf =<< hwJson home ["preparetx", "--network", net, "--yes", outsideAddress chain <> ":0.0003", "--fee-rate", "10"] [])
              `shouldReturn` Text.pack ("The coins do not cover the amount and the fee: the payment sends 0.00030000 " <> coin <> ", and it may spend no coin. The portfolio holds 0.00100000 " <> coin <> " more on " <> net <> ", in 1 coin it cannot spend now: hw coins says why")

    describe ("The coins of a coinbase on " <> net) $ do
      -- The first block pays the wallet 50 coins. 98 more blocks make it
      -- 99 blocks old.
      it "cannot be spent with 99 confirmations" $
        onChain chain $ \chains ->
          withWallet chains testMnemonic $ \home -> do
            address <- receiveOn home chain "bip44"
            mineTo chains chain 1 address
            mine chains chain 98
            _ <- syncNow home
            coinsOn home chain `shouldReturn` [(5000000000, 99, False)]

      -- What the miner reads to learn why the reward cannot be spent: 50
      -- coins, 99 blocks old
      it "say that they are mined, with 99 of the 100 confirmations they need" $
        onChain chain $ \chains ->
          withWallet chains testMnemonic $ \home -> do
            address <- receiveOn home chain "bip44"
            mineTo chains chain 1 address
            mine chains chain 98
            _ <- syncNow home
            run <- hw home ["coins", "--network", net] []
            runOut run `shouldSatisfy` Text.isInfixOf (Text.pack ("    50.00000000 " <> coin <> "  mined, 99 of 100 confirmations\n"))

      it "are refused to a payment that names one with 99 confirmations, with the 100 that a mined coin needs" $
        onChain chain $ \chains ->
          withWallet chains testMnemonic $ \home -> do
            address <- receiveOn home chain "bip44"
            mineTo chains chain 1 address
            mine chains chain 98
            _ <- syncNow home
            [(mined, _)] <- locksOn home chain
            (errorOf =<< hwJson home ["preparetx", "--network", net, "--yes", outsideAddress chain <> ":0.0003", "--coin", mined, "--fee-rate", "10"] [])
              `shouldReturn` Text.pack ("None of the coins chosen can be spent now: " <> mined <> ", a mined coin needs 100 confirmations")

      it "can be spent with 100 confirmations, and the node takes the payment" $
        onChain chain $ \chains ->
          withWallet chains testMnemonic $ \home -> do
            address <- receiveOn home chain "bip44"
            mineTo chains chain 1 address
            mine chains chain 99
            _ <- syncNow home
            coinsOn home chain `shouldReturn` [(5000000000, 100, True)]
            txid <- payNobody chains home
            mempoolOf chains chain `shouldReturn` [Text.pack txid]

    describe ("A payment to another portfolio of the wallet on " <> net) $ do
      -- portfolio1 gets 30000, and portfolio0 gives up 30000 + 2260
      it "leaves the portfolio that pays and enters the other one" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            newTestPortfolio home
            switchTo home 0 1
            savings <- receiveOn home chain "bip44"
            switchTo home 0 0
            _ <- pay chains chain home testMnemonic [Text.unpack savings <> ":0.0003", "--fee-rate", "10"]
            _ <- syncNow home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 0), (TxIncoming, 100000, Just 1)]
            switchTo home 0 1
            txsOn home chain `shouldReturn` [(TxIncoming, 30000, Just 0)]

      -- The wallet made the payment, so nobody else can replace it
      it "can be spent in the other portfolio before it has a block" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            newTestPortfolio home
            switchTo home 0 1
            savings <- receiveOn home chain "bip44"
            switchTo home 0 0
            _ <- pay chains chain home testMnemonic [Text.unpack savings <> ":0.0003", "--fee-rate", "10"]
            _ <- syncNow home
            switchTo home 0 1
            coinsOn home chain `shouldReturn` [(30000, 0, True)]

      -- The command that sends syncs both portfolios, the one that pays
      -- first
      it "can be spent in the other portfolio once it is sent, with no sync run by the user" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            newTestPortfolio home
            switchTo home 0 1
            savings <- receiveOn home chain "bip44"
            switchTo home 0 0
            _ <- pay chains chain home testMnemonic [Text.unpack savings <> ":0.0003", "--fee-rate", "10"]
            switchTo home 0 1
            coinsOn home chain `shouldReturn` [(30000, 0, True)]

  describe "A payment between the addresses of a portfolio on bchreg" $ do
    -- 226 bytes × 10 = 2260 of fee, which is all the portfolio gives up:
    -- 100000 - 2260 = 97740. The line names the receiving address that
    -- was paid, not the change, which is the larger of the two. The
    -- change is no address paid, so the line counts no other address.
    it "takes its fee alone from the portfolio, and names the receiving address it pays" $
      onChain Bch $ \chains ->
        withPaidWallet chains Bch $ \home -> do
          own <- receiveOn home Bch "bip44"
          _ <- pay chains Bch home testMnemonic [Text.unpack own <> ":0.0003", "--fee-rate", "10"]
          _ <- syncNow home
          txsOn home Bch `shouldReturn` [(TxInternal, -2260, Just 0), (TxIncoming, 100000, Just 1)]
          run <- hw home ["txs", "--network", "bchreg"] []
          runOut run `shouldSatisfy` Text.isInfixOf "  balance 0.00097740 bch, to bip44/0/1\n"

  describe "A payment on btcreg from native SegWit coins" $ do
    -- A SegWit input, a legacy output and SegWit change. A transaction
    -- with a witness has 10.5 virtual bytes of its own, and a native
    -- SegWit input 68: 10.5 + 68 + 34 + 31 = 143.5, which rounds up to 144
    -- virtual bytes × 10 = 1440 of fee. 100000 - 30000 - 1440 = 68560 of
    -- change.
    it "is taken by the node, which checks its witness" $
      onChain Btc $ \chains -> do
        mine chains Btc 101
        withWallet chains testMnemonic $ \home -> do
          address <- receiveOn home Btc "bip84"
          _ <- payFromNode chains Btc address 100000
          mine chains Btc 1
          _ <- syncNow home
          txid <- pay chains Btc home testMnemonic [outsideAddress Btc <> ":0.0003", "--fee-rate", "10"]
          _ <- syncNow home
          mempoolOf chains Btc `shouldReturn` [Text.pack txid]
          coinsOn home Btc `shouldReturn` [(68560, 0, True)]

    -- One coin of each type, 100000 each, pay 150000 together, with
    -- legacy change, the default type: 10.5 + 148 + 68 + 34 + 34 =
    -- 294.5, which rounds up to 295 virtual bytes × 10 = 2950 of fee.
    -- 200000 - 150000 - 2950 = 47050.
    it "and legacy coins together is taken by the node, signed for both" $
      onChain Btc $ \chains -> do
        mine chains Btc 101
        withWallet chains testMnemonic $ \home -> do
          legacy <- receiveOn home Btc "bip44"
          segwit <- receiveOn home Btc "bip84"
          _ <- payFromNode chains Btc legacy 100000
          _ <- payFromNode chains Btc segwit 100000
          mine chains Btc 1
          _ <- syncNow home
          txid <- pay chains Btc home testMnemonic [outsideAddress Btc <> ":0.0015", "--fee-rate", "10"]
          _ <- syncNow home
          mempoolOf chains Btc `shouldReturn` [Text.pack txid]
          coinsOn home Btc `shouldReturn` [(47050, 0, True)]

    -- The same two coins and the same payment, made with send alone:
    -- 2950 of fee, and 47050 of change
    it "and legacy coins together, made with send, is taken by the node, signed for both" $
      onChain Btc $ \chains -> do
        mine chains Btc 101
        withWallet chains testMnemonic $ \home -> do
          legacy <- receiveOn home Btc "bip44"
          segwit <- receiveOn home Btc "bip84"
          _ <- payFromNode chains Btc legacy 100000
          _ <- payFromNode chains Btc segwit 100000
          mine chains Btc 1
          _ <- syncNow home
          txid <- payWithSend chains Btc home testMnemonic [outsideAddress Btc <> ":0.0015", "--fee-rate", "10"]
          _ <- syncNow home
          mempoolOf chains Btc `shouldReturn` [Text.pack txid]
          coinsOn home Btc `shouldReturn` [(47050, 0, True)]

  describe "A stuck payment on btcreg, replaced with bumpfee" $ do
    -- The payment pays 2 satoshis per byte: 226 × 2 = 452 of fee. Its
    -- replacement pays 20: 226 × 20 = 4520.
    it "leaves the mempool of the node to its replacement" $
      onChain Btc $ \chains ->
        withPaidWallet chains Btc $ \home -> do
          stuck <- pay chains Btc home testMnemonic [outsideAddress Btc <> ":0.0003", "--fee-rate", "2"]
          _ <- syncNow home
          replacement <- replacedWith chains Btc home testMnemonic stuck 20
          mempoolOf chains Btc `shouldReturn` [Text.pack replacement]

    it "is dead in the history, under its replacement, which it names" $
      onChain Btc $ \chains ->
        withPaidWallet chains Btc $ \home -> do
          stuck <- pay chains Btc home testMnemonic [outsideAddress Btc <> ":0.0003", "--fee-rate", "2"]
          _ <- syncNow home
          replacement <- replacedWith chains Btc home testMnemonic stuck 20
          _ <- syncNow home
          txsOn home Btc `shouldReturn` [(TxOutgoing, -34520, Just 0), (TxOutgoing, -30452, Nothing), (TxIncoming, 100000, Just 1)]
          deadOn home Btc `shouldReturn` [(stuck, [replacement])]

  describe "A payment on bchreg" $ do
    it "is not replaced by bumpfee, which says that Bitcoin Cash replaces none" $
      onChain Bch $ \chains ->
        withPaidWallet chains Bch $ \home -> do
          stuck <- pay chains Bch home testMnemonic [outsideAddress Bch <> ":0.0003", "--fee-rate", "2"]
          _ <- syncNow home
          (errorOf =<< hwJson home ["bumpfee", stuck, "--fee-rate", "20", "--yes"] [])
            `shouldReturn` "Bitcoin Cash replaces no transaction: its nodes keep the first one they see"

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Which output of a payment is its change, and which outputs to the
-- portfolio are payments the user named
module Haskoin.Wallet.Tx.ChangeSpec (spec) where

import qualified Data.Map.Strict as Map
import Haskoin
import Haskoin.Wallet.Database.TxInfo (MyOutputs (..), TxSummary (..))
import Haskoin.Wallet.Keys (legacyPath)
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.Change
import Test.Hspec

spec :: Spec
spec = do
  changeSpec
  amongSpec

-- The payment of spendSummary spends the coin at /0/0, pays 40000 to
-- another wallet and sends 9000 to /1/0. Each test gives it other outputs
-- to the portfolio.
paying :: [(Address 'Btc, MyOutputs)] -> TxSummary 'Btc
paying outputs = spendSummary {summaryMyOutputs = Map.fromList outputs}

-- The transaction of internalSummary spends the coin at /0/0 and pays
-- addresses of the portfolio alone. Each test gives it its outputs.
moving :: [(Address 'Btc, MyOutputs)] -> TxSummary 'Btc
moving outputs = internalSummary {summaryMyOutputs = Map.fromList outputs}

changeSpec :: Spec
changeSpec =
  describe "The change of a payment" $ do
    it "is what it pays a change address of the portfolio" $
      changeOf spendSummary `shouldBe` Just (internalAddr 0, legacyPath (Deriv :/ idx 1 :/ idx 0))

    it "is what it sends back to a receiving address it spends from" $
      changeOf (paying [(externalAddr 0, MyOutputs 9000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")])
        `shouldBe` Just (externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0))

    -- /0/1 holds no coin the payment spends: the user named it, as a
    -- recipient or with --change-back
    it "is not what it pays a receiving address it does not spend from" $
      changeOf (paying [(externalAddr 1, MyOutputs 9000 (legacyPath (Deriv :/ idx 0 :/ idx 1)) "")])
        `shouldBe` Nothing

    it "is at the change address, when the payment also pays a receiving address it spends from" $
      changeOf (paying [(externalAddr 0, MyOutputs 5000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) ""), (internalAddr 0, MyOutputs 4000 (legacyPath (Deriv :/ idx 1 :/ idx 0)) "")])
        `shouldBe` Just (internalAddr 0, legacyPath (Deriv :/ idx 1 :/ idx 0))

    it "is one output: of two change addresses paid, the one of the lower path" $
      changeOf (paying [(internalAddr 1, MyOutputs 5000 (legacyPath (Deriv :/ idx 1 :/ idx 1)) ""), (internalAddr 0, MyOutputs 4000 (legacyPath (Deriv :/ idx 1 :/ idx 0)) "")])
        `shouldBe` Just (internalAddr 0, legacyPath (Deriv :/ idx 1 :/ idx 0))

    -- 9000 at /1/0 in two outputs, 5000 then 4000: the user asked for
    -- both with --repeat-address
    it "is none of the outputs to an address that several outputs pay" $
      changeOf spendSummary {summaryRepeatedOutputs = Map.fromList [(internalAddr 0, [5000, 4000])]}
        `shouldBe` Nothing

    it "is none in a payment the portfolio receives, even at a change address" $
      changeOf paymentSummary {summaryMyOutputs = Map.fromList [(internalAddr 0, MyOutputs 50000 (legacyPath (Deriv :/ idx 1 :/ idx 0)) "")]}
        `shouldBe` Nothing

    -- A move inside the portfolio is built as a payment is: /0/0 pays
    -- 40000 to /0/1, which the user named, and 9000 of change to /1/0
    it "is what a transaction between the addresses of the portfolio pays a change address, beside the address it pays" $
      changeOf internalSummary `shouldBe` Just (internalAddr 0, legacyPath (Deriv :/ idx 1 :/ idx 0))

    it "is what a transaction between the addresses of the portfolio sends back to an address it spends from" $
      changeOf (moving [(externalAddr 1, MyOutputs 40000 (legacyPath (Deriv :/ idx 0 :/ idx 1)) ""), (externalAddr 0, MyOutputs 9000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")])
        `shouldBe` Just (externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0))

    -- The user named both: a recipient, and --change-back
    it "is none in a transaction between the addresses of the portfolio that pays two receiving addresses it does not spend from" $
      changeOf (moving [(externalAddr 1, MyOutputs 40000 (legacyPath (Deriv :/ idx 0 :/ idx 1)) ""), (externalAddr 2, MyOutputs 9000 (legacyPath (Deriv :/ idx 0 :/ idx 2)) "")])
        `shouldBe` Nothing

    -- A transaction that moves all it spends to one address pays that
    -- address: there is nothing it could be the change of
    it "is none in a transaction between the addresses of the portfolio that has one output, even at a change address" $
      changeOf (moving [(internalAddr 0, MyOutputs 49000 (legacyPath (Deriv :/ idx 1 :/ idx 0)) "")])
        `shouldBe` Nothing

    it "is none in a transaction between the addresses of the portfolio that has one output, back to the address it spends from" $
      changeOf (moving [(externalAddr 0, MyOutputs 49000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")])
        `shouldBe` Nothing

-- bumpfee leaves out the change that another transaction it replaces
-- spends, and looks for the change among the other outputs
amongSpec :: Spec
amongSpec =
  describe "The change among some of the outputs of a payment" $ do
    it "is the output back to an address it spends from, when the output at a change address is not among them" $
      changeAmong
        (paying [(externalAddr 0, MyOutputs 5000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) ""), (internalAddr 0, MyOutputs 4000 (legacyPath (Deriv :/ idx 1 :/ idx 0)) "")])
        [(externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0))]
        `shouldBe` Just (externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0))

    it "is none when none of them is given" $
      changeAmong spendSummary [] `shouldBe` Nothing

    -- /0/0 moves all it holds back to /0/0: that address is what the
    -- transaction pays, and a higher fee comes out of it as out of any
    -- recipient
    it "is none in a transaction that pays one address, even back to an address it spends from" $
      changeAmong (moving [(externalAddr 0, MyOutputs 49000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")]) [(externalAddr 0, legacyPath (Deriv :/ idx 0 :/ idx 0))]
        `shouldBe` Nothing

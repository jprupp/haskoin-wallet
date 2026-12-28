{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The answers of hw: in JSON, as --json writes them for scripts, and
-- whether hw exits with a failure for them, which a script tells from the
-- exit code
module Haskoin.Wallet.Cli.ResponseSpec (spec) where

import Data.Bytewise.Json (object, toJSON, (.=))
import Data.Maybe (isJust)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Haskoin (bch, btc, btcTest4)
import Haskoin.Util.Arbitrary (IdentityTests (..), JsonBox (..), defaultIdentityTests, testIdentity)
import Haskoin.Wallet.Arbitrary (arbitraryResponse)
import Haskoin.Wallet.Cli.Response (Response (..), responseFailed)
import Haskoin.Wallet.Database.Account (CoinTotals (..))
import Haskoin.Wallet.Database.Address (AddressFunds (..))
import Haskoin.Wallet.Database.Portfolio (ActiveAfter (..), PortfolioRef (..))
import Haskoin.Wallet.Failure (failureSaying)
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.Sync (SyncAfter (..))
import Haskoin.Wallet.TestUtils (fakeTxHash, mainAccountRef, mainPortfolioRef, ownOutputsIn, paidAddressRow, quietSync, seenTime, shownPortfolio, shownWallet)
import Haskoin.Wallet.Tx.FeeRates (FeeRates (..))
import Haskoin.Wallet.Util (encodeJsonPretty)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (forAll)
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  -- An answer reads back as it was written
  testIdentity defaultIdentityTests {jsonTests = [JsonBox (arbitraryResponse btc)]}

  -- The desktop app lists the change of a transaction apart by the key
  -- "change" alone, in the answer of every command. An address without the
  -- key is one it cannot place.
  describe "A transaction in an answer, in JSON" $ do
    prop "says of each address of the portfolio it pays whether it is the change, true or false" $
      forAll (arbitraryResponse btc) $ \response ->
        [said | (_, _, said) <- concat (ownOutputsIn (toJSON response))] `shouldSatisfy` all isJust

    prop "says of one address at most that it is the change" $
      forAll (arbitraryResponse btc) $ \response ->
        [length [() | (_, _, Just True) <- paid] | paid <- ownOutputsIn (toJSON response)] `shouldSatisfy` all (<= 1)

  -- An account has a number in the database, which looks like the index of
  -- a BIP44 account, is not one, and changes when the database is built
  -- again. The network, the type and the path place an address.
  -- 'seenTime' is 14 Nov 2023 22:13:20 UTC.
  describe "An address in an answer, in JSON" $
    it "has no key account: its account stands beside it, named by its wallet, portfolio, network and type" $
      cs (encodeJsonPretty (ResponseAddress mainAccountRef paidAddressRow (Holds (CoinTotals 50000 50000)) [] Nothing Nothing Nothing))
        `shouldBe` ( [r|{
  "account": {
    "derivation": "/44'/0'/0'",
    "network": "btc",
    "portfolio": 0,
    "type": "bip44",
    "wallet": 0
  },
  "address": {
    "address": "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
    "balance": {
      "coins": 1,
      "confirmed": 50000,
      "received": 50000,
      "spendable": 50000,
      "total": 50000,
      "txs": 1,
      "unconfirmed": 0
    },
    "created": "2023-11-14T22:13:20Z",
    "derivation": "/0/0",
    "index": 0,
    "internal": false,
    "label": "Invoice 42",
    "synced": true,
    "tags": [],
    "type": "bip44"
  },
  "type": "address"
}
|] ::
                       Text
                   )

  -- The key of the Bitcoin wiki's "Wallet import format" page
  describe "An error in JSON" $
    it "names no private key that its text quotes" $
      toJSON (ResponseError "The wallet has no address KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617")
        `shouldBe` object ["type" .= ("error" :: Text), "error" .= ("The wallet has no address (a private key, not shown)" :: Text)]

  -- 'seenTime' is 14 Nov 2023 22:13:20 UTC. The answer of the program
  -- holds the time of the latest block, which moves with the clock of the
  -- test, so the answer is made by hand here.
  describe "The answer of fees" $
    it "is this text with --json" $
      cs (encodeJsonPretty (ResponseFees (AnyNetwork btc) (FeeRates 9 12 118 800000 800001 seenTime)))
        `shouldBe` ( [r|{
  "feerates": {
    "fromheight": 800000,
    "high": 118,
    "latesttime": "2023-11-14T22:13:20Z",
    "low": 9,
    "median": 12,
    "toheight": 800001
  },
  "network": "btc",
  "type": "fees"
}
|] ::
                       Text
                   )

  -- The specification: sync and recover go on when the store of a network
  -- is down, and the exit status tells. A host that does not serve a
  -- network, as the public one serves no regtest, is no failure.
  describe "An answer hw exits with a failure for" $ do
    it "is a sync that left out a network whose store is down" $
      responseFailed (ResponseSync [quietSync] [] [(AnyNetwork bch, failureSaying (cs downStore))] [] [shownWallet [shownPortfolio]]) `shouldBe` True

    it "is not a sync that left out a network the host does not serve" $
      responseFailed (ResponseSync [quietSync] [AnyNetwork btcTest4] [] [] [shownWallet [shownPortfolio]]) `shouldBe` False

    it "is not a sync of every network" $
      responseFailed (ResponseSync [quietSync] [] [] [] [shownWallet [shownPortfolio]]) `shouldBe` False

    -- The transaction is sent: a failure would tell a script that it is
    -- not
    it "is not a transaction sent that the wallet could not sync after" $
      responseFailed (ResponseSentTx (AnyNetwork btc) (fakeTxHash 1) (SyncAfter [] (Just downStore))) `shouldBe` False

    it "is a recover that left out a network whose store is down" $
      responseFailed (ResponseRecover [AnyNetwork btc] 10 (Just (shownWallet [shownPortfolio])) [0] [quietSync] [] False [] [(AnyNetwork bch, failureSaying (cs downStore))] recoveredActive Nothing) `shouldBe` True

    it "is not a recover that left out a network the host does not serve" $
      responseFailed (ResponseRecover [AnyNetwork btc] 10 (Just (shownWallet [shownPortfolio])) [0] [quietSync] [] False [AnyNetwork btcTest4] [] recoveredActive Nothing) `shouldBe` False

    it "is an error" $
      responseFailed (ResponseError "There are no portfolios in the wallet") `shouldBe` True

    it "is a check of a mnemonic that does not match the portfolio" $
      responseFailed (ResponseChecked mainPortfolioRef False "The mnemonic and passphrase did not match portfolio0 of wallet0" Nothing) `shouldBe` True

    it "is not a check of a mnemonic that matches the portfolio" $
      responseFailed (ResponseChecked mainPortfolioRef True "The mnemonic and passphrase matched portfolio0 of wallet0" Nothing) `shouldBe` False
  where
    downStore :: Text
    downStore = "The store at http://127.0.0.1:1/ did not answer"
    -- A recovery into a database without a portfolio makes portfolio0 of
    -- the new wallet the active one
    recoveredActive = Just (ActiveAfter (PortfolioRef 0 0) True)

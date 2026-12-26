{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The whole text of the --json answers of a funded wallet, byte for
-- byte. The other specs read an answer as the values it holds, and so do
-- not see a key that moves, a number in another form or another line break.
-- Scripts and the desktop app read these texts, so a change of any of them
-- is a decision, never a side effect. The answer of fees holds the time of
-- the latest block, which moves with the clock: "Haskoin.Wallet.Cli.ResponseSpec"
-- has its text.
module Haskoin.Wallet.Workflow.JsonAnswerSpec (spec) where

import Data.Text (Text)
import Database.Persist.Sql (rawExecute)
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.TestUtils (inDatabaseFile)
import Haskoin.Wallet.Workflow.TestUtils
import System.FilePath ((</>))
import Test.Hspec
import Text.RawString.QQ (r)

-- | The wallet received 50000 satoshis at /0/0 in the transaction
-- a16ab47f of block 800000. It paid 40000 of them to another wallet in the
-- transaction a94ab55b of block 800001, with 9000 of change at /1/0 and a
-- fee of 1000. The best block is 800002, so the first has 3 confirmations
-- and the second 2.
spec :: Spec
spec =
  describe "The whole text of an answer with --json" $ do
    -- The first transaction is 85 bytes and the second 119, and each pays
    -- 1000: 1000 / 85 = 11.76 and 1000 / 119 = 8.40, each cut to one
    -- decimal. The 9000 at /1/0 are the change of the payment made, and
    -- the payment received has none.
    it "is this for txs, with a payment received and a payment made" $
      ["txs", "--json"] `answers` txsText

    it "is this for coins, with the change of the payment made" $
      ["coins", "--json"] `answers` coinsText

    it "is this for balances, with the one address that holds coins, the change address" $
      ["balances", "--json"] `answers` balancesText

-- | The text hw prints for the arguments, in the wallet of these tests
answers :: [String] -> Text -> Expectation
answers args text =
  withChain spentChain $ \home _ -> do
    synced home
    -- An address is dated at the minute the test ran: here at 14 Nov 2023
    -- 22:13:20 UTC
    inDatabaseFile (home </> ".hw" </> "portfolios.sqlite") (rawExecute "update d_b_address set created = '2023-11-14T22:13:20'" [])
    runOut <$> hw home args [] `shouldReturn` text

txsText :: Text
txsText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 1,
          "internal": 1,
          "type": "bip44"
        },
        {
          "external": 0,
          "internal": 0,
          "type": "bip84"
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "txs": [
        {
          "addresstags": {},
          "amount": -41000,
          "balance": 9000,
          "block": {
            "height": 800001,
            "position": 0
          },
          "changeinfee": null,
          "confirmations": 2,
          "contacts": {},
          "dead": false,
          "fee": 1000,
          "feebyte": 8.4,
          "inputlabels": {},
          "keptaddresstags": [],
          "label": "",
          "locktime": 0,
          "myinputs": {
            "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj": {
              "label": "",
              "outpoints": [
                {
                  "index": 0,
                  "txid": "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e"
                }
              ],
              "path": "/0/0",
              "type": "bip44",
              "value": 50000
            }
          },
          "myoutputs": {
            "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn": {
              "change": true,
              "label": "",
              "path": "/1/0",
              "type": "bip44",
              "value": 9000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {},
          "otheroutputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 40000
          },
          "otherportfolios": {},
          "pastgap": [],
          "pending": null,
          "repeatedoutputs": {},
          "replacedby": [],
          "rivals": [],
          "sequences": [
            4294967295
          ],
          "size": 119,
          "tags": [],
          "time": "2023-11-14T22:13:20Z",
          "txid": "a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1",
          "type": "outgoing",
          "types": [
            "bip44"
          ],
          "version": 1
        },
        {
          "addresstags": {},
          "amount": 50000,
          "balance": 50000,
          "block": {
            "height": 800000,
            "position": 0
          },
          "changeinfee": null,
          "confirmations": 3,
          "contacts": {},
          "dead": false,
          "fee": 1000,
          "feebyte": 11.7,
          "inputlabels": {},
          "keptaddresstags": [],
          "label": "",
          "locktime": 0,
          "myinputs": {},
          "myoutputs": {
            "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj": {
              "change": false,
              "label": "",
              "path": "/0/0",
              "type": "bip44",
              "value": 50000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 51000
          },
          "otheroutputs": {},
          "otherportfolios": {},
          "pastgap": [],
          "pending": null,
          "repeatedoutputs": {},
          "replacedby": [],
          "rivals": [],
          "sequences": [
            4294967295
          ],
          "size": 85,
          "tags": [],
          "time": "2023-11-14T22:13:20Z",
          "txid": "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e",
          "type": "incoming",
          "types": [
            "bip44"
          ],
          "version": 1
        }
      ],
      "wallet": 0
    }
  ],
  "type": "txs"
}
|]

coinsText :: Text
coinsText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 1,
          "internal": 1,
          "type": "bip44"
        },
        {
          "external": 0,
          "internal": 0,
          "type": "bip84"
        }
      ],
      "coins": [
        {
          "address": "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn",
          "addresslabel": "",
          "addresstags": [],
          "block": {
            "height": 800001,
            "position": 0
          },
          "change": true,
          "confirmations": 2,
          "immature": false,
          "lock": null,
          "lockedby": null,
          "outpoint": {
            "index": 1,
            "txid": "a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1"
          },
          "path": "/1/0",
          "spendable": true,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 9000
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "wallet": 0
    }
  ],
  "type": "coins"
}
|]

balancesText :: Text
balancesText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 1,
          "internal": 1,
          "type": "bip44"
        },
        {
          "external": 0,
          "internal": 0,
          "type": "bip84"
        }
      ],
      "addresses": [
        {
          "account": 1,
          "address": "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn",
          "balance": {
            "coins": 1,
            "confirmed": 9000,
            "lockedbytag": 0,
            "lockedbytokens": 0,
            "lockedbytx": 0,
            "lockedbyuser": 0,
            "notspendableyet": 0,
            "received": 9000,
            "spendable": 9000,
            "total": 9000,
            "txs": 1,
            "unconfirmed": 0,
            "unspendable": 0
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/1/0",
          "index": 0,
          "internal": true,
          "label": "",
          "tags": [],
          "type": "bip44"
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "total": {
        "lockedbytag": 0,
        "lockedbytokens": 0,
        "lockedbytx": 0,
        "lockedbyuser": 0,
        "notspendableyet": 0,
        "spendable": 9000,
        "total": 9000,
        "unspendable": 0
      },
      "wallet": 0
    }
  ],
  "type": "balances"
}
|]

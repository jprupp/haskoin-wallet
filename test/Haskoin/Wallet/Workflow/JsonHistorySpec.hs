{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The history and the coins of a portfolio that has pending
-- transactions, as txs and coins give them with --json. A program that shows
-- the pending transactions beside the history must know in which of the two
-- a payment is.
--
-- The home is 'everyPendingState', whose rows in pendingtxs are in
-- "Haskoin.Wallet.Workflow.JsonPendingSpec". A row is written out once
-- here, and each answer is the text of the rows it holds, between the two
-- ends of the answer. The texts are compared byte for byte, with the code
-- that hw exits with.
module Haskoin.Wallet.Workflow.JsonHistorySpec (spec) where

import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = besidePendingSpec

-- portfolio0 received 200000. Two payments are on the network: one of
-- 10000 with 1000 of fee, 200000 - 11000 = 189000, then one of 29000 with
-- 1000 of fee, 189000 - 30000 = 159000.
besidePendingSpec :: Spec
besidePendingSpec =
  describe "The whole answer of a listing beside the pending transactions of a portfolio, with --json" $ do
    it "has no row in txs for a pending transaction, one that was sent included, and no balance counts it" $
      withChainAwayAfterSending pendingChain $ \home chain -> do
        everyPendingState home chain
        jsonText home ["txs", "--network", "btc"]
          `shouldReturn` (ExitSuccess, historyAnswer [rivalRow "159000", unminedRow "189000", receivedRow])

    -- The payment of 10000 with 1000 of fee comes under the two others, in
    -- the order of the ids: 189000, then 178000, then 148000
    it "has a row in txs for the transaction that was sent, once a sync has found it on the network" $
      withChainAwayAfterSending pendingChain $ \home chain -> do
        everyPendingState home chain
        _ <- answer home ["sync"] []
        jsonText home ["txs", "--network", "btc"]
          `shouldReturn` (ExitSuccess, historyAnswer [rivalRow "148000", unminedRow "178000", sentRow, receivedRow])

    -- The coin of 30000 is gone, so nothing holds it
    it "names in coins the pending transaction that holds each coin: by its txid when it is signed, else by its nosigHash" $
      withChainAwayAfterSending pendingChain $ \home chain -> do
        everyPendingState home chain
        jsonText home ["coins", "--network", "btc"] `shouldReturn` (ExitSuccess, heldCoinsText)

    it "gives in coins the coins of the active portfolio alone, with the pending transaction of that portfolio" $
      withChainAwayAfterSending pendingChain $ \home chain -> do
        everyPendingState home chain
        switchTo home 0 1
        jsonText home ["coins", "--network", "btc"] `shouldReturn` (ExitSuccess, portfolio1CoinsText)

-- | The answer of txs with the rows given, in their order
historyAnswer :: [Text] -> Text
historyAnswer rows =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 5,
          "internal": 5,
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
|]
    <> Text.intercalate ",\n" rows
    <> [r|
      ],
      "wallet": 0
    }
  ],
  "type": "txs"
}
|]

-- | 'rivalOfPending', with the balance after it: 29000 paid and 1000 of fee,
-- with no change
rivalRow :: Text -> Text
rivalRow balance =
  [r|        {
          "addresstags": {},
          "amount": -30000,
          "balance": |]
    <> balance
    <> [r|,
          "block": {
            "mempool": 1700000000
          },
          "changeinfee": null,
          "confirmations": 0,
          "contacts": {},
          "dead": false,
          "fee": 1000,
          "feebyte": 11.7,
          "inputlabels": {},
          "keptaddresstags": [],
          "label": "",
          "locktime": 0,
          "myinputs": {
            "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1": {
              "label": "",
              "outpoints": [
                {
                  "index": 3,
                  "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
                }
              ],
              "path": "/0/3",
              "type": "bip44",
              "value": 30000
            }
          },
          "myoutputs": {},
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {},
          "otheroutputs": {
            "18CaQNcVwzUkE9KvwmMd6a5UWNgqJFEAh1": 29000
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
          "size": 85,
          "tags": [],
          "time": "2023-11-14T22:13:20Z",
          "txid": "700587629562794cfb377421b1012ecb1cf5da206ce53322e4d8132745f82e83",
          "type": "outgoing",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | 'unminedPayment', with the balance after it: 10000 paid and 1000 of fee.
-- A pending transaction replaces it, and it is alive until the network
-- takes that one.
unminedRow :: Text -> Text
unminedRow balance =
  [r|        {
          "addresstags": {},
          "amount": -11000,
          "balance": |]
    <> balance
    <> [r|,
          "block": {
            "mempool": 1700000000
          },
          "changeinfee": null,
          "confirmations": 0,
          "contacts": {},
          "dead": false,
          "fee": 1000,
          "feebyte": 8.4,
          "inputlabels": {},
          "keptaddresstags": [],
          "label": "",
          "locktime": 0,
          "myinputs": {
            "1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx": {
              "label": "",
              "outpoints": [
                {
                  "index": 4,
                  "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
                }
              ],
              "path": "/0/4",
              "type": "bip44",
              "value": 20000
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
            "1FVnYNLRdR5vQkynApupUez6ZfcDqsLHdj": 10000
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
          "txid": "7b9a3399bef3a7383058044bbc6e9c774b223c5e6bbf4953d0501e853e6e28e7",
          "type": "outgoing",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | The pending payment of 10000 that was sent, once the network has it. It
-- has the txid that it had as pending. The portfolio holds 200000 - 11000 =
-- 189000 after it.
sentRow :: Text
sentRow =
  [r|        {
          "addresstags": {},
          "amount": -11000,
          "balance": 189000,
          "block": {
            "mempool": 1700000000
          },
          "changeinfee": null,
          "confirmations": 0,
          "contacts": {},
          "dead": false,
          "fee": 1000,
          "feebyte": 4.4,
          "inputlabels": {},
          "keptaddresstags": [],
          "label": "",
          "locktime": 0,
          "myinputs": {
            "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr": {
              "label": "",
              "outpoints": [
                {
                  "index": 2,
                  "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
                }
              ],
              "path": "/0/2",
              "type": "bip44",
              "value": 40000
            }
          },
          "myoutputs": {
            "19XbPiR98wmoJQZ42K8pVMzdCwSXZBh7iz": {
              "change": true,
              "label": "",
              "path": "/1/3",
              "type": "bip44",
              "value": 29000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {},
          "otheroutputs": {
            "191J7K3FaXXyM7C9ceSMRsJNF6aWCvvf1Q": 10000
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
          "size": 225,
          "tags": [],
          "time": "2023-11-14T22:13:20Z",
          "txid": "9a3ce536a70a1a963f7583980819dbfd718369156ab900471efc8f0eb0c209b6",
          "type": "outgoing",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | 'fiveCoinsTx': 200000 received at five addresses. The 25000 that it pays
-- portfolio1 are an output to others for portfolio0.
receivedRow :: Text
receivedRow =
  [r|        {
          "addresstags": {},
          "amount": 200000,
          "balance": 200000,
          "block": {
            "height": 800000,
            "position": 0
          },
          "changeinfee": null,
          "confirmations": 3,
          "contacts": {},
          "dead": false,
          "fee": 1000,
          "feebyte": 3.9,
          "inputlabels": {},
          "keptaddresstags": [],
          "label": "",
          "locktime": 0,
          "myinputs": {},
          "myoutputs": {
            "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg": {
              "change": false,
              "label": "",
              "path": "/0/1",
              "type": "bip44",
              "value": 50000
            },
            "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr": {
              "change": false,
              "label": "",
              "path": "/0/2",
              "type": "bip44",
              "value": 40000
            },
            "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj": {
              "change": false,
              "label": "",
              "path": "/0/0",
              "type": "bip44",
              "value": 60000
            },
            "1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx": {
              "change": false,
              "label": "",
              "path": "/0/4",
              "type": "bip44",
              "value": 20000
            },
            "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1": {
              "change": false,
              "label": "",
              "path": "/0/3",
              "type": "bip44",
              "value": 30000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 226000
          },
          "otheroutputs": {
            "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo": 25000
          },
          "otherportfolios": {
            "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo": {
              "label": "",
              "path": "/0/0",
              "portfolio": 1,
              "type": "bip44",
              "wallet": 0
            }
          },
          "pastgap": [],
          "pending": null,
          "repeatedoutputs": {},
          "replacedby": [],
          "rivals": [],
          "sequences": [
            4294967295
          ],
          "size": 255,
          "tags": [],
          "time": "2023-11-14T22:13:20Z",
          "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58",
          "type": "incoming",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | The four coins of portfolio0. The change of 9000 comes from the payment
-- that a replacement is to replace: the replacement holds it. The coin of
-- 60000 is held by the nosigHash of the payment that is not signed, and the
-- coins of 50000 and 40000 by the txids of the two that are.
heldCoinsText :: Text
heldCoinsText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 5,
          "internal": 5,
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
            "mempool": 1700000000
          },
          "change": true,
          "confirmations": 0,
          "immature": false,
          "lock": "replacement",
          "lockedby": "4ca175f14754e64b45b77841cd2f270f77a036a28cf08b6a735db49a9fb8a151",
          "outpoint": {
            "index": 1,
            "txid": "7b9a3399bef3a7383058044bbc6e9c774b223c5e6bbf4953d0501e853e6e28e7"
          },
          "path": "/1/0",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 9000
        },
        {
          "address": "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
          "addresslabel": "",
          "addresstags": [],
          "block": {
            "height": 800000,
            "position": 0
          },
          "change": false,
          "confirmations": 3,
          "immature": false,
          "lock": "transaction",
          "lockedby": "653f1fd2bc8cc621ef5cd0b32d8df4fea41fa36bb637eebe590c0dbac5a1f4a5",
          "outpoint": {
            "index": 0,
            "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
          },
          "path": "/0/0",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 60000
        },
        {
          "address": "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
          "addresslabel": "",
          "addresstags": [],
          "block": {
            "height": 800000,
            "position": 0
          },
          "change": false,
          "confirmations": 3,
          "immature": false,
          "lock": "transaction",
          "lockedby": "b77cdd9d30e95db52ea58aecba76c93e7c9b1d8941e0bfd153a8479ffb71273f",
          "outpoint": {
            "index": 1,
            "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
          },
          "path": "/0/1",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 50000
        },
        {
          "address": "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr",
          "addresslabel": "",
          "addresstags": [],
          "block": {
            "height": 800000,
            "position": 0
          },
          "change": false,
          "confirmations": 3,
          "immature": false,
          "lock": "transaction",
          "lockedby": "9a3ce536a70a1a963f7583980819dbfd718369156ab900471efc8f0eb0c209b6",
          "outpoint": {
            "index": 2,
            "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
          },
          "path": "/0/2",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 40000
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

-- | The one coin of portfolio1
portfolio1CoinsText :: Text
portfolio1CoinsText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 1,
          "internal": 0,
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
          "address": "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo",
          "addresslabel": "",
          "addresstags": [],
          "block": {
            "height": 800000,
            "position": 0
          },
          "change": false,
          "confirmations": 3,
          "immature": false,
          "lock": "transaction",
          "lockedby": "360760f7326bcaf589b8c7e459e0ce8b10e18b907b737311f7d02a7cf99371a8",
          "outpoint": {
            "index": 5,
            "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
          },
          "path": "/0/0",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 25000
        }
      ],
      "network": "btc",
      "portfolio": 1,
      "synced": true,
      "wallet": 0
    }
  ],
  "type": "coins"
}
|]

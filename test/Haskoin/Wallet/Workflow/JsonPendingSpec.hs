{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | A pending transaction in each of its states, as --json gives it: not
-- signed, signed, sent and not seen yet, in conflict, and a replacement. A
-- program that offers to sign or to send a pending transaction must tell
-- them apart from the answer alone. Above all, it must not offer to send
-- one that was sent. And pendingtxs covers every portfolio, so each row
-- says whose it is.
--
-- Each row is written out once here, and each answer is the text of the
-- rows it holds, between the two ends of the answer ('pendingAnswer'). The
-- texts are compared byte for byte, with the code that hw exits with. The
-- home is 'everyPendingState'. What its history and its coins say
-- meanwhile is in "Haskoin.Wallet.Workflow.JsonHistorySpec".
module Haskoin.Wallet.Workflow.JsonPendingSpec (spec) where

import Data.IORef (modifyIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  statesSpec
  stepsSpec

statesSpec :: Spec
statesSpec =
  describe "The whole answer of pendingtxs --network btc, with --json" $ do
    -- By portfolio, then the newest first
    it "gives a transaction in each state, those of each portfolio with its number" $
      withChainAwayAfterSending pendingChain $ \home chain -> do
        everyPendingState home chain
        jsonText home ["pendingtxs", "--network", "btc"]
          `shouldReturn` (ExitSuccess, pendingAnswer [replacementRow, conflictedRow, sentRow, signedRow, unsignedRow, portfolio1Row])

    it "gives the same rows when portfolio1 is the active portfolio" $
      withChainAwayAfterSending pendingChain $ \home chain -> do
        everyPendingState home chain
        switchTo home 0 1
        jsonText home ["pendingtxs", "--network", "btc"]
          `shouldReturn` (ExitSuccess, pendingAnswer [replacementRow, conflictedRow, sentRow, signedRow, unsignedRow, portfolio1Row])

    it "no longer gives the transaction that was sent, once a sync has found it on the network" $
      withChainAwayAfterSending pendingChain $ \home chain -> do
        everyPendingState home chain
        _ <- answer home ["sync"] []
        datedAsFixtures home
        jsonText home ["pendingtxs", "--network", "btc"]
          `shouldReturn` (ExitSuccess, pendingAnswer [replacementRow, conflictedRow, signedRow, unsignedRow, portfolio1Row])

-- The two steps that change the state of a row
stepsSpec :: Spec
stepsSpec =
  describe "The whole answer of a command that changes a pending transaction, with --json" $ do
    -- Of the five coins of portfolio0, another transaction took the one of
    -- 30000, and the coin of 20000 left 9000 of change: 60000 + 50000 +
    -- 40000 + 9000 = 159000, in 4 coins. The pending transactions hold them
    -- all.
    it "counts in sync the pending transactions in conflict, and hw exits with 0" $
      withChain pendingChain $ \home chain -> do
        pendingPayments home
        modifyIORef chain (takingTx rivalOfPending)
        jsonText home ["sync"] `shouldReturn` (ExitSuccess, conflictSyncText)

    it "says in broadcast that the transaction was sent and why the sync after it failed, and hw exits with 0" $
      withChainAwayAfterSending pendingChain $ \home _ -> do
        pendingPayments home
        jsonText home ["broadcast", "86374fe639980dfe090b0822b6a0bf23fd95d008d1aaecc8189e82c0953d11f6", "--yes"]
          `shouldReturn` (ExitSuccess, broadcastText)

-- | The answer of pendingtxs with the rows given, in their order
pendingAnswer :: [Text] -> Text
pendingAnswer rows =
  [r|{
  "txs": [
|]
    <> Text.intercalate ",\n" rows
    <> [r|
  ],
  "type": "pendingtxs"
}
|]

-- | A payment of 20000 from the coin of 60000, not signed: it has no txid, and
-- its size is that of the transaction once signed. 60000 - 20000 - 1000 =
-- 39000 of change.
unsignedRow :: Text
unsignedRow =
  [r|    {
      "network": "btc",
      "portfolio": 0,
      "tx": {
        "addresstags": {},
        "amount": -21000,
        "block": {
          "mempool": 0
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
          "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj": {
            "label": "",
            "outpoints": [
              {
                "index": 0,
                "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
              }
            ],
            "path": "/0/0",
            "type": "bip44",
            "value": 60000
          }
        },
        "myoutputs": {
          "1NqNFsuS7K3dfF8RnAVr9YYCMvJuF9GCn6": {
            "change": true,
            "label": "",
            "path": "/1/1",
            "type": "bip44",
            "value": 39000
          }
        },
        "network": "btc",
        "nonstdinputs": [],
        "nonstdoutputs": [],
        "otherinputs": {},
        "otheroutputs": {
          "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 20000
        },
        "otherportfolios": {},
        "pastgap": [],
        "pending": {
          "conflicted": false,
          "created": "2023-11-14T22:21:00Z",
          "nosighash": "653f1fd2bc8cc621ef5cd0b32d8df4fea41fa36bb637eebe590c0dbac5a1f4a5",
          "online": false,
          "replaces": [],
          "signed": false
        },
        "repeatedoutputs": {},
        "replacedby": [],
        "rivals": [],
        "sequences": [
          4294967295
        ],
        "size": 226,
        "tags": [],
        "time": null,
        "txid": null,
        "type": "outgoing",
        "types": [
          "bip44"
        ],
        "version": 1
      },
      "wallet": 0
    }|]

-- | A payment of 15000 from the coin of 50000, signed and not sent: it has a
-- txid, and "online" is false. 50000 - 15000 - 1000 = 34000 of change.
signedRow :: Text
signedRow =
  [r|    {
      "network": "btc",
      "portfolio": 0,
      "tx": {
        "addresstags": {},
        "amount": -16000,
        "block": {
          "mempool": 0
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
          "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg": {
            "label": "",
            "outpoints": [
              {
                "index": 1,
                "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
              }
            ],
            "path": "/0/1",
            "type": "bip44",
            "value": 50000
          }
        },
        "myoutputs": {
          "1MZNPWwFwy2CqVgWBq6unPWBWrZTQ7WTnr": {
            "change": true,
            "label": "",
            "path": "/1/2",
            "type": "bip44",
            "value": 34000
          }
        },
        "network": "btc",
        "nonstdinputs": [],
        "nonstdoutputs": [],
        "otherinputs": {},
        "otheroutputs": {
          "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ": 15000
        },
        "otherportfolios": {},
        "pastgap": [],
        "pending": {
          "conflicted": false,
          "created": "2023-11-14T22:22:00Z",
          "nosighash": "e44efe250df8652793b243a2ba898af69b41d1a5b40c5d16b1dbe5321860473b",
          "online": false,
          "replaces": [],
          "signed": true
        },
        "repeatedoutputs": {},
        "replacedby": [],
        "rivals": [],
        "sequences": [
          4294967295
        ],
        "size": 226,
        "tags": [],
        "time": null,
        "txid": "b77cdd9d30e95db52ea58aecba76c93e7c9b1d8941e0bfd153a8479ffb71273f",
        "type": "outgoing",
        "types": [
          "bip44"
        ],
        "version": 1
      },
      "wallet": 0
    }|]

-- | A payment of 10000 from the coin of 40000 that was sent, and that no sync
-- has found yet: "online" is true. 40000 - 10000 - 1000 = 29000 of change.
sentRow :: Text
sentRow =
  [r|    {
      "network": "btc",
      "portfolio": 0,
      "tx": {
        "addresstags": {},
        "amount": -11000,
        "block": {
          "mempool": 0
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
        "pending": {
          "conflicted": false,
          "created": "2023-11-14T22:23:00Z",
          "nosighash": "86374fe639980dfe090b0822b6a0bf23fd95d008d1aaecc8189e82c0953d11f6",
          "online": true,
          "replaces": [],
          "signed": true
        },
        "repeatedoutputs": {},
        "replacedby": [],
        "rivals": [],
        "sequences": [
          4294967295
        ],
        "size": 225,
        "tags": [],
        "time": null,
        "txid": "9a3ce536a70a1a963f7583980819dbfd718369156ab900471efc8f0eb0c209b6",
        "type": "outgoing",
        "types": [
          "bip44"
        ],
        "version": 1
      },
      "wallet": 0
    }|]

-- | A payment of 12000 from the coin of 30000, which another transaction
-- spent: "conflicted" is true. 30000 - 12000 - 1000 = 17000 of change.
conflictedRow :: Text
conflictedRow =
  [r|    {
      "network": "btc",
      "portfolio": 0,
      "tx": {
        "addresstags": {},
        "amount": -13000,
        "block": {
          "mempool": 0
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
        "myoutputs": {
          "1Gkn7EsphiaYuv6XXvG4Kyg3LSfqFMeXHX": {
            "change": true,
            "label": "",
            "path": "/1/4",
            "type": "bip44",
            "value": 17000
          }
        },
        "network": "btc",
        "nonstdinputs": [],
        "nonstdoutputs": [],
        "otherinputs": {},
        "otheroutputs": {
          "1PmNJHnbk7Kct5FMqbEVRxqqR2mXVQKK5P": 12000
        },
        "otherportfolios": {},
        "pastgap": [],
        "pending": {
          "conflicted": true,
          "created": "2023-11-14T22:24:00Z",
          "nosighash": "604b5b151d8e5dc0039cdb7c2a1d21bdf75f1a2e23d27b99607293805b5a0be3",
          "online": false,
          "replaces": [],
          "signed": false
        },
        "repeatedoutputs": {},
        "replacedby": [],
        "rivals": [],
        "sequences": [
          4294967295
        ],
        "size": 226,
        "tags": [],
        "time": null,
        "txid": null,
        "type": "outgoing",
        "types": [
          "bip44"
        ],
        "version": 1
      },
      "wallet": 0
    }|]

-- | A payment of 10000 with a fee of 3000, which replaces 'unminedPayment':
-- "replaces" names it. 20000 - 10000 - 3000 = 7000 of change.
replacementRow :: Text
replacementRow =
  [r|    {
      "network": "btc",
      "portfolio": 0,
      "tx": {
        "addresstags": {},
        "amount": -13000,
        "block": {
          "mempool": 0
        },
        "changeinfee": null,
        "confirmations": 0,
        "contacts": {},
        "dead": false,
        "fee": 3000,
        "feebyte": 13.2,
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
            "value": 7000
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
        "pending": {
          "conflicted": false,
          "created": "2023-11-14T22:25:00Z",
          "nosighash": "4ca175f14754e64b45b77841cd2f270f77a036a28cf08b6a735db49a9fb8a151",
          "online": false,
          "replaces": [
            "7b9a3399bef3a7383058044bbc6e9c774b223c5e6bbf4953d0501e853e6e28e7"
          ],
          "signed": false
        },
        "repeatedoutputs": {},
        "replacedby": [],
        "rivals": [],
        "sequences": [
          4294967295
        ],
        "size": 226,
        "tags": [],
        "time": null,
        "txid": null,
        "type": "outgoing",
        "types": [
          "bip44"
        ],
        "version": 1
      },
      "wallet": 0
    }|]

-- | A payment of 24000 from the coin of 25000 of portfolio1, with no change
portfolio1Row :: Text
portfolio1Row =
  [r|    {
      "network": "btc",
      "portfolio": 1,
      "tx": {
        "addresstags": {},
        "amount": -25000,
        "block": {
          "mempool": 0
        },
        "changeinfee": null,
        "confirmations": 0,
        "contacts": {},
        "dead": false,
        "fee": 1000,
        "feebyte": 5.2,
        "inputlabels": {},
        "keptaddresstags": [],
        "label": "",
        "locktime": 0,
        "myinputs": {
          "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo": {
            "label": "",
            "outpoints": [
              {
                "index": 5,
                "txid": "46783d3155f3e9bd1f0726a365d2833bf7ade7f1888075e1e2013d0d3f1aca58"
              }
            ],
            "path": "/0/0",
            "type": "bip44",
            "value": 25000
          }
        },
        "myoutputs": {},
        "network": "btc",
        "nonstdinputs": [],
        "nonstdoutputs": [],
        "otherinputs": {},
        "otheroutputs": {
          "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 24000
        },
        "otherportfolios": {},
        "pastgap": [],
        "pending": {
          "conflicted": false,
          "created": "2023-11-14T22:26:00Z",
          "nosighash": "360760f7326bcaf589b8c7e459e0ce8b10e18b907b737311f7d02a7cf99371a8",
          "online": false,
          "replaces": [],
          "signed": false
        },
        "repeatedoutputs": {},
        "replacedby": [],
        "rivals": [],
        "sequences": [
          4294967295
        ],
        "size": 192,
        "tags": [],
        "time": null,
        "txid": null,
        "type": "outgoing",
        "types": [
          "bip44"
        ],
        "version": 1
      },
      "wallet": 0
    }|]

-- | The sync of portfolio0, which finds a payment in conflict, and of
-- portfolio1. One new transaction changed the first: the one that took the
-- coin.
conflictSyncText :: Text
conflictSyncText =
  [r|{
  "contactsheld": [],
  "notserved": [],
  "notsynced": [],
  "syncres": [
    {
      "balance": {
        "coins": 4,
        "confirmed": 150000,
        "spendable": 0,
        "total": 159000,
        "unconfirmed": 9000
      },
      "bestblock": "0000000000000000000000000000000000000000000000000000000000000000",
      "bestheight": 800002,
      "coinupdates": 1,
      "conflicted": 1,
      "discovered": 0,
      "locksmoved": [],
      "network": "btc",
      "notlisted": [],
      "notpublished": [],
      "portfolio": 0,
      "rebroadcast": 0,
      "tokencoins": [],
      "txupdates": 1,
      "wallet": 0
    },
    {
      "balance": {
        "coins": 1,
        "confirmed": 25000,
        "spendable": 0,
        "total": 25000,
        "unconfirmed": 0
      },
      "bestblock": "0000000000000000000000000000000000000000000000000000000000000000",
      "bestheight": 800002,
      "coinupdates": 0,
      "conflicted": 0,
      "discovered": 0,
      "locksmoved": [],
      "network": "btc",
      "notlisted": [],
      "notpublished": [],
      "portfolio": 1,
      "rebroadcast": 0,
      "tokencoins": [],
      "txupdates": 0,
      "wallet": 0
    }
  ],
  "type": "sync",
  "wallets": [
    {
      "description": "",
      "fingerprint": "bc560f95",
      "portfolios": [
        {
          "active": true,
          "created": "2023-11-14T22:13:20Z",
          "description": "",
          "portfolio": 0
        },
        {
          "active": false,
          "created": "2023-11-14T22:13:20Z",
          "description": "",
          "portfolio": 1
        }
      ],
      "wallet": 0
    }
  ]
}
|]

-- | The payment of 'sentRow', as broadcast answers with it once it is sent
broadcastText :: Text
broadcastText =
  [r|{
  "network": "btc",
  "portfolio": 0,
  "synced": [],
  "syncerror": "The store at http://127.0.0.1:1/btc/ answered with an error hw could not read: HTTP 502. The server behind this address is down or too busy: try again later.",
  "tx": {
    "addresstags": {},
    "amount": -11000,
    "block": {
      "mempool": 0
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
    "pending": {
      "conflicted": false,
      "created": "2023-11-14T22:23:00Z",
      "nosighash": "86374fe639980dfe090b0822b6a0bf23fd95d008d1aaecc8189e82c0953d11f6",
      "online": true,
      "replaces": [],
      "signed": true
    },
    "repeatedoutputs": {},
    "replacedby": [],
    "rivals": [],
    "sequences": [
      4294967295
    ],
    "size": 225,
    "tags": [],
    "time": null,
    "txid": "9a3ce536a70a1a963f7583980819dbfd718369156ab900471efc8f0eb0c209b6",
    "type": "outgoing",
    "types": [
      "bip44"
    ],
    "version": 1
  },
  "type": "tx",
  "wallet": 0
}
|]

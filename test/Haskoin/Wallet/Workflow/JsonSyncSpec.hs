{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | A sync that reaches the server of one network and not that of another,
-- and what the listings then say, with --json. A program must not show
-- zeros for a network that no sync ever read: nobody knows what the
-- portfolio holds there. And a synced network where it holds nothing is a
-- zero that is known. The key "synced" tells the two apart.
--
-- The home shows btc and bch, with a receiving address on each. The server
-- of bch is down, so bch never synced. The texts are compared byte for
-- byte, with the code that hw exits with.
module Haskoin.Wallet.Workflow.JsonSyncSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  partialSpec
  unavailableSpec
  zeroSpec

-- | What hw answers in the home of 'withBchDown', once a sync has read
-- btc alone
answerAfterSync :: Chain -> [String] -> IO (ExitCode, Text)
answerAfterSync chain args =
  withBchDown chain $ \home -> do
    (code, _) <- jsonText home ["sync"]
    code `shouldBe` ExitFailure 1
    jsonText home args

partialSpec :: Spec
partialSpec = do
  describe "The whole answer of sync when the server of bch is down, with --json" $ do
    it "gives the sync of btc, and names bch with the failure of its server, and hw exits with 1" $
      withBchDown paidChain (`jsonText` ["sync"]) `shouldReturn` (ExitFailure 1, partialSyncText)

    it "is an error when bch is the one network asked for, and hw exits with 1" $
      withBchDown paidChain (`jsonText` ["sync", "--network", "bch"]) `shouldReturn` (ExitFailure 1, nothingSyncedText)

    -- fees asks the server of one network, and fails as that sync does
    it "is the same error, with the reason and the network, for another command on bch alone" $
      withBchDown paidChain (`jsonText` ["fees", "--network", "bch"]) `shouldReturn` (ExitFailure 1, nothingSyncedText)

  describe "The same sync with --events" $ do
    it "gives the same answer on stdout, and hw exits with 1" $
      withBchDown paidChain (\home -> (\run -> (eventsExit run, eventsOut run)) <$> syncByEvents home [] [])
        `shouldReturn` (ExitFailure 1, partialSyncText)

    -- The counts of the addresses found are left out: how many of them
    -- hw writes depends on the speed of the run
    it "names the health check of both networks, then the steps of btc alone: no event is about the pool of bch" $
      withBchDown paidChain (\home -> filter (not . ("\"step\":\"lookingforaddresses\"" `Text.isInfixOf`)) . eventsErr <$> syncByEvents home [] [])
        `shouldReturn` [ "{\"event\":\"progress\",\"operation\":\"sync\",\"network\":\"btc\",\"step\":\"checkinghealth\"}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"network\":\"bch\",\"step\":\"checkinghealth\"}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"checkingstore\"}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"readingbalances\",\"done\":0,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"readingbalances\",\"done\":1,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"listingtransactions\",\"done\":0,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"listingtransactions\",\"done\":1,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"fetchingtransactions\",\"done\":0,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"fetchingtransactions\",\"done\":1,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"readingcoins\",\"done\":0,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"readingcoins\",\"done\":1,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"fetchingrawtransactions\",\"done\":0,\"total\":1}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"fetchingrawtransactions\",\"done\":1,\"total\":1}"
                       ]

  describe "The whole answer of sync when the address of bch is that of the store of btc, with --json" $ do
    it "gives the sync of btc, and names bch with the reason wrongnetwork, and hw exits with 1" $
      withBchDown paidChain (\home -> misnameStore home "bch" "btc" >> jsonText home ["sync"])
        `shouldReturn` (ExitFailure 1, partialSyncAnswer wrongNetworkRow)

    it "is an error with the reason wrongnetwork and the network when bch is the one network asked for" $
      withBchDown paidChain (\home -> misnameStore home "bch" "btc" >> jsonText home ["sync", "--network", "bch"])
        `shouldReturn` (ExitFailure 1, wrongNetworkText)

  -- The server answers 404 for bch. hw cannot tell a server that dropped
  -- the network from an address with a wrong path, so it gives no reason.
  describe "The whole answer of sync when the server has no store of bch, with --json" $
    it "gives the sync of btc, and names bch with the failure alone, without a reason, and hw exits with 1" $
      withBchMissing paidChain (`jsonText` ["sync"]) `shouldReturn` (ExitFailure 1, partialSyncAnswer noStoreRow)

-- 50000 on btc, and nothing known of bch
unavailableSpec :: Spec
unavailableSpec =
  describe "The whole answer of a listing after btc synced and bch did not, with --json" $ do
    it "says in portfolios that bch is not synced, beside its zeros" $
      answerAfterSync paidChain ["portfolios"]
        `shouldReturn` (ExitSuccess, portfoliosAnswer paidBalance)

    it "has in balances a group for bch that is not synced, with zeros and no address" $
      answerAfterSync paidChain ["balances"] `shouldReturn` (ExitSuccess, partialBalancesText)

    it "has in coins a group for bch that is not synced, with no coin" $
      answerAfterSync paidChain ["coins"] `shouldReturn` (ExitSuccess, partialCoinsText)

    it "has in txs a group for bch that is not synced, with no transaction" $
      answerAfterSync paidChain ["txs", "--network", "bch"] `shouldReturn` (ExitSuccess, notSyncedTxsText)

    it "says in addresses that the address of bch is not synced, beside its zeros" $
      answerAfterSync paidChain ["addresses"] `shouldReturn` (ExitSuccess, partialAddressesText)

-- btc is synced, and its chain has no transaction
zeroSpec :: Spec
zeroSpec =
  describe "The whole answer of a listing after btc synced with nothing there, with --json" $ do
    it "says in portfolios that btc is synced, beside its zeros" $
      answerAfterSync emptyChain ["portfolios"]
        `shouldReturn` (ExitSuccess, portfoliosAnswer zeroBalance)

    it "has in balances no group for btc, and one for bch, which is not synced" $
      answerAfterSync emptyChain ["balances"] `shouldReturn` (ExitSuccess, zeroBalancesText)

    it "has no group in txs for btc" $
      answerAfterSync emptyChain ["txs", "--network", "btc"] `shouldReturn` (ExitSuccess, zeroTxsText)
  where
    emptyChain = Chain 800002 []

-- | btc synced with the payment of 50000, one new transaction and one new
-- coin, and bch not synced, since its server is down
partialSyncText :: Text
partialSyncText = partialSyncAnswer downRow

-- | The row of bch when its server is down
downRow :: Text
downRow =
  [r|      "error": "The store at http://127.0.0.1:1/bch/ answered with an error hw could not read: HTTP 502. The server behind this address is down or too busy: try again later.",
      "network": "bch",
      "reason": "serverdown"
|]

-- | The row of bch when its address is that of the store of btc
wrongNetworkRow :: Text
wrongNetworkRow =
  [r|      "error": "The store at http://127.0.0.1:1/btc/ serves \"btc\", not bch. Check the key host-bch of the configuration file",
      "network": "bch",
      "reason": "wrongnetwork"
|]

-- | The row of bch when the server has no store of bch
noStoreRow :: Text
noStoreRow =
  [r|      "error": "There is no haskoin-store at http://127.0.0.1:1/bch/: the server answered its health check with 404 Not Found. Check the key host-bch of the configuration file. To leave bch without a server:\n  hw setconfig --host bch=offline",
      "network": "bch"
|]

-- | The answer of a sync that read btc, with the payment of 50000, one
-- new transaction and one new coin, and left out bch, with the row of
-- bch given
partialSyncAnswer :: Text -> Text
partialSyncAnswer bchRow =
  [r|{
  "contactsheld": [],
  "notserved": [],
  "notsynced": [
    {
|]
    <> bchRow
    <> [r|    }
  ],
  "syncres": [
    {
      "balance": {
        "coins": 1,
        "confirmed": 50000,
        "spendable": 50000,
        "total": 50000,
        "unconfirmed": 0
      },
      "bestblock": "0000000000000000000000000000000000000000000000000000000000000000",
      "bestheight": 800002,
      "coinupdates": 1,
      "conflicted": 0,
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
        }
      ],
      "wallet": 0
    }
  ]
}
|]

-- | No network could be synced
nothingSyncedText :: Text
nothingSyncedText =
  [r|{
  "error": "The store at http://127.0.0.1:1/bch/ answered with an error hw could not read: HTTP 502. The server behind this address is down or too busy: try again later.",
  "network": "bch",
  "reason": "serverdown",
  "type": "error"
}
|]

-- | No network could be synced: the one asked for has the store of btc
-- at its address
wrongNetworkText :: Text
wrongNetworkText =
  [r|{
  "error": "The store at http://127.0.0.1:1/btc/ serves \"btc\", not bch. Check the key host-bch of the configuration file",
  "network": "bch",
  "reason": "wrongnetwork",
  "type": "error"
}
|]

-- | The answer of portfolios with the balance given on btc: portfolio0 on
-- btc, which is synced, and on bch, which is not
portfoliosAnswer :: Text -> Text
portfoliosAnswer btcBalance =
  [r|{
  "portfolios": [
    {
      "active": true,
      "created": "2023-11-14T22:13:20Z",
      "description": "",
      "fingerprint": "bc560f95",
      "name": "portfolio0",
      "networks": [
        {
          "accounts": [
            {
              "derivation": "/44'/0'/0'",
              "descriptor": "pkh([bc560f95/44h/0h/0h]xpub6CHK45s4QJWpodaMQQBtCt5KUhCdBBb7Xj4pGtZG8x6HFeCp7W9ZtZdZaxA34YtFAhuebiKqLqHLYoB8HDadGutW8kEH4HeMdeS1KJz8Uah/<0;1>/*)#vq597j87",
              "slip132": "xpub6CHK45s4QJWpodaMQQBtCt5KUhCdBBb7Xj4pGtZG8x6HFeCp7W9ZtZdZaxA34YtFAhuebiKqLqHLYoB8HDadGutW8kEH4HeMdeS1KJz8Uah",
              "type": "bip44",
              "xpubkey": "xpub6CHK45s4QJWpodaMQQBtCt5KUhCdBBb7Xj4pGtZG8x6HFeCp7W9ZtZdZaxA34YtFAhuebiKqLqHLYoB8HDadGutW8kEH4HeMdeS1KJz8Uah"
            },
            {
              "derivation": "/84'/0'/0'",
              "descriptor": "wpkh([bc560f95/84h/0h/0h]xpub6CQF8An9YzRXpzoY1EtZNfzJyZHw4ZLJPymPJQ5N2Huj693bio75z3fhNUq6unam47GaZQanRezUbkhMZosNyZBrGT9NExM1fa8uwdaWnoV/<0;1>/*)#5nktextl",
              "slip132": "zpub6r4mjW7yrMWVXbBmfxTonrBKKVapwoKJECopsBs8nJfVCLg4E7SDEAyyQtkGubtbsPWC4MmuLyhaNKvV1ChQa2Z418YDQmyzD2GCiogfbAh",
              "type": "bip84",
              "xpubkey": "xpub6CQF8An9YzRXpzoY1EtZNfzJyZHw4ZLJPymPJQ5N2Huj693bio75z3fhNUq6unam47GaZQanRezUbkhMZosNyZBrGT9NExM1fa8uwdaWnoV"
            }
          ],
          "addresses": 1,
|]
    <> btcBalance
    <> [r|          "lastsync": {
            "block": "0000000000000000000000000000000000000000000000000000000000000000",
            "blocktime": "2023-11-14T22:13:20Z",
            "height": 800002,
            "time": "2023-11-14T22:30:00Z"
          },
          "network": "btc",
          "stale": false,
          "synced": true
        },
        {
          "accounts": [
            {
              "derivation": "/44'/145'/0'",
              "descriptor": "pkh([bc560f95/44h/145h/0h]xpub6DXWb36CzdZvWbtSrYQkbxtapXciSuuQYJhtg4ysKAcppi5bjxxHPBNgZRyabXmF1WLotb4wVoqzGB7beYL1SLoHTd4xPCQnFRkXXt2NXTB/<0;1>/*)#trhxkymx",
              "slip132": "xpub6DXWb36CzdZvWbtSrYQkbxtapXciSuuQYJhtg4ysKAcppi5bjxxHPBNgZRyabXmF1WLotb4wVoqzGB7beYL1SLoHTd4xPCQnFRkXXt2NXTB",
              "type": "bip44",
              "xpubkey": "xpub6DXWb36CzdZvWbtSrYQkbxtapXciSuuQYJhtg4ysKAcppi5bjxxHPBNgZRyabXmF1WLotb4wVoqzGB7beYL1SLoHTd4xPCQnFRkXXt2NXTB"
            }
          ],
          "addresses": 1,
          "balance": {
            "coins": 0,
            "confirmed": 0,
            "spendable": 0,
            "total": 0,
            "unconfirmed": 0
          },
          "lastsync": null,
          "network": "bch",
          "stale": false,
          "synced": false
        }
      ],
      "portfolio": 0,
      "usedonhidden": false,
      "wallet": 0,
      "walletdescription": ""
    }
  ],
  "type": "portfolios"
}
|]

-- | The balance of btc with the payment of 50000
paidBalance :: Text
paidBalance =
  [r|          "balance": {
            "coins": 1,
            "confirmed": 50000,
            "spendable": 50000,
            "total": 50000,
            "unconfirmed": 0
          },
|]

-- | The balance of btc with nothing there
zeroBalance :: Text
zeroBalance =
  [r|          "balance": {
            "coins": 0,
            "confirmed": 0,
            "spendable": 0,
            "total": 0,
            "unconfirmed": 0
          },
|]

-- | The 50000 of btc, and bch, which is not synced
partialBalancesText :: Text
partialBalancesText =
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
      "addresses": [
        {
          "address": "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
          "balance": {
            "coins": 1,
            "confirmed": 50000,
            "lockedbytag": 0,
            "lockedbytokens": 0,
            "lockedbytx": 0,
            "lockedbyuser": 0,
            "notspendableyet": 0,
            "received": 50000,
            "spendable": 50000,
            "total": 50000,
            "txs": 1,
            "unconfirmed": 0,
            "unspendable": 0
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/0",
          "index": 0,
          "internal": false,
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
        "spendable": 50000,
        "total": 50000,
        "unspendable": 0
      },
      "wallet": 0
    },
    {
      "accounts": [
        {
          "external": 1,
          "internal": 0,
          "type": "bip44"
        }
      ],
      "addresses": [],
      "network": "bch",
      "portfolio": 0,
      "synced": false,
      "total": {
        "lockedbytag": 0,
        "lockedbytokens": 0,
        "lockedbytx": 0,
        "lockedbyuser": 0,
        "notspendableyet": 0,
        "spendable": 0,
        "total": 0,
        "unspendable": 0
      },
      "wallet": 0
    }
  ],
  "type": "balances"
}
|]

-- | The coin of 50000 of btc, and bch, which is not synced
partialCoinsText :: Text
partialCoinsText =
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
          "lock": null,
          "lockedby": null,
          "outpoint": {
            "index": 0,
            "txid": "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e"
          },
          "path": "/0/0",
          "spendable": true,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 50000
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "wallet": 0
    },
    {
      "accounts": [
        {
          "external": 1,
          "internal": 0,
          "type": "bip44"
        }
      ],
      "coins": [],
      "network": "bch",
      "portfolio": 0,
      "synced": false,
      "wallet": 0
    }
  ],
  "type": "coins"
}
|]

-- | An address on each of the two networks, the one of btc synced
partialAddressesText :: Text
partialAddressesText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 1,
          "internal": 0,
          "type": "bip44"
        }
      ],
      "addresses": [
        {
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
          "label": "",
          "synced": true,
          "tags": [],
          "type": "bip44"
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "wallet": 0
    },
    {
      "accounts": [
        {
          "external": 1,
          "internal": 0,
          "type": "bip44"
        }
      ],
      "addresses": [
        {
          "address": "bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u",
          "balance": {
            "coins": 0,
            "confirmed": 0,
            "received": 0,
            "spendable": 0,
            "total": 0,
            "txs": 0,
            "unconfirmed": 0
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/0",
          "index": 0,
          "internal": false,
          "label": "",
          "synced": false,
          "tags": [],
          "type": "bip44"
        }
      ],
      "network": "bch",
      "portfolio": 0,
      "synced": false,
      "wallet": 0
    }
  ],
  "type": "addresses"
}
|]

-- | bch alone, which is not synced
zeroBalancesText :: Text
zeroBalancesText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 1,
          "internal": 0,
          "type": "bip44"
        }
      ],
      "addresses": [],
      "network": "bch",
      "portfolio": 0,
      "synced": false,
      "total": {
        "lockedbytag": 0,
        "lockedbytokens": 0,
        "lockedbytx": 0,
        "lockedbyuser": 0,
        "notspendableyet": 0,
        "spendable": 0,
        "total": 0,
        "unspendable": 0
      },
      "wallet": 0
    }
  ],
  "type": "balances"
}
|]

-- | No group: btc is synced, and has no row
zeroTxsText :: Text
zeroTxsText =
  [r|{
  "groups": [],
  "type": "txs"
}
|]

-- | The group of bch alone, which is not synced
notSyncedTxsText :: Text
notSyncedTxsText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 1,
          "internal": 0,
          "type": "bip44"
        }
      ],
      "network": "bch",
      "portfolio": 0,
      "synced": false,
      "txs": [],
      "wallet": 0
    }
  ],
  "type": "txs"
}
|]

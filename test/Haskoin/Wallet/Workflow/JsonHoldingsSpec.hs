{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | What a funded portfolio holds, as balances, coins, addresses,
-- pendingtxs and portfolios give it with --json. They are five views of one
-- home, 'fundedLedger', so a program can check one with another: the total
-- of balances is that of its coins, and the coin that a pending payment
-- holds names that payment. The history of the same home is in
-- "Haskoin.Wallet.Workflow.JsonLedgerSpec".
--
-- A row is written out once here, and each answer is the text of the rows
-- it holds, between the two ends of the answer. The texts are compared
-- byte for byte, with the code that hw exits with.
module Haskoin.Wallet.Workflow.JsonHoldingsSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  balancesSpec
  coinsSpec
  addressesSpec
  pendingAndPortfoliosSpec

-- The portfolio holds 30000 + 25000 + 20000 + 15000 + 9000 = 99000, and can
-- spend 15000 of them. The rest is 99000 - 15000 = 84000.
balancesSpec :: Spec
balancesSpec =
  describe "The whole answer of balances --network btc, with --json" $ do
    it "gives each address that holds coins, the largest total first, and why the rest of the total cannot be spent" $
      answerInLedger ["balances", "--network", "btc"]
        `shouldReturn` (ExitSuccess, balancesAnswer totalOfAll [lockedBalance, savingsBalance, unconfirmedBalance, spendableBalance, heldBalance])

    -- The tag savings is on one address, which holds 25000
    it "adds up under a filter the addresses that have the tag, and no other" $
      answerInLedger ["balances", "--network", "btc", "--tag", "savings"]
        `shouldReturn` (ExitSuccess, balancesAnswer totalOfSavings [savingsBalance])

    it "gives the total of the whole network on a page that lists a part of its addresses" $
      answerInLedger ["balances", "--network", "btc", "--max", "1"]
        `shouldReturn` (ExitSuccess, balancesAnswer totalOfAll [lockedBalance])

coinsSpec :: Spec
coinsSpec =
  describe "The whole answer of coins --network btc, with --json" $ do
    it "gives each coin, the newest first, with what locks it and the pending transaction that holds it" $
      answerInLedger ["coins", "--network", "btc"]
        `shouldReturn` (ExitSuccess, coinsAnswer [unconfirmedCoin, spendableCoin, savingsCoin, lockedCoin, heldCoin])

    it "gives under a filter the coins at the addresses that have the tag" $
      answerInLedger ["coins", "--network", "btc", "--tag", "savings"]
        `shouldReturn` (ExitSuccess, coinsAnswer [savingsCoin])

    it "goes on after the coin that --after names, for as many as --max says" $
      answerInLedger ["coins", "--network", "btc", "--max", "2", "--after", "110d15f92828a2049d6379d0bcfb3867ba6cc947c3b1bbc12eff0d1a96c21cba:0"]
        `shouldReturn` (ExitSuccess, coinsAnswer [savingsCoin, lockedCoin])

addressesSpec :: Spec
addressesSpec =
  describe "The whole answer of addresses --network btc, with --json" $ do
    -- /0/0 received 50000 and spent them: it holds 0, and has 2
    -- transactions
    it "gives the receiving addresses, the newest first, a spent one with the count of its transactions" $
      answerInLedger ["addresses", "--network", "btc"]
        `shouldReturn` (ExitSuccess, receivingText)

    -- /1/1 is the change address of the pending payment, which no
    -- transaction of the chain pays yet
    it "gives the change addresses with --change, and no other" $
      answerInLedger ["addresses", "--network", "btc", "--change"]
        `shouldReturn` (ExitSuccess, changeText)

pendingAndPortfoliosSpec :: Spec
pendingAndPortfoliosSpec =
  describe "The whole answer of a listing of every portfolio, with --json" $ do
    -- 5000 to the landlord and 1000 of fee: the portfolio loses 6000. Its
    -- nosigHash is the one that the coin of 9000 names.
    it "gives in pendingtxs the payment that holds a coin, with its wallet, its portfolio and its network" $
      answerInLedger ["pendingtxs", "--network", "btc"]
        `shouldReturn` (ExitSuccess, pendingText)

    -- btc: the 99000 of balances, 79000 of them in a block. 5 receiving
    -- addresses and 2 change addresses. bch: synced, and nothing there.
    it "gives in portfolios what each network holds, a synced network that holds nothing with zeros" $
      answerInLedger ["portfolios"]
        `shouldReturn` (ExitSuccess, portfoliosText)

-- | The answer of balances with the total and the addresses given
balancesAnswer :: Text -> [Text] -> Text
balancesAnswer total rows =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 5,
          "internal": 2,
          "type": "bip44"
        },
        {
          "external": 0,
          "internal": 0,
          "type": "bip84"
        }
      ],
      "addresses": [
|]
    <> Text.intercalate ",\n" rows
    <> [r|
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
|]
    <> total
    <> [r|,
      "wallet": 0
    }
  ],
  "type": "balances"
}
|]

-- | The total of the network: 25000 locked by the tag, 9000 by the pending
-- payment, 30000 by lockcoin, and 20000 that wait for a confirmation
totalOfAll :: Text
totalOfAll =
  [r|      "total": {
        "lockedbytag": 25000,
        "lockedbytokens": 0,
        "lockedbytx": 9000,
        "lockedbyuser": 30000,
        "notspendableyet": 20000,
        "spendable": 15000,
        "total": 99000,
        "unspendable": 84000
      }|]

-- | The total of the address with the tag savings
totalOfSavings :: Text
totalOfSavings =
  [r|      "total": {
        "lockedbytag": 25000,
        "lockedbytokens": 0,
        "lockedbytx": 0,
        "lockedbyuser": 0,
        "notspendableyet": 0,
        "spendable": 0,
        "total": 25000,
        "unspendable": 25000
      }|]

-- | The address of the coin of 30000 that lockcoin locks
lockedBalance :: Text
lockedBalance =
  [r|        {
          "address": "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
          "balance": {
            "coins": 1,
            "confirmed": 30000,
            "lockedbytag": 0,
            "lockedbytokens": 0,
            "lockedbytx": 0,
            "lockedbyuser": 30000,
            "notspendableyet": 0,
            "received": 30000,
            "spendable": 0,
            "total": 30000,
            "txs": 1,
            "unconfirmed": 0,
            "unspendable": 30000
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/1",
          "index": 1,
          "internal": false,
          "label": "",
          "tags": [],
          "type": "bip44"
        }|]

-- | The address of the 25000 that its tag locks
savingsBalance :: Text
savingsBalance =
  [r|        {
          "address": "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr",
          "balance": {
            "coins": 1,
            "confirmed": 25000,
            "lockedbytag": 25000,
            "lockedbytokens": 0,
            "lockedbytx": 0,
            "lockedbyuser": 0,
            "notspendableyet": 0,
            "received": 25000,
            "spendable": 0,
            "total": 25000,
            "txs": 1,
            "unconfirmed": 0,
            "unspendable": 25000
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/2",
          "index": 2,
          "internal": false,
          "label": "",
          "tags": [
            {
              "color": null,
              "name": "savings"
            }
          ],
          "type": "bip44"
        }|]

-- | The address of the 20000 that no block has
unconfirmedBalance :: Text
unconfirmedBalance =
  [r|        {
          "address": "1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx",
          "balance": {
            "coins": 1,
            "confirmed": 0,
            "lockedbytag": 0,
            "lockedbytokens": 0,
            "lockedbytx": 0,
            "lockedbyuser": 0,
            "notspendableyet": 20000,
            "received": 20000,
            "spendable": 0,
            "total": 20000,
            "txs": 1,
            "unconfirmed": 20000,
            "unspendable": 20000
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/4",
          "index": 4,
          "internal": false,
          "label": "",
          "tags": [],
          "type": "bip44"
        }|]

-- | The address of the 15000 that the portfolio can spend
spendableBalance :: Text
spendableBalance =
  [r|        {
          "address": "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1",
          "balance": {
            "coins": 1,
            "confirmed": 15000,
            "lockedbytag": 0,
            "lockedbytokens": 0,
            "lockedbytx": 0,
            "lockedbyuser": 0,
            "notspendableyet": 0,
            "received": 15000,
            "spendable": 15000,
            "total": 15000,
            "txs": 1,
            "unconfirmed": 0,
            "unspendable": 0
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/3",
          "index": 3,
          "internal": false,
          "label": "",
          "tags": [],
          "type": "bip44"
        }|]

-- | The change address of the 9000 that the pending payment spends
heldBalance :: Text
heldBalance =
  [r|        {
          "address": "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn",
          "balance": {
            "coins": 1,
            "confirmed": 9000,
            "lockedbytag": 0,
            "lockedbytokens": 0,
            "lockedbytx": 9000,
            "lockedbyuser": 0,
            "notspendableyet": 0,
            "received": 9000,
            "spendable": 0,
            "total": 9000,
            "txs": 1,
            "unconfirmed": 0,
            "unspendable": 9000
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/1/0",
          "index": 0,
          "internal": true,
          "label": "",
          "tags": [],
          "type": "bip44"
        }|]

-- | The answer of coins with the rows given, in their order
coinsAnswer :: [Text] -> Text
coinsAnswer rows =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 5,
          "internal": 2,
          "type": "bip44"
        },
        {
          "external": 0,
          "internal": 0,
          "type": "bip84"
        }
      ],
      "coins": [
|]
    <> Text.intercalate ",\n" rows
    <> [r|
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

-- | The coin of 20000: nothing locks it, and it cannot be spent before it
-- has a confirmation
unconfirmedCoin :: Text
unconfirmedCoin =
  [r|        {
          "address": "1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx",
          "addresslabel": "",
          "addresstags": [],
          "block": {
            "mempool": 1700000000
          },
          "change": false,
          "confirmations": 0,
          "immature": false,
          "lock": null,
          "lockedby": null,
          "outpoint": {
            "index": 0,
            "txid": "02cf4346e56cf3c8f20552fe89643540546b7621894f6fe12c18207f3a28eed8"
          },
          "path": "/0/4",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 20000
        }|]

-- | The coin of 15000, which the portfolio can spend
spendableCoin :: Text
spendableCoin =
  [r|        {
          "address": "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1",
          "addresslabel": "",
          "addresstags": [],
          "block": {
            "height": 800002,
            "position": 1
          },
          "change": false,
          "confirmations": 1,
          "immature": false,
          "lock": null,
          "lockedby": null,
          "outpoint": {
            "index": 0,
            "txid": "110d15f92828a2049d6379d0bcfb3867ba6cc947c3b1bbc12eff0d1a96c21cba"
          },
          "path": "/0/3",
          "spendable": true,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 15000
        }|]

-- | The coin of 25000, which the tag of its address locks
savingsCoin :: Text
savingsCoin =
  [r|        {
          "address": "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr",
          "addresslabel": "",
          "addresstags": [
            {
              "color": null,
              "name": "savings"
            }
          ],
          "block": {
            "height": 800002,
            "position": 0
          },
          "change": false,
          "confirmations": 1,
          "immature": false,
          "lock": "tag",
          "lockedby": null,
          "outpoint": {
            "index": 0,
            "txid": "e7c30365c94bbaff97cedba3404bfa1eb06559a5db783d36efcc446f671010ec"
          },
          "path": "/0/2",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 25000
        }|]

-- | The coin of 30000, which lockcoin locks, with the label of its
-- transaction
lockedCoin :: Text
lockedCoin =
  [r|        {
          "address": "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
          "addresslabel": "",
          "addresstags": [],
          "block": {
            "height": 800001,
            "position": 1
          },
          "change": false,
          "confirmations": 2,
          "immature": false,
          "lock": "user",
          "lockedby": null,
          "outpoint": {
            "index": 0,
            "txid": "cfd85d6514c0652d704937aa77469865d4c121f8cda44bf6002227efe2a729e9"
          },
          "path": "/0/1",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "Invoice 17",
          "type": "bip44",
          "value": 30000
        }|]

-- | The change of 9000, which the pending payment spends: "lockedby" is the
-- nosigHash of that payment, which is not signed
heldCoin :: Text
heldCoin =
  [r|        {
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
          "lock": "transaction",
          "lockedby": "4d1fb953d460624cdd94328e5ee01627e433211901e17d20889917fba55ac558",
          "outpoint": {
            "index": 1,
            "txid": "1b83d68a2a81fc17851db45579484435b3932b20192fb192988f47974a95e361"
          },
          "path": "/1/0",
          "spendable": false,
          "time": "2023-11-14T22:13:20Z",
          "txlabel": "",
          "type": "bip44",
          "value": 9000
        }|]

-- | The five receiving addresses
receivingText :: Text
receivingText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 5,
          "internal": 2,
          "type": "bip44"
        }
      ],
      "addresses": [
        {
          "address": "1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx",
          "balance": {
            "coins": 1,
            "confirmed": 0,
            "received": 20000,
            "spendable": 0,
            "total": 20000,
            "txs": 1,
            "unconfirmed": 20000
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/4",
          "index": 4,
          "internal": false,
          "label": "",
          "synced": true,
          "tags": [],
          "type": "bip44"
        },
        {
          "address": "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1",
          "balance": {
            "coins": 1,
            "confirmed": 15000,
            "received": 15000,
            "spendable": 15000,
            "total": 15000,
            "txs": 1,
            "unconfirmed": 0
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/3",
          "index": 3,
          "internal": false,
          "label": "",
          "synced": true,
          "tags": [],
          "type": "bip44"
        },
        {
          "address": "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr",
          "balance": {
            "coins": 1,
            "confirmed": 25000,
            "received": 25000,
            "spendable": 0,
            "total": 25000,
            "txs": 1,
            "unconfirmed": 0
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/2",
          "index": 2,
          "internal": false,
          "label": "",
          "synced": true,
          "tags": [
            {
              "color": null,
              "name": "savings"
            }
          ],
          "type": "bip44"
        },
        {
          "address": "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
          "balance": {
            "coins": 1,
            "confirmed": 30000,
            "received": 30000,
            "spendable": 0,
            "total": 30000,
            "txs": 1,
            "unconfirmed": 0
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/0/1",
          "index": 1,
          "internal": false,
          "label": "",
          "synced": true,
          "tags": [],
          "type": "bip44"
        },
        {
          "address": "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
          "balance": {
            "coins": 0,
            "confirmed": 0,
            "received": 50000,
            "spendable": 0,
            "total": 0,
            "txs": 2,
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
    }
  ],
  "type": "addresses"
}
|]

-- | The two change addresses. The coin of the first one is the 9000 that the
-- pending payment holds, so nothing of its total can be spent.
changeText :: Text
changeText =
  [r|{
  "groups": [
    {
      "accounts": [
        {
          "external": 5,
          "internal": 2,
          "type": "bip44"
        }
      ],
      "addresses": [
        {
          "address": "1NqNFsuS7K3dfF8RnAVr9YYCMvJuF9GCn6",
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
          "derivation": "/1/1",
          "index": 1,
          "internal": true,
          "label": "",
          "synced": true,
          "tags": [],
          "type": "bip44"
        },
        {
          "address": "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn",
          "balance": {
            "coins": 1,
            "confirmed": 9000,
            "received": 9000,
            "spendable": 0,
            "total": 9000,
            "txs": 1,
            "unconfirmed": 0
          },
          "created": "2023-11-14T22:13:20Z",
          "derivation": "/1/0",
          "index": 0,
          "internal": true,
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
    }
  ],
  "type": "addresses"
}
|]

-- | The payment of 5000 from the coin of 9000, with 9000 - 5000 - 1000 =
-- 3000 of change. 1000 of fee for the 226 bytes of its size once signed
-- are 4.42 a byte.
pendingText :: Text
pendingText =
  [r|{
  "txs": [
    {
      "network": "btc",
      "portfolio": 0,
      "tx": {
        "addresstags": {},
        "amount": -6000,
        "block": {
          "mempool": 0
        },
        "changeinfee": null,
        "confirmations": 0,
        "contacts": {
          "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ": {
            "address": "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ",
            "created": "2023-11-14T22:13:20Z",
            "label": "Landlord",
            "tags": [
              {
                "color": null,
                "name": "rent"
              }
            ]
          }
        },
        "dead": false,
        "fee": 1000,
        "feebyte": 4.4,
        "inputlabels": {},
        "keptaddresstags": [],
        "label": "Deposit",
        "locktime": 0,
        "myinputs": {
          "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn": {
            "label": "",
            "outpoints": [
              {
                "index": 1,
                "txid": "1b83d68a2a81fc17851db45579484435b3932b20192fb192988f47974a95e361"
              }
            ],
            "path": "/1/0",
            "type": "bip44",
            "value": 9000
          }
        },
        "myoutputs": {
          "1NqNFsuS7K3dfF8RnAVr9YYCMvJuF9GCn6": {
            "change": true,
            "label": "",
            "path": "/1/1",
            "type": "bip44",
            "value": 3000
          }
        },
        "network": "btc",
        "nonstdinputs": [],
        "nonstdoutputs": [],
        "otherinputs": {},
        "otheroutputs": {
          "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ": 5000
        },
        "otherportfolios": {},
        "pastgap": [],
        "pending": {
          "conflicted": false,
          "created": "2023-11-14T22:21:00Z",
          "nosighash": "4d1fb953d460624cdd94328e5ee01627e433211901e17d20889917fba55ac558",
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
    }
  ],
  "type": "pendingtxs"
}
|]

-- | portfolio0 on btc and on bch
portfoliosText :: Text
portfoliosText =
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
          "addresses": 7,
          "balance": {
            "coins": 5,
            "confirmed": 79000,
            "spendable": 15000,
            "total": 99000,
            "unconfirmed": 20000
          },
          "lastsync": {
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
          "addresses": 0,
          "balance": {
            "coins": 0,
            "confirmed": 0,
            "spendable": 0,
            "total": 0,
            "unconfirmed": 0
          },
          "lastsync": {
            "block": "0000000000000000000000000000000000000000000000000000000000000000",
            "blocktime": "2023-11-14T22:13:20Z",
            "height": 800002,
            "time": "2023-11-14T22:30:00Z"
          },
          "network": "bch",
          "stale": false,
          "synced": true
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

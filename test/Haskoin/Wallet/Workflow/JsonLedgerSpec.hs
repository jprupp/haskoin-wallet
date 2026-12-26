{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The history of a funded portfolio as txs gives it with --json: whole,
-- filtered by a tag, and page by page. A program that keeps a ledger, as
-- the desktop app does, reads the rows of txs and the balance beside each.
-- It must be able to trust that a filter or a page leaves rows out, and
-- changes nothing in the rows it keeps: the balance of a row is that of
-- the whole history.
--
-- So each row is written out once here, and each answer is the text of the
-- rows it holds, between the two ends of the answer ('ledgerAnswer'). The
-- texts are compared byte for byte, with the code that hw exits with. The
-- home is 'fundedLedger', and its chain 'ledgerChain'. The other answers
-- of that home are in "Haskoin.Wallet.Workflow.JsonHoldingsSpec".
module Haskoin.Wallet.Workflow.JsonLedgerSpec (spec) where

import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  wholeSpec
  filterSpec
  pageSpec
  refusalSpec

-- The payments, from the oldest: 50000 received, 41000 spent (40000 to the
-- landlord and 1000 of fee), then 30000, 25000, 15000 and 20000 received.
-- The balances after each: 50000, 9000, 39000, 64000, 79000 and 99000.
wholeSpec :: Spec
wholeSpec =
  describe "The whole answer of txs --network btc, with --json" $
    it "lists every transaction, the newest first, each with what the portfolio held after it" $
      answerInLedger ["txs", "--network", "btc"]
        `shouldReturn` (ExitSuccess, ledgerAnswer [unconfirmedRow, refundRow, savingsRow, invoiceRow, rentRow [r|[]|], firstRow])

filterSpec :: Spec
filterSpec =
  describe "The whole answer of txs with a filter of tags, with --json" $ do
    -- The invoice alone has the tag salary: it keeps its 39000
    it "gives the transactions that have the tag, each with its balance in the whole history" $
      answerInLedger ["txs", "--network", "btc", "--tag", "salary"]
        `shouldReturn` (ExitSuccess, ledgerAnswer [invoiceRow])

    -- The landlord has the tag rent. The row is the one of the whole
    -- history, but for the tag asked for, which the row then names.
    it "gives the payment to a contact that has the tag of --address-tag, and names that tag under keptaddresstags" $
      answerInLedger ["txs", "--network", "btc", "--address-tag", "rent"]
        `shouldReturn` ( ExitSuccess,
                         ledgerAnswer
                           [ rentRow
                               [r|[
            "rent"
          ]|]
                           ]
                       )

    -- The invoice has a tag, and the rent pays a contact that has one. The
    -- tag savings of an address does not sort a transaction.
    it "gives with --untagged those with no tag and no tagged contact, each with its balance in the whole history" $
      answerInLedger ["txs", "--network", "btc", "--untagged"]
        `shouldReturn` (ExitSuccess, ledgerAnswer [unconfirmedRow, refundRow, savingsRow, firstRow])

-- A script gives --after the txid of the last row it read
pageSpec :: Spec
pageSpec =
  describe "The whole answer of txs one page at a time, with --json" $ do
    it "starts with the newest transactions, as many as --max says" $
      answerInLedger ["txs", "--network", "btc", "--max", "2"]
        `shouldReturn` (ExitSuccess, ledgerAnswer [unconfirmedRow, refundRow])

    it "goes on after the row that --after names, each row with its balance in the whole history" $
      answerInLedger ["txs", "--network", "btc", "--max", "2", "--after", "110d15f92828a2049d6379d0bcfb3867ba6cc947c3b1bbc12eff0d1a96c21cba"]
        `shouldReturn` (ExitSuccess, ledgerAnswer [savingsRow, invoiceRow])

    it "has no group after the last row, on a network that is synced" $
      answerInLedger ["txs", "--network", "btc", "--max", "2", "--after", "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e"]
        `shouldReturn` (ExitSuccess, noRowText)

    -- The page counts the rows that the filter keeps
    it "goes on after the row that --after names among those that a filter keeps" $
      answerInLedger ["txs", "--network", "btc", "--untagged", "--max", "2", "--after", "110d15f92828a2049d6379d0bcfb3867ba6cc947c3b1bbc12eff0d1a96c21cba"]
        `shouldReturn` (ExitSuccess, ledgerAnswer [savingsRow, firstRow])

refusalSpec :: Spec
refusalSpec =
  describe "The whole answer of txs to a filter or a page it cannot give, with --json" $ do
    -- An empty listing would say that no transaction has the tag
    it "is an error for a word that is no tag, and hw exits with 1" $
      answerInLedger ["txs", "--network", "btc", "--tag", "nope"]
        `shouldReturn` (ExitFailure 1, unknownTagText)

    it "is an error for a row that the listing does not have, and hw exits with 1" $
      answerInLedger ["txs", "--network", "btc", "--after", "0000000000000000000000000000000000000000000000000000000000000000"]
        `shouldReturn` (ExitFailure 1, unknownRowText)

-- | The answer of txs with the rows given, in their order
ledgerAnswer :: [Text] -> Text
ledgerAnswer rows =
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

-- | The answer of txs without a row to give
noRowText :: Text
noRowText =
  [r|{
  "groups": [],
  "type": "txs"
}
|]

-- | The refusal of a word that is no tag of the database
unknownTagText :: Text
unknownTagText =
  [r|{
  "error": "There is no tag nope. hw tags lists the tags.",
  "type": "error"
}
|]

-- | The refusal of a transaction that the listing does not have
unknownRowText :: Text
unknownRowText =
  [r|{
  "error": "The transaction 0000000000000000000000000000000000000000000000000000000000000000 is not among those listed",
  "type": "error"
}
|]

-- | 'unconfirmedPayment': 20000 at \/0\/4, in no block. The balance after it
-- is 79000 + 20000 = 99000. 1000 of fee for 85 bytes are 11.76 a byte, cut
-- to 11.7, as for each payment received here.
unconfirmedRow :: Text
unconfirmedRow =
  [r|        {
          "addresstags": {},
          "amount": 20000,
          "balance": 99000,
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
          "myinputs": {},
          "myoutputs": {
            "1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx": {
              "change": false,
              "label": "",
              "path": "/0/4",
              "type": "bip44",
              "value": 20000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 21000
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
          "txid": "02cf4346e56cf3c8f20552fe89643540546b7621894f6fe12c18207f3a28eed8",
          "type": "incoming",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | 'refundPayment': 15000 at \/0\/3, the second transaction of block 800002.
-- The balance after it is 64000 + 15000 = 79000.
refundRow :: Text
refundRow =
  [r|        {
          "addresstags": {},
          "amount": 15000,
          "balance": 79000,
          "block": {
            "height": 800002,
            "position": 1
          },
          "changeinfee": null,
          "confirmations": 1,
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
            "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1": {
              "change": false,
              "label": "",
              "path": "/0/3",
              "type": "bip44",
              "value": 15000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 16000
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
          "txid": "110d15f92828a2049d6379d0bcfb3867ba6cc947c3b1bbc12eff0d1a96c21cba",
          "type": "incoming",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | 'savingsPayment': 25000 at \/0\/2, the first transaction of block 800002.
-- The balance after it is 39000 + 25000 = 64000. The tag savings is the
-- one of the address: the transaction has none.
savingsRow :: Text
savingsRow =
  [r|        {
          "addresstags": {
            "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr": [
              {
                "color": null,
                "name": "savings"
              }
            ]
          },
          "amount": 25000,
          "balance": 64000,
          "block": {
            "height": 800002,
            "position": 0
          },
          "changeinfee": null,
          "confirmations": 1,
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
            "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr": {
              "change": false,
              "label": "",
              "path": "/0/2",
              "type": "bip44",
              "value": 25000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 26000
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
          "txid": "e7c30365c94bbaff97cedba3404bfa1eb06559a5db783d36efcc446f671010ec",
          "type": "incoming",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | 'invoicePayment': 30000 at \/0\/1, with its label and its tag. The balance
-- after it is 9000 + 30000 = 39000.
invoiceRow :: Text
invoiceRow =
  [r|        {
          "addresstags": {},
          "amount": 30000,
          "balance": 39000,
          "block": {
            "height": 800001,
            "position": 1
          },
          "changeinfee": null,
          "confirmations": 2,
          "contacts": {},
          "dead": false,
          "fee": 1000,
          "feebyte": 11.7,
          "inputlabels": {},
          "keptaddresstags": [],
          "label": "Invoice 17",
          "locktime": 0,
          "myinputs": {},
          "myoutputs": {
            "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg": {
              "change": false,
              "label": "",
              "path": "/0/1",
              "type": "bip44",
              "value": 30000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 31000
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
          "tags": [
            {
              "color": null,
              "name": "salary"
            }
          ],
          "time": "2023-11-14T22:13:20Z",
          "txid": "cfd85d6514c0652d704937aa77469865d4c121f8cda44bf6002227efe2a729e9",
          "type": "incoming",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | 'rentPayment': 40000 to the landlord, a contact, and 9000 of change,
-- from the coin of 50000 at \/0\/0. The portfolio loses 50000 - 9000 =
-- 41000, and holds 50000 - 41000 = 9000 after it. 1000 of fee for 119
-- bytes are 8.40 a byte. The text given is the list of the tags of
-- addresses that the filter of the listing asked for.
rentRow :: Text -> Text
rentRow keptTags =
  [r|        {
          "addresstags": {},
          "amount": -41000,
          "balance": 9000,
          "block": {
            "height": 800001,
            "position": 0
          },
          "changeinfee": null,
          "confirmations": 2,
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
          "feebyte": 8.4,
          "inputlabels": {},
          "keptaddresstags": |]
    <> keptTags
    <> [r|,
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
            "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ": 40000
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
          "txid": "1b83d68a2a81fc17851db45579484435b3932b20192fb192988f47974a95e361",
          "type": "outgoing",
          "types": [
            "bip44"
          ],
          "version": 1
        }|]

-- | 'payment': 50000 at \/0\/0, the first transaction of the portfolio, so the
-- balance after it is 50000
firstRow :: Text
firstRow =
  [r|        {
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
        }|]

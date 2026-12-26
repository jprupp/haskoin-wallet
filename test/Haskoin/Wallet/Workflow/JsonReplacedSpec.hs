{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | A history with two dead transactions, as txs gives it with --json. A
-- program that adds up a history, or draws it, must leave out a transaction
-- that never happened, and may say what took its place. The text is
-- compared byte for byte, with the code that hw exits with.
module Haskoin.Wallet.Workflow.JsonReplacedSpec (spec) where

import Data.IORef (writeIORef)
import Data.Text (Text)
import Haskoin
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import Test.Hspec
import Text.RawString.QQ (r)

-- The portfolio paid 40000 from its coin of 50000 with 1000 of fee, and
-- another wallet paid it 30000. Both were replaced before a block held them:
-- the payment by one with a fee of 2000, and the 30000 by a transaction
-- that pays them again. The portfolio holds 50000 - 42000 = 8000, then
-- 8000 + 30000 = 38000.
spec :: Spec
spec =
  describe "The whole answer of txs --network btc after two transactions were replaced, with --json" $
    it "marks both as dead, without a balance, and names the replacement of the one that the portfolio paid" $
      withChain (Chain 800002 [(payment, Just 800000), (paymentSpent, Nothing), (unsettledPayment, Nothing)]) $ \home chain -> do
        synced home
        writeIORef chain (Chain 800002 [(payment, Just 800000), (paidWithMoreFee, Nothing), (raisedFeePayment, Nothing)])
        _ <- answer home ["sync"] []
        jsonText home ["txs", "--network", "btc"] `shouldReturn` (ExitSuccess, replacedText)
  where
    -- 50000 - 40000 - 8000 = 2000 of fee
    paidWithMoreFee = spendingTx [(txHash payment, 0)] [(otherAddr 0, 40000), (internalAddr 0, 8000)]

-- | The two replacements, then the two dead transactions, then the payment of
-- 50000 that a block holds. The portfolio cannot tell what replaced a
-- payment it received: "replacedby" is empty there.
replacedText :: Text
replacedText =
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
          "amount": 30000,
          "balance": 38000,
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
          "myinputs": {},
          "myoutputs": {
            "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj": {
              "change": false,
              "label": "",
              "path": "/0/0",
              "type": "bip44",
              "value": 30000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 99000
          },
          "otheroutputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 68000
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
          "txid": "58465f2b9fcc370bf71736de2fd325605d717c956db3aad3d3ec893736cc0094",
          "type": "incoming",
          "types": [
            "bip44"
          ],
          "version": 1
        },
        {
          "addresstags": {},
          "amount": -42000,
          "balance": 8000,
          "block": {
            "mempool": 1700000000
          },
          "changeinfee": null,
          "confirmations": 0,
          "contacts": {},
          "dead": false,
          "fee": 2000,
          "feebyte": 16.8,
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
              "value": 8000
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
          "txid": "8ee9b27691087465af1163c3c082162e680cc7fb9f5e7b7f7ed289ee85d2ab18",
          "type": "outgoing",
          "types": [
            "bip44"
          ],
          "version": 1
        },
        {
          "addresstags": {},
          "amount": 30000,
          "balance": null,
          "block": {
            "mempool": 1700000000
          },
          "changeinfee": null,
          "confirmations": 0,
          "contacts": {},
          "dead": true,
          "fee": 1000,
          "feebyte": 8.4,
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
              "value": 30000
            }
          },
          "network": "btc",
          "nonstdinputs": [],
          "nonstdoutputs": [],
          "otherinputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 100000
          },
          "otheroutputs": {
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU": 69000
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
          "txid": "73d619a7cd7c03ce17c9e22a6a7d2e5790a773f588c68e0f82290d8aa46e2480",
          "type": "incoming",
          "types": [
            "bip44"
          ],
          "version": 1
        },
        {
          "addresstags": {},
          "amount": -41000,
          "balance": null,
          "block": {
            "mempool": 1700000000
          },
          "changeinfee": null,
          "confirmations": 0,
          "contacts": {},
          "dead": true,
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
          "replacedby": [
            "8ee9b27691087465af1163c3c082162e680cc7fb9f5e7b7f7ed289ee85d2ab18"
          ],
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

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The whole answer of activity with --json: the months of a funded
-- portfolio, a payment between two portfolios seen from each, a wallet
-- whose last sync is two months old, a portfolio whose last sync is older
-- than that of another portfolio, and a network that never synced. A
-- program that draws the months and the curve of the balance, as the
-- desktop app does, reads these keys. The texts are compared byte for
-- byte.
--
-- The months of activity end with the month of the clock, so each answer
-- here is that of a clock the test sets ('activityTextOn'), in UTC. Every
-- transaction of the fake store is dated 14 Nov 2023 at 22:13:20 UTC, and
-- the last sync of each portfolio reached a block dated 2 Jan 2024
-- ('lastSyncInJanuary').
-- "Haskoin.Wallet.Workflow.ActivitySpec" runs hw itself.
module Haskoin.Wallet.Workflow.JsonActivitySpec (spec) where

import Data.Text (Text)
import Data.Time (Day, fromGregorian)
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import Test.Hspec
import Text.RawString.QQ (r)

-- | 15 Jan 2024: three months up to it are November 2023, December 2023
-- and January 2024
midJanuary :: Day
midJanuary = fromGregorian 2024 1 15

spec :: Spec
spec = do
  fundedSpec
  transferSpec
  behindSpec
  olderSyncSpec
  notSyncedSpec

-- The confirmed payments of 'ledgerChain', all in November: 50000, 30000,
-- 25000 and 15000 received, which are 120000, and 41000 spent, of which
-- 1000 of fee. 120000 - 41000 = 79000. The payment of 20000 is in no
-- block.
fundedSpec :: Spec
fundedSpec =
  describe "The whole answer of activity for a funded portfolio, with --json" $
    it "gives each month with its figures, the day the figures stop, the unconfirmed payment left out, and the balance of the day it changed" $
      withChain ledgerChain (\home _ -> fundedLedger home >> lastSyncInJanuary home >> activityTextOn midJanuary home Nothing 3)
        `shouldReturn` fundedText

-- portfolio0 receives 50000, then pays 40000 to portfolio1 with a fee of
-- 1000, and keeps 9000 of change
transferSpec :: Spec
transferSpec =
  describe "The whole answer of activity after a payment between two portfolios, with --json" $ do
    it "counts the payment and its fee as outgoing in the portfolio that paid: 40000 + 1000 = 41000" $
      inTransferHome (\home -> activityTextOn midJanuary home Nothing 3) `shouldReturn` payerText

    it "counts the amount received as incoming in the portfolio that was paid, with no fee: 40000" $
      inTransferHome (\home -> switchTo home 0 1 >> activityTextOn midJanuary home Nothing 3) `shouldReturn` receiverText
  where
    inTransferHome test =
      withChain paidToPortfolio1Chain $ \home _ -> syncedTwoPortfolios home >> lastSyncInJanuary home >> test home

-- On 15 Mar 2024, the last sync is that of 2 Jan: nothing is known of
-- February and March
behindSpec :: Spec
behindSpec =
  describe "The whole answer of activity in a wallet whose last sync is two months old, with --json" $
    it "gives the month of the sync as partial, and the months after it with no figure" $
      withChain ledgerChain (\home _ -> fundedLedger home >> lastSyncInJanuary home >> activityTextOn (fromGregorian 2024 3 15) home Nothing 3)
        `shouldReturn` behindText

-- portfolio1 received 40000 in the block 800001, dated 14 Nov 2023, and
-- its last sync reached the block 800002, dated 20 Nov 2023 here
-- ('portfolio1SyncInNovember'). The sync that followed a payment of
-- portfolio0 then reached the block 800003, dated 2 Jan 2024, and read
-- portfolio0 alone ('portfolio1LeftOut').
olderSyncSpec :: Spec
olderSyncSpec =
  describe "The whole answer of activity for a portfolio whose last sync is older than that of another portfolio on the network, with --json" $
    it "stops the figures on the day of its own last sync, not on that of the other portfolio: November is partial, and the later months have no figure" $
      withChain paidToPortfolio1Chain (\home chain -> portfolio1LeftOut home chain >> lastSyncInJanuary home >> portfolio1SyncInNovember home >> switchTo home 0 1 >> activityTextOn midJanuary home Nothing 3)
        `shouldReturn` olderSyncText

-- btc synced with the payment of 50000, and the server of bch is down
notSyncedSpec :: Spec
notSyncedSpec =
  describe "The whole answer of activity after btc synced and bch did not, with --json" $
    it "has a group for bch that is not synced, with no month, no balance and no day" $
      withBchDown paidChain (\home -> syncOfBtc home >> lastSyncInJanuary home >> activityTextOn midJanuary home Nothing 2)
        `shouldReturn` notSyncedText
  where
    syncOfBtc home = do
      (code, _) <- jsonText home ["sync"]
      code `shouldBe` ExitFailure 1

fundedText :: Text
fundedText =
  [r|{
  "groups": [
    {
      "balances": [
        {
          "balance": 79000,
          "day": "2023-11-14"
        }
      ],
      "months": [
        {
          "closing": 79000,
          "coverage": "whole",
          "fees": 1000,
          "incoming": 120000,
          "month": 11,
          "outgoing": 41000,
          "transactions": 5,
          "year": 2023
        },
        {
          "closing": 79000,
          "coverage": "whole",
          "fees": 0,
          "incoming": 0,
          "month": 12,
          "outgoing": 0,
          "transactions": 0,
          "year": 2023
        },
        {
          "closing": 79000,
          "coverage": "partial",
          "fees": 0,
          "incoming": 0,
          "month": 1,
          "outgoing": 0,
          "transactions": 0,
          "year": 2024
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "through": "2024-01-02",
      "unconfirmed": {
        "amount": 20000,
        "count": 1
      },
      "wallet": 0
    }
  ],
  "type": "activity"
}
|]

payerText :: Text
payerText =
  [r|{
  "groups": [
    {
      "balances": [
        {
          "balance": 9000,
          "day": "2023-11-14"
        }
      ],
      "months": [
        {
          "closing": 9000,
          "coverage": "whole",
          "fees": 1000,
          "incoming": 50000,
          "month": 11,
          "outgoing": 41000,
          "transactions": 2,
          "year": 2023
        },
        {
          "closing": 9000,
          "coverage": "whole",
          "fees": 0,
          "incoming": 0,
          "month": 12,
          "outgoing": 0,
          "transactions": 0,
          "year": 2023
        },
        {
          "closing": 9000,
          "coverage": "partial",
          "fees": 0,
          "incoming": 0,
          "month": 1,
          "outgoing": 0,
          "transactions": 0,
          "year": 2024
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "through": "2024-01-02",
      "unconfirmed": {
        "amount": 0,
        "count": 0
      },
      "wallet": 0
    }
  ],
  "type": "activity"
}
|]

receiverText :: Text
receiverText =
  [r|{
  "groups": [
    {
      "balances": [
        {
          "balance": 40000,
          "day": "2023-11-14"
        }
      ],
      "months": [
        {
          "closing": 40000,
          "coverage": "whole",
          "fees": 0,
          "incoming": 40000,
          "month": 11,
          "outgoing": 0,
          "transactions": 1,
          "year": 2023
        },
        {
          "closing": 40000,
          "coverage": "whole",
          "fees": 0,
          "incoming": 0,
          "month": 12,
          "outgoing": 0,
          "transactions": 0,
          "year": 2023
        },
        {
          "closing": 40000,
          "coverage": "partial",
          "fees": 0,
          "incoming": 0,
          "month": 1,
          "outgoing": 0,
          "transactions": 0,
          "year": 2024
        }
      ],
      "network": "btc",
      "portfolio": 1,
      "synced": true,
      "through": "2024-01-02",
      "unconfirmed": {
        "amount": 0,
        "count": 0
      },
      "wallet": 0
    }
  ],
  "type": "activity"
}
|]

behindText :: Text
behindText =
  [r|{
  "groups": [
    {
      "balances": [
        {
          "balance": 79000,
          "day": "2023-11-14"
        }
      ],
      "months": [
        {
          "closing": 79000,
          "coverage": "partial",
          "fees": 0,
          "incoming": 0,
          "month": 1,
          "outgoing": 0,
          "transactions": 0,
          "year": 2024
        },
        {
          "coverage": "none",
          "month": 2,
          "year": 2024
        },
        {
          "coverage": "none",
          "month": 3,
          "year": 2024
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "through": "2024-01-02",
      "unconfirmed": {
        "amount": 20000,
        "count": 1
      },
      "wallet": 0
    }
  ],
  "type": "activity"
}
|]

olderSyncText :: Text
olderSyncText =
  [r|{
  "groups": [
    {
      "balances": [
        {
          "balance": 40000,
          "day": "2023-11-14"
        }
      ],
      "months": [
        {
          "closing": 40000,
          "coverage": "partial",
          "fees": 0,
          "incoming": 40000,
          "month": 11,
          "outgoing": 0,
          "transactions": 1,
          "year": 2023
        },
        {
          "coverage": "none",
          "month": 12,
          "year": 2023
        },
        {
          "coverage": "none",
          "month": 1,
          "year": 2024
        }
      ],
      "network": "btc",
      "portfolio": 1,
      "synced": true,
      "through": "2023-11-20",
      "unconfirmed": {
        "amount": 0,
        "count": 0
      },
      "wallet": 0
    }
  ],
  "type": "activity"
}
|]

notSyncedText :: Text
notSyncedText =
  [r|{
  "groups": [
    {
      "balances": [
        {
          "balance": 50000,
          "day": "2023-11-14"
        }
      ],
      "months": [
        {
          "closing": 50000,
          "coverage": "whole",
          "fees": 0,
          "incoming": 0,
          "month": 12,
          "outgoing": 0,
          "transactions": 0,
          "year": 2023
        },
        {
          "closing": 50000,
          "coverage": "partial",
          "fees": 0,
          "incoming": 0,
          "month": 1,
          "outgoing": 0,
          "transactions": 0,
          "year": 2024
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "through": "2024-01-02",
      "unconfirmed": {
        "amount": 0,
        "count": 0
      },
      "wallet": 0
    },
    {
      "balances": [],
      "months": [],
      "network": "bch",
      "portfolio": 0,
      "synced": false,
      "through": null,
      "unconfirmed": null,
      "wallet": 0
    }
  ],
  "type": "activity"
}
|]

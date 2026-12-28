{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The command line of activity, which shows the figures of the active
-- portfolio month by month. "Haskoin.Wallet.Commands.Activity" runs it.
module Haskoin.Wallet.Cli.Parser.Activity
  ( activityCommand,
  )
where

import Data.String.Conversions (cs)
import Haskoin.Wallet.Cli.Command (Command (..))
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Options (networkOptionWith, notANumberFrom)
import Haskoin.Wallet.Util (readNatural)
import Numeric.Natural (Natural)
import Text.RawString.QQ (r)

-- | activity, which shows what the active portfolio received, sent and
-- held in each of the last months
activityCommand :: CommandSpec Command
activityCommand =
  CommandSpec
    { name = "activity",
      secretUse = NoSecret,
      summary = "Show what the portfolio received, sent and held each month",
      details =
        [r|
activity shows the last calendar months, the oldest first, up to the running
month, a line for each. For each month, it gives the number of transactions
of the active portfolio, what the portfolio received, with a plus, what it
sent, with a minus, the fees it paid, and its balance at the end of the
month. Each network has its own months.

What the portfolio sent includes the fees. The fees are those of the
transactions that the portfolio made. A payment to another portfolio of yours
counts as sent here, and as received in the other portfolio.

The figures of a month are those of the account statement of that month,
which report --from and --to makes. They count confirmed transactions only. A
block counts for a month when it, or a later block, is dated in that month or
before, on the clock of this computer. Below the months, activity says how
many unconfirmed transactions it left out, and what they would change.

The figures of a portfolio stop at the block that its own last sync reached.
The month in which that block is dated has the figures up to that sync. A
later month shows no figures, since hw does not know what happened in it: run
sync first. The sync that follows a payment reads the portfolios of that
payment only, so another portfolio may have an older last sync.

With --json, the answer also gives the balance of the portfolio at the end of
each day on which the balance changed, since its first transaction. It is the
balance that report --balances --date gives for that day.
|],
      args =
        CommandActivity
          <$> networkOptionWith "Show only the activity on this network. Without it, show that on every shown network of the portfolio."
          <*> monthsOption
    }

-- | --months of activity: how many months it lists, 6 when not given
monthsOption :: Args Natural
monthsOption =
  option (eitherReader readMonths) $
    long "months"
      <> metavar "INT"
      <> value 6
      <> help ("Show this many months, from 1 to " <> show maxMonths <> ", up to the running one. Without it, 6 months.")
  where
    readMonths :: String -> Either String Natural
    readMonths typed = case readNatural (cs typed) of
      Just months | months >= 1 && months <= maxMonths -> Right months
      _ -> Left (notANumberFrom ("from 1 to " <> show maxMonths) typed)

-- | The most months activity lists: those of a hundred years. No month
-- at all is not asked for, and the answer has a line for each month,
-- whatever the wallet holds: a number without a limit is an answer
-- without one.
maxMonths :: Natural
maxMonths = 1200

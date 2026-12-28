{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What activity answers on the screen: for each network, a line for
-- each month, then what the figures stop at and what they leave out.
--
-- A month is a line of pieces in columns, as a transaction of txs is: on
-- a screen too narrow for it, the pieces that do not fit go to the next
-- line ('cellsLine'). A table with a heading for each figure would be
-- easier to compare down a column, and is wider than 80 columns with the
-- unit after each amount, which every view of hw writes.
--
-- The balance of each day is left out: it is the data of a curve, which a
-- program draws from the answer of --json, and a person reads the balance
-- of a day in report --balances.
module Haskoin.Wallet.Cli.PrettyPrinter.Activity
  ( activityDoc,
  )
where

import Data.List (intersperse)
import Data.String.Conversions (cs)
import Data.Time (defaultTimeLocale, formatTime)
import Haskoin.Wallet.Activity
import Haskoin.Wallet.Amounts
import Haskoin.Wallet.Cli.PrettyPrinter.Base
import Haskoin.Wallet.Cli.PrettyPrinter.Listing (notSyncedLine)
import Haskoin.Wallet.Cli.PrettyPrinter.Place (placeLine)
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Database.Portfolio (Place (..), WalletNaming)
import Haskoin.Wallet.Report.Statement (longDate)
import Prettyprinter (Doc, vcat, (<+>))

-- | The activity of the active portfolio: a section for each network, a
-- blank line between two of them. A network where the portfolio never
-- synced has its title, which says so, and no figure
-- ('notSyncedLine').
activityDoc :: UnitChoice -> WalletNaming -> [(Place, Maybe Activity)] -> Doc Style
activityDoc _ _ [] = text "There is no activity to display"
activityDoc choice naming groups = vcat (intersperse mempty (section <$> groups))
  where
    section :: (Place, Maybe Activity) -> Doc Style
    section (place, Nothing) = notSyncedLine naming place
    section (place, Just activity) =
      vcat $
        [placeLine naming place]
          <> monthLines unit activity.months
          <> [throughDoc activity.through]
          <> [leftOutDoc unit activity.unconfirmed | activity.unconfirmed.count > 0]
      where
        unit = unitOn (placeNetwork place) choice
    throughDoc reached =
      sentence (wordsOf ("The figures stop at the last sync, which reached a block dated " <> cs (longDate reached) <> "."))

-- | A line for each month, the oldest first: the month, how many
-- transactions it counts, what came in with a plus, what went out with a
-- minus, the fees, and the balance at its end. The pieces of the months
-- line up. A month the wallet knows nothing of has no figure, and says
-- why.
monthLines :: AmountUnit -> [MonthActivity] -> [Doc Style]
monthLines unit listed = map line listed
  where
    known = [figures | MonthActivity _ (Just (_, figures)) <- listed]
    line (MonthActivity named figuresM) =
      cellsLine $
        leftCell monthWidth (monthText named) (text (monthText named)) : case figuresM of
          Nothing -> [plainCell (styled Muted "after the last sync")]
          Just (_, figures) ->
            [ onRight countWidth (countText figures),
              amountPiece (styleOf Incoming figures.incoming) (if figures.incoming > 0 then "+" else "") unit (toInteger figures.incoming),
              amountPiece (styleOf Outgoing figures.outgoing) "" unit (negate (toInteger figures.outgoing)),
              onRight feesWidth (feesText figures),
              onRight closingWidth (closingText figures)
            ]
    -- The width of each column, that of its widest piece among the
    -- months. Each is worked out once, not for each line: a listing of a
    -- hundred years has 1200 of them.
    monthWidth = widest monthText ((.month) <$> listed)
    countWidth = widest countText known
    feesWidth = widest feesText known
    closingWidth = widest closingText known
    -- A piece on the right of a column of the width given
    onRight :: Int -> String -> Cell
    onRight width shown = rightCell width shown (text shown)
    countText, feesText, closingText :: MonthFigures -> String
    countText figures = counted figures.transactions "transaction" "transactions"
    feesText figures = "fees " <> amountWithUnit unit figures.fees
    closingText figures = "balance " <> amountWithUnit unit figures.closing
    -- An amount of zero has no colour: nothing came in, nothing went out
    styleOf style amount = if amount > 0 then Just style else Nothing
    widest :: (a -> String) -> [a] -> Int
    widest shown = maximum . (0 :) . map (shownWidth . shown)

-- | A month as its line names it, as in Dec 2026. The month is a word,
-- as in every date hw writes.
monthText :: CalendarMonth -> String
monthText = formatTime defaultTimeLocale "%b %Y" . firstDayOf

-- | The sentence that says what the unconfirmed transactions would
-- change: the figures count confirmed transactions only, as a statement
-- does
leftOutDoc :: AmountUnit -> LeftOut -> Doc Style
leftOutDoc unit leftOut =
  sentence $
    wordsOf (counted leftOut.count "unconfirmed transaction" "unconfirmed transactions")
      <> wordsOf (if leftOut.count == 1 then "is" else "are")
      <> wordsOf "left out, which would change the balance by"
      <> [styled' (sign <> cs (showAmount unit leftOut.amount)) <+> text (cs (showUnit unit leftOut.amount)) <> "."]
  where
    (style, sign) = changeSign leftOut.amount
    styled' = maybe text styled style

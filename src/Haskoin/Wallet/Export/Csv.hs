{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A sheet as a CSV file, as --csv writes a listing for a spreadsheet:
-- the fields of RFC 4180, apart by commas, each line ended by CR LF, a
-- field quoted when it holds a comma, a quote or a line break.
--
-- CSV has no kinds of values: a spreadsheet guesses the kind of each field
-- as it opens the file. The writer keeps the guesses right:
--
-- * Amounts are in satoshis, whole numbers with no decimal point. A
--   spreadsheet set to a decimal comma, as in French or German, would
--   read 0.00050000 as text, and its sums would leave it out.
-- * Times are written as 2023-11-14T22:13:20, the form of ISO 8601,
--   which LibreOffice reads as a time with its default settings. With a
--   space in place of the T, it reads text, unless "Detect special
--   numbers" is ticked as it imports the file. An offset after the time,
--   such as +01:00, would make it read text too. So a time in UTC and a
--   local time are written the same way, and the heading of the column
--   says which it is. The offset of a local time has a column of its own
--   ("Haskoin.Wallet.Export.Sheet").
-- * A text has its control characters written out as the screen writes
--   them, such as \\x1b for an escape and \\n for a line break
--   ("Haskoin.Wallet.Util".'visibleText'). A label can come from a file:
--   from another wallet through importwallet, or from the online computer
--   through a transaction file. The file is then as safe to print on a
--   terminal as a view of hw, and a label with a line break cannot pass
--   for a row of the file to a program that reads it line by line. A
--   spreadsheet has no use for such a character.
-- * A text that starts with =, +, - or @ gets an apostrophe in front
--   ('formulaGuard'). A spreadsheet would run it as a formula, and a
--   formula in a label of a file could send the rows of the sheet to a
--   web server. The apostrophe shows in the cell, which is the price.
-- * The file starts with the byte order mark of UTF-8, the sign Excel
--   needs to read UTF-8 rather than the code page of the computer, which
--   would garble a label in another script. LibreOffice reads it too. A
--   script reads a listing with --json instead.
--
-- A spreadsheet still reads as a number a text made of digits alone, and
-- drops its leading zeros: a label "007" becomes 7. Nothing in a CSV file
-- can stop it, so the sheets leave out the one text hw makes that is
-- often digits alone, the fingerprint of a seed
-- ("Haskoin.Wallet.Export.Sheet").
--
-- A spreadsheet set to a decimal comma also expects semicolons between
-- the fields of a CSV file. Excel then shows each row in one cell, unless
-- the file is imported with commas named. LibreOffice asks. Commas are
-- what RFC 4180 and most tools expect.
module Haskoin.Wallet.Export.Csv
  ( sheetCsv,
    cellField,
    formulaGuard,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Haskoin.Wallet.Export.Sheet (Cell (..), Sheet (..))
import Haskoin.Wallet.Tx.Size (paidRateText)
import Haskoin.Wallet.Util (visibleText)

-- | The sheet as the bytes of a CSV file: the byte order mark, the line
-- of headings, then a line for each row
sheetCsv :: Sheet -> ByteString
sheetCsv sheet = byteOrderMark <> encodeUtf8 (Text.concat (map csvLine (headings : rows)))
  where
    headings = cellField . TextCell <$> sheetHeadings sheet
    rows = map cellField <$> sheetRows sheet

-- | The byte order mark of UTF-8, U+FEFF in UTF-8
byteOrderMark :: ByteString
byteOrderMark = BS.pack [0xEF, 0xBB, 0xBF]

-- | A line of the file: its fields apart by commas, then CR LF
csvLine :: [Text] -> Text
csvLine fields = Text.intercalate "," fields <> "\r\n"

-- | A cell as a field of the file: text with what it hides written out,
-- guarded and quoted as it needs,
-- amounts and counts as whole numbers, a fee rate with a point before
-- its decimal, a time to the second in the form
-- of ISO 8601, in UTC or as its clock read it, and nothing for an empty
-- cell
cellField :: Cell -> Text
cellField = \case
  TextCell t -> quoted (formulaGuard (visibleText t))
  SatoshiCell amount -> Text.pack (show amount)
  CountCell n -> Text.pack (show n)
  RateCell paid -> Text.pack (paidRateText paid)
  TimeCell time -> Text.pack (formatTime defaultTimeLocale isoToTheSecond time)
  LocalTimeCell time -> Text.pack (formatTime defaultTimeLocale isoToTheSecond time)
  EmptyCell -> ""

-- | The form of ISO 8601 for a time to the second, without its zone:
-- 2023-11-14T22:13:20
isoToTheSecond :: String
isoToTheSecond = "%Y-%m-%dT%H:%M:%S"

-- | A text that a spreadsheet would run as a formula, with an apostrophe
-- in front: one that starts with =, +, - or @, the characters OWASP
-- names. Any other text is as it was. OWASP names the tab and the
-- carriage return too, which a spreadsheet may skip to reach a formula:
-- a text of a cell has them written out before it comes here
-- ('cellField'), and then starts with a backslash.
formulaGuard :: Text -> Text
formulaGuard t = case Text.uncons t of
  Just (c, _) | c `elem` ['=', '+', '-', '@'] -> "'" <> t
  _ -> t

-- | A field in quotes, its quotes doubled, when it holds a comma or a
-- quote: as it is otherwise. It holds no line break, which 'cellField'
-- writes out.
quoted :: Text -> Text
quoted t
  | Text.any (`elem` [',', '"']) t = "\"" <> Text.replace "\"" "\"\"" t <> "\""
  | otherwise = t

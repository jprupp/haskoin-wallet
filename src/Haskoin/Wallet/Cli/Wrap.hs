-- | Text that hw writes for a person, outside the documents of an answer:
-- an error, a question, a warning. Each is a sentence or a few, written
-- as one line where the code makes it, which would run past the edge of
-- the screen and be cut where the terminal breaks it, in the middle of a
-- word. Here it is broken between words.
--
-- The width is that of the terminal the text is written on
-- ('screenWidthOf'), and 'screenColumns' at most: a sentence that runs
-- across a wide screen is hard to read. Off a terminal it is
-- 'screenColumns', so that a text reads the same in a file and in a test.
-- The documents of the answers follow the same width
-- ("Haskoin.Wallet.Cli.Style").
module Haskoin.Wallet.Cli.Wrap
  ( screenColumns,
    narrowestScreen,
    screenWidthOf,
    screenRowsOf,
    proseColumns,
    wrapText,
    wrapTextWithin,
    wrapOn,
    warn,
    dieWith,
  )
where

import Control.Exception (IOException, catch)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, intercalate)
import Data.List.Split (splitOn)
import qualified Data.Text as Text
import Haskoin.Wallet.Util (visibleLines)
import qualified System.Console.Terminal.Size as Terminal
import System.Exit (die)
import System.IO (Handle, hPutStrLn, stderr)

-- | The widest hw writes a sentence, in columns, and the width it writes
-- one for off a terminal
screenColumns :: Int
screenColumns = 80

-- | The narrowest screen hw lays its answers out for, in columns. A
-- terminal that says it is narrower gets the lines of this one, which it
-- wraps: below it, most lines would hold one word.
narrowestScreen :: Int
narrowestScreen = 20

-- | How wide the terminal of the handle is, in columns, or nothing when
-- the handle is not a terminal: a file, a pipe. Nothing too for a
-- terminal that does not tell its width, or tells a width of 0, as one
-- no window was ever set on does. The width is that of the moment: a
-- command reads it when it prints, so the next command follows a window
-- that was resized.
screenWidthOf :: Handle -> IO (Maybe Int)
screenWidthOf h = do
  window <- windowOf h
  return $ case window of
    Just size | Terminal.width size > 0 -> Just (max narrowestScreen (Terminal.width size))
    _ -> Nothing

-- | How tall the terminal of the handle is, in rows, or nothing when the
-- handle is not a terminal, or is one that does not tell its height, or
-- tells a height of 0
screenRowsOf :: Handle -> IO (Maybe Int)
screenRowsOf h = do
  window <- windowOf h
  return $ case window of
    Just size | Terminal.height size > 0 -> Just (Terminal.height size)
    _ -> Nothing

-- | The window of the terminal of the handle, if it is one that tells it
windowOf :: Handle -> IO (Maybe (Terminal.Window Int))
windowOf h = Terminal.hSize h `catch` unknown
  where
    unknown :: IOException -> IO (Maybe (Terminal.Window Int))
    unknown _ = return Nothing

-- | How wide a sentence may be on a screen of the width given, if it is
-- one: the width of the screen, and 'screenColumns' at most
proseColumns :: Maybe Int -> Int
proseColumns = maybe screenColumns (min screenColumns)

-- | The text with its long lines broken between words, so that none is
-- wider than 'screenColumns' when its words allow ('wrapTextWithin')
wrapText :: String -> String
wrapText = wrapTextWithin screenColumns

-- | The text with its long lines broken between words, so that none is
-- wider than the columns given when its words allow.
--
-- The lines the text has are kept: a message of several lines stays in
-- its lines. A line that starts with a space is kept whole, however
-- long: it is a command to copy, or a row of a table. A word wider than
-- the screen, such as the path of a file, has a line of its own and
-- runs past the edge, so that it can still be copied in one piece.
--
-- The spaces a line ends with are kept after its last word: a question
-- ends with one, and the answer is typed after it.
wrapTextWithin :: Int -> String -> String
wrapTextWithin width = intercalate "\n" . concatMap (wrapLine width) . splitOn "\n"

-- | The lines a line of a text takes on a screen of the columns given
wrapLine :: Int -> String -> [String]
wrapLine width line
  | take 1 line == " " || length line <= width = [line]
  | otherwise = case filled width (splitOn " " text) of
      [] -> [line]
      rows -> init rows <> [last rows <> trailing]
  where
    text = dropWhileEnd isSpace line
    trailing = drop (length text) line

-- | Words put on lines, each line taking the words that fit in the
-- columns given
filled :: Int -> [String] -> [String]
filled _ [] = []
filled width (word : rest) = go word rest
  where
    go row [] = [row]
    go row (next : others)
      | length row + 1 + length next <= width = go (row <> " " <> next) others
      | otherwise = row : go next others

-- | The text wrapped for the screen of the handle it is written on
-- ('proseColumns'), with no order to the terminal among its words: every
-- character that 'Haskoin.Wallet.Util.visibleText' writes as an escape is
-- written so, but the line break, which is the message's own
-- ('Haskoin.Wallet.Util.visibleLines').
--
-- A message may hold a word from outside: a description of a file in the
-- notice before a deletion, or a word the user typed in a refusal. An
-- escape character there could erase the question that follows it. Every
-- message written outside a document passes here, as every document
-- passes through 'Haskoin.Wallet.Cli.Style.visibleStream'. A text that
-- may hold a line break of its own must be quoted before it joins a
-- message ('Haskoin.Wallet.Util.quotedText').
wrapOn :: Handle -> String -> IO String
wrapOn h message = do
  width <- screenWidthOf h
  return (wrapTextWithin (proseColumns width) (Text.unpack (visibleLines (Text.pack message))))

-- | Write a message for the user on stderr, wrapped: a warning that
-- stops nothing
warn :: String -> IO ()
warn message = hPutStrLn stderr =<< wrapOn stderr message

-- | End hw as a failure, with a message on stderr, wrapped
dieWith :: String -> IO a
dieWith message = die =<< wrapOn stderr message

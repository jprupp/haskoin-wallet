{-# LANGUAGE OverloadedStrings #-}

-- | What fits a line to the screen. hw has one description of each view,
-- and no layout of its own for a narrow screen: a line is made of
-- pieces, and the parts of this module say where it may break.
--
-- A piece never breaks: an amount with its unit, a time, an address, a
-- path, a label. A line breaks between two pieces, and only when the
-- next piece does not fit on a screen as wide as the terminal says
-- ("Haskoin.Wallet.Cli.Style"). A piece wider than the screen has a line
-- of its own and runs past the edge.
--
-- * 'columns' and 'cellsLine': pieces side by side. What does not fit
--   goes on the next line, two columns in.
-- * 'spaced' and 'flow': words one space apart.
-- * 'commaList': the items of a list. What does not fit goes on the next
--   line, under the first item.
-- * 'sentence': words that wrap at 80 columns at most.
--
-- All but 'sentence' break on a screen only. In a file or a pipe, the
-- line is whole, as it was before hw read the width of the screen: a
-- script reads the same lines whatever the terminal. A table is the
-- other exception: its rows are whole at any width
-- ('Haskoin.Wallet.Cli.PrettyPrinter.Table.tableLine').
module Haskoin.Wallet.Cli.Layout
  ( -- * Pieces side by side
    columns,
    spaced,
    Cell,
    plainCell,
    paddedCell,
    leftCell,
    rightCell,
    cellsLine,
    onScreenBreak,
    shownWidth,

    -- * Lists and words
    commaList,
    goingOn,
    flow,
    prose,
    proseIn,
    sentence,
    wordsOf,
    wordsIn,
    endingWith,
  )
where

import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Cli.Wrap (screenColumns)
import Prettyprinter (Doc, align, annotate, column, fillSep, flatAlt, group, hang, hardline, hsep, nest, nesting, pageWidth, pretty, vsep)
import Text.DocLayout (realLength)

{- Pieces side by side -}

-- | Pieces side by side, two spaces apart. On a screen too narrow for
-- them, a piece that does not fit starts the next line, two columns in
-- from where the first one starts, and the pieces after it follow it
-- there.
columns :: [Doc Style] -> Doc Style
columns = cellsLine . map plainCell

-- | Pieces side by side, one space apart, as the words of a line that
-- names one thing: "to" and an address, then its label. On a screen too
-- narrow for them, a piece that does not fit starts the next line, as
-- in 'columns'.
spaced :: [Doc Style] -> Doc Style
spaced [] = mempty
spaced (first : rest) = hang 2 (first <> mconcat [onScreenBreak " " piece | piece <- rest])

-- | A piece of a line of 'cellsLine', with the spaces that keep it in its
-- column: those before it, when it keeps to the right of its column, and
-- those after it, when it keeps to the left. The spaces are apart from
-- the piece because they belong to the line: a piece that starts a line
-- or ends one has none.
data Cell = Cell !Int !(Doc Style) !Int

-- | A piece in no column
plainCell :: Doc Style -> Cell
plainCell doc = Cell 0 doc 0

-- | A piece with the spaces given before and after it, for one that has
-- two parts, each in a column of its own, as an amount and its unit
paddedCell :: Int -> Doc Style -> Int -> Cell
paddedCell = Cell

-- | A piece on the left of a column of the width given, in columns of
-- the terminal, with its text, which tells how wide it is
leftCell :: Int -> String -> Doc Style -> Cell
leftCell width content doc = Cell 0 doc (max 0 (width - shownWidth content))

-- | A piece on the right of a column of the width given, in columns of
-- the terminal, with its text, which tells how wide it is
rightCell :: Int -> String -> Doc Style -> Cell
rightCell width content doc = Cell (max 0 (width - shownWidth content)) doc 0

-- | Pieces side by side, two spaces apart, each in its column, so that
-- the lines of a listing line up. The last one gets no spaces after it:
-- a line ends without spaces.
--
-- On a screen too narrow for the line, a piece that does not fit starts
-- the next line, two columns in from where the first one starts, without
-- the spaces of its column, and the pieces after it follow it there. The
-- pieces that fit stay in their columns.
cellsLine :: [Cell] -> Doc Style
cellsLine [] = mempty
cellsLine (Cell before first after : rest) = hang 2 (spaces before <> first <> go after rest)
  where
    go _ [] = mempty
    -- The piece is in the group of the break before it, so that it
    -- moves whole to the next line before it breaks inside: a list
    -- after a title stays together when it fits on a line of its own
    go trailing (Cell leading doc after' : others) =
      onScreenBreak (spaces (trailing + 2 + leading)) doc <> go after' others
    spaces n = pretty (replicate n ' ')

-- | What separates a piece of a line from the one before it, then the
-- piece: the separator given when the piece fits on the line, and a new
-- line otherwise. Off a screen, in a file or a pipe, it is always the
-- separator: no line of a view breaks there
-- ("Haskoin.Wallet.Cli.Style").
onScreenBreak :: Doc Style -> Doc Style -> Doc Style
onScreenBreak apart piece = pageWidth $ \page -> case screenOf page of
  Just _ -> group (flatAlt hardline apart <> piece)
  Nothing -> apart <> piece

-- | How many columns of the terminal a text takes. A character of most
-- scripts takes one, one of the East Asian scripts or an emoji two, and a
-- combining accent none. Counting characters would put a cell after such
-- a text out of its column, so every padding counts columns. A character
-- of ambiguous width counts one, as most terminals show it.
shownWidth :: String -> Int
shownWidth = realLength

{- Lists and words -}

-- | Items one after the other, a comma between them. On a screen too
-- narrow for them, an item that does not fit starts the next line, and
-- the comma stays before the break. The next line starts where
-- 'goingOn' says.
commaList :: [Doc Style] -> Doc Style
commaList [] = mempty
commaList items@(first : rest) = goingOn items (first <> mconcat ["," <> onScreenBreak " " item | item <- rest])

-- | A list or a sentence of the pieces given, with its next lines where
-- they read best. They start under its first piece, so that it reads as
-- one block beside what comes before it on its line. When it starts so
-- far to the right that its widest piece does not fit there, they start
-- two columns in from the start of its line instead, if the piece fits
-- there: on a screen of 40 columns, an amount beside a name has no room
-- under the first one. Off a screen, they are always under the first
-- piece.
goingOn :: [Doc Style] -> Doc Style -> Doc Style
goingOn pieces body =
  pageWidth $ \page -> column $ \start -> nesting $ \margin ->
    if maybe False (goesIn start margin) (screenOf page) then nest 2 body else align body
  where
    -- The widest piece, with the comma that may follow it
    widest = 1 + maximum (0 : (shownWidth . renderPlain <$> pieces))
    goesIn start margin screen = start + widest > screen && margin + 2 + widest <= screen

-- | A sentence of words and amounts, wrapped at the width of the screen,
-- and at 80 columns at most ('screenColumns'), on a wider screen and off
-- a terminal too.
--
-- The layout wraps at the width of the screen and knows no other, so on
-- a wider screen the words are put on their lines here: each line takes
-- the words that fit, the first from the column the sentence starts at,
-- the others from that of its indentation.
sentence :: [Doc Style] -> Doc Style
sentence said = pageWidth $ \page -> case screenOf page of
  Just screen
    | screen > screenColumns ->
        column $ \start -> nesting $ \margin -> vsep (hsep <$> filledWithin (screenColumns - start) (screenColumns - margin) said)
  _ -> fillSep said

-- | Words put on lines, each line taking the words that fit: the first
-- line in the columns given first, the others in those given second
filledWithin :: Int -> Int -> [Doc Style] -> [[Doc Style]]
filledWithin _ _ [] = []
filledWithin firstWidth otherWidth (firstWord : rest) = go firstWidth [firstWord] (widthOf firstWord) rest
  where
    go _ row _ [] = [reverse row]
    go width row used (next : others)
      | used + 1 + widthOf next <= width = go width (next : row) (used + 1 + widthOf next) others
      | otherwise = reverse row : go otherWidth [next] (widthOf next) others
    widthOf = shownWidth . renderPlain

-- | The words of a text, for a sentence
wordsOf :: String -> [Doc Style]
wordsOf = map pretty . words

-- | The words of a text, each in the style, for a sentence or a 'flow' of
-- words in a colour with other pieces among them
wordsIn :: Style -> String -> [Doc Style]
wordsIn style = map (annotate style . pretty) . words

-- | The words of a sentence with a mark after the last one, without a
-- space: a comma or a colon, which must not start a line
endingWith :: Doc Style -> [Doc Style] -> [Doc Style]
endingWith _ [] = []
endingWith mark said = init said <> [last said <> mark]

-- | Words and amounts one space apart, on one line where the screen is
-- wide enough and in a file. On a screen too narrow for them, a word
-- that does not fit starts the next line, under the first word.
--
-- It is for a line of words that was always one line. A 'sentence' is
-- wrapped at 80 columns on any screen and in a file too: a line that
-- becomes one would change in the files and the scripts that read it.
flow :: [Doc Style] -> Doc Style
flow [] = mempty
flow (first : rest) = align (first <> mconcat [onScreenBreak " " word | word <- rest])

-- | A text of several words, which goes on to the next line between two
-- words on a screen too narrow for it ('flow'). A text that is not split in words is one piece,
-- which never breaks: a name, a time, a path.
prose :: String -> Doc Style
prose = flow . wordsOf

-- | A text of several words in a style ('prose')
proseIn :: Style -> String -> Doc Style
proseIn style = annotate style . prose

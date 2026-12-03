{-# LANGUAGE OverloadedStrings #-}

-- | Reading the text of a TOML file, and setting one of its keys while
-- every other character of the text stays as it is.
--
-- The configuration file of hw is TOML, so that its user can write
-- comments in it ("Haskoin.Wallet.Config"). setconfig changes keys of
-- that file. No TOML library for Haskell writes a file back with its
-- comments: they all read the file into values, and write the values out
-- again. So this module does not write the file out again. It finds where
-- the value of the key is in the text, and puts the new value there
-- ('setTomlKey').
--
-- The place of a value is not guessed from the look of a line. The parser
-- of the library says where each value starts, and its lexer says where
-- the value ends (@valueEnd@). A value in quotes that holds a @#@, or an
-- array on several lines, is then read as TOML reads it.
--
-- A key the file does not have is added as a new line. It goes below the
-- comment that shows its default, such as @# unit = "btc"@, when the file
-- has one, since the words about the key are there. Otherwise it goes at
-- the end of the file, or above the first table of a file that has one,
-- since a line below the header of a table is a key of that table
-- (@addLine@).
--
-- Every change is checked before it is given back. The new text is read
-- again, and must hold the settings of the old text with the one key
-- changed, and nothing else. A change that fails this check is refused,
-- with a reason, and the caller tells the user which line to write by
-- hand. Two cases are refused before the check, since their change would
-- lose something:
--
-- * a value that is a table, which no setting setconfig writes is
-- * a value with a comment inside, such as an array on several lines with
--   a comment after one of its elements, since the new value would
--   replace the comment too
module Haskoin.Wallet.Config.TomlEdit
  ( TomlFile (..),
    readToml,
    setTomlKey,
    tomlLine,
    tomlValue,
    atLine,
  )
where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Char (isAlphaNum, isLetter)
import Data.List (dropWhileEnd, find)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Prettyprinter (LayoutOptions (..), PageWidth (..), layoutPretty, (<+>))
import Prettyprinter.Render.Text (renderStrict)
import Toml.Pretty (TomlDoc, prettySimpleKey, prettyValue)
import Toml.Semantics (SemanticError (..), Table' (..), Value, Value' (..), forgetValueAnns, semantics, valueAnn)
import Toml.Syntax (Context (..), Expr (..), Located (..), Position (..), Token (..), parseRawToml, scanToken)

{- Reading -}

-- | The text of a TOML file, read
data TomlFile = TomlFile
  { -- | The keys at the top of the file, those of no table, each with
    -- the place of the key and its value. The value knows the place it
    -- starts at in the text. A table of the file is one of these keys
    -- too, and its value holds the keys of the table.
    tomlKeys :: Map Text (Position, Value' Position),
    -- | The line of the first table header of the file, such as
    -- @[journal-accounts]@, when it has one. The keys below that line
    -- belong to a table. hw writes no table, so a file hw wrote has
    -- none until its user writes one.
    tomlFirstTable :: Maybe Int
  }

-- | Read the text of a TOML file, or say where it is not TOML and why, as
-- in "at line 3, column 8: parse error: unexpected '='"
readToml :: Text -> Either String TomlFile
readToml text = do
  expressions <- first notSyntax (parseRawToml text)
  MkTable keys <- first notMeaning (semantics expressions)
  return
    TomlFile
      { tomlKeys = keys,
        tomlFirstTable = listToMaybe [posLine place | Just place <- tableHeader <$> expressions]
      }
  where
    notSyntax (Located place reason) =
      "at line " <> show (posLine place) <> ", column " <> show (posColumn place) <> ": " <> reason <> syntaxHint place
    -- The mistakes most often made in a TOML file, which the words of the
    -- parser do not name. A text without its quotes, as in: unit = sat.
    -- The parser then finds a word where a value goes, and calls it a
    -- bare key. True or False with a capital, which TOML reads as such a
    -- word too. A text without its closing quote, which runs to the end
    -- of the line ('endsInText').
    syntaxHint place
      | afterEquals place && Text.toLower (wordAt place) `elem` ["true", "false"] = ". Write true or false in small letters."
      | afterEquals place && startsWord place = ". A text goes in quotes, as in \"btc\"."
      | atEndOfLine place && endsInText (lineAt place) = ". A closing quote is missing."
      | otherwise = ""
    afterEquals place = "=" `Text.isSuffixOf` Text.stripEnd (beforeOnLine place)
    beforeOnLine place = Text.take (posColumn place - 1) (lineAt place)
    lineAt place = fromMaybe "" (listToMaybe (drop (posLine place - 1) (Text.lines text)))
    wordAt place = Text.takeWhile isAlphaNum (Text.drop (posColumn place - 1) (lineAt place))
    startsWord place = maybe False (isLetter . fst) (Text.uncons (Text.drop (posColumn place - 1) (lineAt place)))
    atEndOfLine place = posColumn place > Text.length (lineAt place)
    -- The library tells three ways a key can be defined twice apart. They
    -- all mean that the file gives the key two values.
    notMeaning problem = atLine (posLine (errorAnn problem)) ("the key " <> show (errorKey problem) <> " is set twice")
    tableHeader expression = case expression of
      TableExpr ((place, _) :| _) -> Just place
      ArrayTableExpr ((place, _) :| _) -> Just place
      KeyValExpr _ _ -> Nothing


-- | Whether a line of TOML ends inside a text: a quote opened it, double
-- or single, and none closed it. A quote in a comment opens nothing, and
-- neither does one after a backslash in a text in double quotes, which
-- is a quote of the text itself.
endsInText :: Text -> Bool
endsInText = outside . Text.unpack
  where
    outside [] = False
    outside (c : rest)
      | c == '#' = False
      | c == '"' || c == '\'' = inside c rest
      | otherwise = outside rest
    inside _ [] = True
    inside '"' ('\\' : _ : rest) = inside '"' rest
    inside quote (c : rest)
      | c == quote = outside rest
      | otherwise = inside quote rest

-- | A problem of a file, with the line it is at, as in "at line 12: the
-- key ..."
atLine :: Int -> String -> String
atLine line problem = "at line " <> show line <> ": " <> problem

-- | The settings of a file as values alone, without their places, to
-- compare what two texts say
valuesOf :: TomlFile -> Map Text Value
valuesOf file = forgetValueAnns . snd <$> tomlKeys file

{- Writing -}

-- | The line that sets a key to a value, as in @unit = "sat"@, without
-- the end of the line. A text is written in quotes, and a list on one
-- line, whatever its length.
tomlLine :: Text -> Value -> Text
tomlLine key value = onOneLine (prettySimpleKey key <+> "=" <+> prettyValue value)

-- | A value as a TOML file writes it, as in @"sat"@ or @["btc", "bch"]@
tomlValue :: Value -> Text
tomlValue = onOneLine . prettyValue

-- | What the library writes, on one line whatever its length
onOneLine :: TomlDoc -> Text
onOneLine = renderStrict . layoutPretty (LayoutOptions Unbounded)

-- | Set a key of the text of a TOML file to a value, and give the text
-- back with every other character as it was. Or say why the text was not
-- changed. The reason is the end of a sentence that starts with the name
-- of the file, as in "has a table named \"unit\"".
--
-- A key the text has gets the new value where the old one was. What
-- comes after the value on its line, a comment for instance, stays. A
-- key the text does not have is added as a new line, at the first of the
-- places of @addLine@ where the text then reads as asked.
setTomlKey :: Text -> Value -> Text -> Either String Text
setTomlKey key value text = do
  file <- first ("is not a TOML file, " <>) (readToml text)
  -- The check of every change: the new text says what the old one said,
  -- but for this key
  let asAsked changed = (valuesOf <$> readToml changed) == Right (Map.insert key value (valuesOf file))
  changes <- case Map.lookup key (tomlKeys file) of
    Just (_, old) -> pure <$> replaceValue key old value text
    Nothing -> Right (addLine file key (tomlLine key value) text)
  maybe (Left "would not read as before with this key changed") Right (find asAsked changes)

-- | Put a new value in the place of the value of a key. The key and the
-- equals sign before it stay, and so does what follows the value.
replaceValue :: Text -> Value' Position -> Value -> Text -> Either String Text
replaceValue key old value text = do
  when (isTable old) $ Left ("has a table named " <> show key)
  let start = valueAnn old
      (before, fromValue) = Text.splitAt (posIndex start) text
  (end, commented) <- valueEnd (Located start fromValue)
  when commented $
    Left ("has a comment inside the value of " <> show key <> ", at line " <> show (posLine start) <> ", which the change would remove")
  let after = Text.drop (posIndex end - posIndex start) fromValue
  return (before <> tomlValue value <> after)
  where
    isTable (Table' _ _) = True
    -- An array of tables, written with [[name]] headers
    isTable (List' _ elements) = any isTable elements
    isTable _ = False

-- | Where a value ends, given the text from its first character on, and
-- whether a comment sits inside it.
--
-- The lexer of the library reads the value, one token after another. A
-- text, a number or a boolean is one token, and ends where the token
-- does. An array ends at the bracket that closes it, so its tokens are
-- read until that bracket, counting the arrays inside it. The lexer skips
-- the comments, so a @#@ in the gap between two tokens is the start of
-- one. A @#@ inside a text in quotes is part of its token, and no gap.
--
-- A table written inside braces is not followed to its end. No setting
-- this module writes is one, and its keys are read by other rules than
-- its values.
valueEnd :: Located Text -> Either String (Position, Bool)
valueEnd start = do
  (token, rest) <- next start
  case locThing token of
    TokSquareO -> closing (1 :: Int) False rest
    TokCurlyO -> Left "has a table inside braces"
    _ -> Right (locPosition rest, False)
  where
    next = first (const "could not be read again") . scanToken ValueContext
    -- The arrays still open, whether a comment was seen, and the text
    -- after the last token read
    closing 0 commented rest = Right (locPosition rest, commented)
    closing open commented rest = do
      (token, after) <- next rest
      let gap = Text.take (posIndex (locPosition token) - posIndex (locPosition rest)) (locThing rest)
          seen = commented || Text.any (== '#') gap
      case locThing token of
        TokSquareO -> closing (open + 1) seen after
        TokSquareC -> closing (open - 1) seen after
        TokCurlyO -> Left "has a table inside braces"
        TokEOF -> Left "ends inside a list"
        _ -> closing open seen after

-- | The text with the line of a key it does not have, added at each
-- place the line may go, the best place first. The caller takes the first
-- text that reads as asked.
--
-- The best place is below the last comment that shows a value of the key,
-- as in @# unit = "btc"@. The file hw writes has such a comment for each
-- setting, below the words about it, so the setting lands where the user
-- reads about it, and the default stays in sight. Only a comment above
-- the first table of the file counts. Below it, the line would set a key
-- of that table.
--
-- Without such a comment, the line goes at the end of the file. In a file
-- with a table, the end belongs to the table, so the line goes above the
-- table: below the last line there that is neither empty nor a comment,
-- which is the last setting of no table. The comments right above the
-- header are most often about the table, and stay with it. A user who
-- wrote the table of the journal by hand, in a file without the comments
-- of hw, has such a file, and so has every user of the table when a later
-- hw brings a setting that their file has no comment for.
--
-- A comment and the end of a setting are told here by the look of a line,
-- and a text on several lines can have a line that looks like a comment.
-- A line added inside such a text does not read as asked. So the last
-- place is the line right above the header of the first table, which is
-- outside every value whatever the file holds.
addLine :: TomlFile -> Text -> Text -> Text -> [Text]
addLine file key line text =
  (below <$> shownAsComment) <> case tomlFirstTable file of
    Nothing -> [atEnd <> line <> "\n"]
    Just table -> below <$> [length (dropWhileEnd noSetting (snd <$> aboveTables)), table - 1]
  where
    textLines = Text.splitOn "\n" text
    -- The text with the line added below the first lines, this many
    below count = Text.intercalate "\n" (take count textLines <> [line] <> drop count textLines)
    -- The lines above the first table, each with its number
    aboveTables = maybe id (\table -> take (table - 1)) (tomlFirstTable file) (zip [1 ..] textLines)
    -- The numbers of the comments that show a value of the key, the last
    -- one first
    shownAsComment = reverse [number | (number, content) <- aboveTables, showsKey content]
    showsKey content = isJust $ do
      comment <- Text.stripPrefix "#" (Text.stripStart content)
      afterKey <- Text.stripPrefix key (Text.stripStart comment)
      Text.stripPrefix "=" (Text.stripStart afterKey)
    -- An empty line or a comment
    noSetting content = Text.null (Text.strip content) || "#" `Text.isPrefixOf` Text.stripStart content
    -- The text, ending with the end of a line unless it is empty
    atEnd
      | Text.null text || "\n" `Text.isSuffixOf` text = text
      | otherwise = text <> "\n"

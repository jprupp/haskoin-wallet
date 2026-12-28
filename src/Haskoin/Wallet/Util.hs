{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
-- The instance that reads a time from JSON: see it below
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Small helpers with no meaning of their own in the wallet, shared by
-- modules that should not depend on one another.
module Haskoin.Wallet.Util where

import Control.Applicative ((<|>))
import Control.Monad (forM, zipWithM, (<=<))
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.State (MonadState (..))
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder)
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as BL
import Data.Bytewise.Json (Parser)
import qualified Data.Bytewise.Json as JSON
import qualified Data.Bytewise.Json.KeyMap as KeyMap
import Data.Char (GeneralCategory (..), generalCategory, isAlpha, isAlphaNum, isAscii, isDigit, isHexDigit, isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.Int (Int64)
import Data.List (intersperse)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8Builder)
import qualified Data.Text.Read as Read
import Data.Time (TimeZone, UTCTime, defaultTimeLocale, formatTime, getTimeZone, utc, zonedTimeToUTC)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Haskoin
import Haskoin.Crypto.Keys.Slip39 (slip39WordListMap)
import Haskoin.Wallet.Failure (Failure, orFail)
import Haskoin.Wallet.Network (HwNetwork)
import Numeric (showHex)
import Numeric.Natural (Natural)
import System.Random (StdGen, uniformShuffleList)
import Text.DocLayout (realLength)

{- Errors -}

-- | A value that may be missing, or the error to raise in its place, in
-- any monad that has errors. haskoin-core no longer has it, since it has
-- no monad transformer.
liftMaybe :: (MonadError e m) => e -> Maybe a -> m a
liftMaybe e = maybe (throwError e) return

{- Lists -}

-- | The list once every item of it is worked out, as far as its first
-- constructor: asking for the list works them all out. A list made by a
-- lazy function keeps what it was made from until its last item is read:
-- the rows of a query, or the object that 'prettyJson' walks. This lets go
-- of it at once.
wholeList :: [a] -> [a]
wholeList items = foldr seq () items `seq` items

{- JSON -}

-- | A JSON document as hw writes it, to a file or to the screen: indented
-- by two spaces and ending with a newline.
--
-- A character that the screen views write out ('visibleText') is written
-- as a JSON escape, such as \\u202e ('jsonString'). The encoder of
-- bytewise escapes only the characters below U+0020, and leaves DEL, the
-- C1 characters such as U+009B (ESC [ in 8 bits) and the format characters
-- such as U+202E as they are. A label from the file of another wallet
-- could then still move the cursor or turn the text around on a terminal
-- that shows the answer of --json. The escape is valid JSON, so a script
-- reads the same text.
--
-- This is the whole text in one piece, for a file and for a short answer.
-- An answer that may be long is written from 'encodeJsonPrettyLazy'.
encodeJsonPretty :: (JSON.ToJSON a) => a -> BS.ByteString
encodeJsonPretty = BL.toStrict . encodeJsonPrettyLazy

-- | The document of 'encodeJsonPretty', the same bytes, in pieces of
-- about 32 KiB. Each piece is made when it is read, from the part of the
-- value it writes, and nothing here keeps a piece or a part that was
-- read. So a program that writes each piece as it comes holds one piece
-- and the value of one item of each list, whatever the size of the
-- document.
--
-- The answer of txs --json for 25000 transactions is 42 MB of text. Made
-- whole, it took the peak memory of hw to 363 MiB: its @Value@ of
-- bytewise is about 110 MiB, and the text was held three times, in
-- pieces, in one piece, and decoded to look for hidden characters.
-- Written piece by piece, the peak is 169 MiB, and it is reached before
-- the first piece is made: the text adds nothing to what reading the
-- answer takes.
encodeJsonPrettyLazy :: (JSON.ToJSON a) => a -> BL.ByteString
encodeJsonPrettyLazy = Builder.toLazyByteString . (<> "\n") . prettyJson 0 . JSON.toJSON

-- | A JSON value over several lines, at a depth of indentation: each item
-- of an array and each field of an object has a line, two spaces further
-- in than the bracket that opens it, and an empty array or object stays
-- on one line. The fields of an object come in the order of the codes of
-- the characters of their names.
--
-- bytewise writes a document on one line and has no other layout, so hw
-- has its own. Its bytes are those that aeson-pretty wrote for hw before
-- hw moved to bytewise, and scripts and the desktop app read them: the
-- tests of this module pin them.
--
-- The value is let go of as it is written ('encodeJsonPrettyLazy'), which
-- two choices here keep true. The items of an array are written one after
-- the other with nothing that holds the first. The fields of an object are
-- taken out of it before the first is written ('wholeList'): the list that
-- bytewise gives is lazy, and its rest holds the object, so every field
-- stayed until the last one was written. The answer of a listing is an
-- object whose list of rows is not its last field: with the lazy list, the
-- 25000 transactions of the measure above stayed as a @Value@, 110 MiB of
-- it, until the end, and the peak was 292 MiB.
prettyJson :: Int -> JSON.Value -> Builder
prettyJson depth = \case
  JSON.Array items -> compound "[" "]" (prettyJson inner) items
  JSON.Object fields -> compound "{" "}" field (wholeList (KeyMap.toAscList fields))
  leaf -> jsonLeaf leaf
  where
    inner = depth + 1
    field (name, item) = jsonString name <> ": " <> prettyJson inner item
    indent level = Builder.byteString (BS.replicate (2 * level) 0x20)
    compound open close _ [] = open <> close
    compound open close write (first : rest) =
      open <> "\n" <> line first <> foldr (\item more -> ",\n" <> line item <> more) ("\n" <> indent depth <> close) rest
      where
        line item = indent inner <> write item

-- | A JSON value that holds no other: a text, a number, a truth value or
-- null, written the same in every layout. A text has its hidden
-- characters written out ('jsonString'), and a number past 10^19 has a
-- power of ten ('exponentForm').
jsonLeaf :: JSON.Value -> Builder
jsonLeaf = \case
  JSON.String text -> jsonString text
  JSON.Number number | abs number > JSON.scientific 1 19 -> exponentForm number
  leaf -> JSON.fromEncoding (JSON.value leaf)

-- | A JSON object on one line that ends with a new line, with no space,
-- its fields in the order given: one event of sync --events
-- ("Haskoin.Wallet.Cli.Events"). A program reads such lines one by one as
-- they come, which the layout of an answer ('encodeJsonPretty') does not
-- allow: a line there is a part of a value.
--
-- The fields keep their order, where an answer sorts them, so that a
-- person who reads the lines of a log finds the kind of each event first.
-- The texts are written as those of an answer are, hidden characters
-- written out ('jsonString').
encodeJsonLine :: [JSON.Pair] -> BS.ByteString
encodeJsonLine fields = BL.toStrict (Builder.toLazyByteString (compactObject fields <> "\n"))

-- | A JSON object with no space and no line break, its fields in the
-- order given
compactObject :: [JSON.Pair] -> Builder
compactObject fields = "{" <> commaSeparated [jsonString name <> ":" <> compactJson item | (name, item) <- fields] <> "}"

-- | A JSON value with no space and no line break. The fields of an
-- object inside it come in the order of 'prettyJson'.
compactJson :: JSON.Value -> Builder
compactJson = \case
  JSON.Array items -> "[" <> commaSeparated (compactJson <$> items) <> "]"
  JSON.Object fields -> compactObject (KeyMap.toAscList fields)
  leaf -> jsonLeaf leaf

-- | The pieces, with a comma between two of them
commaSeparated :: [Builder] -> Builder
commaSeparated = mconcat . intersperse ","

-- | A text between double quotes, as a value or as the name of a field of
-- a JSON document, with each character that cannot stand for itself
-- written as its escape ('jsonEscapeOf').
--
-- hw writes the text itself, and not with the encoder of bytewise, for
-- the hidden characters that this encoder leaves as they are
-- ('encodeJsonPretty'). They were once written out in a second pass over
-- the whole document, decoded for it: a second and a third copy of the
-- text. Outside a text, a document holds no hidden character, so the
-- bytes are the same.
jsonString :: Text -> Builder
jsonString text
  | Text.any (isJust . jsonEscapeOf) text = quote <> encodeUtf8Builder (Text.concatMap written text) <> quote
  | otherwise = quote <> encodeUtf8Builder text <> quote
  where
    quote = Builder.char7 '"'
    written c = maybe (Text.singleton c) Text.pack (jsonEscapeOf c)

-- | The escape of a character in a text of JSON, for a character that
-- cannot stand for itself there. A double quote and a backslash take a
-- backslash. A line feed, a carriage return and a tab are written by
-- their letters, as bytewise and aeson write them. Any other character
-- that the screen views write out ('isHidden') is written by its code
-- ('unicodeEscape'): those below U+0020, which JSON does not allow in a
-- text, and DEL, the C1 characters and the format characters, which it
-- allows.
jsonEscapeOf :: Char -> Maybe String
jsonEscapeOf c = case c of
  '"' -> Just "\\\""
  '\\' -> Just "\\\\"
  '\n' -> Just "\\n"
  '\r' -> Just "\\r"
  '\t' -> Just "\\t"
  _
    -- Most characters are these: no table of Unicode is asked about them
    | c >= ' ' && c < '\DEL' -> Nothing
    | isHidden c -> Just (unicodeEscape c)
    | otherwise -> Nothing

-- | A character as the escape of JSON for its code: \\u and four
-- hexadecimal digits, or the two escapes of its surrogate pair past
-- U+FFFF, as JSON asks
unicodeEscape :: Char -> String
unicodeEscape c
  | code <= 0xffff = unit code
  | otherwise = unit (0xd800 + shiftR past 10) <> unit (0xdc00 + past .&. 0x3ff)
  where
    code = fromEnum c
    past = code - 0x10000
    unit n = let digits = showHex n "" in "\\u" <> replicate (4 - length digits) '0' <> digits

-- | A number with one digit before the point and a power of ten, as in
-- 1.8446744073709551615e19: the form of a number past 10^19 in a document
-- of 'prettyJson'. No amount of a chain is that large (2^64 - 1 satoshis
-- are 1.8e19), and bytewise would write all the digits of such a number.
exponentForm :: JSON.Number -> Builder
exponentForm number = Builder.string7 (sign <> [first] <> "." <> decimals <> "e" <> show power)
  where
    normal = JSON.normalize number
    sign = if JSON.coefficient normal < 0 then "-" else ""
    (first, rest) = case show (abs (JSON.coefficient normal)) of
      digit : digits -> (digit, digits)
      [] -> ('0', "")
    decimals = if null rest then "0" else rest
    power = length rest + JSON.base10Exponent normal

-- | A time as every JSON answer of hw writes it: text in UTC, to the
-- second, as in 2026-11-17T23:04:10Z. A script then needs one parser for
-- every time, whatever the precision hw keeps: a time written with all
-- its precision has from no decimal to twelve, as many as the time has.
jsonTime :: UTCTime -> JSON.Value
jsonTime = JSON.String . Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

-- | A time is read from the text that 'jsonTime' writes, and from any
-- text of ISO 8601 with a date, a time of day to the second or finer, and
-- Z or an offset such as +01:00.
--
-- bytewise has no instance for a time, and hw reads one in many places,
-- so the instance is here, away from the class and the type. There is no
-- instance to write one, on purpose: a time is written with 'jsonTime',
-- and the compiler refuses a time given to @.=@ as it is.
instance JSON.FromJSON UTCTime where
  parseJSON = JSON.withText "a time" $ \text ->
    let typed = Text.unpack text
     in maybe (fail ("could not read the time " <> show typed)) return $
          iso8601ParseM typed <|> (zonedTimeToUTC <$> iso8601ParseM typed)

{- Rows -}

-- | A count of rows as a query of the database takes it, in 64 bits. A
-- larger count is as good as the largest one, past every row, rather than
-- wrapping around: 2^64 + 1 read as 1 gave a single row.
rowLimit :: (Num a) => Natural -> a
rowLimit n = fromIntegral (min n (fromIntegral (maxBound :: Int64)))

{- Text from outside -}

-- | A text from outside the wallet, such as a label of a file, made safe
-- to show on a terminal: every character that is an order rather than
-- text is written as an escape. A terminal obeys control characters, so a
-- label holding them could move the cursor, erase what hw printed and
-- write a recipient of its choice in its place; a format character such
-- as U+202E turns the text after it around. Those are the control
-- characters, the format characters but the two joiners, and the line and
-- paragraph separators. A line break shows as \n, a carriage return as \r
-- and a tab as \t, any other by its code point in hexadecimal: \x1b,
-- \u202e, \U000e0001. The zero-width joiner and non-joiner stay, since
-- emoji and some scripts need them, and they move nothing.
visibleText :: Text -> Text
visibleText text
  | Text.any isHidden text = Text.concatMap visibleChar text
  | otherwise = text
  where
    visibleChar c
      | isHidden c = Text.pack (escapeOf c)
      | otherwise = Text.singleton c

-- | 'visibleText' for a text of several lines, which keeps them: every
-- character that is an order is written as an escape, but the line
-- break. A message hw writes outside a document has lines of its own, and
-- so has a message to sign, shown on a terminal. A carriage return is
-- written out: alone, it would send the cursor back to the start of the
-- line, and what follows would cover what was there.
visibleLines :: Text -> Text
visibleLines = Text.intercalate "\n" . map visibleText . Text.splitOn "\n"

-- | A label or a description between double quotes, as every view and
-- every sentence of hw writes one, which sets it apart on its line. A
-- double quote of the text is written \\", so that the quote that ends
-- the text is the last one: a label could otherwise close its own quotes
-- and go on as a tag or a path the thing does not have. A backslash is
-- written twice, so that the two marks, and the escapes of 'visibleText',
-- are told from a backslash the user typed. What the text hides is
-- written out ('visibleText').
quotedText :: Text -> Text
quotedText text = "\"" <> visibleText (Text.concatMap marked text) <> "\""
  where
    marked '"' = "\\\""
    marked '\\' = "\\\\"
    marked c = Text.singleton c

-- | The longest start of a text that 'quotedText' writes in the given
-- columns of the terminal at most, the quotes aside. Each character counts
-- the columns of what 'quotedText' writes for it: its escape for one that
-- is hidden, ten columns for @\\U000e0001@, two for a double quote or a
-- backslash, and its own width for any other. A cut by the count of the
-- characters would let each one stand for up to ten columns.
quotedStart :: Int -> Text -> Text
quotedStart columns text = Text.take shown text
  where
    shown = length (takeWhile (<= columns) (scanl1 (+) (quotedWidth <$> Text.unpack text)))
    quotedWidth c
      | isHidden c = length (escapeOf c)
      | c `elem` ['"', '\\'] = 2
      | otherwise = realLength [c]

-- | Whether a character is an order to the terminal or to the layout,
-- which 'visibleText' writes as an escape
isHidden :: Char -> Bool
isHidden c = case generalCategory c of
  Control -> True
  Format -> c `notElem` ['\x200C', '\x200D']
  LineSeparator -> True
  ParagraphSeparator -> True
  _ -> False

-- | The escape of a character, as 'visibleText' writes it
escapeOf :: Char -> String
escapeOf c = case c of
  '\n' -> "\\n"
  '\r' -> "\\r"
  '\t' -> "\\t"
  _
    | code <= 0xff -> "\\x" <> hexDigits 2
    | code <= 0xffff -> "\\u" <> hexDigits 4
    | otherwise -> "\\U" <> hexDigits 8
  where
    code = fromEnum c
    hexDigits width = let digits = showHex code "" in replicate (width - length digits) '0' <> digits

-- | The escape that 'visibleText' writes ('escapeOf') at the start of the
-- text, if one is there: \n, \r, \t, or \x, \u or \U and 2, 4 or 8
-- hexadecimal digits. A backslash the user typed followed by such letters
-- reads as one too.
escapeAtStart :: Text -> Maybe Text
escapeAtStart text = case Text.unpack (Text.take 2 text) of
  ['\\', c]
    | c `elem` ("nrt" :: String) -> Just (Text.take 2 text)
    | Just count <- lookup c [('x', 2), ('u', 4), ('U', 8)],
      let digits = Text.take count (Text.drop 2 text),
      Text.length digits == count && Text.all isHexDigit digits ->
        Just (Text.take (2 + count) text)
  _ -> Nothing

{- Files of the user -}

-- | A text without the byte order mark that some editors of Windows write
-- at the start of a file of UTF-8. No one sees it, and a reader of the
-- text would take it for a part of the first word.
withoutByteOrderMark :: Text -> Text
withoutByteOrderMark text = fromMaybe text (Text.stripPrefix "\xFEFF" text)

{- Errors -}

-- | The result of an IO action that answers a sentence when it fails, as
-- the failure of the action that calls it ('orFail')
liftEitherIO :: (MonadIO m) => IO (Either String a) -> ExceptT Failure m a
liftEitherIO = orFail <=< liftIO

{- Addresses -}

-- | An address as the user types it, which must be one of the network
textToAddrE :: (HwNetwork n) => Network n -> Text -> Either String (Address n)
textToAddrE net a = maybeToEither (notAnAddress a net.name) (textToAddr a)

-- | The refusal of a text that is no address on a network, or on a set of
-- them, as the error names it. The error names the text, so that the user
-- sees the typo, unless the text has the form of a private key
-- ('hasSecKeyForm'): an error goes to the screen, to the log of a script
-- and to --json, where a key must never be.
notAnAddress :: Text -> String -> String
notAnAddress typed networks
  | hasSecKeyForm typed = secKeyNotAddress
  | otherwise = "The address " <> Text.unpack typed <> " is not valid on " <> networks

-- | What hw answers to a private key given where an address goes
secKeyNotAddress :: String
secKeyNotAddress = "This is a private key, not an address"

-- | Whether a word has the form of a private key in WIF or of a minikey,
-- valid or not. A user with a paper wallet has a key in hand, and may give
-- it where its address goes.
--
-- The form is the length and the first character: 51 characters after 5
-- or 9, 52 after K, L or c, on every network, and 22 or 30 after S for a
-- minikey. The checksum is left aside on purpose: a key with one character
-- wrong is the key all the same, found again in moments by trying the
-- characters of that place. No address has this form, since none starts
-- with one of these characters.
--
-- A key in 64 hexadecimal digits is not seen: a transaction id has the
-- same form, and is what a user most often holds in that form.
hasSecKeyForm :: Text -> Bool
hasSecKeyForm word = Text.all isAsciiAlphaNum word && (wif || minikey)
  where
    wif = startsWith "59" 51 || startsWith "KLc" 52
    minikey = startsWith "S" 22 || startsWith "S" 30
    startsWith firsts len = Text.length word == len && Text.any (== Text.head word) firsts

-- | Whether the character is a letter or a digit of ASCII, which the text
-- of a private key is made of
isAsciiAlphaNum :: Char -> Bool
isAsciiAlphaNum c = isAscii c && isAlphaNum c

-- | Whether a word of an error may be a private key, valid or not, which
-- the error must not show ('hidingSecrets'): a key in WIF or a minikey
-- ('hasSecKeyForm'), a key in WIF with one character lost or added, or an
-- extended private key with one character mistyped, lost or added, or a
-- key that BIP 38 encrypted with a passphrase. Such a key is the key all
-- the same, found again in moments against its checksum.
--
-- An extended private key is the master key that hw takes in place of the
-- mnemonic and prints with --show-master-key, or the key of an account.
-- BIP32 writes it in 111 characters that start with xprv, or tprv on a test
-- network. SLIP-132 gives other wallets other first letters for other
-- kinds of address: yprv, zprv, Yprv and Zprv, and uprv, vprv, Uprv and
-- Vprv on a test network. No address, hash or path starts so, and an
-- extended public key starts with pub after its first letter.
--
-- BIP 38 writes a key encrypted with a passphrase in 58 characters that
-- start with 6P, as a paper wallet often holds it. hw does not read it,
-- so its owner meets a refusal. A passphrase is often weak. No address
-- starts with a 6, and no hash holds a P.
--
-- These longer forms are for the error alone. The refusals that tell a
-- user what to do with a key ('secKeyNotAddress') know the exact forms of
-- 'hasSecKeyForm', since their advice is for those keys.
isSecretWord :: Text -> Bool
isSecretWord word = Text.all isAsciiAlphaNum word && (hasSecKeyForm word || wif || extended || encrypted)
  where
    wif = (first `elem` ["5", "9"] && near 51) || (first `elem` ["K", "L", "c"] && near 52)
    first = Text.take 1 word
    extended = Text.take 4 word `elem` ["xprv", "tprv", "yprv", "zprv", "Yprv", "Zprv", "uprv", "vprv", "Uprv", "Vprv"] && near 111
    encrypted = Text.take 2 word == "6P" && near 58
    near len = abs (Text.length word - len) <= 1

-- | Whether a word is one of the words of a mnemonic of BIP39 or of a
-- share of SLIP-39, in any case
isSeedWord :: Text -> Bool
isSeedWord word = lower `Map.member` wordListMap || lower `Map.member` slip39WordListMap
  where
    lower = Text.toLower word

-- | The text of an error, with every private key in it replaced by a
-- mention of one ('isSecretWord'), and every mnemonic by a mention of one.
-- A command given a key or a mnemonic in the place of something else
-- quotes what was typed in its refusal: an address the wallet does not
-- have, a hash that is not valid, an argument it cannot parse, a line of
-- an --address-file. No command knows that it holds a secret, so the
-- secret is taken out where the error is printed, whatever wrote it: the
-- error line of "Haskoin.Wallet.Cli.Style" for the screen, and the JSON of
-- an error answer in "Haskoin.Wallet.Cli.Response".
--
-- The words looked at for a key are the runs of letters and digits, so
-- that a key is found with punctuation against it, as in KEY:0 or in
-- quotes. The error has written out the hidden characters of a text it
-- quotes ('visibleText'), so each escape is a piece of its own
-- ('secretPieces'): its letters are no part of a key or of a word. A line
-- of a file saved with a byte order mark starts with \ufeff, and a file
-- of columns has \t between them.
--
-- A mnemonic is 12 words or more in a row, each of the list of BIP39 or
-- of SLIP-39 ('isSeedWord'), with a gap between two words that holds
-- white space or an escape, and at most a comma and the number of the
-- next word ('seedGap'): 12 words for the smallest mnemonic of BIP39, and
-- 20 or 33 for a share of SLIP-39. The sentences of hw have 6 such words
-- in a row at most, since \"the\", \"a\" and \"is\" are of neither list. A
-- word that is mistyped, or of neither list, cuts the run: a part of fewer
-- than 12 words is shown. A word of the list that hw writes against the
-- mnemonic is taken with it. A looser rule would take more of the
-- sentence.
hidingSecrets :: Text -> Text
hidingSecrets = hidingKeys . Text.concat . hidingMnemonics . secretPieces isAsciiLetter
  where
    hidingKeys = Text.concat . map hiddenKey . secretPieces isAsciiAlphaNum
    hiddenKey piece
      | isSecretWord piece = "(a private key, not shown)"
      | otherwise = piece
    -- The pieces of the text, runs of letters and runs of other
    -- characters, with each mnemonic replaced. A run of fewer than 12
    -- words is passed over by its first word, so a word is looked at 12
    -- times at most.
    hidingMnemonics [] = []
    hidingMnemonics pieces@(piece : rest) = case seedRun pieces of
      (count, after) | count >= (12 :: Int) -> "(a mnemonic, not shown)" : hidingMnemonics after
      _ -> piece : hidingMnemonics rest
    -- The number of words of the run of seed words at the start of the
    -- pieces, and the pieces after it
    seedRun (word : rest)
      | isSeedWord word = case break (Text.all isAsciiLetter) rest of
          (gap, more)
            | seedGap gap,
              (count, after) <- seedRun more,
              count > 0 ->
                (count + 1, after)
          _ -> (1, rest)
    seedRun pieces = (0, pieces)
    isAsciiLetter c = isAscii c && isAlpha c

-- | The text of an error in pieces, as 'hidingSecrets' reads it: each
-- escape that 'visibleText' wrote is a piece of its own
-- ('escapeAtStart'), and the rest is in runs of characters on the same
-- side of the test.
secretPieces :: (Char -> Bool) -> Text -> [Text]
secretPieces inRun text = case (escapeAtStart text, Text.uncons text) of
  (Just escape, _) -> escape : secretPieces inRun (Text.drop (Text.length escape) text)
  (Nothing, Just (c, rest)) ->
    let (run, after) = Text.span (\d -> d /= '\\' && inRun d == inRun c) rest
     in Text.cons c run : secretPieces inRun after
  (Nothing, Nothing) -> []

-- | Whether the pieces between two words of the lists of seed words keep
-- them in one mnemonic: white space and escapes, with at most a comma and
-- the number of the next word, one or two digits and a full stop, a
-- parenthesis or a colon. newportfolio shows a mnemonic so, a number before
-- each word (1. snow  2. senior), and a list may have commas.
seedGap :: [Text] -> Bool
seedGap pieces = not (null pieces) && numberOrNone (fromMaybe marks (Text.stripPrefix "," marks))
  where
    marks = Text.filter (not . isSpace) (Text.concat (filter (\piece -> escapeAtStart piece /= Just piece) pieces))
    numberOrNone mark = Text.null mark || (Text.length number `elem` [1, 2] && Text.all isDigit number && Text.takeEnd 1 mark `elem` [".", ")", ":"])
      where
        number = Text.dropEnd 1 mark

-- | The addresses of a text, as an --address-file holds them: every
-- word that is an address of the network, on any line, as 'wordsOfLines'
-- reads them, after a byte order mark ('withoutByteOrderMark'). A line
-- with no address is named by its number and its text, or by its number
-- alone when it holds a private key ('hasSecKeyForm'), which the error
-- would bring from the file to the screen. A key is looked for between
-- white space and the characters that the error writes as an escape
-- ('isHidden'), as a space of no width.
parseAddresses :: (HwNetwork n) => Text -> Either String [Address n]
parseAddresses = wordsOfLines noAddress textToAddr . withoutByteOrderMark
  where
    noAddress number line
      | any hasSecKeyForm (Text.split (\c -> isSpace c || isHidden c) line) =
          "Line " <> show number <> " holds a private key, not an address. Give the keys with --key-file, or the address of the key in the --address-file"
      | otherwise = "No address on line " <> show number <> ": " <> Text.unpack (visibleText line)

-- | An address as it is written in a message or on the screen
addrToString :: (HwNetwork n) => Address n -> String
addrToString = Text.unpack . addrToText

{- Text the user types -}

-- | The rule of a label or of a description typed on the command line,
-- which the refusal names by the word given: one line of text, as the
-- screen shows it, with no space at either end. An empty one is none.
--
-- A character that the views write as an escape ('isHidden') is refused:
-- the user would then read \\n or \\u202e where the text was typed. Such
-- a character is often pasted unseen, as a space of no width is, so the
-- refusal names the first one. A space at either end is what a quoting
-- slip on the command line leaves. It is refused and not trimmed: a text
-- of spaces alone would otherwise remove the label held, as an empty one
-- does.
--
-- The rule is for what the user types. A label or a description of a file
-- is read as it is, since another wallet may have written it, and the
-- views write out what it hides ('visibleText').
checkTypedText :: String -> Text -> Either String ()
checkTypedText what typed
  | Just hidden <- Text.find isHidden typed =
      Left ("The " <> what <> " must not contain a line break or a control character: it holds " <> escapeOf hidden)
  | Text.strip typed /= typed = Left ("The " <> what <> " must not start or end with a space")
  | otherwise = Right ()

{- Files of words -}

-- | The items of a text, as a file of private keys or of addresses holds
-- them: every word that reads as one, on any line. A line starting with #
-- is a comment. A line with words but no item is an error, so that a
-- mistyped item alone on its line is not passed over. Another word on the
-- line of an item is a label, left alone.
--
-- The caller writes the error, from the number of the line and its text,
-- since it knows whether the text may be a secret. A text it shows comes
-- from a file, and must be made safe for a terminal ('visibleText').
wordsOfLines :: (Int -> Text -> String) -> (Text -> Maybe a) -> Text -> Either String [a]
wordsOfLines noItem readWord text = concat <$> zipWithM (wordsOfLine noItem readWord) [1 ..] (Text.lines text)

-- | The items of one line of such a text, which has this number: a line
-- typed on a terminal is read as a line of a file is
wordsOfLine :: (Int -> Text -> String) -> (Text -> Maybe a) -> Int -> Text -> Either String [a]
wordsOfLine noItem readWord number line
  | null (lineWords line) = Right []
  | null items = Left (noItem number line)
  | otherwise = Right items
  where
    items = mapMaybe readWord (lineWords line)

-- | The words of a line of such a text: none for an empty line or a
-- comment
lineWords :: Text -> [Text]
lineWords line
  | "#" `Text.isPrefixOf` Text.stripStart line = []
  | otherwise = Text.words line

{- Numbers -}

-- | The difference of two numbers, or Nothing when it would be negative
safeSubtract :: (Integral a) => a -> a -> Maybe a
safeSubtract a b
  | b > a = Nothing
  | otherwise = Just $ a - b

-- | A natural number in decimal digits, and nothing else
readNatural :: Text -> Maybe Natural
readNatural txt =
  case Read.decimal txt of
    Right (n, rest) | Text.null rest -> Just n
    _ -> Nothing

{- Random -}

-- | Shuffle a list, drawing from the 'StdGen' kept in a state monad: the
-- Fisher-Yates shuffle of the random library, for the transaction builders
randomShuffle :: (MonadState StdGen m) => [a] -> m [a]
randomShuffle xs = state (uniformShuffleList xs)

{- Address maps in JSON -}

-- Maps keyed by address are written with the address text of the network as
-- the key.

-- | The map with its addresses written as text
mapAddrText :: (HwNetwork n) => Map (Address n) v -> Map Text v
mapAddrText = Map.mapKeys addrToText

-- | The map with its keys read as addresses of the network. The parser
-- fails on a text that is not one.
mapTextAddr :: (HwNetwork n) => Map Text v -> Parser (Map (Address n) v)
mapTextAddr m = Map.fromList <$> mapM key (Map.assocs m)
  where
    key (t, v) = case textToAddr t of
      Just a -> return (a, v)
      Nothing -> fail $ "Invalid address " <> Text.unpack t

-- | The labels of transactions by their ids, as hw writes them in JSON: an
-- object of txid to label
txidLabelsJson :: Map TxHash Text -> JSON.Value
txidLabelsJson = JSON.toJSON . Map.mapKeys txHashToHex

-- | The labels of transactions by their ids, read back from
-- 'txidLabelsJson'
parseTxidLabels :: JSON.Value -> Parser (Map TxHash Text)
parseTxidLabels value = do
  byHex <- JSON.parseJSON value
  fmap Map.fromList . forM (Map.assocs byHex) $ \(hex, label) ->
    case hexToTxHash hex of
      Just tid -> return (tid, label :: Text)
      Nothing -> fail $ "Invalid txid " <> Text.unpack hex

{- Time zones -}

-- | The zone of the clock of the computer at a time. It is summer time
-- or not, as it was on that day. The sheets, the journal and the reports
-- take it as a function, so that they are made without asking the
-- computer.
type ZoneAt = UTCTime -> TimeZone

-- | The zones of the clock of this computer at the times given, which are
-- those a view, a sheet or a report shows. The computer is asked once for
-- each. Any other time reads as UTC.
localZonesAt :: [UTCTime] -> IO ZoneAt
localZonesAt times = do
  zones <- Map.fromList <$> mapM (\time -> (time,) <$> getTimeZone time) (nubOrd times)
  return (\time -> Map.findWithDefault utc time zones)

-- | How far the clock of a zone is from UTC, as UTC+01:00 or UTC-03:30.
-- The letters come first for the sake of the spreadsheet. It would read
-- +01:00 alone as a time of day, or as a formula.
offsetText :: TimeZone -> Text
offsetText zone = "UTC" <> Text.pack (formatTime defaultTimeLocale "%Ez" zone)

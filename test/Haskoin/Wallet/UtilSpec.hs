{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- | The helpers the wallet shares: what the other modules rely on them for,
-- stated once here
module Haskoin.Wallet.UtilSpec (spec) where

import Control.Monad.Except (runExceptT)
import Control.Monad.State (evalState, execState)
import qualified Data.ByteString.Lazy as BL
import Data.Bytewise.Json (Result (..), Value (Array, Bool, Null, Number, String), decodeStrict, fromJSON, object, parseEither, toJSON, (.=))
import Data.Int (Int64)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.String.Conversions (cs)
import qualified Data.Text as Text
import Data.Time (addUTCTime)
import Haskoin
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Keys (MnemonicPass (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.Size (paidRate)
import Haskoin.Wallet.Util
import Numeric.Natural (Natural)
import System.Random (mkStdGen)
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  jsonSpec
  jsonLineSpec
  jsonLayoutSpec
  jsonNumberSpec
  jsonStringSpec
  rowsSpec
  errorSpec
  visibleSpec
  typedTextSpec
  visibleLinesSpec
  quotedSpec
  addressSpec
  hiddenKeySpec
  addressFileSpec
  numberSpec
  shuffleSpec
  addressMapSpec
  jsonTimeSpec

-- | 'seenTime' is 14 Nov 2023 22:13:20 UTC
jsonTimeSpec :: Spec
jsonTimeSpec =
  describe "A time in a JSON answer" $ do
    it "is text in UTC, to the second" $
      jsonTime seenTime `shouldBe` String "2023-11-14T22:13:20Z"

    -- 0.9 second after seenTime
    it "leaves the fraction of a second out, and does not round up" $
      jsonTime (addUTCTime 0.9 seenTime) `shouldBe` String "2023-11-14T22:13:20Z"

    it "is read back as the same time" $
      fromJSON (jsonTime seenTime) `shouldBe` Success seenTime

jsonSpec :: Spec
jsonSpec =
  describe "A JSON document as hw writes it" $ do
    it "is indented by two spaces, nested objects further, and ends with a newline" $
      cs (encodeJsonPretty (object ["gap" .= (20 :: Int), "pending" .= object ["online" .= True]]))
        `shouldBe` ( [r|{
  "gap": 20,
  "pending": {
    "online": true
  }
}
|] ::
                       String
                   )

    -- DEL, the C1 character U+009B (ESC [ in 8 bits) and U+202E, which
    -- turns the text after it around, as the screen views write them out
    it "writes as a JSON escape each character that the screen views write out" $
      cs (encodeJsonPretty (String "a\DELb\x9b\&c\x202E\&d"))
        `shouldBe` ("\"a\\u007fb\\u009bc\\u202ed\"\n" :: String)

    -- U+E0001, a format character, is 0xE0001 - 0x10000 = 0xD0001 past the
    -- first plane: 0xD800 + (0xD0001 >> 10) = 0xDB40, and 0xDC00 + (0xD0001
    -- & 0x3FF) = 0xDC01
    it "writes a hidden character past U+FFFF as the two escapes of its surrogate pair" $
      cs (encodeJsonPretty (String "a\xE0001\&b"))
        `shouldBe` ("\"a\\udb40\\udc01b\"\n" :: String)

    it "keeps as they are the characters the screen views keep: accents, emoji and the zero-width joiner" $
      cs (encodeJsonPretty (String "caf\233 \x1F469\x200D\x1F4BB"))
        `shouldBe` ("\"caf\233 \x1F469\x200D\x1F4BB\"\n" :: String)

    it "reads back as the text it was made from, its hidden characters too" $
      decodeStrict (encodeJsonPretty (String "a\DELb\x202E\&c\xE0001\&d"))
        `shouldBe` Just (String "a\DELb\x202E\&c\xE0001\&d")

    -- U+202E turns the text after it around on a terminal
    it "writes a hidden character in the name of a field as a JSON escape too" $
      cs (encodeJsonPretty (object ["a\x202E\&b" .= Null]))
        `shouldBe` ("{\n  \"a\\u202eb\": null\n}\n" :: String)

    -- U+009B and the two characters after it are an order of a terminal:
    -- ESC [ 2 K erases the line
    it "writes a hidden character as a JSON escape in a text deep inside the document" $
      cs (encodeJsonPretty (object ["txs" .= [object ["label" .= String "rent\x9b\&2K"]]]))
        `shouldBe` ( [r|{
  "txs": [
    {
      "label": "rent\u009b2K"
    }
  ]
}
|] ::
                       String
                   )

    -- 2 bytes open the array, and each of the first items takes 5: two
    -- spaces, its digit, a comma and a line break. 2 + 5 + 5 = 12
    it "gives its first bytes before the items far below them are worked out" $
      BL.take 12 (encodeJsonPrettyLazy (Array (replicate 10000 (Number 1) <> [error "The last item was worked out"])))
        `shouldBe` "[\n  1,\n  1,\n"

-- | A JSON object written on one line
jsonLineSpec :: Spec
jsonLineSpec =
  describe "A JSON object on one line, as an event of sync --events is written" $ do
    it "has its fields in the order given, no space, and ends with a newline" $
      encodeJsonLine ["event" .= String "progress", "done" .= (3 :: Int), "total" .= (4 :: Int)]
        `shouldBe` "{\"event\":\"progress\",\"done\":3,\"total\":4}\n"

    it "keeps a list and an object inside it on the same line" $
      encodeJsonLine ["answers" .= [String "yes", String "no"], "about" .= object ["network" .= String "btc"], "none" .= ([] :: [Value])]
        `shouldBe` "{\"answers\":[\"yes\",\"no\"],\"about\":{\"network\":\"btc\"},\"none\":[]}\n"

    -- A line break inside a text would cut the event in two lines
    it "writes a line break of a text as its escape, so that the object stays one line" $
      encodeJsonLine ["text" .= String "one\ntwo"] `shouldBe` "{\"text\":\"one\\ntwo\"}\n"

    -- é is the two bytes C3 A9 in UTF-8
    it "writes a letter outside ASCII as its bytes in UTF-8" $
      encodeJsonLine ["text" .= String "caf\233"] `shouldBe` "{\"text\":\"caf\xC3\xA9\"}\n"

-- | Where the line breaks, the spaces and the keys of a document go
jsonLayoutSpec :: Spec
jsonLayoutSpec =
  describe "The layout of a JSON document" $ do
    it "gives each value of an array a line, in the order of the array, with null and the booleans as words" $
      cs (encodeJsonPretty [Null, Bool True, Bool False, Number 1, String "a"])
        `shouldBe` ("[\n  null,\n  true,\n  false,\n  1,\n  \"a\"\n]\n" :: String)

    it "opens an object of an array on a line of its own, and indents its keys below it" $
      cs (encodeJsonPretty [object ["index" .= (0 :: Int), "coins" .= [[1, 2], [3 :: Int]]], object ["index" .= (1 :: Int)]])
        `shouldBe` ( [r|[
  {
    "coins": [
      [
        1,
        2
      ],
      [
        3
      ]
    ],
    "index": 0
  },
  {
    "index": 1
  }
]
|] ::
                       String
                   )

    it "writes an empty object and an empty array on one line, alone" $ do
      cs (encodeJsonPretty (object [])) `shouldBe` ("{}\n" :: String)
      cs (encodeJsonPretty ([] :: [Value])) `shouldBe` ("[]\n" :: String)

    it "writes an empty object and an empty array on the line of their key, and on a line of an array" $
      cs (encodeJsonPretty (object ["tags" .= ([] :: [Value]), "labels" .= object [], "both" .= [object [], toJSON ([] :: [Value])]]))
        `shouldBe` ( [r|{
  "both": [
    {},
    []
  ],
  "labels": {},
  "tags": []
}
|] ::
                       String
                   )

    -- The codes of the characters: - is 2d, 1 is 31, B is 42, Z is 5a,
    -- _ is 5f, a is 61, b is 62, l is 6c
    it "sorts the keys of an object by the codes of their characters, a key before those it starts" $
      cs (encodeJsonPretty (object [key .= Null | key <- ["alpha", "ab", "a_b", "a1", "Zeta", "a-b", "B", "a"]]))
        `shouldBe` ( [r|{
  "B": null,
  "Zeta": null,
  "a": null,
  "a-b": null,
  "a1": null,
  "a_b": null,
  "ab": null,
  "alpha": null
}
|] ::
                       String
                   )

-- | The forms of the numbers. A script reads the same number from any
-- form, but one that compares texts sees a change of form.
jsonNumberSpec :: Spec
jsonNumberSpec =
  describe "A number of a JSON document" $ do
    let written number = cs (encodeJsonPretty (Number number)) :: String

    -- 2100000000000000 satoshis are 21 million bitcoins, and
    -- 9223372036854775807 is 2^63 - 1, the largest amount of a row
    it "is written with all its digits when it is whole" $ do
      written 0 `shouldBe` "0\n"
      written (-41000) `shouldBe` "-41000\n"
      written 2100000000000000 `shouldBe` "2100000000000000\n"
      written 9223372036854775807 `shouldBe` "9223372036854775807\n"
      written 1.5e10 `shouldBe` "15000000000\n"

    -- 18446744073709551615 is 2^64 - 1
    it "is written with an exponent when it is whole and above 10^19, which no amount of a chain is" $
      written 18446744073709551615 `shouldBe` "1.8446744073709551615e19\n"

    it "is written with a decimal point when it is a fraction from 0.1 to below 10 million" $ do
      written 0.1 `shouldBe` "0.1\n"
      written 12.5 `shouldBe` "12.5\n"
      written (-12.5) `shouldBe` "-12.5\n"
      written 3.14159265358979323846 `shouldBe` "3.14159265358979323846\n"
      written 1234567.25 `shouldBe` "1234567.25\n"

    it "is written with an exponent when it is a fraction below 0.1 or above 10 million" $ do
      written 0.01 `shouldBe` "1.0e-2\n"
      written 0.001 `shouldBe` "1.0e-3\n"
      written 0.0123 `shouldBe` "1.23e-2\n"
      written 12345678.5 `shouldBe` "1.23456785e7\n"

    -- 1920 / 223 = 8.609, 2260 / 226 = 10, 9 / 224 = 0.0401 and
    -- 1 / 224 = 0.0044, each cut as hw cuts a rate
    it "has the same forms when it is the fee rate a transaction pays" $ do
      cs (encodeJsonPretty (paidRate 1920 223)) `shouldBe` ("8.6\n" :: String)
      cs (encodeJsonPretty (paidRate 2260 226)) `shouldBe` ("10\n" :: String)
      cs (encodeJsonPretty (paidRate 9 224)) `shouldBe` ("4.0e-2\n" :: String)
      cs (encodeJsonPretty (paidRate 1 224)) `shouldBe` ("4.0e-3\n" :: String)

jsonStringSpec :: Spec
jsonStringSpec =
  describe "A text of a JSON document" $ do
    let written text = cs (encodeJsonPretty (String text)) :: String

    it "has a double quote and a backslash of its own escaped, and a slash as it is" $
      written "a\"b\\c/d" `shouldBe` "\"a\\\"b\\\\c/d\"\n"

    it "has a line feed, a carriage return and a tab written by their letters" $
      written "a\nb\rc\td" `shouldBe` "\"a\\nb\\rc\\td\"\n"

    -- U+0000, a backspace, a form feed, an escape and U+001F
    it "has every other character below U+0020 written by its code in four digits" $
      written "\x00\x08\x0c\x1b\x1f" `shouldBe` "\"\\u0000\\u0008\\u000c\\u001b\\u001f\"\n"

    it "has <, > and & as they are" $
      written "<a> & b" `shouldBe` "\"<a> & b\"\n"

    it "has the same escapes when it is a key" $
      cs (encodeJsonPretty (object ["a\"<\n" .= Null])) `shouldBe` ("{\n  \"a\\\"<\\n\": null\n}\n" :: String)

    it "has a hidden character, a double quote and a backslash next to each other written each by its own escape" $
      written "a\"\x202E\\b" `shouldBe` "\"a\\\"\\u202e\\\\b\"\n"

errorSpec :: Spec
errorSpec =
  describe "The result of an IO action that may fail" $ do
    it "is the value when the action succeeded" $
      runExceptT (liftEitherIO (return (Right 'a'))) `shouldReturn` Right 'a'

    it "is the error of the monad when the action failed" $
      runExceptT (liftEitherIO (return (Left "The file is not JSON")))
        `shouldReturn` (Left "The file is not JSON" :: Either Failure Char)

visibleSpec :: Spec
visibleSpec =
  describe "A text from outside the wallet, made safe to show on a terminal" $ do
    it "writes an escape as \\x1b, so that it cannot move the cursor" $
      visibleText "x\ESC[1Ay" `shouldBe` "x\\x1b[1Ay"
    it "writes a line break, a carriage return and a tab by their letters" $
      visibleText "a\nb\rc\td" `shouldBe` "a\\nb\\rc\\td"
    -- 0x9b is the one-byte form of ESC [ that some terminals obey
    it "writes delete and the control characters above 127 by their code points" $
      visibleText "a\DELb\x9b\&2J" `shouldBe` "a\\x7fb\\x9b2J"
    it "writes a right-to-left override as \\u202e, so that it cannot turn the text around" $
      visibleText "abc\x202E\&def" `shouldBe` "abc\\u202edef"
    it "writes the line separator as \\u2028" $
      visibleText "a\x2028\&b" `shouldBe` "a\\u2028b"
    it "writes a format character above the basic plane with eight digits" $
      visibleText "a\xE0001\&b" `shouldBe` "a\\U000e0001b"
    it "leaves letters of any script, emoji and the joiners between them as they are" $
      visibleText "Caf\xE9 \x6771\x4EAC \x1F468\x200D\x1F469 \x0645\x200C\x06CC" `shouldBe` "Caf\xE9 \x6771\x4EAC \x1F468\x200D\x1F469 \x0645\x200C\x06CC"

visibleLinesSpec :: Spec
visibleLinesSpec =
  describe "A text of several lines, made safe to show on a terminal" $ do
    -- ESC [ 2 J clears the screen. The word may be one the user typed, or
    -- a description of a file.
    it "has an escape written out, so that a word it holds gives the terminal no order" $
      visibleLines "Its description is \"Fam\ESC[2Jily\"." `shouldBe` "Its description is \"Fam\\x1b[2Jily\"."

    -- A carriage return alone sends the cursor back to the start of the line
    it "has a carriage return and a tab written out" $
      visibleLines "one\rtwo\tthree" `shouldBe` "one\\rtwo\\tthree"

    it "keeps its line breaks, and its empty lines" $
      visibleLines "It is signed.\n\nDelete it? [y/N] " `shouldBe` "It is signed.\n\nDelete it? [y/N] "

    it "has the escapes of each line written out, between the line breaks it keeps" $
      visibleLines "red \ESC[31mtext\nhidden\ESC[2K" `shouldBe` "red \\x1b[31mtext\nhidden\\x1b[2K"

quotedSpec :: Spec
quotedSpec =
  describe "A label or a description between the quotes hw adds" $ do
    it "is between double quotes" $
      quotedText "Rent of May" `shouldBe` "\"Rent of May\""

    it "has a double quote of its own written \\\", so that the quote that ends it is the last one" $
      quotedText "He said \"hi\"" `shouldBe` "\"He said \\\"hi\\\"\""

    -- Without the mark, the label would read as x followed by the tag kyc
    it "cannot pass for a label followed by a tag" $
      quotedText "x\" [kyc]" `shouldBe` "\"x\\\" [kyc]\""

    it "has a backslash of its own written twice" $
      quotedText "C:\\wallets" `shouldBe` "\"C:\\\\wallets\""

    -- The first holds a backslash and the letter n, the second a line break
    it "tells a backslash and a letter that were typed from a line break" $ do
      quotedText "two\\nlines" `shouldBe` "\"two\\\\nlines\""
      quotedText "two\nlines" `shouldBe` "\"two\\nlines\""

    it "has an escape written out, as any text from outside" $
      quotedText "x\ESC[1Ay" `shouldBe` "\"x\\x1b[1Ay\""

    it "is two quotes when it is empty" $
      quotedText "" `shouldBe` "\"\""

typedTextSpec :: Spec
typedTextSpec =
  describe "A label or a description typed on the command line" $ do
    it "is taken as text of several words, with its quotes and its punctuation" $
      checkTypedText "label" "Rent of \"the flat\", May" `shouldBe` Right ()

    it "is taken empty, which removes the one held" $
      checkTypedText "label" "" `shouldBe` Right ()

    it "is taken in any script, with emoji and the joiners between them" $
      checkTypedText "label" "Caf\xE9 \x6771\x4EAC \x1F468\x200D\x1F469 \x0645\x200C\x06CC" `shouldBe` Right ()

    it "is refused with a line break, which the refusal names as the views write it" $
      checkTypedText "label" "two\nlines" `shouldBe` Left "The label must not contain a line break or a control character: it holds \\n"

    it "is refused with a tab" $
      checkTypedText "label" "two\tcolumns" `shouldBe` Left "The label must not contain a line break or a control character: it holds \\t"

    it "is refused with an escape, which a terminal would obey" $
      checkTypedText "label" "x\ESC[1Ay" `shouldBe` Left "The label must not contain a line break or a control character: it holds \\x1b"

    -- U+202E turns the text after it around, and U+200B has no width
    it "is refused with a character that shows nothing, such as a right-to-left override or a space of no width" $ do
      checkTypedText "label" "abc\x202E\&def" `shouldBe` Left "The label must not contain a line break or a control character: it holds \\u202e"
      checkTypedText "label" "rent\x200B" `shouldBe` Left "The label must not contain a line break or a control character: it holds \\u200b"

    it "names the first such character alone when it has several" $
      checkTypedText "label" "a\tb\nc" `shouldBe` Left "The label must not contain a line break or a control character: it holds \\t"

    it "is refused with a space at either end" $ do
      checkTypedText "label" " rent" `shouldBe` Left "The label must not start or end with a space"
      checkTypedText "label" "rent " `shouldBe` Left "The label must not start or end with a space"

    it "is refused when it is made of spaces alone" $
      checkTypedText "label" "   " `shouldBe` Left "The label must not start or end with a space"

    it "is named in the refusal as what it is, a description for one" $ do
      checkTypedText "description" "savings\nspending" `shouldBe` Left "The description must not contain a line break or a control character: it holds \\n"
      checkTypedText "description" "savings " `shouldBe` Left "The description must not start or end with a space"

addressSpec :: Spec
addressSpec =
  describe "An address as text" $ do
    it "is written on its network and read back" $ do
      addrToText (externalAddr 0) `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"
      textToAddrE btc "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj" `shouldBe` Right (externalAddr 0)

    it "is not read from a text that is no address, which is named" $
      textToAddrE btc "nonsense" `shouldBe` Left "The address nonsense is not valid on btc"

    it "is not read from the form of another network" $
      textToAddrE btc bchExternalAddrText `shouldBe` Left ("The address " <> cs bchExternalAddrText <> " is not valid on btc")

    -- The key of the Bitcoin wiki's "Wallet import format" page, for a
    -- compressed public key and for an uncompressed one
    it "is not read from a private key in WIF, which the error does not print" $ do
      textToAddrE btc "KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617" `shouldBe` Left "This is a private key, not an address"
      textToAddrE btc "5HueCGU8rMjxEXxiPuD5BDku4MkFqeZyd4dZ1jvhTVqvbTLvyTJ" `shouldBe` Left "This is a private key, not an address"

    -- The same key in the WIF of the test networks: it is whole
    it "does not print a private key of another network" $ do
      textToAddrE btc "cMzLdeGd5vEqxB8B6VFQoRopQ3sLAAvEzDAoQgvX54xwofSWj1fx" `shouldBe` Left "This is a private key, not an address"
      textToAddrE btc "91gGn1HgSap6CbU12F6z3pJri26xzp7Ay1VW6NHCoEayNXwRpu2" `shouldBe` Left "This is a private key, not an address"

    -- The last character of the key is wrong: one try per character of
    -- that place gives the key back
    it "does not print a private key with a typo" $
      textToAddrE btc "KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98618" `shouldBe` Left "This is a private key, not an address"

    -- The minikey of the Bitcoin wiki's "Mini private key format" page
    it "does not print a minikey" $
      textToAddrE btc "S6c56bnXQiBjk9mqSYE7ykVQ7NzrRy" `shouldBe` Left "This is a private key, not an address"

    -- The id of the first transaction of the chain: 64 hexadecimal digits,
    -- as a private key in hexadecimal is
    it "names a transaction id given in its place" $
      textToAddrE btc "4a5e1e4baab89f3a32518a88c31bc87f618f76673e2cc77ab2127b7afdeda33b"
        `shouldBe` Left "The address 4a5e1e4baab89f3a32518a88c31bc87f618f76673e2cc77ab2127b7afdeda33b is not valid on btc"

    it "has a form on both Bitcoin and Bitcoin Cash when it pays a public key hash" $ do
      -- The same hash, written the way of each network
      addrToText (keyHashOn bchExternalAddr :: Address 'Btc) `shouldBe` "1EsbiWQZvECGZzzRFgH38ZsQTyx5TRAZXQ"
      addrToText (keyHashOn (externalAddr 0) :: Address 'Bch) `shouldBe` "bitcoincash:qryq64fz8ch3qcfk8twj57crv0pgt0ef353f374c3t"

    it "is written in a message as its text" $
      addrToString segwitAddr `shouldBe` "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"

-- An error may quote what the user typed, on the screen, in --json and in
-- the log of a script. The key is the one of the Bitcoin wiki's "Wallet
-- import format" page.
hiddenKeySpec :: Spec
hiddenKeySpec =
  describe "The text of an error" $ do
    it "has a private key replaced by a mention of it, and the rest kept" $
      hidingSecrets "The wallet has no address KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617"
        `shouldBe` "The wallet has no address (a private key, not shown)"

    it "has a private key replaced when a colon, quotes or a full stop touch it" $ do
      hidingSecrets "The coin KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617:0 is not valid"
        `shouldBe` "The coin (a private key, not shown):0 is not valid"
      hidingSecrets "\"KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617\" is too long"
        `shouldBe` "\"(a private key, not shown)\" is too long"
      hidingSecrets "No address KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617. Give another."
        `shouldBe` "No address (a private key, not shown). Give another."

    -- The same key for an uncompressed public key, in the WIF of the test
    -- networks, and the minikey of the wiki's "Mini private key format" page
    it "has every private key replaced, in each form" $
      hidingSecrets "5HueCGU8rMjxEXxiPuD5BDku4MkFqeZyd4dZ1jvhTVqvbTLvyTJ cMzLdeGd5vEqxB8B6VFQoRopQ3sLAAvEzDAoQgvX54xwofSWj1fx 91gGn1HgSap6CbU12F6z3pJri26xzp7Ay1VW6NHCoEayNXwRpu2 S6c56bnXQiBjk9mqSYE7ykVQ7NzrRy"
        `shouldBe` "(a private key, not shown) (a private key, not shown) (a private key, not shown) (a private key, not shown)"

    -- A legacy address, a SegWit one, a Bitcoin Cash one, the id of the
    -- first transaction of the chain, and the master public key of the
    -- first test vector of BIP32
    it "keeps what is no private key: an address, a transaction id, an extended public key" $ do
      hidingSecrets "The address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is not valid on bch"
        `shouldBe` "The address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is not valid on bch"
      hidingSecrets "The address bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4 is not valid on bch"
        `shouldBe` "The address bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4 is not valid on bch"
      hidingSecrets "The address bitcoincash:qryq64fz8ch3qcfk8twj57crv0pgt0ef353f374c3t is not valid on btc"
        `shouldBe` "The address bitcoincash:qryq64fz8ch3qcfk8twj57crv0pgt0ef353f374c3t is not valid on btc"
      hidingSecrets "No transaction 4a5e1e4baab89f3a32518a88c31bc87f618f76673e2cc77ab2127b7afdeda33b"
        `shouldBe` "No transaction 4a5e1e4baab89f3a32518a88c31bc87f618f76673e2cc77ab2127b7afdeda33b"
      hidingSecrets "xpub661MyMwAqRbcFtXgS5sYJABqqG9YLmC4Q1Rdap9gSE8NqtwybGhePY2gZ29ESFjqJoCu1Rupje8YtGqsefD265TMg7usUDFdp6W1EGMcet8"
        `shouldBe` "xpub661MyMwAqRbcFtXgS5sYJABqqG9YLmC4Q1Rdap9gSE8NqtwybGhePY2gZ29ESFjqJoCu1Rupje8YtGqsefD265TMg7usUDFdp6W1EGMcet8"

    -- A key in WIF has 51 characters when it starts with 5 or 9, and 52
    -- when it starts with K, L or c. One character lost or added leaves the
    -- key found again in moments, against its checksum.
    it "has a private key replaced with a character lost or added" $ do
      hidingSecrets "No address KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP9861"
        `shouldBe` "No address (a private key, not shown)"
      hidingSecrets "No address KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617x"
        `shouldBe` "No address (a private key, not shown)"
      hidingSecrets "No address 5HueCGU8rMjxEXxiPuD5BDku4MkFqeZyd4dZ1jvhTVqvbTLvyT"
        `shouldBe` "No address (a private key, not shown)"

    -- The master key of the test wallet as BIP32 writes it (xprv), as a
    -- tool set to a test network writes it (tprv), and the master key of
    -- the test vector of BIP84, in the form of SLIP-132 (zprv)
    it "has an extended private key replaced, in each form" $ do
      hidingSecrets ("The address " <> testMasterXPrv <> " is not valid on btc")
        `shouldBe` "The address (a private key, not shown) is not valid on btc"
      hidingSecrets ("The address " <> testMasterTPrv <> " is not valid on btc")
        `shouldBe` "The address (a private key, not shown) is not valid on btc"
      hidingSecrets "The address zprvAWgYBBk7JR8Gjrh4UJQ2uJdG1r3WNRRfURiABBE3RvMXYSrRJL62XuezvGdPvG6GFBZduosCc1YP5wixPox7zhZLfiUm8aunE96BBa4Kei5 is not valid on btc"
        `shouldBe` "The address (a private key, not shown) is not valid on btc"

    -- A key has 111 characters
    it "has an extended private key replaced with a character mistyped, lost or added" $ do
      hidingSecrets ("No address " <> testMasterXPrvTypo) `shouldBe` "No address (a private key, not shown)"
      hidingSecrets ("No address " <> Text.init testMasterXPrv) `shouldBe` "No address (a private key, not shown)"
      hidingSecrets ("No address " <> testMasterXPrv <> "x") `shouldBe` "No address (a private key, not shown)"

    -- The smallest mnemonic of BIP39 has 12 words, and a share of SLIP-39
    -- has 20 or 33
    it "has a mnemonic replaced, and the rest kept" $
      hidingSecrets ("\"" <> mnemonicWords testMnemonic <> "\" is one argument too many: hw recover takes no argument")
        `shouldBe` "\"(a mnemonic, not shown)\" is one argument too many: hw recover takes no argument"

    it "has a share of a backup replaced" $
      hidingSecrets ("No address on line 1: " <> Text.concat (take 1 testShares))
        `shouldBe` "No address on line 1: (a mnemonic, not shown)"

    it "has a mnemonic in capitals replaced" $
      hidingSecrets ("\"" <> Text.toUpper (mnemonicWords testMnemonic) <> "\" is one argument too many")
        `shouldBe` "\"(a mnemonic, not shown)\" is one argument too many"

    -- 11 words of the list are fewer than any mnemonic has
    it "keeps fewer words of the lists than a mnemonic has" $
      hidingSecrets "\"snow senior nerve virus fabric now fringe clip marble interest analyst\" is not a command of hw"
        `shouldBe` "\"snow senior nerve virus fabric now fringe clip marble interest analyst\" is not a command of hw"

    -- A line of a file, as the error writes it ('visibleText'): a byte
    -- order mark as \ufeff, and a tab as \t. The letters of the escape
    -- are not a part of the key.
    it "has a private key replaced after a character that hw writes as an escape" $ do
      hidingSecrets "No address on line 1: \\ufeffKwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617"
        `shouldBe` "No address on line 1: \\ufeff(a private key, not shown)"
      hidingSecrets ("No address on line 1: master\\t" <> testMasterXPrv)
        `shouldBe` "No address on line 1: master\\t(a private key, not shown)"

    it "has a mnemonic replaced when the escapes of tabs split its words" $
      hidingSecrets "No address on line 1: snow\\tsenior\\tnerve\\tvirus\\tfabric\\tnow\\tfringe\\tclip\\tmarble\\tinterest\\tanalyst\\tcan"
        `shouldBe` "No address on line 1: (a mnemonic, not shown)"

    -- As newportfolio shows a new mnemonic, four words on a line
    it "has a mnemonic replaced when each word follows its number" $
      hidingSecrets "\"   1. snow       2. senior     3. nerve      4. virus\n   5. fabric     6. now        7. fringe     8. clip\n   9. marble    10. interest  11. analyst   12. can\" is one argument too many"
        `shouldBe` "\"   1. (a mnemonic, not shown)\" is one argument too many"

    it "has a mnemonic replaced when each word follows its number and a parenthesis or a colon" $
      hidingSecrets "1) snow 2) senior 3) nerve 4) virus 5) fabric 6) now 7: fringe 8: clip 9: marble 10: interest 11: analyst 12: can"
        `shouldBe` "1) (a mnemonic, not shown)"

    it "has a mnemonic replaced when commas split its words" $
      hidingSecrets "\"snow, senior, nerve, virus, fabric, now, fringe, clip, marble, interest, analyst, can\" is not a command of hw"
        `shouldBe` "\"(a mnemonic, not shown)\" is not a command of hw"

    -- A number of three digits is no number of a word of a mnemonic
    it "keeps words of the lists apart by numbers of three digits" $
      hidingSecrets "snow 100. senior 101. nerve 102. virus 103. fabric 104. now 105. fringe 106. clip 107. marble 108. interest 109. analyst 110. can"
        `shouldBe` "snow 100. senior 101. nerve 102. virus 103. fabric 104. now 105. fringe 106. clip 107. marble 108. interest 109. analyst 110. can"

    -- The first test vector of BIP 38, which writes a key encrypted with a
    -- passphrase in 58 characters that start with 6P
    it "has a private key encrypted by BIP 38 replaced" $
      hidingSecrets "6PRVWUbkzzsbcVac2qwfssoUJAN1Xhrg6bNk8J7Nzm5H7kxEbn2Nh2ZoGg is not a path, an address, a transaction or a coin"
        `shouldBe` "(a private key, not shown) is not a path, an address, a transaction or a coin"

-- The file format of --address-file, which is the one of --key-file
addressFileSpec :: Spec
addressFileSpec =
  describe "The addresses of a file" $ do
    it "are every address of every line, with comments and labels around them" $
      parseAddresses @'Btc addressFile `shouldBe` Right [externalAddr 0, otherAddr 0, externalAddr 1, otherAddr 1]

    it "are none in an empty file" $
      parseAddresses @'Btc "" `shouldBe` Right []

    -- Some editors of Windows write U+FEFF at the start of a file
    it "are read in a file that starts with a byte order mark" $
      parseAddresses @'Btc "\xFEFF\&1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n" `shouldBe` Right [externalAddr 0]

    -- The last letter of the address is wrong
    it "are refused with a line that has words but no address, which is named" $
      parseAddresses @'Btc "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n\n1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLk old wallet\n"
        `shouldBe` Left "No address on line 3: 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLk old wallet"

    it "are refused with an address written for another network" $
      parseAddresses @'Btc bchExternalAddrText `shouldBe` Left ("No address on line 1: " <> cs bchExternalAddrText)

    -- The key of the Bitcoin wiki's "Wallet import format" page
    it "are refused with a private key on a line, which is named by its number alone" $
      parseAddresses @'Btc "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\nKwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617 old wallet\n"
        `shouldBe` Left "Line 2 holds a private key, not an address. Give the keys with --key-file, or the address of the key in the --address-file"

    -- U+200B, a space of no width, is no white space: the error would show
    -- the line, the key in it
    it "are refused with a private key after a character hw writes as an escape, which is named by its number alone" $
      parseAddresses @'Btc "\x200B\&KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617\n"
        `shouldBe` Left "Line 1 holds a private key, not an address. Give the keys with --key-file, or the address of the key in the --address-file"
  where
    addressFile =
      "# The addresses of the old wallet\n"
        <> "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj first address\n"
        <> "\n"
        <> "  # indented comment\n"
        <> "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\n"
        <> "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ two on a line\n"

rowsSpec :: Spec
rowsSpec =
  describe "A count of rows, as the database takes it" $ do
    it "is the count typed" $
      rowLimit 5 `shouldBe` (5 :: Int64)

    -- Larger, it wrapped around: a count of 2^64 + 1 gave a single row
    it "stops at the largest number of 64 bits, past every row, rather than wrapping around" $
      rowLimit (2 ^ (64 :: Int) + 1) `shouldBe` (9223372036854775807 :: Int64)

numberSpec :: Spec
numberSpec =
  describe "A safe subtraction" $ do
    it "is the difference when it is not negative" $ do
      safeSubtract (5 :: Natural) 3 `shouldBe` Just 2
      safeSubtract (5 :: Natural) 5 `shouldBe` Just 0

    it "is nothing when the difference would be negative, where a natural number would throw" $
      safeSubtract (3 :: Natural) 5 `shouldBe` Nothing

shuffleSpec :: Spec
shuffleSpec =
  describe "The shuffle" $ do
    it "keeps every element once, in another order" $ do
      sort (shuffled 1) `shouldBe` [1 .. 10]
      shuffled 1 `shouldNotBe` [1 .. 10]

    it "gives the same order for the same seed" $
      shuffled 1 `shouldBe` shuffled 1

    it "draws from the generator, so that the next draw differs" $
      show (execState (randomShuffle [1 .. 10 :: Int]) (mkStdGen 1)) `shouldNotBe` show (mkStdGen 1)
  where
    shuffled seed = evalState (randomShuffle [1 .. 10 :: Int]) (mkStdGen seed)

addressMapSpec :: Spec
addressMapSpec =
  describe "A map keyed by address, in JSON" $ do
    it "is written with the text of each address as the key, and read back" $ do
      let paid = Map.fromList [(externalAddr 0, 50000 :: Int), (otherAddr 0, 40000)]
          written = Map.fromList [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", 50000), ("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", 40000)]
      mapAddrText paid `shouldBe` written
      parseEither mapTextAddr written `shouldBe` Right paid

    it "is not read when a key is no address of the network" $
      parseEither mapTextAddr (Map.fromList [("nonsense", 1 :: Int)])
        `shouldBe` (Left "Error in $: Invalid address nonsense" :: Either String (Map.Map (Address 'Btc) Int))

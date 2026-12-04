{-# LANGUAGE OverloadedStrings #-}

-- | The parts that fit a line to the screen: where a line of pieces, a
-- list or a line of words breaks on a screen of a given width, and that
-- it does not break in a file. The views built from these parts are in
-- the spec of the pretty printer.
module Haskoin.Wallet.Cli.LayoutSpec (spec) where

import Haskoin.Wallet.Cli.Layout
import Haskoin.Wallet.TestUtils
import Prettyprinter (indent)
import Test.Hspec

spec :: Spec
spec = do
  describe "Pieces side by side" $ do
    it "are two spaces apart on a screen wide enough for them" $
      linesOnScreen 40 (columns ["alpha", "beta", "gamma"]) `shouldBe` ["alpha  beta  gamma"]

    -- "alpha  beta" takes 11 columns, and "  gamma" would make 18
    it "start the next line, two columns in, with the piece that does not fit" $
      linesOnScreen 14 (columns ["alpha", "beta", "gamma"]) `shouldBe` ["alpha  beta", "  gamma"]

    -- 94 columns, wider than the 80 a sentence gets in a file
    it "stay on one line in a file, however wide the line is" $
      linesInFile (columns ["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", "cccccccccccccccccccccccccccccc"])
        `shouldBe` ["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa  bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb  cccccccccccccccccccccccccccccc"]

    it "are one space apart as words that name one thing, and break the same way" $
      (linesOnScreen 40 (spaced ["to", "alpha", "beta"]), linesOnScreen 9 (spaced ["to", "alpha", "beta"]))
        `shouldBe` (["to alpha beta"], ["to alpha", "  beta"])

    it "run past the edge of the screen when one piece is wider than the screen" $
      linesOnScreen 10 (columns ["id", "0123456789abcdef", "end"]) `shouldBe` ["id", "  0123456789abcdef", "  end"]

  describe "Pieces in columns" $ do
    -- "btc" on the left of 6 columns, "1.5" on the right of 8
    it "are padded to their columns on a screen wide enough" $
      linesOnScreen 40 (cellsLine [leftCell 6 "btc" "btc", rightCell 8 "1.5" "1.5", plainCell "end"])
        `shouldBe` ["btc          1.5  end"]

    it "lose their padding where the line breaks: no spaces end a line or start the next piece" $
      linesOnScreen 12 (cellsLine [leftCell 6 "btc" "btc", rightCell 8 "1.5" "1.5", plainCell "end"])
        `shouldBe` ["btc", "  1.5  end"]

  describe "The items of a list" $ do
    it "keep their comma at the end of a line, and go on under the first item" $
      linesOnScreen 20 ("list: " <> commaList ["first item", "second item", "third"])
        `shouldBe` ["list: first item,", "      second item,", "      third"]

    -- Under the first item, "spendable 0.5 btc," would end at column 24
    it "go on two columns in from the start of the line when the widest has no room under the first" $
      linesOnScreen 20 ("name: " <> commaList ["total 0.5 btc", "spendable 0.5 btc"])
        `shouldBe` ["name: total 0.5 btc,", "  spendable 0.5 btc"]

    it "are on one line in a file" $
      linesInFile ("list: " <> commaList ["first item", "second item", "third"])
        `shouldBe` ["list: first item, second item, third"]

  describe "A line of words" $ do
    it "goes on under its first word on a screen too narrow for it" $
      linesOnScreen 12 ("=> " <> flow (wordsOf "one two three four")) `shouldBe` ["=> one two", "   three", "   four"]

    -- 111 columns
    it "is one line in a file, however long" $
      linesInFile (prose "The database holds one wallet and two portfolios, and the copy of it in the backups replaces all of it at once.")
        `shouldBe` ["The database holds one wallet and two portfolios, and the copy of it in the backups replaces all of it at once."]

    it "keeps a mark against the last word, so that no line starts with it" $
      linesOnScreen 8 (flow (endingWith ":" (wordsOf "one two three"))) `shouldBe` ["one two", "three:"]

  describe "A sentence" $ do
    let said = sentence (wordsOf "The database holds one wallet and two portfolios, and the copy of it in the backups replaces all of it at once.")
        atEighty =
          [ "The database holds one wallet and two portfolios, and the copy of it in the",
            "backups replaces all of it at once."
          ]

    it "wraps at 80 columns in a file" $
      linesInFile said `shouldBe` atEighty

    it "wraps at 80 columns on a wider screen too" $
      linesOnScreen 120 said `shouldBe` atEighty

    it "wraps at the width of a narrower screen" $
      linesOnScreen 40 said
        `shouldBe` [ "The database holds one wallet and two",
                     "portfolios, and the copy of it in the",
                     "backups replaces all of it at once."
                   ]

    -- With 4 columns of indent, a line holds 76 columns of words
    it "counts its indent in the 80 columns of a wider screen" $
      linesOnScreen 120 (indent 4 said)
        `shouldBe` [ "    The database holds one wallet and two portfolios, and the copy of it in the",
                     "    backups replaces all of it at once."
                   ]

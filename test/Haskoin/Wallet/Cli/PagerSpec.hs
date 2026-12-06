{-# LANGUAGE OverloadedStrings #-}

module Haskoin.Wallet.Cli.PagerSpec (spec) where

import Haskoin.Wallet.Cli.Pager (Shown (..), lessOptions, pagerNamed, readLessVersion, tableShown)
import Test.Hspec

spec :: Spec
spec = do
  describe "The pager of a listing" $ do
    it "is less when nothing names one" $
      pagerNamed Nothing Nothing `shouldBe` Just "less"

    it "is the one HW_PAGER names, before the one PAGER names" $
      pagerNamed (Just "most") (Just "more") `shouldBe` Just "most"

    it "is the one PAGER names when HW_PAGER is not set" $
      pagerNamed Nothing (Just "more") `shouldBe` Just "more"

    it "is none when the first name set is empty, blank or cat" $ do
      pagerNamed (Just "") (Just "more") `shouldBe` Nothing
      pagerNamed (Just "  ") (Just "more") `shouldBe` Nothing
      pagerNamed Nothing (Just "cat") `shouldBe` Nothing

    it "gives less -F, -R and -X, and -S so that a line is cut at the edge of the screen rather than wrapped, for a listing of lines" $
      lessOptions Lines (Just 668) `shouldBe` "FRXS"

    -- The terminal then wraps a descriptor itself, and copies it whole
    it "gives less no -S for lines that wrap, those that end with a descriptor to copy" $
      lessOptions WrappedLines (Just 668) `shouldBe` "FRX"

    -- With --header, less never quits by itself: a short table gets none
    it "keeps the two lines of the header of a table taller than the screen on the screen with less 608, which added --header" $
      lessOptions (TallTable 2) (Just 608) `shouldBe` "FRXS --header=2"

    -- The title of the section, then the two lines of the header: 1 + 2 = 3
    it "keeps the title of the section of a tall table on the screen with its header" $
      lessOptions (TallTable 3) (Just 608) `shouldBe` "FRXS --header=3"

    it "gives a tall table no --header with a less older than 608" $
      lessOptions (TallTable 3) (Just 607) `shouldBe` "FRXS"

    it "gives a tall table no --header when the version of less is unknown" $
      lessOptions (TallTable 3) Nothing `shouldBe` "FRXS"

  -- less keeps the last row of the screen for its prompt: 23 rows of a
  -- screen of 24 show the table
  describe "How tall a table is for less" $ do
    it "is short when it fits on the rows of the screen above the prompt" $
      tableShown (Just 24) 23 3 `shouldBe` Lines

    it "is tall when it takes as many lines as the screen has rows, and keeps the first lines it is told on the screen" $
      tableShown (Just 24) 24 3 `shouldBe` TallTable 3

    it "is short on a screen of unknown height, so that a short table still closes by itself" $
      tableShown Nothing 500 3 `shouldBe` Lines

  describe "The version of less" $ do
    it "is the number after less on the first line of less --version" $
      readLessVersion "less 668 (GNU regular expressions)\nCopyright (C) 1984-2024  Mark Nudelman\n" `shouldBe` Just 668

    it "is none for what another pager prints" $
      readLessVersion "more from util-linux 2.40.2\n" `shouldBe` Nothing

{-# LANGUAGE OverloadedStrings #-}

-- | The marks that a terminal puts around a paste, taken off the lines
-- that hw reads. What hw does on a terminal with them is played out at a
-- keyboard in "Haskoin.Wallet.Workflow.CommandLineSpec" and
-- "Haskoin.Wallet.Workflow.SweepSpec".
module Haskoin.Wallet.Cli.HiddenInputSpec (spec) where

import Haskoin.Wallet.Cli.HiddenInput
import Test.Hspec

spec :: Spec
spec = do
  describe "The marks of a pasted text" $ do
    it "are an Escape and five characters: 200 before the paste, 201 after it" $
      (pasteStart, pasteEnd) `shouldBe` ("\ESC[200~", "\ESC[201~")

  describe "A line read from a terminal that marks its pastes" $ do
    it "is the line itself when nothing was pasted" $
      withoutPasteMarks False "correct horse" `shouldBe` ("correct horse", False)

    -- The words pasted, then the Enter key
    it "loses the two marks of a paste that is whole on the line, and no paste is open after it" $
      withoutPasteMarks False "\ESC[200~snow senior nerve\ESC[201~" `shouldBe` ("snow senior nerve", False)

    -- The first line of a list
    it "loses the mark of a paste that starts on it, and the paste is open after it" $
      withoutPasteMarks False "\ESC[200~KwDiBf89" `shouldBe` ("KwDiBf89", True)

    it "is the line itself in the middle of a paste, which stays open" $
      withoutPasteMarks True "KwDiBf89" `shouldBe` ("KwDiBf89", True)

    -- The paste ended with a whole line: its end waits for the next key
    it "loses the mark of a paste that ends at its start, before what is typed next" $
      withoutPasteMarks True "\ESC[201~correct horse" `shouldBe` ("correct horse", False)

    it "is empty when it holds the end of a paste alone, as after Enter" $
      withoutPasteMarks True "\ESC[201~" `shouldBe` ("", False)

    it "keeps what was typed around a paste" $
      withoutPasteMarks False "snow \ESC[200~senior\ESC[201~ nerve" `shouldBe` ("snow senior nerve", False)

    it "leaves a paste open when a second one starts after the first" $
      withoutPasteMarks False "\ESC[200~snow\ESC[201~ \ESC[200~senior" `shouldBe` ("snow senior", True)

    -- A function key sends an Escape and other characters
    it "keeps an Escape that starts no mark" $
      withoutPasteMarks False "a\ESC[20~b\ESC[2" `shouldBe` ("a\ESC[20~b\ESC[2", False)

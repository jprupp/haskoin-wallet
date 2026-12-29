{-# LANGUAGE OverloadedStrings #-}

module Haskoin.Wallet.MainSpec where

import qualified Data.Text as Text
import Haskoin.Wallet.HwTestUtils (Run (..), hwWithBytes, unwrapped, withNewHome)
import System.Exit (ExitCode (..))
import Test.Hspec

-- The message of signmsg is a command line argument. GHC decodes the
-- arguments with the encoding of the locale, and the hw of these tests has no
-- locale, as in a cron job: without setUtf8Encoding, each character that is
-- not ASCII would be lost. hw repeats a word that is no command of its own,
-- which shows how it read the word.
spec :: Spec
spec =
  describe "Command line arguments" $ do
    it "are decoded as UTF-8 in a process without a UTF-8 locale" $
      withNewHome $ \home -> do
        -- "café" in UTF-8
        run <- hwWithBytes home "caf\\xc3\\xa9"
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "\"café\" is not a command of hw"
    it "are rejected when they are not valid UTF-8" $
      withNewHome $ \home -> do
        -- "café" in Latin-1: the byte 0xE9 is not valid UTF-8
        run <- hwWithBytes home "caf\\xe9"
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The command line arguments are not valid UTF-8."

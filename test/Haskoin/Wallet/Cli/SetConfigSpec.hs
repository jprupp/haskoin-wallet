{-# LANGUAGE OverloadedStrings #-}

-- | The answers to the questions of setconfig without an option, once
-- they are given: the options of setconfig they stand for, one for each
-- answer the configuration file does not hold yet.
-- "Haskoin.Wallet.Workflow.SetConfigSpec" asks the questions themselves,
-- with lines typed and keys pressed.
module Haskoin.Wallet.Cli.SetConfigSpec (spec) where

import Data.Default (def)
import Data.Text (Text)
import Haskoin (bch, btc, btcRegTest, btcTest4)
import Haskoin.Wallet.Amounts (AmountUnit (..))
import Haskoin.Wallet.Cli.Command (SetConfig (..), noSettings)
import Haskoin.Wallet.Cli.Listing (ListingOrder (..))
import Haskoin.Wallet.Cli.SetConfig
import Haskoin.Wallet.Config
import Haskoin.Wallet.Config.View (View (..))
import Haskoin.Wallet.Keys (AccountKind (..))
import Test.Hspec

-- | The keys of a configuration file that sets every setting setconfig
-- asks about
everyKey :: [Text]
everyKey =
  [ "shown-networks",
    "default-network",
    "default-type",
    "unit",
    "listing-view",
    "listing-reverse",
    "journal",
    "autobackup-database",
    "autobackup-labels",
    "host-btc",
    "host-bch",
    "host-btctest",
    "host-btctest4",
    "host-btcreg",
    "host-bchtest3",
    "host-bchtest4",
    "host-bchreg",
    "parallel-requests",
    "gap"
  ]

spec :: Spec
spec = do
  inFileSpec
  notInFileSpec

-- The configuration hw has is the one of its defaults: btc and bch
-- shown, btc, bip44, btc as the unit, the compact view, the usual
-- order, no journal, both copies, no server, 1 request at a
-- time and a gap of 20. The file sets every key.
inFileSpec :: Spec
inFileSpec =
  describe "The options that the answers to the questions of setconfig stand for, when the file sets every key" $ do
    it "are none when every answer is the value hw has" $
      optionsOfAnswers everyKey def def `shouldBe` noSettings

    it "are the default network alone when it alone was changed" $
      optionsOfAnswers everyKey def def {configDefaultNetwork = bch} `shouldBe` noSettings {network = Just bch}

    it "are the default type alone when it alone was changed" $
      optionsOfAnswers everyKey def def {configDefaultType = Bip84} `shouldBe` noSettings {kind = Just Bip84}

    it "are the unit alone when it alone was changed" $
      optionsOfAnswers everyKey def def {configUnit = UnitSatoshi} `shouldBe` noSettings {unit = Just UnitSatoshi}

    it "are the view of the listings alone when it alone was changed" $
      optionsOfAnswers everyKey def def {configListingView = Table} `shouldBe` noSettings {view = Just Table}

    it "are the reverse order when the listings were reversed" $
      optionsOfAnswers everyKey def def {configListingReverse = True} `shouldBe` noSettings {listingOrder = Just ReverseOrder}

    it "are the usual order when reversed listings were put back" $
      optionsOfAnswers everyKey def {configListingReverse = True} def `shouldBe` noSettings {listingOrder = Just UsualOrder}

    it "are a journal to keep when the journal was turned on" $
      optionsOfAnswers everyKey def def {configJournal = True} `shouldBe` noSettings {journal = Just True}

    it "are no journal when the journal was turned off" $
      optionsOfAnswers everyKey def {configJournal = True} def `shouldBe` noSettings {journal = Just False}

    it "are no copy of the database when these copies were turned off" $
      optionsOfAnswers everyKey def def {configAutoBackupDatabase = False} `shouldBe` noSettings {autoBackupDatabase = Just False}

    it "are no copy of the labels when these copies were turned off" $
      optionsOfAnswers everyKey def def {configAutoBackupLabels = False} `shouldBe` noSettings {autoBackupLabels = Just False}

    it "are the server of one network alone when it alone was changed" $
      optionsOfAnswers everyKey def (withNetworkHost btcRegTest (Just "http://localhost:3000/") def)
        `shouldBe` noSettings {hosts = [(btcRegTest, Just "http://localhost:3000/")]}

    it "are no server for a network whose server was taken away" $
      optionsOfAnswers everyKey (withNetworkHost bch (Just "https://api.haskoin.com/bch/") def) def `shouldBe` noSettings {hosts = [(bch, Nothing)]}

    -- No network has a server until the user gives it one
    it "are none when the answer for a network without a server is no server" $
      optionsOfAnswers everyKey def (withNetworkHost btc Nothing def) `shouldBe` noSettings

    it "are the requests at once alone when they alone were changed" $
      optionsOfAnswers everyKey def def {configParallelRequests = 4} `shouldBe` noSettings {parallelRequests = Just 4}

    it "are the gap alone when it alone was changed" $
      optionsOfAnswers everyKey def def {configGap = 50} `shouldBe` noSettings {gap = Just 50}

    -- btc and bch were shown. bch is unchecked and btctest4 checked.
    it "show the networks that were checked, and hide those that were unchecked" $
      optionsOfAnswers everyKey def def {configShownNetworks = [btc, btcTest4]}
        `shouldBe` noSettings {showNetworks = [btcTest4], hideNetworks = [bch]}

    it "are an option for each of two settings that were changed" $
      optionsOfAnswers everyKey def def {configUnit = UnitBit, configGap = 30}
        `shouldBe` noSettings {unit = Just UnitBit, gap = Just 30}

-- The configuration hw has is again the one of its defaults, and every
-- answer keeps it. The file does not set the key of the setting, so the
-- value the user kept is a default of hw, which a later hw could change.
notInFileSpec :: Spec
notInFileSpec =
  describe "The options that the answers to the questions of setconfig stand for, when the file does not set a key" $ do
    it "are the unit that was kept when the file does not set the unit" $
      optionsOfAnswers (filter (/= "unit") everyKey) def def `shouldBe` noSettings {unit = Just UnitBitcoin}

    it "are the gap that was kept when the file does not set the gap" $
      optionsOfAnswers (filter (/= "gap") everyKey) def def `shouldBe` noSettings {gap = Just 20}

    it "are the usual order that was kept when the file does not set the order" $
      optionsOfAnswers (filter (/= "listing-reverse") everyKey) def def `shouldBe` noSettings {listingOrder = Just UsualOrder}

    it "are no journal when no journal was kept and the file does not say so" $
      optionsOfAnswers (filter (/= "journal") everyKey) def def `shouldBe` noSettings {journal = Just False}

    -- The key of the networks is written whole when a network is to show
    it "show every network that was kept when the file does not list the networks to show" $
      optionsOfAnswers (filter (/= "shown-networks") everyKey) def def `shouldBe` noSettings {showNetworks = [btc, bch]}

    -- btc is shown, and has no server
    it "are no server for a shown network whose answer kept no server, when the file does not name its server" $
      optionsOfAnswers (filter (/= "host-btc") everyKey) def def `shouldBe` noSettings {hosts = [(btc, Nothing)]}

    -- btctest4 is hidden, so its server had no question
    it "are none for the server of a hidden network that the file does not name" $
      optionsOfAnswers (filter (/= "host-btctest4") everyKey) def def `shouldBe` noSettings

    -- The file sets the unit to the default of hw, and the answer is sat
    it "are the unit that was changed and the gap that was kept, when the file does not set the gap" $
      optionsOfAnswers (filter (/= "gap") everyKey) def def {configUnit = UnitSatoshi}
        `shouldBe` noSettings {unit = Just UnitSatoshi, gap = Just 20}

    -- An empty file: btc and bch are shown, so two servers were asked for
    it "are an option for every answer when the file sets no key" $
      optionsOfAnswers [] def def
        `shouldBe` SetConfig
          { network = Just btc,
            kind = Just Bip44,
            unit = Just UnitBitcoin,
            view = Just Compact,
            listingOrder = Just UsualOrder,
            showNetworks = [btc, bch],
            hideNetworks = [],
            journal = Just False,
            autoBackupDatabase = Just True,
            autoBackupLabels = Just True,
            hosts = [(btc, Nothing), (bch, Nothing)],
            parallelRequests = Just 1,
            gap = Just 20
          }

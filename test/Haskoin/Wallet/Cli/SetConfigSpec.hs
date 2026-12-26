{-# LANGUAGE OverloadedStrings #-}

-- | The answers to the questions of setconfig without an option, once
-- they are given: the options of setconfig they stand for, one for each
-- answer the configuration file does not hold yet.
-- "Haskoin.Wallet.Workflow.SetConfigSpec" asks the questions themselves,
-- with lines typed and keys pressed.
module Haskoin.Wallet.Cli.SetConfigSpec (spec) where

import Data.Text (Text)
import Haskoin (bch, btc, btcTest4)
import Haskoin.Wallet.Amounts (AmountUnit (..))
import Haskoin.Wallet.Cli.Command (SetConfig (..), noSettings)
import Haskoin.Wallet.Cli.Listing (ListingOrder (..))
import Haskoin.Wallet.Cli.SetConfig
import Haskoin.Wallet.Config
import Haskoin.Wallet.Config.View (View (..))
import Haskoin.Wallet.Keys (AccountKind (..))
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils (newConfig)
import Test.Hspec

-- | The keys of a configuration file that sets every setting setconfig
-- asks about
everyKey :: [Text]
everyKey =
  [ "default-network",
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

-- The configuration hw has is the one of a new setup: btc and bch shown
-- without a server, the six others hidden, then the defaults of hw: btc,
-- bip44, btc as the unit, the compact view, the usual order, no journal,
-- both copies, 1 request at a time and a gap of 20. The file sets every
-- key.
inFileSpec :: Spec
inFileSpec =
  describe "The options that the answers to the questions of setconfig stand for, when the file sets every key" $ do
    it "are none when every answer is the value hw has" $
      optionsOfAnswers everyKey newConfig newConfig `shouldBe` noSettings

    it "are the default network alone when it alone was changed" $
      optionsOfAnswers everyKey newConfig newConfig {configDefaultNetwork = AnyNetwork bch} `shouldBe` noSettings {network = Just (AnyNetwork bch)}

    it "are the default type alone when it alone was changed" $
      optionsOfAnswers everyKey newConfig newConfig {configDefaultType = Bip84} `shouldBe` noSettings {kind = Just Bip84}

    it "are the unit alone when it alone was changed" $
      optionsOfAnswers everyKey newConfig newConfig {configUnit = UnitSatoshi} `shouldBe` noSettings {unit = Just UnitSatoshi}

    it "are the view of the listings alone when it alone was changed" $
      optionsOfAnswers everyKey newConfig newConfig {configListingView = Table} `shouldBe` noSettings {view = Just Table}

    it "are the reverse order when the listings were reversed" $
      optionsOfAnswers everyKey newConfig newConfig {configListingReverse = True} `shouldBe` noSettings {listingOrder = Just ReverseOrder}

    it "are the usual order when reversed listings were put back" $
      optionsOfAnswers everyKey newConfig {configListingReverse = True} newConfig `shouldBe` noSettings {listingOrder = Just UsualOrder}

    it "are a journal to keep when the journal was turned on" $
      optionsOfAnswers everyKey newConfig newConfig {configJournal = True} `shouldBe` noSettings {journal = Just True}

    it "are no journal when the journal was turned off" $
      optionsOfAnswers everyKey newConfig {configJournal = True} newConfig `shouldBe` noSettings {journal = Just False}

    it "are no copy of the database when these copies were turned off" $
      optionsOfAnswers everyKey newConfig newConfig {configAutoBackupDatabase = False} `shouldBe` noSettings {autoBackupDatabase = Just False}

    it "are no copy of the labels when these copies were turned off" $
      optionsOfAnswers everyKey newConfig newConfig {configAutoBackupLabels = False} `shouldBe` noSettings {autoBackupLabels = Just False}

    it "are the server of one network alone when it alone was changed" $
      optionsOfAnswers everyKey newConfig (withNetworkHost btc (ServedBy (ServerAt "http://localhost:3000/")) newConfig)
        `shouldBe` noSettings {hosts = [(AnyNetwork btc, ServedBy (ServerAt "http://localhost:3000/"))]}

    it "are offline for a network whose server was taken away" $
      optionsOfAnswers everyKey (withNetworkHost bch (ServedBy (ServerAt "https://api.haskoin.com/bch/")) newConfig) newConfig
        `shouldBe` noSettings {hosts = [(AnyNetwork bch, OfflineNetwork)]}

    it "are the requests at once alone when they alone were changed" $
      optionsOfAnswers everyKey newConfig newConfig {configParallelRequests = 4} `shouldBe` noSettings {parallelRequests = Just 4}

    it "are the gap alone when it alone was changed" $
      optionsOfAnswers everyKey newConfig newConfig {configGap = 50} `shouldBe` noSettings {gap = Just 50}

    -- btc and bch were shown. bch is unchecked, and btctest4 checked with
    -- no server.
    it "hide the networks that were unchecked, and show those that were checked" $
      optionsOfAnswers everyKey newConfig (withNetworkHost bch HiddenNetwork (withNetworkHost btcTest4 OfflineNetwork newConfig))
        `shouldBe` noSettings {hosts = [(AnyNetwork bch, HiddenNetwork), (AnyNetwork btcTest4, OfflineNetwork)]}

    it "are an option for each of two settings that were changed" $
      optionsOfAnswers everyKey newConfig newConfig {configUnit = UnitBit, configGap = 30}
        `shouldBe` noSettings {unit = Just UnitBit, gap = Just 30}

-- The configuration hw has is again the one of its defaults, and every
-- answer keeps it. The file does not set the key of the setting, so the
-- value the user kept is a default of hw, which a later hw could change.
notInFileSpec :: Spec
notInFileSpec =
  describe "The options that the answers to the questions of setconfig stand for, when the file does not set a key" $ do
    it "are the unit that was kept when the file does not set the unit" $
      optionsOfAnswers (filter (/= "unit") everyKey) newConfig newConfig `shouldBe` noSettings {unit = Just UnitBitcoin}

    it "are the gap that was kept when the file does not set the gap" $
      optionsOfAnswers (filter (/= "gap") everyKey) newConfig newConfig `shouldBe` noSettings {gap = Just 20}

    it "are the usual order that was kept when the file does not set the order" $
      optionsOfAnswers (filter (/= "listing-reverse") everyKey) newConfig newConfig `shouldBe` noSettings {listingOrder = Just UsualOrder}

    it "are no journal when no journal was kept and the file does not say so" $
      optionsOfAnswers (filter (/= "journal") everyKey) newConfig newConfig `shouldBe` noSettings {journal = Just False}

    -- btc is shown, and has no server
    it "are offline for a shown network whose answer kept no server, when the file does not set its key" $
      optionsOfAnswers (filter (/= "host-btc") everyKey) newConfig newConfig `shouldBe` noSettings {hosts = [(AnyNetwork btc, OfflineNetwork)]}

    -- btctest4 is hidden, so its server had no question. No key hides it
    -- as none does.
    it "are none for the key of a hidden network that the file does not set" $
      optionsOfAnswers (filter (/= "host-btctest4") everyKey) newConfig newConfig `shouldBe` noSettings

    -- The file sets the unit to the default of hw, and the answer is sat
    it "are the unit that was changed and the gap that was kept, when the file does not set the gap" $
      optionsOfAnswers (filter (/= "gap") everyKey) newConfig newConfig {configUnit = UnitSatoshi}
        `shouldBe` noSettings {unit = Just UnitSatoshi, gap = Just 20}

    -- btc and bch are shown, so two servers were asked for
    it "are an option for every answer when the file sets no key" $
      optionsOfAnswers [] newConfig newConfig
        `shouldBe` SetConfig
          { network = Just (AnyNetwork btc),
            kind = Just Bip44,
            unit = Just UnitBitcoin,
            view = Just Compact,
            listingOrder = Just UsualOrder,
            journal = Just False,
            autoBackupDatabase = Just True,
            autoBackupLabels = Just True,
            hosts = [(AnyNetwork btc, OfflineNetwork), (AnyNetwork bch, OfflineNetwork)],
            parallelRequests = Just 1,
            gap = Just 20
          }

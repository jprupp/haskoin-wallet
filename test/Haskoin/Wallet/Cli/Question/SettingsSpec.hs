{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The question of each setting of hw, before it is asked: its rows, its
-- words, and what an answer that is written may be. The setup asks four
-- of them ("Haskoin.Wallet.Workflow.SetupSpec"), and setconfig without
-- an option all twelve ("Haskoin.Wallet.Workflow.SetConfigSpec").
module Haskoin.Wallet.Cli.Question.SettingsSpec (spec) where

import qualified Data.Text as Text
import Haskoin (bch, btc, btcRegTest, btcTest4)
import Haskoin.Wallet.Amounts (AmountUnit (..))
import Haskoin.Wallet.Cli.Question
import Haskoin.Wallet.Cli.Question.Menu (Row (..))
import Haskoin.Wallet.Cli.Question.Settings
import Haskoin.Wallet.Config (NetworkHost (..), Server (..))
import Haskoin.Wallet.Config.View (View (..))
import Haskoin.Wallet.Keys (AccountKind (..))
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Test.Hspec

spec :: Spec
spec = do
  questionsSpec
  otherQuestionsSpec
  serverSpec

{- The questions -}

questionsSpec :: Spec
questionsSpec =
  describe "The questions of the setup" $ do
    it "offer the eight networks of a portfolio, with btc and bch checked" $
      [(row.rowName, row.rowChecked) | row <- networksQuestion.questionRows]
        `shouldBe` [ ("btc", True),
                     ("bch", True),
                     ("btctest", False),
                     ("btctest4", False),
                     ("btcreg", False),
                     ("bchtest3", False),
                     ("bchtest4", False),
                     ("bchreg", False)
                   ]

    it "say what each network is, after its name" $
      (rowNote <$> networksQuestion.questionRows)
        `shouldBe` [ "Bitcoin",
                     "Bitcoin Cash",
                     "Bitcoin, test network 3 (deprecated)",
                     "Bitcoin, test network 4",
                     "Bitcoin, a test chain of your own",
                     "Bitcoin Cash, test network 3",
                     "Bitcoin Cash, test network 4",
                     "Bitcoin Cash, a test chain of your own"
                   ]

    -- The default network must be one hw shows
    it "offer the networks just chosen as the default network, in their order, and no other" $
      (rowName <$> (defaultNetworkQuestion [AnyNetwork bch, AnyNetwork btcTest4]).questionRows) `shouldBe` ["bch", "btctest4"]

    it "give the network a row of the default network names" $
      ((.name) . rowValue <$> (defaultNetworkQuestion [AnyNetwork bch, AnyNetwork btcTest4]).questionRows) `shouldBe` ["bch", "btctest4"]

    it "ask for the default network with the networks to choose from, the last after an or" $
      (defaultNetworkQuestion [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTest4]).questionPrompt `shouldBe` "Default network: btc, bch or btctest4"

    -- The one network shown is the only default there can be, so hw
    -- says this in place of the question
    it "say of the one network shown that it is the default network, in place of the question" $
      onlyNetworkShown (AnyNetwork bch) `shouldBe` "bch, the only network hw shows."

    it "offer bip44 and bip84 as the default type of address, bip44 first" $
      [(row.rowName, row.rowValue) | row <- defaultTypeQuestion.questionRows]
        `shouldBe` [("bip44", Bip44), ("bip84", Bip84)]

    -- hw always has a default network and a default type
    it "offer no way to choose no default network or no default type" $
      filter (== "none") ((rowName <$> (defaultNetworkQuestion [AnyNetwork btc, AnyNetwork bch]).questionRows) <> (rowName <$> defaultTypeQuestion.questionRows))
        `shouldBe` []

    -- hw keeps no journal unless its user asks, so no is what Enter takes
    it "offer no and yes for the journal, no first" $
      [(row.rowName, row.rowValue) | row <- journalQuestion.questionRows]
        `shouldBe` [("no", False), ("yes", True)]

    -- The word ledger alone could be taken for something else
    it "name ledger as the accounting program in the title of the question about the journal" $
      journalQuestion.questionTitle `shouldBe` "Should hw keep a journal for ledger, the accounting program?"

    -- Most users of a wallet have never met ledger
    it "say what ledger is, where it comes from and what it is for, before anything about hw" $
      journalQuestion.questionWhy
        `shouldSatisfy` Text.isPrefixOf
          "ledger is a free accounting program of the command line (ledger-cli.org). \
          \It keeps books by double entry from a text file you write, the journal. \
          \Its reports say what each account holds, what you earned and what you spent, over any period. "

    it "say that exportjournal still writes the journal for a user who answers no" $
      journalQuestion.questionWhy `shouldSatisfy` Text.isSuffixOf "With no, hw exportjournal still writes the journal when you ask."

    it "ask for the journal with no and yes to choose from" $
      journalQuestion.questionPrompt `shouldBe` "Keep a journal for ledger: no or yes"

{- The questions setconfig adds -}

otherQuestionsSpec :: Spec
otherQuestionsSpec =
  describe "The questions of the settings the setup does not ask about" $ do
    -- btc and bch both stand for whole coins, as --unit takes them
    it "offer btc, bch, bit and sat as the unit, btc first" $
      [(row.rowName, row.rowValue) | row <- unitQuestion.questionRows]
        `shouldBe` [("btc", UnitBitcoin), ("bch", UnitBitcoinCash), ("bit", UnitBit), ("sat", UnitSatoshi)]

    it "ask for the unit with the four names to choose from" $
      unitQuestion.questionPrompt `shouldBe` "Unit of the amounts: btc, bch, bit or sat"

    it "offer compact, verbose and tabular as the view of the listings, compact first" $
      [(row.rowName, row.rowValue) | row <- listingViewQuestion.questionRows]
        `shouldBe` [("compact", Compact), ("verbose", Verbose), ("tabular", Table)]

    it "offer no and yes for the reverse order of the listings, no first" $
      [(row.rowName, row.rowValue) | row <- listingReverseQuestion.questionRows]
        `shouldBe` [("no", False), ("yes", True)]

    -- hw copies the database unless its user turns that off
    it "offer yes and no for the copies of the database, yes first" $
      [(row.rowName, row.rowValue) | row <- autoBackupDatabaseQuestion.questionRows]
        `shouldBe` [("yes", True), ("no", False)]

    it "offer yes and no for the copies of the labels, yes first" $
      [(row.rowName, row.rowValue) | row <- autoBackupLabelsQuestion.questionRows]
        `shouldBe` [("yes", True), ("no", False)]

    it "start every question on its first row, the default of hw" $
      [unitQuestion.questionCursor, listingViewQuestion.questionCursor, listingReverseQuestion.questionCursor, autoBackupDatabaseQuestion.questionCursor, autoBackupLabelsQuestion.questionCursor]
        `shouldBe` [0, 0, 0, 0, 0]

{- The answers that are written -}

serverSpec :: Spec
serverSpec =
  describe "An answer that is written, about the server" $ do
    it "is the address of a server that starts with https://" $
      readHost (AnyNetwork btc) "https://store.example.org/" `shouldBe` Right (ServedBy (ServerAt "https://store.example.org/"))

    -- A haskoin-store on the same computer
    it "is the address of a server that starts with http://" $
      readHost (AnyNetwork btc) "http://localhost:3000/" `shouldBe` Right (ServedBy (ServerAt "http://localhost:3000/"))

    it "is no server for the word offline, in capitals too" $
      (readHost (AnyNetwork btc) <$> ["offline", "Offline", "OFFLINE"]) `shouldBe` [Right OfflineNetwork, Right OfflineNetwork, Right OfflineNetwork]

    -- The network is one the user chose to show in the first question
    it "is refused for the word none, which hides the network" $
      readHost (AnyNetwork btc) "none" `shouldBe` Left "The word none hides a network. To hide btc, leave it out of the networks of the first question"

    -- hw can send a request to a web address only
    it "is refused as an address without http:// or https://" $
      readHost (AnyNetwork btc) "localhost:3000" `shouldBe` Left "Type the address of a server, which starts with http:// or https://, local for the indexer of hw, or offline for no server"

    it "is refused as an address that names no server after https://" $
      readHost (AnyNetwork btc) "https://" `shouldBe` Left "Type the address of a server, which starts with http:// or https://, local for the indexer of hw, or offline for no server"

    it "is refused as an address with a space" $
      readHost (AnyNetwork btc) "https://store.example.org/ now" `shouldBe` Left "Type the address of a server, which starts with http:// or https://, local for the indexer of hw, or offline for no server"

    -- A paste from a terminal can bring a tab
    it "is refused as an address with a tab" $
      readHost (AnyNetwork btc) "https://store.example.org/\tnow" `shouldBe` Left "Type the address of a server, which starts with http:// or https://, local for the indexer of hw, or offline for no server"

    -- A paste from a web page can bring a no-break space (U+00A0)
    it "is refused as an address with a no-break space" $
      readHost (AnyNetwork btc) "https://store.example.org/\160now" `shouldBe` Left "Type the address of a server, which starts with http:// or https://, local for the indexer of hw, or offline for no server"

    it "is refused as an address with a user and a password, which hw does not send" $
      readHost (AnyNetwork btc) "https://alice:secret@store.example.org/" `shouldBe` Left "The address holds a user or a password, which hw does not send to a server"

    it "shows the address the question starts on as it is" $
      (hostEntry (AnyNetwork btc) (ServedBy (ServerAt "http://localhost:3000/"))).entryName (ServedBy (ServerAt "http://localhost:3000/")) `shouldBe` "http://localhost:3000/"

    it "shows offline for a question that starts on no server" $
      (hostEntry (AnyNetwork btcRegTest) OfflineNetwork).entryName OfflineNetwork `shouldBe` "offline"

    it "is asked about one network, which the question names" $
      (hostEntry (AnyNetwork bch) OfflineNetwork).entryTitle `shouldBe` "Which server does hw ask about bch?"

    it "is asked with the address of the public server for a network it has" $
      (hostEntry (AnyNetwork bch) OfflineNetwork).entryWhy
        `shouldBe` "hw asks a haskoin-store server which transactions paid your addresses on bch, and sends your transactions through it. The server sees the addresses hw asks about. Type the full address of the haskoin-store of bch: hw asks that address as it is, and adds nothing to it. The public server of bch is https://api.haskoin.com/bch/. Type local for the indexer that hw runs on this computer, which hw startindexer starts: no other server then sees your addresses. Type offline for no server, as on a computer that signs offline: hw shows bch, and sync leaves it alone."

    it "is asked with a word that the public server does not have the network, for a regtest chain" $
      (hostEntry (AnyNetwork btcRegTest) OfflineNetwork).entryWhy
        `shouldBe` "hw asks a haskoin-store server which transactions paid your addresses on btcreg, and sends your transactions through it. The server sees the addresses hw asks about. Type the full address of the haskoin-store of btcreg: hw asks that address as it is, and adds nothing to it. The public server does not have btcreg, so give a server of your own, as in http://localhost:3000/. Type local for the indexer that hw runs on this computer, which hw startindexer starts: no other server then sees your addresses. Type offline for no server, as on a computer that signs offline: hw shows btcreg, and sync leaves it alone."

    -- The indexer of hw does not run on testnet3
    it "is asked with local for a network the indexer of hw runs on, and without it on testnet3" $
      [(hostEntry (AnyNetwork btc) OfflineNetwork).entryPrompt, (hostEntry (AnyNetwork btcTestnet3) OfflineNetwork).entryPrompt]
        `shouldBe` ["Server of btc, local or offline", "Server of btctest, or offline"]

    it "is a gap from 1 to 1000" $
      ((gapEntry 20).entryRead <$> ["1", "20", "1000"]) `shouldBe` [Right 1, Right 20, Right 1000]

    -- A gap of zero would refuse every new address
    it "is refused as a gap of 0, or past 1000" $
      ((gapEntry 20).entryRead <$> ["0", "1001"])
        `shouldBe` [Left "Type a whole number from 1 to 1000", Left "Type a whole number from 1 to 1000"]

    it "is refused as a gap that is no whole number in digits" $
      ((gapEntry 20).entryRead <$> ["twenty", "2.5", "-3"])
        `shouldBe` replicate 3 (Left "Type a whole number from 1 to 1000")

    it "is a number of requests at once from 1 to 100" $
      ((parallelRequestsEntry 1).entryRead <$> ["1", "100"]) `shouldBe` [Right 1, Right 100]

    it "is refused as 0 requests at once, or more than 100" $
      ((parallelRequestsEntry 1).entryRead <$> ["0", "101"])
        `shouldBe` [Left "Type a whole number from 1 to 100", Left "Type a whole number from 1 to 100"]

    it "asks for the gap and the requests with the numbers they take" $
      [(gapEntry 20).entryPrompt, (parallelRequestsEntry 1).entryPrompt]
        `shouldBe` ["Gap, from 1 to 1000", "Requests at once, from 1 to 100"]

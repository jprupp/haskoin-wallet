{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The reason of a failure, with --json. A program that runs hw acts on
-- some failures: it sends the user to the setup, tries again later,
-- offers a sync, or shows that a question was left. It must not read the
-- sentence for that, which is written for a person and may change. So
-- the answer has a word beside the sentence, under "reason", for each
-- failure that a program acts on, and no such key for the others.
--
-- Each test compares the whole text of an answer, byte for byte, with
-- the code that hw exits with. The reasons about a server that a sync
-- over two networks gives are in "Haskoin.Wallet.Workflow.JsonSyncSpec".
module Haskoin.Wallet.Workflow.JsonReasonSpec (spec) where

import Control.Exception (finally)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text.IO as Text.IO
import Haskoin
import Haskoin.Wallet.Database.Migration.TestUtils (version6Database)
import Haskoin.Wallet.Failure (FailureKind (..), ServerReason (..))
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (createDirectory, createDirectoryLink, createFileLink, removeDirectoryRecursive, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (createNamedPipe, setFileMode)
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  setupSpec
  databaseSpec
  networkSpec
  questionSpec
  syncFirstSpec
  twoStatesSpec
  staleConfirmationSpec
  staleExportSpec
  inPortfolioSpec
  chainSpec
  recoverSpec
  noReasonSpec

setupSpec :: Spec
setupSpec =
  describe "The whole answer of a command that the configuration stops, with --json" $ do
    it "has the reason notsetup when there is no configuration file" $
      withHome (\home -> removeFile (configOf home) >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, notSetUpText)

    -- A gap of 0 is refused: the file has a setting hw does not take
    it "has the reason invalidconfig when hw refuses the configuration file" $
      withHome (\home -> Text.IO.writeFile (configOf home) "gap = 0\n" >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, invalidConfigText)

    it "has the reason notsetup when there is no directory ~/.hw" $
      withHome (\home -> removeDirectoryRecursive (home </> ".hw") >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, notSetUpText)

    -- The home is set up in the tests below: a program that sent its user
    -- to the setup would offer a new wallet to someone who has one.
    -- A directory of mode 600 lists its files, and opens none.
    it "has the reason invalidconfig when hw may not open the directory of a valid configuration" $
      withHome
        ( \home ->
            (setFileMode (home </> ".hw") 0o600 >> jsonText home ["portfolios"])
              `finally` setFileMode (home </> ".hw") 0o700
        )
        `shouldReturn` (ExitFailure 1, closedDirectoryText)

    it "has the reason invalidconfig when the configuration file is a directory" $
      withHome (\home -> removeFile (configOf home) >> createDirectory (configOf home) >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, configIsDirectoryText)

    -- Nothing writes to the pipe. hw must not read it: with a program that
    -- holds it open for writing, the read would never end.
    it "has the reason invalidconfig when the configuration file is a named pipe" $
      withHome (\home -> removeFile (configOf home) >> createNamedPipe (configOf home) 0o600 >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, configIsPipeText)

    it "has the reason invalidconfig when ~/.hw is a file" $
      withHome (\home -> removeDirectoryRecursive (home </> ".hw") >> writeFile (home </> ".hw") "" >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, directoryIsFileText)

    -- The drive that holds the file, or the directory, is not mounted
    it "has the reason invalidconfig when the configuration file links to nothing" $
      withHome (\home -> removeFile (configOf home) >> createFileLink "/drive/config.toml" (configOf home) >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, configLinkText)

    it "has the reason invalidconfig when ~/.hw links to a directory that is not there" $
      withHome (\home -> removeDirectoryRecursive (home </> ".hw") >> createDirectoryLink "/drive/hw" (home </> ".hw") >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, directoryLinkText)

    -- No drive is missing: the link leads to itself
    it "has the reason invalidconfig when ~/.hw is a link to itself" $
      withHome (\home -> removeDirectoryRecursive (home </> ".hw") >> createDirectoryLink ".hw" (home </> ".hw") >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, directoryLoopText)

databaseSpec :: Spec
databaseSpec =
  describe "The whole answer of a command that the database stops, with --json" $ do
    -- label writes, so it waits for the other command, then gives up
    it "has the reason databasebusy when another command holds the database" $
      withHome $ \home -> do
        newTestPortfolio home
        whileHeld (databaseOf home) (return ()) (jsonText home ["label", "portfolio", "Savings"])
          `shouldReturn` (ExitFailure 1, busyText)

    it "has the reason databaseincompatible when the database is of a newer hw" $
      withHome (\home -> inDatabaseFile (databaseOf home) version6Database >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, newerDatabaseText)

    it "has the reason databasedamaged when SQLite cannot read the database" $
      withHome (\home -> BS.writeFile (databaseOf home) "These are the notes of the user, not a database\n" >> jsonText home ["portfolios"])
        `shouldReturn` (ExitFailure 1, damagedText)

-- The home shows btc and bch
networkSpec :: Spec
networkSpec =
  describe "The whole answer of a command on a network hw cannot work on, with --json" $ do
    it "has the reason hiddennetwork when --network names a network the configuration hides" $
      withHome (\home -> setShownNetworks home ["btc", "bch"] >> jsonText home ["balances", "--network", "btctest4"])
        `shouldReturn` (ExitFailure 1, hiddenNetworkText)

    it "has the reason noserver when a sync finds no server for any network" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        setConfigKey home "host-btc" "offline"
        setConfigKey home "host-bch" "offline"
        newTestPortfolio home
        jsonText home ["sync"] `shouldReturn` (ExitFailure 1, noServerText)

-- The home has two portfolios, and deleteportfolio asks before it deletes
-- the second
questionSpec :: Spec
questionSpec =
  describe "The whole answer of a command that asks a question, with --json" $ do
    it "has the reason cancelled when the input ends before the answer" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        jsonText home ["deleteportfolio", "1"] `shouldReturn` (ExitFailure 1, cancelledText)

    it "has the reason declined when the answer is no" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        jsonTextTyping home ["deleteportfolio", "1"] ["n"] `shouldReturn` (ExitFailure 1, declinedText)

-- portfolio0 synced. portfolio1 was created after that sync, and has a
-- receiving address on btc.
syncFirstSpec :: Spec
syncFirstSpec =
  describe "The whole answer of report when a portfolio never synced, with --json" $
    it "has the reason syncfirst, since a sync is all that it takes" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        synced home
        portfolio1WithAddress home
        jsonText home ["report", home </> "balances.pdf", "--balances"] `shouldReturn` (ExitFailure 1, syncFirstText)

-- One sync brought portfolio0 and portfolio1 to the block 800002. The
-- block of portfolio1 is stale here, as a later sync of portfolio0 alone
-- leaves it after the chain replaced that block.
twoStatesSpec :: Spec
twoStatesSpec =
  describe "The whole answer of activity when the last sync of a portfolio reached a block that the chain replaced since, with --json" $
    it "has the reason syncfirst, as the answer of report has" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        jsonText home ["activity"] `shouldReturn` (ExitFailure 1, twoStatesText)

-- portfolio0 paid 40000 to portfolio1 in the block 800001, and one sync
-- brought both to the block 800002. The block of portfolio1 is stale here.
staleConfirmationSpec :: Spec
staleConfirmationSpec =
  describe "The whole answer of report --payment when the last sync of the portfolio paid reached a block that the chain replaced since, with --json" $
    it "has the reason syncfirst, as the answer for a statement has" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        jsonText home ["report", home </> "receipt.pdf", "--payment", txidArg paymentToPortfolio1, "--portfolio", "1"] `shouldReturn` (ExitFailure 1, staleConfirmationText)

-- The block of portfolio1 is stale here, as in the answer above
staleExportSpec :: Spec
staleExportSpec =
  describe "The whole answer of exportjournal and of exportsheet when the last sync of a portfolio reached a block that the chain replaced since, with --json" $
    it "has the reason syncfirst, as the answer of report has" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        jsonText home ["exportjournal", home </> "hw.ledger"] `shouldReturn` (ExitFailure 1, staleJournalText)
        jsonText home ["exportsheet", home </> "wallet.ods"] `shouldReturn` (ExitFailure 1, staleSpreadsheetText)

-- A program names the portfolio of its command with --in-wallet and
-- --in-portfolio. The home has portfolio0 and portfolio1 of the test
-- wallet, whose fingerprint is bc560f95.
inPortfolioSpec :: Spec
inPortfolioSpec =
  describe "The whole answer of a command with --in-wallet and --in-portfolio, with --json" $ do
    -- No wallet of the home has the fingerprint c0ffee00
    it "has the reason unknownportfolio when the database does not have the portfolio named" $
      withHome $ \home -> do
        newTestPortfolio home
        portfolio1WithAddress home
        jsonText home ["receive", "--in-wallet", "c0ffee00", "--in-portfolio", "0"] `shouldReturn` (ExitFailure 1, unknownPortfolioText)

    -- 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is the first receiving address
    -- of portfolio1
    it "has the reason notinportfolio when the command names something that the portfolio named does not have" $
      withHome $ \home -> do
        newTestPortfolio home
        portfolio1WithAddress home
        jsonText home ["label", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "Rent", "--in-wallet", "bc560f95", "--in-portfolio", "0"]
          `shouldReturn` (ExitFailure 1, notInPortfolioText)

-- The wallet synced btc with a store at block 800002. The health check of
-- the store passes afterwards, and its chain is refused: the network is
-- named in the answer of the sync, even when it is the one asked for.
chainSpec :: Spec
chainSpec =
  describe "The whole answer of sync --network btc when the chain of the store is refused, with --json" $ do
    -- The store then has a chain that ends at block 799901
    it "names btc with the reason servernotready when the store is behind the wallet" $
      withChain paidChain $ \home chain -> do
        syncedOnBtc home
        writeIORef chain (Chain 799901 [])
        jsonText home ["sync", "--network", "btc"] `shouldReturn` (ExitFailure 1, behindText)

    -- The store loses its block 800002 while hw waits for the balances
    it "names btc with the reason servernotready when the chain of the store changes during the sync" $
      withChainAskedForBalancesLater paidChain $ \home chain keepNow asked answerNow -> do
        syncedOnBtc home
        keepNow
        run <- whileHwWaits home ["sync", "--network", "btc", "--json"] [] asked $ \syncEnd -> do
          modifyIORef chain (\held -> held {chainHeight = 800001})
          answerNow >> syncEnd
        (,) (runExit run) <$> fixedText home (runOut run) `shouldReturn` (ExitFailure 1, changedText)

    -- Another wallet pays the portfolio, which syncs. It then replaces its
    -- payment, after the store listed the first one for the address and
    -- before hw asks for the transactions.
    it "names btc with the reason servernotready when a payment received is replaced during the sync" $
      withChainActingAtTransactions (takingTx unsettledPayment paidChain) $ \home chain atTransactions -> do
        syncedOnBtc home
        atTransactions (modifyIORef chain (takingTx raisedFeePayment))
        jsonText home ["sync", "--network", "btc"] `shouldReturn` (ExitFailure 1, replacedText)

    -- The other store has the same heights, and blocks mined two hours
    -- earlier: none of its blocks is one the wallet kept
    it "names btc with the reason otherchain when the store has other blocks than the wallet kept" $
      withChain paidChain $ \home _ -> do
        syncedOnBtc home
        withChainMinedAgo [] 7200 paidChain $ \other _ -> do
          onStoreOf other home
          jsonText home ["sync", "--network", "btc"] `shouldReturn` (ExitFailure 1, otherChainText)
  where
    syncedOnBtc home = do
      newTestPortfolio home
      datedAsFixtures home
      void $ answer home ["sync", "--network", "btc"] []

recoverSpec :: Spec
recoverSpec =
  describe "The answer of recover when the server of bch is down, with --json" $
    it "names bch as not searched, with the reason serverdown" $
      withChainDownOn [AnyNetwork bch] paidChain $ \home _ ->
        (leftOutKindsOf <$> hwJson home ["recover"] seedOnce)
          `shouldReturn` Right [("bch", OfServer ServerDown (AnyNetwork bch))]

noReasonSpec :: Spec
noReasonSpec =
  describe "The whole answer of a command, with --json, has no reason" $ do
    it "when the command refuses its own arguments" $
      withHome (`jsonText` ["sync", "--new-chain"]) `shouldReturn` (ExitFailure 1, argumentsText)

    it "when the command works: a home that is set up and has no wallet answers portfolios with an empty list, and hw exits with 0" $
      withHome (`jsonText` ["portfolios"]) `shouldReturn` (ExitSuccess, noPortfoliosText)

notSetUpText :: Text
notSetUpText =
  [r|{
  "error": "hw is not set up yet: there is no configuration file at /home/example/.hw/config.toml. Run hw without a command to set it up.",
  "reason": "notsetup",
  "type": "error"
}
|]

invalidConfigText :: Text
invalidConfigText =
  [r|{
  "error": "The configuration file /home/example/.hw/config.toml could not be read, at line 1: the key \"gap\" must be a whole number from 1 to 1000",
  "reason": "invalidconfig",
  "type": "error"
}
|]

closedDirectoryText :: Text
closedDirectoryText =
  [r|{
  "error": "The configuration file /home/example/.hw/config.toml could not be read, since hw has no permission to open the directory /home/example/.hw",
  "reason": "invalidconfig",
  "type": "error"
}
|]

configIsDirectoryText :: Text
configIsDirectoryText =
  [r|{
  "error": "The configuration file /home/example/.hw/config.toml could not be read, since it is a directory and not a file",
  "reason": "invalidconfig",
  "type": "error"
}
|]

configIsPipeText :: Text
configIsPipeText =
  [r|{
  "error": "The configuration file /home/example/.hw/config.toml could not be read, since it is a named pipe and not a file",
  "reason": "invalidconfig",
  "type": "error"
}
|]

directoryIsFileText :: Text
directoryIsFileText =
  [r|{
  "error": "The configuration file /home/example/.hw/config.toml could not be read, since /home/example/.hw is a file and not a directory",
  "reason": "invalidconfig",
  "type": "error"
}
|]

configLinkText :: Text
configLinkText =
  [r|{
  "error": "The configuration file /home/example/.hw/config.toml links to /drive/config.toml, which does not exist. If it is on a drive, mount the drive and try again.",
  "reason": "invalidconfig",
  "type": "error"
}
|]

directoryLinkText :: Text
directoryLinkText =
  [r|{
  "error": "The directory /home/example/.hw links to /drive/hw, which does not exist. If it is on a drive, mount the drive and try again.",
  "reason": "invalidconfig",
  "type": "error"
}
|]

directoryLoopText :: Text
directoryLoopText =
  [r|{
  "error": "The directory /home/example/.hw links to .hw, which could not be read: too many levels of symbolic links",
  "reason": "invalidconfig",
  "type": "error"
}
|]

busyText :: Text
busyText =
  [r|{
  "error": "The database is in use by another hw command; try again when it has finished",
  "reason": "databasebusy",
  "type": "error"
}
|]

newerDatabaseText :: Text
newerDatabaseText =
  [r|{
  "error": "The database is at version 6, newer than the version 5 of this hw",
  "reason": "databaseincompatible",
  "type": "error"
}
|]

damagedText :: Text
damagedText =
  [r|{
  "error": "The database /home/example/.hw/portfolios.sqlite is damaged: SQLite cannot read it (file is not a database). hw has no backup of it in the directories /home/example/.hw/auto-backups and /home/example/.hw/user-backups.\n\nWith a backup kept elsewhere, run hw restoredatabase FILE, which moves the damaged database into the directory /home/example/.hw/broken-databases.\n\nWithout one, move the damaged database aside and create the wallet again from its mnemonic:\n\n  mv /home/example/.hw/portfolios.sqlite /home/example/.hw/portfolios-old.sqlite\n  hw recover\n\nrecover finds the portfolios of the mnemonic that were paid. On an offline computer, run hw newportfolio --existing instead, once for each account index the old wallet used, from 0 up to the highest. Then carry the portfolios to the online computer with exportwallet and importwallet. The labels of the old database are not carried over.",
  "reason": "databasedamaged",
  "type": "error"
}
|]

hiddenNetworkText :: Text
hiddenNetworkText =
  [r|{
  "error": "The network btctest4 is hidden. hw shows btc and bch. To show btctest4 too, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\n  hw setconfig --host btctest4=URL",
  "reason": "hiddennetwork",
  "type": "error"
}
|]

noServerText :: Text
noServerText =
  [r|{
  "error": "None of the networks btc and bch has a server to ask about its chain. To set one, give the address of a haskoin-store of the network:\n  hw setconfig --host NETWORK=URL",
  "reason": "noserver",
  "type": "error"
}
|]

cancelledText :: Text
cancelledText =
  [r|{
  "error": "Cancelled: the input ended before the answer. In a script, --yes answers this question.",
  "reason": "cancelled",
  "type": "error"
}
|]

declinedText :: Text
declinedText =
  [r|{
  "error": "Nothing was deleted",
  "reason": "declined",
  "type": "error"
}
|]

syncFirstText :: Text
syncFirstText =
  [r|{
  "error": "The addresses of portfolio1 on btc were never synced: the statement could miss their transactions. Run hw sync first",
  "reason": "syncfirst",
  "type": "error"
}
|]

twoStatesText :: Text
twoStatesText =
  [r|{
  "error": "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the figures would count blocks that the chain may have replaced. Run hw sync first",
  "reason": "syncfirst",
  "type": "error"
}
|]

staleConfirmationText :: Text
staleConfirmationText =
  [r|{
  "error": "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the confirmation would count blocks that the chain may have replaced. Run hw sync first",
  "reason": "syncfirst",
  "type": "error"
}
|]

staleJournalText :: Text
staleJournalText =
  [r|{
  "error": "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the journal would count blocks that the chain may have replaced. Run hw sync first",
  "reason": "syncfirst",
  "type": "error"
}
|]

staleSpreadsheetText :: Text
staleSpreadsheetText =
  [r|{
  "error": "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the spreadsheet would count blocks that the chain may have replaced. Run hw sync first",
  "reason": "syncfirst",
  "type": "error"
}
|]

unknownPortfolioText :: Text
unknownPortfolioText =
  [r|{
  "error": "The database has no wallet with the fingerprint c0ffee00: portfolios lists the wallets",
  "reason": "unknownportfolio",
  "type": "error"
}
|]

notInPortfolioText :: Text
notInPortfolioText =
  [r|{
  "error": "The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not in portfolio0 of wallet0: it is in portfolio1 of wallet0",
  "reason": "notinportfolio",
  "type": "error"
}
|]

-- | Nothing synced: btc is named with its store, which is behind
behindText :: Text
behindText =
  notSyncedAnswer
    [r|      "error": "The store at http://127.0.0.1:1/btc/ has reached block 799901 of btc only, and the wallet synced as far as block 800002. A store that is new or still reads the chain is that far behind, and so is another server than the one of the last sync. hw did not sync btc with it. If the chain of this store is the right one, as after a test network was reset or when the server of the last sync was wrong, follow it with:\n  hw sync --network btc --new-chain",
      "network": "btc",
      "reason": "servernotready"
|]

-- | Nothing synced: btc is named with its store, whose chain changed
changedText :: Text
changedText =
  notSyncedAnswer
    [r|      "error": "The chain of btc changed during the sync: the store at http://127.0.0.1:1/btc/ no longer has the block it had at height 800002. What hw read could mix two states of the chain, so hw did not keep it. Run hw sync",
      "network": "btc",
      "reason": "servernotready"
|]

-- | Nothing synced: btc is named with its store, which no longer has the
-- payment that it listed
replacedText :: Text
replacedText =
  notSyncedAnswer
    [r|      "error": "The unconfirmed transactions of btc changed during the sync: the store at http://127.0.0.1:1/btc/ no longer has the transaction 73d619a7cd7c03ce17c9e22a6a7d2e5790a773f588c68e0f82290d8aa46e2480 that it listed. What hw read could mix two states of these transactions, so hw did not keep it. Run hw sync",
      "network": "btc",
      "reason": "servernotready"
|]

-- | Nothing synced: btc is named with its store, which is on another chain
otherChainText :: Text
otherChainText =
  notSyncedAnswer
    [r|      "error": "The store at http://127.0.0.1:1/btc/ is on another chain of btc than the wallet synced with: it does not have the block 0000000000000000000000000000000000000000000000000000000000000000 at height 799902, which is too deep for a reorganization to replace. hw did not sync btc with it. If the chain of this store is the right one, as after a test network was reset or when the server of the last sync was wrong, follow it with:\n  hw sync --network btc --new-chain",
      "network": "btc",
      "reason": "otherchain"
|]

-- | The answer of a sync of btc alone that synced nothing, with the row
-- of btc given, in a home that has portfolio0 of the test wallet
notSyncedAnswer :: Text -> Text
notSyncedAnswer btcRow =
  [r|{
  "contactsheld": [],
  "notserved": [],
  "notsynced": [
    {
|]
    <> btcRow
    <> [r|    }
  ],
  "syncres": [],
  "type": "sync",
  "wallets": [
    {
      "description": "",
      "fingerprint": "bc560f95",
      "portfolios": [
        {
          "active": true,
          "created": "2023-11-14T22:13:20Z",
          "description": "",
          "portfolio": 0
        }
      ],
      "wallet": 0
    }
  ]
}
|]

argumentsText :: Text
argumentsText =
  [r|{
  "error": "--new-chain goes with --network: it follows the new chain of the store of one network",
  "type": "error"
}
|]

noPortfoliosText :: Text
noPortfoliosText =
  [r|{
  "portfolios": [],
  "type": "portfolios"
}
|]

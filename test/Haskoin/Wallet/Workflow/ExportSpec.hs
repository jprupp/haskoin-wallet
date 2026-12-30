{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | exportjournal and exportsheet while a portfolio must sync first. Their
-- files go to an accountant, who cannot see that a transaction is missing,
-- so hw refuses them as it refuses a statement of report. The two commands
-- have the same rules, and each has its own sentences.
--
-- What the files hold is in "Haskoin.Wallet.Workflow.OutputSpec", with the
-- journal that hw keeps by itself, which is never refused.
module Haskoin.Wallet.Workflow.ExportSpec (spec) where

import Data.IORef (writeIORef)
import Data.Text (Text)
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.TestUtils (externalAddr)
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  describe "The journal of exportjournal, when a portfolio is behind" $
    exportSpec
      "exportjournal"
      Sentences
        { neverSynced = "The addresses of portfolio1 on btc were never synced: the journal could miss their transactions. Run hw sync first",
          stale = "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the journal would count blocks that the chain may have replaced. Run hw sync first",
          stoppedUnder = "The last sync of portfolio1 on btc stopped at block 800000, and the journal counts a transaction of block 800001: it could miss transactions. Run hw sync first",
          transferNotRead = "The transaction def7e21b on btc has an address of portfolio1, which the last sync of portfolio1 did not count as its own: the journal would count it as an address of somebody else. Run hw sync first",
          transferToLater = "The transaction 6b7eadc7 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the journal would count it as an address of somebody else. Run hw sync first",
          paymentToOwnLater = "The transaction 9fd654b3 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the journal would count it as an address of somebody else. Run hw sync first"
        }
  describe "The spreadsheet of exportsheet, when a portfolio is behind" $
    exportSpec
      "exportsheet"
      Sentences
        { neverSynced = "The addresses of portfolio1 on btc were never synced: the spreadsheet could miss their transactions. Run hw sync first",
          stale = "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the spreadsheet would count blocks that the chain may have replaced. Run hw sync first",
          stoppedUnder = "The last sync of portfolio1 on btc stopped at block 800000, and the spreadsheet counts a transaction of block 800001: it could miss transactions. Run hw sync first",
          transferNotRead = "The transaction def7e21b on btc has an address of portfolio1, which the last sync of portfolio1 did not count as its own: the spreadsheet would count it as an address of somebody else. Run hw sync first",
          transferToLater = "The transaction 6b7eadc7 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the spreadsheet would count it as an address of somebody else. Run hw sync first",
          paymentToOwnLater = "The transaction 9fd654b3 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the spreadsheet would count it as an address of somebody else. Run hw sync first"
        }

-- | What a command says when it refuses its file, for each of the rules
data Sentences = Sentences
  { neverSynced :: !Text,
    stale :: !Text,
    stoppedUnder :: !Text,
    transferNotRead :: !Text,
    transferToLater :: !Text,
    paymentToOwnLater :: !Text
  }

-- | The rules of an export, given its command and its sentences. In the
-- chain of these tests, portfolio0 received 50000 in the block 800000 and
-- paid 40000 to portfolio1 in the block 800001.
exportSpec :: String -> Sentences -> Spec
exportSpec command sentences = do
  let isRefused home options sentence = do
        let file = home </> "export"
        run <- hw home ([command, file] <> options) []
        run.runExit `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence sentence
        doesFileExist file `shouldReturn` False
      isMade home = do
        let file = home </> "export"
        run <- hw home [command, file] []
        run.runExit `shouldBe` ExitSuccess
        doesFileExist file `shouldReturn` True

  -- portfolio0 synced. portfolio1 was created after that sync, and has a
  -- receiving address on btc.
  it "is refused when a portfolio has an address on a network and never synced there, beside a portfolio that did, and is not written" $
    withChain paidToPortfolio1Chain $ \home _ -> do
      synced home
      portfolio1WithAddress home
      isRefused home [] sentences.neverSynced

  -- One sync brought both portfolios to the block 800002. The block of
  -- portfolio1 is stale here, as a later sync of portfolio0 alone leaves
  -- it after the chain replaced that block.
  it "is refused when the last sync of a portfolio reached a block that the chain replaced since, and is not written" $
    withChain paidToPortfolio1Chain $ \home _ -> do
      syncedTwoPortfolios home
      portfolio1Stale home
      isRefused home [] sentences.stale

  -- The last sync of portfolio0 reached the block 800003. That of
  -- portfolio1 stopped at the block 800000 here, under the block of the
  -- payment that it received.
  it "is refused when a transaction is in a block above the block the last sync of a portfolio stopped at, and is not written" $
    withChain paidToPortfolio1Chain $ \home chain -> do
      portfolio1LeftOut home chain
      portfolio1StoppedAt800000 home
      isRefused home [] sentences.stoppedUnder

  -- The payment from portfolio0 to portfolio1 waits for a confirmation.
  -- The store fails when the next sync asks about the address of
  -- portfolio1, after it read portfolio0: portfolio0 then has the payment,
  -- and portfolio1 does not.
  it "is refused when a portfolio has not read an unconfirmed payment that another portfolio made to it, and is not written" $
    withChainFailingAt "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo" receivedChain $ \home chain failAtPortfolio1 -> do
      syncedTwoPortfolios home
      writeIORef chain transferWaitsChain
      failAtPortfolio1
      failed <- hw home ["sync"] []
      failed.runExit `shouldBe` ExitFailure 1
      isRefused home [] sentences.transferNotRead

  -- Both portfolios reached the block 800002. The payment is in the block
  -- 800001, and the address of portfolio0 was given out after that sync.
  it "is refused when a portfolio paid an address that another portfolio gave out after its last sync, and is not written" $
    withChain (chainPaidByPortfolio1 transferToLaterAddress) $ \home _ -> do
      addressGivenOutAfterSync home
      isRefused home [] sentences.transferToLater

  -- The payment has no tag, and no contact has one
  it "is refused for that address in the same words with --untagged, and with a tag that the payment does not have" $
    withChain (chainPaidByPortfolio1 transferToLaterAddress) $ \home _ -> do
      addressGivenOutAfterSync home
      _ <- answer home ["tag", textOf (externalAddr 0), "rent"] []
      isRefused home ["--untagged"] sentences.transferToLater
      isRefused home ["--tag", "rent"] sentences.transferToLater

  it "is refused when a portfolio paid an address of its own that it gave out after its last sync, and is not written" $
    withChain (Chain 800002 [(payment, Just 800000), (paymentToOwnLaterAddress, Just 800001)]) $ \home _ -> do
      ownAddressGivenOutAfterSync home
      isRefused home [] sentences.paymentToOwnLater

  it "is made once a sync has read the payment for the address given out later" $
    withChain (chainPaidByPortfolio1 transferToLaterAddress) $ \home _ -> do
      addressGivenOutAfterSync home
      _ <- answer home ["sync"] []
      isMade home

  it "is made once a sync has read the payment of a portfolio for its own address given out later" $
    withChain (Chain 800002 [(payment, Just 800000), (paymentToOwnLaterAddress, Just 800001)]) $ \home _ -> do
      ownAddressGivenOutAfterSync home
      _ <- answer home ["sync"] []
      isMade home

  it "is made when both portfolios of an unconfirmed payment between them have read it" $
    withChain transferWaitsChain $ \home _ -> do
      syncedTwoPortfolios home
      isMade home

  -- The payment has the tag business in portfolio0, which is up to date.
  -- The payment that portfolio0 received has no tag.
  it "is refused in the same words with --tag and with --untagged, and is not written" $
    withChain paidToPortfolio1Chain $ \home _ -> do
      syncedTwoPortfolios home
      _ <- answer home ["tag", txidArg paymentToPortfolio1, "business"] []
      portfolio1Stale home
      isRefused home ["--tag", "business"] sentences.stale
      isRefused home ["--untagged"] sentences.stale

  it "is made after the sync that the refusal asks for" $
    withChain paidToPortfolio1Chain $ \home chain -> do
      portfolio1LeftOut home chain
      portfolio1StoppedAt800000 home
      isRefused home [] sentences.stoppedUnder
      _ <- answer home ["sync"] []
      isMade home

  -- The last sync of portfolio0 reached the block 800003, and that of
  -- portfolio1 the block 800002. The last transaction is in the block
  -- 800001, which both know.
  it "is made when a portfolio is behind another and no transaction is in a block above its own" $
    withChain paidToPortfolio1Chain $ \home chain -> do
      portfolio1LeftOut home chain
      isMade home

  it "is made on a computer that never synced, though each portfolio has an address" $
    withHome $ \home -> do
      newTestPortfolio home
      _ <- answer home ["receive"] []
      portfolio1WithAddress home
      isMade home

  -- portfolio0 synced on every network. portfolio1 has an address on bch
  -- alone and never synced. bch is then hidden, and the file leaves it out.
  it "is made when the portfolio that must sync first is behind on a hidden network alone" $
    withChain paidChain $ \home _ -> do
      synced home
      newTestPortfolio home
      switchTo home 0 1
      _ <- answer home ["receive", "--network", "bch"] []
      setShownNetworks home ["btc"]
      isMade home
  where
    -- portfolio0 received 50000 in the block 800000
    receivedChain = Chain 800002 [(payment, Just 800000)]
    -- It then paid 40000 to portfolio1, and no block has the payment yet
    transferWaitsChain = Chain 800002 [(payment, Just 800000), (paymentToPortfolio1, Nothing)]

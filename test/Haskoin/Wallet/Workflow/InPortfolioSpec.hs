{-# LANGUAGE OverloadedStrings #-}

-- | A command in the portfolio that a program names. A program such as
-- the desktop app runs hw beside a terminal, and the two share the
-- active portfolio: a switch in one changes where the commands of the
-- other work, and a payment then spends the coins of the wrong
-- portfolio. So a program names the portfolio of each command with
-- --in-wallet and --in-portfolio, the fingerprint and the index that
-- portfolios --json gives. The portfolio named takes the place of the
-- active one in the whole command. The command works there or refuses,
-- with nothing changed, and it neither reads nor changes the active
-- portfolio.
--
-- In each test another program switched to another portfolio before the
-- command: portfolio1 is the active one when a command names
-- portfolio0, unless the test says otherwise.
--
-- What the command line reads of the two options, and the command lines
-- it refuses, are in "Haskoin.Wallet.Cli.ParserSpec". The whole text of
-- an answer with each of the two reasons is in
-- "Haskoin.Wallet.Workflow.JsonReasonSpec".
module Haskoin.Wallet.Workflow.InPortfolioSpec (spec) where

import Control.Monad (forM_)
import Data.IORef (IORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Haskoin
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Database.Account (PortfolioView (..))
import Haskoin.Wallet.Database.Coin (CoinLock (..))
import Haskoin.Wallet.Database.Portfolio (PortfolioRef (..))
import Haskoin.Wallet.Database.TxInfo (TxType (..))
import Haskoin.Wallet.Failure (FailureKind (..), Reason (..))
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  worksInNamedSpec
  behindSpec
  listsNamedSpec
  labelLeftOutSpec
  notInNamedSpec
  transferSpec
  broadcastSpec
  pendingTxsSpec
  sweepSpec
  coverageSpec
  unknownPortfolioSpec
  waitingSpec

-- portfolio0 holds two coins of 50000 at its first receiving address,
-- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, and portfolio1 a coin of 30000 at
-- its own, 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo
worksInNamedSpec :: Spec
worksInNamedSpec =
  describe "A command with the options of portfolio0, while portfolio1 is the active one" $ do
    it "receive gives out the next address of portfolio0" $
      bothPaid $ \home _ ->
        (addressesOf <$> hwJson home (["receive"] <> inPortfolio0) [])
          `shouldReturn` Right [("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "")]

    -- 50000 - 20000 - 2260 of fee (226 bytes × 10) = 27740 of change
    it "preparetx spends a coin of portfolio0, and keeps the change there" $
      bothPaid $ \home _ -> do
        prepared <- hwJson home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] <> inPortfolio0) []
        placeOf prepared `shouldBe` Right mainPlace
        tx <- txOf prepared
        (spentFromWallet tx, paidToWallet tx)
          `shouldBe` (Map.fromList [(externalAddr 0, 50000)], Map.fromList [(internalAddr 0, 27740)])

    -- The path names the first receiving address of portfolio0
    it "label with a path labels the address of portfolio0" $
      bothPaid $ \home _ ->
        (addressesOf <$> hwJson home (["label", "bip44/0/0", "Rent"] <> inPortfolio0) [])
          `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent")]

    -- The coin of block 800001 has 2 confirmations at block 800002
    it "lockcoin locks a coin of portfolio0" $
      bothPaid $ \home _ ->
        (coinsShown <$> hwJson home (["lockcoin", coinArg payment 0] <> inPortfolio0) [])
          `shouldReturn` Right [(OutPoint (txHash payment) 0, 50000, 2, Just LockedByUser, False)]

    -- The signature is the one of the key of 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
    it "signmsg with a path signs with the key of portfolio0" $
      bothPaid $ \home _ ->
        hwJson home (["signmsg", "bip44/0/0", "hello"] <> inPortfolio0) seedOnce
          `shouldReturn` ResponseSignMsg "hello" helloSignature "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"

    -- Each portfolio has an address with the tag, which is of the whole
    -- database: the payment spends from the address of portfolio0 alone
    it "preparetx with --spend-from-tag spends the coins of portfolio0 that have the tag" $
      bothPaid $ \home _ -> do
        _ <- answer home ["tag", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "savings"] []
        _ <- answer home (["tag", "bip44/0/0", "savings"] <> inPortfolio0) []
        prepared <- hwJson home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from-tag", "savings", "--fee-rate", "10"] <> inPortfolio0) []
        placeOf prepared `shouldBe` Right mainPlace
        (Map.keys . spentFromWallet <$> txOf prepared) `shouldReturn` [externalAddr 0]

    it "checkmnemonic checks the mnemonic against portfolio0" $
      bothPaid $ \home _ ->
        (checkedOf <$> hwJson home (["checkmnemonic"] <> inPortfolio0) seedOnce)
          `shouldReturn` Right (True, "The mnemonic and passphrase matched portfolio0 of wallet0")

    it "show with a path shows the address of portfolio0" $
      bothPaid $ \home _ ->
        (addressesOf <$> hwJson home (["show", "bip44/0/0"] <> inPortfolio0) [])
          `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "")]

    -- The answer has the view of a portfolio, whose flag "active" marks
    -- where the command worked
    it "label portfolio describes portfolio0, and marks it as the portfolio of the command" $
      bothPaid $ \home _ -> do
        labelled <- hwJson home (["label", "portfolio", "Savings"] <> inPortfolio0) []
        (fmap (\view -> (viewRef view, viewDescription view, viewActive view)) <$> portfolioViewsOf labelled)
          `shouldBe` Right [(PortfolioRef 0 0, "Savings", True)]

    it "label portfolio leaves portfolio1 the active one, as portfolios marks it" $
      bothPaid $ \home _ -> do
        activeBefore <- activePortfolioIn home
        _ <- answer home (["label", "portfolio", "Savings"] <> inPortfolio0) []
        activeAfter <- activePortfolioIn home
        (activeBefore, activeAfter) `shouldBe` (Right [PortfolioRef 0 1], Right [PortfolioRef 0 1])

    -- The payment spends the coin of block 800000 of portfolio0, and the
    -- coin of block 800001 is the one locked. The labels of portfolio1
    -- are those of its addresses, which addresses lists.
    it "leaves the addresses, the pending transactions, the coins and the labels of portfolio1 as they were, and portfolio1 active" $
      bothPaid $ \home _ -> do
        let ofPortfolio1 = mapM (jsonText home . (<> inPortfolio1)) [["addresses"], ["pendingtxs"], ["coins"]]
        asBefore <- ofPortfolio1
        _ <- answer home (["receive"] <> inPortfolio0) []
        _ <- answer home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg twoPortfoliosTx 0, "--fee-rate", "10"] <> inPortfolio0) []
        _ <- answer home (["label", "bip44/0/0", "Rent"] <> inPortfolio0) []
        _ <- answer home (["lockcoin", coinArg payment 0] <> inPortfolio0) []
        _ <- answer home (["signmsg", "bip44/0/0", "hello"] <> inPortfolio0) seedOnce
        ofPortfolio1 `shouldReturn` asBefore
        activePortfolioIn home `shouldReturn` Right [PortfolioRef 0 1]

-- Another portfolio synced since the last sync of portfolio1, and no longer
-- found the block 800002, where that sync stopped, in the chain
behindSpec :: Spec
behindSpec =
  describe "The question about a portfolio that may be behind the chain" $ do
    it "is asked about the portfolio that the options name, while the active one is not behind" $
      bothPaid $ \home _ -> do
        portfolio1Stale home
        switchTo home 0 0
        run <- hw home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--json"] <> inPortfolio1) ["n"]
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "The chain may have replaced block 800002, where its last sync stopped.\n"

    it "is not asked when the active portfolio may be behind and the one that the options name is not" $
      bothPaid $ \home _ -> do
        portfolio1Stale home
        run <- hw home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--json"] <> inPortfolio0) []
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldNotSatisfy` Text.isInfixOf "behind the chain"

listsNamedSpec :: Spec
listsNamedSpec =
  describe "A listing with the options of portfolio0, while portfolio1 is the active one" $ do
    it "addresses lists the addresses of portfolio0" $
      bothPaid $ \home _ ->
        (addressesOf <$> hwJson home (["addresses"] <> inPortfolio0) [])
          `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "")]

    it "coins lists the coins of portfolio0" $
      bothPaid $ \home _ -> do
        listed <- coinsShown <$> hwJson home (["coins"] <> inPortfolio0) []
        either expectationFailure (`shouldMatchList` [(OutPoint (txHash twoPortfoliosTx) 0, 50000, 3, Nothing, True), (OutPoint (txHash payment) 0, 50000, 2, Nothing, True)]) listed

    -- The newest first
    it "txs lists the history of portfolio0" $
      bothPaid $ \home _ ->
        (txsOf <$> hwJson home (["txs"] <> inPortfolio0) [])
          `shouldReturn` Right [(TxIncoming, 50000, Just 2), (TxIncoming, 50000, Just 3)]

-- The command advised must work in portfolio0 as the one typed. It has
-- --json too, since hw refuses the two options without it.
labelLeftOutSpec :: Spec
labelLeftOutSpec =
  describe "label without its label, with the options of portfolio0, while portfolio1 is the active one" $ do
    it "gives the command to type with the two options and --json, for a path, an address and a transaction" $
      bothPaid $ \home _ -> do
        let refusalOf word = errorOf <$> hwJson home (["label", word] <> inPortfolio0) []
        refusalOf "bip44/0/0"
          `shouldReturn` Right "bip44/0/0 reads as a path. To label it, give the label after it: hw label bip44/0/0 LABEL --json --in-wallet bc560f95 --in-portfolio 0"
        refusalOf "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"
          `shouldReturn` Right "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj reads as an address. To label it, give the label after it: hw label 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj LABEL --json --in-wallet bc560f95 --in-portfolio 0"
        refusalOf "61ecd188"
          `shouldReturn` Right "61ecd188 reads as the id of a transaction. To label it, give the label after it: hw label 61ecd188 LABEL --json --in-wallet bc560f95 --in-portfolio 0"

    it "gives the command to type with the --network and the --type typed too" $
      bothPaid $ \home _ ->
        (errorOf <$> hwJson home (["label", "/0/0", "--network", "btc", "--type", "bip44"] <> inPortfolio0) [])
          `shouldReturn` Right "/0/0 reads as a path. To label it, give the label after it: hw label /0/0 LABEL --network btc --type bip44 --json --in-wallet bc560f95 --in-portfolio 0"

    -- The command advised for bip44/0/0, word for word, but for the label.
    -- bip44/0/0 is 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj in portfolio0 and
    -- 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo in portfolio1.
    it "gives a command that labels the address of portfolio0, and leaves that of portfolio1 without a label" $
      bothPaid $ \home _ -> do
        let advised = ["label", "bip44/0/0", "Rent", "--json", "--in-wallet", "bc560f95", "--in-portfolio", "0"]
        labelled <- jsonOfRun advised =<< hw home advised []
        addressesOf labelled `shouldBe` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent")]
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "")]

    it "gives the command that describes with the two options and --json, after the word portfolio or wallet alone" $
      bothPaid $ \home _ -> do
        let refusalOf word = errorOf <$> hwJson home (["label", word] <> inPortfolio0) []
        refusalOf "portfolio"
          `shouldReturn` Right "label needs the description after portfolio: hw label portfolio DESCRIPTION --json --in-wallet bc560f95 --in-portfolio 0"
        refusalOf "wallet"
          `shouldReturn` Right "label needs the description after wallet: hw label wallet DESCRIPTION --json --in-wallet bc560f95 --in-portfolio 0"

    -- The word may be a description: the two commands that set it name
    -- portfolio0, and the sentence does not call it the active portfolio
    it "gives the two commands that describe with the two options and --json, after a word that label does not label" $
      bothPaid $ \home _ ->
        (errorOf <$> hwJson home (["label", "Savings"] <> inPortfolio0) [])
          `shouldReturn` Right "label needs what to label, then the label: hw label ADDRESS|TXID|PATH LABEL. To describe the portfolio that --in-wallet and --in-portfolio name, run: hw label portfolio Savings --json --in-wallet bc560f95 --in-portfolio 0. To describe its wallet, run: hw label wallet Savings --json --in-wallet bc560f95 --in-portfolio 0"

    it "gives the command that describes with the two options and --json, after the name of a portfolio or of a wallet with its index" $
      bothPaid $ \home _ -> do
        (errorOf <$> hwJson home (["label", "portfolio1", "Savings"] <> inPortfolio0) [])
          `shouldReturn` Right "label describes the portfolio that --in-wallet and --in-portfolio name, by the word portfolio alone: hw label portfolio Savings --json --in-wallet bc560f95 --in-portfolio 0"
        (errorOf <$> hwJson home (["label", "wallet0", "steel backup"] <> inPortfolio0) [])
          `shouldReturn` Right "label describes the wallet of the portfolio that --in-wallet and --in-portfolio name, by the word wallet alone: hw label wallet 'steel backup' --json --in-wallet bc560f95 --in-portfolio 0"

    -- The command advised for the word portfolio, word for word, but for
    -- the description
    it "gives a command that describes portfolio0, and leaves portfolio1 without a description" $
      bothPaid $ \home _ -> do
        let advised = ["label", "portfolio", "Savings", "--json", "--in-wallet", "bc560f95", "--in-portfolio", "0"]
        let descriptionsOf = fmap (map (\view -> (viewRef view, viewDescription view))) . portfolioViewsOf
        described <- jsonOfRun advised =<< hw home advised []
        descriptionsOf described `shouldBe` Right [(PortfolioRef 0 0, "Savings")]
        (descriptionsOf <$> hwJson home ["portfolios"] [])
          `shouldReturn` Right [(PortfolioRef 0 0, "Savings"), (PortfolioRef 0 1, "")]

    -- wallet0 is the test wallet, bc560f95, and wallet1 the second test
    -- wallet, 4435aa1c. The command is the one advised for the word wallet
    -- with the options of wallet1, word for word, but for the description.
    it "gives a command that describes the wallet named, and leaves the wallet of the active portfolio without a description" $
      withHome $ \home -> do
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        switchTo home 0 0
        (errorOf <$> hwJson home ["label", "wallet", "--in-wallet", "4435aa1c", "--in-portfolio", "0"] [])
          `shouldReturn` Right "label needs the description after wallet: hw label wallet DESCRIPTION --json --in-wallet 4435aa1c --in-portfolio 0"
        let advised = ["label", "wallet", "Family", "--json", "--in-wallet", "4435aa1c", "--in-portfolio", "0"]
        described <- jsonOfRun advised =<< hw home advised []
        walletDescriptionsOf described `shouldBe` Right [(PortfolioRef 1 0, "Family")]
        (walletDescriptionsOf <$> hwJson home ["portfolios"] [])
          `shouldReturn` Right [(PortfolioRef 0 0, ""), (PortfolioRef 1 0, "Family")]

-- The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo and the coin of 30000,
-- the second output of the payment to both, are of portfolio1 alone
notInNamedSpec :: Spec
notInNamedSpec =
  describe "A command with the options of portfolio0 that names something portfolio0 does not have" $ do
    it "preparetx refuses a --coin of portfolio1, with the reason notinportfolio" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg twoPortfoliosTx 1, "--fee-rate", "10"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The coin " <> Text.pack (coinArg twoPortfoliosTx 1) <> " is not in portfolio0 of wallet0: it is in portfolio1 of wallet0")

    it "preparetx refuses --spend-from an address of portfolio1" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "--fee-rate", "10"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not in portfolio0 of wallet0: it is in portfolio1 of wallet0")

    it "preparetx refuses --change-back to an address of portfolio1" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--change-back", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "--fee-rate", "10"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The change can only go back to an address of portfolio0 of wallet0 on btc, and 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not one")

    -- The tag is of the whole database, and only the address of
    -- portfolio1 has it
    it "preparetx refuses --spend-from-tag with a tag that no address of portfolio0 has" $
      bothPaid $ \home _ -> do
        _ <- answer home ["tag", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "savings"] []
        (failureOf <$> hwJson home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from-tag", "savings", "--fee-rate", "10"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "No address of portfolio0 of wallet0 has the tag savings")

    it "tag refuses an address of portfolio1" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["tag", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "savings"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not in portfolio0 of wallet0: it is in portfolio1 of wallet0")

    it "show refuses an address of portfolio1" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["show", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not in portfolio0 of wallet0: it is in portfolio1 of wallet0")

    it "show refuses a coin of portfolio1" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["show", coinArg twoPortfoliosTx 1] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The coin " <> Text.pack (coinArg twoPortfoliosTx 1) <> " is not in portfolio0 of wallet0: it is in portfolio1 of wallet0")

    it "label refuses an address of portfolio1" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["label", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "Rent"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not in portfolio0 of wallet0: it is in portfolio1 of wallet0")

    it "lockcoin refuses a coin of portfolio1" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["lockcoin", coinArg twoPortfoliosTx 1] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The coin " <> Text.pack (coinArg twoPortfoliosTx 1) <> " is not in portfolio0 of wallet0: it is in portfolio1 of wallet0")

    -- Nothing is typed: a command that asked for the mnemonic would
    -- answer that its input ended
    it "signmsg refuses an address of portfolio1, before it asks for the mnemonic" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["signmsg", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "hello"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not in portfolio0 of wallet0: it is in portfolio1 of wallet0")

    -- Without the options, label goes on to the address book, and names
    -- the contact again
    it "label refuses an address of the address book" $
      bothPaid $ \home _ -> do
        _ <- answer home ["newcontact", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord"] []
        (failureOf <$> hwJson home (["label", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Tenant"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not in portfolio0 of wallet0: it is a contact of the address book")

    it "label refuses an address that the wallet does not know" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["label", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Tenant"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not in portfolio0 of wallet0: the wallet has not generated it on this computer")

    -- The payment of block 800001 pays portfolio0 alone
    it "label refuses a transaction that the named portfolio does not hold, under the options of portfolio1" $
      bothPaid $ \home _ -> do
        switchTo home 0 0
        (failureOf <$> hwJson home (["label", txidArg payment, "Rent"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction " <> Text.pack (txidArg payment) <> " is not in portfolio1 of wallet0: it is in portfolio0 of wallet0")

    it "report refuses the confirmation of a payment that the named portfolio does not hold, and writes no file" $
      bothPaid $ \home _ -> do
        (failureOf <$> hwJson home (["report", home </> "receipt.pdf", "--payment", txidArg payment] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction " <> Text.pack (txidArg payment) <> " is not in portfolio1 of wallet0: it is in portfolio0 of wallet0")
        doesFileExist (home </> "receipt.pdf") `shouldReturn` False

    -- Another wallet made the payment of block 800001 to portfolio0
    it "bumpfee refuses a transaction that pays the named portfolio and spends none of its coins" $
      bothPaid $ \home _ ->
        (failureOf <$> hwJson home (["bumpfee", txidArg payment, "--fee-rate", "20"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction " <> Text.pack (txidArg payment) <> " is not in portfolio0 of wallet0: it pays that portfolio, and spends none of its coins")

    it "leaves the contact of the address book as it was" $
      bothPaid $ \home _ -> do
        _ <- answer home ["newcontact", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord"] []
        asBefore <- jsonText home ["contacts"]
        _ <- hwJson home (["label", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Tenant"] <> inPortfolio0) []
        jsonText home ["contacts"] `shouldReturn` asBefore

    it "changes nothing in either portfolio when it refuses" $
      bothPaid $ \home _ -> do
        let ofBoth =
              mapM
                (jsonText home)
                [listing <> options | listing <- [["addresses"], ["pendingtxs"], ["coins"], ["txs"]], options <- [inPortfolio0, inPortfolio1]]
        asBefore <- ofBoth
        _ <- hwJson home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg twoPortfoliosTx 1, "--fee-rate", "10"] <> inPortfolio0) []
        _ <- hwJson home (["label", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "Rent"] <> inPortfolio0) []
        _ <- hwJson home (["lockcoin", coinArg twoPortfoliosTx 1] <> inPortfolio0) []
        _ <- hwJson home (["signmsg", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "hello"] <> inPortfolio0) []
        _ <- hwJson home (["label", txidArg payment, "Rent"] <> inPortfolio1) []
        ofBoth `shouldReturn` asBefore
        activePortfolioIn home `shouldReturn` Right [PortfolioRef 0 1]

-- portfolio0 pays 20000 of its coin of 50000 to the first receiving
-- address of portfolio1, with 2260 of fee: both portfolios hold the
-- transaction, and portfolio0 is the one that pays. To view it, a
-- portfolio must hold it. To act on it, the portfolio must pay it.
transferSpec :: Spec
transferSpec =
  describe "A transfer from portfolio0 to portfolio1" $ do
    it "is signed by signtx with the options of portfolio0" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        signed <- hwJson home (["signtx", nosig] <> inPortfolio0) seedOnce
        placeOf signed `shouldBe` Right mainPlace
        (pendingState <$> txOf signed) `shouldReturn` Just (True, False)

    -- Nothing is typed: the refusal comes before the mnemonic
    it "is refused by signtx with the options of portfolio1, with the reason notinportfolio" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        (failureOf <$> hwJson home (["signtx", nosig] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is pending in portfolio0 of wallet0 on btc, not in portfolio1 of wallet0")

    it "is still not signed after signtx refused it" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        _ <- hwJson home (["signtx", nosig] <> inPortfolio1) seedOnce
        (fmap pendingState <$> pendingTxsWith home inPortfolio0) `shouldReturn` [Just (False, False)]

    it "is refused by broadcast with the options of portfolio1, once signed" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        _ <- answer home ["signtx", nosig] seedOnce
        (failureOf <$> hwJson home (["broadcast", nosig, "--yes"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is pending in portfolio0 of wallet0 on btc, not in portfolio1 of wallet0")

    it "is not sent by the broadcast that refused it: no server has it, and it is still pending, not sent" $
      withChain paidChain $ \home chain -> do
        nosig <- transferPrepared home
        _ <- answer home ["signtx", nosig] seedOnce
        _ <- hwJson home (["broadcast", nosig, "--yes"] <> inPortfolio1) []
        (inMempool <$> readIORef chain) `shouldReturn` []
        (fmap pendingState <$> pendingTxsWith home inPortfolio0) `shouldReturn` [Just (True, False)]

    it "is refused by deletetx with the options of portfolio1, and stays pending" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        (failureOf <$> hwJson home (["deletetx", nosig, "--yes"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is pending in portfolio0 of wallet0 on btc, not in portfolio1 of wallet0")
        (length <$> pendingTxsWith home inPortfolio0) `shouldReturn` 1

    it "is refused by exporttx with the options of portfolio1, which writes no file" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        (failureOf <$> hwJson home (["exporttx", nosig, home </> "transfer.psbt"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is pending in portfolio0 of wallet0 on btc, not in portfolio1 of wallet0")
        doesFileExist (home </> "transfer.psbt") `shouldReturn` False

    -- A pending transaction is of the portfolio that prepared it alone:
    -- the portfolio it will pay holds it once a sync finds it on the
    -- network
    it "is refused by show with the options of portfolio1 while it is pending: portfolio1 does not hold it yet" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        (failureOf <$> hwJson home (["show", nosig] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction " <> Text.pack nosig <> " is not in portfolio1 of wallet0: it is in portfolio0 of wallet0")

    -- The wallet deleted the transfer it held pending: importtx finds
    -- the portfolio of the file by itself, which is portfolio0
    it "is refused by importtx with the options of portfolio1, from its file" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        _ <- answer home ["exporttx", nosig, home </> "transfer.psbt"] []
        _ <- answer home ["deletetx", nosig, "--yes"] []
        (failureOf <$> hwJson home (["importtx", home </> "transfer.psbt"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is not in portfolio1 of wallet0: it spends from portfolio0 of wallet0 on btc")
        pendingTxsWith home inPortfolio0 `shouldReturn` []

    it "is refused by show with the options of portfolio1, from its file: a file is shown to the portfolio that would sign it" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        _ <- answer home ["exporttx", nosig, home </> "transfer.psbt"] []
        _ <- answer home ["deletetx", nosig, "--yes"] []
        (failureOf <$> hwJson home (["show", home </> "transfer.psbt"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is not in portfolio1 of wallet0: it spends from portfolio0 of wallet0 on btc")

    it "is shown by show with the options of portfolio0, from its file" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        _ <- answer home ["exporttx", nosig, home </> "transfer.psbt"] []
        _ <- answer home ["deletetx", nosig, "--yes"] []
        (placeOf <$> hwJson home (["show", home </> "transfer.psbt"] <> inPortfolio0) []) `shouldReturn` Right mainPlace

    it "is imported by importtx with the options of portfolio0, from its file" $
      withChain paidChain $ \home _ -> do
        nosig <- transferPrepared home
        _ <- answer home ["exporttx", nosig, home </> "transfer.psbt"] []
        _ <- answer home ["deletetx", nosig, "--yes"] []
        (placeOf <$> hwJson home (["importtx", home </> "transfer.psbt"] <> inPortfolio0) []) `shouldReturn` Right mainPlace

    -- portfolio1 receives 20000
    it "is shown by show with the options of portfolio1 as portfolio1 sees it, and no other view" $
      withChain paidChain $ \home _ -> do
        txid <- transferSent home
        (heldTxsOf <$> hwJson home (["show", txid] <> inPortfolio1) []) `shouldReturn` Right [(portfolio1Place, 20000)]

    -- portfolio0 pays 20000 and 2260 of fee
    it "is shown by show with the options of portfolio0 as portfolio0 sees it, and no other view" $
      withChain paidChain $ \home _ -> do
        txid <- transferSent home
        (heldTxsOf <$> hwJson home (["show", txid] <> inPortfolio0) []) `shouldReturn` Right [(mainPlace, -22260)]

    it "is shown by show without the options as each of the two portfolios sees it" $
      withChain paidChain $ \home _ -> do
        txid <- transferSent home
        views <- heldTxsOf <$> hwJson home ["show", txid] []
        either expectationFailure (`shouldMatchList` [(mainPlace, -22260), (portfolio1Place, 20000)]) views

    -- The label of a transaction is of the whole wallet
    it "is labelled by label with the options of portfolio1, which answers with the view of portfolio1" $
      withChain paidChain $ \home _ -> do
        txid <- transferSent home
        (labelledOf <$> hwJson home (["label", txid, "To savings"] <> inPortfolio1) []) `shouldReturn` Right [(portfolio1Place, "To savings")]

    it "has the label that portfolio1 gave it in the history of portfolio0 too" $
      withChain paidChain $ \home _ -> do
        txid <- transferSent home
        _ <- answer home (["label", txid, "To savings"] <> inPortfolio1) []
        (fmap (lookup txid) . historyLabels <$> hwJson home (["txs"] <> inPortfolio0) []) `shouldReturn` Right (Just "To savings")

    it "is refused by bumpfee with the options of portfolio1, with the reason notinportfolio" $
      withChain paidChain $ \home _ -> do
        txid <- transferSent home
        (failureOf <$> hwJson home (["bumpfee", txid, "--fee-rate", "20"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction " <> Text.pack txid <> " is not in portfolio1 of wallet0: it spends from portfolio0 of wallet0 on btc")

    it "has no replacement pending after bumpfee refused it" $
      withChain paidChain $ \home _ -> do
        txid <- transferSent home
        _ <- hwJson home (["bumpfee", txid, "--fee-rate", "20"] <> inPortfolio1) []
        forM_ [inPortfolio0, inPortfolio1] $ \options -> pendingTxsWith home options `shouldReturn` []

    -- 226 bytes × 20 = 4520 of fee
    it "is replaced by bumpfee with the options of portfolio0" $
      withChain paidChain $ \home _ -> do
        txid <- transferSent home
        bumped <- hwJson home (["bumpfee", txid, "--fee-rate", "20"] <> inPortfolio0) []
        placeOf bumped `shouldBe` Right mainPlace
        (feeOf <$> txOf bumped) `shouldReturn` 4520

-- A program that names a portfolio sends for that portfolio alone:
-- broadcast refuses before a pending copy is replaced and before a
-- server is asked
broadcastSpec :: Spec
broadcastSpec =
  describe "broadcast of a signed file, with the options of a portfolio that does not pay the transaction" $ do
    -- portfolio0 holds the payment pending, not signed. A signer signed
    -- its file.
    it "refuses a payment that portfolio0 holds pending, under the options of portfolio1" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        file <- signedFileOfPending signer online
        (failureOf <$> hwJson online (["broadcast", "--input", file, "--yes"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is pending in portfolio0 of wallet0 on btc, not in portfolio1 of wallet0")

    it "keeps the copy that portfolio0 holds as it was, not signed, and hands nothing to the server" $
      withHome $ \signer -> withChain paidChain $ \online chain -> do
        file <- signedFileOfPending signer online
        _ <- hwJson online (["broadcast", "--input", file, "--yes"] <> inPortfolio1) []
        (fmap pendingState <$> pendingTxsWith online inPortfolio0) `shouldReturn` [Just (False, False)]
        (inMempool <$> readIORef chain) `shouldReturn` []

    -- Another computer made and signed the payment of the file, which
    -- spends the coin of portfolio0. This wallet does not hold it pending.
    it "refuses a payment of portfolio0 that the wallet does not hold, under the options of portfolio1" $
      withChain paidChain $ \maker _ -> withChain paidChain $ \home chain -> do
        file <- signedFileFrom maker
        syncedTwoPortfolios home
        switchTo home 0 1
        (failureOf <$> hwJson home (["broadcast", "--input", file, "--yes"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is not in portfolio1 of wallet0: it spends from portfolio0 of wallet0 on btc")
        (inMempool <$> readIORef chain) `shouldReturn` []

    -- portfolio0 sent the payment, and the sync that follows a sending
    -- saw it on the network: it is in the history of portfolio0 alone
    it "refuses the file of a payment that is in the history of portfolio0 alone, under the options of portfolio1" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        txid <- txidOf =<< txOf =<< answer home ["signtx", nosig] seedOnce
        _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
        _ <- answer home ["broadcast", nosig, "--yes"] []
        (failureOf <$> hwJson home (["broadcast", "--input", home </> "signed.psbt", "--yes"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction " <> Text.pack (shortOf txid) <> " is not in portfolio1 of wallet0: it is in portfolio0 of wallet0")

    -- The home has the second test wallet alone, 4435aa1c, and the
    -- payment of the file spends a coin of the first. Without the
    -- options, broadcast sends it as a transaction of somebody else.
    it "refuses a valid file that no portfolio of the wallet pays, and hands nothing to the server" $
      withHome $ \home -> withChain paidChain $ \maker chain -> do
        file <- signedFileFrom maker
        newPortfolioOf home testMnemonic2
        onStoreOf maker home
        (failureOf <$> hwJson home ["broadcast", "--input", file, "--yes", "--in-wallet", "4435aa1c", "--in-portfolio", "0"] [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is not in portfolio0 of wallet0: it involves no portfolio of this wallet")
        (inMempool <$> readIORef chain) `shouldReturn` []

    -- The home has no server that answers: a command that asked one
    -- would fail with what it found there
    it "refuses such a file before it asks a server" $
      withHome $ \home -> withChain paidChain $ \maker _ -> do
        file <- signedFileFrom maker
        newPortfolioOf home testMnemonic2
        (failureOf <$> hwJson home ["broadcast", "--input", file, "--yes", "--in-wallet", "4435aa1c", "--in-portfolio", "0"] [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is not in portfolio0 of wallet0: it involves no portfolio of this wallet")
  where
    -- The payment of 20000 of portfolio0 of the test wallet, made and
    -- signed in a home that then writes it to a file: the path of the
    -- file
    signedFileFrom maker = do
      nosig <- paymentSigned maker
      _ <- answer maker ["exporttx", nosig, maker </> "signed.psbt"] []
      return (maker </> "signed.psbt")
    -- portfolio0 of the online computer prepares the payment of 20000 in
    -- a file, and a signer that has portfolio0 signs the file: the path
    -- of the signed file
    signedFileOfPending signer online = do
      syncedTwoPortfolios online
      _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
      newTestPortfolio signer
      _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
      switchTo online 0 1
      return (signer </> "signed.psbt")

-- portfolio0 holds five pending payments and portfolio1 one, of its coin
-- of 25000, the last one made. portfolio0 is the active one.
pendingTxsSpec :: Spec
pendingTxsSpec =
  describe "pendingtxs with the options of a portfolio" $ do
    -- 24000 paid and 1000 of fee
    it "lists the pending transactions of portfolio1 alone, while portfolio0 is the active one" $
      withChain pendingChain $ \home _ -> do
        pendingPayments home
        (txsOf <$> hwJson home (["pendingtxs"] <> inPortfolio1) []) `shouldReturn` Right [(TxOutgoing, -25000, Nothing)]

    -- Each pays what it sends and its fee: 20000 + 1000, 15000 + 1000,
    -- 10000 + 1000, 12000 + 1000, and 10000 + 3000
    it "lists the pending transactions of portfolio0 alone, while portfolio1 is the active one" $
      withChain pendingChain $ \home _ -> do
        pendingPayments home
        switchTo home 0 1
        listed <- txsOf <$> hwJson home (["pendingtxs"] <> inPortfolio0) []
        either expectationFailure (`shouldMatchList` fivePayments) listed

    -- The newest pending transaction of the wallet is the one of
    -- portfolio1: a limit taken before the portfolio would list nothing
    it "takes the portfolio before the limit of --max" $
      withChain pendingChain $ \home _ -> do
        pendingPayments home
        (length <$> pendingTxsWith home (["--max", "2"] <> inPortfolio0)) `shouldReturn` 2

    -- Pages of two: two, two and one
    it "lists the five pending transactions of portfolio0 over three pages, with --max and --after" $
      withChain pendingChain $ \home _ -> do
        pendingPayments home
        first <- pendingTxsWith home (["--max", "2"] <> inPortfolio0)
        afterFirst <- nosigOf (last first)
        second <- pendingTxsWith home (["--max", "2", "--after", afterFirst] <> inPortfolio0)
        afterSecond <- nosigOf (last second)
        third <- pendingTxsWith home (["--max", "2", "--after", afterSecond] <> inPortfolio0)
        (length <$> [first, second, third]) `shouldBe` [2, 2, 1]
        (txRow <$> first <> second <> third) `shouldMatchList` fivePayments

    -- portfolio0 prepared a payment on btc, and has none on bch
    it "lists those of the network --network names, in the named portfolio" $
      bothPaid $ \home _ -> do
        _ <- answer home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] <> inPortfolio0) []
        ofBtc <- pendingTxsWith home (["--network", "btc"] <> inPortfolio0)
        ofBch <- pendingTxsWith home (["--network", "bch"] <> inPortfolio0)
        (length ofBtc, length ofBch) `shouldBe` (1, 0)

    it "answers with an empty list for a portfolio that has no pending transaction" $
      bothPaid $ \home _ ->
        (txsOf <$> hwJson home (["pendingtxs"] <> inPortfolio0) []) `shouldReturn` Right []
  where
    fivePayments = [(TxOutgoing, -21000, Nothing), (TxOutgoing, -16000, Nothing), (TxOutgoing, -13000, Nothing), (TxOutgoing, -13000, Nothing), (TxOutgoing, -11000, Nothing)]

-- The key of the file holds a coin of 30000 outside the wallet. A sweep
-- is of the portfolio of its destination: one input and one output make
-- 192 bytes, 1920 of fee at 10 satoshis a byte, and 28080 are left.
sweepSpec :: Spec
sweepSpec =
  describe "A sweep with the options of a portfolio" $ do
    it "is prepared in portfolio0 when it pays an address of portfolio0, while portfolio1 is the active one" $
      withChain oldKeyChain $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        keys <- writeKeyFile home
        prepared <- hwJson home (["preparesweep", "--key-file", keys, "--sweep-to", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--fee-rate", "10"] <> inPortfolio0) []
        placeOf prepared `shouldBe` Right mainPlace
        (paidToWallet <$> txOf prepared) `shouldReturn` Map.fromList [(externalAddr 0, 28080)]

    -- 10000 go to portfolio0, and the rest to portfolio1, at
    -- 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo. One input and two outputs make
    -- 226 bytes, 2260 of fee at 10 satoshis a byte:
    -- 30000 - 10000 - 2260 = 17740
    it "pays an address of another portfolio too, when one destination is an address of portfolio0" $
      withChain oldKeyChain $ \home _ -> do
        syncedTwoPortfolios home
        keys <- writeKeyFile home
        prepared <- hwJson home (["preparesweep", "--key-file", keys, "--sweep-to", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj:0.0001", "--sweep-to", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "--fee-rate", "10"] <> inPortfolio0) []
        placeOf prepared `shouldBe` Right mainPlace
        ((\info -> (paidToWallet info, paidToOthers info)) <$> txOf prepared)
          `shouldReturn` (Map.fromList [(externalAddr 0, 10000)], Map.fromList [(account1Addr, 17740)])

    it "is refused with the reason notinportfolio when it pays an address of another portfolio" $
      withChain oldKeyChain $ \home _ -> do
        syncedTwoPortfolios home
        keys <- writeKeyFile home
        (failureOf <$> hwJson home (["preparesweep", "--key-file", keys, "--sweep-to", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--fee-rate", "10"] <> inPortfolio1) [])
          `shouldReturn` Right (Because NotInPortfolio, "The destinations of the sweep are in portfolio0 of wallet0 on btc, not in portfolio1 of wallet0")

    -- The home that prepared and signed the sweep holds it pending.
    -- Another home has the same wallet and no pending copy: there, the
    -- sweep only pays portfolio0, whose coins it does not spend.
    it "is not sent from its signed file by a database that does not hold it pending: it spends no coin of portfolio0" $
      withChain oldKeyChain $ \maker _ -> withChain oldKeyChain $ \home chain -> do
        syncedTwoPortfolios maker
        keys <- writeKeyFile maker
        nosig <- nosigOf =<< txOf =<< hwJson maker (["preparesweep", "--key-file", keys, "--sweep-to", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--fee-rate", "10"] <> inPortfolio0) []
        _ <- answer maker ["signsweep", nosig, "--key-file", keys] []
        _ <- answer maker ["exporttx", nosig, maker </> "signed.psbt"] []
        syncedTwoPortfolios home
        (failureOf <$> hwJson home (["broadcast", "--input", maker </> "signed.psbt", "--yes"] <> inPortfolio0) [])
          `shouldReturn` Right (Because NotInPortfolio, "The transaction is not in portfolio0 of wallet0: it pays that portfolio, and spends none of its coins")
        (inMempool <$> readIORef chain) `shouldReturn` []

-- The portfolio named is all that the file covers
coverageSpec :: Spec
coverageSpec =
  describe "exportwallet with the options of portfolio0" $
    it "writes the file of portfolio0 alone, the one that --wallet 0 --portfolio 0 writes" $
      bothPaid $ \home _ -> do
        _ <- answer home (["exportwallet", home </> "named.jsonl"] <> inPortfolio0) []
        _ <- answer home ["exportwallet", home </> "narrowed.jsonl", "--wallet", "0", "--portfolio", "0"] []
        ofNamed <- Text.IO.readFile (home </> "named.jsonl")
        narrowed <- Text.IO.readFile (home </> "narrowed.jsonl")
        ofNamed `shouldBe` narrowed

unknownPortfolioSpec :: Spec
unknownPortfolioSpec =
  describe "A command with the options of a portfolio that the database does not have" $ do
    -- The test wallet, bc560f95, was wallet0. The second test wallet,
    -- 4435aa1c, is wallet0 now: an index would name it in the place of
    -- the wallet that is gone.
    it "refuses with the reason unknownportfolio when the wallet was deleted and another wallet took its index" $
      withHome $ \home -> do
        replacedWallet home
        (failureOf <$> hwJson home (["receive"] <> inPortfolio0) [])
          `shouldReturn` Right (Because UnknownPortfolio, "The database has no wallet with the fingerprint bc560f95: portfolios lists the wallets")

    it "gives out no address of the wallet that took the index" $
      withHome $ \home -> do
        replacedWallet home
        _ <- hwJson home (["receive"] <> inPortfolio0) []
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right []

    it "refuses with the reason unknownportfolio when the wallet has no portfolio with the index" $
      withHome $ \home -> do
        newTestPortfolio home
        (failureOf <$> hwJson home ["receive", "--in-wallet", "bc560f95", "--in-portfolio", "1"] [])
          `shouldReturn` Right (Because UnknownPortfolio, "The wallet bc560f95, wallet0, has no portfolio1: portfolios lists the portfolios")
  where
    replacedWallet home = do
      newTestPortfolio home
      _ <- answer home ["deletewallet", "0", "--yes"] []
      newPortfolioOf home testMnemonic2

-- The payment of portfolio0 waits at the sync that follows its sending:
-- the store keeps the question about the balances. A command of hw holds
-- the database until it ends, so the switch of another program is
-- refused meanwhile.
waitingSpec :: Spec
waitingSpec =
  describe "A payment with the options of portfolio0 that waits for its server" $ do
    it "ends in portfolio0, though another program tries to switch meanwhile" $
      waitingPayment $ \home paid -> do
        _ <- hwJson home ["switch", "0", "--wallet", "0"] []
        sent <- paid
        placeOf sent `shouldBe` Right mainPlace

    it "leaves portfolio1 the active one, as it was before the payment" $
      waitingPayment $ \home paid -> do
        _ <- paid
        activePortfolioIn home `shouldReturn` Right [PortfolioRef 0 1]

    it "has the switch that comes meanwhile refused, with the reason databasebusy" $
      waitingPayment $ \home paid -> do
        switched <- hwJson home ["switch", "0", "--wallet", "0"] []
        _ <- paid
        failureOf switched `shouldBe` Right (Because DatabaseBusy, "The database is in use by another hw command; try again when it has finished")
  where
    -- A home with the two portfolios synced and portfolio1 active, while
    -- a payment of portfolio0 waits for its store. The test gets the
    -- action that lets the store answer and gives the answer of the
    -- payment.
    waitingPayment :: (FilePath -> IO Response -> IO a) -> IO a
    waitingPayment test =
      withChainAskedForBalancesLater paidChain $ \home _ keepNow asked answerNow -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        keepNow
        let paying = ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--json"] <> inPortfolio0
        whileHwWaits home paying seedOnce asked $ \paymentEnd ->
          test home (answerNow >> paymentEnd >>= jsonOfRun paying)

-- | A home with portfolio0 and portfolio1 of the test wallet, synced with
-- 'bothPaidChain', where another program then switched to portfolio1:
-- portfolio1 is the active portfolio
bothPaid :: (FilePath -> IORef Chain -> IO a) -> IO a
bothPaid test =
  withChain bothPaidChain $ \home chain -> do
    syncedTwoPortfolios home
    switchTo home 0 1
    test home chain

-- | A chain that pays both portfolios in block 800000, 50000 to the
-- first receiving address of portfolio0 and 30000 to that of portfolio1
-- ('twoPortfoliosTx'), and portfolio0 again in block 800001, 50000 at the
-- same address ('payment')
bothPaidChain :: Chain
bothPaidChain = Chain 800002 [(twoPortfoliosTx, Just 800000), (payment, Just 800001)]

-- | A home on the paid chain with the two portfolios synced, where
-- portfolio0 prepared a transfer of 20000 to the first receiving address
-- of portfolio1, at 10 satoshis a byte, and another program then
-- switched to portfolio1: the nosigHash of the transfer, which is not
-- signed
transferPrepared :: FilePath -> IO String
transferPrepared home = do
  syncedTwoPortfolios home
  nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo account1Addr "0.0002", "--fee-rate", "10"] []
  switchTo home 0 1
  return nosig

-- | The same home, where portfolio0 sent the transfer, and the sync that
-- follows a sending found it in both portfolios: the id of the transfer
transferSent :: FilePath -> IO String
transferSent home = do
  syncedTwoPortfolios home
  txid <- txidOf =<< paidWith WithSend home [fixedTo account1Addr "0.0002", "--fee-rate", "10"] []
  switchTo home 0 1
  return txid

-- | The two options that name portfolio0 and portfolio1 of the test
-- wallet, whose fingerprint is bc560f95, as a program types them
inPortfolio0, inPortfolio1 :: [String]
inPortfolio0 = ["--in-wallet", "bc560f95", "--in-portfolio", "0"]
inPortfolio1 = ["--in-wallet", "bc560f95", "--in-portfolio", "1"]

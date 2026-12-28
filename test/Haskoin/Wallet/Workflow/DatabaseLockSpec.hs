{-# LANGUAGE OverloadedStrings #-}

-- | One command at a time, as a user and a program that runs hw meet it:
-- the commands that only read the database answer while another command
-- holds it, with the wallet as it was before that command, and the
-- commands that may change it wait. The lock itself, and the connection
-- that only reads, are tested in "Haskoin.Wallet.DatabaseLockSpec".
module Haskoin.Wallet.Workflow.DatabaseLockSpec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString as BS
import Data.List (sort)
import Haskoin (btc)
import Haskoin.Wallet.Database.Portfolio (getWallets, setWalletDescription)
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (doesFileExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  readingSpec
  changingSpec
  journalModeSpec
  syncSpec

-- | The command lines of the commands that only read the database, in a
-- home that 'homeToRead' made: each on the screen and with --json, which
-- take other ways through hw, a listing that a tag narrows, whose tag is
-- looked up before its rows, and show of the address that was handed out:
-- by no word, by its path and by itself
readingLines :: [[String]]
readingLines =
  concat [[[command], [command, "--json"]] | command <- ["portfolios", "balances", "txs", "activity", "pendingtxs", "coins", "addresses", "contacts", "tags", "showconfig"]]
    <> [["addresses", "--tag", "rent"], ["show"], ["show", "bip44/0/0"], ["show", "bip44/0/0", "--json"], ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]]

{- The commands that only read -}

readingSpec :: Spec
readingSpec = do
  describe "A command that only reads the database, while another command holds it" $ do
    -- The other command gives the wallet the description family, as
    -- label wallet does, and has not committed it
    let whileWalletDescribed home = whileHeld (databaseOf home) (mapM_ (\(walletId, _) -> setWalletDescription walletId "family") =<< getWallets)
        walletDescriptionsIn home = walletDescriptionsOf <$> hwJson home ["portfolios"] []

    it "shows the wallet as it was before the other command" $
      withHome $ \home -> do
        newTestPortfolio home
        whileWalletDescribed home (walletDescriptionsIn home) `shouldReturn` Right [(mainPortfolioRef, "")]

    it "shows what the other command wrote once that command is done" $
      withHome $ \home -> do
        newTestPortfolio home
        whileWalletDescribed home (return ())
        walletDescriptionsIn home `shouldReturn` Right [(mainPortfolioRef, "family")]

    -- A command that waits for the database waits three seconds for it,
    -- and the other command holds the database until the listing has
    -- ended. On the screen, a listing reads the database several times,
    -- each in a transaction of its own.
    it "answers in less than the three seconds a command waits for the database" $
      withHome $ \home -> do
        homeToRead home
        (run, seconds) <- whileHeld (databaseOf home) (return ()) (secondsOf (hw home ["addresses"] []))
        (runExit run, seconds < 3) `shouldBe` (ExitSuccess, True)

    forM_ readingLines $ \args ->
      it ("answers hw " <> unwords args <> " as it does when no command holds the database, without a word on its error output") $
        withHome $ \home -> do
          homeToRead home
          free <- hw home args []
          held <- whileHeld (databaseOf home) (return ()) (hw home args [])
          (runExit held, runErr held, runOut held) `shouldBe` (ExitSuccess, "", runOut free)

    -- The chain pays 50000 satoshis to the first receiving address
    it "shows a transaction of the wallet, with the 50000 satoshis it pays the portfolio" $
      withChain paidChain $ \home _ -> do
        synced home
        held <- whileHeld (databaseOf home) (return ()) (hwJson home ["show", txidArg payment] [])
        heldTxsOf held `shouldBe` Right [(mainPlace, 50000)]

    it "shows a coin of the wallet as it does when no command holds the database" $
      withChain paidChain $ \home _ -> do
        synced home
        let args = ["show", txidArg payment <> ":0"]
        free <- hw home args []
        held <- whileHeld (databaseOf home) (return ()) (hw home args [])
        (runExit held, runErr held, runOut held) `shouldBe` (ExitSuccess, "", runOut free)

    it "writes the CSV file of a listing" $
      withHome $ \home -> do
        homeToRead home
        let file = home </> "addresses.csv"
        run <- whileHeld (databaseOf home) (return ()) (hw home ["addresses", "--csv", file] [])
        written <- doesFileExist file
        (runExit run, runErr run, written) `shouldBe` (ExitSuccess, "", True)

  describe "A command that only reads the database" $ do
    -- SQLite keeps two files beside a database that is open, and removes
    -- them as the last command closes it
    forM_ readingLines $ \args ->
      it ("leaves the database file byte for byte as it was after hw " <> unwords args <> ", and no file beside it") $
        withHome $ \home -> do
          homeToRead home
          stored <- BS.readFile (databaseOf home)
          files <- sort <$> listDirectory (home </> ".hw")
          _ <- hw home args []
          BS.readFile (databaseOf home) `shouldReturn` stored
          (sort <$> listDirectory (home </> ".hw")) `shouldReturn` files

    it "creates the database of a home that has none, and answers" $
      withHome $ \home -> do
        missing <- not <$> doesFileExist (databaseOf home)
        listed <- portfolioRefsOf <$> hwJson home ["portfolios"] []
        created <- doesFileExist (databaseOf home)
        (missing, listed, created) `shouldBe` (True, Right [], True)

    -- The first command of a home makes the tables, under the lock of
    -- the commands: it waits for that lock as any command
    it "waits for the database of a home whose database has no tables yet, and says so when the database stays held" $
      withHome $ \home -> do
        run <- whileHeld (databaseOf home) (return ()) (hw home ["portfolios"] [])
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

{- The commands that may change the database -}

changingSpec :: Spec
changingSpec =
  describe "A command that may change the database, while another command holds it" $ do
    -- The other command holds the database the whole time: hw waits its
    -- three seconds, then gives up
    it "waits for the other command, and says that the database is in use when it does not finish" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- whileHeld (databaseOf home) (return ()) (hw home ["label", "portfolio", "savings"] [])
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

    it "changes nothing when it gives up" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- whileHeld (databaseOf home) (return ()) (hw home ["label", "wallet", "family"] [])
        (walletDescriptionsOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right [(mainPortfolioRef, "")]

    -- show of a file changes nothing, but it takes a file of a wallet
    -- into the database, and undoes that, to show what importwallet would
    -- make of the file: it holds the database as the commands that change
    -- it
    it "waits when it is show of a file of a wallet, which writes to the database what it then undoes" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "wallet.jsonl"
        _ <- answer home ["exportwallet", file] []
        run <- whileHeld (databaseOf home) (return ()) (hw home ["show", file] [])
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

{- A database file that keeps a rollback journal -}

-- A command that reads beside a command that writes needs the database
-- in WAL mode: with a rollback journal, the read would make the commit of
-- the writer fail
journalModeSpec :: Spec
journalModeSpec =
  describe "A backup put in the place of the database by hand, which keeps a rollback journal" $ do
    it "is not in WAL mode until hw opens it" $
      withHome $ \home -> do
        newTestPortfolio home
        backupPutInPlace home
        inWalModeIn home `shouldReturn` False

    it "is read by a command that only reads, which answers with its portfolios" $
      withHome $ \home -> do
        newTestPortfolio home
        backupPutInPlace home
        (portfolioRefsOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right [mainPortfolioRef]

    it "is left in WAL mode by a command that only reads" $
      withHome $ \home -> do
        newTestPortfolio home
        backupPutInPlace home
        _ <- answer home ["portfolios"] []
        inWalModeIn home `shouldReturn` True

    -- The other program holds the file as it is, with its rollback
    -- journal: hw cannot bring it to WAL mode, and does not read beside it
    it "is not read by a command that only reads while another program holds it: the command says that the database is in use" $
      withHome $ \home -> do
        newTestPortfolio home
        backupPutInPlace home
        run <- whileHeldInItsJournalMode (databaseOf home) (hw home ["portfolios"] [])
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

{- A sync that waits for its server -}

-- The chain pays 50000 satoshis to the first receiving address, in a
-- block that two more confirm
syncSpec :: Spec
syncSpec =
  describe "While hw sync waits for its server" $ do
    -- What portfolio0 of the test wallet can spend on btc
    let spendableIn home = spendableOn (AnyNetwork btc) <$> hwJson home ["portfolios"] []

    it "a listing shows the portfolio as it was before the sync" $
      withChainAskedForBalances paidChain $ \home _ asked answerNow -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        during <- whileSyncWaits home asked $ \syncEnd -> spendableIn home <* answerNow <* syncEnd
        during `shouldBe` Right [(mainPortfolioRef, 0)]

    -- The sync holds the database the whole time it waits: this is what
    -- the listing above answers beside
    it "a command that changes the wallet waits, and says that the database is in use" $
      withChainAskedForBalances paidChain $ \home _ asked answerNow -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- whileSyncWaits home asked $ \syncEnd -> hw home ["label", "portfolio", "savings"] [] <* answerNow <* syncEnd
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The database is in use by another hw command; try again when it has finished"

    it "a listing shows what the sync found once the sync is done" $
      withChainAskedForBalances paidChain $ \home _ asked answerNow -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        sync <- whileSyncWaits home asked (answerNow >>)
        runExit sync `shouldBe` ExitSuccess
        spendableIn home `shouldReturn` Right [(mainPortfolioRef, 50000)]

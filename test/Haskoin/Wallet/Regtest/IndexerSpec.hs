{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The indexer of hw on btcreg, which hw runindexer runs with its node,
-- as systemd runs it: a node of Bitcoin Core that makes its own chain,
-- and the index of the test wallet, which hw syncs against. The node is
-- a bitcoind of Bitcoin Core ("Haskoin.Wallet.IndexerUtils"), and needs
-- none of the chains of the other regtests.
--
-- Each test runs the indexer at the port of btcreg, 3104, which one run
-- holds at a time ('withIndexerRun'). The tests are in order, so that they
-- do not take the turns of others while they wait for it.
module Haskoin.Wallet.Regtest.IndexerSpec (spec) where

import Control.Monad (void)
import qualified Data.Bytewise.Json as Json
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.HwTestUtils (Run (..), unwrapped)
import Haskoin.Wallet.Indexer.Answer (IndexerAnswer (..), IndexerStatus (..), SyncShown (..))
import Haskoin.Wallet.IndexerUtils
import Haskoin.Wallet.RegtestUtils (Chain (..), coinsOn, receiveOn)
import Haskoin.Wallet.Workflow.TestUtils (answer, newTestPortfolio, switchTo)
import System.Directory (doesDirectoryExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
  sequential . aroundAll withNode $
    describe "The indexer of hw on btcreg, run by hw runindexer" $ do
      -- 101 blocks of 50 btc each, one coin each: 101 × 50 = 5050 btc,
      -- 505000000000 satoshis
      it "gives sync the coins mined to an address of the wallet" $
        onNode $ \bitcoind ->
          withIndexerHome bitcoind $ \home -> do
            _ <- hwWithNode home ["startindexer", "--network", "btcreg", "--yes"]
            coins <- withIndexerRun home $ \run -> do
              address <- receiveOn home Btc "bip44"
              void $ nodeCall home "generatetoaddress" [Json.Number 101, Json.String address]
              waitIndexed run
              _ <- answer home ["sync", "--network", "btcreg"] []
              coinsOn home Btc
            (length coins, sum [value | (value, _, _) <- coins]) `shouldBe` (101, 505000000000)

      -- The node mined blocks 1 to 101 on block 0
      it "says in indexerstatus that the sync ended, at the newest block of the node, once the indexer is healthy" $
        onNode $ \bitcoind ->
          withIndexerHome bitcoind $ \home -> do
            _ <- hwWithNode home ["startindexer", "--network", "btcreg", "--yes"]
            response <- withIndexerRun home $ \run -> do
              address <- receiveOn home Btc "bip44"
              void $ nodeCall home "generatetoaddress" [Json.Number 101, Json.String address]
              waitIndexed run
              answer home ["indexerstatus", "--network", "btcreg"] []
            [status.sync | ResponseIndexer (IndexerStatuses statuses) <- [response], status <- statuses]
              `shouldBe` [Just (SyncEnded 101)]

      -- systemd sends SIGTERM to hw alone (KillMode=mixed)
      it "ends with success on SIGTERM, once it stopped its node" $
        onNode $ \bitcoind ->
          withIndexerHome bitcoind $ \home -> do
            _ <- hwWithNode home ["startindexer", "--network", "btcreg", "--yes"]
            withIndexerRun home stopIndexerRun `shouldReturn` ExitSuccess

      -- A portfolio made while the indexer ran has no history: the next
      -- start follows its accounts, with no new first sync. The block pays
      -- 50 btc to portfolio1, a coinbase that is not spendable before 100
      -- confirmations.
      it "follows the accounts of a portfolio made while it ran, from its next start" $
        onNode $ \bitcoind ->
          withIndexerHome bitcoind $ \home -> do
            _ <- hwWithNode home ["startindexer", "--network", "btcreg", "--yes"]
            withIndexerRun home (const (newTestPortfolio home))
            switchTo home 0 1
            coins <- withIndexerRun home $ \run -> do
              address <- receiveOn home Btc "bip44"
              void $ nodeCall home "generatetoaddress" [Json.Number 1, Json.String address]
              waitIndexed run
              _ <- answer home ["sync", "--network", "btcreg"] []
              coinsOn home Btc
            coins `shouldBe` [(5000000000, 1, False)]

      -- The second runindexer is refused at once: the first holds the
      -- index. Its lines go to its own stderr, not to the file of the
      -- lines of the runs of withIndexerRun.
      it "begins a new first sync that resyncindexer asked for at the next start, after a start refused in between" $
        onNode $ \bitcoind ->
          withIndexerHome bitcoind $ \home -> do
            _ <- hwWithNode home ["startindexer", "--network", "btcreg", "--yes"]
            withIndexerRun home $ \_ -> do
              _ <- hwWithNode home ["resyncindexer", "--network", "btcreg", "--yes"]
              void (hwWithNode home ["runindexer", "--network", "btcreg"])
            withIndexerRun home (const (return ()))
            said <- Text.lines <$> Text.IO.readFile (home </> "indexer.log")
            filter (== "A new first sync of the wallet index was requested, and this start begins it.") said
              `shouldBe` ["A new first sync of the wallet index was requested, and this start begins it."]

      it "is not deleted by deleteindexer while hw runindexer runs" $
        onNode $ \bitcoind ->
          withIndexerHome bitcoind $ \home -> do
            _ <- hwWithNode home ["startindexer", "--network", "btcreg", "--yes"]
            run <- withIndexerRun home (const (hwWithNode home ["deleteindexer", "--network", "btcreg", "--yes"]))
            unwrapped (runOut run) `shouldBe` "Error: The indexer of btcreg runs. Stop the hw runindexer --network btcreg that you started, with Ctrl-C or kill, then delete it."
            doesDirectoryExist (home </> ".hw" </> "indexer" </> "btcreg") `shouldReturn` True

-- | Run the tests with a bitcoind of Bitcoin Core, or with why there is
-- none: HW_NO_REGTEST set, or no bitcoind found nor downloaded
withNode :: (Either String FilePath -> IO ()) -> IO ()
withNode tests = do
  skip <- lookupEnv "HW_NO_REGTEST"
  case skip of
    Just set | set `notElem` ["", "0"] -> tests (Left "HW_NO_REGTEST is set")
    _ -> tests =<< testBitcoind

-- | Run a test with the bitcoind, or mark it pending with why there is none
onNode :: (FilePath -> Expectation) -> Either String FilePath -> Expectation
onNode test = either pendingWith test

{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | When the wallet last synced, as portfolios gives it: the key lastsync
-- of each network with --json, which the desktop app reads after a
-- restart, and the rows of --verbose. A program that shows the wallet
-- offline goes by it, so a sync that fails must not move it, and a sync of
-- one portfolio or of one network must leave that of the others. A server
-- that fails in the middle of a sync leaves a network synced for the
-- portfolios read before and not for the others: the answer of that sync
-- says both, so it is here too. And a block that comes while a sync waits
-- for the server is one that this sync did not reach: txs counts no
-- payment as confirmed in it. The key stale, beside lastsync, says of
-- each portfolio whether the chain may have replaced its block since.
--
-- The clock of a run is not fixed. The time of a sync is set between the
-- times the test reads around it. The JSON of a network that never synced
-- is in "Haskoin.Wallet.Workflow.JsonSyncSpec", byte for byte.
module Haskoin.Wallet.Workflow.LastSyncSpec (spec) where

import Data.IORef (IORef, modifyIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (addUTCTime, getCurrentTime)
import Database.Esqueleto.Legacy (rawExecute)
import Haskoin (blockHashToHex)
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Database.BestBlock (LastSync (..), Staleness (..))
import Haskoin.Wallet.Database.Portfolio (Place (..), PortfolioRef (..))
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Sync (SyncRes (..))
import Haskoin.Wallet.TestUtils (externalAddr, fundingTx, inDatabaseFile)
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  jsonSpec
  syncAnswerSpec
  verboseSpec
  laterBlockSpec

jsonSpec :: Spec
jsonSpec =
  describe "The last sync of a portfolio on a network, in portfolios --json" $ do
    it "ended between the start and the end of the run of sync, by the clock of the computer" $
      withChain paidChain $ \home _ -> do
        newTestPortfolio home
        start <- toSecond <$> getCurrentTime
        _ <- answer home ["sync"] []
        end <- getCurrentTime
        ended <- lastSyncTime <$> lastSyncOf 0 "btc" home
        ended `shouldSatisfy` (\time -> start <= time && time <= end)

    it "reached the block that sync answered with, by its hash and its height" $
      withChain paidChain $ \home _ -> do
        setShownNetworks home ["btc"]
        newTestPortfolio home
        answered <- hwJson home ["sync"] []
        reached <- lastSyncOf 0 "btc" home
        let ofAnswer = case answered of
              ResponseSync [result] _ _ _ _ -> [(blockHashToHex (syncResBlockHash result), syncResBlockHeight result)]
              _ -> []
        [(lastSyncBlock reached, lastSyncHeight reached)] `shouldBe` ofAnswer
        lastSyncHeight reached `shouldBe` 800002

    -- The best block of this store was mined two hours before the test
    it "gives the time the block was mined, which is not the time of the sync" $ do
      start <- toSecond <$> getCurrentTime
      withChainMinedAgo [] 7200 paidChain $ \home _ -> do
        synced home
        end <- getCurrentTime
        mined <- lastSyncBlockTime <$> lastSyncOf 0 "btc" home
        mined `shouldSatisfy` (\time -> addUTCTime (-7200) start <= time && time <= addUTCTime (-7200) end)

    -- bch then has the address of the store of btc, so it fails its
    -- health check, and a block was mined since the first sync
    it "stays as it was on a network whose sync fails, and moves on a network that synced in the same run" $
      withChain paidChain $ \home chain -> do
        setShownNetworks home ["btc", "bch"]
        synced home
        earlier <- lastSyncOf 0 "bch" home
        modifyIORef chain mine
        _ <- misnameStore home "bch" "btc"
        run <- hw home ["sync"] []
        runExit run `shouldBe` ExitFailure 1
        lastSyncOf 0 "bch" home `shouldReturn` earlier
        (lastSyncHeight <$> lastSyncOf 0 "btc" home) `shouldReturn` 800003

    -- A block was mined since the first sync, and the store of btc then
    -- fails when asked about the address of portfolio1. A sync reads
    -- portfolio0 first.
    it "moves for a portfolio read before the server of the network failed, and stays as it was for the portfolio the server failed at" $
      withChainFailingAt "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo" paidToPortfolio1Chain $ \home chain failAtPortfolio1 -> do
        setShownNetworks home ["btc"]
        syncedTwoPortfolios home
        earlier <- lastSyncOf 1 "btc" home
        modifyIORef chain mine
        failAtPortfolio1
        run <- hw home ["sync"] []
        runExit run `shouldBe` ExitFailure 1
        (lastSyncHeight <$> lastSyncOf 0 "btc" home) `shouldReturn` 800003
        lastSyncOf 1 "btc" home `shouldReturn` earlier

    -- The sync after a sending reads portfolio0 alone
    it "is that of each portfolio: a sync that reads portfolio0 leaves the one of portfolio1 as it was" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        (lastSyncHeight <$> lastSyncOf 0 "btc" home) `shouldReturn` 800003
        (lastSyncHeight <$> lastSyncOf 1 "btc" home) `shouldReturn` 800002

    it "is stale for the portfolio whose block a later sync no longer found in the chain, and not for the other portfolio" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        (lastSyncStaleness <$> lastSyncOf 0 "btc" home) `shouldReturn` InMainChain
        (lastSyncStaleness <$> lastSyncOf 1 "btc" home) `shouldReturn` Stale

    it "is not stale any more after the next sync of the portfolio" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        _ <- answer home ["sync"] []
        (lastSyncStaleness <$> lastSyncOf 1 "btc" home) `shouldReturn` InMainChain

    it "is still none while the first sync waits for its server" $
      withChainAskedForBalances paidChain $ \home _ asked answerNow -> do
        setShownNetworks home ["btc"]
        newTestPortfolio home
        _ <- answer home ["receive"] []
        during <- whileSyncWaits home asked $ \syncEnd -> lastSyncsIn home <* answerNow <* syncEnd
        during `shouldBe` [((PortfolioRef 0 0, "btc"), Nothing)]

    -- The database then holds the coins of the backup, and not those of
    -- the sync after it
    it "is that of the backup after restoredatabase" $
      withChain paidChain $ \home chain -> do
        synced home
        earlier <- lastSyncsIn home
        _ <- answer home ["backup", home </> "copy.sqlite"] []
        modifyIORef chain mine
        _ <- answer home ["sync"] []
        _ <- answer home ["restoredatabase", home </> "copy.sqlite", "--yes"] []
        lastSyncsIn home `shouldReturn` earlier

syncAnswerSpec :: Spec
syncAnswerSpec =
  describe "The answer of a sync whose server fails at the second portfolio of a network" $
    -- The store of btc fails when asked about the address of portfolio1.
    -- A sync reads portfolio0 first.
    it "has the sync of the first portfolio on that network, and names the network as not synced" $
      withChainFailingAt "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo" paidToPortfolio1Chain $ \home _ failAtPortfolio1 -> do
        setShownNetworks home ["btc"]
        syncedTwoPortfolios home
        failAtPortfolio1
        answered <- hwJson home ["sync"] []
        (map (placePortfolio . fst) <$> syncedOf answered) `shouldBe` Right [PortfolioRef 0 0]
        (map fst <$> notSyncedOf answered) `shouldBe` Right ["btc"]

verboseSpec :: Spec
verboseSpec =
  describe "The last sync of a portfolio on a network, in portfolios --verbose" $
    -- The sync is dated at 12:30 UTC and its block at 12:00 UTC. The
    -- clock of Central Europe is an hour ahead in January.
    it "has a row for the time it ended and one for the block it reached and its date, on the clock of the computer, above the amounts" $
      withChain paidChain $ \home _ -> do
        synced home
        lastSyncInJanuary home
        inDatabaseFile (databaseOf home) $ rawExecute "update d_b_synced_block set synced = '2024-01-02T12:30:00'" []
        run <- hwWithEnv [("TZ", centralEurope)] home ["portfolios", "--verbose"] []
        take 4 (dropWhile (/= "      btc") (Text.lines (runOut run)))
          `shouldBe` [ "      btc",
                       "        Last sync  : 02 Jan 2024 13:30:00 CET",
                       "        Block      : 800002, dated 02 Jan 2024 13:00:00 CET",
                       "        Total      : 0.00050000 btc"
                     ]

-- | The wallet is synced as far as the block 800002, with a payment of
-- 50000 in the block 800000. The block 800003, with a payment of 20000 to
-- the wallet, comes while the next sync waits for the balances.
laterBlockSpec :: Spec
laterBlockSpec =
  describe "A payment in a block that comes while sync reads" $ do
    -- The fee is 1000, for 85 bytes: 1000 / 85 = 11.76
    it "is unconfirmed in txs after that sync, and confirmed after the next one" $
      withChainAskedForBalancesLater paidChain $ \home chain keepNow asked answerNow -> do
        blockDuringSync home chain keepNow asked answerNow
        newestOf home `shouldReturn` "+0.00020000 btc unconfirmed, 11.7 sat/vB"
        _ <- answer home ["sync"] []
        newestOf home `shouldReturn` "+0.00020000 btc 1 confirmation"

    -- The chain replaced the block 800003, and has the block 800002 still
    it "is dead in txs after the next sync when the chain replaced that block without it" $
      withChainAskedForBalancesLater paidChain $ \home chain keepNow asked answerNow -> do
        blockDuringSync home chain keepNow asked answerNow
        writeIORef chain paidChain {chainHeight = 800004}
        _ <- answer home ["sync"] []
        newestOf home `shouldReturn` "+0.00020000 btc dead"
  where
    blockDuringSync :: FilePath -> IORef Chain -> IO () -> IO () -> IO () -> IO ()
    blockDuringSync home chain keepNow asked answerNow = do
      setShownNetworks home ["btc"]
      synced home
      keepNow
      run <- whileSyncWaits home asked $ \syncEnd -> do
        modifyIORef chain (mine . takingTx (fundingTx 9 [(externalAddr 0, 20000)]))
        answerNow >> syncEnd
      runExit run `shouldBe` ExitSuccess
    -- What txs says of the newest transaction after its id and its time
    newestOf :: FilePath -> IO Text
    newestOf home = do
      listed <- Text.lines . runOut <$> hw home ["txs"] []
      return . Text.unwords . drop 5 . Text.words . Text.unlines $ filter ("0.00020000" `Text.isInfixOf`) listed

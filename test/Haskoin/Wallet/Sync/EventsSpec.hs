{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The steps and the question of a sync as events of sync --events: the
-- line that hw writes for each. A pool is named as the answer of sync
-- names it: by its wallet, its portfolio and its network.
module Haskoin.Wallet.Sync.EventsSpec (spec) where

import qualified Data.ByteString as BS
import Haskoin
import Haskoin.Wallet.Cli.Events (Event (..), Progress (..), eventLine)
import Haskoin.Wallet.Database.Address (AddrType (..))
import Haskoin.Wallet.Database.Portfolio (AccountRef (..), Place (..), PortfolioRef (..))
import Haskoin.Wallet.Keys (AccountKind (..))
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.Sync (ScanReport (..), ScannedChain (..))
import Haskoin.Wallet.Sync.Events
import Haskoin.Wallet.Sync.Status (Step (..), Subject (..), Task (..), wholeRun)
import Test.Hspec

-- | The line of a step of the sync of portfolio 2 of wallet 1 on bch
stepLine :: Step -> Maybe BS.ByteString
stepLine told = eventLine . ProgressEvent <$> syncProgress (Subject "portfolio2 bch" (Just (Place (PortfolioRef 1 2) (AnyNetwork bch)))) told

spec :: Spec
spec = do
  describe "A step of a sync, as a progress event" $ do
    it "names the network of a health check, which is the work of no pool" $
      (eventLine . ProgressEvent <$> syncProgress (wholeRun "sync") (CheckingHealth (AnyNetwork btcTest4)))
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"network\":\"btctest4\",\"step\":\"checkinghealth\"}\n"

    it "names the pool by its wallet, its portfolio and its network, for the check of its store" $
      stepLine CheckingStore
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"step\":\"checkingstore\"}\n"

    it "counts the addresses found so far, with no total: nobody knows where a scan ends" $
      stepLine (LookingForAddresses 40)
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"step\":\"lookingforaddresses\",\"found\":40}\n"

    it "counts the balances read, of their total" $
      stepLine (Counted ReadingBalances 120 400)
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"step\":\"readingbalances\",\"done\":120,\"total\":400}\n"

    it "counts the addresses whose transactions are listed, of their total" $
      stepLine (Counted ListingTransactions 120 400)
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"step\":\"listingtransactions\",\"done\":120,\"total\":400}\n"

    it "counts the transactions fetched, of their total" $
      stepLine (Counted FetchingTransactions 120 400)
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"step\":\"fetchingtransactions\",\"done\":120,\"total\":400}\n"

    it "counts the addresses whose coins are read, of their total" $
      stepLine (Counted ReadingCoins 120 400)
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"step\":\"readingcoins\",\"done\":120,\"total\":400}\n"

    it "counts the raw transactions fetched, of their total" $
      stepLine (Counted FetchingRawTransactions 120 400)
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"step\":\"fetchingrawtransactions\",\"done\":120,\"total\":400}\n"

    it "names the sending again of a payment that the store lost" $
      stepLine SendingAgain
        `shouldBe` Just "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"step\":\"sendingagain\"}\n"

    -- The last count of a step is the one that is always written
    it "is the last count of its step when all is done: 400 of 400" $
      ((.closing) <$> syncProgress (wholeRun "sync") (Counted ReadingBalances 400 400)) `shouldBe` Just True

    it "is not the last count of its step when one is left: 399 of 400" $
      ((.closing) <$> syncProgress (wholeRun "sync") (Counted ReadingBalances 399 400)) `shouldBe` Just False

  describe "The question of a scan at its limit, as a question event" $ do
    -- Portfolio 2 has the account 2 of each type: the one of bip84 on
    -- bch is at the path 84'/145'/2'. "internal" is true for the change
    -- chain, as for an address.
    it "gives the sentences a person reads first, and names the change chain of a bip84 account with the addresses found past it" $
      eventLine (QuestionEvent 1 (scanLimitQuestion (ScanReport "The store reports used addresses as far as 3000 on the change chain of the bip84 account of portfolio2 on bch, and more beyond." 3000 (Just (ScannedChain (AccountRef (Place (PortfolioRef 1 2) (AnyNetwork bch)) Bip84) AddrInternal)))))
        `shouldBe` "{\"event\":\"question\",\"id\":1,\"kind\":\"scanlimit\",\"context\":[\"The store reports used addresses as far as 3000 on the change chain of the bip84 account of portfolio2 on bch, and more beyond.\",\"A store that lies can report this without end.\",\"If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept.\"],\"question\":\"Keep looking?\",\"answers\":[\"yes\",\"no\"],\"default\":\"no\",\"wallet\":1,\"portfolio\":2,\"network\":\"bch\",\"type\":\"bip84\",\"derivation\":\"/84'/145'/2'\",\"internal\":true,\"discovered\":3000}\n"

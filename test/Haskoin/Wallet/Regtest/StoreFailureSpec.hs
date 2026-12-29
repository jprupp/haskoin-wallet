{-# LANGUAGE OverloadedStrings #-}

-- | What hw says when a part of the server side of a live regtest chain
-- is down, or not well. See "Haskoin.Wallet.RegtestUtils" for the chains.
module Haskoin.Wallet.Regtest.StoreFailureSpec (spec) where

import qualified Data.Text as Text
import Haskoin.Wallet.HwTestUtils (Run (..), hw)
import Haskoin.Wallet.RegtestUtils
import Haskoin.Wallet.TestUtils (testMnemonic)
import Haskoin.Wallet.Workflow.TestUtils (leftOutOf, recoveredOf)
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec = do
  let -- The store, as the messages of hw name it
      store chains = Text.pack ("The store at " <> storeOf chains Btc)
      -- What hw says of the store of btcreg while it is stopped: nothing
      -- listens at its port
      unreached chains = store chains <> " could not be reached: the connection failed"
      -- A wallet paid 100000 satoshis on each chain, in a block, and not
      -- synced since
      paidOnBoth chains test = do
        mine chains Btc 101
        mine chains Bch 101
        withWallet chains testMnemonic $ \home -> do
          core <- receiveOn home Btc "bip44"
          cash <- receiveOn home Bch "bip44"
          _ <- payFromNode chains Btc core 100000
          _ <- payFromNode chains Bch cash 100000
          mine chains Btc 1
          mine chains Bch 1
          test home

  describe "sync, while the store of btcreg is down" $ do
    it "names btcreg as not synced, as a store that could not be reached" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains Btc Store
          (notSyncedOn Btc =<< syncNow home) `shouldReturn` Just (unreached chains)

    it "still syncs bchreg" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains Btc Store
          _ <- syncNow home
          spendableOf home Bch `shouldReturn` 100000

    it "exits with an error" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains Btc Store
          run <- hw home ["sync"] []
          runExit run `shouldBe` ExitFailure 1

    it "syncs btcreg once its store is back" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains Btc Store
          _ <- syncNow home
          startStoreAgain chains Btc
          _ <- syncedOn Btc home
          spendableOf home Btc `shouldReturn` 100000

  describe "sync, while the node of btcreg is down" $ do
    -- The store also says that it gets no news from its node, once it
    -- notices, so the test reads the first reason alone
    it "says that the store of btcreg is not healthy, since its node does not answer" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains Btc Node
          waitForNodeLost chains Btc
          failure <- notSyncedOn Btc =<< syncNow home
          failure `shouldSatisfy` maybe False (Text.isPrefixOf (store chains <> " says it is not healthy: its node does not answer"))

    it "still syncs bchreg" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains Btc Node
          waitForNodeLost chains Btc
          _ <- syncNow home
          spendableOf home Bch `shouldReturn` 100000

  describe "sync, on a quiet chain whose store has a short limit on the age of its last block or transaction" $ do
    -- The blocks of the tests are dated in January 2026, so the last block
    -- and the last transaction are older than any limit a store would
    -- have: here one second. The age itself grows with the days, and is
    -- not checked.
    it "says how old the last block of the store is, and what the store allows" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          startStoreWith chains Btc (Just 1) 4000000000
          failure <- notSyncedOn Btc =<< syncNow home
          failure `shouldSatisfy` maybe False (Text.isPrefixOf (store chains <> " says it is not healthy: its last block is "))
          failure `shouldSatisfy` maybe False (Text.isSuffixOf " old, and it allows 1 second")

    -- A store that has every block answers rightly, whatever the age of
    -- its last transaction
    it "syncs the wallet from a store whose last transaction is older than it allows" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          startStoreWith chains Btc Nothing 1
          waitSynced chains Btc
          _ <- syncNow home
          spendableOf home Btc `shouldReturn` 100000

  describe "recover, while the store of btcreg is down" $ do
    it "leaves btcreg out, as a store that could not be reached" $
      onChains $ \chains ->
        paidOnBoth chains $ \_ -> do
          stopService chains Btc Store
          withHomeOn chains $ \home ->
            (leftOutOf <$> recoverWith home testMnemonic []) `shouldReturn` Right [("btcreg", unreached chains)]

    it "finds the portfolio paid on bchreg" $
      onChains $ \chains ->
        paidOnBoth chains $ \_ -> do
          stopService chains Btc Store
          withHomeOn chains $ \home ->
            (recoveredOf <$> recoverWith home testMnemonic []) `shouldReturn` Right (Just 0, [0])

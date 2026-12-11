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
spec = aroundAll withRegtest $ do
  let -- The store, as the messages of hw name it
      store chains = Text.pack ("The store at " <> storeOf chains Btc)
      -- What hw says of the store of btcreg while it is stopped. Podman
      -- still holds the port it published for it: it takes the
      -- connection, finds nothing behind it in the pod, and drops it. hw
      -- is told of a reset when its request left before that, and reads a
      -- plain end of the connection when it left after: less than a
      -- millisecond decides, so the tests take both sentences. Rarely the
      -- port refuses the connection instead (once in a full run, on 11
      -- December 2026, where a hundred tries by hand were all taken and
      -- dropped), and hw says that the connection failed: the tests take
      -- that too, since each says the store could not be reached.
      -- "Haskoin.Wallet.StoreSpec" pins each of them.
      dropped chains =
        [ store chains <> " could not be reached: the connection was lost (Connection reset by peer)",
          store chains <> " could not be reached: it closed the connection without an answer",
          store chains <> " could not be reached: the connection failed"
        ]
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
          stopService chains "store-btc"
          said <- notSyncedOn Btc =<< syncNow home
          map Just (dropped chains) `shouldContain` [said]

    it "still syncs bchreg" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains "store-btc"
          _ <- syncNow home
          spendableOf home Bch `shouldReturn` 100000

    it "exits with an error" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains "store-btc"
          run <- hw home ["sync"] []
          runExit run `shouldBe` ExitFailure 1

    it "syncs btcreg once its store is back" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains "store-btc"
          _ <- syncNow home
          startService chains Btc
          _ <- syncedOn Btc home
          spendableOf home Btc `shouldReturn` 100000

  describe "sync, while the node of btcreg is down" $ do
    -- The store also says that the ZeroMQ messages of its node stopped,
    -- once it notices, so the test reads the first sentence alone
    it "says that the store of btcreg is not healthy, since its node does not answer" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains "node-btc"
          waitForNodeLost chains Btc
          failure <- notSyncedOn Btc =<< syncNow home
          failure `shouldSatisfy` maybe False (Text.isPrefixOf (store chains <> " says it is not healthy. The node does not answer its RPC: the store can read nothing more from it until it does"))

    it "still syncs bchreg" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          stopService chains "node-btc"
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
          startStoreWith chains Btc 1 4000000000
          failure <- notSyncedOn Btc =<< syncNow home
          failure `shouldSatisfy` maybe False (Text.isPrefixOf (store chains <> " says it is not healthy. "))
          failure `shouldSatisfy` maybe False (Text.isInfixOf "The best header is ")
          failure `shouldSatisfy` maybe False (Text.isInfixOf " old, more than the 1 second allowed: the node may be stuck or behind, or the network has found no block for that long")

    -- A store that has every block answers rightly, whatever the age of
    -- its last transaction
    it "syncs the wallet from a store whose last transaction is older than it allows" $
      onChains $ \chains ->
        paidOnBoth chains $ \home -> do
          startStoreWith chains Btc 4000000000 1
          waitSynced chains Btc
          _ <- syncNow home
          spendableOf home Btc `shouldReturn` 100000

  describe "recover, while the store of btcreg is down" $ do
    it "leaves btcreg out, as a store that could not be reached" $
      onChains $ \chains ->
        paidOnBoth chains $ \_ -> do
          stopService chains "store-btc"
          withHomeOn chains $ \home -> do
            left <- leftOutOf <$> recoverWith home testMnemonic []
            [Right [("btcreg", said)] | said <- dropped chains] `shouldContain` [left]

    it "finds the portfolio paid on bchreg" $
      onChains $ \chains ->
        paidOnBoth chains $ \_ -> do
          stopService chains "store-btc"
          withHomeOn chains $ \home ->
            (recoveredOf <$> recoverWith home testMnemonic []) `shouldReturn` Right (Just 0, [0])

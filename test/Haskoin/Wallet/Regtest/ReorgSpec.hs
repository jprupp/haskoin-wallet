{-# LANGUAGE OverloadedStrings #-}

-- | Reorganisations of live regtest chains under the transactions of a
-- wallet: what sync makes of a payment received, and of a payment made,
-- when the block that held it is replaced, and what report makes of a
-- portfolio that no sync read since. Every case runs on both chains.
-- See "Haskoin.Wallet.RegtestUtils" for the chains and the histories.
--
-- The amounts follow from three payments. The wallet is paid 100000
-- satoshis. It pays 30000 to an address of nobody at 10 satoshis per
-- byte: 226 bytes × 10 = 2260 of fee, so it gives up 32260 and keeps a
-- change of 100000 - 32260 = 67740. Its other computer holds a rival that
-- pays 40000 at 20 satoshis per byte: 226 × 20 = 4520 of fee, so it gives
-- up 44520 and keeps 100000 - 44520 = 55480.
module Haskoin.Wallet.Regtest.ReorgSpec (spec) where

import Control.Monad (forM_, void, when)
import qualified Data.Text as Text
import Haskoin.Wallet.Database.TxInfo (TxType (..))
import Haskoin.Wallet.HwTestUtils (Run (..), hw)
import Haskoin.Wallet.RegtestUtils
import Haskoin.Wallet.TestUtils (testMnemonic)
import Haskoin.Wallet.Workflow.TestUtils (answer, newTestPortfolio, printedSentence, switchTo)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
  forM_ [Btc, Bch] $ \chain -> do
    let -- The payment of the wallet, sent, and in a block of its own
        paid chains home = do
          txid <- pay chains chain home testMnemonic [outsideAddress chain <> ":0.0003", "--fee-rate", "10"]
          mine chains chain 1
          void $ syncedOn chain home
          return txid
        -- The rival of that payment, signed on the other computer
        rivalOf other = signedBy other testMnemonic =<< prepared other chain [otherOutsideAddress chain <> ":0.0004", "--fee-rate", "20"]

    describe ("A payment received on " <> networkOf chain <> ", after a reorganisation") $ do
      -- Block 102 held it. Blocks 102 and 103 of the new chain follow, and
      -- it is in the first: 103 - 102 + 1 = 2 confirmations.
      it "is confirmed in its new block when the block that replaced its own holds it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- takeOff chains chain 1
            mine chains chain 2
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxIncoming, 100000, Just 2)]

      it "can be spent again when the block that replaced its own holds it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- takeOff chains chain 1
            mine chains chain 2
            _ <- syncedOn chain home
            coinsOn home chain `shouldReturn` [(100000, 2, True)]

      it "is unconfirmed again when the blocks that replaced its own leave it out" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- takeOff chains chain 1
            mineLeavingMempool chains chain 2
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxIncoming, 100000, Just 0)]

      -- A payment of somebody else that has no block can be replaced
      it "cannot be spent while the blocks that replaced its own leave it out" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- takeOff chains chain 1
            mineLeavingMempool chains chain 2
            _ <- syncedOn chain home
            coinsOn home chain `shouldReturn` [(100000, 0, False)]

      it "is confirmed once it gets a block after the blocks that left it out" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- takeOff chains chain 1
            mineLeavingMempool chains chain 2
            _ <- syncedOn chain home
            mine chains chain 1
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxIncoming, 100000, Just 1)]

      it "is dead when its payer spent the coin elsewhere in the chain that replaced its block" $
        onChain chain $ \chains ->
          withReceived chains chain $ \received -> do
            _ <- replaceWithRival chains chain (receivedRivalHome received) (receivedRival received)
            _ <- syncedOn chain (receivedHome received)
            txsOn (receivedHome received) chain `shouldReturn` [(TxIncoming, 100000, Nothing)]

      it "leaves no coin when its payer spent the coin elsewhere in the chain that replaced its block" $
        onChain chain $ \chains ->
          withReceived chains chain $ \received -> do
            _ <- replaceWithRival chains chain (receivedRivalHome received) (receivedRival received)
            _ <- syncedOn chain (receivedHome received)
            coinsOn (receivedHome received) chain `shouldReturn` []

      -- The first chain comes back with its block 102, and blocks 103 to
      -- 105 on top: 105 - 102 + 1 = 4 confirmations
      it "lives again when the chain that held it comes back longer" $
        onChain chain $ \chains ->
          withReceived chains chain $ \received -> do
            lowest <- replaceWithRival chains chain (receivedRivalHome received) (receivedRival received)
            _ <- syncedOn chain (receivedHome received)
            firstChainBack chains chain lowest
            _ <- syncedOn chain (receivedHome received)
            txsOn (receivedHome received) chain `shouldReturn` [(TxIncoming, 100000, Just 4)]

      it "can be spent again when the chain that held it comes back longer" $
        onChain chain $ \chains ->
          withReceived chains chain $ \received -> do
            lowest <- replaceWithRival chains chain (receivedRivalHome received) (receivedRival received)
            _ <- syncedOn chain (receivedHome received)
            firstChainBack chains chain lowest
            _ <- syncedOn chain (receivedHome received)
            coinsOn (receivedHome received) chain `shouldReturn` [(100000, 4, True)]

    describe ("A payment made on " <> networkOf chain <> ", after a reorganisation") $ do
      -- Block 103 held it. It is in block 103 of the new chain, under
      -- block 104: 2 confirmations, and 3 for the payment received in 102.
      it "is confirmed in its new block when the block that replaced its own holds it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- paid chains home
            _ <- takeOff chains chain 1
            mine chains chain 2
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 2), (TxIncoming, 100000, Just 3)]

      it "is unconfirmed again when the blocks that replaced its own leave it out" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- paid chains home
            _ <- takeOff chains chain 1
            mineLeavingMempool chains chain 2
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 0), (TxIncoming, 100000, Just 3)]

      -- The wallet made the payment, so nobody else can replace it
      it "leaves its change spendable when the blocks that replaced its own leave it out" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- paid chains home
            _ <- takeOff chains chain 1
            mineLeavingMempool chains chain 2
            _ <- syncedOn chain home
            coinsOn home chain `shouldReturn` [(67740, 0, True)]

      it "is dead when the node and the store both forgot it after its block was replaced" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- paid chains home
            _ <- takeOff chains chain 1
            forgetMempool chains chain
            mine chains chain 2
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Nothing), (TxIncoming, 100000, Just 3)]

      it "gives its coin back when the node and the store both forgot it after its block was replaced" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- paid chains home
            _ <- takeOff chains chain 1
            forgetMempool chains chain
            mine chains chain 2
            _ <- syncedOn chain home
            coinsOn home chain `shouldReturn` [(100000, 3, True)]

      -- Nothing took its place: it was dropped
      it "names no replacement when the node and the store both forgot it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            txid <- paid chains home
            _ <- takeOff chains chain 1
            forgetMempool chains chain
            mine chains chain 2
            _ <- syncedOn chain home
            deadOn home chain `shouldReturn` [(txid, [])]

      -- The rival is in block 105 of the new chain, the best one: 1
      -- confirmation. The payment received is in 102: 105 - 102 + 1 = 4.
      -- The dead payment keeps the place of its block, 103.
      it "is dead, under its rival, when the other computer of the wallet spent the coin in the chain that replaced its block" $
        onChain chain $ \chains ->
          withTwoComputers chains chain $ \home other -> do
            rival <- rivalOf other
            _ <- paid chains home
            _ <- replaceWithRival chains chain other rival
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxOutgoing, -44520, Just 1), (TxOutgoing, -32260, Nothing), (TxIncoming, 100000, Just 4)]

      it "names its rival as its replacement on the computer that made it" $
        onChain chain $ \chains ->
          withTwoComputers chains chain $ \home other -> do
            rival <- rivalOf other
            txid <- paid chains home
            _ <- replaceWithRival chains chain other rival
            _ <- syncedOn chain home
            deadOn home chain `shouldReturn` [(txid, [rival])]

      it "leaves the change of its rival when the other computer of the wallet spent the coin" $
        onChain chain $ \chains ->
          withTwoComputers chains chain $ \home other -> do
            rival <- rivalOf other
            _ <- paid chains home
            _ <- replaceWithRival chains chain other rival
            _ <- syncedOn chain home
            coinsOn home chain `shouldReturn` [(55480, 1, True)]

      -- The first chain is back: the payment is in its block 103, under
      -- blocks 104 to 106, so 4 confirmations, and 5 for the payment
      -- received. The rival is dead now, where its block 105 was.
      it "lives again, and its rival is dead, when the chain that held it comes back longer" $
        onChain chain $ \chains ->
          withTwoComputers chains chain $ \home other -> do
            rival <- rivalOf other
            _ <- paid chains home
            lowest <- replaceWithRival chains chain other rival
            _ <- syncedOn chain home
            firstChainBack chains chain lowest
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxOutgoing, -44520, Nothing), (TxOutgoing, -32260, Just 4), (TxIncoming, 100000, Just 5)]

    -- sync --full reads the portfolio anew from the store. The store has
    -- forgotten the payment that the rival replaced, and the wallet has
    -- not: the payment stays in the history, dead.
    describe ("A full sync on " <> networkOf chain <> ", after a reorganisation") $ do
      it "gives the history a plain sync gives, when the block that replaced another holds the payment" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            _ <- paid chains home
            _ <- takeOff chains chain 1
            mine chains chain 2
            _ <- answer home ["sync", "--full"] []
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 2), (TxIncoming, 100000, Just 3)]

      it "keeps a payment dead, under the rival that took its place" $
        onChain chain $ \chains ->
          withTwoComputers chains chain $ \home other -> do
            rival <- rivalOf other
            _ <- paid chains home
            _ <- replaceWithRival chains chain other rival
            _ <- syncedOn chain home
            _ <- answer home ["sync", "--full"] []
            txsOn home chain `shouldReturn` [(TxOutgoing, -44520, Just 1), (TxOutgoing, -32260, Nothing), (TxIncoming, 100000, Just 4)]

      -- The wallet learns of the reorganisation from the full sync itself
      it "finds a payment dead, under its rival, when no plain sync came first" $
        onChain chain $ \chains ->
          withTwoComputers chains chain $ \home other -> do
            rival <- rivalOf other
            _ <- paid chains home
            _ <- replaceWithRival chains chain other rival
            _ <- answer home ["sync", "--full"] []
            txsOn home chain `shouldReturn` [(TxOutgoing, -44520, Just 1), (TxOutgoing, -32260, Nothing), (TxIncoming, 100000, Just 4)]

    describe ("A reorganisation of six blocks on " <> networkOf chain) $ do
      -- The payment received was in block 102 and the payment made in
      -- 107. Both are in block 102 of the new chain, which ends at 108:
      -- 108 - 102 + 1 = 7 confirmations each.
      it "leaves a payment received and the payment that spends it confirmed in one block" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            mine chains chain 4
            _ <- paid chains home
            _ <- takeOff chains chain 6
            mine chains chain 7
            _ <- syncedOn chain home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 7), (TxIncoming, 100000, Just 7)]

      it "leaves the change of the payment as the one coin of the wallet" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            mine chains chain 4
            _ <- paid chains home
            _ <- takeOff chains chain 6
            mine chains chain 7
            _ <- syncedOn chain home
            coinsOn home chain `shouldReturn` [(67740, 7, True)]

    -- The wallet synced at block 103, where its payment is, and keeps
    -- block 3 of that chain: 103 - 100 = 3. The chain then starts again,
    -- and has other blocks.
    describe ("A chain of " <> networkOf chain <> " that starts again from its first block") $ do
      let net = Text.pack (networkOf chain)
          startedAgain chains home blocks = do
            _ <- paid chains home
            startAgain chains
            mine chains chain blocks
          -- hw takes a transaction for gone only on the word of the store
          -- for its mempool, which a store whose mempool never held a
          -- transaction does not have ('mempoolGeneration'). The new chain
          -- gets one, that is not of the wallet, once the node can spend the
          -- coins of its first block.
          startedAgainAndUsed chains home = do
            startedAgain chains home 101
            void $ payFromNode chains chain (Text.pack (outsideAddress chain)) 100000
            waitGeneration chains chain
          followed home = do
            answered <- answer home ["sync", "--network", networkOf chain, "--new-chain"] []
            notSyncedOn chain answered `shouldReturn` Nothing

      it "is refused by sync while it has not reached the block the wallet keeps" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            startedAgain chains home 2
            refusal <- notSyncedOn chain =<< syncNow home
            refusal `shouldSatisfy` maybe False (Text.isInfixOf (" has reached block 2 of " <> net <> " only, and the wallet synced as far as block 103. "))

      it "is refused by sync once it has another block at the height of the block the wallet keeps" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            startedAgain chains home 3
            refusal <- notSyncedOn chain =<< syncNow home
            refusal `shouldSatisfy` maybe False (Text.isInfixOf (" is on another chain of " <> net <> " than the wallet synced with: it does not have the block "))
            refusal
              `shouldSatisfy` maybe
                False
                ( Text.isSuffixOf
                    ( " at height 3, which is too deep for a reorganization to replace. hw did not sync "
                        <> net
                        <> " with it. If the chain of this store is the right one, as after a test network was reset or when the server of the last sync was wrong, follow it with:\n  hw sync --network "
                        <> net
                        <> " --new-chain"
                    )
                )

      -- The payment is in block 103 and the payment received in block 102
      it "leaves the wallet as it was when sync refuses it" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            startedAgain chains home 3
            _ <- syncNow home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Just 1), (TxIncoming, 100000, Just 2)]

      it "leaves every transaction of the wallet dead once sync follows it with --new-chain" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            startedAgainAndUsed chains home
            followed home
            txsOn home chain `shouldReturn` [(TxOutgoing, -32260, Nothing), (TxIncoming, 100000, Nothing)]

      it "leaves the wallet without a coin once sync follows it with --new-chain" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            startedAgainAndUsed chains home
            followed home
            coinsOn home chain `shouldReturn` []

      it "is synced with as any chain after sync followed it with --new-chain" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            startedAgainAndUsed chains home
            followed home
            mine chains chain 1
            (notSyncedOn chain =<< syncNow home) `shouldReturn` Nothing

    -- portfolio0 and portfolio1 of the wallet synced at block 102. Blocks
    -- 102 and 103 of a new chain replace it. Then portfolio0 pays, and
    -- the sync that follows its sending reads portfolio0 alone: the wallet
    -- holds portfolio0 on the new chain, and portfolio1 at a block that
    -- chain does not have.
    describe ("A statement of report on " <> networkOf chain <> ", after a reorganisation that the sync of one portfolio alone saw") $ do
      let onePortfolioSynced chains home = do
            newTestPortfolio home
            switchTo home 0 1
            _ <- receiveOn home chain "bip44"
            switchTo home 0 0
            _ <- syncedOn chain home
            _ <- takeOff chains chain 1
            mine chains chain 2
            void $ pay chains chain home testMnemonic [outsideAddress chain <> ":0.0003", "--fee-rate", "10"]

      it "is refused, names the portfolio whose block the chain replaced and the height of that block, and writes no file" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            onePortfolioSynced chains home
            let file = home </> "balances.pdf"
            run <- hw home ["report", file, "--balances"] []
            run
              `shouldSatisfy` printedSentence
                ( "The block that the last sync of portfolio1 on "
                    <> Text.pack (networkOf chain)
                    <> " reached, at height 102, was not in the chain at a later sync of another portfolio: the statement would count blocks that the chain may have replaced. Run hw sync first"
                )
            doesFileExist file `shouldReturn` False

      it "is made after the sync that the refusal asks for" $
        onChain chain $ \chains ->
          withPaidWallet chains chain $ \home -> do
            onePortfolioSynced chains home
            _ <- syncedOn chain home
            let file = home </> "balances.pdf"
            run <- hw home ["report", file, "--balances"] []
            runExit run `shouldBe` ExitSuccess
            doesFileExist file `shouldReturn` True

    -- The payment pays 2 satoshis per byte, 226 × 2 = 452 of fee, and
    -- its replacement 20, 226 × 20 = 4520. Block 103 held the replacement.
    -- In the chain that took its place, block 103 holds the first payment
    -- instead, under block 104: 2 confirmations, and 3 for the payment
    -- received. Only Bitcoin replaces a payment.
    when (chain == Btc) $ describe "A replacement made with bumpfee on btcreg, undone by a reorganisation that confirms the payment it replaced" $ do
      let undone chains home = do
            stuck <- pay chains Btc home testMnemonic [outsideAddress Btc <> ":0.0003", "--fee-rate", "2"]
            _ <- syncedOn Btc home
            first <- rawTxOf chains Btc (Text.pack stuck)
            replacement <- replacedWith chains Btc home testMnemonic stuck 20
            mine chains Btc 1
            _ <- syncedOn Btc home
            _ <- takeOff chains Btc 1
            forgetMempool chains Btc
            sendRawTx chains Btc first
            mine chains Btc 2
            _ <- syncedOn Btc home
            return (stuck, replacement)

      it "leaves the first payment confirmed, and its replacement dead" $
        onChain chain $ \chains ->
          withPaidWallet chains Btc $ \home -> do
            _ <- undone chains home
            listed <- txsOn home Btc
            listed `shouldMatchList` [(TxOutgoing, -30452, Just 2), (TxOutgoing, -34520, Nothing), (TxIncoming, 100000, Just 3)]

      it "names the first payment as what took the place of the replacement" $
        onChain chain $ \chains ->
          withPaidWallet chains Btc $ \home -> do
            (stuck, replacement) <- undone chains home
            deadOn home Btc `shouldReturn` [(replacement, [stuck])]

      -- 100000 - 30000 - 452 = 69548
      it "leaves the change of the first payment as the one coin of the wallet" $
        onChain chain $ \chains ->
          withPaidWallet chains Btc $ \home -> do
            _ <- undone chains home
            coinsOn home Btc `shouldReturn` [(69548, 2, True)]

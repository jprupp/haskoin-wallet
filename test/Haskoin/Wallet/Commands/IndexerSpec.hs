{-# LANGUAGE OverloadedStrings #-}

-- | What the commands of the indexer of hw say of a failure of the
-- indexer, in the words of hw: the indexer's own sentence may name the
-- options of its own program, which hw does not have
module Haskoin.Wallet.Commands.IndexerSpec (spec) where

import Haskoin (bch, btc)
import Haskoin.Indexer.Embedded (Failure (..), Guarded (..), LockRefusal (..), Short (..), ShortFor (..))
import Haskoin.Wallet.Commands.Indexer (failureSentence)
import Test.Hspec

spec :: Spec
spec = do
  roomSpec
  lockSpec
  damageSpec

roomSpec :: Spec
roomSpec =
  describe "A drive with too little room for the indexer" $ do
    -- 29.5 GB free shows as 29 GB: whole gigabytes, rounded down. The
    -- node of btc needs 22 GB and its index 9 GB: 22 + 9 = 31 GB.
    it "is refused with the room the node and the index need, when they share the drive" $
      failureSentence btc (TooLittleRoom (Short "/home/you/.hw/indexer/btc/node" NodeAndIndex 29500000000 31000000000 "the sentence of the indexer"))
        `shouldBe` "The drive of /home/you/.hw/indexer/btc/node has 29 GB free, and the indexer of btc needs 31 GB there: 22 GB for its node, and 9 GB for its index. Free some room on that drive."

    -- The node of bch needs 10 GB
    it "is refused with the room of the node alone, when the index is on another drive" $
      failureSentence bch (TooLittleRoom (Short "/mnt/node" NodeOnly 4000000000 10000000000 "the sentence of the indexer"))
        `shouldBe` "The drive of /mnt/node has 4 GB free, and the indexer of bch needs 10 GB there for its node. Free some room on that drive."

lockSpec :: Spec
lockSpec =
  describe "A folder of the indexer that a start cannot lock" $ do
    it "is held by another indexer when another process holds its lock" $
      failureSentence btc (FolderLocked IndexFolder "/home/you/.hw/indexer/btc" HeldElsewhere)
        `shouldBe` "Another indexer of btc runs on /home/you/.hw/indexer/btc already."

    -- No other indexer: the drive refused the lock file
    it "says why in the words of the indexer when its lock file cannot be used" $
      failureSentence btc (FolderLocked IndexFolder "/home/you/.hw/indexer/btc" (Unusable "/home/you/.hw/indexer/btc/lock" "permission denied"))
        `shouldBe` "The indexer cannot use /home/you/.hw/indexer/btc/lock, which keeps a second indexer off the folder /home/you/.hw/indexer/btc: permission denied."

damageSpec :: Spec
damageSpec =
  describe "An index of the indexer that is damaged" $
    it "is to be deleted and built again, with the two commands of hw that do it" $
      failureSentence btc (IndexDamaged "the sentence of the indexer")
        `shouldBe` "The index of the indexer of btc is damaged, or an earlier version of hw made it, and it must be built again. Delete it, then start the indexer again:\n  hw deleteindexer --network btc\n  hw startindexer --network btc"

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What indexerstatus reads in the health check of the indexer of hw:
-- how far its sync is, and the addresses it refuses.
--
-- The indexer answers @\/health@ as Haskoin Store 4 does, with the
-- checks that haskoin-client reads, and with a check of its own,
-- @wallet@, whose data haskoin-client keeps as it is. hw reads the numbers
-- of the checks, never their sentences, which are written for a person
-- and may change from one version of the indexer to the next.
--
-- = How far the sync is
--
-- The data of the check @wallet@ gives the height of the newest block of
-- the index in every state, null before its first block. The height of
-- the chain comes from different checks at each stage of the indexer:
--
-- * In a first sync, the check @preparation@ is there and fails. It
--   holds the height of the node's best header. While the index reads
--   the blocks that the node has, @first-sync@ in the data of @wallet@
--   holds the node's best block.
--
-- * Once the first sync ended, the check @blocks@ holds the height of the
--   node's best header, and the check @node@ says whether the index
--   follows the node. The index syncs again while it reads the blocks
--   that the node got while it was stopped (@checking@ of @node@), and
--   while the node downloads the chain again, as Bitcoin Core does after
--   some days off.
--
-- A report whose check @wallet@ gives no height of the index is not one
-- of the indexer of hw: it shows no sync.
module Haskoin.Wallet.Indexer.Health
  ( syncShown,
    refusedAddresses,
  )
where

import Data.Bytewise.Json (Parser, Value, parseMaybe, withObject, (.:))
import Data.Maybe (catMaybes, isNothing, listToMaybe, mapMaybe)
import Haskoin (BlockHeight)
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Indexer.Answer (SyncShown (..))

-- | How far the sync of the index is, from the checks of its health, if
-- the check @wallet@ gives the height of the index
syncShown :: Store.Health -> Maybe SyncShown
syncShown health = shown <$> listToMaybe (mapMaybe (walletData indexHeight) details)
  where
    shown = \case
      Just height | null preparations && all follows nodes -> SyncEnded height
      indexed -> SyncRuns indexed (maximumMaybe chain)
    details = (.detail) <$> health.checks
    preparations = [preparation | Store.PreparationDetail preparation <- details]
    nodes = [node | Store.NodeDetail node <- details]
    blocks = [block | Store.BlocksDetail block <- details]
    chain = catMaybes (map (.headers) preparations <> map (.headers) blocks) <> mapMaybe (walletData firstSyncNode) details
    -- The index follows its node: the node answers and has the chain of
    -- the network, and the index has not stopped, and is not reading the
    -- blocks that the node got before its start
    follows :: Store.NodeHealth -> Bool
    follows node = node.rpc && node.synced && isNothing node.stop && isNothing node.checking

-- | The addresses the index refuses until a new first sync, which the
-- check @wallet@ counts
refusedAddresses :: Store.Health -> Integer
refusedAddresses health = sum (catMaybes (walletData refused . (.detail) <$> health.checks))
  where
    refused = withObject "wallet" (.: "refused-addresses")

-- | The height of the newest block of the index, in the data of the
-- check @wallet@: null before its first block
indexHeight :: Value -> Parser (Maybe BlockHeight)
indexHeight = withObject "wallet" (.: "height")

-- | The height of the node's best block, in the data of the check
-- @wallet@ while the index reads the blocks that the node has. Its
-- @first-sync@ is null once the index follows the node.
firstSyncNode :: Value -> Parser BlockHeight
firstSyncNode = withObject "wallet" $ \fields ->
  fields .: "first-sync" >>= withObject "first-sync" (.: "node-height")

-- | A field of the data of the check @wallet@, if the check is that one
-- and holds the field
walletData :: (Value -> Parser a) -> Store.Detail -> Maybe a
walletData field = \case
  Store.OtherDetail "wallet" value -> parseMaybe field value
  _ -> Nothing

-- | The highest of the heights, if there is one
maximumMaybe :: [BlockHeight] -> Maybe BlockHeight
maximumMaybe [] = Nothing
maximumMaybe heights = Just (maximum heights)

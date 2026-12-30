{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The best block of each network the wallet synced with: what the
-- confirmations are counted from ('confirmationsHeight' has the one
-- exception), and what the lock time of a new transaction is drawn from.
-- Also the two blocks each pool keeps of its
-- last sync: the block the sync reached, which tells that pool whether the
-- chain moved under it, and whose time says up to when the pool knows the
-- network, and a settled block below it, which tells whether the store is
-- still on the chain of that sync at all. With the block it reached, a
-- pool keeps whether a later sync of another pool still found that block
-- in the chain (the type t'Staleness'): this tells whether the pools of a
-- network read one state of the chain. Beside them is the clock time at
-- which that sync ended, which says when the wallet last asked (the type
-- t'LastSync').
module Haskoin.Wallet.Database.BestBlock
  ( BestBlock (..),
    getBest,
    bestHeight,
    updateBest,
    SyncedBlock (..),
    asSynced,
    holdInMain,
    blocksReadAt,
    syncedBlock,
    Staleness (..),
    LastReached (..),
    lastReached,
    reachedByOthers,
    markOthers,
    settledBlock,
    settledDepth,
    settledHeightBelow,
    LastSync (..),
    lastSync,
    lastSyncPairs,
    parseLastSync,
    poolEverSynced,
    updateSyncedBlock,
    staleHeight,
    confirmationsHeight,
    getConfirmations,
  )
where

import Conduit (MonadUnliftIO)
import Control.Monad (forM, join, void)
import Control.Monad.Except
import Control.Monad.Reader (MonadTrans (lift))
import Data.Bytewise.Json (Object, Pair, Parser, object, withObject, (.:), (.=))
import qualified Data.Bytewise.Json as Json
import Data.List (sort)
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word32)
import Database.Esqueleto.Legacy (Value (..), distinct, from, select, val, where_, (!=.), (&&.), (==.), (^.))
import qualified Database.Persist as P
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Database
import Haskoin.Wallet.Failure (Failure, failureSaying)
import Haskoin.Wallet.Network (HwNetwork, NetworkRecord)
import Haskoin.Wallet.Util (jsonTime, liftMaybe)
import Numeric.Natural (Natural)

{- The best block in the database -}

-- | The best block of a network as the last sync left it
data BestBlock = BestBlock
  { blockHash :: !BlockHash,
    blockHeight :: !BlockHeight,
    -- | When it was mined, by its header, in seconds of Unix time. None for
    -- a block stored by an hw that kept no time, until the next sync.
    blockTime :: !(Maybe Word32)
  }
  deriving (Eq, Show)

-- | The best block of a network as the last sync left it, or nothing
-- before the first sync. A stored block that does not read is refused, as
-- every row that does not read. Every sync stores the block again.
getBest :: (MonadUnliftIO m, NetworkRecord net) => net -> ExceptT Failure (DB m) (Maybe BestBlock)
getBest net = do
  rowM <- lift $ P.get (bestKey net)
  forM rowM $ \row ->
    liftMaybe (failureSaying ("The stored best block of " <> net.name <> " does not read: sync stores it again")) $ do
      hash <- hexToBlockHash (dBBestBestBlock row)
      height <- word32 (dBBestBestHeight row)
      time <- traverse word32 (dBBestBestTime row)
      return $ BestBlock hash height time

-- | A height or a time, which a column holds as an integer
word32 :: Int -> Maybe Word32
word32 stored
  | stored >= 0 && stored <= fromIntegral (maxBound :: Word32) = Just (fromIntegral stored)
  | otherwise = Nothing

-- | The height of the best block of a network, which the newest sync of
-- any pool there reached. What a pool shows or spends counts its
-- confirmations up to 'confirmationsHeight' instead, which is this height
-- unless the pool is stale.
bestHeight :: (MonadUnliftIO m, NetworkRecord net) => net -> ExceptT Failure (DB m) (Maybe BlockHeight)
bestHeight net = fmap (.blockHeight) <$> getBest net

-- | Store the best block of a network, with the time its header gives, in
-- place of the one before: the sync does so once it is done
updateBest :: (MonadUnliftIO m, NetworkRecord net) => net -> BlockHash -> BlockHeight -> Word32 -> DB m ()
updateBest net hash height time =
  P.repsert (bestKey net) $
    DBBest
      { dBBestNetwork = cs net.name,
        dBBestBestBlock = blockHashToHex hash,
        dBBestBestHeight = fromIntegral height,
        dBBestBestTime = Just (fromIntegral time)
      }

-- | The row of the best block of a network, keyed by the network's name
bestKey :: (NetworkRecord net) => net -> P.Key DBBest
bestKey net = DBBestKey (cs net.name)

{- The blocks of a pool -}

-- | A block of the chain a pool synced with, by its hash and its height
data SyncedBlock = SyncedBlock
  { syncedHash :: !BlockHash,
    syncedHeight :: !BlockHeight
  }
  deriving (Eq, Show)

-- | A block of the store as a pool keeps one
asSynced :: Store.BlockData n -> SyncedBlock
asSynced block = SyncedBlock (headerHash block.header) block.height

-- | Whether a block is in the main chain of a store, by the blocks the
-- store has at its height, which are among those given: the one there
-- that is in the main chain has the same hash. A store also lists the
-- blocks that a reorganisation left out of its main chain.
holdInMain :: [Store.BlockData n] -> SyncedBlock -> Bool
holdInMain blocks block = block `elem` [asSynced b | b <- blocks, b.main]

-- | The blocks at the heights given that a sync read, by what the store has
-- now: the best block that the newest sync kept, the heights, and the
-- blocks of one answer of the store at all of these heights. They are the
-- blocks of the main chain there, when that chain still holds the best
-- block and at the heights up to it.
--
-- A height alone does not name a block that a sync read: the chain may have
-- replaced it since, and the block there now never held the transactions
-- that the wallet has at that height. A block has all its ancestors in its
-- chain. So under a best block that is still there, nothing was replaced.
-- When the best block is gone, a lower block may still be the one read, and
-- the store cannot tell: none is given.
blocksReadAt :: BestBlock -> [BlockHeight] -> [Store.BlockData n] -> [SyncedBlock]
blocksReadAt best heights blocks
  | blocks `holdInMain` SyncedBlock best.blockHash best.blockHeight =
      [asSynced b | b <- blocks, b.main, b.height `elem` heights, b.height <= best.blockHeight]
  | otherwise = []

-- | The block the last sync of a pool reached, or nothing before its
-- first sync. A stored block that does not read is refused, as every row
-- that does not read: taking it for no block at all would hide why the
-- sync looks at everything. A full sync makes no such check and stores the
-- block again.
syncedBlock :: (MonadUnliftIO m) => Pool n -> ExceptT Failure (DB m) (Maybe SyncedBlock)
syncedBlock = storedBlock dBSyncedBlockBlock dBSyncedBlockHeight

-- | Whether the block that the last sync of a pool reached was still in
-- the chain at the last sync of any pool of its network.
--
-- The chain sometimes replaces its last blocks with others: a
-- reorganisation. A sync that then ends for one pool alone, as when the
-- store fails partway or after a sending, leaves the other pools of the
-- network with what they read in the blocks that were replaced. Their
-- balances and those of the pool that synced are of two states of the
-- chain that never stood together, and nothing a pool keeps of its own
-- sync shows it: the blocks two pools reached are most often at two
-- heights, since the chain that replaces a block ends higher. So each
-- sync says it of the other pools, while it has the store at hand: it
-- asks whether the block each of them reached is still in the main
-- chain, and keeps the answer in their rows ('markOthers').
--
-- Every sync of a pool that works writes the answer again for every
-- other pool of its network, both ways, and takes its own pool for in
-- the chain. So after any sync, the pools that are not stale all reached
-- a block of one chain, the main chain of the store at that sync: what
-- they hold can be added up. A statement of report and the figures of
-- activity refuse to rest on a pool that is stale
-- ('Haskoin.Wallet.Report.Statement.refuseStaleBlock'), and so does the
-- confirmation of a payment of that pool. The views still show the pool,
-- as its own last sync left it, and count its confirmations up to the
-- block of that sync ('confirmationsHeight'), and portfolios --json says
-- it (the type t'LastSync'). A payment from the pool is asked about first
-- ('staleHeight'). The sync of the pool ends it.
data Staleness
  = -- | The block was in the main chain of the store at the last sync of
    -- any pool of the network
    InMainChain
  | -- | A later sync of another pool did not find the block in the main
    -- chain of its store: the chain replaced it, or the store of that
    -- sync had not reached it
    Stale
  deriving (Eq, Show)

-- | The staleness that the column of a row holds
stalenessOf :: Bool -> Staleness
stalenessOf stale = if stale then Stale else InMainChain

-- | The block the last sync of a pool reached, as one read of its row
-- gives it
data LastReached = LastReached
  { -- | The block the sync reached ('syncedBlock')
    reachedBlock :: !SyncedBlock,
    -- | When that block was mined, by its header, in seconds of Unix time
    reachedTime :: !Word32,
    -- | Whether a later sync of another pool still found it in the chain
    reachedStaleness :: !Staleness
  }
  deriving (Eq, Show)

-- | The block the last sync of a pool reached, with the time it was
-- mined and whether it is stale, or nothing before the first sync of the
-- pool. The block, with its time, is what a statement of report names
-- as the block a portfolio knows the network up to, and dates
-- ("Haskoin.Wallet.Report.Statement"), and what says where the figures
-- of activity stop ("Haskoin.Wallet.Activity"). Both refuse to rest on
-- a block that is stale.
--
-- They come from one read of the row, so that a block always has its
-- time. They are refused when the block or its time does not read.
--
-- The best block of a network has a time too ('getBest'), and it is not
-- this one: it is the block of the newest sync of any portfolio there. A
-- sync reads the portfolios one after the other, and the sync that
-- follows a sending reads those of the payment alone, so a portfolio is
-- often behind the best block of its network. What it knows stops at its
-- own block.
lastReached :: (MonadUnliftIO m) => Pool n -> ExceptT Failure (DB m) (Maybe LastReached)
lastReached =
  storedOf $ \row ->
    LastReached
      <$> blockOf dBSyncedBlockBlock dBSyncedBlockHeight row
      <*> word32 (dBSyncedBlockTime row)
      <*> Just (stalenessOf (dBSyncedBlockStale row))

-- | The blocks that the last syncs of the other pools of the network of
-- a pool reached, each once: those of every other portfolio of the
-- database, of any wallet. A sync asks its store about them
-- (@seenChain@ of "Haskoin.Wallet.Sync"). A row whose block does not
-- read gives none: what goes by that block refuses it ('lastReached').
--
-- One query gives the blocks and not the rows: after a sync of every
-- portfolio they all reached one block, however many they are.
reachedByOthers :: (MonadUnliftIO m) => Pool n -> DB m [SyncedBlock]
reachedByOthers pool = do
  blocks <-
    select . distinct . from $ \row -> do
      where_ $ row ^. DBSyncedBlockNetwork ==. val (poolNetworkName pool) &&. row ^. DBSyncedBlockPortfolio !=. val pool.poolPortfolio
      return (row ^. DBSyncedBlockBlock, row ^. DBSyncedBlockHeight)
  return [block | (Value hash, Value height) <- blocks, Just block <- [SyncedBlock <$> hexToBlockHash hash <*> word32 height]]

-- | Say again of every other pool of the network of a pool whether the
-- block it reached is stale (the type t'Staleness'): it is when the block is
-- among those given, which are the ones that the store of the sync of
-- the pool does not have in its main chain (@chainSeen@ of
-- "Haskoin.Wallet.Sync"). Every other one is in the chain again,
-- whatever an earlier sync said of it.
--
-- The sync of a pool does so once it is done, with the block of its own
-- pool ('updateSyncedBlock'), and inside its savepoint: a sync that is
-- undone leaves what the sync before it said.
markOthers :: (MonadUnliftIO m) => Pool n -> [SyncedBlock] -> DB m ()
markOthers pool staleBlocks = do
  P.updateWhere others [DBSyncedBlockStale P.=. False]
  void . flatForM staleBlocks $ \block ->
    P.updateWhere
      (others <> [DBSyncedBlockBlock P.==. blockHashToHex block.syncedHash, DBSyncedBlockHeight P.==. fromIntegral block.syncedHeight])
      [DBSyncedBlockStale P.=. True]
  where
    others = [DBSyncedBlockNetwork P.==. poolNetworkName pool, DBSyncedBlockPortfolio P.!=. pool.poolPortfolio]

-- | The settled block of a pool: the block of the main chain that stood
-- 'settledDepth' blocks below the one its last sync reached, or nothing
-- before its first sync. It is stored with the block the sync reached, and
-- refused like it when it does not read.
--
-- The block a sync reached is at the tip of the chain, where a
-- reorganisation replaces blocks every so often: a store that no longer
-- has it tells nothing more than that. No reorganisation reaches the
-- settled block. A store whose main chain does not hold it is behind the
-- wallet by more than a reorganisation, or on another chain, and the sync
-- refuses to follow it (@chainSeen@ of "Haskoin.Wallet.Sync").
--
-- hw pins no list of blocks in its code for this, as a node of Bitcoin
-- Cash does: such a list is old by the time it ships, and tells only that
-- a store is on another network. The block the wallet saw by itself is
-- always recent, on every network, and needs no upkeep.
settledBlock :: (MonadUnliftIO m) => Pool n -> ExceptT Failure (DB m) (Maybe SyncedBlock)
settledBlock = storedBlock dBSyncedBlockSettledBlock dBSyncedBlockSettledHeight

-- | How far below the block a sync reached the settled block of a pool
-- stands: a hundred blocks, the depth at which the rules of the chain
-- themselves take a block for settled, since a coinbase can be spent from
-- there.
settledDepth :: BlockHeight
settledDepth = 100

-- | The height of the settled block below a block at the height given:
-- 'settledDepth' blocks below, or the first block of a chain that is
-- shorter
settledHeightBelow :: BlockHeight -> BlockHeight
settledHeightBelow height = height - min height settledDepth

-- | One of the two blocks the row of a pool holds, read by its columns
storedBlock :: (MonadUnliftIO m) => (DBSyncedBlock -> Text) -> (DBSyncedBlock -> Int) -> Pool n -> ExceptT Failure (DB m) (Maybe SyncedBlock)
storedBlock hashOf heightOf = storedOf (blockOf hashOf heightOf)

-- | A block as two columns of the row of a pool hold it, or nothing when
-- one of them does not read
blockOf :: (DBSyncedBlock -> Text) -> (DBSyncedBlock -> Int) -> DBSyncedBlock -> Maybe SyncedBlock
blockOf hashOf heightOf row = SyncedBlock <$> hexToBlockHash (hashOf row) <*> word32 (heightOf row)

-- | What the function given reads in the row of a pool, or nothing before
-- the first sync of the pool. A row in which it reads nothing is refused.
storedOf :: (MonadUnliftIO m) => (DBSyncedBlock -> Maybe a) -> Pool n -> ExceptT Failure (DB m) (Maybe a)
storedOf readIn pool = do
  rowM <- lift $ P.get (syncedBlockKey pool)
  forM rowM $ liftMaybe (failureSaying "The block the last sync of the portfolio reached does not read: sync --full stores it again") . readIn

-- | The last sync of a pool that worked, as portfolios shows it: when it
-- ended, the block it reached, and whether that block is stale.
--
-- The two times answer two questions, and neither stands for the other.
-- The time of the block says how far the wallet read the chain. The time
-- of the sync says when the wallet last asked. They differ by hours on a
-- chain that finds few blocks, and by any length of time with a server
-- that is behind: the wallet then asked a moment ago, and knows an old
-- chain. A program that shows the wallet after a restart needs both.
--
-- The hash is the text the row holds, and is not read as a hash: a view
-- only shows it, and must not fail on one that does not read, as for
-- 'poolEverSynced'. What goes by the block reads it with 'syncedBlock'.
data LastSync = LastSync
  { -- | When the sync ended, by the clock of the computer
    lastSyncTime :: !UTCTime,
    -- | The hash of the block it reached, in hexadecimal
    lastSyncBlock :: !Text,
    lastSyncHeight :: !BlockHeight,
    -- | When that block was mined, by its header
    lastSyncBlockTime :: !UTCTime,
    -- | Whether a later sync of another pool still found it in the chain
    lastSyncStaleness :: !Staleness
  }
  deriving (Eq, Show)

-- | The two keys that the last sync of a pool has in the JSON of its
-- network: @lastsync@, what that sync did, which is null before the first
-- one, and beside it @stale@, what a later sync of another pool said of
-- it. Before the first sync there is no block that the chain could have
-- replaced, so @stale@ is false. It is a key of its own because a program
-- goes by it to ask for a sync, and then needs no case for the null.
lastSyncPairs :: Maybe LastSync -> [Pair]
lastSyncPairs syncM =
  [ "lastsync" .= (reached <$> syncM),
    "stale" .= (fmap lastSyncStaleness syncM == Just Stale)
  ]
  where
    reached :: LastSync -> Json.Value
    reached sync =
      object
        [ "time" .= jsonTime sync.lastSyncTime,
          "block" .= sync.lastSyncBlock,
          "height" .= sync.lastSyncHeight,
          "blocktime" .= jsonTime sync.lastSyncBlockTime
        ]

-- | Read back what 'lastSyncPairs' wrote among the keys of a network
parseLastSync :: Object -> Parser (Maybe LastSync)
parseLastSync onNet = do
  staleness <- stalenessOf <$> onNet .: "stale"
  mapM (reached staleness) =<< onNet .: "lastsync"
  where
    reached :: Staleness -> Json.Value -> Parser LastSync
    reached staleness = withObject "last sync" $ \o ->
      LastSync <$> o .: "time" <*> o .: "block" <*> o .: "height" <*> o .: "blocktime" <*> pure staleness

-- | The last sync of a pool that worked, or nothing before its first
-- one. A sync that fails writes no row ('updateSyncedBlock'), so it leaves
-- this one as it was.
lastSync :: (MonadUnliftIO m) => Pool n -> DB m (Maybe LastSync)
lastSync pool = fmap ofRow <$> P.get (syncedBlockKey pool)
  where
    ofRow row =
      LastSync
        { lastSyncTime = dBSyncedBlockSynced row,
          lastSyncBlock = dBSyncedBlockBlock row,
          lastSyncHeight = fromIntegral (dBSyncedBlockHeight row),
          lastSyncBlockTime = posixSecondsToUTCTime (fromIntegral (dBSyncedBlockTime row)),
          lastSyncStaleness = stalenessOf (dBSyncedBlockStale row)
        }

-- | Whether a sync of the pool ever finished. Before the first one, hw
-- has asked no server about the addresses of the pool, and what the
-- database says of them, no transaction and no coin, is not what the
-- chain says: the views of an address then say that it is not synced
-- (the type t'Haskoin.Wallet.Database.Address.AddressFunds'). An offline
-- computer stays there for good.
--
-- It asks whether the pool has a block, and does not read it: the views
-- of the addresses have no use for the block, and must not fail on one
-- that does not read ('syncedBlock').
poolEverSynced :: (MonadUnliftIO m) => Pool n -> DB m Bool
poolEverSynced pool = isJust <$> P.get (syncedBlockKey pool)

-- | Store the block a sync of a pool reached, with the time its header
-- gives, its settled block, and the clock time at which the sync ended,
-- in place of the ones before: the sync does so once it is done. A sync
-- that fails never comes here, or is undone, so the clock time is always
-- that of a sync that worked. The block is the best block of the store
-- of that sync, so it is in the chain (the type t'Staleness'): the same sync
-- says it of the other pools ('markOthers').
updateSyncedBlock :: (MonadUnliftIO m) => Pool n -> SyncedBlock -> Word32 -> SyncedBlock -> UTCTime -> DB m ()
updateSyncedBlock pool reached time settled ended =
  P.repsert (syncedBlockKey pool) $
    DBSyncedBlock
      { dBSyncedBlockPortfolio = pool.poolPortfolio,
        dBSyncedBlockNetwork = poolNetworkName pool,
        dBSyncedBlockBlock = blockHashToHex reached.syncedHash,
        dBSyncedBlockHeight = fromIntegral reached.syncedHeight,
        dBSyncedBlockTime = fromIntegral time,
        dBSyncedBlockSettledBlock = blockHashToHex settled.syncedHash,
        dBSyncedBlockSettledHeight = fromIntegral settled.syncedHeight,
        dBSyncedBlockSynced = ended,
        dBSyncedBlockStale = False
      }

-- | The row of the blocks of a pool
syncedBlockKey :: Pool n -> P.Key DBSyncedBlock
syncedBlockKey pool = DBSyncedBlockKey pool.poolPortfolio (poolNetworkName pool)

-- | The height of the block that the last sync of a pool reached when
-- that block is stale (the type t'Staleness'), and nothing for a pool
-- that is not stale or never synced. The confirmations of the pool stop
-- there ('confirmationsHeight'), and a payment from the pool names the
-- block when it asks whether to go on
-- ('Haskoin.Wallet.Commands.Payment.behindTheChain').
--
-- The block of a pool that is not stale is not read: what has no use for
-- it must not fail on one that does not read, as for 'poolEverSynced'.
staleHeight :: (MonadUnliftIO m) => Pool n -> ExceptT Failure (DB m) (Maybe BlockHeight)
staleHeight pool = join <$> storedOf ofRow pool
  where
    -- Nothing inside for a block in the main chain, and nothing at all
    -- for a height that does not read
    ofRow :: DBSyncedBlock -> Maybe (Maybe BlockHeight)
    ofRow row = case stalenessOf (dBSyncedBlockStale row) of
      Stale -> Just <$> word32 (dBSyncedBlockHeight row)
      InMainChain -> Just Nothing

{- Confirmations -}

-- | The height that the confirmations of the transactions and the coins
-- of a pool are counted up to: that of the best block of its network, or
-- nothing before the first sync there. For a pool that is stale
-- (the type t'Staleness'), it is the height of the block that its own last
-- sync reached, when that is the lower of the two.
--
-- A pool is often behind the best block of its network, which the newest
-- sync of any pool wrote. That sync found the block of this pool in its
-- chain, so the blocks up to the best one stand on the transactions of
-- this pool: each of them confirms what the pool holds.
--
-- The block of a stale pool was not in that chain. The best block then
-- stands on another branch, which this pool never read and which may not
-- have its transactions at all. A payment in the one block that the
-- chain replaced would gain confirmations from the very blocks that took
-- its place. So the count stops where the knowledge of the pool stops,
-- and it goes on from the best block again after the next sync of the
-- pool, or after a sync of another pool that finds the block in the chain
-- again. A stale pool stands above the best block when the newest sync
-- used a store that is behind. The best block then stays the limit: fewer
-- confirmations are the safe side for a payment that asks for some.
--
-- A listing reads this once, and counts each of its rows with
-- 'getConfirmations'.
confirmationsHeight :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT Failure (DB m) (Maybe BlockHeight)
confirmationsHeight pool = do
  bestM <- bestHeight pool.poolNetwork
  staleM <- staleHeight pool
  return . listToMaybe . sort $ catMaybes [bestM, staleM]

-- | The confirmations of a transaction or a coin at a block, counted up
-- to the height given, that of 'confirmationsHeight' for what a pool
-- holds: none in the mempool, one in the block at that height itself, and
-- one when the height is unknown or lower. They are counted as natural
-- numbers, which no height can overflow.
getConfirmations :: Maybe BlockHeight -> Store.BlockRef -> Natural
getConfirmations _ (Store.MemRef _) = 0
getConfirmations Nothing (Store.BlockRef _ _) = 1
getConfirmations (Just upTo) (Store.BlockRef height _)
  | upTo < height = 1
  | otherwise = fromIntegral upTo - fromIntegral height + 1

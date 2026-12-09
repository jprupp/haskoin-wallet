{-# LANGUAGE OverloadedRecordDot #-}

-- | The outputs of a transaction in preparation that a wallet recovered
-- from the mnemonic would not find.
--
-- A recovery looks along each chain of an account, and stops after the gap
-- of addresses with no transaction (BIP 44). What a transaction pays to an
-- address of the portfolio further than that is on the chain, under a key
-- of the wallet, and no recovery shows it. The author of a transaction
-- file chooses the index of its change, so a file can put the change
-- there, by mistake or on purpose. A view of such a transaction says so
-- before the user signs or sends it (the type t'PastGap', which
-- 'fillPastGap' fills in).
--
-- This is a warning, and no refusal. A user may pay an address far along a
-- chain for a reason, and a refusal would need a limit that no wallet
-- outgrows, which is what 'Haskoin.Wallet.Tx.Signing.furthestIndex' is
-- for. It is no question either: the view comes before the mnemonic or
-- the question of the command, which is where the user agrees.
--
-- Only a computer that has synced the portfolio can tell, since it knows
-- which addresses are in use. An offline computer generates no address
-- and never syncs: it has nothing to measure an index against, so its
-- views carry no such line, rather than one that is true of small wallets
-- alone. The coins that the transaction spends are no measure: anybody
-- with the public key of the account can pay a coin to any address.
--
-- The gap is the one of the configuration, which is also how far the
-- sync of this computer looks and how many addresses receive gives out
-- past the last one in use.
module Haskoin.Wallet.Database.PastGap
  ( fillPastGap,
    beyondGap,
  )
where

import Conduit (MonadUnliftIO)
import Control.Monad (forM)
import Control.Monad.Except (ExceptT)
import Control.Monad.Trans (lift)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as Set
import Haskoin (SoftPath, pathToList)
import Haskoin.Wallet.Database (DB, Pool)
import Haskoin.Wallet.Database.Account (accountKind, poolAccounts)
import Haskoin.Wallet.Database.Address (AddrType (..), chainPath, highestUsedUpTo)
import Haskoin.Wallet.Database.BestBlock (poolEverSynced)
import Haskoin.Wallet.Database.PendingTx (PendingTx (..), pendingTxs)
import Haskoin.Wallet.Database.TxInfo (MyOutputs (..), PastGap (..), TxInfo (..), TxSummary (..), txInPreparation)
import Haskoin.Wallet.Keys (AccountKind, PoolPath (..))
import Haskoin.Wallet.Tx.SignData (TxSignData (..))
import Numeric.Natural (Natural)

-- | The transaction of the pool with the outputs that a recovery with
-- the gap given would not find ('txInfoPastGap'). None for a transaction
-- on the chain, whose outputs the sync has found, and none for a pool
-- that never synced, which knows no address in use.
--
-- An address counts as one that a recovery reaches when it is in use, as
-- the last sync left it, or when the recovery will find it in use: a
-- pending transaction of the pool pays it, or this transaction does, and
-- it lies within the gap of the address before it that the recovery
-- reaches ('beyondGap'). So change at \/1\/30 is found when the same
-- transaction pays \/1\/15, and the last change address in use is \/1\/2.
-- A pending transaction in conflict pays nothing: it can no longer be
-- sent.
--
-- Each address in use is taken as reached, without a look at the
-- addresses before it: the sync found it, and a hole among the addresses
-- in use is not the doing of this transaction. The database is asked for
-- one address in use for each address that the transactions pay, never
-- for the whole chain, which may have a hundred thousand addresses.
fillPastGap :: (MonadUnliftIO m) => Natural -> Pool -> TxInfo -> ExceptT String (DB m) TxInfo
fillPastGap gap pool info = do
  synced <- lift $ poolEverSynced pool
  past <- if synced && txInPreparation info && not (null paid) then pastGapOf else return []
  return info {txInfoPastGap = past}
  where
    paid = myOutputsPath <$> Map.elems info.txInfoSummary.summaryMyOutputs
    pastGapOf = do
      pending <- pendingTxs pool
      accounts <- lift $ poolAccounts pool
      let awaited = paid <> [path | p <- pending, not p.pendingTxConflicted, path <- p.pendingTxData.txSignDataOutputPaths]
      fmap concat . forM (nubOrd (catMaybes (chainOf <$> paid))) $ \chain@(kind, internal) ->
        fmap concat . forM [accId | (accId, acc) <- accounts, accountKind acc == kind] $ \accId -> do
          let indexes = indexesOn chain
              pathAt = chainPath internal . fromIntegral
              addrType = if internal then AddrInternal else AddrExternal
          used <- lift $ Set.fromList . catMaybes <$> mapM (highestUsedUpTo accId addrType) (indexes awaited)
          return
            [ PastGap (PoolPath kind (pathAt index)) (pathAt <$> after) gap
              | (index, after) <- beyondGap gap used (Set.fromList (indexes awaited)),
                index `elem` indexes paid
            ]
    indexesOn chain paths = [index | path <- paths, Just (found, index) <- [chainIndexOf path], found == chain]
    chainOf = fmap fst . chainIndexOf

-- | The chain of a path of the pool, by the kind of its account and
-- whether it is the change chain, and its index there, when the path is
-- of one of the two chains
chainIndexOf :: PoolPath -> Maybe ((AccountKind, Bool), Natural)
chainIndexOf path =
  case pathToList (path.pathInAccount :: SoftPath) of
    [0, index] -> Just ((path.pathKind, False), fromIntegral index)
    [1, index] -> Just ((path.pathKind, True), fromIntegral index)
    _ -> Nothing

-- | The indexes of a chain, among those awaited, that a scan with the gap
-- given does not reach: each with the last index before it that the scan
-- does reach, if any, in rising order.
--
-- The scan walks up the chain, and asks about every index below the gap
-- past the last one it found in use: with nothing in use, the indexes 0
-- to 19 for a gap of 20, and with the index 2 in use, the indexes up to
-- 22. It reaches an index in use (the first set) in any case, as the
-- database has it. It reaches an awaited index (the second set: one that
-- a transaction not on the chain yet pays) when the index is one it asks
-- about. An awaited index it reaches is in use by then, so the walk goes
-- on from there. One it does not reach leaves the walk where it was.
beyondGap :: Natural -> Set Natural -> Set Natural -> [(Natural, Maybe Natural)]
beyondGap gap used awaited = walk Nothing (Set.toAscList (used <> awaited))
  where
    walk _ [] = []
    walk lastM (index : rest)
      | index `Set.member` used || index < maybe 0 (+ 1) lastM + gap = walk (Just index) rest
      | otherwise = (index, lastM) : walk lastM rest

{-# LANGUAGE OverloadedRecordDot #-}

-- | The raw transactions the coins come from, which signing needs to know
-- what each input spends. A raw transaction is kept as long as a coin of
-- the wallet, of any account, comes from it. The sync drops the parents of
-- the coins that are gone and the transactions it retires, a full sync
-- drops every one without a coin, and the abandon of a sent transaction
-- drops it, once no coin comes from them.
module Haskoin.Wallet.Database.RawTx where

import Conduit (MonadUnliftIO)
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader (MonadTrans (lift))
import Data.Maybe (isJust)
import qualified Data.Serialize as S
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import Database.Esqueleto.Legacy as E
import qualified Database.Persist as P
import Haskoin
import Haskoin.Wallet.Database
import Haskoin.Wallet.Util (liftMaybe)

-- | Store a raw transaction under its id, in place of the one stored
-- there, if any
insertRawTx :: (MonadUnliftIO m) => Tx -> DB m ()
insertRawTx tx = do
  let hash = hashBytes $ txHash tx
      key = DBRawTxKey hash
  P.repsert key $ DBRawTx hash (S.encode tx)

-- | The raw transaction a coin comes from, which must be stored. The sync
-- stores it with the coin; a full sync fetches it when it is missing or
-- damaged.
getRawTx :: (MonadUnliftIO m) => TxHash -> ExceptT String (DB m) Tx
getRawTx hash =
  lookupRawTx hash
    >>= liftMaybe ("The raw transaction " <> cs (txHashToHex hash) <> " of a coin is missing: sync --full fetches it")

-- | The raw transaction, if it is stored
lookupRawTx :: (MonadUnliftIO m) => TxHash -> ExceptT String (DB m) (Maybe Tx)
lookupRawTx hash = do
  rowM <- lift $ P.get (DBRawTxKey $ hashBytes hash)
  forM rowM $ liftEither . S.decode . dBRawTxBlob

-- | Whether the raw transaction is stored
hasRawTx :: (MonadUnliftIO m) => TxHash -> DB m Bool
hasRawTx hash = isJust <$> P.get (DBRawTxKey $ hashBytes hash)

-- | Those of the transactions whose raw transaction is not stored
missingRawTxs :: (MonadUnliftIO m) => [TxHash] -> DB m [TxHash]
missingRawTxs = filterM (fmap not . hasRawTx)

-- | Those of the transactions whose raw transaction is missing or damaged.
-- A raw transaction is named by its hash, so one that reads and hashes to
-- its key is exactly right, and fetching it again would add nothing.
unsoundRawTxs :: (MonadUnliftIO m) => [TxHash] -> DB m [TxHash]
unsoundRawTxs = filterM (fmap not . sound)
  where
    sound hash = do
      rowM <- P.get (DBRawTxKey $ hashBytes hash)
      return $ case S.decode . dBRawTxBlob <$> rowM of
        Just (Right tx) -> txHash tx == hash
        _ -> False

-- | Delete the raw transaction, if it is stored
deleteRawTx :: (MonadUnliftIO m) => TxHash -> DB m ()
deleteRawTx hash = P.delete (DBRawTxKey $ hashBytes hash)

-- | Drop those of the given raw transactions that no coin comes from, and
-- say how many went
dropRawTxsWithoutCoins :: (MonadUnliftIO m) => [TxHash] -> DB m Int
dropRawTxsWithoutCoins hashes = do
  unused <- filterM (fmap not . coinComesFrom) hashes
  forM_ unused deleteRawTx
  return $ length unused

-- | Whether a coin of the wallet, of any account, is an output of the
-- transaction. The index of the coins by outpoint holds the bytes of the
-- outpoint, the hash first, so the coins of a transaction are a range of
-- it, from the lowest index to the highest.
coinComesFrom :: (MonadUnliftIO m) => TxHash -> DB m Bool
coinComesFrom hash = do
  found <- selectOne . from $ \c -> do
    where_ $
      c ^. DBCoinOutpoint >=. val (outpointBytes (OutPoint hash minBound))
        &&. c ^. DBCoinOutpoint <=. val (outpointBytes (OutPoint hash maxBound))
    return $ c ^. DBCoinOutpoint
  return $ isJust found

-- | Drop every raw transaction that no coin comes from, and say how many
-- went: the sweep of a full sync, which also cleans up after the versions
-- of hw that kept every raw transaction
dropOrphanRawTxs :: (MonadUnliftIO m) => ExceptT String (DB m) Int
dropOrphanRawTxs = do
  outpoints <- lift . select . from $ \c -> return (c ^. DBCoinOutpoint)
  parents <- liftEither $ mapM (fmap (.hash) . bytesToOutpoint . unValue) outpoints
  stored <- lift . select . from $ \r -> return (r ^. DBRawTxHash)
  hashes <- liftEither $ mapM (bytesToHash . unValue) stored
  let orphans = [hash | hash <- hashes, hash `Set.notMember` Set.fromList parents]
  lift $ forM_ orphans deleteRawTx
  return $ length orphans

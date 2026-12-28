{-# LANGUAGE OverloadedRecordDot #-}

-- | The pending transactions of the wallet that hold a coin which a
-- transaction of a file spends.
--
-- A pending transaction holds the coins it spends, and those of a payment
-- it replaces ('pendingHolders'). importtx refuses a file that spends such a
-- coin. signtx and broadcast take it with --input, since they keep
-- nothing of the file: a replacement made on another computer of the
-- wallet is such a file, and so is a payment signed again from a file
-- that was kept. The network keeps one transaction for a coin, so the
-- pending transaction or the one of the file never confirms. The wallet
-- said nothing of it, and the user who sent the file learned of it from
-- the next sync, or not at all when that sync failed.
--
-- So a view of a transaction read from a file names each such pending
-- transaction with the coin (the type t'Rival', which 'fillRivals' fills
-- in), before the secret or the question of the command. It is a warning
-- and no refusal: the user may want the file sent in place of the
-- pending transaction.
--
-- Only a computer that holds the pending transaction can tell. An
-- offline signer holds none, and shows no such line.
module Haskoin.Wallet.Database.Rival
  ( fillRivals,
  )
where

import Conduit (MonadUnliftIO)
import Control.Monad (forM)
import Control.Monad.Except (ExceptT)
import Control.Monad.Trans (lift)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Haskoin (Network, Tx (..), TxHash, TxIn (..), txHash)
import Haskoin.Wallet.Database (DB, Pool)
import Haskoin.Wallet.Database.PendingTx (PendingTx (..), coinExists, pendingHolders, pendingTxShownHash)
import Haskoin.Wallet.Database.Portfolio (Place (..), poolPlace)
import Haskoin.Wallet.Database.TxInfo (CoinHold (..), Rival (..), TxInfo (..), txInPreparation)
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Network (HwNetwork)
import Haskoin.Wallet.Tx.SignData (TxSignData (..), nosigHash)

-- | The transaction of the signing data, on its network, with the
-- pending transactions of the wallet that hold a coin it spends
-- ('txInfoRivals'), of any portfolio: one of another portfolio than the
-- pool given, the portfolio of the view, is named with its own. Every
-- holder of a coin is named ('pendingHolders'): a payment that was sent
-- and its pending replacement both spend the coin.
--
-- Four pending transactions are no rivals:
--
-- * The transaction itself, as the wallet holds it: the file of a
--   pending transaction is that transaction.
--
-- * One that the transaction names as replaced and whose coin it spends.
--   It is a replacement of that one, which the view says on its line
--   \"Replaces\".
--
-- * One that names the transaction as the one it replaces: the
--   replacement that bumpfee left pending. It is sent after the
--   transaction, and takes its place.
--
-- * One in conflict. It can no longer be sent, as its own view says, so
--   the file takes nothing from it.
fillRivals :: (MonadUnliftIO m, HwNetwork n) => Network n -> Maybe (Pool n) -> TxSignData n -> TxInfo n -> ExceptT Failure (DB m) (TxInfo n)
fillRivals net poolM tsd info
  | not (txInPreparation info) = return info
  | otherwise = do
      holds <- pendingHolders net
      -- The ids of the transaction: its own, and the one of the version
      -- the wallet holds, signed where the file is not
      let ownIds = txHash tx : [txHash (txOf holder) | holders <- Map.elems holds, (_, holder) <- toList holders, isItself holder]
          holdersOf outpoint = maybe [] toList (Map.lookup outpoint holds)
      rivals <- forM [(outpoint, held) | outpoint <- spent, held <- holdersOf outpoint, isRival ownIds held] $ \(outpoint, (hold, holder)) -> do
        inWallet <- lift $ coinExists net outpoint
        place <- poolPlace holder.pendingTxPool
        return
          Rival
            { rivalCoin = outpoint,
              rivalCoinInWallet = inWallet,
              rivalTx = pendingTxShownHash holder,
              rivalPortfolio = if Just holder.pendingTxPool == poolM then Nothing else Just (placePortfolio place),
              rivalHold = hold,
              rivalSent = holder.pendingTxOnline
            }
      return info {txInfoRivals = rivals}
  where
    tx = txSignDataTx tsd
    spent = nubOrd [input.outpoint | input <- tx.inputs]
    txOf :: PendingTx n -> Tx n
    txOf holder = txSignDataTx holder.pendingTxData
    isItself :: PendingTx n -> Bool
    isItself holder = nosigHash (txOf holder) == nosigHash tx
    isRival :: [TxHash] -> (CoinHold, PendingTx n) -> Bool
    isRival ownIds (hold, holder) =
      not (isItself holder)
        && not holder.pendingTxConflicted
        && not (hold == SpendsCoin && txHash (txOf holder) `elem` tsd.txSignDataReplaces)
        && not (any (`elem` holder.pendingTxData.txSignDataReplaces) ownIds)

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a hash or a short id names in the wallet: a pending transaction, a
-- transaction on the chain, or a coin.
--
-- A command takes a hash in full or by its short id, its first 8 digits
-- ("Haskoin.Wallet.ShortId"). A short id is looked up among the hashes the
-- command can name, in every portfolio, and the command then goes on as
-- with the full hash: it says what it says of a full hash the portfolio
-- does not hold, for instance. A short id that matches none gets the
-- answer a full hash that matches nothing gets, with the short id in it.
-- One that matches two or more is refused, with each one named, for the
-- user to give the full hash.
module Haskoin.Wallet.Commands.ShortId
  ( pendingHashOf,
    pendingTxNamed,
    pendingTxNamedOr,
    namingPending,
    noLongerPending,
    chainTxidOf,
    walletTxHashOf,
    walletCoinOf,
    coinNamed,
    shownViews,
  )
where

import Control.Monad (forM, unless)
import Control.Monad.Except (ExceptT (..), catchError, runExceptT, throwError)
import Control.Monad.Trans.Class (lift)
import Data.List (nub)
import Data.Maybe (catMaybes, fromMaybe)
import Haskoin
import Haskoin.Wallet.Commands.Scope (shownAmong)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, failWith, failureText, orFail)
import Haskoin.Wallet.Network (On (..), onNetwork)
import Haskoin.Wallet.ShortId

-- | The pending transaction a command names, by its nosigHash or its txid
-- once signed, in full or by its short id
pendingHashOf :: HashRef -> ExceptT Failure (DB IO) TxHash
pendingHashOf = fullHashOf noPendingTx pendingNamed pendingHashesWith

-- | The pending transaction a command names, as 'pendingHashOf' finds it,
-- which must exist, on a network hw shows. One on a hidden network is
-- refused, with the command that shows its network: exporttx, deletetx,
-- signtx, signsweep and broadcast all take a pending transaction by its
-- hash, and none of them works on a hidden network. A hash that names
-- none is refused by name ('namingPending').
pendingTxNamed :: Config -> HashRef -> ExceptT Failure (DB IO) (On PendingTx)
pendingTxNamed cfg named = pendingTxNamedOr (noLongerPending named) cfg named

-- | 'pendingTxNamed', with the refusal of a transaction of the history,
-- which broadcast words for a payment sent
pendingTxNamedOr :: String -> Config -> HashRef -> ExceptT Failure (DB IO) (On PendingTx)
pendingTxNamedOr inHistory cfg named = do
  held <- namingPending inHistory none named (requirePendingTx =<< pendingHashOf named)
  _ <- shownAmong cfg ("The pending transaction " <> hashRefText named) onNetwork [held]
  return held
  where
    none = "The wallet has no pending transaction " <> hashRefText named <> ": hw pendingtxs lists them"

-- | Look up the pending transaction a hash names, with the refusals of a
-- hash that names none, which name it as typed: the first for a
-- transaction of the history, the second for any other hash. A sync has
-- taken a transaction it saw on the network off the pending ones, so the
-- user who names one by habit learns where it went.
namingPending :: String -> String -> HashRef -> ExceptT Failure (DB IO) a -> ExceptT Failure (DB IO) a
namingPending inHistory none named action =
  action `catchError` \failure ->
    if failureText failure /= noPendingTx
      then throwError failure
      else do
        found <- lift $ runExceptT (chainTxidOf named)
        failWith (either (const none) (const inHistory) found)

-- | The refusal of a transaction of the history named as a pending one
noLongerPending :: HashRef -> String
noLongerPending named = "The transaction " <> hashRefText named <> " is not pending: a sync has seen it on the network. hw txs shows where it stands"

-- | The transaction on the chain that txs --after names, by its txid in
-- full or by its short id, among those of every portfolio. The listing
-- then refuses one of another portfolio.
chainTxidOf :: HashRef -> ExceptT Failure (DB IO) TxHash
chainTxidOf named = fullHashOf none transactionsNamed (lift . walletTxidsWith) named
  where
    none = "The transaction " <> hashRefText named <> " is not among those listed"

-- | The transaction a command names, pending or on the chain, by its
-- txid, or by its nosigHash while it is pending, in full or by its short
-- id: what label and bumpfee take
walletTxHashOf :: HashRef -> ExceptT Failure (DB IO) TxHash
walletTxHashOf named = fullHashOf (noTransaction named) walletTxsNamed walletHashesWith named

-- | The answer to a hash that names no transaction of the wallet
noTransaction :: HashRef -> String
noTransaction named = "The wallet has no transaction " <> hashRefText named

-- | The coin a command names, by its txid in full or by its short id, and
-- its index, among the coins of every portfolio: what lockcoin,
-- unlockcoin and --coin take
walletCoinOf :: Config -> CoinRef -> ExceptT Failure (DB IO) OutPoint
walletCoinOf cfg named = coinNamed cfg ("The wallet has no coin " <> coinRefText named) named

-- | The coin a command names, as 'walletCoinOf' finds it, with the answer
-- to an id that matches no coin. A full txid is looked up as a short id
-- is, so both get the same answer: a payment said of a full one that the
-- portfolio had no such coin on the network of the payment, which sent
-- the user to look for it elsewhere. A coin that is gone gets what
-- became of it instead (@goneCoin@).
coinNamed :: Config -> String -> CoinRef -> ExceptT Failure (DB IO) OutPoint
coinNamed cfg none named =
  held named `catchError` \failure ->
    if failureText failure /= none then throwError failure else failWith . fromMaybe none =<< goneCoin cfg named
  where
    held = \case
      CoinRef (FullHash hash) index -> do
        let outpoint = OutPoint hash index
        found <- lift (coinsWith (shortIdOf hash) index)
        unless (outpoint `elem` found) $ failWith none
        return outpoint
      CoinRef (ShortHash short) index -> orFail . pickCoin none short index =<< lift (coinsWith short index)

-- | What became of a coin the wallet no longer holds, as the history of
-- the portfolios on the networks hw shows tells it ('coinFate'): the
-- transaction that spent it, or that the network dropped the transaction
-- that made it. Nothing when no history tells, or when the histories
-- tell of several coins, for a short id that several transactions share.
-- The coin is named as the user typed it.
goneCoin :: Config -> CoinRef -> ExceptT Failure (DB IO) (Maybe String)
goneCoin cfg named@(CoinRef ref index) = do
  txids <- case ref of
    FullHash hash -> return [hash]
    ShortHash short -> lift (walletTxidsWith short)
  pools <- onShownNetworks cfg onNetwork <$> lift allPools
  fates <- forM [(pool, OutPoint txid index) | txid <- txids, pool <- pools] $ \(On _ pool, outpoint) ->
    fmap ((,) outpoint) <$> coinFate pool outpoint
  return $ case nub (catMaybes fates) of
    [(_, SpentBy spender)] ->
      Just ("The coin " <> coinRefText named <> " was spent by the transaction " <> shortHashText spender <> ". hw show " <> shortHashText spender <> " shows it")
    [(outpoint, MakerDropped)] ->
      Just ("The coin " <> coinRefText named <> " does not exist: the network dropped the transaction that made it. hw show " <> shortHashText outpoint.hash <> " shows that transaction")
    _ -> Nothing

-- | The views of a transaction the user named, among those of every
-- portfolio that holds it: those on the networks hw shows ('shownAmong')
shownViews :: Config -> HashRef -> [On PoolView] -> ExceptT Failure (DB IO) [On PoolView]
shownViews cfg named = shownAmong cfg ("The transaction " <> hashRefText named) onNetwork

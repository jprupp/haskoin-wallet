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
    walletTxHashAt,
    walletCoinAt,
    walletCoinRowAt,
    coinNamed,
    heldViews,
  )
where

import Control.Monad (forM, unless, void, when)
import Control.Monad.Except (ExceptT (..), catchError, runExceptT, throwError)
import Control.Monad.Trans.Class (lift)
import Data.List (nub)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Haskoin
import Haskoin.Wallet.Commands.Scope (heldAt, shownAmong, unknownAt)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, failWith, failureText, orFail)
import Haskoin.Wallet.Network (AnyNetwork, On (..), onNetwork)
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
--
-- These commands act on the transaction. So with a portfolio named by a
-- program, it must be pending in that portfolio
-- ('refusePendingElsewhere'): the portfolio that a transfer pays may
-- show it, and cannot sign, send, write or delete it. A hash that names
-- nothing, and a transaction of the history of another portfolio alone,
-- are refused with the same reason ('unknownAt', 'heldViews').
pendingTxNamed :: Config -> Workplace -> HashRef -> ExceptT Failure (DB IO) (On PendingTx)
pendingTxNamed cfg work named = pendingTxNamedOr (noLongerPending named) cfg work named

-- | 'pendingTxNamed', with the refusal of a transaction of the history,
-- which broadcast words for a payment sent
pendingTxNamedOr :: String -> Config -> Workplace -> HashRef -> ExceptT Failure (DB IO) (On PendingTx)
pendingTxNamedOr inHistory cfg work named = do
  found@(On _ held) <- unknownAs work none (namingPending inHistory none named (requirePendingTx =<< pendingHashOf named)) `catchError` elsewhereFirst
  refusePendingElsewhere work held.pendingTxPool
  _ <- shownAmong cfg ("The pending transaction " <> hashRefText named) onNetwork [found]
  return found
  where
    none = "The wallet has no pending transaction " <> hashRefText named <> ": hw pendingtxs lists them"
    -- A transaction of the history is refused as one of another
    -- portfolio when the portfolio named does not hold it
    elsewhereFirst :: Failure -> ExceptT Failure (DB IO) a
    elsewhereFirst failure = do
      when (isJust (namedPortfolio work) && failureText failure == inHistory) $ void (heldViews cfg work named)
      throwError failure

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
-- id: what show, label, bumpfee and a payment confirmation take. A hash
-- that names no transaction of the wallet is refused, with the reason
-- that a program reads when it named a portfolio ('unknownAt').
walletTxHashAt :: Workplace -> HashRef -> ExceptT Failure (DB IO) TxHash
walletTxHashAt work named = unknownAs work none (fullHashOf none walletTxsNamed walletHashesWith named)
  where
    none = noTransaction named

-- | The answer to a hash that names no transaction of the wallet
noTransaction :: HashRef -> String
noTransaction named = "The wallet has no transaction " <> hashRefText named

-- | The coin a command names, by its txid in full or by its short id, and
-- its index, among the coins of every portfolio: what --coin takes, which
-- then spends it from the pool of the payment alone.
--
-- With a portfolio named by a program, the coin must be one of that
-- portfolio. A coin of another portfolio and a coin that no wallet has
-- are refused with the reason of what the portfolio does not have
-- ('heldAt', 'unknownAt'), before the command locks, shows or spends
-- anything.
walletCoinAt :: Config -> Workplace -> CoinRef -> ExceptT Failure (DB IO) OutPoint
walletCoinAt cfg work named = do
  outpoint <- unknownAs work none (coinNamed cfg none named)
  rows <- lift $ coinRows outpoint
  holders <- forM rows $ \row -> accountRefOf =<< getAccountById (dBCoinAccount row)
  _ <- heldAt work ("The coin " <> coinRefText named) (.accountRefPlace.placePortfolio) holders
  return outpoint
  where
    none = "The wallet has no coin " <> coinRefText named

-- | The one row of the coin a command names, with its network: what
-- lockcoin, unlockcoin and show work on. The coin is found as
-- 'walletCoinAt' finds it, and its row is chosen by the --network or the
-- default network ('walletCoin'), in one step: with a portfolio named
-- by a program, the row is one of that portfolio, whatever another
-- portfolio holds of the same outpoint on another network.
walletCoinRowAt :: Config -> Workplace -> Maybe AnyNetwork -> CoinRef -> ExceptT Failure (DB IO) (AnyNetwork, DBCoin)
walletCoinRowAt cfg work netM named = walletCoin cfg work netM =<< walletCoinAt cfg work named

-- | The coin a command names, as 'walletCoinAt' finds it, with the answer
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

-- | The transaction that show, label, tag and untag take, by its hash as
-- 'walletTxHashAt' reads it, with its views: the transaction as each
-- portfolio that holds it sees it, on the networks hw shows
-- ('shownAmong'). One on hidden networks alone is refused.
--
-- With a portfolio named by a program, the view is that of the portfolio
-- named alone, which must hold the transaction, as the one that pays it
-- or as one that it pays: to view a transaction or to label it is not to
-- act on it, and the portfolio that receives a transfer may show it.
-- Otherwise the command is refused, with the portfolios that hold the
-- transaction ('heldAt').
heldViews :: Config -> Workplace -> HashRef -> ExceptT Failure (DB IO) (TxHash, [On PoolView])
heldViews cfg work named = do
  hash <- walletTxHashAt work named
  views <- unknownAs work (noTransaction named) (transactionViews hash)
  held <- heldAt work what (\(On _ view) -> view.viewPlace.placePortfolio) views
  (,) hash <$> shownAmong cfg what onNetwork held
  where
    what = "The transaction " <> hashRefText named

-- | Run the lookup of what the user named, whose refusal of a name that
-- matches nothing is the sentence given. For a program that named a
-- portfolio, that refusal gets the reason of what its portfolio does not
-- have ('unknownAt'). Every other refusal of the lookup stays as it is:
-- a short id that matches several things, for instance.
unknownAs :: Workplace -> String -> ExceptT Failure (DB IO) a -> ExceptT Failure (DB IO) a
unknownAs work none looking =
  looking `catchError` \failure -> throwError (if failureText failure == none then unknownAt work none else failure)

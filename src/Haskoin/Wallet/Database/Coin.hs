{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

-- | The coins of the accounts, the unspent outputs the store knows at
-- their addresses: kept up to date by the sync, listed for the user and
-- offered to the transaction builder when they can be spent. Whether a
-- coin can be spent (@canSpend@) is computed when it is read, from the
-- coins, the pending transactions and the height that the confirmations of
-- the pool are counted up to ('confirmationsHeight'), and stored nowhere:
-- so is the spendable balance of a pool and of its addresses.
--
-- A coin is at an address, so its row names the account of that address.
-- A payment spends from a pool, the accounts of a portfolio on one
-- network together: the coins of a pool are those of its accounts, BIP44
-- and BIP84 ones mixed ('spendableCoins'). A coin is keyed by its account
-- and its outpoint. The test networks share their keys, and a store that
-- serves two of them the same chain reports the same coin on both.
--
-- A coin also keeps the time of the transaction that paid it, which the
-- sync writes from the summary of that transaction, and coins shows.
--
-- = Three locks, three keys
--
-- A lock keeps a coin out of the payments ('CoinLock'), and each kind is
-- taken off by whoever put it on. A pending transaction locks the coins
-- it spends, until it is sent or deleted. A replacement, which bumpfee
-- prepares, locks the coins of the transactions it replaces too, since
-- they go once it is sent
-- ('Haskoin.Wallet.Database.PendingTx.replacedOutpoints'): that lock
-- has a name of its own, for the answers to say what holds the coin. The
-- user locks one coin with lockcoin, until unlockcoin. A tag that locks
-- its coins ('Haskoin.Wallet.Database.Tag.setTagLocksCoins') locks
-- every coin at the addresses that have it, those that arrive later too,
-- until the tag is told to unlock them.
--
-- The lock of a tag has one more key: a payment that names the tag with
-- --spend-from-tag spends its coins ('spendableCoinsOpening'). That is
-- what tells it from lockcoin. Savings are kept out of the payments of
-- every day, and are still spent in one command when the user means to,
-- without unlocking first and locking again afterwards, which is easy to
-- forget. Naming the coin or its address does not open the lock: the
-- same rule holds for every chooser but the one that says the tag.
--
-- A coin shows one lock, the first it has, in that order: a pending
-- transaction that spends it, one that replaces its transaction, the
-- user, a tag.
-- So a coin of a locking tag that the user also locked with lockcoin is
-- locked by the user, and stays so for a payment that names the tag.
--
-- A coin that a pending transaction holds names that transaction
-- ('jsonCoinLockedBy'), since the user frees the coin by signing, sending
-- or deleting it, and may have several pending.
--
-- The lock of the user is on one coin, and a payment that is replaced
-- comes back as another coin. The sync then moves the lock to the new
-- coin ('lockHeirs'), so that a replacement does not free what the user
-- set aside.
--
-- coins lists the coins in the order of the chain, as txs lists the
-- transactions (the type t'Haskoin.Wallet.Database.TxInfo.Standing'): the
-- unconfirmed ones first, then the others by their block and their
-- position in it, the newest first. This is the order of the block
-- references as the store encodes them, which an index of the coins
-- gives. The times shown follow it nearly: a block may be dated before
-- the block under it.
module Haskoin.Wallet.Database.Coin
  ( JsonCoin (..),
    CoinLock (..),
    LockWords (..),
    coinStateText,
    coinMaturing,
    coinbaseMaturity,
    coinOutpoint,
    coinText,
    readBlock,
    toJsonCoin,
    groupCoins,
    CoinFilter (..),
    coinsAfter,
    coinsStarting,
    coinsWith,
    coinAddressesStarting,
    coinBlock,
    listedCoinsAfter,
    accountCoinsQuery,
    Spending (..),
    spendingOf,
    holderOf,
    spendingOpening,
    spendableCoins,
    spendableCoinsOpening,
    unspendableCoins,
    unspendableCoinsOpening,
    HeldBack (..),
    heldBackOf,
    TakenBySent (..),
    NotSpendable (..),
    notSpendableNow,
    touchedPools,
    coinTotalsAtAddresses,
    balanceColumnsBy,
    coinTotals,
    coinBalancesAfter,
    coinBalancesAt,
    lockCoin,
    unlockCoin,
    walletCoin,
    shownCoin,
    coinRows,
    setLockedByUser,
    userLockedCoins,
    coinHolders,
    checkCoinOutput,
    checkListedCoins,
    checkCoinsPaid,
    coinsByParent,
    coinParents,
    coinsSpentBy,
    Refreshed (..),
    lockHeirs,
    refreshCoins,
    LeftReason (..),
    LeftCoin (..),
    leftOutpoints,
    leftCoinsOf,
    poolCoinViews,
    jsonCoinPairs,
    leftReasons,
    leftReasonText,
    leftCoinWhy,
    leftByChoice,
    LockNames (..),
    lockNames,
    leftOfOtherType,
    chosenCoins,
    heldCoinsText,
  )
where

import Conduit (MonadUnliftIO)
import Control.Monad
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Reader (MonadTrans (lift))
import Control.Monad.State (StateT, evalStateT, gets, modify)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Bytewise (putLE, runPut)
import Data.Bytewise.Json (FromJSON (..), Pair, ToJSON (..), Value (String), object, withObject, withText, (.!=), (.:), (.:?), (.=))
import Data.Char (toUpper)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (rights)
import Data.Foldable (fold)
import Data.List (genericLength, genericTake, intercalate, partition, sortOn)
import Data.List.Split (chunksOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, getCurrentTime)
import Data.Type.Equality ((:~:) (..))
import Data.Word (Word32, Word64)
import Database.Esqueleto.Legacy (InnerJoin (..), SqlExpr, SqlQuery, Value (..), from, groupBy, having, in_, just, limit, on, orderBy, select, sum_, val, valList, where_, (&&.), (==.), (^.), (||.))
import qualified Database.Esqueleto.Legacy as E
import qualified Database.Persist as P
import Database.Persist.Sql (Single (..), rawSql)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.CashTokens (holdsTokens, lockingScript)
import Haskoin.Wallet.Config (Config, configDefaultNetwork, networksText, onHiddenNetworks, onShownNetworks)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account (CoinTotals (..), accountNetwork, accountPool, accountsOnNetwork, getAccountById, getAccountsById, poolAccounts)
import Haskoin.Wallet.Database.Address (CoinBalance (..), addrPath)
import Haskoin.Wallet.Database.BestBlock
import Haskoin.Wallet.Database.PendingTx (PendingTx, intercalateAnd, paysPool, pendingHolds, pendingShortId, pendingTxShownHash, poolsPaidBy, sentHolds, tagLockedOutpoints, tagLocks, userLockedOutpoints)
import Haskoin.Wallet.Database.Portfolio (Place (..), Placed (..), Portfolio (..), Workplace, namedPortfolio, poolPlace)
import Haskoin.Wallet.Database.RawTx (getRawTx, lookupRawTx)
import Haskoin.Wallet.Database.Tag (TagFilter, addressTagsAt, coinAtKept, isTagFiltered, noTagFilter)
import Haskoin.Wallet.Database.TxInfo (CoinHold (..), coinLabel, liveSummaries, spentTxids, walletTransaction)
import Haskoin.Wallet.Failure (Failure, failWith, failureSaying, orFail)
import Haskoin.Wallet.Keys (PoolPath (..), addressKind)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), sameNetwork)
import Haskoin.Wallet.ShortId (ShortId, shortHashText, shortIdKey)
import Haskoin.Wallet.Tags (ShownTag, Tag, tagText)
import Haskoin.Wallet.Util (jsonTime, liftMaybe, rowLimit)
import Numeric.Natural (Natural)

{- Coins as the user sees them -}

-- | A coin as hw shows it and writes it in JSON: the coin, and what a view
-- shows beside it, which is its lock, its labels, and the tags and the path
-- of its address
data JsonCoin n = JsonCoin
  { jsonCoinOutpoint :: !OutPoint,
    jsonCoinAddress :: !(Address n),
    jsonCoinValue :: !Word64,
    jsonCoinBlock :: !Store.BlockRef,
    jsonCoinConfirmations :: !Natural,
    -- | What holds it, if anything
    jsonCoinLock :: !(Maybe CoinLock),
    -- | The pending transaction that holds it, when its lock is one of a
    -- pending transaction: the one that spends it, or the one that
    -- replaces the payment it comes from. It is the hash pendingtxs shows
    -- for that transaction, which signtx, broadcast and deletetx take.
    -- A coin read from JSON may name none.
    jsonCoinLockedBy :: !(Maybe TxHash),
    -- | The builder may spend it now (@canSpend@)
    jsonCoinSpendable :: !Bool,
    -- | It is a coinbase coin that has not matured (@isImmature@),
    -- whether something locks it or not. Its views then say why it waits
    -- and for how long ('coinMaturing'): a mined coin with 99
    -- confirmations is as free as a payment received with 99, and only
    -- this tells why the first one cannot be spent.
    jsonCoinImmature :: !Bool,
    -- | The label of the transaction that paid it, when the coin shows it
    -- ('coinLabel'), or none
    jsonCoinTxLabel :: !Text,
    -- | The label of the address that holds it, or none
    jsonCoinAddressLabel :: !Text,
    -- | The tags of the address that holds it. A coin has no tags of its
    -- own: it belongs to the groups of its address, which is what coin
    -- control by tag spends from.
    jsonCoinAddressTags :: ![ShownTag],
    -- | Whether the address that holds it is a change address
    jsonCoinChange :: !Bool,
    -- | Where the address that holds it is in the portfolio: the kind of
    -- its account and its path below the key of that account, which the
    -- compact views show in place of the address
    jsonCoinPath :: !(Maybe PoolPath),
    -- | The time of the transaction that paid it, which the sync stores
    -- with the coin ('refreshCoins'). Its views start with it, as the
    -- views of a transaction do. Every coin of the database has one. A
    -- coin read from JSON may have none.
    jsonCoinTime :: !(Maybe UTCTime)
  }
  deriving (Eq, Show)

-- | What holds a coin back from spending: the tokens it holds, a pending
-- transaction that spends it, a pending transaction that replaces the
-- transaction it comes from and so removes it once sent, the user, with
-- lockcoin, or a tag of its address that locks its coins. A coin shows
-- one lock at most, the first of these that it has.
--
-- The lock of tokens is the one lock that nothing opens: hw does not
-- handle the tokens of Bitcoin Cash, and a payment of hw that spent the
-- coin could destroy them ("Haskoin.Wallet.CashTokens"). It comes first,
-- since the other locks come and go and this one stays.
data CoinLock = LockedByTokens | LockedByTransaction | LockedByReplacement | LockedByUser | LockedByTag
  deriving (Eq, Show)

instance ToJSON CoinLock where
  toJSON LockedByTokens = String "tokens"
  toJSON LockedByTransaction = String "transaction"
  toJSON LockedByReplacement = String "replacement"
  toJSON LockedByUser = String "user"
  toJSON LockedByTag = String "tag"

-- | How a view words the lock of a pending transaction on a coin: in the
-- few words a line of 80 columns and a table have room for, or in full,
-- as the verbose view and a CSV file spell it out
data LockWords = FewLockWords | FullLockWords
  deriving (Eq, Show)

-- | Whether a coin can be spent now, in words: spendable, locked by a
-- pending transaction, by the user or by a tag of its address, mined, as
-- it waits for the confirmations a coinbase coin needs, or not spendable
-- yet, as it waits for a confirmation.
--
-- A mined coin names the confirmations it needs, "mined, needs 100",
-- for a table and a spreadsheet, which give the confirmations it has in
-- the next column. The views that give a coin a line count them together
-- instead, "mined, 99 of 100 confirmations" ('coinMaturing').
--
-- A pending transaction holds the coins it spends, and a replacement
-- also those of the transactions it replaces, which go once it is sent.
-- In few words both are "locked by tx": either way a pending transaction
-- holds the coin, and deletetx frees it. In full, the words say which of
-- the two it is.
coinStateText :: LockWords -> JsonCoin n -> String
coinStateText wording coin = case jsonCoinLock coin of
  Just LockedByTransaction -> inWords "locked by a pending transaction"
  Just LockedByReplacement -> inWords "locked by a pending replacement"
  Just LockedByTokens -> "locked by tokens"
  Just LockedByUser -> "locked by you"
  Just LockedByTag -> "locked by tag"
  Nothing
    | coinMaturing coin -> "mined, needs " <> show coinbaseMaturity
    | jsonCoinSpendable coin -> "spendable"
    | otherwise -> "not spendable yet"
  where
    inWords full = case wording of
      FewLockWords -> "locked by tx"
      FullLockWords -> full

-- | Whether the one thing a coin waits for is its maturity: it is a
-- coinbase coin that has not matured, and nothing locks it. Its views
-- then say that it is mined and count its confirmations against the
-- 'coinbaseMaturity' it needs, in place of "not spendable yet", which
-- gave no reason for a coin that has confirmations. A coin with a lock
-- shows its lock, as every coin shows one state.
coinMaturing :: JsonCoin n -> Bool
coinMaturing coin = isNothing (jsonCoinLock coin) && jsonCoinImmature coin

instance FromJSON CoinLock where
  parseJSON = withText "CoinLock" $ \case
    "tokens" -> return LockedByTokens
    "transaction" -> return LockedByTransaction
    "replacement" -> return LockedByReplacement
    "user" -> return LockedByUser
    "tag" -> return LockedByTag
    other -> fail $ "Unknown coin lock: " <> cs other

instance (HwNetwork n) => ToJSON (JsonCoin n) where
  toJSON c = object (jsonCoinPairs c)

instance (HwNetwork n) => FromJSON (JsonCoin n) where
  parseJSON =
    withObject "JsonCoin" $ \o ->
      JsonCoin
        <$> o .: "outpoint"
        <*> o .: "address"
        <*> o .: "value"
        <*> o .: "block"
        <*> o .: "confirmations"
        <*> o .: "lock"
        <*> o .:? "lockedby"
        <*> o .: "spendable"
        <*> o .: "immature"
        <*> o .:? "txlabel" .!= ""
        <*> o .:? "addresslabel" .!= ""
        <*> o .:? "addresstags" .!= []
        <*> o .:? "change" .!= False
        <*> (liftA2 PoolPath <$> o .:? "type" <*> o .:? "path")
        <*> o .:? "time"

-- | The keys of a coin in JSON, its address in the text of the network.
-- A coin a payment leaves has them too, beside why it stays ('leftCoinsOf').
jsonCoinPairs :: (HwNetwork n) => JsonCoin n -> [Pair]
jsonCoinPairs c =
  [ "outpoint" .= jsonCoinOutpoint c,
    "address" .= jsonCoinAddress c,
    "value" .= jsonCoinValue c,
    "block" .= jsonCoinBlock c,
    "confirmations" .= jsonCoinConfirmations c,
    "lock" .= jsonCoinLock c,
    "lockedby" .= jsonCoinLockedBy c,
    "spendable" .= jsonCoinSpendable c,
    "immature" .= jsonCoinImmature c,
    "txlabel" .= jsonCoinTxLabel c,
    "addresslabel" .= jsonCoinAddressLabel c,
    "addresstags" .= jsonCoinAddressTags c,
    "change" .= jsonCoinChange c,
    "path" .= (pathInAccount <$> jsonCoinPath c),
    "type" .= (pathKind <$> jsonCoinPath c),
    "time" .= (jsonTime <$> jsonCoinTime c)
  ]

-- | A coin row as the user sees it: its confirmations, counted as those of
-- its transaction in txs ('spendingBest'), its lock, with the pending
-- transaction behind it ('holderOf'), spendable when the builder may spend
-- it now, immature when it is a coinbase coin that has not matured, the
-- label it shows, the time of its transaction, and the label, the kind and
-- the path of its address
toJsonCoin :: (MonadUnliftIO m, HwNetwork n) => Spending n -> Pool n -> DBCoin -> ExceptT Failure (DB m) (JsonCoin n)
toJsonCoin rules pool row = do
  outpoint <- orFail $ coinOutpoint row
  addr <- orFail $ coinAddress rules.spendingNetwork outpoint row
  block <- orFail $ readBlock outpoint (dBCoinBlockRef row)
  spendable <- canSpend rules 0 outpoint block
  immature <- isImmature rules outpoint block
  label <- lift $ coinLabel pool outpoint.hash
  addrRowM <- lift $ fmap P.entityVal <$> P.getBy (UniqueAddress (dBCoinAccount row) (dBCoinAddress row))
  tags <- lift $ addressTagsAt (dBCoinAccount row) (dBCoinAddress row)
  return
    JsonCoin
      { jsonCoinOutpoint = outpoint,
        jsonCoinAddress = addr,
        jsonCoinValue = dBCoinValue row,
        jsonCoinBlock = block,
        jsonCoinConfirmations = getConfirmations rules.spendingBest block,
        jsonCoinLock = Map.lookup outpoint rules.spendingLocks,
        jsonCoinLockedBy = pendingTxShownHash . snd <$> holderOf rules outpoint,
        jsonCoinSpendable = spendable,
        jsonCoinImmature = immature,
        jsonCoinTxLabel = label,
        jsonCoinAddressLabel = maybe "" dBAddressLabel addrRowM,
        jsonCoinAddressTags = tags,
        jsonCoinChange = maybe False dBAddressInternal addrRowM,
        jsonCoinPath = PoolPath <$> addressKind addr <*> (addrPath <$> addrRowM),
        jsonCoinTime = Just (dBCoinTime row)
      }

{- Coin rows -}

-- | The outpoint of a coin row
coinOutpoint :: DBCoin -> Either String OutPoint
coinOutpoint = readOutpoint . dBCoinOutpoint

-- | An outpoint as the coin rows key it
readOutpoint :: KeyBytes -> Either String OutPoint
readOutpoint key = readStored "A stored coin has an outpoint that does not read" (bytesToOutpoint key)

-- | The address of a coin row, given its outpoint for the message
coinAddress :: (HwNetwork n) => Network n -> OutPoint -> DBCoin -> Either String (Address n)
coinAddress _ outpoint row =
  maybeToEither (storedProblem outpoint $ "has an address that does not read: " <> cs (dBCoinAddress row)) $
    textToAddr (dBCoinAddress row)

-- | The block of a coin as its row stores it, given its outpoint for the
-- message
readBlock :: OutPoint -> ByteString -> Either String Store.BlockRef
readBlock outpoint bytes =
  readStored (storedProblem outpoint "has a block that does not read") (decodeSerial bytes)

-- | The coin of a row as the store reported it, its script given by its
-- address: the refresh stores only coins whose locking script is the
-- standard script of their address ('groupCoins'). A coin that holds
-- tokens has that script here too, without its token prefix, which the
-- row does not keep: nothing spends such a coin ('LockedByTokens'), and
-- signing reads the script of a coin from its transaction, not from here.
storedUnspent :: (HwNetwork n) => Network n -> DBCoin -> Either String (Store.Unspent n)
storedUnspent net row = do
  outpoint <- coinOutpoint row
  addr <- coinAddress net outpoint row
  block <- readBlock outpoint (dBCoinBlockRef row)
  script <- maybeToEither (storedProblem outpoint "has an address without a standard script") $ standardScript addr
  return
    Store.Unspent
      { Store.block = block,
        Store.outpoint = outpoint,
        Store.value = Satoshi (dBCoinValue row),
        Store.script = script,
        Store.address = Just addr
      }

-- | The standard output script of an address: the one script a coin the
-- wallet can spend has at it
standardScript :: Address n -> Maybe ByteString
standardScript addr = encodeSerial <$> addressToOutput addr

-- | What does not read in a stored coin, named by its outpoint
storedProblem :: OutPoint -> String -> String
storedProblem outpoint what = "The stored coin " <> coinText outpoint <> " " <> what

-- | A coin as hw writes it, and as --coin, lockcoin and unlockcoin take it:
-- the id of its transaction, a colon, and its index among the outputs
coinText :: OutPoint -> String
coinText outpoint = cs (txHashToHex outpoint.hash) <> ":" <> show outpoint.index

-- | A value read back from a row, or the given message when it does not read
readStored :: String -> Either String a -> Either String a
readStored message = either (const $ Left message) Right

-- | The coin rows of a pool: those of each of its accounts
poolCoins :: (MonadUnliftIO m) => Pool n -> ExceptT Failure (DB m) [DBCoin]
poolCoins pool = lift $ do
  accounts <- map fst <$> poolAccounts pool
  map P.entityVal <$> P.selectList [DBCoinAccount P.<-. accounts] []

-- | The key of the row of a coin of an account
coinKey :: DBAccountId -> OutPoint -> P.Key DBCoin
coinKey accId outpoint = DBCoinKey accId (outpointBytes outpoint)

-- | Every row of a coin, by its outpoint: one for each account that holds
-- it. A coin is at one address, and an address in one account on a
-- network, so the rows are of accounts on different networks: the test
-- networks share their keys, and the same coin may be reported on two of
-- them.
coinRows :: (MonadUnliftIO m) => OutPoint -> DB m [DBCoin]
coinRows outpoint = map P.entityVal <$> P.selectList [DBCoinOutpoint P.==. outpointBytes outpoint] []

-- | The coins of the store by the text of their address, each coin once,
-- by its outpoint as the rows key it. A coin without an address, or at one
-- the network cannot write, is left out, and so is one whose script is not
-- the standard script of its address: the same address in other bytes,
-- which only a miner can put in a block, and which hw could not sign for.
-- The rows keep the address alone, which gives the script of every other.
--
-- The script compared is the one that locks the coin. On Bitcoin Cash a
-- coin that holds tokens has a token prefix in front of it
-- ('lockingScript'). Such a coin is kept, and stored as a coin that holds
-- tokens (@insertCoin@), which nothing spends.
groupCoins :: (HwNetwork n) => Network n -> [Store.Unspent n] -> Map Text (Map KeyBytes (Store.Unspent n))
groupCoins net coins = Map.fromListWith Map.union (mapMaybe entry coins)
  where
    entry coin = do
      addr <- coin.address
      locking <- lockingScript net coin.script
      guard (standardScript addr == Just locking)
      return (addrToText addr, Map.singleton (outpointBytes coin.outpoint) coin)

{- Listing -}

-- | Which coins of a pool coins lists: all of them, or the locked ones
data CoinFilter = AllCoins | LockedCoins
  deriving (Eq, Show)

-- | The query of coins for an account: its coins that the filter keeps,
-- in the order of their block references as the store encodes them. The
-- unconfirmed ones come first, then the others by their block and their
-- position in it, the newest first in each. Coins with the same block
-- reference, the outputs of one transaction for instance, follow the
-- order of their outpoints, so that the order is settled. Those after the
-- coin given, by its block and its outpoint, up to the count. The index
-- on the block references gives them in that order, from the block of
-- the coin given on.
--
-- The reverse order is the mirror of this one: the oldest block first,
-- the unconfirmed coins last, and the coins of one block reference from
-- the last outpoint to the first. The same index gives it, read from its
-- other end.
accountCoinsQuery :: ListingOrder -> DBAccountId -> (SqlExpr (P.Entity DBCoin) -> SqlExpr (E.Value Bool)) -> Maybe (Store.BlockRef, OutPoint) -> Maybe Natural -> SqlQuery (SqlExpr (P.Entity DBCoin))
accountCoinsQuery order accId kept afterM countM =
  from $ \c -> do
    where_ $ c ^. DBCoinAccount ==. val accId &&. kept c
    forM_ afterM $ \(block, outpoint) -> do
      let blockBytes = val (encodeSerial block)
      where_ $
        notBeforeIn order (c ^. DBCoinBlockRef) blockBytes
          &&. (afterIn order (c ^. DBCoinBlockRef) blockBytes ||. afterIn order (c ^. DBCoinOutpoint) (val (outpointBytes outpoint)))
    orderBy [ascendingIn order (c ^. DBCoinBlockRef), ascendingIn order (c ^. DBCoinOutpoint)]
    forM_ countM $ limit . rowLimit
    return c

-- | The coins of the given accounts of a pool, spendable or not, in the
-- order of coins ('accountCoinsQuery'): the unconfirmed ones first, then
-- the others by their block, the newest first. Those after the coin
-- given, by its block and its outpoint, or the first ones, up to the
-- count, or all of them.
--
-- The accounts are those of the pool, or the one of a type alone. Each
-- account is read in that order from its own index, up to the count, and
-- the rows are merged: the first rows of the whole are among the first
-- rows of each. One query over two accounts would sort every coin of both
-- for each page.
coinsAfter :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [DBAccountId] -> CoinFilter -> Maybe (Store.BlockRef, OutPoint) -> Maybe Natural -> ExceptT Failure (DB m) [JsonCoin n]
coinsAfter pool accIds shown afterM countM = map fst <$> listedCoinsAfter UsualOrder pool accIds shown noTagFilter afterM countM

-- | 'coinsAfter' in the order given, the usual one or its reverse, with
-- the oldest coins first and the unconfirmed ones last. Each coin comes
-- with its block and its outpoint: what the listing goes on after.
--
-- With a filter of tags, only the coins at an address the filter keeps
-- are given: one that has any of the tags, or one without a tag when
-- those are asked for ('coinAtKept'). The coins are still read in their
-- order, from the index, and each is asked about by the index of the
-- tags, so the query stops as soon as it has the count.
listedCoinsAfter :: (MonadUnliftIO m, HwNetwork n) => ListingOrder -> Pool n -> [DBAccountId] -> CoinFilter -> TagFilter -> Maybe (Store.BlockRef, OutPoint) -> Maybe Natural -> ExceptT Failure (DB m) [(JsonCoin n, (Store.BlockRef, OutPoint))]
listedCoinsAfter order pool accIds shown tagged afterM countM = do
  rules <- spendingOf pool
  let shownCoins c = case shown of
        AllCoins -> val True
        LockedCoins -> c ^. DBCoinOutpoint `in_` valList (map outpointBytes (Map.keys rules.spendingLocks))
      kept c
        | isTagFiltered tagged = shownCoins c &&. coinAtKept tagged c
        | otherwise = shownCoins c
  perAccount <- forM accIds $ \accId ->
    lift $ map P.entityVal <$> select (accountCoinsQuery order accId kept afterM countM)
  let place row = (dBCoinBlockRef row, dBCoinOutpoint row)
      merged = case order of
        UsualOrder -> sortOn place (concat perAccount)
        ReverseOrder -> sortOn (Down . place) (concat perAccount)
  forM (maybe id genericTake countM merged) $ \row -> do
    coin <- toJsonCoin rules pool row
    return (coin, (jsonCoinBlock coin, jsonCoinOutpoint coin))

-- | At most the given number of coin rows of the account whose transaction
-- id, as hw shows it, starts with the hexadecimal digits, by their
-- outpoints: for the shell. The key holds the id in the reverse order of
-- its digits, so the whole bytes typed are matched on the tail of the id
-- in the key, and a last digit alone on the byte before.
coinsStarting :: (MonadUnliftIO m) => DBAccountId -> String -> Natural -> DB m [DBCoin]
coinsStarting accId digits atMost = do
  rows <-
    rawSql
      (cs ("select ?? from d_b_coin where account = ?" <> conditions <> " order by outpoint limit ?"))
      (P.toPersistValue accId : parameters <> [P.toPersistValue (rowLimit atMost :: Int)])
  return (P.entityVal <$> rows)
  where
    typed = map toUpper digits
    bytes = length typed `div` 2
    -- The digits of the whole bytes, those of each byte together, in the
    -- order of the key, as hex() writes them
    wholeBytes = concat (reverse (pairs (take (2 * bytes) typed)))
    lastDigit = drop (2 * bytes) typed
    conditions =
      concat [" and hex(substr(outpoint, ?, ?)) = ?" | bytes > 0]
        <> concat [" and substr(hex(substr(outpoint, ?, 1)), 1, 1) = ?" | not (null lastDigit)]
    parameters =
      concat [[P.toPersistValue (33 - bytes), P.toPersistValue bytes, P.toPersistValue wholeBytes] | bytes > 0]
        <> concat [[P.toPersistValue (32 - bytes), P.toPersistValue lastDigit] | not (null lastDigit)]
    pairs (a : b : more) = [a, b] : pairs more
    pairs _ = []

-- | The coins of the wallet, of every account, each once, whose
-- transaction has the short id and that are at the index among its
-- outputs. The key holds the
-- txid in the reverse order of the digits hw shows ('outpointBytes'), then
-- the index in 4 bytes, the lowest first. So the key ends with the short
-- id reversed, then the index. No index of the keys reads the end of a
-- key: every coin is read, as 'coinsStarting' reads them for the shell.
coinsWith :: (MonadUnliftIO m) => ShortId -> Word32 -> DB m [OutPoint]
coinsWith short index = do
  rows <-
    rawSql
      "select outpoint from d_b_coin where substr(outpoint, 29, 8) = ?"
      [P.toPersistValue keyEnd]
  return $ nubOrd (rights (bytesToOutpoint . unSingle <$> rows))
  where
    keyEnd = BS.reverse (shortIdKey short) <> runPut (putLE @Word32 index)

-- | The text of at most the given number of addresses of the account that
-- hold a coin and start with the text, as
-- 'Haskoin.Wallet.Database.Address.addressesStarting' matches it: for the
-- shell
coinAddressesStarting :: (MonadUnliftIO m) => DBAccountId -> Text -> Natural -> DB m [Text]
coinAddressesStarting accId start atMost = do
  rows <-
    rawSql
      "select distinct address from d_b_coin where account = ? and substr(address, instr(address, ':') + 1, ?) = ? order by address limit ?"
      [P.toPersistValue accId, P.toPersistValue (Text.length start), P.toPersistValue start, P.toPersistValue (rowLimit atMost :: Int)]
  return (unSingle <$> rows)

-- | The block of a coin of the accounts, the one --after names, or why
-- there is none
coinBlock :: (MonadUnliftIO m) => [DBAccountId] -> OutPoint -> ExceptT Failure (DB m) Store.BlockRef
coinBlock accIds outpoint = do
  rows <- lift $ catMaybes <$> mapM (\accId -> P.get (coinKey accId outpoint)) accIds
  case rows of
    row : _ -> orFail $ readBlock outpoint (dBCoinBlockRef row)
    [] -> failWith $ "The coin " <> coinText outpoint <> " is not among the coins listed"

{- Spending -}

-- | What deciding whether the coins of a pool can be spent reads once: its
-- network, the height its confirmations are counted up to, the locks of
-- the coins of the network, and the coins that pending transactions hold,
-- each with its holder ('pendingHolds'). The locks and the holds are the
-- same for every portfolio on the network. The height is not: a pool that
-- is stale has its own.
data Spending n = Spending
  { spendingNetwork :: !(Network n),
    -- | That of 'confirmationsHeight', as for the transactions, so that
    -- coins and txs give a payment the same confirmations. The blocks of
    -- another branch of the chain then neither reach --min-conf for a
    -- coin nor mature a mined one.
    spendingBest :: !(Maybe BlockHeight),
    spendingLocks :: !(Map OutPoint CoinLock),
    spendingHolds :: !(Map OutPoint (CoinHold, PendingTx n))
  }

-- | The pending transaction behind the lock a coin shows, and how it
-- holds the coin: none for a coin that is free, or whose lock is not one
-- of a pending transaction. An answer names it beside the lock.
holderOf :: Spending n -> OutPoint -> Maybe (CoinHold, PendingTx n)
holderOf rules outpoint = do
  lock <- Map.lookup outpoint rules.spendingLocks
  guard (lock `elem` [LockedByTransaction, LockedByReplacement])
  Map.lookup outpoint rules.spendingHolds

-- | The spending rules of a pool as the database has them now, for
-- the listings and for a payment that names no tag: every tag that locks
-- its coins locks them
spendingOf :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT Failure (DB m) (Spending n)
spendingOf = spendingOpening []

-- | The spending rules of a pool for a payment that names the given
-- tags with --spend-from-tag: the locks of those tags are open for it
-- ('tagLockedOutpoints')
spendingOpening :: (MonadUnliftIO m, HwNetwork n) => [Tag] -> Pool n -> ExceptT Failure (DB m) (Spending n)
spendingOpening opened pool = do
  let net = pool.poolNetwork
  heightM <- confirmationsHeight pool
  holds <- pendingHolds net
  locks <- coinLocks opened net holds
  return Spending {spendingNetwork = net, spendingBest = heightM, spendingLocks = locks, spendingHolds = holds}

-- | The locks of the coins of a network: the coins that hold tokens,
-- those the pending transactions spend, those of the transactions they
-- replace, those the user locked, and those at the addresses of the tags
-- that lock their coins, but for the tags given. A coin with several
-- locks has the first of them in that order. The coins the pending
-- transactions hold are given ('pendingHolds'): the lock of each says how
-- its transaction holds it.
coinLocks :: (MonadUnliftIO m) => [Tag] -> Network n -> Map OutPoint (CoinHold, PendingTx n) -> ExceptT Failure (DB m) (Map OutPoint CoinLock)
coinLocks opened net holds = do
  byTokens <- tokenOutpoints net
  byUser <- userLockedOutpoints net
  byTags <- tagLockedOutpoints opened net
  return $
    Map.fromSet (const LockedByTokens) byTokens
      <> Map.map (holdLock . fst) holds
      <> Map.fromSet (const LockedByUser) byUser
      <> Map.fromSet (const LockedByTag) byTags
  where
    holdLock SpendsCoin = LockedByTransaction
    holdLock ReplacesItsPayment = LockedByReplacement

-- | The coins of the wallet on a network that hold tokens, as the sync
-- stored them (@insertCoin@). The rows are read from the index of the
-- coins by account, and only on a network of Bitcoin Cash: Bitcoin has no
-- tokens, so nothing is read there.
tokenOutpoints :: (MonadUnliftIO m) => Network n -> ExceptT Failure (DB m) (Set OutPoint)
tokenOutpoints net
  | isNothing net.cashAddrPrefix = return Set.empty
  | otherwise = do
      accounts <- lift $ accountsOnNetwork net
      rows <- lift $ P.selectList [DBCoinAccount P.<-. accounts, DBCoinTokens P.==. True] []
      Set.fromList <$> mapM (orFail . coinOutpoint . P.entityVal) rows

-- | Whether the builder may spend a coin with at least the given
-- confirmations: nothing locks it, neither the tokens it holds, nor a
-- pending transaction, which spends it or replaces its transaction, nor
-- the user nor a tag, a coin from a coinbase has matured (@isImmature@),
-- and an unconfirmed coin comes from a transaction the wallet trusts
-- ('trustedTx'): one it made itself, whether the coin is its change or
-- what one of its portfolios paid another. At zero confirmations, this
-- says whether the coin can be spent now: the spendable flag and balances.
--
-- The maturity is asked before the trust, at every count: a coinbase
-- coin can have no confirmation (@isImmature@), and the trust of
-- 'trustedTx' is for a payment, which the network takes unconfirmed. It
-- gave such a coin to the builder when another portfolio had the coinbase
-- confirmed.
canSpend :: (MonadUnliftIO m, HwNetwork n) => Spending n -> Natural -> OutPoint -> Store.BlockRef -> ExceptT Failure (DB m) Bool
canSpend rules minConf outpoint block
  | confirmations < minConf || outpoint `Map.member` rules.spendingLocks = return False
  | otherwise = do
      immature <- isImmature rules outpoint block
      case (immature, confirmations) of
        (True, _) -> return False
        (False, 0) -> trustedTx rules.spendingNetwork outpoint.hash
        (False, _) -> return True
  where
    confirmations = getConfirmations rules.spendingBest block

-- | Whether a coin is a coinbase coin that has not matured: it has fewer
-- confirmations than 'coinbaseMaturity', none included, and its
-- transaction is a coinbase.
--
-- No coinbase is in the mempool of a node, and a coin of one can still
-- have no confirmation here: a sync keeps what a block that came while it
-- read holds as unconfirmed (@storeAsOf@ of "Haskoin.Wallet.Sync"), and
-- the next sync gives it its block. Such a coin was taken for a payment
-- received, and for one the builder could spend when another portfolio
-- had read the block.
--
-- Only a coin young enough is looked up, by the key of its raw
-- transaction: most coins of a wallet are older.
isImmature :: (MonadUnliftIO m, HwNetwork n) => Spending n -> OutPoint -> Store.BlockRef -> ExceptT Failure (DB m) Bool
isImmature rules outpoint block
  | getConfirmations rules.spendingBest block < coinbaseMaturity = isCoinbaseTx rules.spendingNetwork outpoint.hash
  | otherwise = return False

-- | The coins of a pool the builder may spend, with at least the
-- confirmations asked, as the store last reported them: those of every
-- account of the portfolio on the network, so that a payment can spend
-- BIP44 and BIP84 coins together
spendableCoins :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Natural -> ExceptT Failure (DB m) [Store.Unspent n]
spendableCoins = spendableCoinsOpening []

-- | 'spendableCoins' for a payment that names the given tags with
-- --spend-from-tag: the coins those tags lock are among them
spendableCoinsOpening :: (MonadUnliftIO m, HwNetwork n) => [Tag] -> Pool n -> Natural -> ExceptT Failure (DB m) [Store.Unspent n]
spendableCoinsOpening opened pool minConf = do
  rules <- spendingOpening opened pool
  coins <- orFail . mapM (storedUnspent pool.poolNetwork) =<< poolCoins pool
  filterM (\coin -> canSpend rules minConf coin.outpoint coin.block) coins

-- | The coins the builder may not spend with at least the confirmations
-- asked, the others of 'spendableCoins', each with why (@heldReason@): its
-- lock, or that it is a coinbase coin not yet mature, or that it is not
-- spendable yet, or that only the confirmations asked hold it back.
unspendableCoins :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Natural -> ExceptT Failure (DB m) [(Store.Unspent n, LeftReason)]
unspendableCoins = unspendableCoinsOpening []

-- | 'unspendableCoins' for a payment that names the given tags with
-- --spend-from-tag: the others of 'spendableCoinsOpening'
unspendableCoinsOpening :: (MonadUnliftIO m, HwNetwork n) => [Tag] -> Pool n -> Natural -> ExceptT Failure (DB m) [(Store.Unspent n, LeftReason)]
unspendableCoinsOpening opened pool minConf = do
  rules <- spendingOpening opened pool
  coins <- orFail . mapM (storedUnspent pool.poolNetwork) =<< poolCoins pool
  held <- filterM (\coin -> not <$> canSpend rules minConf coin.outpoint coin.block) coins
  mapM (\coin -> (coin,) <$> heldReason rules coin) held

-- | Why the builder may not spend a coin it holds back: its lock, which
-- comes first, as a coin shows it first. Without a lock, the coin is a
-- coinbase coin not yet mature, or an unconfirmed coin of a transaction
-- the wallet does not trust, which is not spendable yet. Any other coin
-- held back can be spent now, and has fewer confirmations than the
-- payment asked for with --min-conf.
heldReason :: (MonadUnliftIO m, HwNetwork n) => Spending n -> Store.Unspent n -> ExceptT Failure (DB m) LeftReason
heldReason rules coin = case Map.lookup coin.outpoint rules.spendingLocks of
  Just lock -> return (Locked lock)
  Nothing -> do
    immature <- isImmature rules coin.outpoint coin.block
    spendableNow <- canSpend rules 0 coin.outpoint coin.block
    return $ case (immature, spendableNow) of
      (True, _) -> Immature
      (False, True) -> BelowMinConf
      (False, False) -> NotSpendableYet

-- | What a portfolio holds on a network and cannot spend now: how many
-- coins, and what they are worth. A command that could not find the
-- coins it needed says it, and points to coins, which says why each coin
-- waits: the balance would otherwise say one thing and the command
-- another.
data HeldBack = HeldBack
  { heldBackCoins :: !Natural,
    heldBackValue :: !Word64
  }
  deriving (Eq, Show)

-- | The coins given, which the portfolio cannot spend now, counted and
-- added up: Nothing when there is none
heldBackOf :: [Store.Unspent n] -> Maybe HeldBack
heldBackOf [] = Nothing
heldBackOf coins = Just (HeldBack (fromIntegral (length coins)) (sum ((.value.get) <$> coins)))

-- | What a portfolio still lists on a network and no longer has: the
-- coins that transactions already sent took ('sentHolds'). The next sync
-- takes them off the list, and brings what those transactions pay the
-- portfolio.
--
-- They are told apart from the coins that wait (the type t'HeldBack')
-- because the next step is another one. A user who pays twice in a row
-- read that the portfolio \"holds\" the coin the first payment had spent,
-- and coins said \"locked by tx\": nothing said that a sync was all it
-- took to pay from the change.
data TakenBySent = TakenBySent
  { -- | How many transactions took them
    takenBy :: !Natural,
    takenCoins :: !HeldBack,
    -- | Whether one of the transactions pays the portfolio, its change
    -- for instance: a payment of everything leaves nothing to wait for
    takenPaysBack :: !Bool
  }
  deriving (Eq, Show)

-- | The coins a pool lists that a payment may not spend, in the three
-- parts a refusal tells apart, since the next step differs for each
data NotSpendable = NotSpendable
  { -- | The coins that wait: coins says why each does
    waitingCoins :: !(Maybe HeldBack),
    -- | The coins that only --min-conf leaves out. coins shows them as
    -- spendable, so the refusal does not point to it for them.
    belowMinConf :: !(Maybe HeldBack),
    -- | The coins that transactions already sent took
    takenBySent :: !(Maybe TakenBySent)
  }
  deriving (Eq, Show)

-- | The coins a pool lists and cannot spend now, with at least the
-- confirmations asked, for a payment that names the tags given, in the
-- parts a refusal tells apart (the type t'NotSpendable')
notSpendableNow :: (MonadUnliftIO m, HwNetwork n) => [Tag] -> Pool n -> Natural -> ExceptT Failure (DB m) NotSpendable
notSpendableNow opened pool minConf = do
  listed <- unspendableCoinsOpening opened pool minConf
  sent <- sentHolds pool.poolNetwork
  let (taken, kept) = partition ((`Set.member` Set.unions (snd <$> sent)) . (.outpoint) . fst) listed
      (young, waiting) = partition ((== BelowMinConf) . snd) kept
      takers = [p | (p, held) <- sent, any ((`Set.member` held) . (.outpoint) . fst) taken]
  paysBack <- lift $ or <$> mapM (paysPool pool) takers
  return
    NotSpendable
      { waitingCoins = heldBackOf (fst <$> waiting),
        belowMinConf = heldBackOf (fst <$> young),
        takenBySent = (\coins -> TakenBySent (genericLength takers) coins paysBack) <$> heldBackOf (fst <$> taken)
      }

-- | What the coins at each address of the account of a pool are worth, and
-- what those that can be spent now are worth, by the text of the address,
-- for the given addresses only: the index of the coins by account and
-- address makes a page of addresses as quick to show in a large account as
-- in a small one. An address that holds no coin is left out.
--
-- addresses shows both amounts. With the spendable one alone, an address
-- whose coin is locked or waits read as one that a payment had emptied.
coinTotalsAtAddresses :: (MonadUnliftIO m, HwNetwork n) => Pool n -> DBAccountId -> [Text] -> ExceptT Failure (DB m) (Map Text CoinTotals)
coinTotalsAtAddresses pool accId addrs = do
  rules <- spendingOf pool
  totalsByAddress rules =<< balanceColumns [accId] (Just addrs)

-- | The coins of a pool added up, those of every account of the
-- portfolio on the network: the value of all of them, and of those that
-- can be spent now. One read of the coins gives both, so they are the
-- total and the spendable amount of balances for the same pool.
coinTotals :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT Failure (DB m) CoinTotals
coinTotals pool = do
  rules <- spendingOf pool
  accounts <- lift $ map fst <$> poolAccounts pool
  fold <$> (totalsByAddress rules =<< balanceColumns accounts Nothing)

-- | Those coins added up at each of their addresses: every coin counts in
-- the total of its address, and in its spendable amount when it can be
-- spent now
totalsByAddress :: (MonadUnliftIO m, HwNetwork n) => Spending n -> [(OutPoint, Text, Word64, Store.BlockRef)] -> ExceptT Failure (DB m) (Map Text CoinTotals)
totalsByAddress rules coins = do
  spendable <- spendableValues rules coins
  return . Map.fromListWith (<>) $
    [(addr, CoinTotals value 0) | (_, addr, value, _) <- coins] <> [(addr, CoinTotals 0 value) | (addr, value) <- spendable]

-- | The addresses of the given accounts of a pool that hold coins, each
-- with the balance of its coins, the largest total first. Addresses with
-- the same total follow the order of their accounts, then of their
-- derivation paths, so that the order is settled. In the reverse order,
-- its mirror, the smallest total comes first, and addresses with the same
-- total follow their accounts and their paths from the last to the
-- first. Those after the address given in the order, with its balance,
-- or the first ones, up to the count, or all of them. The order adds up
-- every coin of the accounts, in one query; the spendable values are read
-- for the addresses listed only.
--
-- With a filter of tags, only the addresses the filter keeps are given,
-- those that have any of the tags and those without a tag when asked
-- for: the coins at the other addresses are left out before they are
-- added up.
coinBalancesAfter :: (MonadUnliftIO m, HwNetwork n) => ListingOrder -> Pool n -> [DBAccountId] -> TagFilter -> Maybe (DBAddress, CoinBalance) -> Maybe Natural -> ExceptT Failure (DB m) [(DBAddress, CoinBalance)]
coinBalancesAfter order pool accIds tagged = coinBalances order pool accIds tagged Nothing

-- | Those of the given addresses of the accounts of a pool that hold
-- coins, each with the balance of its coins, in the usual order of
-- 'coinBalancesAfter'
coinBalancesAt :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [DBAccountId] -> [Text] -> ExceptT Failure (DB m) [(DBAddress, CoinBalance)]
coinBalancesAt pool accIds addrs = coinBalances UsualOrder pool accIds noTagFilter (Just addrs) Nothing Nothing

-- | The addresses of the accounts of a pool that hold coins, each with the
-- balance of its coins, the largest total first, or in the reverse of that
-- order: at the given addresses or at all of them, after the given one or
-- from the first, up to the count or all of them. With a filter of tags,
-- only the addresses it keeps.
coinBalances ::
  (MonadUnliftIO m, HwNetwork n) =>
  ListingOrder ->
  Pool n ->
  [DBAccountId] ->
  TagFilter ->
  Maybe [Text] ->
  Maybe (DBAddress, CoinBalance) ->
  Maybe Natural ->
  ExceptT Failure (DB m) [(DBAddress, CoinBalance)]
coinBalances order pool accIds tagged addrsM afterM countM = do
  rows <- lift . select . from $ \(c `InnerJoin` a) -> do
    on $ c ^. DBCoinAccount ==. a ^. DBAddressAccount &&. c ^. DBCoinAddress ==. a ^. DBAddressAddress
    where_ $ c ^. DBCoinAccount `in_` valList accIds
    when (isTagFiltered tagged) $ where_ (coinAtKept tagged c)
    forM_ addrsM $ \addrs -> where_ $ c ^. DBCoinAddress `in_` valList addrs
    groupBy (a ^. DBAddressAccount, a ^. DBAddressInternal, a ^. DBAddressIndex)
    let total = sum_ (c ^. DBCoinValue)
        -- The total goes down in the usual order, and the account and
        -- the path go up
        largestLast = turned order
    -- After the address given, in the usual order: a smaller total, or
    -- the same total and an account, then a path, after its own
    forM_ afterM $ \(addr, balance) -> do
      let given = just (val (coinBalanceTotal balance))
          sameAccount = a ^. DBAddressAccount ==. val (dBAddressAccount addr)
          pathAfter =
            afterIn order (a ^. DBAddressInternal) (val (dBAddressInternal addr))
              ||. (a ^. DBAddressInternal ==. val (dBAddressInternal addr) &&. afterIn order (a ^. DBAddressIndex) (val (dBAddressIndex addr)))
          placeAfter = afterIn order (a ^. DBAddressAccount) (val (dBAddressAccount addr)) ||. (sameAccount &&. pathAfter)
      having $ afterIn largestLast total given ||. (total ==. given &&. placeAfter)
    orderBy [ascendingIn largestLast total, ascendingIn order (a ^. DBAddressAccount), ascendingIn order (a ^. DBAddressInternal), ascendingIn order (a ^. DBAddressIndex)]
    forM_ countM $ limit . rowLimit
    return (a, total)
  -- An address of the page holds a coin at least, so its total is never null
  let held = [(P.entityVal a, fromMaybe 0 total) | (a, Value total) <- rows]
  rules <- spendingOf pool
  coins <- balanceColumns accIds (Just (dBAddressAddress . fst <$> held))
  byAddress <- Map.fromListWith (<>) <$> mapM (coinShare rules) coins
  return [(addr, Map.findWithDefault (CoinBalance total 0 0 0 0 0) (dBAddressAddress addr) byAddress) | (addr, total) <- held]

-- | What a coin adds to the balance of its address: its value to the
-- total, and to the part its state puts it in. A locked coin cannot be
-- spent (@canSpend@), so no coin counts in two parts. A pending
-- transaction holds a coin it spends and a coin of a transaction it
-- replaces alike: both count in the same part.
coinShare :: (MonadUnliftIO m, HwNetwork n) => Spending n -> (OutPoint, Text, Word64, Store.BlockRef) -> ExceptT Failure (DB m) (Text, CoinBalance)
coinShare rules (outpoint, addr, value, block) = do
  spendable <- canSpend rules 0 outpoint block
  let lock = Map.lookup outpoint rules.spendingLocks
      partIf held = if held then value else 0
  return
    ( addr,
      CoinBalance
        value
        (partIf spendable)
        (partIf (lock `elem` [Just LockedByTransaction, Just LockedByReplacement]))
        (partIf (lock == Just LockedByUser))
        (partIf (lock == Just LockedByTag))
        (partIf (lock == Just LockedByTokens))
    )

-- | What the totals of the coins read of the coins of accounts of one
-- network, at the given addresses or at all of them: the outpoint,
-- address, value and block of each.
--
-- The addresses are asked about 'inListBatch' at a time. A listing read
-- whole, as --json, --csv and exportsheet read it, asks about every
-- address of an account, and the total of balances about every address
-- that holds coins. SQLite takes no more than 32766 values in one query,
-- and refused the whole listing of a portfolio with more addresses.
balanceColumns :: (MonadUnliftIO m) => [DBAccountId] -> Maybe [Text] -> ExceptT Failure (DB m) [(OutPoint, Text, Word64, Store.BlockRef)]
balanceColumns = balanceColumnsBy inListBatch

-- | @balanceColumns@, asking about the given number of addresses in each
-- query
balanceColumnsBy :: (MonadUnliftIO m) => Natural -> [DBAccountId] -> Maybe [Text] -> ExceptT Failure (DB m) [(OutPoint, Text, Word64, Store.BlockRef)]
balanceColumnsBy batch accIds addrsM = do
  rows <- lift $ case addrsM of
    Nothing -> select (coinsAt Nothing)
    Just addrs -> concat <$> mapM (select . coinsAt . Just) (chunksOf (fromIntegral (max 1 batch)) addrs)
  orFail $ forM rows $ \(Value key, Value addr, Value value, Value blockBytes) -> do
    outpoint <- readOutpoint key
    block <- readBlock outpoint blockBytes
    return (outpoint, addr, value, block)
  where
    -- The columns of the coins of the accounts, at some addresses or at
    -- every one
    coinsAt someM = from $ \c -> do
      where_ $ c ^. DBCoinAccount `in_` valList accIds
      forM_ someM $ \some -> where_ $ c ^. DBCoinAddress `in_` valList some
      return (c ^. DBCoinOutpoint, c ^. DBCoinAddress, c ^. DBCoinValue, c ^. DBCoinBlockRef)

-- | The address and value of those coins that can be spent now
spendableValues :: (MonadUnliftIO m, HwNetwork n) => Spending n -> [(OutPoint, Text, Word64, Store.BlockRef)] -> ExceptT Failure (DB m) [(Text, Word64)]
spendableValues rules coins = do
  spendable <- filterM (\(outpoint, _, _, block) -> canSpend rules 0 outpoint block) coins
  return [(addr, value) | (_, addr, value, _) <- spendable]

-- | The confirmations a coinbase needs before it can be spent: consensus
-- lets a transaction spend it in the 100th block after its own, so from
-- the mempool once it has 100
coinbaseMaturity :: Natural
coinbaseMaturity = 100

-- | Whether the transaction is a coinbase, as the raw transaction stored for
-- its coins shows. The sync stores the raw transaction of every coin
-- before the coin ('checkListedCoins'). A coin without one, which only a
-- database written apart from the sync holds, counts as ordinary: the
-- builder needs the raw transaction of every coin it spends, and fails
-- without it.
isCoinbaseTx :: forall m n. (MonadUnliftIO m, HwNetwork n) => Network n -> TxHash -> ExceptT Failure (DB m) Bool
isCoinbaseTx _ tid = maybe False coinbase <$> lookupRawTx tid
  where
    coinbase :: Tx n -> Bool
    -- A coinbase has a single input, which spends nothing
    coinbase tx = map (.outpoint) tx.inputs == [nullOutPoint]

-- | Whether the coins of a transaction can be spent before it confirms: it
-- is confirmed, or the wallet made it ('walletTransaction') from coins that
-- can be spent by this same rule. It is confirmed when a portfolio that is
-- not stale has it in a block (@confirmedInChain@). Whoever holds the keys
-- of the inputs can replace the transaction until it confirms, which also
-- undoes every transaction built on it. When the inputs are coins of the wallet's own
-- portfolios, that is the user: the change of a payment and what one
-- portfolio pays another are as safe as each other. A transaction the
-- sync has not stored for every portfolio that spends in it, or has found
-- dead, is not trusted.
--
-- The walk keeps what it found of each transaction, so that a parent two
-- transactions share is looked at once. A transaction met again while its
-- own parents are being looked at spends itself, through others or
-- directly: no chain holds such transactions, so a store that reports them
-- lies, and they are not trusted. The walk then ends, where it would
-- otherwise go round for ever.
trustedTx :: forall m n. (MonadUnliftIO m, HwNetwork n) => Network n -> TxHash -> ExceptT Failure (DB m) Bool
trustedTx net tid = evalStateT (trusted tid) Map.empty
  where
    -- What the walk found of each transaction: Nothing while its parents
    -- are being looked at, then whether it is trusted
    trusted :: TxHash -> StateT (Map TxHash (Maybe Bool)) (ExceptT Failure (DB m)) Bool
    trusted t = do
      found <- gets (Map.lookup t)
      case found of
        Just (Just verdict) -> return verdict
        -- Met again on its own path: a cycle
        Just Nothing -> return False
        Nothing -> do
          modify (Map.insert t Nothing)
          verdict <- judge t
          modify (Map.insert t (Just verdict))
          return verdict
    judge t = do
      stored <- lift $ liveSummaries net t
      confirmed <- lift $ confirmedInChain [portfolio | (portfolio, block, _) <- stored, Store.confirmed block]
      if confirmed
        then return True
        else trustedUnconfirmed [summary | (_, _, summary) <- stored]
    -- Whether one of the portfolios given, which have the transaction in
    -- a block, is not stale. A stale portfolio read its blocks on a branch
    -- that the chain replaced since
    -- (the type t'Haskoin.Wallet.Database.BestBlock.Staleness'): the
    -- transaction may be back in the mempool, where a portfolio synced
    -- later has it, and whoever made it can replace it again. Its block
    -- gave the trust of a confirmation to a payment that had none. The
    -- row of a portfolio is read only when it has the transaction in a
    -- block, by its key.
    confirmedInChain portfolios = any isNothing <$> mapM (staleHeight . (`Pool` net)) portfolios
    -- The wallet made it, from transactions trusted by this same rule
    trustedUnconfirmed summaries
      | walletTransaction summaries = allM trusted (nubOrd (concatMap spentTxids summaries))
      | otherwise = return False
    -- Whether all are trusted, looking no further than the first that is not
    allM _ [] = return True
    allM f (x : xs) = do
      ok <- f x
      if ok then allM f xs else return False

{- Locks of the user -}

-- | Lock a coin of the wallet at the user's request: the builder no longer
-- offers it, and no pending transaction may spend it, until the user
-- unlocks it. Only a coin the user can lock is locked: one a pending
-- transaction holds is refused (@heldAlready@),
-- and so is one the user locked already. A
-- coin a tag locks takes the lock of the user too, which holds it for a
-- payment that names the tag. The lock stays while the coin confirms,
-- moves to the coin that replaces it when its payment is replaced
-- ('lockHeirs'), and goes with the coin once it is spent.
-- Returns where the coin is and the coin as coins shows it.
lockCoin :: (MonadUnliftIO m) => (AnyNetwork, DBCoin) -> ExceptT Failure (DB m) (On (Placed JsonCoin))
lockCoin held@(_, row) = do
  outpoint <- orFail $ coinOutpoint row
  On _ pool <- accountPool <$> getAccountById (dBCoinAccount row)
  rules <- spendingOf pool
  forM_ (holderOf rules outpoint) $ failWith . heldAlready
  case Map.lookup outpoint rules.spendingLocks of
    Just LockedByUser -> failWith "The coin is already locked"
    Just LockedByTokens -> failWith "The coin holds tokens (CashTokens), and hw never spends such a coin: it needs no lock"
    _ -> setLockedByUser (dBCoinAccount row) outpoint True
  shownCoin held

-- | Why lockcoin refuses a coin a pending transaction holds: the
-- transaction, by the short id pendingtxs shows, and the command that
-- frees the coin.
--
-- For a coin the transaction spends, the lock would say that nothing
-- spends the coin while a payment that does waits to be signed or sent,
-- so the user settles that payment first. A coin of a payment that the
-- transaction replaces goes once the replacement is sent, so the user
-- settles the replacement first. A lock put before the replacement was
-- prepared stays, and moves to the change of the replacement when that
-- is at the same address ('lockHeirs').
heldAlready :: (CoinHold, PendingTx n) -> String
heldAlready (hold, holder) = "The pending transaction " <> short <> what <> ": deletetx " <> short <> " frees it"
  where
    short = pendingShortId holder
    what = case hold of
      SpendsCoin -> " spends the coin already"
      ReplacesItsPayment -> " replaces the payment the coin comes from"

-- | Why unlockcoin refuses a coin that a pending transaction holds and
-- that lockcoin did not lock: the transaction, by the short id pendingtxs
-- shows, how it holds the coin, and the command that frees the coin.
-- With several pending transactions, "a pending transaction" alone left
-- the user to read each one for the coin.
heldNotLocked :: (CoinHold, PendingTx n) -> String
heldNotLocked (hold, holder) =
  "The coin is locked by the pending transaction " <> short <> ", which " <> what <> ", not by lockcoin: deletetx " <> short <> " frees it"
  where
    short = pendingShortId holder
    what = case hold of
      SpendsCoin -> "spends it"
      ReplacesItsPayment -> "replaces the payment it comes from"

-- | Unlock a coin the user locked. A coin a pending transaction holds is
-- freed by deleting that transaction instead (@heldNotLocked@), and a
-- coin a tag locks by telling the tag to unlock its coins.
--
-- The lock of the user is read from the coin itself, not from the one
-- lock the coin shows: a replacement prepared after lockcoin holds the
-- coin too, and shows first. The lock of the user still comes off, and
-- the coin stays held by the replacement.
unlockCoin :: (MonadUnliftIO m) => (AnyNetwork, DBCoin) -> ExceptT Failure (DB m) (On (Placed JsonCoin))
unlockCoin held@(_, row) = do
  outpoint <- orFail $ coinOutpoint row
  On _ pool <- accountPool <$> getAccountById (dBCoinAccount row)
  rules <- spendingOf pool
  unless (dBCoinLockedByUser row) $ do
    forM_ (holderOf rules outpoint) $ failWith . heldNotLocked
    failWith $ case Map.lookup outpoint rules.spendingLocks of
      Just LockedByTag -> "The coin is locked by a tag of its address, not by lockcoin. hw tags shows the tags that lock their coins: hw tag TAG --unlock-coins unlocks them, and --spend-from-tag TAG spends them"
      Just LockedByTokens -> "The coin holds tokens (CashTokens), and nothing unlocks it: hw does not handle tokens and never spends such a coin. Move it with a wallet that handles the tokens of Bitcoin Cash"
      _ -> "The coin is not locked"
  setLockedByUser (dBCoinAccount row) outpoint False
  shownCoin held

-- | The accounts that hold the coins, each once, on any network. A coin
-- the wallet does not hold has none.
coinHolders :: (MonadUnliftIO m) => [OutPoint] -> ExceptT Failure (DB m) [(DBAccountId, DBAccount)]
coinHolders outpoints = do
  rows <- lift $ concat <$> mapM coinRows outpoints
  getAccountsById $ nubOrd $ dBCoinAccount <$> rows

-- | The pools of the database that a transaction touches on a network,
-- each once: those whose coins it spends, then those it pays. They are
-- the pools whose coins and history the transaction changes once the
-- network has it, so the command that sent it syncs them
-- (@syncAfterSending@ of "Haskoin.Wallet.Commands"). The pool that holds
-- a pending transaction is always one of them: it pays, or it is paid.
-- A sweep by one portfolio of a coin of another touches both.
touchedPools :: (MonadUnliftIO m, HwNetwork n) => Network n -> Tx n -> ExceptT Failure (DB m) [Pool n]
touchedPools net tx = do
  holders <- coinHolders ((.outpoint) <$> tx.inputs)
  paid <- lift $ poolsPaidBy net tx
  return $ nubOrdOn (.poolPortfolio) ([pool | (_, acc) <- holders, On poolNet pool <- [accountPool acc], Just Refl <- [sameNetwork poolNet net]] <> paid)

-- | The one row of a coin the user named, by its outpoint, with the
-- network of its account. The coin is looked for on the networks hw
-- shows. A coin with rows on several of them names the one on the
-- network given, the --network of the command, or else the one on the
-- default network of the configuration. When neither settles it, the
-- user is asked for --network, with the networks named. A coin the
-- wallet has on hidden networks alone is refused, with the way to show
-- its network ('onHiddenNetworks').
--
-- With a portfolio named by a program, only the rows of that portfolio
-- count. Two portfolios hold the same outpoint only when they have a key
-- in common, which the keys of a mnemonic never give them and the public
-- keys of a wallet file can. A --network or a default network that chose
-- among the rows of every portfolio would then hand the command the row
-- of a portfolio it must not touch. The refusals tell of the named
-- portfolio alone.
walletCoin :: (MonadUnliftIO m) => Config -> Workplace -> Maybe AnyNetwork -> OutPoint -> ExceptT Failure (DB m) (AnyNetwork, DBCoin)
walletCoin cfg work netM outpoint = do
  rows <- lift $ coinRows outpoint
  holders <- forM rows $ \row -> (,row) <$> getAccountById (dBCoinAccount row)
  let atWork acc = maybe True ((== dBAccountPortfolio acc) . (.portfolioId)) (namedPortfolio work)
      everywhere = [(accountNetwork acc, row) | (acc, row) <- holders, atWork acc]
  let found = onShownNetworks cfg fst everywhere
      onNetwork net = [held | held@(rowNet, _) <- found, rowNet == net]
      networks = nubOrdOn (.name) (fst <$> found)
  case (netM, found) of
    (_, [])
      | null everywhere -> failWith ("The wallet has no coin " <> coinText outpoint)
      | otherwise -> failWith (onHiddenNetworks ("The coin " <> coinText outpoint) (fst <$> everywhere))
    (Just net, _) -> case onNetwork net of
      held : _ -> return held
      [] -> failWith $ "The coin " <> coinText outpoint <> " is on " <> networksText networks <> ", not on the --network " <> net.name
    (Nothing, [held]) -> return held
    (Nothing, _) -> case onNetwork (configDefaultNetwork cfg) of
      held : _ -> return held
      [] -> failWith $ "The coin " <> coinText outpoint <> " is on " <> networksText networks <> ": give the --network"

-- | Lock a coin of the account as lockcoin does, or take that lock off as
-- unlockcoin does
setLockedByUser :: (MonadUnliftIO m) => DBAccountId -> OutPoint -> Bool -> ExceptT Failure (DB m) ()
setLockedByUser accId outpoint locked =
  lift $ P.update (coinKey accId outpoint) [DBCoinLockedByUser P.=. locked]

-- | The coins of the account the user locked, in the order of their
-- outpoints: what exportwallet writes
userLockedCoins :: (MonadUnliftIO m) => DBAccountId -> DB m [DBCoin]
userLockedCoins accId =
  map P.entityVal <$> P.selectList [DBCoinAccount P.==. accId, DBCoinLockedByUser P.==. True] [P.Asc DBCoinOutpoint]

-- | A coin as coins shows it now, with where it is: what show answers. It
-- changes nothing.
shownCoin :: (MonadUnliftIO m) => (AnyNetwork, DBCoin) -> ExceptT Failure (DB m) (On (Placed JsonCoin))
shownCoin (_, row) = do
  acc <- getAccountById (dBCoinAccount row)
  -- The network of the account of the coin, which is the one given
  case accountPool acc of
    On net pool -> do
      place <- poolPlace pool
      rules <- spendingOf pool
      On net . Placed place.placePortfolio <$> toJsonCoin rules pool row

{- The coins against their transactions -}

-- | Refuse a coin the transaction it comes from does not pay as the store
-- reports it: the transaction is named by its hash, so its output is what
-- the coin holds, whatever the store says. A store that reported a coin
-- below its value would have hw build a payment whose fee takes the
-- difference: 1 btc reported as 0.0011 btc gave a fee of 0.9989 btc. The
-- transaction must be the coin's own, of the hash of its outpoint.
checkCoinOutput :: Tx n -> Store.Unspent n -> Either String ()
checkCoinOutput parent coin = do
  output <-
    maybe (Left (named <> ", but its transaction has " <> show (length parent.outputs) <> " outputs")) Right $
      listToMaybe (drop (fromIntegral coin.outpoint.index) parent.outputs)
  when (output.value /= coin.value) $
    Left (named <> " as worth " <> show coin.value.get <> " satoshis, but its transaction pays " <> show output.value.get)
  when (output.script /= coin.script) $
    Left (named <> " at another script than its transaction pays")
  where
    named = "The store reports the coin " <> coinText coin.outpoint

-- | Whether the raw transaction stored under the hash of its outpoint
-- pays each coin the store lists ('checkCoinOutput'): Left the reason to
-- refuse the answer of the store, for the first coin it does not pay. The
-- sync asks this once it has stored the raw transactions, each checked
-- against the id it was asked under
-- ('Haskoin.Wallet.Store.rawTransactions'), before it stores a coin. So
-- every coin is checked, and its value is the one its transaction pays,
-- in the views as in the payments.
--
-- The refusal is given, not thrown: it is a failure of the store, which
-- the sync tells the store of ('Haskoin.Wallet.Store.refusedAnswer').
-- A failure of the action itself is one of the database: a raw
-- transaction that is not stored, or that does not read.
checkListedCoins :: (MonadUnliftIO m, HwNetwork n) => [Store.Unspent n] -> ExceptT Failure (DB m) (Either String ())
checkListedCoins coins = checkCoinsPaid <$> storedParents coins

-- | The transactions the coins come from, each once, in the order of the
-- coins, as a builder puts them in the signing data: read from the
-- database, and each coin checked against its output ('checkCoinOutput'),
-- so that no transaction is built on a value that a store got wrong.
coinParents :: (MonadUnliftIO m, HwNetwork n) => [Store.Unspent n] -> ExceptT Failure (DB m) [Tx n]
coinParents coins = do
  paid <- storedParents coins
  orFail $ checkCoinsPaid paid
  return (fst <$> paid)

-- | The stored transaction of each of the coins, with the coins that come
-- from it ('coinsByParent'). A coin whose raw transaction is not stored
-- fails, as a failure of the database: the sync stores it before the coin.
storedParents :: (MonadUnliftIO m, HwNetwork n) => [Store.Unspent n] -> ExceptT Failure (DB m) [(Tx n, [Store.Unspent n])]
storedParents coins = forM (coinsByParent coins) $ \(tid, its) -> (,its) <$> getRawTx tid

-- | Refuse a coin that its transaction does not pay ('checkCoinOutput'),
-- each transaction given with the coins that come from it
-- ('coinsByParent'): for the coins of the wallet and their stored
-- transactions, and for coins and transactions that come from the store
-- together, as those of a sweep
checkCoinsPaid :: [(Tx n, [Store.Unspent n])] -> Either String ()
checkCoinsPaid = mapM_ (\(parent, its) -> mapM_ (checkCoinOutput parent) its)

-- | The coins by the transaction they come from: each transaction once,
-- in the order of its first coin, with its coins in their order
coinsByParent :: [Store.Unspent n] -> [(TxHash, [Store.Unspent n])]
coinsByParent coins = [(tid, Map.findWithDefault [] tid byParent) | tid <- nubOrd (parentOf <$> coins)]
  where
    parentOf coin = coin.outpoint.hash
    byParent = Map.fromListWith (flip (<>)) [(parentOf coin, [coin]) | coin <- coins]

-- | The coins among the given ones that the inputs of the transaction
-- spend, in the order of the inputs
coinsSpentBy :: Tx n -> [Store.Unspent n] -> [Store.Unspent n]
coinsSpentBy tx coins = mapMaybe (\input -> Map.lookup input.outpoint byOutpoint) tx.inputs
  where
    byOutpoint = Map.fromList [(c.outpoint, c) | c <- coins]

{- Refreshing -}

-- | What a refresh changed: how many coins were inserted, rewritten or
-- deleted, the coins inserted and deleted, and the locks of the user that
-- moved from a coin deleted to a coin inserted ('lockHeirs'), each as the
-- coin that lost the lock, then the coin that took it
data Refreshed = Refreshed
  { refreshedCount :: !Int,
    insertedCoins :: ![DBCoin],
    deletedCoins :: ![DBCoin],
    movedLocks :: ![(OutPoint, OutPoint)]
  }
  deriving (Eq, Show)

instance Semigroup Refreshed where
  a <> b =
    Refreshed
      { refreshedCount = a.refreshedCount + b.refreshedCount,
        insertedCoins = a.insertedCoins <> b.insertedCoins,
        deletedCoins = a.deletedCoins <> b.deletedCoins,
        movedLocks = a.movedLocks <> b.movedLocks
      }

instance Monoid Refreshed where
  mempty = Refreshed 0 [] [] []

-- | Bring the coins of the account at the addresses in line with what the
-- store lists: insert the coins that are new, rewrite those whose block
-- or time changed, delete those the store no longer lists. A coin the
-- store lists twice is stored once. The value of a coin never changes,
-- and neither does whether it holds tokens, so one that differs is a
-- stored one gone wrong, which a full sync repairs here.
--
-- A coin the user locked may go while the coin of the transaction that
-- replaced its own comes at the same address. The new coin is then
-- stored locked ('lockHeirs').
--
-- Each coin takes the time of the transaction that paid it, which the
-- function given tells: the time of its summary, which the sync stores
-- before the coins. coins shows a coin with that time. The time of a
-- summary changes only when its transaction is fetched again, as when it
-- is confirmed, and the coins at its addresses are then refreshed too.
refreshCoins ::
  (MonadUnliftIO m, HwNetwork n) =>
  Network n ->
  DBAccountId ->
  (TxHash -> UTCTime) ->
  [Address n] ->
  [Store.Unspent n] ->
  ExceptT Failure (DB m) Refreshed
refreshCoins net accId timeOf addrs unspents = mconcat <$> mapM refreshAddress addrs
  where
    listed = groupCoins net unspents
    refreshAddress addr = do
      let addrText = addrToText addr
      rows <- lift $ P.selectList [DBCoinAccount P.==. accId, DBCoinAddress P.==. addrText] []
      let stored = Map.fromList [(dBCoinOutpoint row, row) | P.Entity _ row <- rows]
          current = Map.findWithDefault Map.empty addrText listed
          gone = Map.elems $ stored `Map.difference` current
          new = Map.elems $ current `Map.difference` stored
          moved =
            [ coin
            | (coin, row) <- Map.elems (Map.intersectionWith (,) current stored),
              encodeSerial coin.block /= dBCoinBlockRef row
                || coin.value.get /= dBCoinValue row
                || timeOf coin.outpoint.hash /= dBCoinTime row
                || holdsTokens net coin.script /= dBCoinTokens row
            ]
      heirs <- lockHeirs net gone ((.outpoint) <$> new)
      lift $ forM_ gone deleteCoin
      lift $ forM_ moved $ \coin -> rewriteCoin net accId (timeOf coin.outpoint.hash) coin
      inserted <- forM new $ \coin ->
        insertCoin net accId (coin.outpoint `elem` (snd <$> heirs)) (timeOf coin.outpoint.hash) coin
      return
        Refreshed
          { refreshedCount = length gone + length moved + length new,
            insertedCoins = inserted,
            deletedCoins = gone,
            movedLocks = heirs
          }

-- | The locks of the user that move when coins of an address go and
-- others come: each coin that is gone and that the user had locked, with
-- the new coin that takes its lock.
--
-- Whoever made a payment that has no block yet can replace it, to raise
-- its fee. The same payment then arrives under another id, so its coin
-- is a new one, and the coin the user locked is gone. The user locked
-- the money and not an id: without the move, the next payment could
-- spend what was set aside, and nothing would say so.
--
-- A new coin takes the lock when its transaction replaced the
-- transaction of the locked coin, that is, when the two spend a coin in
-- common. The raw transactions tell, and both are stored here: the sync
-- stores those of the new coins before the coins, and drops those of the
-- coins that are gone after them. The summaries cannot tell, since they
-- keep only the coins of the wallet that a transaction spends. A raw
-- transaction that is missing or does not read tells nothing, and the
-- lock then goes with its coin.
--
-- Two cases are left out on purpose. A locked coin that is spent, or
-- whose payment was dropped, has no replacement, and its lock goes with
-- it. A replacement that pays another address of the wallet takes no
-- lock, since the refresh goes one address at a time.
lockHeirs :: forall m n. (MonadUnliftIO m, HwNetwork n) => Network n -> [DBCoin] -> [OutPoint] -> ExceptT Failure (DB m) [(OutPoint, OutPoint)]
lockHeirs _ gone new = do
  locked <- orFail $ mapM coinOutpoint (filter dBCoinLockedByUser gone)
  if null locked || null new
    then return []
    else do
      txs <- Map.fromList . catMaybes <$> mapM rawOf (nubOrd ((.hash) <$> locked <> new))
      return (heirsOf txs locked new)
  where
    rawOf :: TxHash -> ExceptT Failure (DB m) (Maybe (TxHash, Tx n))
    rawOf hash = either (const Nothing) (fmap (hash,)) <$> lift (runExceptT (lookupRawTx hash))

-- | Each new coin whose transaction replaced the transaction of a locked
-- coin, after that locked coin: the pairs of 'lockHeirs', from the raw
-- transactions known. A transaction that pays the address twice gives
-- two heirs to one locked coin, and both take the lock: too many locks
-- show in coins, and a lock too few does not.
heirsOf :: Map TxHash (Tx n) -> [OutPoint] -> [OutPoint] -> [(OutPoint, OutPoint)]
heirsOf txs locked new =
  [(old, heir) | heir <- new, old <- take 1 (filter (`replacedBy` heir) locked)]
  where
    replacedBy old heir =
      old.hash /= heir.hash
        && fromMaybe False (spendSameCoin <$> Map.lookup old.hash txs <*> Map.lookup heir.hash txs)

-- | Whether two transactions spend a coin in common. A chain holds one of
-- them at most, so when the network has one, it took it in the place of
-- the other.
spendSameCoin :: Tx n -> Tx n -> Bool
spendSameCoin a b = any (`elem` spent b) (spent a)
  where
    spent tx = (.outpoint) <$> tx.inputs

-- | Store a coin of the account, at the address it pays, with the time
-- of the transaction that paid it, locked by the user or not. Whether the
-- coin holds tokens is stored with it ('holdsTokens'): the row does not
-- keep the script field that tells, and 'tokenOutpoints' reads it for
-- every listing and every payment.
insertCoin :: (MonadUnliftIO m, HwNetwork n) => Network n -> DBAccountId -> Bool -> UTCTime -> Store.Unspent n -> ExceptT Failure (DB m) DBCoin
insertCoin net accId locked paidAt coin = do
  addr <-
    liftMaybe (failureSaying ("The coin " <> coinText coin.outpoint <> " pays no address of the network")) $
      addrToText <$> coin.address
  time <- liftIO getCurrentTime
  -- A row with this key holds the coin under another address, which only
  -- a database gone wrong does. The coin takes the row over, so that a
  -- full sync gets past it, and what the user locked stays locked.
  let key = coinKey accId coin.outpoint
  previousM <- lift $ P.get key
  let row =
        DBCoin
          { dBCoinAccount = accId,
            dBCoinOutpoint = outpointBytes coin.outpoint,
            dBCoinAddress = addr,
            dBCoinValue = coin.value.get,
            dBCoinBlockRef = encodeSerial coin.block,
            dBCoinTime = paidAt,
            dBCoinLockedByUser = locked || maybe False dBCoinLockedByUser previousM,
            dBCoinTokens = holdsTokens net coin.script,
            dBCoinCreated = time
          }
  lift $ P.repsert key row
  return row

-- | Give a stored coin the block and the value the store now reports for
-- it, the time of the transaction that paid it, and whether it holds
-- tokens. Whether the user locked it stays.
rewriteCoin :: (MonadUnliftIO m) => Network n -> DBAccountId -> UTCTime -> Store.Unspent n -> DB m ()
rewriteCoin net accId paidAt coin =
  P.update
    (coinKey accId coin.outpoint)
    [DBCoinBlockRef P.=. encodeSerial coin.block, DBCoinValue P.=. coin.value.get, DBCoinTime P.=. paidAt, DBCoinTokens P.=. holdsTokens net coin.script]

-- | Delete a stored coin
deleteCoin :: (MonadUnliftIO m) => DBCoin -> DB m ()
deleteCoin row = P.delete (DBCoinKey (dBCoinAccount row) (dBCoinOutpoint row))

{- The coins a transaction leaves -}

-- | Why a transaction just prepared leaves a coin of the portfolio: a coin
-- that coin control chose, or, for a send-all, any coin of the portfolio
-- on the network
data LeftReason
  = -- | Worth less than the fee to spend it, and left as the user chose
    WorthLessThanFee
  | -- | Locked, by the tokens it holds, by the user, by a pending
    -- transaction, which spends it or replaces its transaction, or by a
    -- tag of its address that the payment did not name
    Locked !CoinLock
  | -- | Not confirmed enough yet
    NotSpendableYet
  | -- | A coinbase coin not yet mature. It has a reason of its own: a
    -- coin with 99 confirmations that is "not spendable yet" left the
    -- user without the rule that holds it.
    Immature
  | -- | Spendable, but with fewer confirmations than --min-conf asks
    -- for. It has a reason of its own: coins shows such a coin as
    -- spendable, and "not spendable yet" below that word said the
    -- contrary, without the option that left the coin out.
    BelowMinConf
  | -- | Spendable, but not among the coins chosen with --coin,
    -- --spend-from or --spend-from-tag
    NotGiven
  | -- | Spendable, but of the type of address --coin-type leaves out
    OtherType
  deriving (Eq, Show)

-- | Whether the reason is a choice of the user among the coins that
-- could be spent: one not named with --coin, --spend-from or
-- --spend-from-tag, or of the type --coin-type leaves out. A send-all of
-- one address of a large wallet leaves every other coin so. The user
-- knows them, since the option says which they are, and coins lists
-- them. The other reasons hold a coin the user may have meant to send.
leftByChoice :: LeftReason -> Bool
leftByChoice = (`elem` [NotGiven, OtherType])

instance ToJSON LeftReason where
  toJSON = String . cs . reasonName

instance FromJSON LeftReason where
  parseJSON = withText "LeftReason" $ \name ->
    case filter ((== cs name) . reasonName) leftReasons of
      [reason] -> return reason
      _ -> fail $ "Unknown reason a coin stays in the portfolio: " <> cs name

-- | Every reason, in the order the answer lists the coins in
leftReasons :: [LeftReason]
leftReasons = [WorthLessThanFee, Locked LockedByTokens, Locked LockedByUser, Locked LockedByTag, Locked LockedByTransaction, Locked LockedByReplacement, NotSpendableYet, Immature, BelowMinConf, NotGiven, OtherType]

-- | The name of a reason in JSON
reasonName :: LeftReason -> String
reasonName = \case
  WorthLessThanFee -> "dust"
  Locked LockedByTokens -> "lockedbytokens"
  Locked LockedByUser -> "lockedbyuser"
  Locked LockedByTag -> "lockedbytag"
  Locked LockedByTransaction -> "lockedbytransaction"
  Locked LockedByReplacement -> "lockedbyreplacement"
  NotSpendableYet -> "notspendableyet"
  Immature -> "immature"
  BelowMinConf -> "belowminconf"
  NotGiven -> "notgiven"
  OtherType -> "othertype"

-- | A reason as the user reads it. The lock of a tag names the tags
-- given, those that hold the coin against the payment
-- ('Haskoin.Wallet.Database.PendingTx.tagLocks'): an address may have
-- several tags, and the payment may have named one of them, so "a tag"
-- alone would read as a refusal of the tag the user just gave. Without
-- them, as for a coin read back from JSON that names none, it says that
-- a tag does.
--
-- The lock of a pending transaction names the transaction given, by the
-- short id pendingtxs shows: the user who wants the coin signs, sends or
-- deletes that transaction, and may have several pending. Without it, as
-- for a coin read back from JSON that names none, it says that a pending
-- transaction does.
leftReasonText :: [Tag] -> Maybe TxHash -> LeftReason -> String
leftReasonText lockingTags holderM = \case
  WorthLessThanFee -> "worth less than its fee"
  Locked LockedByTokens -> "it holds tokens, and hw never spends such a coin"
  Locked LockedByUser -> "you locked it"
  Locked LockedByTag -> case cs . tagText <$> lockingTags of
    [] -> "a tag of its address locks it"
    [tag] -> "the tag " <> tag <> " locks it"
    tags -> "the tags " <> intercalateAnd tags <> " lock it"
  Locked LockedByTransaction -> holder <> " spends it"
  Locked LockedByReplacement -> holder <> " replaces the payment it comes from"
  NotSpendableYet -> "not spendable yet"
  Immature -> "a mined coin needs " <> show coinbaseMaturity <> " confirmations"
  BelowMinConf -> "fewer confirmations than --min-conf asks for"
  NotGiven -> "not chosen with --coin, --spend-from or --spend-from-tag"
  OtherType -> "not of the type --coin-type sends"
  where
    holder = maybe "a pending transaction" (("the pending transaction " <>) . shortHashText) holderM

-- | A coin of the portfolio a transaction leaves in it, and why. The
-- answer of preparetx and preparesendall lists them after the
-- transaction, each as coins shows it, with why it stays. Its JSON is
-- that of the coin, with the reason beside.
data LeftCoin n = LeftCoin
  { -- | The coin as coins shows it now
    leftCoin :: !(JsonCoin n),
    leftCoinReason :: !LeftReason,
    -- | The tags that lock it against the payment, for a coin a tag
    -- locks: those of its address that lock their coins and that the
    -- payment did not name. In JSON, under "lockingtags".
    leftCoinLockingTags :: ![Tag]
  }
  deriving (Eq, Show)

instance (HwNetwork n) => ToJSON (LeftCoin n) where
  toJSON left =
    object (jsonCoinPairs left.leftCoin <> ["reason" .= left.leftCoinReason, "lockingtags" .= left.leftCoinLockingTags])

instance (HwNetwork n) => FromJSON (LeftCoin n) where
  parseJSON value =
    LeftCoin
      <$> parseJSON value
      <*> withObject "LeftCoin" (.: "reason") value
      <*> withObject "LeftCoin" (\o -> o .:? "lockingtags" .!= []) value

-- | Why a coin a transaction leaves stays, as the user reads it. A coin
-- that a pending transaction holds names it, as the coin itself does
-- ('jsonCoinLockedBy').
leftCoinWhy :: LeftCoin n -> String
leftCoinWhy left = leftReasonText left.leftCoinLockingTags (jsonCoinLockedBy left.leftCoin) left.leftCoinReason

-- | What the refusal of a coin names, for the coins of a network that a
-- payment may not spend: the tags that lock each coin against the
-- payment ('Haskoin.Wallet.Database.PendingTx.tagLocks'), and the pending
-- transaction that holds each, by the hash pendingtxs shows
-- ('pendingHolds')
data LockNames = LockNames
  { namedTags :: !(Map OutPoint [Tag]),
    namedHolders :: !(Map OutPoint TxHash)
  }

-- | What the refusals of a payment that names the given tags with
-- --spend-from-tag name, for the coins of a network
lockNames :: (MonadUnliftIO m, HwNetwork n) => [Tag] -> Network n -> ExceptT Failure (DB m) LockNames
lockNames opened net = LockNames <$> tagLocks opened net <*> (Map.map (pendingTxShownHash . snd) <$> pendingHolds net)

-- | Why the coins of the portfolio a transaction leaves stay, each by its
-- outpoint, by reason in the order of 'leftReasons', the largest first:
-- the dust coins left, the coins the builder may not spend, each with why
-- ('unspendableCoins'), and the spendable coins not chosen with coin
-- control. 'leftCoinsOf' then finds them as coins shows them.
leftOutpoints :: [Store.Unspent n] -> [(Store.Unspent n, LeftReason)] -> [Store.Unspent n] -> [(OutPoint, LeftReason)]
leftOutpoints dustLeft unspendable notGiven =
  [ (coin.outpoint, reason)
  | reason <- leftReasons,
    coin <- sortOn (Down . (.value)) [coin | (coin, why) <- everyLeft, why == reason]
  ]
  where
    everyLeft =
      [(coin, WorthLessThanFee) | coin <- dustLeft]
        <> unspendable
        <> [(coin, NotGiven) | coin <- notGiven]

-- | The spendable coins a send-all leaves because --coin-type sends the
-- other type, each by its outpoint, the largest first. They come after
-- the coins 'leftOutpoints' gives.
leftOfOtherType :: [Store.Unspent n] -> [(OutPoint, LeftReason)]
leftOfOtherType others = [(coin.outpoint, OtherType) | coin <- sortOn (Down . (.value)) others]

-- | The coins a transaction leaves in the pool, each as coins shows it
-- now, with why it stays, in the order given. A coin that a tag locks
-- comes with the tags that lock it against the payment, which named the
-- tags given with --spend-from-tag.
leftCoinsOf :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [Tag] -> [(OutPoint, LeftReason)] -> ExceptT Failure (DB m) [LeftCoin n]
leftCoinsOf pool opened left = do
  views <- poolCoinViews pool (fst <$> left)
  closed <- tagLocks opened pool.poolNetwork
  let byOutpoint = Map.fromList [(jsonCoinOutpoint view, view) | view <- views]
      lockingTags outpoint reason = if reason == Locked LockedByTag then Map.findWithDefault [] outpoint closed else []
  return [LeftCoin view reason (lockingTags outpoint reason) | (outpoint, reason) <- left, Just view <- [Map.lookup outpoint byOutpoint]]

-- | The coins of the pool with these outpoints, as coins shows them now,
-- in the order given. The reports of preparesendall and bumpfee show
-- coins so before their questions, and the answers of preparetx and
-- preparesendall the coins a payment leaves. An outpoint the pool does
-- not hold is left out.
poolCoinViews :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [OutPoint] -> ExceptT Failure (DB m) [JsonCoin n]
poolCoinViews pool outpoints = do
  rules <- spendingOf pool
  accIds <- lift $ map fst <$> poolAccounts pool
  rows <- lift $ forM outpoints $ \outpoint ->
    listToMaybe . catMaybes <$> mapM (\accId -> P.get (coinKey accId outpoint)) accIds
  mapM (toJsonCoin rules pool) (catMaybes rows)

{- Coin control -}

-- | The coins that coin control chose among the coins of the pool, by
-- their outpoints and by the addresses that hold them, those named and
-- those of the tags named: those the builder
-- may spend now, and the others, each with why it may not. The addresses count,
-- not their text. An outpoint the pool does not hold is refused, and so
-- is a choice none of whose coins can be spent, with why.
--
-- That refusal names the tags that lock a coin against the payment, and
-- the option that opens them. --coin and --spend-from do not open the
-- lock of a tag, and a user who gave one of two tags that lock an
-- address would read "a tag locks it" as a refusal of the tag given. It
-- names the pending transaction that holds a coin too, which the user
-- deletes to spend the coin another way.
chosenCoins ::
  -- | The outpoints chosen
  [OutPoint] ->
  -- | The addresses chosen
  [Address n] ->
  -- | What the refusal names for each coin, from 'lockNames'
  LockNames ->
  -- | The coins the builder may spend, from 'spendableCoins'
  [Store.Unspent n] ->
  -- | The others, from 'unspendableCoins'
  [(Store.Unspent n, LeftReason)] ->
  Either String ([Store.Unspent n], [(Store.Unspent n, LeftReason)])
chosenCoins outpoints addrs named spendable unspendable = do
  forM_ outpoints $ \outpoint ->
    unless (outpoint `elem` held) $ Left $ "The portfolio has no coin " <> coinText outpoint <> " on the network of the payment"
  when (null chosenSpendable) $
    Left $ case chosenHeld of
      [] -> "The addresses chosen with --spend-from or --spend-from-tag hold no coins"
      _ -> "None of the coins chosen can be spent now: " <> heldCoinsText named chosenHeld
  return (chosenSpendable, chosenHeld)
  where
    held = (.outpoint) <$> (spendable <> (fst <$> unspendable))
    chosen coin = coin.outpoint `elem` outpoints || maybe False (`elem` addrs) coin.address
    chosenSpendable = filter chosen spendable
    chosenHeld = filter (chosen . fst) unspendable

-- | Coins chosen that a payment may not spend now, as a refusal lists
-- them: each by its outpoint, with why, then what opens the locks of the
-- tags among the reasons
heldCoinsText ::
  -- | What the refusal names for each coin, from 'lockNames'
  LockNames ->
  [(Store.Unspent n, LeftReason)] ->
  String
heldCoinsText named chosenHeld = intercalate "; " (heldText <$> chosenHeld) <> opening
  where
    lockingTags (coin, reason) = if reason == Locked LockedByTag then Map.findWithDefault [] coin.outpoint named.namedTags else []
    heldText chosenCoin@(coin, reason) =
      coinText coin.outpoint <> ", " <> leftReasonText (lockingTags chosenCoin) (Map.lookup coin.outpoint named.namedHolders) reason
    -- What opens the locks of the tags named, after the coins
    opening = case cs . tagText <$> nubOrd (concatMap lockingTags chosenHeld) of
      [] -> ""
      [tag] -> ". Only a payment that names the tag spends its coins: --spend-from-tag " <> tag
      tags -> ". Only a payment that names these tags spends their coins: " <> unwords (("--spend-from-tag " <>) <$> tags)

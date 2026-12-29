{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | The pending transactions of a portfolio on a network, a pool, from
-- preparation to the network: stored with their signing data, holding the
-- coins they spend, signed in place, sent and watched until the sync
-- retires them. The commands of hw are thin layers over the functions
-- here.
--
-- A pending transaction belongs to a pool, not to an account: it may
-- spend the coins of the BIP44 and of the BIP84 account of the portfolio
-- together, and its change goes to either. A file names no portfolio, so
-- the pool of a transaction read from one is found from the addresses it
-- spends from and pays ('transactionPool').
--
-- A pending transaction holds the coins it spends, and nothing else may
-- take them. A replacement, which bumpfee prepares, also holds the coins
-- of the transactions it replaces, which go once it is sent
-- ('replacedOutpoints'). The user holds coins too, against every
-- transaction: one coin with lockcoin, and the coins of a tag that locks
-- its coins. Such a coin is refused when a transaction becomes pending,
-- and again when a transaction is signed and when it is sent
-- ('refuseLockedCoins'): a file never becomes pending here, and a lock
-- may come after the transaction.
--
-- The sync retires a pending transaction once the store lists it
-- ('retirePendingTx'). The way back exists too. A node may drop a payment
-- that no block holds yet, and the store then stops listing it. The sync
-- makes such a payment of the pool pending again, marked as sent
-- ('pendingAgain'), so that every rule of a pending transaction that was
-- sent applies to it: it holds its coins, the sync sends it again,
-- deletetx gives it up, and bumpfee replaces it.
--
-- A pending transaction can say which group its change belongs to: when
-- the user asks, its change address gets the tags that every coin it
-- spends has ('changeTakesTags'). The change address a deleted
-- transaction gives back loses its tags ('untagFreedChange').
module Haskoin.Wallet.Database.PendingTx where

import Conduit (MonadUnliftIO)
import Control.Applicative ((<|>))
import Control.Monad
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Reader (MonadTrans (lift))
import qualified Data.ByteString as BS
import qualified Data.Bytewise.Json as Json
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.List (find, nub, sort)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, getCurrentTime)
import Data.Type.Equality ((:~:) (..))
import Database.Esqueleto.Legacy as E
import qualified Database.Persist as P
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Config (Config, configDefaultNetwork, isShown, networksText, onHiddenNetworks, onShownNetworks)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.RawTx
import Haskoin.Wallet.Database.Tag (addressTagsAmong, clearAddressTags, copyTxTags, deleteTxTags, lockingTags, moveTxTags, setAddressTags, sharedAddressTags, tagTx, untagTx)
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Database.TxLabel (setTxLabel, txLabel)
import Haskoin.Wallet.Failure (Failure, failBecause, failWith, failureSaying, orFail, reworded)
import qualified Haskoin.Wallet.Failure as Reason (Reason (..))
import Haskoin.Wallet.Keys (AccountKind, PoolPath (..), poolPathText)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), networkNamed, onNetwork, sameNetwork)
import Haskoin.Wallet.ShortId (ShortId, shortCoinText, shortHashText, startsWith)
import Haskoin.Wallet.Store
import Haskoin.Wallet.Tags (ShownTag (..), Tag, readTag, tagText, tagsText)
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Signing (SpentCoin (..), checkOutputReach, parseOutsideTxSignData, parseTxSignData, spentCoins, verifySignedTx)
import Haskoin.Wallet.Util
import Numeric.Natural (Natural)

{- What a transaction touches -}

-- | What a transaction of the wallet touches, read from its summary
data Touched n = Touched
  { -- | The coins it spends
    coinsSpent :: ![OutPoint],
    -- | Its internal addresses, where its change goes, and their paths
    changeAddresses :: ![Address n],
    changePaths :: ![PoolPath]
  }

-- | What the transaction of a summary touches. Its change addresses are
-- the internal addresses it pays, and no other: change that goes back to
-- a receiving address is not among them.
touchedBy :: TxSummary n -> Touched n
touchedBy summary =
  Touched
    { coinsSpent = concatMap myInputsOutpoints (Map.elems summary.summaryMyInputs),
      changeAddresses = Map.keys change,
      changePaths = myOutputsPath <$> Map.elems change
    }
  where
    change = Map.filter (isIntPath . pathInAccount . myOutputsPath) summary.summaryMyOutputs

{- Pending transactions in the database -}

-- | A pending transaction as the database holds it
data PendingTx n = PendingTx
  { pendingTxKey :: !DBPendingTxId,
    -- | The portfolio and the network it is of
    pendingTxPool :: !(Pool n),
    pendingTxData :: !(TxSignData n),
    -- | Sent to the network by the user
    pendingTxOnline :: !Bool,
    -- | A coin it spends was spent by another transaction, or is gone, as
    -- the store answered at the last sync
    pendingTxConflicted :: !Bool,
    -- | When it was prepared or imported. A new version of it, signed for
    -- instance, keeps the time.
    pendingTxCreated :: !UTCTime,
    -- | The tags its payment named with --spend-from-tag: it may spend the
    -- coins those tags lock ('refuseLockedCoins')
    pendingTxOpened :: ![Tag]
  }

-- | A row read back. A row whose signing data does not decode is an error,
-- never a transaction that is not there.
fromRow :: Entity DBPendingTx -> Either String (On PendingTx)
fromRow entity@(Entity _ row) = do
  AnyNetwork net <- maybeToEither "A pending transaction names a network hw does not know" $ networkNamed (cs (dBPendingTxNetwork row))
  On net <$> fromRowOn net entity

-- | The pending transaction of a row of the network given: the network
-- of the pool the row was asked for, or the one the row names
-- ('fromRow')
fromRowOn :: (HwNetwork n) => Network n -> Entity DBPendingTx -> Either String (PendingTx n)
fromRowOn net (Entity key row) = do
  tsd <- Json.eitherDecodeStrict' (dBPendingTxBlob row)
  opened <- mapM readTag (Text.words (dBPendingTxOpenedTags row))
  return
    PendingTx
      { pendingTxKey = key,
        pendingTxPool = Pool (dBPendingTxPortfolio row) net,
        pendingTxData = tsd,
        pendingTxOnline = dBPendingTxOnline row,
        pendingTxConflicted = dBPendingTxConflicted row,
        pendingTxCreated = dBPendingTxCreated row,
        pendingTxOpened = opened
      }

-- | The signing data as a row stores it
blob :: TxSignData n -> BS.ByteString
blob = Json.encodeStrict . Json.toJSON

-- | The answer to a hash that is not among the pending transactions
noPendingTx :: String
noPendingTx = "The pending transaction does not exist"

-- | The pending transaction with the given nosigHash, if there is one
lookupPendingTx :: (MonadUnliftIO m) => TxHash -> ExceptT Failure (DB m) (Maybe (On PendingTx))
lookupPendingTx pendingHash = do
  rowM <- lift $ P.getEntity $ DBPendingTxKey $ hashBytes pendingHash
  orFail $ mapM fromRow rowM

-- | The pending transaction a command names, if there is one: by its
-- nosigHash, or by its id once it is signed, as hw shows it then. The rows
-- are keyed by the nosigHash. An id is looked for among all the rows, which
-- are few: the sync retires a transaction once the network lists it.
findPendingTx :: (MonadUnliftIO m) => TxHash -> ExceptT Failure (DB m) (Maybe (On PendingTx))
findPendingTx named = do
  byNosig <- lookupPendingTx named
  case byNosig of
    Just held -> return (Just held)
    Nothing -> do
      held <- orFail . mapM fromRow =<< lift (pendingRows Nothing Nothing Nothing)
      return $ find (\(On _ p) -> signedWithId named p) held

-- | The pending transaction a command names, which must exist: by its
-- nosigHash, or by its id once it is signed
requirePendingTx :: (MonadUnliftIO m) => TxHash -> ExceptT Failure (DB m) (On PendingTx)
requirePendingTx named = findPendingTx named >>= liftMaybe (failureSaying noPendingTx)

-- | Whether the pending transaction is signed and has the id. An unsigned
-- transaction has no id yet: the hash of its bytes changes once signed.
signedWithId :: TxHash -> PendingTx n -> Bool
signedWithId tid p = isSigned tx && txHash tx == tid
  where
    tx = txSignDataTx p.pendingTxData

-- | The hashes of the pending transactions that have the short id, of
-- every portfolio: the nosigHash of each, and the txid of a signed one,
-- the two hashes 'findPendingTx' takes. The rows are few, and read whole,
-- as 'findPendingTx' reads them for a txid.
pendingHashesWith :: (MonadUnliftIO m) => ShortId -> ExceptT Failure (DB m) [TxHash]
pendingHashesWith short = do
  held <- orFail . mapM fromRow =<< lift (pendingRows Nothing Nothing Nothing)
  return $ filter (startsWith short) (concatMap (\(On _ p) -> hashesOf p) held)
  where
    hashesOf :: PendingTx n -> [TxHash]
    hashesOf p =
      let tx = txSignDataTx p.pendingTxData
       in nosigHash tx : [txHash tx | isSigned tx]

-- | The hashes of every transaction of the wallet that have the short id:
-- those of the pending transactions ('pendingHashesWith') and the txids
-- of the transactions on the chain, in every portfolio ('walletTxidsWith').
-- These are what label, show and bumpfee can name by a hash. The shell
-- looks a short id up here too, to offer it only when it names one
-- transaction ("Haskoin.Wallet.Cli.Completion").
walletHashesWith :: (MonadUnliftIO m) => ShortId -> ExceptT Failure (DB m) [TxHash]
walletHashesWith short = (<>) <$> pendingHashesWith short <*> lift (walletTxidsWith short)

-- | The rows of the pools, or of every pool, newest first, and those
-- created at the same time by their nosigHashes, so that the order is
-- settled: those after the transaction given, by when it was created and
-- its nosigHash, or the first ones, up to the count, or all of them
pendingRows :: (MonadUnliftIO m) => Maybe [On Pool] -> Maybe (UTCTime, TxHash) -> Maybe Natural -> DB m [Entity DBPendingTx]
pendingRows poolsM afterM countM =
  select . from $ \p -> do
    forM_ poolsM $ \pools ->
      where_ $ foldr (\pool others -> inPool' p pool ||. others) (val False) pools
    forM_ afterM $ \(created, nosigH) ->
      where_ $
        p ^. DBPendingTxCreated <=. val created
          &&. (p ^. DBPendingTxCreated <. val created ||. p ^. DBPendingTxNosigHash <. val (hashBytes nosigH))
    orderBy [desc (p ^. DBPendingTxCreated), desc (p ^. DBPendingTxNosigHash)]
    forM_ countM $ limit . rowLimit
    return p
  where
    inPool' p (On _ pool) =
      p ^. DBPendingTxPortfolio ==. val pool.poolPortfolio
        &&. p ^. DBPendingTxNetwork ==. val (poolNetworkName pool)

-- | The pending transactions of a pool, newest first
pendingTxs :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT Failure (DB m) [PendingTx n]
pendingTxs pool = poolPendingTxs pool Nothing Nothing

-- | The pending transactions of a pool, newest first, after a cursor and
-- up to a count when they are given ('pendingRows')
poolPendingTxs :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Maybe (UTCTime, TxHash) -> Maybe Natural -> ExceptT Failure (DB m) [PendingTx n]
poolPendingTxs pool afterM countM =
  orFail . mapM (fromRowOn pool.poolNetwork) =<< lift (pendingRows (Just [On pool.poolNetwork pool]) afterM countM)

-- | The pending transactions of a pool as summaries, newest first: those
-- after the transaction given, or the first ones, up to the count, or all
-- of them
pendingTxsAfter :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Maybe (UTCTime, TxHash) -> Maybe Natural -> ExceptT Failure (DB m) [TxInfo n]
pendingTxsAfter pool afterM countM = mapM pendingSummary =<< poolPendingTxs pool afterM countM

-- | The pending transactions of the pools, or of every pool, newest
-- first, each as a summary with where it is: those after the transaction
-- given, or the first ones, up to the count, or all of them
pendingAfter :: (MonadUnliftIO m) => Maybe [On Pool] -> Maybe (UTCTime, TxHash) -> Maybe Natural -> ExceptT Failure (DB m) [On (Placed TxInfo)]
pendingAfter poolsM afterM countM = do
  held <- orFail . mapM fromRow =<< lift (pendingRows poolsM afterM countM)
  forM held $ \(On net p) -> do
    place <- poolPlace p.pendingTxPool
    On net . Placed place.placePortfolio <$> pendingSummary p

-- | Where the listing goes on after the pending transaction --after names,
-- by either of its hashes: when it was created, and its nosigHash, which
-- orders the transactions created at the same time. Or why the pools, or
-- any pool, do not hold it.
pendingCursor :: (MonadUnliftIO m) => Maybe [On Pool] -> TxHash -> ExceptT Failure (DB m) (UTCTime, TxHash)
pendingCursor poolsM named = do
  On net p <- requirePendingTx named
  case poolsM of
    Just pools | On net p.pendingTxPool `notElem` pools -> failWith "The pending transaction is not among those listed"
    _ -> return (p.pendingTxCreated, nosigHash (txSignDataTx p.pendingTxData))

-- | The kind and the public key of each account of a pool, as the
-- summaries and the signers take the accounts
poolKeys :: (MonadUnliftIO m) => Pool n -> DB m [(AccountKind, XPubKey)]
poolKeys pool = map (\(_, acc) -> (accountKind acc, accountXPubKey acc)) <$> poolAccounts pool

-- | The transaction of the signing data as the pool sees it: parsed
-- against the keys of its accounts, with its labels as the wallet has
-- them, and the addresses of other portfolios it pays ('fillTxInfo')
txInfoOf :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB m) (TxInfo n)
txInfoOf pool tsd = do
  keys <- lift $ poolKeys pool
  info <- orFail $ parseTxSignData pool.poolNetwork keys tsd
  lift $ fillTxInfo pool info

-- | The summary of a pending transaction: the transaction as its portfolio
-- sees it, with its status as held
pendingSummary :: (MonadUnliftIO m, HwNetwork n) => PendingTx n -> ExceptT Failure (DB m) (TxInfo n)
pendingSummary p = do
  info <- txInfoOf p.pendingTxPool p.pendingTxData
  return info {txInfoStatus = heldStatus p info.txInfoStatus}

-- | The status of a held transaction: what its signing data says, and what
-- only the database knows, whether the user sent it, whether the last sync
-- found it in conflict, and when it was created. The signing data
-- describes a transaction in preparation; one on the chain is not held and
-- is left as it is.
heldStatus :: PendingTx n -> TxStatus -> TxStatus
heldStatus p (Pending status) =
  Pending
    status
      { pendingOnline = p.pendingTxOnline,
        pendingConflicted = p.pendingTxConflicted,
        pendingCreated = Just p.pendingTxCreated
      }
heldStatus _ confirmed = confirmed

-- | A transaction of a pool that was read from a file, with the status
-- the wallet holds it with when it holds it as pending in that pool
-- ('heldStatus'): the time the wallet created it, as pendingtxs shows it,
-- and whether it was sent or is in conflict. One that the wallet does not
-- hold is left as it is, and its view says "from a file" where the time
-- goes.
--
-- Every command that shows the transaction of a file goes through here,
-- so that "from a file" means the same in each: show, signtx and
-- signsweep. broadcast sends a transaction that the wallet holds as the
-- pending transaction it is ('pendingSummary').
asHeldIn :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> TxInfo n -> ExceptT Failure (DB m) (TxInfo n)
asHeldIn pool tsd info = do
  heldM <- lookupPendingTx (nosigHash (txSignDataTx tsd))
  return $ case heldM of
    Just (On net held) | On net held.pendingTxPool == On pool.poolNetwork pool -> info {txInfoStatus = heldStatus held info.txInfoStatus}
    _ -> info

-- | The coins a pending transaction spends. It locks them
-- ('pendingHolds'), whatever their portfolio, exactly as long as it is
-- pending: nothing else records the lock. The transaction of one
-- portfolio can spend the coin of another, a sweep of its addresses for
-- instance, and the coin is then locked in both.
pendingInputs :: PendingTx n -> [OutPoint]
pendingInputs p = (.outpoint) <$> (txSignDataTx p.pendingTxData).inputs

-- | The coins of the wallet on a network that a pending replacement
-- removes once it is sent: those of the transactions the pending
-- transactions replace, whatever their portfolio, while no block holds
-- them.
--
-- A replacement spends the coins of the transaction it replaces, so the
-- network keeps one of the two. Once the replacement is sent, the
-- transaction replaced is gone, with every coin it made: its change, and
-- what it paid another portfolio of the wallet. A payment that spent such
-- a coin would go with it, and its recipient would never be paid. So the
-- replacement holds those coins as it holds the coins it spends, from the
-- moment bumpfee prepares it. deletetx gives them back, and the sync
-- takes them away once the replacement is on the network.
--
-- A coin in a block is left alone. The transaction replaced confirmed
-- after all, so nothing replaces it any more, and the replacement is the
-- one that can no longer be sent ('replacedBy'). Its change must not wait
-- for the user to delete a replacement that came too late.
--
-- Nothing is stored for it: the coins are found from the pending
-- transactions each time, as those they spend are. The coins of a
-- transaction are read from the key of the coins, which starts with the
-- id of the transaction.
replacedOutpoints :: (MonadUnliftIO m, HwNetwork n) => Network n -> ExceptT Failure (DB m) (Set OutPoint)
replacedOutpoints net = replacedCoins net =<< pendingOn net

-- | The coins of the wallet on a network that the given pending
-- transactions remove once they are sent ('replacedOutpoints')
replacedCoins :: (MonadUnliftIO m) => Network n -> [PendingTx n] -> ExceptT Failure (DB m) (Set OutPoint)
replacedCoins net held =
  case nubOrd (concatMap (.pendingTxData.txSignDataReplaces) held) of
    [] -> return Set.empty
    replaced -> do
      accounts <- lift $ accountsOnNetwork net
      rows <- lift $ concat <$> mapM (coinsOf accounts) replaced
      coins <- forM rows $ \(P.Entity _ row) -> orFail $ do
        outpoint <- bytesToOutpoint (dBCoinOutpoint row)
        block <- decodeSerial (dBCoinBlockRef row)
        return (outpoint, block)
      return $ Set.fromList [outpoint | (outpoint, block) <- coins, not (Store.confirmed block)]
  where
    -- The key of a coin is the id of its transaction, then the index of
    -- its output: the coins of a transaction are those from its first
    -- possible output to its last
    coinsOf accounts tid =
      P.selectList
        [ DBCoinAccount P.<-. accounts,
          DBCoinOutpoint P.>=. outpointBytes (OutPoint tid minBound),
          DBCoinOutpoint P.<=. outpointBytes (OutPoint tid maxBound)
        ]
        []

-- | The pending transactions of the wallet on a network that the network
-- has, as far as the wallet knows, each with the coins of the wallet it
-- holds: those it spends, and those of the payments it replaces. Such a
-- transaction was sent, and no sync found it in conflict.
--
-- These coins are gone, and the wallet lists them until the next sync,
-- which takes them away and brings what the transaction pays the wallet,
-- its change for instance. A payment refused for lack of coins says so
-- (@tellingHeldBack@ of "Haskoin.Wallet.Commands"): the coins of the
-- other pending transactions wait for the user, who signs, sends or
-- deletes those, and no sync frees them.
sentHolds :: (MonadUnliftIO m, HwNetwork n) => Network n -> ExceptT Failure (DB m) [(PendingTx n, Set OutPoint)]
sentHolds net = do
  sent <- filter (\p -> p.pendingTxOnline && not p.pendingTxConflicted) <$> pendingOn net
  forM sent $ \p -> do
    replaced <- replacedCoins net [p]
    return (p, Set.fromList (pendingInputs p) <> replaced)

-- | The coins the pending transactions of the wallet hold on a network,
-- each with the transaction that holds it and how: the one holder that
-- an answer about the coin names, among those of 'pendingHolders'. Of a
-- payment and the replacement that spends its coins, it is the
-- replacement, the later of the two.
--
-- The answers about a coin read the holder here, to name it: "locked by
-- a pending transaction" alone left the user to read every pending
-- transaction for the one to sign, send or delete. The pending
-- transactions are read once for all the coins of a listing.
pendingHolds :: (MonadUnliftIO m, HwNetwork n) => Network n -> ExceptT Failure (DB m) (Map.Map OutPoint (CoinHold, PendingTx n))
pendingHolds net = Map.map named <$> pendingHolders net
  where
    named holders = case NonEmpty.head holders of
      (SpendsCoin, _) -> NonEmpty.last holders
      first -> first

-- | The coins the pending transactions of the wallet hold on a network,
-- each with every transaction that holds it and how, in the order the
-- transactions became pending: those that spend the coin
-- ('pendingInputs') or, when none does, those that replace its payment
-- ('replacedOutpoints'). A coin that one transaction spends and that
-- another would remove is held by the one that spends it, as the lock of
-- a coin says first that a transaction spends it.
--
-- Several transactions spend one coin when one replaces the other: a
-- payment that was sent, and the replacement that bumpfee left pending.
--
-- The network keeps the chains apart: a transaction from before the
-- Bitcoin Cash fork has the same id on both, and spending its coin on one
-- chain leaves it free on the other.
pendingHolders :: (MonadUnliftIO m, HwNetwork n) => Network n -> ExceptT Failure (DB m) (Map.Map OutPoint (NonEmpty (CoinHold, PendingTx n)))
pendingHolders net = do
  held <- pendingOn net
  replaced <- forM held $ \p -> Map.fromSet (const (pure (ReplacesItsPayment, p))) <$> replacedCoins net [p]
  let spent = Map.fromListWith (flip (<>)) [(outpoint, pure (SpendsCoin, p)) | p <- held, outpoint <- pendingInputs p]
  return $ spent <> Map.unionsWith (<>) replaced

-- | The pending replacement that holds a coin on a network, if there is
-- one: the one that replaces the transaction the coin comes from
-- ('replacedOutpoints')
pendingReplacer :: (MonadUnliftIO m, HwNetwork n) => Network n -> OutPoint -> ExceptT Failure (DB m) (Maybe (PendingTx n))
pendingReplacer net outpoint =
  find ((outpoint.hash `elem`) . (.pendingTxData.txSignDataReplaces)) <$> pendingOn net

-- | The pending transactions of the wallet on a network, of every
-- portfolio
pendingOn :: (MonadUnliftIO m, HwNetwork n) => Network n -> ExceptT Failure (DB m) [PendingTx n]
pendingOn net = orFail . mapM (fromRowOn net) =<< lift (P.selectList [DBPendingTxNetwork P.==. cs net.name] [])

-- | The pending transaction that spends a coin on a network, if there is
-- one: the one that locks it
pendingSpender :: (MonadUnliftIO m, HwNetwork n) => Network n -> OutPoint -> ExceptT Failure (DB m) (Maybe (PendingTx n))
pendingSpender net outpoint =
  find (any ((== outpoint) . (.outpoint)) . (.inputs) . txSignDataTx . (.pendingTxData)) <$> pendingOn net

-- | A pending transaction as a message names it: by the short id of the
-- hash pendingtxs shows for it, which the commands take
pendingShortId :: PendingTx n -> String
pendingShortId = shortHashText . pendingTxShownHash

-- | The hash pendingtxs shows for a pending transaction, and the commands
-- take: its nosigHash until it is signed, then its id ('shownHash')
pendingTxShownHash :: PendingTx n -> TxHash
pendingTxShownHash p = shownHash (txSignDataTx p.pendingTxData)

-- | The coins of the wallet on a network that the user locked with
-- lockcoin: no pending transaction may spend them, as the builder may not.
-- The coin table is read here, as in 'coinExists', for the import to
-- refuse them.
userLockedOutpoints :: (MonadUnliftIO m) => Network n -> ExceptT Failure (DB m) (Set OutPoint)
userLockedOutpoints net = do
  accounts <- lift $ accountsOnNetwork net
  rows <- lift $ P.selectList [DBCoinAccount P.<-. accounts, DBCoinLockedByUser P.==. True] []
  Set.fromList <$> mapM (orFail . bytesToOutpoint . dBCoinOutpoint . P.entityVal) rows

-- | The coins of the wallet on a network that a tag locks: those at an
-- address that has a tag that locks its coins, other than the tags
-- given, which a payment opens by naming them with --spend-from-tag.
-- An address with two such tags is opened by a payment that names both:
-- each lock has its own key.
--
-- Nothing is stored for it: the coins are found from the tags of the
-- addresses each time, so a coin that arrived since the tag was made to
-- lock is locked too. The rows of each tag are read from their index,
-- and the coins of each address from the index of the coins by account
-- and address. With no locking tag, which is the usual case, nothing is
-- read but the tags.
tagLockedOutpoints :: (MonadUnliftIO m) => [Tag] -> Network n -> ExceptT Failure (DB m) (Set OutPoint)
tagLockedOutpoints opened net = Map.keysSet <$> tagLocks opened net

-- | The coins 'tagLockedOutpoints' gives, each with the tags that lock
-- it, in the order of the alphabet: what a refusal names
tagLocks :: (MonadUnliftIO m) => [Tag] -> Network n -> ExceptT Failure (DB m) (Map.Map OutPoint [Tag])
tagLocks opened net = do
  closed <- lift $ filter (`notElem` opened) <$> lockingTags
  if null closed
    then return Map.empty
    else do
      accounts <- lift $ accountsOnNetwork net
      rows <- lift . select . from $ \(t `InnerJoin` c) -> do
        on $ c ^. DBCoinAccount ==. t ^. DBAddressTagAccount &&. c ^. DBCoinAddress ==. t ^. DBAddressTagAddress
        where_ $ t ^. DBAddressTagTag `in_` valList (tagText <$> closed) &&. t ^. DBAddressTagAccount `in_` valList accounts
        return (c ^. DBCoinOutpoint, t ^. DBAddressTagTag)
      locks <- forM rows $ \(Value key, Value word) ->
        orFail $ (,) <$> bytesToOutpoint key <*> ((: []) <$> readTag word)
      return (nubOrd . sort <$> Map.fromListWith (<>) locks)

{- The locks of the user -}

-- | A lock the user put on a coin: on that coin, with lockcoin, or on
-- every coin of a tag, with the tags of the address of the coin that lock
-- their coins
data UserLock = LockOfCoin | LockOfTags ![Tag]
  deriving (Eq, Show)

-- | The locks the user put on the coins of the wallet on a network: the
-- coins lockcoin locked, and the coins a tag locks, each with those tags
data UserLocks = UserLocks
  { locksOfCoins :: !(Set OutPoint),
    locksOfTags :: !(Map.Map OutPoint [Tag])
  }

-- | The locks the user put on the coins of the wallet on a network, read
-- once for every transaction to check against them
userLocks :: (MonadUnliftIO m) => Network n -> ExceptT Failure (DB m) UserLocks
userLocks net = UserLocks <$> userLockedOutpoints net <*> tagLocks [] net

-- | The first coin a transaction spends that a lock of the user holds
-- against it, with that lock, given the tags the payment named with
-- --spend-from-tag. lockcoin holds a coin against every transaction. A
-- tag holds it against a transaction that did not name it, and an
-- address with two tags that lock needs both named.
lockedCoinOf :: UserLocks -> [Tag] -> Tx n -> Maybe (OutPoint, UserLock)
lockedCoinOf locks opened tx = listToMaybe (mapMaybe (held . (.outpoint)) tx.inputs)
  where
    held outpoint
      | outpoint `Set.member` locks.locksOfCoins = Just (outpoint, LockOfCoin)
      | closed@(_ : _) <- filter (`notElem` opened) (Map.findWithDefault [] outpoint locks.locksOfTags) = Just (outpoint, LockOfTags closed)
      | otherwise = Nothing

-- | Why a transaction that spends a locked coin is refused: the coin, by
-- its short id, as coins lists it, the lock, and what frees the coin.
-- The lock of lockcoin is named as coins names it, "locked by you".
lockedCoinRefusal :: (OutPoint, UserLock) -> String
lockedCoinRefusal (outpoint, lock) =
  "The transaction spends the coin " <> coin <> ", which " <> case lock of
    LockOfCoin -> "is locked by you: unlockcoin " <> coin <> " unlocks it"
    LockOfTags [tag] ->
      let word = cs (tagText tag)
       in ("the tag " <> word <> " locks. A payment made with --spend-from-tag " <> word)
            <> (" spends it, and hw tag " <> word <> " --unlock-coins unlocks it")
    LockOfTags tags ->
      ("the tags " <> intercalateAnd (cs . tagText <$> tags) <> " lock. A payment that names each of them with")
        <> " --spend-from-tag spends it, and hw tag TAG --unlock-coins unlocks the coins of a tag"
  where
    coin = shortCoinText outpoint

-- | Refuse to sign or to send a transaction that spends a coin of the
-- wallet the user locked, on the network given: signtx and broadcast ask
-- here, for a pending transaction and for a file alike.
--
-- 'insertPendingTx' refuses such a coin when a transaction becomes
-- pending, and that is not enough. A file signed with signtx --input and
-- sent with broadcast --input never becomes pending on this computer. A
-- lock may also come after the transaction: a tag is made to lock its
-- coins, an address takes a tag that locks, or importwallet locks a coin.
-- So the question is asked again where the harm would be done, whatever
-- way the lock came.
--
-- A pending transaction may spend the coins of the tags its payment
-- named, which the wallet kept with it. A file the wallet does not hold
-- names no tag, as importtx reads it. A computer that holds no coin, an
-- offline signer, has no lock to ask about, and signs.
refuseLockedCoins :: (MonadUnliftIO m) => Network n -> Tx n -> ExceptT Failure (DB m) ()
refuseLockedCoins net tx = do
  heldM <- lookupPendingTx (nosigHash tx)
  locks <- userLocks net
  forM_ (lockedCoinOf locks (maybe [] (\(On _ held) -> held.pendingTxOpened) heldM) tx) (failWith . lockedCoinRefusal)

-- | The pending transactions of the wallet that 'refuseLockedCoins'
-- refuses now, each with the first locked coin it spends. A command that
-- locks coins compares them before and after, to tell the user which
-- transactions it stopped.
stoppedPendingTxs :: (MonadUnliftIO m) => ExceptT Failure (DB m) [(On PendingTx, OutPoint)]
stoppedPendingTxs = do
  held <- orFail . mapM fromRow =<< lift (pendingRows Nothing Nothing Nothing)
  fmap concat . forM (nubOrdOn (.name) [AnyNetwork net | On net _ <- held]) $ \(AnyNetwork net) -> do
    locks <- userLocks net
    return
      [ (stopped, outpoint)
      | stopped@(On heldNet p) <- held,
        AnyNetwork heldNet == AnyNetwork net,
        Just (outpoint, _) <- [lockedCoinOf locks p.pendingTxOpened (txSignDataTx p.pendingTxData)]
      ]

-- | The change addresses the pending transactions of a pool pay, as
-- paths: held as long as a transaction is pending, like the coins it
-- spends
reservedChangePaths :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT Failure (DB m) [PoolPath]
reservedChangePaths pool = do
  held <- pendingTxs pool
  return $ nub [path | p <- held, path <- p.pendingTxData.txSignDataOutputPaths, isIntPath (pathInAccount path)]

-- | The change address for a new transaction of the pool, in its account
-- of the kind given: the lowest internal address of that account that no
-- transaction has used and no pending transaction pays, or the next one
-- of the chain. A pool has a change chain for each of its accounts, and
-- the builder says which type the change takes.
changeAddress :: (MonadUnliftIO m, HwNetwork n) => Config -> Pool n -> AccountKind -> ExceptT Failure (DB m) DBAddress
changeAddress cfg pool kind = do
  (accId, _) <- poolAccountOf pool kind
  reserved <- reservedChangePaths pool
  nextChangeAddress cfg accId [pathInAccount path | path <- reserved, pathKind path == kind]

-- | Whether the wallet holds the coin on the network: a transaction from
-- before the Bitcoin Cash fork has the same id on both chains. The coin
-- table is read here rather than through "Haskoin.Wallet.Database.Coin", which needs
-- this module for the locks.
coinExists :: (MonadUnliftIO m) => Network n -> OutPoint -> DB m Bool
coinExists net outpoint = do
  accounts <- accountsOnNetwork net
  (> 0) <$> P.count [DBCoinOutpoint P.==. outpointBytes outpoint, DBCoinAccount P.<-. accounts]

{- Conflicts -}

-- | The inputs of a transaction that the network no longer lets it spend,
-- from what the store reports of the transactions they come from: an
-- output another transaction spends, an output of a transaction the store
-- has dropped, or an output its transaction does not have. A transaction
-- the store has not seen proves nothing: it may not have reached the store
-- yet, or the store may be a new one. The coins of every account count,
-- and those outside the wallet, a sweep's for instance, alike. A coin spent
-- by one of the given transactions, those a replacement replaces while
-- they are not in a block, is no conflict either.
conflictedInputs :: [Store.Transaction n] -> Set TxHash -> Tx n -> [OutPoint]
conflictedInputs parents replaced tx = filter inConflict ((.outpoint) <$> tx.inputs)
  where
    known = Map.fromList [(parent.txid, parent) | parent <- parents]
    inConflict :: OutPoint -> Bool
    inConflict outpoint =
      case Map.lookup outpoint.hash known of
        Nothing -> False
        Just parent
          | parent.deleted -> True
          | otherwise ->
              case listToMaybe (drop (fromIntegral outpoint.index) parent.outputs) of
                -- Spent by this very transaction, which the network has, or
                -- by one it replaces, is fine
                Just output -> maybe False (\spender -> spender.txid /= txHash tx && spender.txid `Set.notMember` replaced) output.spender
                Nothing -> True

-- | The transactions other than this one that spend its inputs, as the
-- store reports the transactions they come from. One of them may be this
-- very transaction under another id, its signatures changed: a miner can
-- re-encode them, and another signer makes others. The sync tells by the
-- nosigHash.
rivalSpenders :: [Store.Transaction n] -> Tx n -> [TxHash]
rivalSpenders parents tx = nubOrd (mapMaybe rival ((.outpoint) <$> tx.inputs))
  where
    live = Map.fromList [(parent.txid, parent) | parent <- parents, not parent.deleted]
    rival :: OutPoint -> Maybe TxHash
    rival outpoint = do
      parent <- Map.lookup outpoint.hash live
      output <- listToMaybe (drop (fromIntegral outpoint.index) parent.outputs)
      spender <- output.spender
      guard (spender.txid /= txHash tx)
      return spender.txid

-- | Record whether a pending transaction is in conflict, as the sync found it
setPendingTxConflicted :: (MonadUnliftIO m) => PendingTx n -> Bool -> DB m ()
setPendingTxConflicted p conflicted = P.update p.pendingTxKey [DBPendingTxConflicted P.=. conflicted]

{- Importing -}

-- | What importing a transaction did to the pending transactions of its
-- pool
data Imported
  = -- | The pool did not hold it: it is pending now
    NewlyPending
  | -- | The pool held an earlier version, which this one replaced
    NewVersion
  | -- | The pool holds this version, or a later one: nothing changed
    HeldAlready
  deriving (Eq, Show)

-- | Store a transaction of the pool as pending, which locks the coins it
-- spends and holds its change address: 'importedTx', without what it did.
importPendingTx :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB m) TxHash
importPendingTx pool tsd = fst <$> importedTx pool tsd

-- | Store a transaction of the pool as pending, and say what that did. A
-- signed transaction must carry valid signatures: they are checked here,
-- so that sending has nothing left to check. Importing a transaction the
-- pool already holds replaces it with the newer version, signed where it
-- was unsigned, as 'heldVersion' merges it; the transaction itself, its
-- inputs and outputs, cannot change, since the hash identifying it leaves
-- the signatures out.
--
-- A version the pool holds already changes nothing, and is no error
-- ('replaceVersion'): a user who imports a file a second time to be sure
-- did nothing wrong, and the signed file signsweep wrote of a pending
-- sweep is the version the wallet holds. Before, both were refused with
-- \"The transaction already exists\", which read as if the network had the
-- transaction.
importedTx :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB m) (TxHash, Imported)
importedTx pool tsd = do
  heldM <- heldInPool pool pendingHash
  let imported = maybe tsd (`heldVersion` tsd) heldM
  info <- checkedForPool pool imported
  did <- case heldM of
    Just held -> replaceVersion held imported
    Nothing -> NewlyPending <$ (insertPendingTx pool Nothing [] imported info.txInfoSummary =<< replacedBy pool imported)
  return (pendingHash, did)
  where
    pendingHash = nosigHash (txSignDataTx tsd)

-- | Store as pending a transaction of the pool that a command just built,
-- with the address --change-back named for its change, if any. That
-- address may be used already, or be the change of another pending
-- transaction: the user chose it, and the specification takes any address
-- of the portfolio on the network of the payment. A change address the
-- builder took by itself must still be free ('insertPendingTx'). The tags
-- are those the payment named with --spend-from-tag: it may spend the
-- coins they lock.
--
-- A transaction the wallet holds already is refused ('builtAlready'). A
-- payment cannot be built twice, since the first one holds its coins. A
-- sweep can: its coins are outside the wallet, and the same command gives
-- the same sweep.
importPreparedTx :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Maybe (Address n) -> [Tag] -> TxSignData n -> ExceptT Failure (DB m) TxHash
importPreparedTx pool changeBackM opened tsd = do
  heldM <- heldInPool pool pendingHash
  info <- checkedForPool pool tsd
  forM_ heldM $ failWith . builtAlready info.txInfoSummary
  insertPendingTx pool changeBackM opened tsd info.txInfoSummary =<< replacedBy pool tsd
  return pendingHash
  where
    pendingHash = nosigHash (txSignDataTx tsd)

-- | The pending transaction with the nosigHash, which the pool must hold:
-- on the network of the pool, for a command that just stored it there
requireInPool :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxHash -> ExceptT Failure (DB m) (PendingTx n)
requireInPool pool pendingHash = heldInPool pool pendingHash >>= liftMaybe (failureSaying noPendingTx)

-- | The pending transaction with the nosigHash, which the pool must hold
-- when the wallet holds it: one of another pool is refused, with where it
-- is
heldInPool :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxHash -> ExceptT Failure (DB m) (Maybe (PendingTx n))
heldInPool pool pendingHash = do
  heldM <- lookupPendingTx pendingHash
  case heldM of
    Nothing -> return Nothing
    Just (On net held)
      | Just Refl <- sameNetwork net pool.poolNetwork, held.pendingTxPool == pool -> return (Just held)
      | otherwise -> do
          place <- poolPlace held.pendingTxPool
          failWith ("The transaction is pending in " <> placeText place)

-- | The transaction as the pool sees it, once it may become pending
-- there: no output path of its is beyond the furthest index hw pays
-- ('checkOutputReach'), and its signatures are valid when it is signed
checkedForPool :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB m) (TxInfo n)
checkedForPool pool tsd = do
  let net = pool.poolNetwork
  accounts <- lift $ poolAccounts pool
  info <- orFail $ parseTxSignData net [(accountKind acc, accountXPubKey acc) | (_, acc) <- accounts] tsd
  orFail $ checkOutputReach tsd
  when (isSigned (txSignDataTx tsd)) $ orFail $ verifySignedTx net tsd
  return info

-- | Why a transaction a command just built is refused when the wallet
-- holds it already: the pending transaction, by the short id pendingtxs
-- shows, and the two ways on, its next step and deletetx. The next step
-- is read from the transaction held. The private keys of its coins sign
-- one that spends no coin of the portfolio, a sweep, and the mnemonic
-- signs any other.
--
-- The user who prepares a sweep again, for another fee rate, is told how
-- to delete the first one. Before, the answer was \"The transaction
-- already exists\", which named no transaction and no command.
builtAlready :: TxSummary n -> PendingTx n -> String
builtAlready summary held
  | held.pendingTxOnline = holds <> ", which was sent"
  | otherwise = holds <> ". hw " <> nextCommand <> " it, and hw deletetx " <> short <> " deletes it"
  where
    short = pendingShortId held
    holds = "The wallet holds this transaction already, as the pending transaction " <> short
    nextCommand
      | isSigned (txSignDataTx held.pendingTxData) = "broadcast " <> short <> " sends"
      | paysFrom summary = "signtx " <> short <> " signs"
      | otherwise = "signsweep " <> short <> " signs"

-- | A place as a sentence names it: "portfolio0 of wallet0 on btc"
placeText :: Place -> String
placeText place = portfolioRefText (placePortfolio place) <> " on " <> (placeNetwork place).name

-- | The version a file brings of a transaction the portfolio holds: the
-- transaction as the file has it, signed where the one held was not, and
-- the seed the file names, when it does. All else is as held: the paths of
-- the portfolio's addresses, the fee rate, the transactions replaced, and
-- the label, unless the one held is empty. A file signed and finalized by
-- other software names no key of its signed inputs, and a file another
-- wallet prepared carries none of hw's fields: the wallet knows them. The
-- label held stays, as the user may have changed it since the file was
-- written.
heldVersion :: PendingTx n -> TxSignData n -> TxSignData n
heldVersion held tsd =
  held.pendingTxData
    { txSignDataTx = tsd.txSignDataTx,
      txSignDataFingerprint = tsd.txSignDataFingerprint <|> held.pendingTxData.txSignDataFingerprint,
      txSignDataLabel = if Text.null heldLabel then tsd.txSignDataLabel else heldLabel
    }
  where
    heldLabel = held.pendingTxData.txSignDataLabel

-- | Replace the version a portfolio holds of a transaction with the one
-- imported, as 'heldVersion' merges it: the signed version of an unsigned
-- transaction, or another valid signature of a signed one.
--
-- Nothing changes when the portfolio holds that version already, or
-- holds the transaction signed and is given it unsigned: the wallet has
-- all that the file brings. A transaction that was sent keeps the
-- signatures the network has, so another signature of it is refused.
replaceVersion :: (MonadUnliftIO m) => PendingTx n -> TxSignData n -> ExceptT Failure (DB m) Imported
replaceVersion held tsd
  | heldTx == tx || (isSigned heldTx && not (isSigned tx)) = return HeldAlready
  | held.pendingTxOnline =
      failWith $
        ("The wallet sent this transaction already, as " <> pendingShortId held)
          <> ", and the network has its signatures: another signed version cannot take its place"
  | otherwise = NewVersion <$ lift (P.update held.pendingTxKey [DBPendingTxBlob P.=. blob tsd])
  where
    heldTx = txSignDataTx held.pendingTxData
    tx = txSignDataTx tsd

-- | Store a transaction the pool does not hold yet. A replacement takes
-- over what the transactions it replaces hold: the coins they spend, gone
-- from the coins of the pool once they are on the network, and locked by
-- them while they are pending; and the addresses of the wallet they pay,
-- its change address among them.
--
-- It may not spend a coin another pending transaction holds: one that
-- transaction spends, or one of a transaction it replaces
-- ('replacedOutpoints').
--
-- The addresses of the pool that it pays are generated when the wallet
-- does not have them ('generatePaidAddresses').
--
-- Its change addresses must be free: neither used, nor the change of
-- another pending transaction. The address given, the one --change-back
-- named, is the exception: the user chose it ('importPreparedTx').
--
-- It may not spend a coin the user locked, nor one that a tag locks,
-- but for the tags given, those the payment named ('lockedCoinOf'). They
-- are kept with the transaction, for signtx and broadcast to ask again
-- ('refuseLockedCoins'). A replacement keeps the coins of the
-- transaction it replaces, which had them by the same rule.
insertPendingTx :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Maybe (Address n) -> [Tag] -> TxSignData n -> TxSummary n -> Replaced n -> ExceptT Failure (DB m) ()
insertPendingTx pool changeBackM opened tsd summary replaced = do
  let net = pool.poolNetwork
  -- A pending transaction is retired when the sync sees it under one of
  -- the wallet's addresses; one touching none would wait forever
  unless (involvesWallet summary) $
    failWith "The transaction does not involve this wallet"
  let touched = touchedBy summary
      tx = txSignDataTx tsd
  -- The coins of the pool it spends must exist
  forM_ touched.coinsSpent $ \outpoint ->
    unless (outpoint `Set.member` replaced.replacedSpent) $ do
      inWallet <- lift $ coinExists net outpoint
      unless inWallet $ failWith =<< missingCoinRefusal pool tx outpoint
  -- No other pending transaction, of any portfolio, may spend one of its
  -- inputs; storing it is what locks them
  let heldByReplaced = Set.fromList [input.outpoint | p <- replaced.replacedRows, input <- (txSignDataTx p.pendingTxData).inputs]
      pathsOfReplaced = [path | p <- replaced.replacedRows, path <- p.pendingTxData.txSignDataOutputPaths]
      spent = filter (`Set.notMember` heldByReplaced) ((.outpoint) <$> tx.inputs)
  forM_ spent $ \outpoint ->
    mapM_ (failWith <=< heldCoinRefusal pool SpendsCoin outpoint) =<< pendingSpender net outpoint
  -- Nor a coin that another pending transaction removes once it is sent,
  -- by replacing the transaction the coin comes from
  goingAway <- replacedOutpoints net
  forM_ [input.outpoint | input <- tx.inputs, input.outpoint `Set.member` goingAway] $ \outpoint ->
    mapM_ (failWith <=< heldCoinRefusal pool ReplacesItsPayment outpoint) =<< pendingReplacer net outpoint
  -- Nor a coin the user locked, or one a tag locks, unless the payment
  -- named the tag. A sweep and a transaction made elsewhere name none.
  locks <- userLocks net
  forM_ (lockedCoinOf locks {locksOfTags = Map.withoutKeys locks.locksOfTags heldByReplaced} opened tx) $
    failWith . lockedCoinRefusal
  -- A replacement keeps open what the transactions it replaces opened,
  -- and the tags that lock the coins it takes over from those that were
  -- sent. No lock stops a transaction that was sent, so its fee can still
  -- be raised. One that was not sent is stopped, and so is what replaces
  -- it.
  let sentByReplaced = Set.fromList [input.outpoint | p <- replaced.replacedRows, p.pendingTxOnline, input <- (txSignDataTx p.pendingTxData).inputs]
      takenOver = Map.restrictKeys locks.locksOfTags (sentByReplaced `Set.intersection` Set.fromList ((.outpoint) <$> tx.inputs))
      keptOpen = nubOrd (opened <> concatMap (.pendingTxOpened) replaced.replacedRows <> concat (Map.elems takenOver))
  -- The addresses it pays are generated when the wallet lacks them, as
  -- for a payment prepared on another computer of the wallet. Its change
  -- addresses must be neither used nor paid by another pending
  -- transaction, but the one --change-back named. The addresses it
  -- spends from need no look: they are those of coins of the wallet.
  generatePaidAddresses pool summary
  let takenChange = [(addr, path) | (addr, path) <- zip touched.changeAddresses touched.changePaths, Just addr /= changeBackM]
  accounts <- lift $ map fst <$> poolAccounts pool
  used <- lift $ usedAddresses accounts (addrToText <$> filter (`notElem` replaced.replacedPaid) (fst <$> takenChange))
  reserved <- filter (`notElem` pathsOfReplaced) <$> reservedChangePaths pool
  unless (null used && all ((`notElem` reserved) . snd) takenChange) $
    failWith "Some of the internal output addresses are not free"
  time <- liftIO getCurrentTime
  lift $ P.insert_ $ DBPendingTx pool.poolPortfolio (poolNetworkName pool) (hashBytes (nosigHash tx)) (blob tsd) False False time (tagsText keptOpen)

-- | Why a transaction cannot become pending in the pool, for a coin it
-- spends that another pending transaction holds: the coin, that
-- transaction, by the short id pendingtxs shows, and the command that
-- frees the coin. A holder of another portfolio is named with its place,
-- since pendingtxs of the active portfolio does not list it. deletetx
-- takes it from any portfolio.
--
-- A coin of the wallet is named by its short id, as coins lists it. A
-- coin from outside the wallet, which a sweep spends, is named in full:
-- its short id would name nothing here.
--
-- Before, the answer was \"A coin referenced by the transaction is
-- locked\". It named no coin and no transaction, and \"locked\" sent the
-- user to unlockcoin, which frees the lock of lockcoin alone.
heldCoinRefusal :: (MonadUnliftIO m, HwNetwork n) => Pool n -> CoinHold -> OutPoint -> PendingTx n -> ExceptT Failure (DB m) String
heldCoinRefusal pool hold outpoint holder = do
  inWallet <- lift $ coinExists pool.poolNetwork outpoint
  place <- poolPlace holder.pendingTxPool
  let short = pendingShortId holder
      coin = if inWallet then shortCoinText outpoint else cs (txHashToHex outpoint.hash) <> ":" <> show outpoint.index
      named = "the pending transaction " <> short <> (if holder.pendingTxPool == pool then "" else " of " <> placeText place)
      frees = "hw deletetx " <> short <> " deletes that transaction and frees the coin"
  return $ case hold of
    SpendsCoin -> "The transaction spends the coin " <> coin <> ", which " <> named <> " spends already. " <> frees
    ReplacesItsPayment ->
      ("The transaction spends the coin " <> coin <> ", and " <> named <> " replaces the payment this coin comes from: ")
        <> ("the coin goes once the replacement is sent. " <> frees)

-- | The refusal of a transaction the history of the pool holds: the
-- network has it already, so there is nothing to import
inHistoryRefusal :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxHash -> ExceptT Failure (DB m) String
inHistoryRefusal pool txid = do
  place <- poolPlace pool
  return $
    ("The network has this transaction already: it is in the history of " <> placeText place)
      <> (", and there is nothing to import. hw show " <> shortHashText txid <> " shows it")

-- | Why a transaction cannot become pending in the pool, for a coin of the
-- pool it spends that the pool does not hold, with what to do next. The
-- history of the pool tells four cases apart.
--
-- * The history has the transaction itself. The network has it already,
--   as when the file of a payment is imported after the payment was sent
--   and a sync has seen it. There is nothing to import.
--
-- * The history has the transaction the coin comes from, and a
--   transaction that spent the coin since ('liveSpenders'). The refusal
--   names that one. It may be this very payment, signed and sent since
--   the file was written: an unsigned file of a legacy payment has
--   another id than the payment the network has.
--
-- * The history has the transaction the coin comes from, and the network
--   dropped it, as when its sender replaced it. The coin never came to be.
--
-- * The history knows nothing of the coin. The wallet has not seen it
--   yet, and a sync brings it. On a computer that stays offline no sync
--   does, so the refusal names the command that needs no coin there.
--
-- Before, one sentence answered all four, \"A coin referenced by the
-- transaction does not exist\", which was wrong for a coin that exists and
-- is spent, and gave no next step. A coin the history knows is named by
-- its short id, which show takes. A coin it does not know is named in
-- full, since a short id would name nothing here.
missingCoinRefusal :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Tx n -> OutPoint -> ExceptT Failure (DB m) String
missingCoinRefusal pool tx outpoint = do
  sentM <- lift $ P.get (txInfoKey pool (txHash tx))
  case sentM of
    Just sent | not (dBTxInfoDead sent) -> inHistoryRefusal pool (txHash tx)
    _ -> maybe notHeld fateRefusal <$> coinFate pool outpoint
  where
    spends coin = "The transaction spends the coin " <> coin
    fateRefusal (SpentBy spender) =
      (spends (shortCoinText outpoint) <> ", which the transaction " <> shortHashText spender <> " spent already. ")
        <> ("hw show " <> shortHashText spender <> " shows it")
    fateRefusal MakerDropped =
      (spends (shortCoinText outpoint) <> ", but the network dropped the transaction that made this coin, so the coin does not exist. ")
        <> ("hw show " <> shortHashText outpoint.hash <> " shows that transaction")
    notHeld =
      (spends (cs (txHashToHex outpoint.hash) <> ":" <> show outpoint.index) <> ", which the wallet does not have. ")
        <> "hw sync finds the coins received since the last sync: run it, then import the file again. "
        <> "A computer that stays offline holds no coins, and importtx cannot work there: sign the file with hw signtx --input instead"

-- | Generate the addresses of the pool that a transaction pays and that
-- the wallet does not have yet, each with its chain up to it.
--
-- A payment takes a new change address. Prepared on another computer of
-- the wallet, it pays one that this computer has not generated: a sync
-- generates the addresses the chain has used, and nothing has paid this
-- one yet. Its file gives the path of the address, and the summary was
-- read with the keys of the pool, so the address is the pool's
-- ('parseTxSignData'). Before, such a file was refused, and so was every
-- file of preparetx on a second computer.
--
-- The address needs its row, and the path the transaction keeps is not
-- enough. The next payment looks for a free change address among the
-- rows, where it leaves out those the pending transactions hold, and
-- then generates the next index without a look at them
-- ('nextChangeAddress'). Without the row, it would take the same
-- address.
--
-- An address further than a thousand past the last used one of its
-- chain is refused, as importwallet leaves it ('withinScanLimit'). The
-- limit of signtx does not do here ('checkOutputReach'): it is a million
-- addresses, and a file would have hw generate them all.
generatePaidAddresses :: (MonadUnliftIO m) => Pool n -> TxSummary n -> ExceptT Failure (DB m) ()
generatePaidAddresses pool summary = do
  accounts <- lift $ poolAccounts pool
  forM_ (myOutputsPath <$> Map.elems summary.summaryMyOutputs) $ \path -> do
    let accountM = find ((== path.pathKind) . accountKind . snd) accounts
    forM_ ((,) <$> accountM <*> chainIndex path.pathInAccount) $ \((accId, _), (addrType, index)) -> do
      generated <- lift $ isJust <$> P.get (DBAddressKey accId (isInternal addrType) (fromIntegral index))
      unless generated $ do
        within <- lift $ withinScanLimit accId addrType index
        unless within $ failWith (tooFarToGenerate path)
        extendChainTo accId addrType (fromIntegral index + 1)

-- | The refusal of a transaction that pays an address of the pool which
-- the wallet has not generated and does not generate on the word of a
-- file ('generatePaidAddresses'). A sync moves the limit, when the chain
-- has used addresses since the last one.
tooFarToGenerate :: PoolPath -> String
tooFarToGenerate path =
  "The transaction pays the address at "
    <> cs (poolPathText path)
    <> ", which the wallet has not generated and which lies over a thousand past the last used address of its chain, further than hw generates on the word of a file. \
       \hw sync finds the addresses used since: run it, then import the file again"

{- The tags of the change -}

-- | Give the change addresses of a pending transaction the tags of the
-- group its coins are of: the tags that every coin it spends has. A
-- payment does this when the user asks for it, with --tag-change.
--
-- A tag names a group of addresses, such as those of the coins bought at
-- an exchange. The change of a payment made with coins of the group alone
-- is of the group too. Without this, it leaves the group: `balances
-- --tag` loses it, and --spend-from-tag does not find it. The other way
-- to keep it in, sending the change back to a tagged address, uses an
-- address twice, which tells an observer which output is the change.
--
-- It is asked for, and never done by itself. A tag may say something of
-- an address and not of its coins, and only the user knows which: the
-- change of a coin received at an address tagged donations is no
-- donation. A payment that tagged addresses the user did not name,
-- unasked, would also surprise.
--
-- The tags are those every coin shares, not those any coin has. A payment
-- that spends a coin from outside a group mixes it with the group, and
-- its change cannot be told to belong to it. So its change takes no tag
-- of that group.
--
-- A change address takes the tags in place of any it has
-- ("Haskoin.Wallet.Database.Tag".'setAddressTags'). They are kept on the
-- address like those the command tag puts, so every listing and filter
-- finds them, and the command untag takes them off. 'removePendingTx' takes
-- them off again. The same rule, for the payments made before an address
-- was tagged, is in "Haskoin.Wallet.Database.ChangeChain".
--
-- Answers the tags each change address took, with the address. A payment
-- whose coins share no tag gives its change none, and the command says
-- so: the user asked for a tagged change, and the change of a tag that
-- locks its coins would otherwise be free without a word.
changeTakesTags :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSummary n -> DB m [(Address n, [Tag])]
changeTakesTags pool summary = do
  shared <- spentTags pool summary
  forM (touchedBy summary).changeAddresses $ \addr -> do
    mapM_ (`setAddressTags` shared) =<< poolAddressRow pool addr
    return (addr, shared)

-- | The tags every coin a transaction spends has: those that all the
-- addresses of the pool it spends from share. A transaction that also
-- spends a coin of others shares none, since that coin has no tag.
spentTags :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSummary n -> DB m [Tag]
spentTags pool summary
  | Map.null summary.summaryOtherInputs = sharedTagsAt pool (Map.keys summary.summaryMyInputs)
  | otherwise = return []

-- | The tags that the addresses share, which must all be of the pool:
-- none otherwise
sharedTagsAt :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [Address n] -> DB m [Tag]
sharedTagsAt pool addrs = maybe (return []) sharedAddressTags . sequence =<< mapM (poolAddressRow pool) addrs

-- | Take the tags off the change addresses a deleted pending transaction
-- gives back: those that no transaction has used and that no other
-- pending transaction pays. Such an address is the next one a payment
-- takes for its change ('changeAddress'), and the tags of the coins of
-- the deleted payment would say something wrong of that one. Every tag
-- goes, those 'changeTakesTags' gave and those the user put: the address
-- is new again.
-- An address that is still held, as the change address a replacement
-- shares with the transaction it replaces, keeps its tags.
untagFreedChange :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Touched n -> ExceptT Failure (DB m) ()
untagFreedChange pool touched = do
  reserved <- reservedChangePaths pool
  forM_ (zip touched.changeAddresses touched.changePaths) $ \(addr, path) ->
    unless (path `elem` reserved) $ do
      rowM <- lift $ poolAddressRow pool addr
      forM_ rowM $ \row -> when (dBAddressBalanceTxs row == 0) $ lift (clearAddressTags row)

{- Replacements -}

-- | What the transactions a replacement replaces hold in its pool: the
-- coins they spend, the addresses of the wallet they pay, and the rows of
-- those still pending. Each is a transaction of the pool not yet in a
-- block: pending and sent, or on the network. One the network dropped,
-- whose summary the sync marked dead, holds nothing any more. A
-- transaction that replaces none holds nothing either.
data Replaced n = Replaced
  { replacedSpent :: !(Set OutPoint),
    replacedPaid :: ![Address n],
    replacedRows :: ![PendingTx n]
  }

-- | What the transactions the signing data replaces hold in the pool.
-- One in a block, or not of the pool, is refused: it cannot be replaced.
--
-- So is one that the transaction does not replace ('notReplaced'). The
-- ids come from the file of the transaction, which anybody can write.
-- Taken on its word, a file that pays the wallet from the coin of a
-- stranger, and names a payment of the user, locked the coins of that
-- payment, and deleted the payment once the file was sent, with its
-- label: its coin was then free for a second payment, with no trace of
-- the first.
--
-- On Bitcoin Cash, a transaction that names any is refused, as bumpfee
-- is: a node there keeps the first transaction it sees.
replacedBy :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB m) (Replaced n)
replacedBy pool tsd = do
  unless (null tsd.txSignDataReplaces || pool.poolNetwork.chain == Bitcoin) $
    failWith "The transaction says that it replaces another one, but Bitcoin Cash replaces no transaction: its nodes keep the first one they see"
  keys <- lift $ poolKeys pool
  held <- pendingTxs pool
  found <- forM tsd.txSignDataReplaces $ \tid ->
    fmap (tid,) <$> case [p | p <- held, txHash (txSignDataTx p.pendingTxData) == tid] of
      p : _ -> do
        info <- orFail $ parseTxSignData pool.poolNetwork keys p.pendingTxData
        return $ Just (info.txInfoSummary, Just p)
      [] -> do
        live <- liveSummary pool tid
        case live of
          Just (block, summary)
            | Store.confirmed block -> failWith $ "The transaction " <> cs (txHashToHex tid) <> " it replaces is in a block already: delete this replacement with deletetx"
            | otherwise -> return $ Just (summary, Nothing)
          Nothing -> do
            dead <- lift $ isJust <$> P.get (txInfoKey pool tid)
            unless dead $ failWith $ "The transaction " <> cs (txHashToHex tid) <> " it replaces is not one of the portfolio"
            return Nothing
  let named = [(tid, summary, rowM) | Just (tid, (summary, rowM)) <- found]
      summaries = [summary | (_, summary, _) <- named]
  forM_ (notReplaced (txSignDataTx tsd) [(tid, Set.fromList (spentOf summary)) | (tid, summary, _) <- named]) $ \tid ->
    failWith $
      ("The transaction says that it replaces " <> shortHashText tid)
        <> (", but it spends none of the coins that " <> shortHashText tid <> " spends")
  return
    Replaced
      { replacedSpent = Set.fromList (concatMap spentOf summaries),
        replacedPaid = nub $ concatMap (Map.keys . (.summaryMyOutputs)) summaries,
        replacedRows = [row | (_, _, Just row) <- named]
      }
  where
    spentOf :: TxSummary n -> [OutPoint]
    spentOf summary = concatMap (.myInputsOutpoints) (Map.elems summary.summaryMyInputs)

-- | The transactions that a transaction does not replace, among those it
-- names as replaced, each given with the coins of the pool it spends.
--
-- A replacement spends a coin of the transaction it replaces: a node
-- holds two transactions for one coin, and keeps one of them (BIP 125).
-- A transaction that spends an output of the one replaced goes with it,
-- so a replacement names that one too, as bumpfee names the payments
-- that spend the change of a stuck one
-- ('Haskoin.Wallet.Tx.BumpFee.spendingChildren'). Any other transaction
-- stays on the network beside this one, which replaces nothing of it.
--
-- The coins of the pool are enough to tell. A transaction of the pool
-- that the wallet can replace spends one, and the output that a child
-- spends is a coin of the pool too. One that only pays the pool spends
-- none: its sender alone replaces it.
notReplaced :: Tx n -> [(TxHash, Set OutPoint)] -> [TxHash]
notReplaced tx named = [tid | (tid, _) <- named, tid `Set.notMember` withChildren rivals]
  where
    spent = Set.fromList ((.outpoint) <$> tx.inputs)
    rivals = Set.fromList [tid | (tid, coins) <- named, not (Set.disjoint coins spent)]
    withChildren replaced
      | Set.null children = replaced
      | otherwise = withChildren (replaced <> children)
      where
        children = Set.fromList [tid | (tid, coins) <- named, tid `Set.notMember` replaced, any ((`Set.member` replaced) . (.hash)) coins]

{- Deleting and retiring -}

-- | Remove a pending transaction, whatever its state: the coins it spent and
-- the change addresses it paid are available again by its absence, and
-- those it gives back lose their tags ('untagFreedChange'). Returns
-- how many coins of the wallet, of any portfolio, it was holding and how
-- many change addresses it paid.
removePendingTx :: (MonadUnliftIO m, HwNetwork n) => PendingTx n -> ExceptT Failure (DB m) (Natural, Natural)
removePendingTx held = do
  let pool = held.pendingTxPool
  keys <- lift $ poolKeys pool
  txInfo <- orFail $ parseTxSignData pool.poolNetwork keys held.pendingTxData
  let touched = touchedBy txInfo.txInfoSummary
      spent = (.outpoint) <$> (txSignDataTx held.pendingTxData).inputs
  heldCoins <- lift $ filterM (coinExists pool.poolNetwork) spent
  lift $ P.delete held.pendingTxKey
  -- Its tags go with it: nothing else is tagged under its nosigHash
  lift $ deleteTxTags pool (nosigHash (txSignDataTx held.pendingTxData))
  untagFreedChange pool touched
  return (fromIntegral (length heldCoins), fromIntegral (length touched.changeAddresses))

-- | Retire a pending transaction the network has under the id given, as
-- the sync does: the row goes, and its label, if any, goes to the
-- transaction of that id in the pool. The id is that of its signed
-- version, unless the network has it signed otherwise. Its coins are gone,
-- or going with the sync, and its change address was used on the chain,
-- so it stays busy. Its tags, kept under its nosigHash while it was
-- pending, go to the transaction of that id too
-- ('Haskoin.Wallet.Database.Tag.moveTxTags').
--
-- The label and the tags also go to the transaction in every other
-- portfolio of the database that it pays (@paidPools@), as label and tag
-- give them to every portfolio that holds a transaction
-- ('labelTransaction', 'retagTransaction'). A payment between two
-- portfolios that was labelled or tagged as it was made, with --label
-- and --tag, then reads the same at both ends, as one labelled or tagged
-- afterwards does. The rows of a label and of a tag name the transaction
-- by its id, so they are written whether the sync of the other portfolio
-- has stored the transaction yet or not.
retirePendingTx :: (MonadUnliftIO m, HwNetwork n) => PendingTx n -> TxHash -> DB m ()
retirePendingTx p networkId = do
  let label = p.pendingTxData.txSignDataLabel
      pool = p.pendingTxPool
      pendingId = nosigHash (txSignDataTx p.pendingTxData)
  others <- paidPools pool (txSignDataTx p.pendingTxData)
  forM_ (pool : others) $ \holder ->
    unless (Text.null label) $ setTxLabel holder networkId label
  forM_ others $ \holder -> copyTxTags pool pendingId holder networkId
  moveTxTags pool pendingId networkId
  P.delete p.pendingTxKey

-- | The pools of the other portfolios of the database that a transaction
-- of a pool pays, on its network: those that have one of the addresses
-- its outputs pay
paidPools :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Tx n -> DB m [Pool n]
paidPools pool tx =
  nubOrdOn (.poolPortfolio) . filter ((/= pool.poolPortfolio) . (.poolPortfolio)) <$> poolsPaidBy pool.poolNetwork tx

-- | Whether a pending transaction pays an address of the pool: its
-- change, or a payment to the portfolio itself
paysPool :: (MonadUnliftIO m, HwNetwork n) => Pool n -> PendingTx n -> DB m Bool
paysPool pool p =
  any ((== pool.poolPortfolio) . (.poolPortfolio)) <$> poolsPaidBy pool.poolNetwork (txSignDataTx p.pendingTxData)

-- | The pool of each address of the database that the outputs of a
-- transaction pay on a network
poolsPaidBy :: (MonadUnliftIO m, HwNetwork n) => Network n -> Tx n -> DB m [Pool n]
poolsPaidBy net tx =
  map snd <$> heldOnNetwork net [addr | out <- tx.outputs, Right addr <- [scriptToAddressBS out.script]]

{- A payment that the store stopped listing -}

-- | The ids of the transactions a transaction spends from, each once, in
-- the order of its inputs
parentIds :: Tx n -> [TxHash]
parentIds tx = nubOrd [input.outpoint.hash | input <- tx.inputs]

-- | The transactions that a payment the store stopped listing spends
-- from, when the network may still take the payment. Nothing when it may
-- not, or when one of them is not known.
--
-- The first list is what the store answers about the transactions the
-- payment spends from. A payment a coin of which another transaction
-- spends has none ('conflictedInputs'): that transaction replaced it, and
-- no node takes it again. The second list holds the transactions the
-- wallet sent that are still pending. A payment may spend the change of
-- one of them, which the store stopped listing too: the wallet then has
-- the only copy, and that copy comes before what the store answers. A
-- payment that spends from a transaction neither list has gets none: hw
-- cannot tell what its coins are worth, nor whether they still exist.
--
-- A payment one coin of which a held transaction spends has none either.
-- The wallet sent that transaction in its place, with bumpfee for
-- instance, and the store lists neither yet. Sent again, the payment
-- would compete with the one the user chose. The held transaction keeps
-- the coins.
droppedParents :: [Store.Transaction n] -> [Tx n] -> Tx n -> Maybe [Tx n]
droppedParents listed held tx
  | null (conflictedInputs listed Set.empty tx) && not (any spendsItsCoin held) = mapM (`Map.lookup` known) (parentIds tx)
  | otherwise = Nothing
  where
    spent = Set.fromList ((.outpoint) <$> tx.inputs)
    spendsItsCoin :: Tx n -> Bool
    spendsItsCoin other = any ((`Set.member` spent) . (.outpoint)) other.inputs
    -- Of two entries with one key, the later one stays: the wallet's copy
    known =
      Map.fromList $
        [(parent.txid, Store.transactionData parent) | parent <- listed]
          <> [(txHash parent, parent) | parent <- held]

-- | Make a payment of the pool that the store stopped listing pending
-- again, marked as sent, given the transactions it spends from
-- ('droppedParents'). Returns whether it did: a payment that does not
-- read against those transactions is left as it is ('checkedForPool'),
-- so that a transaction the store reported wrong cannot become a row that
-- pendingtxs fails on.
--
-- This is the reverse of 'retirePendingTx'. A sync saw the payment on
-- the network and retired its row. Before, the sync that no longer found
-- it marked it dead and freed its coins, and hw never sent it again.
-- Other nodes may still hold such a payment, and a user who paid again
-- from the freed coins could pay twice. As a pending transaction that was
-- sent, the payment holds its coins ('sentHolds'), the sync sends it
-- again, deletetx gives it up and bumpfee replaces it. No rule is needed
-- for a payment in a state of its own.
--
-- The row is written here, and not through 'insertPendingTx'. That one
-- refuses what a payment made now may not do: spend a coin that a tag
-- locks, or the change of another pending transaction. This payment did
-- so when it was made, and the network had it.
--
-- The row takes the time of the payment, so that pendingtxs lists it
-- where the user knows it. Its signing data holds what the summary and
-- the store give: the transaction, those it spends from, and the paths
-- of the addresses of the pool. The fee rate it was built for and the
-- seed that signed it are not known. It is signed, so nothing needs
-- them.
--
-- The label and the tags of the payment go back to the row, as
-- 'retirePendingTx' took them from it. The summary is deleted, so txs
-- does not list the payment while it is pending, as it does not list a
-- payment that no sync saw yet. Kept dead in the history, it would read
-- as dropped while the wallet still sends it. The sync that finds it
-- listed again stores its summary again.
--
-- The row opens the tags that lock the coins it spends ('lockTagsAt'),
-- as a replacement opens those of the sent transaction it replaces
-- ('insertPendingTx'): no lock stops a transaction that was sent. Without
-- them, broadcast would refuse a payment that the sync sends again
-- anyway.
pendingAgain :: (MonadUnliftIO m, HwNetwork n) => Pool n -> DroppedPayment n -> [Tx n] -> ExceptT Failure (DB m) Bool
pendingAgain pool dropped parents = do
  label <- lift $ txLabel pool txid
  let tsd =
        TxSignData
          { txSignDataTx = tx,
            txSignDataInputs = parents,
            txSignDataInputPaths = myInputsPath <$> Map.elems dropped.droppedSummary.summaryMyInputs,
            txSignDataOutputPaths = myOutputsPath <$> Map.elems dropped.droppedSummary.summaryMyOutputs,
            txSignDataFeeRate = Nothing,
            txSignDataFingerprint = Nothing,
            txSignDataReplaces = [],
            txSignDataLabel = label
          }
  checked <- lift $ runExceptT (checkedForPool pool tsd)
  case checked of
    Left _ -> return False
    Right info -> lift $ do
      let spent = info.txInfoSummary
      opened <- lockTagsAt pool.poolNetwork (Map.keys spent.summaryMyInputs <> Map.keys spent.summaryOtherInputs)
      P.insert_ $ DBPendingTx pool.poolPortfolio (poolNetworkName pool) (hashBytes pendingId) (blob tsd) True False dropped.droppedTime (tagsText opened)
      setTxLabel pool txid Text.empty
      moveTxTags pool txid pendingId
      deleteSummary pool txid
      return True
  where
    tx = dropped.droppedTx
    txid = txHash tx
    pendingId = nosigHash tx

-- | The tags that lock their coins among the tags of the addresses
-- given, whatever the account of the network each address is of. They
-- are read from the addresses and not from the coins ('tagLocks'): the
-- sync makes a payment pending again before it stores the coins the
-- payment gives back.
lockTagsAt :: (MonadUnliftIO m, HwNetwork n) => Network n -> [Address n] -> DB m [Tag]
lockTagsAt net addrs = do
  closed <- lockingTags
  accounts <- accountsOnNetwork net
  tagged <- addressTagsAmong accounts (addrToText <$> addrs)
  return $ filter (`elem` (shownTag <$> concat (Map.elems tagged))) closed

{- Labels -}

-- | Give a pending transaction a label, in place of the one it had. An
-- empty label removes it.
setPendingTxLabel :: (MonadUnliftIO m) => PendingTx n -> Text -> DB m ()
setPendingTxLabel p label =
  P.update p.pendingTxKey [DBPendingTxBlob P.=. blob p.pendingTxData {txSignDataLabel = label}]

-- | Label a transaction of the wallet, or remove its label with an empty
-- one. A pending transaction is named by either of its hashes, and keeps
-- the label in its signing data, which carries it to the network. A
-- transaction on the network is named by its id. It is labelled in every
-- portfolio whose history holds it, both ends of a payment between two
-- portfolios for instance. Returns the transaction as each portfolio
-- sees it.
labelTransaction :: (MonadUnliftIO m) => TxHash -> Text -> ExceptT Failure (DB m) [On (Placed TxInfo)]
labelTransaction named label = do
  pendingM <- findPendingTx named
  case pendingM of
    Just (On net held) -> do
      lift $ setPendingTxLabel held label
      place <- poolPlace held.pendingTxPool
      info <- pendingSummary held {pendingTxData = held.pendingTxData {txSignDataLabel = label}}
      return [On net (Placed place.placePortfolio info)]
    Nothing -> do
      found <- inHistories named
      forM found $ \(On net view) -> do
        lift $ setTxLabel view.viewPool named label
        return (On net (Placed view.viewPlace.placePortfolio view.viewInfo {txInfoLabel = label}))

-- | Put tags on a transaction of the wallet, besides those it has, or
-- take tags off it. The transaction is found as 'labelTransaction' finds
-- it. A pending one is named by either of its hashes, and is tagged under
-- its nosigHash, in its portfolio. One on the network is named by its id,
-- and is tagged in every portfolio whose history holds it. A tag says
-- what the payment is, which is the same at both ends of a payment
-- between two portfolios. Returns the transaction as each portfolio sees
-- it now.
--
-- A tag taken off must be one the transaction has, in one of the
-- portfolios at least. Otherwise the user most likely named another
-- transaction or mistyped the tag, and is told so.
retagTransaction :: forall m. (MonadUnliftIO m) => Retag -> TxHash -> [Tag] -> ExceptT Failure (DB m) [On (Placed TxInfo)]
retagTransaction retag named tags = do
  pendingM <- findPendingTx named
  case pendingM of
    Just (On net held) -> do
      let pool = held.pendingTxPool
          taggedUnder = nosigHash (txSignDataTx held.pendingTxData)
      missing <- lift $ change pool taggedUnder
      refuseTagsNowhere named tags [missing]
      place <- poolPlace pool
      info <- pendingSummary held
      return [On net (Placed place.placePortfolio info)]
    Nothing -> do
      found <- inHistories named
      missing <- forM found $ \(On _ view) -> lift (change view.viewPool named)
      refuseTagsNowhere named tags missing
      -- Read again, with the tags as they are now
      forM found $ \(On net view) ->
        On net . Placed view.viewPlace.placePortfolio <$> lift (fillTxInfoTags view.viewPool view.viewInfo)
  where
    -- The tags asked for that the transaction of the pool did not have,
    -- when they are taken off
    change :: Pool n -> TxHash -> DB m [Tag]
    change pool hash = case retag of
      AddTags -> [] <$ tagTx pool hash tags
      RemoveTags -> untagTx pool hash tags

-- | Refuse the tags to take off a transaction that it has in no
-- portfolio, given the tags each portfolio that holds it lacked
refuseTagsNowhere :: (Monad m) => TxHash -> [Tag] -> [[Tag]] -> ExceptT Failure m ()
refuseTagsNowhere named tags lackedIn =
  case [tag | tag <- tags, all (tag `elem`) lackedIn] of
    [] -> return ()
    nowhere -> failWith ("The transaction " <> cs (txHashToHex named) <> " does not have " <> tagsNamed nowhere)

-- | Whether a command puts tags on a thing or takes them off
data Retag = AddTags | RemoveTags
  deriving (Eq, Show)

-- | Tags as a refusal names them: "the tag kyc", "the tags kyc cold"
tagsNamed :: [Tag] -> String
tagsNamed tags = (if length tags == 1 then "the tag " else "the tags ") <> cs (tagsText tags)

-- | A transaction as a pool sees it: the pool, where it is, and the
-- summary
data PoolView n = PoolView
  { viewPool :: !(Pool n),
    viewPlace :: !Place,
    viewInfo :: !(TxInfo n)
  }

-- | A transaction of the wallet as each portfolio that holds it sees it,
-- found as 'labelTransaction' finds it, with nothing changed: what show
-- answers. A pending transaction is named by either of its hashes, and is
-- of one portfolio. A transaction on the network is named by its id, and
-- is in every portfolio whose history holds it, with the amounts of each.
transactionViews :: (MonadUnliftIO m) => TxHash -> ExceptT Failure (DB m) [On PoolView]
transactionViews named = do
  pendingM <- findPendingTx named
  case pendingM of
    Just (On net held) -> do
      place <- poolPlace held.pendingTxPool
      info <- pendingSummary held
      return [On net (PoolView held.pendingTxPool place info)]
    Nothing -> inHistories named

-- | A transaction on the network, by its id, as each pool whose history
-- holds it sees it, or why there is none
inHistories :: (MonadUnliftIO m) => TxHash -> ExceptT Failure (DB m) [On PoolView]
inHistories named = do
  pools <- lift allPools
  found <- fmap catMaybes . forM pools $ \(On net pool) -> do
    infoM <- storedTxInfo pool named
    forM infoM $ \info -> (\place -> On net (PoolView pool place info)) <$> poolPlace pool
  when (null found) $
    failWith $
      "The wallet has no transaction " <> cs (txHashToHex named)
  return found

-- | Mark a pending transaction as sent to the network by the user. The
-- number of rows changed: one, or none for a hash that is not pending.
setPendingTxOnline :: (MonadUnliftIO m) => TxHash -> DB m Natural
setPendingTxOnline nosigH =
  fmap fromIntegral . updateCount $ \p -> do
    set p [DBPendingTxOnline =. val True]
    where_ $ p ^. DBPendingTxNosigHash ==. val (hashBytes nosigH)

{- Sending and abandoning -}

-- | What sending does last before a transaction goes on the network, for
-- good: given the transaction, its network, and its pool with where that
-- is when the transaction is of a portfolio, it may stop the sending with
-- an error. broadcast shows
-- the transaction there and asks the user.
--
-- When it lets the sending go on, it gives what a failure of the sending
-- itself adds to its message. A sending fails in two ways, and the user
-- reads them differently. Before this step, the transaction is refused:
-- nothing was agreed to, and the command undoes what it did. After it,
-- the user agreed and the network could not be reached or said no: the
-- command says there what the wallet holds and what to do next. Only the
-- command knows those words, and only the sending knows which failure
-- came after the step.
type BeforeSending m = forall n. (HwNetwork n) => Network n -> Maybe (Pool n, Place) -> TxInfo n -> ExceptT Failure (DB m) (String -> String)

-- | Send a pending transaction of the wallet, and wait for the store to
-- list it. The signatures were checked when the transaction was imported.
-- The transaction is named by either of its hashes.
--
-- The transaction is marked as sent once the store took it, whether the
-- store lists it afterwards or not (the type t'Listing'), and its raw
-- transaction is stored. From then on the network may have it: the sync
-- looks for it and sends it again, deletetx asks the store before it
-- gives it up, and bumpfee can replace it. Before, a transaction that the
-- store took and did not list stayed \"signed, not sent\": deletetx freed
-- its coins without a question to the store, and a second payment from
-- other coins could pay the recipient twice.
--
-- The same goes for a request that went and got no answer hw can read
-- ('MaybeTaken'): the store may have taken the transaction, and an
-- answer that is lost says nothing of it.
--
-- The mark is saved at once, before the wait for the listing, which
-- lasts seconds: a command that is interrupted there has handed the
-- transaction over all the same. Only a store that cannot have the
-- transaction fails the sending ('handOver'), and nothing is recorded
-- then.
sendPending :: (MonadUnliftIO m) => Stores -> BeforeSending m -> TxHash -> ExceptT Failure (DB m) (On (Placed TxInfo), Listing)
sendPending stores beforeSending named = do
  On net held <- requirePendingTx named
  let pool = held.pendingTxPool
      signedTx = txSignDataTx held.pendingTxData
      store = storeOn stores net
  place <- poolPlace pool
  unless (isSigned signedTx) $ failWith "The transaction is not signed"
  -- A replacement may no longer replace anything: a transaction it
  -- replaces confirmed
  replaced <- replacedBy pool held.pendingTxData
  -- A transaction in conflict is refused before any call to the store,
  -- which would take it and wait for a node that never announces it. A
  -- replacement whose transaction confirmed is in conflict too, and
  -- replacedBy said so in more precise words already.
  when held.pendingTxConflicted $ failWith (conflictRefusal (shortHashText (txHash signedTx)))
  afterAgreement <- beforeSending net (Just (pool, place)) =<< pendingSummary held
  -- The summary as it will read once sent, made before anything leaves
  (summary, handed) <- withExceptT (reworded afterAgreement) $ do
    summary <- pendingSummary held {pendingTxOnline = True}
    (summary,) <$> fromStore (handOver store signedTx)
  lift $ markSent signedTx
  lift $ retireReplaced replaced
  lift transactionSave
  (On net (Placed place.placePortfolio summary),) <$> liftIO (listingOf store handed signedTx)

-- | Mark a pending transaction of the wallet as sent, and store its raw
-- transaction: what the wallet records once a store took it
markSent :: (MonadUnliftIO m) => Tx n -> DB m ()
markSent signedTx = do
  _ <- setPendingTxOnline (nosigHash signedTx)
  insertRawTx signedTx

-- | Retire the pending transactions that a transaction just sent
-- replaces. They are gone from the network once it spreads, and the sync
-- would send them again. Their labels stay with their ids, for the
-- history to show them dead. Their raw transactions go with them, unless
-- a coin of the wallet comes from one after all.
retireReplaced :: (MonadUnliftIO m, HwNetwork n) => Replaced n -> DB m ()
retireReplaced replaced = do
  forM_ replaced.replacedRows $ \p -> retirePendingTx p (txHash (txSignDataTx p.pendingTxData))
  void $ dropRawTxsWithoutCoins [txHash (txSignDataTx p.pendingTxData) | p <- replaced.replacedRows]

-- | The refusal to send a pending transaction in conflict, named by its
-- short id: a coin it spends was spent by another transaction, as the
-- last sync found, so no node will take it
conflictRefusal :: String -> String
conflictRefusal short =
  "The transaction "
    <> short
    <> " is in conflict: a coin it spends was spent by another transaction, or is gone. It can no longer be sent: delete it with deletetx "
    <> short

-- | The pool of a transaction to sign, show or import, and its signing
-- data with the paths of that pool's addresses it leaves out, as
-- 'withWalletPaths' fills them in.
--
-- The pool is the one that holds the transaction pending. A file of
-- another network than the holder's is refused. Otherwise it is one of
-- the pools the transaction involves ('involvement'): those whose keys
-- derive the addresses it spends or pays, at the paths it gives or the
-- wallet knows. The pool that pays comes first: a transaction that moves
-- funds between two portfolios is of the portfolio it spends from, which
-- must lock the coins and sign. With no pool that pays, it is of the one
-- it pays. So the command finds the portfolio by itself, and the user
-- names none.
--
-- When several pay, or none pays and it pays several, the pool of the
-- active portfolio is taken, when it is one of them: the user who
-- switched to a portfolio means that one. Otherwise the refusal names
-- them, for the user to switch to the one to use. The active portfolio
-- settles nothing else: a transfer is of the portfolio that pays it,
-- whichever is active, since that one locks its coins and signs.
--
-- A program that named the portfolio of its command gets the pool of
-- that portfolio, or a refusal ('Haskoin.Wallet.Failure.NotInPortfolio'): the pool found
-- by the rules above must be of the portfolio named, which settles
-- between several as the active one does ('chosenAt'). So a transfer is
-- refused to the portfolio it pays, a pending transaction to any
-- portfolio but its own, and a transaction of no pool always: with a
-- portfolio named, nothing is signed or sent as a transaction of
-- somebody else. A command that acts as the payer is refused a
-- transaction that only pays the portfolio named, unless the portfolio
-- holds it pending (the type t'NamedPart').
--
-- The test networks share their keys, so a transaction of a file that
-- names no network may involve the same portfolio on several of them. The
-- default network of the configuration then decides.
--
-- Only the pools on the networks hw shows are tried, so a hidden network
-- is never one of several to tell apart. A transaction that is pending on
-- a hidden network, whose file names one, or that involves pools of
-- hidden networks alone, is refused with the way to show the network
-- ('onHiddenNetworks'). Read as outside the wallet, it would be signed or
-- sent as a transaction of somebody else.
--
-- A transaction that involves no pool, a sweep between addresses outside
-- the wallet, is of none, and the user may not name a portfolio for it.
-- One that involves no pool on the network named, and one on another
-- network, is refused: the network named is then the wrong one.
--
-- A transaction of none must read as a transaction from outside the
-- wallet ('parseOutsideTxSignData'), on the network named or else the
-- default one, as every caller reads it next. One that does not is
-- refused with the reason: it spends a coin twice, pays more than its
-- coins hold, has an output that pays no address, or spends a coin that
-- hw does not spend. Such a transaction reads with the keys of no pool
-- either, whatever its keys, and the reason of each pool is not kept
-- ('involvement'). It may well spend a coin of the wallet: signtx and
-- importtx, which refuse a transaction of none, said that it does not
-- involve the wallet.
-- Once the pool is known, an output path beyond the furthest index hw
-- pays is refused ('checkOutputReach'), so that a file cannot strand the
-- change at an index no wallet looks at.
transactionPool ::
  forall m n.
  (MonadUnliftIO m) =>
  -- | The configuration: its default network, and the networks hw shows
  Config ->
  -- | Where the command works: in the active portfolio, or in the one
  -- a program named
  Workplace ->
  -- | What the portfolio that a program named must be to the
  -- transaction
  NamedPart ->
  -- | The network of the file, or of --network
  Maybe AnyNetwork ->
  -- | The signing data, as read on any network ('signDataOnNetwork')
  TxSignData n ->
  ExceptT Failure (DB m) (On PoolOfTx)
transactionPool cfg work part netM tsd = do
  forM_ netM $ \net -> unless (isShown cfg net) $ failWith (onHiddenNetworks "The transaction" [net])
  heldM <- lookupPendingTx (nosigHash (txSignDataTx tsd))
  case heldM of
    Just (On net held) -> do
      let pool = held.pendingTxPool
      refusePendingElsewhere work pool
      unless (isShown cfg net) $
        failWith (onHiddenNetworks "The transaction" [AnyNetwork net])
      unless (onTxNetwork (AnyNetwork net)) $
        failWith "The transaction is pending on another network"
      onPool <- orFail $ signDataOnNetwork tsd
      On net <$> (reachedPool pool =<< withWalletPaths pool onPool)
    Nothing -> do
      pools <- candidatePools
      involved <- catMaybes <$> mapM involvedIn pools
      let paying = [found | found@(On _ view) <- involved, paysFrom view.involvedSummary]
      found <- onOneNetwork (if null paying then involved else paying)
      case found of
        [] -> do
          -- The network named is not the one the wallet has the
          -- transaction on: a wrong --network, or a file of the other
          -- chain. Read as outside the wallet, it would be signed or sent
          -- on the wrong chain.
          elsewhere <- involvedElsewhere
          when elsewhere $ failWith "The transaction involves an account of another network"
          hidden <- involvedOnHidden
          unless (null hidden) $ failWith (onHiddenNetworks "The transaction" hidden)
          forM_ (namedPortfolio work) $ \named ->
            failBecause Reason.NotInPortfolio ("The transaction is not in " <> portfolioText named <> ": it involves no portfolio of this wallet")
          case fromMaybe fallback netM of
            AnyNetwork net -> do
              outside <- orFail $ signDataOnNetwork tsd
              orFail $ void (parseOutsideTxSignData net outside)
              return (On net (PoolOfTx Nothing outside))
        candidates -> do
          places <- mapM (\(On _ view) -> poolPlace view.involvedPool) candidates
          -- "pays portfolio1 of wallet0 on btc", or "spends from several
          -- portfolios," and their places
          let involves =
                (if null paying then "pays " else "spends from ")
                  <> (if length places > 1 then "several portfolios, " else "")
                  <> intercalateAnd (placeText <$> places)
          case chosenAt work (\(On _ view) -> view.involvedPool.poolPortfolio) candidates of
            ChosenOne (On net view) -> do
              forM_ (namedPortfolio work) $ \named ->
                when (part == Payer && null paying) $
                  failBecause Reason.NotInPortfolio ("The transaction is not in " <> portfolioText named <> ": it pays that portfolio, and spends none of its coins")
              On net <$> reachedPool view.involvedPool view.involvedData
            NotOfNamed named -> failBecause Reason.NotInPortfolio ("The transaction is not in " <> portfolioText named <> ": it " <> involves)
            Undecided -> failWith ("The transaction " <> involves <> ": switch to the one to use first")
  where
    fallback = configDefaultNetwork cfg
    onTxNetwork :: AnyNetwork -> Bool
    onTxNetwork net = maybe True (== net) netM
    -- The transaction as a pool sees it, when it involves the pool. A
    -- network that does not read it has no pool that it involves.
    involvedIn :: On Pool -> ExceptT Failure (DB m) (Maybe (On Involved))
    involvedIn (On net pool) = case signDataOnNetwork tsd of
      Left _ -> return Nothing
      Right onPool -> fmap (\(completed, summary) -> On net (Involved pool completed summary)) <$> involvement pool onPool
    -- The pools of every portfolio on the networks hw shows
    shownPools = onShownNetworks cfg onNetwork <$> lift allPools
    -- The pools to try: the shown ones, on the network of the transaction
    -- when it is known
    candidatePools = filter (onTxNetwork . onNetwork) <$> shownPools
    -- Whether the transaction involves a pool on another network than the
    -- one named, when one is named: the pools the candidates left out
    involvedElsewhere = case netM of
      Nothing -> return False
      Just _ -> do
        pools <- shownPools
        any isJust <$> mapM involvedIn (filter (not . onTxNetwork . onNetwork) pools)
    -- The hidden networks the transaction involves a pool on, when it
    -- names no network: it is then no transaction of somebody else
    involvedOnHidden = case netM of
      Just _ -> return []
      Nothing -> do
        pools <- filter (not . isShown cfg . onNetwork) <$> lift allPools
        involving <- catMaybes <$> mapM involvedIn pools
        return (nubOrdOn (.name) (onNetwork <$> involving))
    -- The pools found, on one network: when they are on several, those on
    -- the default network, or a refusal when it is none of them
    onOneNetwork :: [On Involved] -> ExceptT Failure (DB m) [On Involved]
    onOneNetwork found =
      case nubOrdOn (.name) (onNetwork <$> found) of
        networks@(_ : _ : _) ->
          case filter ((== fallback) . onNetwork) found of
            [] ->
              failWith $
                "The transaction names no network, and the test networks share their keys: it could be on "
                  <> networksText networks
                  <> ". Set the network to read it on with setconfig --network"
            onFallback -> return onFallback
        _ -> return found

-- | What the portfolio that a program named for its command must be to
-- a transaction that the wallet does not hold yet, for
-- 'transactionPool' to take the transaction as one of that portfolio. A
-- command in the active portfolio works wherever the transaction is, and
-- asks nothing of the kind.
data NamedPart
  = -- | The portfolio that pays it: what importtx, signtx and broadcast
    -- ask. They act on the transaction, and the portfolio that only
    -- receives it has nothing to sign, to keep or to send.
    Payer
  | -- | The portfolio that pays it, or one that it pays when no portfolio
    -- pays it: what show of a file asks, which acts on nothing, and
    -- signsweep, whose sweep spends no coin of the wallet and is of the
    -- portfolio of its destinations
    PayerOrPayee
  deriving (Eq, Show)

-- | Refuse a pending transaction of another portfolio than the one a
-- program named for its command ('Haskoin.Wallet.Failure.NotInPortfolio'), with where it
-- is pending. Such a command acts on the pending transactions of its
-- portfolio alone: it signs, sends, writes and deletes no other. In the
-- active portfolio nothing is refused: a pending transaction tells its
-- portfolio, and the command works there.
refusePendingElsewhere :: (MonadUnliftIO m, HwNetwork n) => Workplace -> Pool n -> ExceptT Failure (DB m) ()
refusePendingElsewhere work pool =
  forM_ (namedPortfolio work) $ \named ->
    unless (pool.poolPortfolio == named.portfolioId) $ do
      place <- poolPlace pool
      failBecause Reason.NotInPortfolio ("The transaction is pending in " <> placeText place <> ", not in " <> portfolioText named)

-- | The pool of a transaction, when the wallet has one for it, and the
-- signing data of the transaction on the network of that pool, or on the
-- network it is read on as a transaction outside the wallet
data PoolOfTx n = PoolOfTx
  { txPool :: !(Maybe (Pool n)),
    txPoolData :: !(TxSignData n)
  }

-- | A transaction as a pool it involves sees it: its signing data with
-- the paths of the pool, and its summary ('involvement')
data Involved n = Involved
  { involvedPool :: !(Pool n),
    involvedData :: !(TxSignData n),
    involvedSummary :: !(TxSummary n)
  }

-- | The pool of a transaction, with its signing data completed, once the
-- paths of its outputs are checked ('checkOutputReach')
reachedPool :: (Monad m) => Pool n -> TxSignData n -> ExceptT Failure m (PoolOfTx n)
reachedPool pool completed = do
  orFail $ checkOutputReach completed
  return (PoolOfTx (Just pool) completed)

-- | The transaction as the pool sees it, when it involves the pool: its
-- signing data with the paths of the pool's addresses filled in
-- ('withWalletPaths'), and its summary. Nothing when the pool has no
-- address the transaction spends from or pays.
--
-- The transaction is read with the paths the signing data gives first.
-- Those are the paths of the portfolio that wrote the file. With the keys
-- of another portfolio, they derive other addresses than those of the
-- transaction, and the reading fails. That is the case of a transfer read
-- by the portfolio it pays. The transaction is then read again with only
-- the paths the wallet knows for the pool, as for a file of another
-- wallet, which names none of them.
involvement :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB m) (Maybe (TxSignData n, TxSummary n))
involvement pool tsd = do
  keys <- lift $ poolKeys pool
  let readWith signing = eitherToMaybe (txInfoSummary <$> parseTxSignData pool.poolNetwork keys signing)
      involving signing = [(signing, summary) | Just summary <- [readWith signing], involvesWallet summary]
  withFilePaths <- withWalletPaths pool tsd
  case readWith withFilePaths of
    Just _ -> return (listToMaybe (involving withFilePaths))
    Nothing -> do
      withOwnPaths <- withWalletPaths pool tsd {txSignDataInputPaths = [], txSignDataOutputPaths = []}
      return (listToMaybe (involving withOwnPaths))

-- | Items as a sentence lists them: "a", "a and b", "a, b and c"
intercalateAnd :: [String] -> String
intercalateAnd items = case reverse items of
  [] -> ""
  [one] -> one
  final : others -> foldr1 (\a b -> a <> ", " <> b) (reverse others) <> " and " <> final

-- | The signing data with the paths of the pool's addresses in the
-- transaction that it leaves out. A file hw prepared or signed names the
-- path of every input of the portfolio, in a field of its own that a
-- finalizer leaves. A file another wallet prepared, and other software
-- signed and finalized, names no key of its signed inputs, as the spec
-- lets a finalizer clear them, and it may name no key of an output of
-- the portfolio. The wallet knows the addresses it handed out or found
-- used, so it fills those paths in. An address it never generated, as
-- on an offline computer, stays without a path. Signing data whose
-- coins cannot be found is left as it is: parsing it says why.
withWalletPaths :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB m) (TxSignData n)
withWalletPaths pool tsd = do
  let net = pool.poolNetwork
      spent = either (const []) (map (.address)) (spentCoins net tsd)
      paid = [addr | out <- tsd.txSignDataTx.outputs, Right script <- [decodeSerial out.script], Just addr <- [outputAddress script]]
  known <- poolPaths pool (spent <> paid)
  let pathsOf addrs listed = nubOrd (listed <> mapMaybe (`Map.lookup` known) addrs)
  return
    tsd
      { txSignDataInputPaths = pathsOf spent tsd.txSignDataInputPaths,
        txSignDataOutputPaths = pathsOf paid tsd.txSignDataOutputPaths
      }

-- | What the wallet holds of a signed transaction of a file that the
-- store took
data Sent
  = -- | A pending transaction of the wallet, marked as sent: the summary
    -- says so
    SentPending !(On (Placed TxInfo))
  | -- | Nothing, once the sync after the sending is done: a transaction
    -- the wallet did not hold was handed to the store of the network
    SentOutside !AnyNetwork !TxHash
  deriving (Eq, Show)

-- | Send a signed transaction from a file, with the network the file is
-- for when something names it, and say whether the store lists it
-- afterwards (the type t'Listing'). One the wallet holds as pending, the
-- file an offline signer returns, takes the place of the version held, as
-- 'heldVersion' merges it, and is sent like one sent by its hash: marked
-- online, its raw transaction stored. One the wallet does not hold is
-- checked against the coins it spends and handed to the store of its
-- network. Either one is refused when it spends a coin of the wallet the
-- user locked ('refuseLockedCoins'), before anything is asked.
--
-- A transaction the wallet does not hold may still be of one of its
-- portfolios: a payment prepared on another computer, or one deleted
-- here after its file was written. hw finds that portfolio as show and
-- signtx do ('transactionPool', given the configuration and where the
-- command works), shows the transaction as the portfolio sees it, and sends
-- it on the network of the portfolio. Read as a transaction of nobody,
-- the user's own payment was shown as spending nothing. Only one of no
-- portfolio, a sweep of outside coins for instance, is shown outside the
-- wallet, and goes on the network the file names, or on the default
-- network of the configuration when it names none.
--
-- A transaction the wallet does not hold is recorded from the moment
-- the store took it, or may have ('handOver'), in two ways. A pending
-- transaction that spends one of its coins is marked as in conflict
-- ('conflictWith'). And one of a portfolio becomes a pending
-- transaction, marked as sent ('keptAsSent'): the network may have it,
-- and the wallet would have no trace of it, its coins free for the next
-- payment, which could pay a second time. Both are saved before the wait
-- for the listing, which lasts seconds: a command that ends there has
-- handed the transaction over all the same.
--
-- Once the store lists the transaction, the sync after the sending
-- retires that pending transaction and brings it into the history. The
-- sending then answers as for a transaction the wallet does not hold
-- ('SentOutside'), which is what the wallet is left with. When that
-- sync fails, the transaction stays pending as sent until a sync finds
-- it. One of no portfolio is never kept.
--
-- A program that named the portfolio of its command sends for that
-- portfolio alone ('Haskoin.Wallet.Failure.NotInPortfolio'). A pending transaction of
-- another portfolio is refused before the version of the file takes the
-- place of the one held ('refusePendingElsewhere'). A transaction that
-- the wallet does not hold is refused before anything is asked of a
-- store, when the portfolio named does not pay it: one of another
-- portfolio or of none, and one that only pays the portfolio named
-- ('transactionPool' as the 'Payer'). Nothing is sent for somebody else.
sendSigned :: (MonadUnliftIO m) => Config -> Stores -> BeforeSending m -> Workplace -> Maybe AnyNetwork -> TxSignData n -> ExceptT Failure (DB m) (Sent, Listing)
sendSigned cfg stores beforeSending work netM given = do
  let pendingHash = nosigHash (txSignDataTx given)
  unless (isSigned (txSignDataTx given)) $ failWith "The transaction is not signed"
  heldM <- lookupPendingTx pendingHash
  case heldM of
    Just (On net held) -> do
      let pool = held.pendingTxPool
      refusePendingElsewhere work pool
      forM_ netM $ \named ->
        when (named /= AnyNetwork net) $ failWith "The transaction is pending on another network"
      tsd <- orFail $ signDataOnNetwork given
      refuseLockedCoins net (txSignDataTx tsd)
      -- The version of the file takes the place of the one held, when it
      -- is another one: the signed file of an offline signer
      void $ importPendingTx pool tsd
      (sent, listing) <- sendPending stores beforeSending pendingHash
      return (SentPending sent, listing)
    Nothing -> do
      -- The network is the one of the pool, or else the one named, or
      -- the default one
      On net (PoolOfTx poolM completed) <- transactionPool cfg work Payer netM given
      tsd <- orFail $ signDataOnNetwork given
      let signedTx = txSignDataTx tsd
          outside = SentOutside (AnyNetwork net) (txHash signedTx)
      orFail $ verifySignedTx net tsd
      refuseLockedCoins net signedTx
      afterAgreement <- case poolM of
        Just pool -> do
          place <- poolPlace pool
          beforeSending net (Just (pool, place)) =<< txInfoOf pool completed
        Nothing -> beforeSending net Nothing =<< orFail (parseOutsideTxSignData net tsd)
      handed <- withExceptT (reworded afterAgreement) . fromStore $ handOver (storeOn stores net) signedTx
      conflictWith net signedTx
      kept <- join <$> mapM (`keptAsSent` completed) poolM
      lift transactionSave
      listing <- liftIO $ listingOf (storeOn stores net) handed signedTx
      return $ case listing of
        Listed -> (outside, listing)
        NotListed _ -> (fromMaybe outside kept, listing)

-- | Mark as in conflict the pending transactions of the wallet, on a
-- network, that spend a coin of a transaction which a store just took,
-- or may have taken, and which the wallet does not hold: the network has
-- a rival of each, as far as the wallet knows.
--
-- The sync that follows a sending marks them from what the store
-- reports, and every later sync checks the mark again
-- (@recordStanding@ of "Haskoin.Wallet.Sync"). When that first sync
-- fails, when the store does not list the transaction, or when the
-- command ends before it, nothing else marks them: a payment that the
-- file took the coin of stayed "signed, not sent", and broadcast then
-- sent it as a rival of the file, with no word that the two spend one
-- coin.
conflictWith :: (MonadUnliftIO m, HwNetwork n) => Network n -> Tx n -> ExceptT Failure (DB m) ()
conflictWith net tx = do
  held <- pendingOn net
  lift . forM_ held $ \p ->
    when (any (`elem` pendingInputs p) spent) $ setPendingTxConflicted p True
  where
    spent = [input.outpoint | input <- tx.inputs]

-- | Keep a signed transaction of a pool, which the wallet does not hold
-- and which a store took, as a pending transaction marked as sent: what
-- importtx then a sending by its hash leave. So the pending
-- transactions that it replaces are retired, as 'sendPending' retires
-- them: left pending, the sync sent them again, against the replacement
-- that the user chose.
--
-- Nothing when the transaction cannot become pending, as when the wallet
-- has not seen a coin it spends, or when another pending transaction
-- holds one. The transaction left all the same, so that refusal is not
-- the answer of the sending. The addresses it pays may be generated by
-- then, which a refusal leaves: they are addresses of the portfolio, and
-- the transaction may confirm.
--
-- A file may name a transaction that its own does not replace, which
-- importtx refuses ('replacedBy'). Its transaction left too, and spends
-- coins of the portfolio: it is kept without what it says it replaces,
-- and retires nothing.
keptAsSent :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB m) (Maybe Sent)
keptAsSent pool tsd = do
  imported <- lift . runExceptT $ importPendingTx pool tsd `catchError` withoutClaim
  case imported of
    Left _ -> return Nothing
    Right pendingHash -> do
      lift $ markSent (txSignDataTx tsd)
      -- What the transaction kept says it replaces passed the import
      kept <- liftMaybe (failureSaying noPendingTx) =<< heldInPool pool pendingHash
      lift . retireReplaced =<< replacedBy pool kept.pendingTxData
      place <- poolPlace pool
      Just . SentPending . On pool.poolNetwork . Placed place.placePortfolio <$> pendingSummary kept
  where
    withoutClaim refusal
      | null tsd.txSignDataReplaces = throwError refusal
      | otherwise = importPendingTx pool tsd {txSignDataReplaces = []}

-- | Delete a pending transaction, named by either of its hashes, freeing
-- the coins it held. One the user sent is abandoned only when the store
-- does not know it: a transaction in the network's mempool or in the chain
-- may still confirm, and the sync retires it once it is listed.
deleteTx :: (MonadUnliftIO m) => Stores -> TxHash -> ExceptT Failure (DB m) (Natural, Natural)
deleteTx stores = deleteTxAfter stores (const (return ()))

-- | Delete a pending transaction as 'deleteTx' does, after an action of
-- the caller, which is given the transaction and stops the deletion by
-- failing. deletetx asks its question there.
--
-- The action runs once the transaction may be deleted, and before
-- anything is deleted. So a transaction the store still knows is refused
-- without a question, and the store is asked only once.
deleteTxAfter :: (MonadUnliftIO m) => Stores -> (forall n. (HwNetwork n) => PendingTx n -> ExceptT Failure (DB m) ()) -> TxHash -> ExceptT Failure (DB m) (Natural, Natural)
deleteTxAfter stores beforeDeleting named = do
  On net held <- requirePendingTx named
  let txid = txHash (txSignDataTx held.pendingTxData)
  when held.pendingTxOnline $ do
    known <- fromStore $ transactionsOf (storeOn stores net) [txid]
    when (any (\t -> t.txid == txid && not t.deleted) known) $
      failWith "The transaction is in the network's mempool or in the chain: sync retires it once it is listed"
  beforeDeleting held
  freed <- removePendingTx held
  -- The raw transaction stored when it was sent goes with it, unless a
  -- coin of the wallet comes from it after all
  when held.pendingTxOnline $ void $ lift $ dropRawTxsWithoutCoins [txid]
  return freed

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | The transaction summaries of the wallet. A t'TxSummary' says what a
-- transaction means to a portfolio on its network, a pool: its type and
-- amount, its fee, and the inputs and outputs that are the portfolio's,
-- whichever of its accounts on the network has them. A payment from a
-- BIP44 address of the portfolio to a BIP84 one moves nothing out of it,
-- and is one internal transaction, not an outgoing and an incoming one. A
-- 'TxStatus' says where the
-- transaction stands: on the chain, as the store reports it, or in
-- preparation, held among the pending transactions. The two together, a
-- t'TxInfo', are what hw prints and writes as JSON. The summaries of the
-- transactions on the chain are stored in the database, which the sync
-- keeps up to date.
--
-- A summary is of one portfolio. Every address of another portfolio is an
-- address of others to it. A user often pays from one portfolio to another,
-- and wants to see that the payment went to an address of theirs, not to a
-- stranger. So a t'TxInfo' also names the addresses of its transaction that
-- another portfolio of the database holds (the type t'HeldElsewhere'). They
-- are read from the database when the transaction is shown, as the labels
-- are. They are never stored. A stored summary stays what its own portfolio
-- alone can tell.
--
-- The other addresses are of other people. The user keeps some of them
-- in the address book, each with a label ("Haskoin.Wallet.Contacts"). A
-- t'TxInfo' names those too ('txInfoContacts'), so that the views show
-- whom a payment went to. They are read when the transaction is shown,
-- and never stored, for the same reason.
--
-- A dead transaction, replaced or dropped from the network, stays in the
-- history. The user wants to know which of the two it was: whether the
-- payment went out in another transaction. So the status of a dead
-- transaction names the live transactions that replaced it
-- ('replacementsOf'). They too are read when the transaction is shown,
-- from the coins, and never stored: the network may still keep the
-- transaction that was replaced, and what is read then turns around.
--
-- An unconfirmed payment of the pool is not dead as soon as the store
-- stops listing it. Its summary keeps the transaction itself
-- ('rawToKeep'), and the sync makes it pending again from that copy when
-- no other transaction spent its coins
-- ('Haskoin.Wallet.Database.PendingTx.pendingAgain').
module Haskoin.Wallet.Database.TxInfo where

import Conduit (MonadUnliftIO)
import Control.Monad
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Reader (MonadTrans (lift))
import qualified Data.ByteString as BS
import Data.Bytewise (putBE, runPut)
import qualified Data.Bytewise as Bytes
import Data.Bytewise.Json (Pair, Parser, object, parseJSON, toJSON, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Bytewise.Json as Json
import Data.Char (toUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isLeft, partitionEithers, rights)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.List (genericLength, genericTake, mapAccumL, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Word (Word32, Word64, Word8)
import Database.Esqueleto.Legacy as E
import qualified Database.Persist as P
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Contacts (Contact (..))
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address (addrPoolPath, chainIndex, heldRowsOnNetwork, isInternal, labelledAddresses, poolAddressRow)
import Haskoin.Wallet.Database.BestBlock
import Haskoin.Wallet.Database.Contact (contactsAmong, networkContacts)
import Haskoin.Wallet.Database.Portfolio (Portfolio (..), PortfolioRef, getAllPortfolios, parsePortfolioRef, portfolioRef, portfolioRefPairs)
import Haskoin.Wallet.Database.Tag (TxTagFilter (..), addressTagsAmong, deleteTxAddresses, fewKeptTxids, isTxFiltered, noTagFilter, poolTxTags, txKept, txTags, txsKeptAmong, writeTxAddresses, writeTxOtherAddresses)
import Haskoin.Wallet.Database.TxLabel (poolTxLabels, txLabel)
import Haskoin.Wallet.Keys (AccountKind, PoolPath (..))
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..))
import Haskoin.Wallet.ShortId (ShortId, shortIdRange)
import Haskoin.Wallet.Tags (ShownTag (..), Tag, plainTag)
import Haskoin.Wallet.Tx.Size (PaidRate, paidRate, storeTxSize)
import Haskoin.Wallet.Util
import Numeric.Natural (Natural)

{- Summaries -}

-- | What a transaction does to the portfolio: an incoming transaction
-- brings money in, an outgoing one sends money out, an internal
-- transaction moves money between the portfolio's own addresses on the
-- network, of either kind, and costs its fee. A payment to another
-- portfolio of the same wallet is outgoing here and incoming there.
--
-- The words say the direction of the money and nothing else, where the
-- words of accounting mean one thing on a bank statement and the opposite
-- in a journal. hw has one set of words, on the screen, in a file and in
-- JSON.
--
-- An external transaction does nothing to the portfolio: it neither
-- spends from one of its addresses nor pays one. hw meets one only in a
-- file, a sweep between addresses of other wallets for instance, never
-- in the history of a portfolio. It is a type of its own because the
-- portfolio gains 0 by it, which read as an outgoing transaction of
-- nothing.
data TxType = TxOutgoing | TxInternal | TxIncoming | TxExternal
  deriving (Show, Eq)

-- | The type of a transaction. The four words have the same length,
-- which keeps the amounts in a column. They hold before a transaction is
-- sent as well as after, unlike "sent" and "received".
typeWord :: TxType -> String
typeWord = \case
  TxOutgoing -> "Outgoing"
  TxIncoming -> "Incoming"
  TxInternal -> "Internal"
  TxExternal -> "External"

instance Json.ToJSON TxType where
  toJSON =
    Json.String . \case
      TxOutgoing -> "outgoing"
      TxInternal -> "internal"
      TxIncoming -> "incoming"
      TxExternal -> "external"

instance Json.FromJSON TxType where
  parseJSON =
    Json.withText "txtype" $ \case
      "outgoing" -> return TxOutgoing
      "internal" -> return TxInternal
      "incoming" -> return TxIncoming
      "external" -> return TxExternal
      _ -> fail "Invalid TxType"

-- | What a transaction means to a portfolio on its network
data TxSummary n = TxSummary
  { summaryType :: !TxType,
    -- | What the portfolio gains (positive) or spends (negative), fee included
    summaryAmount :: !Integer,
    summaryFee :: !Natural,
    -- | What the fee includes beyond the fee rate the transaction was built
    -- for: change that was not worth an output. Nothing when that rate is
    -- unknown, as it is for the transactions the store reports.
    summaryChangeInFee :: !(Maybe Natural),
    -- | The size in virtual bytes ("Haskoin.Wallet.Tx.Size"): of the
    -- signed transaction, or estimated before it is signed
    summarySize :: !Natural,
    -- | The lock time: the block the transaction waits for, 0 for none. hw
    -- sets one near the best block (see "Haskoin.Wallet.Tx.LockTime").
    summaryLockTime :: !Word32,
    -- | The version of the transaction. hw writes 2. A relative lock
    -- needs 2 or more ('Haskoin.Wallet.Tx.LockTime.relativeLock').
    summaryVersion :: !Word32,
    -- | The sequence of each input, in their order. They say whether the
    -- lock time applies and whether the transaction has a relative lock
    -- ('Haskoin.Wallet.Tx.LockTime.lockTimeApplies',
    -- 'Haskoin.Wallet.Tx.LockTime.longestLocks'): a file to sign can hold
    -- any, and a view must say when the network takes what the user signs.
    summarySequences :: ![Word32],
    -- | The outputs paying the portfolio, by address
    summaryMyOutputs :: !(Map (Address n) MyOutputs),
    -- | The outputs paying others, by address
    summaryOtherOutputs :: !(Map (Address n) Natural),
    -- | What each output pays, in the order of the transaction, for an
    -- address that several outputs pay, whoever holds it. The two maps
    -- above hold one amount for an address, the total: it is what the
    -- balances, the reports and the journal count. The outputs are kept
    -- beside them, and not in their place, for the views that list a
    -- transaction, which must show each output ('outputsPaying'): the
    -- user who signs five outputs to one address checks five amounts.
    summaryRepeatedOutputs :: !(Map (Address n) [Natural]),
    -- | The outputs that pay no address
    summaryNonStdOutputs :: ![Store.StoreOutput n],
    -- | The inputs spending coins of the portfolio, by address
    summaryMyInputs :: !(Map (Address n) MyInputs),
    -- | The inputs spending coins of others, by address
    summaryOtherInputs :: !(Map (Address n) Natural),
    -- | The inputs that spend no address, the coinbase among them
    summaryNonStdInputs :: ![Store.StoreInput n]
  }

deriving instance Eq (TxSummary n)

deriving instance Show (TxSummary n)

-- | Whether the portfolio of a summary pays the transaction: it spends a
-- coin of its own. One that spends none and is still to sign is a sweep,
-- which the private keys of its coins sign, and not the mnemonic.
paysFrom :: TxSummary n -> Bool
paysFrom = not . Map.null . summaryMyInputs

-- | The fee rate the transaction pays: its fee over its size. Every view
-- states it this way ('paidRate'). The summary does not keep it, since it
-- keeps the two it comes from.
summaryFeeRate :: TxSummary n -> PaidRate
summaryFeeRate summary = paidRate (summaryFee summary) (summarySize summary)

-- | What each output of the transaction pays the address, in the order of
-- the transaction: one amount, the total given, for the address that one
-- output pays, as nearly every address is
outputsPaying :: TxSummary n -> Address n -> Natural -> [Natural]
outputsPaying summary addr total = Map.findWithDefault [total] addr (summaryRepeatedOutputs summary)

-- | What the outputs given pay each address in all, and what each of them
-- pays an address that several pay, in their order: the two forms a
-- summary keeps ('summaryRepeatedOutputs'). They are made here, together,
-- so that the amounts of an address always add up to its total.
paidByAddress :: [(Address n, Natural)] -> (Map (Address n) Natural, Map (Address n) [Natural])
paidByAddress outputs = (sum <$> amounts, Map.filter ((> 1) . length) amounts)
  where
    -- The amounts of an address gather newest first, each in front, and
    -- are turned around once
    amounts = reverse <$> Map.fromListWith (<>) [(addr, [amount]) | (addr, amount) <- outputs]

-- | What an address of the portfolio receives in a transaction
data MyOutputs = MyOutputs
  { myOutputsValue :: !Natural,
    -- | Where the address is in the portfolio: the kind of its account,
    -- and its path below the key of that account
    myOutputsPath :: !PoolPath,
    myOutputsLabel :: !Text
  }
  deriving (Eq, Show)

-- | What an address of the portfolio spends in a transaction, and which coins
data MyInputs = MyInputs
  { myInputsValue :: !Natural,
    myInputsPath :: !PoolPath,
    myInputsLabel :: !Text,
    myInputsOutpoints :: ![OutPoint]
  }
  deriving (Eq, Show)

-- | The types of the portfolio's addresses the transaction involves, each
-- once, BIP44 first: those it spends from and those it pays. A summary
-- shows them, since a portfolio holds coins of both types on Bitcoin.
summaryKinds :: TxSummary n -> [AccountKind]
summaryKinds summary =
  Set.toAscList . Set.fromList $
    (pathKind . myInputsPath <$> Map.elems (summaryMyInputs summary))
      <> (pathKind . myOutputsPath <$> Map.elems (summaryMyOutputs summary))

-- | Whether the portfolio spends or receives anything in the transaction
involvesWallet :: TxSummary n -> Bool
involvesWallet summary = not (Map.null (summaryMyInputs summary) && Map.null (summaryMyOutputs summary))

-- | What the transaction spends of coins that are not the portfolio's:
-- those of another wallet, or of another portfolio of this one. All that
-- a sweep spends, and nothing of a payment the portfolio makes.
spentOfOthers :: TxSummary n -> Natural
spentOfOthers = sum . Map.elems . summaryOtherInputs

-- | Whether the portfolio made the transaction: every input spends a coin
-- of the portfolio
ownTransaction :: TxSummary n -> Bool
ownTransaction summary =
  not (Map.null (summaryMyInputs summary))
    && Map.null (summaryOtherInputs summary)
    && null (summaryNonStdInputs summary)

-- | Whether the wallet made the transaction, as its summaries for each of
-- the portfolios it involves tell: every input spends a coin of one of
-- them. An input one portfolio sees as another's must be one another
-- portfolio of the database spends, so the summary of every portfolio
-- that spends in the transaction must be among them. With the summary of
-- one portfolio alone, this is 'ownTransaction'.
walletTransaction :: [TxSummary n] -> Bool
walletTransaction summaries = not (Set.null spentByWallet) && all spendsWalletCoinsOnly summaries
  where
    -- The addresses the portfolios spend from, all together
    spentByWallet = Set.unions [Map.keysSet (summaryMyInputs summary) | summary <- summaries]
    spendsWalletCoinsOnly summary =
      Map.keysSet (summaryOtherInputs summary) `Set.isSubsetOf` spentByWallet
        && null (summaryNonStdInputs summary)

-- | The type of a transaction that involves the portfolio
-- ('involvesWallet'), from whether it pays an address of the portfolio,
-- what the portfolio gains or loses, and the fee: a loss of exactly the
-- fee moved money between its own addresses. One that does not involve
-- it is external, which the amount cannot tell.
--
-- A loss of exactly the fee that pays the portfolio nothing
-- ('paysPortfolio') moved nothing: the coins went to the miners, whole,
-- beside an output of 0 or one that pays no address. That is outgoing. A
-- file can hold such a transaction, and the word Internal before a
-- signature would say that the money stays.
txType :: Bool -> Integer -> Natural -> TxType
txType pays amount fee
  | amount > 0 = TxIncoming
  | pays && abs amount == fromIntegral fee = TxInternal
  | otherwise = TxOutgoing

-- | Whether a transaction pays an address of the portfolio, given what it
-- pays each one: an output of 0 pays nothing. A file can keep the change
-- output of a payment that hw prepared at 0, and leave the coins whole to
-- the miners; with the output counted, that read as a move inside the
-- portfolio.
paysPortfolio :: Map (Address n) MyOutputs -> Bool
paysPortfolio = any ((> 0) . myOutputsValue)

{- Status -}

-- | Where a transaction stands
data TxStatus
  = -- | On the chain, or in its mempool, as the store reports it
    OnChain !ChainStatus
  | -- | In preparation: built, signed or not, sent or not, and held among
    -- the pending transactions of the portfolio
    Pending !PendingStatus
  deriving (Eq, Show)

-- | Where a transaction the store reports stands: in a block or in the
-- mempool, alive or dead
data ChainStatus = ChainStatus
  { -- | The id of the transaction
    chainTxid :: !TxHash,
    -- | Its block and its position there, or its place in the mempool
    chainBlock :: !Store.BlockRef,
    -- | The time the store gives the transaction. A confirmed one has
    -- the time of its block, and an unconfirmed one the time the store
    -- first saw it. Nothing for a transaction read from JSON that has
    -- none.
    chainTime :: !(Maybe UTCTime),
    -- | The number of its confirmations
    chainConfirmations :: !Natural,
    -- | The transaction is no longer valid: replaced, or dropped from the
    -- network. Its summary is kept, so that the history shows what happened.
    chainDead :: !Bool,
    -- | The live transactions that took the place of a dead one
    -- ('replacementsOf'). None for a live transaction. None either for a dead
    -- one that nothing replaced, or whose replacement the portfolio
    -- cannot tell. They are read from the database when the transaction
    -- is shown, as the labels are, and never stored.
    chainReplacedBy :: ![TxHash]
  }
  deriving (Eq, Show)

-- | Where a transaction in preparation stands: its hashes, whether the
-- user sent it, and whether it can still be sent
data PendingStatus = PendingStatus
  { -- | The hash of the transaction without its signatures, which
    -- identifies it before and after signing
    pendingNosigHash :: !TxHash,
    -- | The id of the transaction once it is signed
    pendingTxid :: !(Maybe TxHash),
    -- | Sent to the network by the user
    pendingOnline :: !Bool,
    -- | A coin it spends was spent by another transaction, or is gone, as
    -- the store answered at the last sync: it can no longer be sent
    pendingConflicted :: !Bool,
    -- | When the wallet started holding it, as it was prepared or imported:
    -- none for a transaction the wallet does not hold, read from a file.
    -- The answer of preparesweep gives a sweep the wallet does not hold
    -- the time it was prepared, which its file does not keep.
    pendingCreated :: !(Maybe UTCTime),
    -- | The ids of the transactions it replaces, for a replacement bumpfee
    -- prepared
    pendingReplaces :: ![TxHash]
  }
  deriving (Eq, Show)

-- | Whether a transaction in preparation is signed: a signed transaction
-- has its final id
pendingSigned :: PendingStatus -> Bool
pendingSigned = isJust . pendingTxid

-- | How far a transaction in preparation got, in words: not signed,
-- signed, sent, or conflicted, which it stays once it is, sent or not
pendingStatusText :: PendingStatus -> String
pendingStatusText status
  | pendingConflicted status = "conflicted"
  | pendingOnline status = "sent"
  | pendingSigned status = "signed"
  | otherwise = "not signed"

-- | The hash hw shows for a transaction in preparation: its nosigHash
-- until it is signed, then its id. The commands take either hash.
pendingShownHash :: PendingStatus -> TxHash
pendingShownHash status = fromMaybe (pendingNosigHash status) (pendingTxid status)

-- | A transaction as hw reports it: what it means to the portfolio, where it
-- stands, the label the user gave it, and the labels the coins it spends
-- show
data TxInfo n = TxInfo
  { txInfoSummary :: !(TxSummary n),
    txInfoStatus :: !TxStatus,
    -- | The label of the transaction, or none: in its signing data while it
    -- is pending, then in the labels of the portfolio
    txInfoLabel :: !Text,
    -- | The labels the coins of the portfolio it spends show ('coinLabel'),
    -- by the transaction that paid each, those that have one. Filled in
    -- from the database, or from the file that carried the transaction.
    txInfoInputLabels :: !(Map TxHash Text),
    -- | The addresses of others, in the summary, that another portfolio of
    -- the database holds on the network, each with where it is
    -- ('heldElsewhere'). Filled in from the database, and empty for a
    -- transaction of no portfolio.
    txInfoElsewhere :: !(Map (Address n) HeldElsewhere),
    -- | The tags of the transaction and of its addresses (the type
    -- t'TxTags'). Filled in from the database, and empty for a transaction
    -- the wallet does not hold.
    txInfoTags :: !(TxTags n),
    -- | The addresses of others the transaction shows that are contacts
    -- of the address book on the network, each with its label and its
    -- tags ('fillContacts', 'counterpartAddresses'). Filled in from the database when the
    -- transaction is shown, and never stored: the address book changes
    -- without the transaction.
    txInfoContacts :: !(Map (Address n) Contact),
    -- | The outputs of the portfolio that a wallet recovered from the
    -- mnemonic would not find (the type t'PastGap'). Filled in from the
    -- database when a transaction in preparation is shown
    -- ("Haskoin.Wallet.Database.PastGap"), and never stored: each sync
    -- changes what a recovery finds.
    txInfoPastGap :: ![PastGap],
    -- | The pending transactions of the wallet that hold a coin this
    -- transaction spends (the type t'Rival'). Filled in from the database
    -- when a transaction read from a file is shown
    -- ("Haskoin.Wallet.Database.Rival"), and never stored.
    txInfoRivals :: ![Rival]
  }

deriving instance Eq (TxInfo n)

deriving instance Show (TxInfo n)

-- | How a pending transaction holds a coin against the others
data CoinHold
  = -- | It spends the coin ('Haskoin.Wallet.Database.PendingTx.pendingInputs')
    SpendsCoin
  | -- | It replaces the payment the coin comes from, so the coin goes once
    -- it is sent ('Haskoin.Wallet.Database.PendingTx.replacedOutpoints')
    ReplacesItsPayment
  deriving (Eq, Show)

-- | A pending transaction of the wallet that holds a coin which a
-- transaction in preparation spends too. The network keeps one
-- transaction for a coin, so one of the two never confirms: the user
-- reads this before signing or sending a file.
--
-- A transaction that the wallet holds has no rival: it holds its coins
-- against every other one. A rival is of a file that the wallet does not
-- hold, which signtx and broadcast take all the same
-- ("Haskoin.Wallet.Database.Rival").
data Rival = Rival
  { -- | The coin that both hold
    rivalCoin :: !OutPoint,
    -- | Whether the coin is one of the wallet, which coins lists and a
    -- short id names. A coin from outside, which a sweep spends, is named
    -- in full.
    rivalCoinInWallet :: !Bool,
    -- | The pending transaction, by the hash that pendingtxs shows for it
    rivalTx :: !TxHash,
    -- | Its portfolio, when that is another one than the portfolio of the
    -- view: pendingtxs of the active portfolio does not list it
    rivalPortfolio :: !(Maybe PortfolioRef),
    -- | How it holds the coin
    rivalHold :: !CoinHold,
    -- | Whether it was sent: the network may have it
    rivalSent :: !Bool
  }
  deriving (Eq, Show)

-- | An output of a transaction in preparation that pays an address of the
-- portfolio past the gap: a wallet recovered from the mnemonic stops
-- looking along a chain after the gap of addresses with no transaction,
-- so it never asks about this address, and does not show what the output
-- pays. The funds are not lost, since the key is the wallet's: a scan
-- with a larger gap finds them.
--
-- "Haskoin.Wallet.Database.PastGap" says which outputs are past the gap,
-- and on which computers hw can tell.
data PastGap = PastGap
  { -- | The path of the address paid
    pastGapPath :: !PoolPath,
    -- | The last address before it on its chain that a recovery reaches,
    -- as a path below the key of the account: one in use, or one that a
    -- pending transaction or this one pays. None when the recovery
    -- reaches no address of the chain in use.
    pastGapAfter :: !(Maybe SoftPath),
    -- | The gap that the recovery was counted with: the one of the
    -- configuration of this computer
    pastGapSize :: !Natural
  }
  deriving (Eq, Show)

-- | The tags a transaction shows: its own, and those of the addresses of
-- the portfolio it spends from or pays.
--
-- The two are kept apart because they say different things. A tag of the
-- transaction says what the payment is, such as rent. A tag of an address
-- says which group its coins belong to, such as kyc. The short views show
-- the tags of the transaction alone, and the verbose view shows both: a
-- transaction with five addresses would otherwise fill its line with
-- their tags.
--
-- A listing asked to keep the transactions at tagged addresses
-- (--address-tag) is the exception. Its short views then show, beside
-- each address, the tags that were asked for and nothing else, so that
-- the reader sees why each transaction is listed.
data TxTags n = TxTags
  { -- | The tags of the transaction, in the order of the alphabet
    txOwnTags :: ![ShownTag],
    -- | The tags of the addresses of the portfolio the transaction spends
    -- from or pays, those that have some, by address
    txAddressTags :: !(Map (Address n) [ShownTag]),
    -- | The tags of addresses the listing was asked to keep, which its
    -- short views show beside the addresses that have them. None outside
    -- such a listing.
    txKeptAddressTags :: ![Tag]
  }
  deriving (Eq, Show)

-- | A transaction without any tag: one the wallet does not hold, or one
-- nothing is tagged in
noTxTags :: TxTags n
noTxTags = TxTags [] Map.empty []

-- | The tags of an address of a transaction that its short views show:
-- those the listing was asked to keep, among the tags of the address
keptTagsAt :: TxInfo n -> Address n -> [ShownTag]
keptTagsAt info addr =
  [ shown
  | shown <- Map.findWithDefault [] addr (txAddressTags tags),
    shownTag shown `elem` txKeptAddressTags tags
  ]
  where
    tags = txInfoTags info

-- | The tags of a contact of a transaction that its short views show:
-- those the listing was asked to keep, among the tags of the contact.
-- --address-tag keeps the transactions at the contacts of a tag as well
-- as those at the tagged addresses of the portfolio, and the reader
-- sees beside each which tag put the transaction in the listing.
keptContactTags :: TxInfo n -> Contact -> [ShownTag]
keptContactTags info contact =
  [shown | shown <- contactTags contact, shownTag shown `elem` txKeptAddressTags (txInfoTags info)]

-- | An address of another portfolio of the database, in a transaction as
-- a portfolio sees it. It says which portfolio holds the address, where
-- the address is there, and the label it has there. The summary of the
-- transaction counts it among the addresses of others, since its coins
-- are not of the portfolio of the summary. The views still name it as an
-- address of the wallet, with its portfolio, as in bip84\/0\/5 of
-- portfolio1.
data HeldElsewhere = HeldElsewhere
  { elsewherePortfolio :: !PortfolioRef,
    -- | The kind of its account there, and its path below the key of
    -- that account
    elsewherePath :: !PoolPath,
    elsewhereLabel :: !Text
  }
  deriving (Eq, Show)

-- | Whether a transaction is in preparation: the wallet holds it as
-- pending, or read it from a file, and no sync has seen it on the network
-- yet. The user may still sign it or send it, so its views show all of
-- it: every input with its value and every output. Once on the chain it
-- is history, and the views keep to what it did to the portfolio.
txInPreparation :: TxInfo n -> Bool
txInPreparation info =
  case txInfoStatus info of
    OnChain _ -> False
    Pending _ -> True

-- | The time a transaction shows: the time the store gives it
-- ('chainTime'), for one on the chain, or when the wallet started holding
-- it, for one in preparation. None when hw does not know it, as for a
-- transaction read from a file.
txTime :: TxInfo n -> Maybe UTCTime
txTime info = case txInfoStatus info of
  OnChain status -> chainTime status
  Pending status -> pendingCreated status

-- | Whether a transaction was replaced or dropped from the network. Only
-- one on the chain can be: one in preparation is not out yet.
txInfoDead :: TxInfo n -> Bool
txInfoDead info =
  case txInfoStatus info of
    OnChain status -> chainDead status
    Pending _ -> False

-- | A transaction as txs lists it, with the balance of the portfolio on
-- the network after it. A dead transaction has none: the balance leaves
-- it out.
data ListedTx n = ListedTx
  { listedTxInfo :: !(TxInfo n),
    listedTxBalance :: !(Maybe Integer)
  }
  deriving (Eq, Show)

-- | Where txs goes on: after a transaction, by where it stands in txs
-- and by its id, and with the balance the next row starts from. In the
-- usual order, the next row is the transaction before it on the chain, so
-- the balance is the one before the transaction of the cursor. In the
-- reverse order, the next row is the transaction after it on the chain,
-- so the balance is the one after the transaction of the cursor. A cursor
-- made for one order is of no use in the other.
data TxsCursor = TxsCursor
  { -- | Where the transaction stands, as its row keeps it
    -- ('standingBytes')
    txsCursorStanding :: !BS.ByteString,
    txsCursorTxid :: !TxHash,
    txsCursorBalance :: !Integer
  }
  deriving (Eq, Show)

{- The order of txs -}

-- | Where a transaction stands in txs.
--
-- = The order of the chain
--
-- txs lists the transactions in the order of the chain, the newest
-- first. The unconfirmed ones come first. The confirmed ones follow, by
-- the height of their block and by their turn in it. The balance of the
-- portfolio changed in that order, so the balance txs shows after each
-- transaction is one the portfolio held. That balance is also final.
-- Once a transaction is confirmed, the balance beside it changes only if
-- the chain is reorganised, or if a sync finds an older transaction of
-- the pool at an address generated since.
--
-- The time shown cannot give that order. A confirmed transaction has the
-- time of its block, and a block may be dated before the block under it.
-- Of 4000 blocks of Bitcoin looked at in November 2026, 127 were, by a
-- minute or two. Of 2000 blocks of testnet4, 372 were, by an hour. Listed
-- by time, a payment that spends a coin received one block earlier could
-- come below it, with a balance under zero beside it. So the times of txs
-- sometimes run a little out of order, and the confirmations never do.
--
-- = Inside a block
--
-- A block of Bitcoin keeps a transaction after the ones it spends from,
-- so the position in the block is the turn. A block of Bitcoin Cash is
-- sorted by transaction id, and may put a transaction before one it
-- spends from. Such a transaction takes its turn right after that one
-- instead ('blockStandings'). No other transaction moves.
--
-- = Dead transactions
--
-- A dead transaction has no place in the chain. It stays where txs listed
-- it when the wallet last saw it alive. One that was confirmed, and that
-- a reorganisation left out, keeps the place of its block. One that was
-- in the mempool stands above the blocks the wallet knew then, and below
-- the ones that came later. So it goes down the list as blocks come, like
-- any other, and a block that confirmed another transaction in its place
-- comes above it. Kept at the place it had in the mempool, it would stay
-- above every confirmed transaction for good.
--
-- A payment of the pool that the store stopped listing while it was in
-- the mempool is not dead when the network may still take it. The sync
-- takes its summary out of the history and makes the payment pending
-- again ('Haskoin.Wallet.Database.PendingTx.pendingAgain'). The store
-- that lists it again gives it the standing of a new transaction.
data Standing
  = -- | Unconfirmed: live and in the mempool. These come first, the
    -- newest first, each above the ones it spends from
    -- ('unconfirmedOrder'). They are few, and are sorted when they are
    -- read, so they all keep this one standing.
    InMempool
  | -- | Confirmed, at the height of its block. Its turn in the block
    -- follows, in two numbers. The first is the position in the block
    -- that the transaction comes after: its own, unless the block puts
    -- it before a transaction it spends from. The second is how many
    -- steps after that position it comes: 0 at its own.
    InBlock !BlockHeight !Word32 !Word32
  | -- | Dead in the mempool: the height the pool had reached when its
    -- transaction was last seen alive, and the time of the transaction.
    -- It comes above the transactions confirmed at that height. The dead
    -- ones of one height come the newest first. A transaction that dies
    -- once confirmed has no such standing: it keeps the one of its block.
    DiedAt !BlockHeight !UTCTime
  deriving (Eq, Show)

-- | A standing as a row keeps it: bytes that sort in the order of txs,
-- the first listed first. The unconfirmed ones have one byte, which
-- sorts before every other standing. The others start with their height,
-- the highest first. At one height the dead ones come first, the newest
-- first, then the confirmed ones, the last turn first. Two rows of the
-- same standing go by their ids.
standingBytes :: Standing -> BS.ByteString
standingBytes standing = runPut $ case standing of
  InMempool -> byte 0
  DiedAt height time -> do
    byte 1
    putBE @Word32 (maxBound - height)
    byte 0
    putBE @Word64 (maxBound - floor (utcTimeToPOSIXSeconds time))
  InBlock height position step -> do
    byte 1
    putBE @Word32 (maxBound - height)
    byte 1
    putBE @Word32 (maxBound - position)
    putBE @Word32 (maxBound - step)
  where
    byte = Bytes.put @Word8

-- | The standing of every unconfirmed transaction, as a row keeps it
mempoolStanding :: BS.ByteString
mempoolStanding = standingBytes InMempool

-- | The standing a summary takes when it is stored at a block reference:
-- unconfirmed in the mempool, or at its own position in its block. The
-- position is its turn unless the block puts it before a transaction it
-- spends from. Only 'orderBlock' can tell, since it reads the other
-- transactions of the block, and it then gives the turn.
refStanding :: Store.BlockRef -> Standing
refStanding (Store.MemRef _) = InMempool
refStanding (Store.BlockRef height position) = InBlock height position 0

-- | The reference where the blocks start, in the order the store encodes
-- references in: every reference of the mempool sorts before it, and
-- every reference of a block from it on
firstBlockRef :: BS.ByteString
firstBlockRef = encodeSerial (Store.BlockRef maxBound maxBound)

-- | The rows in the order given, except that a row that spends from a
-- later one moves down, to right after the last row it spends from. No
-- other row moves. Each row has a key, and names the keys of the rows it
-- spends from. A key of no row given is left out.
--
-- This is the order a running balance needs. No row comes before one it
-- spends from, so the amounts added up in this order never spend a coin
-- before it is paid.
spendersLast :: (Ord k) => (a -> k) -> (a -> [k]) -> [a] -> [a]
spendersLast keyOf spentBy rows = go Set.empty rows
  where
    given = Set.fromList (keyOf <$> rows)
    -- Whether every row it spends from has had its turn
    ready placed row = all (`Set.member` placed) (filter (`Set.member` given) (spentBy row))
    go _ [] = []
    go placed waiting =
      case break (ready placed) waiting of
        (held, next : rest) -> next : go (Set.insert (keyOf next) placed) (held <> rest)
        -- Rows that spend from each other in a circle, which transactions
        -- cannot do, stay as they are
        (held, []) -> held

-- | The standings of the transactions of a pool confirmed in one block,
-- at its height. Each transaction is given with its id, its position in
-- the block, and the ids of the transactions it spends from. They take
-- their turns in the order of their positions, except that one the block
-- puts before a transaction it spends from comes right after it
-- ('spendersLast').
--
-- A turn is written so that a transaction at its own position needs no
-- other transaction to tell it: its position, and 0 steps after it. So a
-- summary can be stored with its standing before the rest of its block is
-- known ('refStanding'). A transaction that moved takes the position it
-- comes after, and one step more than the turn before it.
blockStandings :: BlockHeight -> [(TxHash, Word32, [TxHash])] -> [(TxHash, Standing)]
blockStandings height inBlock = snd (mapAccumL turn Nothing inTurn)
  where
    inTurn = spendersLast (\(tid, _, _) -> tid) (\(_, _, spent) -> spent) (sortOn (\(_, position, _) -> position) inBlock)
    -- The turn of a transaction, from the turn before it
    turn before (tid, position, _) =
      let (after, step) = case before of
            Just (reached, steps) | position <= reached -> (reached, steps + 1)
            _ -> (position, 0)
       in (Just (after, step), (tid, InBlock height after step))

-- | The id of the transaction, when it has one: a transaction in
-- preparation has none until it is signed
txInfoHash :: TxInfo n -> Maybe TxHash
txInfoHash info =
  case txInfoStatus info of
    OnChain status -> Just (chainTxid status)
    Pending status -> pendingTxid status

{- JSON -}

-- The summary, the status and the label are written as one flat object, the
-- same for a transaction on the chain and one in preparation, and addresses
-- are written as the text of the network. An address of the portfolio is
-- written with its path below the key of its account and the type of that
-- account (the type t'PoolPath').

instance Json.ToJSON MyOutputs where
  toJSON (MyOutputs v p l) =
    object
      [ "value" .= v,
        "path" .= pathInAccount p,
        "type" .= pathKind p,
        "label" .= l
      ]

instance Json.FromJSON MyOutputs where
  parseJSON =
    withObject "MyOutputs" $ \o ->
      MyOutputs
        <$> o .: "value"
        <*> parseJSON (Json.Object o)
        <*> o .: "label"

instance Json.ToJSON MyInputs where
  toJSON (MyInputs v p l outpoints) =
    object
      [ "value" .= v,
        "path" .= pathInAccount p,
        "type" .= pathKind p,
        "label" .= l,
        "outpoints" .= outpoints
      ]

instance Json.FromJSON MyInputs where
  parseJSON =
    withObject "MyInputs" $ \o ->
      MyInputs
        <$> o .: "value"
        <*> parseJSON (Json.Object o)
        <*> o .: "label"
        <*> o .: "outpoints"

-- | An address of another portfolio is written with the indexes of its
-- wallet and of its portfolio, then its path and its label as an address
-- of the portfolio is
instance Json.ToJSON HeldElsewhere where
  toJSON (HeldElsewhere ref p l) =
    object $
      portfolioRefPairs ref
        <> [ "path" .= pathInAccount p,
             "type" .= pathKind p,
             "label" .= l
           ]

instance Json.FromJSON HeldElsewhere where
  parseJSON =
    withObject "HeldElsewhere" $ \o ->
      HeldElsewhere
        <$> parsePortfolioRef o
        <*> parseJSON (Json.Object o)
        <*> o .: "label"

-- | An output past the gap is written with its path and the type of its
-- account, as an address of the portfolio is, then the path of the last
-- address in use before it, or null, and the gap
instance Json.ToJSON PastGap where
  toJSON (PastGap p after gap) =
    object
      [ "path" .= pathInAccount p,
        "type" .= pathKind p,
        "after" .= after,
        "gap" .= gap
      ]

instance Json.FromJSON PastGap where
  parseJSON =
    withObject "PastGap" $ \o ->
      PastGap
        <$> parseJSON (Json.Object o)
        <*> o .: "after"
        <*> o .: "gap"

-- | A rival is written with the coin, whether the wallet has it, the hash
-- of the pending transaction and its portfolio, or null for the portfolio
-- of the view, how that transaction holds the coin (\"spends\" or
-- \"replaces\"), and whether it was sent
instance Json.ToJSON Rival where
  toJSON rival =
    object
      [ "coin" .= rivalCoin rival,
        "inwallet" .= rivalCoinInWallet rival,
        "pending" .= rivalTx rival,
        "portfolio" .= (object . portfolioRefPairs <$> rivalPortfolio rival),
        "hold" .= holdWord (rivalHold rival),
        "sent" .= rivalSent rival
      ]
    where
      holdWord :: CoinHold -> Text
      holdWord SpendsCoin = "spends"
      holdWord ReplacesItsPayment = "replaces"

instance Json.FromJSON Rival where
  parseJSON =
    withObject "Rival" $ \o ->
      Rival
        <$> o .: "coin"
        <*> o .: "inwallet"
        <*> o .: "pending"
        <*> (traverse (withObject "PortfolioRef" parsePortfolioRef) =<< o .:? "portfolio")
        <*> (holdOf =<< o .: "hold")
        <*> o .: "sent"
    where
      holdOf :: Text -> Parser CoinHold
      holdOf "spends" = return SpendsCoin
      holdOf "replaces" = return ReplacesItsPayment
      holdOf other = fail ("Not a hold of a coin: " <> cs other)

instance (HwNetwork n) => Json.ToJSON (TxSummary n) where
  toJSON = object . summaryPairs

instance (HwNetwork n) => Json.FromJSON (TxSummary n) where
  parseJSON = withObject "TxSummary" summaryParser

instance (HwNetwork n) => Json.ToJSON (TxInfo n) where
  toJSON = object . txInfoPairs

instance (HwNetwork n) => Json.FromJSON (TxInfo n) where
  parseJSON =
    withObject "TxInfo" $ \o ->
      TxInfo
        <$> summaryParser o
        <*> statusParser o
        <*> o .:? "label" .!= ""
        <*> (maybe (return Map.empty) parseTxidLabels =<< o .:? "inputlabels")
        <*> (maybe (return Map.empty) mapTextAddr =<< o .:? "otherportfolios")
        <*> ( TxTags
                <$> o .:? "tags" .!= []
                <*> (maybe (return Map.empty) mapTextAddr =<< o .:? "addresstags")
                <*> o .:? "keptaddresstags" .!= []
            )
        <*> (maybe (return Map.empty) mapTextAddr =<< o .:? "contacts")
        <*> o .:? "pastgap" .!= []
        <*> o .:? "rivals" .!= []

-- | The balance joins the keys of the transaction, in the same flat object
instance (HwNetwork n) => Json.ToJSON (ListedTx n) where
  toJSON (ListedTx info balance) =
    object $ txInfoPairs info <> ["balance" .= balance]

instance (HwNetwork n) => Json.FromJSON (ListedTx n) where
  parseJSON value =
    ListedTx
      <$> parseJSON value
      <*> withObject "ListedTx" (.: "balance") value

-- | The keys of a transaction as hw reports it. The network and the types
-- of the portfolio's addresses it involves are written beside the
-- summary, which they follow from: the reader need not work them out, and
-- they are not read back. The addresses another portfolio of the database
-- holds are under "otherportfolios", by address. They stay among
-- "otheroutputs" and "otherinputs" too, which hold their values: a script
-- that reads those keys alone finds what it found before.
--
-- The tags of the transaction are under "tags", each with its name and
-- its colour. The tags of its addresses are under "addresstags", by
-- address, for the addresses that have some. "keptaddresstags" names the
-- tags of addresses a listing was asked to keep.
--
-- The addresses that are contacts of the address book are under
-- "contacts", by address, each with its label and its tags. They stay
-- among "otheroutputs" and "otherinputs" too, as the addresses of other
-- portfolios do.
--
-- The outputs of the portfolio that a recovery from the mnemonic would
-- not find are under "pastgap" (the type t'PastGap'): none for a
-- transaction on the chain, and none on a computer that never synced.
-- Only the answers that show a transaction before it is sent look for
-- them ('Haskoin.Wallet.Database.PastGap.fillPastGap'): show, signtx,
-- signsweep, importtx and the commands that prepare. Every other answer
-- has an empty list there, as pendingtxs and the answer of a sending.
--
-- The pending transactions of the wallet that hold a coin the
-- transaction spends are under "rivals" (the type t'Rival'): none but
-- for a transaction read from a file.
txInfoPairs :: forall n. (HwNetwork n) => TxInfo n -> [Pair]
txInfoPairs (TxInfo summary status label inputs elsewhere tags contacts pastGap rivals) =
  ["network" .= (network @n).name, "types" .= summaryKinds summary]
    <> summaryPairs summary
    <> statusPairs status
    <> [ "label" .= label,
         "inputlabels" .= txidLabelsJson inputs,
         "otherportfolios" .= mapAddrText elsewhere,
         "tags" .= txOwnTags tags,
         "addresstags" .= mapAddrText (txAddressTags tags),
         "keptaddresstags" .= txKeptAddressTags tags,
         "contacts" .= mapAddrText contacts,
         "pastgap" .= pastGap,
         "rivals" .= rivals
       ]

-- | The fields of a summary in JSON, which 'txInfoPairs' writes among
-- those of the transaction. \"myoutputs\" and \"otheroutputs\" give one
-- amount for an address, its total. \"repeatedoutputs\" gives what each
-- output pays, in the order of the transaction, for an address that
-- several outputs pay: a script that reads the first two keys alone finds
-- what it found before.
summaryPairs :: (HwNetwork n) => TxSummary n -> [Pair]
summaryPairs s =
  [ "type" .= summaryType s,
    "amount" .= summaryAmount s,
    "myoutputs" .= mapAddrText (summaryMyOutputs s),
    "otheroutputs" .= mapAddrText (summaryOtherOutputs s),
    "repeatedoutputs" .= mapAddrText (summaryRepeatedOutputs s),
    "nonstdoutputs" .= summaryNonStdOutputs s,
    "myinputs" .= mapAddrText (summaryMyInputs s),
    "otherinputs" .= mapAddrText (summaryOtherInputs s),
    "nonstdinputs" .= summaryNonStdInputs s,
    "size" .= summarySize s,
    "locktime" .= summaryLockTime s,
    "version" .= summaryVersion s,
    "sequences" .= summarySequences s,
    "fee" .= summaryFee s,
    "feebyte" .= summaryFeeRate s,
    "changeinfee" .= summaryChangeInFee s
  ]

-- | A summary read from the fields 'summaryPairs' writes. One without
-- \"repeatedoutputs\" has no address that several outputs pay.
summaryParser :: (HwNetwork n) => Json.Object -> Parser (TxSummary n)
summaryParser o =
  TxSummary
    <$> o .: "type"
    <*> o .: "amount"
    <*> o .: "fee"
    <*> o .:? "changeinfee"
    <*> o .: "size"
    <*> o .: "locktime"
    <*> o .: "version"
    <*> o .: "sequences"
    <*> (mapTextAddr =<< o .: "myoutputs")
    <*> (mapTextAddr =<< o .: "otheroutputs")
    <*> (maybe (return Map.empty) mapTextAddr =<< o .:? "repeatedoutputs")
    <*> o .: "nonstdoutputs"
    <*> (mapTextAddr =<< o .: "myinputs")
    <*> (mapTextAddr =<< o .: "otherinputs")
    <*> o .: "nonstdinputs"

-- | The keys of a status. A transaction in preparation is written with the
-- block, confirmations and dead flag of one that is nowhere yet, and with
-- no transaction that replaced it, so that every transaction has the same
-- keys.
statusPairs :: TxStatus -> [Pair]
statusPairs (OnChain status) =
  [ "txid" .= chainTxid status,
    "block" .= chainBlock status,
    "time" .= (jsonTime <$> chainTime status),
    "confirmations" .= chainConfirmations status,
    "dead" .= chainDead status,
    "replacedby" .= chainReplacedBy status,
    "pending" .= Json.Null
  ]
statusPairs (Pending status) =
  [ "txid" .= pendingTxid status,
    "block" .= Store.MemRef 0,
    "time" .= Json.Null,
    "confirmations" .= (0 :: Natural),
    "dead" .= False,
    "replacedby" .= ([] :: [TxHash]),
    "pending"
      .= object
        [ "nosighash" .= pendingNosigHash status,
          "signed" .= pendingSigned status,
          "online" .= pendingOnline status,
          "conflicted" .= pendingConflicted status,
          "created" .= (jsonTime <$> pendingCreated status),
          "replaces" .= pendingReplaces status
        ]
  ]

-- | Where a transaction stands, read from its JSON fields: in preparation
-- when it has the field "pending", else on the chain
statusParser :: Json.Object -> Parser TxStatus
statusParser o = do
  pendingM <- o .:? "pending"
  case pendingM of
    Just p ->
      fmap Pending $
        PendingStatus
          <$> p .: "nosighash"
          <*> o .:? "txid"
          <*> p .: "online"
          <*> p .:? "conflicted" .!= False
          <*> p .:? "created"
          <*> p .:? "replaces" .!= []
    Nothing ->
      fmap OnChain $
        ChainStatus
          <$> o .: "txid"
          <*> o .: "block"
          <*> o .:? "time"
          <*> o .:? "confirmations" .!= 0
          <*> o .:? "dead" .!= False
          <*> o .:? "replacedby" .!= []

{- From the store's transactions -}

-- | The summary of a transaction the store reports, for a pool whose
-- addresses are given with their paths: those of every account of the
-- portfolio on the network.
storeSummary :: Map (Address n) PoolPath -> Store.Transaction n -> TxSummary n
storeSummary walletAddrs sTx =
  TxSummary
    { summaryType = txType (paysPortfolio myOutputs) amount fee,
      summaryAmount = amount,
      summaryFee = fee,
      summaryChangeInFee = Nothing,
      summarySize = size,
      summaryLockTime = sTx.locktime.get,
      summaryVersion = sTx.version,
      summarySequences = (.sequence.get) <$> sTx.inputs,
      summaryMyOutputs = myOutputs,
      summaryOtherOutputs = outputs `Map.difference` walletAddrs,
      summaryRepeatedOutputs = repeated,
      summaryNonStdOutputs = nonStdOut,
      summaryMyInputs = myInputs,
      summaryOtherInputs = Map.map fst (inputs `Map.difference` walletAddrs),
      summaryNonStdInputs = nonStdIn
    }
  where
    size = storeTxSize sTx
    fee = fromIntegral sTx.fee.get :: Natural
    ((outputs, repeated), nonStdOut) = outputAddressMap sTx.outputs
    (inputs, nonStdIn) = inputAddressMap sTx.inputs
    myOutputs = Map.intersectionWith (\v path -> MyOutputs v path "") outputs walletAddrs
    myInputs = Map.intersectionWith (\(v, spent) path -> MyInputs v path "" spent) inputs walletAddrs
    amount =
      toInteger (sum $ myOutputsValue <$> Map.elems myOutputs)
        - toInteger (sum $ myInputsValue <$> Map.elems myInputs)

-- | The value paid to each address of the network, with what each output
-- pays an address that several pay ('paidByAddress'), and the outputs that
-- pay no address.
outputAddressMap :: [Store.StoreOutput n] -> ((Map (Address n) Natural, Map (Address n) [Natural]), [Store.StoreOutput n])
outputAddressMap outs =
  (paidByAddress rs, ls)
  where
    (ls, rs) = partitionEithers $ f <$> outs
    f (Store.StoreOutput v _ _ (Just a)) = Right (a, fromIntegral v.get)
    f out = Left out

-- | The value spent by each address of the network with the coins it
-- spends, in the order of the inputs, and the inputs that spend no
-- address
inputAddressMap :: [Store.StoreInput n] -> (Map (Address n) (Natural, [OutPoint]), [Store.StoreInput n])
inputAddressMap ins =
  (Map.map inOrder (Map.fromListWith addEarlier rs), ls)
  where
    (ls, rs) = partitionEithers $ f <$> ins
    f (Store.StoreInput outpoint _ _ _ v _ (Just a)) = Right (a, (fromIntegral v.get, [outpoint]))
    f input = Left input
    -- The coins of an address gather newest first, each in front, and
    -- are turned around once: appending each would take the square of
    -- their number
    addEarlier (v2, later) (v1, earlier) = (v1 + v2, later <> earlier)
    inOrder (v, outpoints) = (v, reverse outpoints)

{- Summaries in the database -}

-- | The block of every live transaction summary of a pool, by
-- transaction id. The dead ones are left out: the sync treats them as
-- unknown, so that a transaction the store lists again is fetched and comes
-- back to life.
txInfoBlockRefs ::
  (MonadUnliftIO m) => Pool n -> ExceptT String (DB m) (Map TxHash Store.BlockRef)
txInfoBlockRefs pool = do
  rows <-
    lift . select . from $ \t -> do
      where_ $
        ofPool pool t
          &&. t ^. DBTxInfoDead ==. val False
      return (t ^. DBTxInfoTxid, t ^. DBTxInfoBlockRef)
  entries <- forM rows $ \(Value tidBytes, Value refBytes) -> do
    tid <- liftEither $ bytesToHash tidBytes
    ref <- liftEither $ decodeSerial refBytes
    return (tid, ref)
  return $ Map.fromList entries

-- | The summaries of a pool, in a query: those of its portfolio on its
-- network
ofPool :: Pool n -> SqlExpr (Entity DBTxInfo) -> SqlExpr (E.Value Bool)
ofPool pool t =
  t ^. DBTxInfoPortfolio ==. val pool.poolPortfolio
    &&. t ^. DBTxInfoNetwork ==. val (poolNetworkName pool)

-- | The key of the summary of a transaction of a pool
txInfoKey :: Pool n -> TxHash -> P.Key DBTxInfo
txInfoKey pool tid = DBTxInfoKey pool.poolPortfolio (poolNetworkName pool) (hashBytes tid)

-- | The ids of the live summaries of a pool, whatever else their rows
-- hold. A full sync goes by these alone: it rewrites the rows, so one that
-- does not read must not stop it.
liveTxids :: (MonadUnliftIO m) => Pool n -> ExceptT String (DB m) (Set TxHash)
liveTxids pool = do
  rows <-
    lift . select . from $ \t -> do
      where_ $
        ofPool pool t
          &&. t ^. DBTxInfoDead ==. val False
      return (t ^. DBTxInfoTxid)
  Set.fromList <$> liftEither (mapM (bytesToHash . unValue) rows)

-- | The transactions, among those given, whose summary the pool holds
-- dead: the pool had each of them from the store, and a sync then found
-- that the store no longer had it, or had it dropped. A transaction the
-- pool has no summary of is not among them, since the pool knows nothing
-- of it.
deadAmong :: (MonadUnliftIO m) => Pool n -> [TxHash] -> DB m (Set TxHash)
deadAmong pool tids = Set.fromList <$> filterM held tids
  where
    held tid = maybe False dBTxInfoDead <$> P.get (txInfoKey pool tid)

-- | Whether a summary is of an unconfirmed transaction, live and in the
-- mempool. The index on the block references finds them: a reference of
-- the mempool sorts before every reference of a block.
summaryUnconfirmed :: SqlExpr (Entity DBTxInfo) -> SqlExpr (E.Value Bool)
summaryUnconfirmed t =
  t ^. DBTxInfoBlockRef <. val firstBlockRef
    &&. t ^. DBTxInfoDead ==. val False

-- | The live transactions of the pool in the mempool, with their
-- summaries, by their ids, up to the count, or all of them
mempoolSummaries :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Maybe Natural -> ExceptT String (DB m) [(TxHash, TxSummary n)]
mempoolSummaries pool countM = do
  rows <-
    lift . select . from $ \t -> do
      where_ $ ofPool pool t &&. summaryUnconfirmed t
      orderBy [asc (t ^. DBTxInfoTxid)]
      forM_ countM $ limit . rowLimit
      return (t ^. DBTxInfoTxid, t ^. DBTxInfoBlob)
  forM rows $ \(Value tidBytes, Value blob) -> do
    tid <- liftEither $ bytesToHash tidBytes
    summary <- liftEither $ decodeSummary pool.poolNetwork tid blob
    return (tid, summary)

-- | The addresses of the pool that its live transactions in the mempool
-- spend from or pay, as their summaries name them. An incremental sync
-- looks at these addresses whatever their balance
-- ('Haskoin.Wallet.Sync.balancesToLookAt'). A replacement can leave the
-- balance of an address exactly as it was. It does so when it pays the
-- address what the transaction it replaces paid, or spends the same coin
-- from it. The balance then cannot tell the sync that the transaction
-- changed.
mempoolAddresses :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT String (DB m) (Set (Address n))
mempoolAddresses pool = do
  inMempool <- mempoolSummaries pool Nothing
  return $ Set.fromList $ concatMap (summaryAddresses . snd) inMempool

-- | The addresses of the portfolio that a transaction spends from or pays
summaryAddresses :: TxSummary n -> [Address n]
summaryAddresses summary = Map.keys (summaryMyInputs summary) <> Map.keys (summaryMyOutputs summary)

-- | The stored summary of a live transaction of the pool, with its
-- block; nothing when the sync has not stored it or found it dead
liveSummary ::
  (MonadUnliftIO m, HwNetwork n) => Pool n -> TxHash -> ExceptT String (DB m) (Maybe (Store.BlockRef, TxSummary n))
liveSummary pool tid = do
  rowM <- lift $ P.get (txInfoKey pool tid)
  forM (mfilter (not . dBTxInfoDead) rowM) $ \row -> do
    ref <- liftEither $ decodeSerial (dBTxInfoBlockRef row)
    summary <- liftEither $ decodeSummary pool.poolNetwork tid (dBTxInfoBlob row)
    return (ref, summary)

-- | The stored summaries of a live transaction, one for each portfolio
-- the sync has stored it for on the network, each with its block: none
-- when the sync has stored it for no portfolio, or found it dead for
-- each. A transaction from before the fork of Bitcoin Cash has the same
-- id on both chains, so the summaries of the other network are left out.
--
-- The key of a summary starts with its portfolio and its network, and no
-- index starts with the txid: a query by the txid alone would read the
-- whole table, for every coin whose transaction
-- @trustedTx@ of "Haskoin.Wallet.Database.Coin" looks at. So
-- the query goes over the portfolios, a few rows, and looks up the
-- summary of each by its key ('liveSummariesQuery').
liveSummaries :: (MonadUnliftIO m, HwNetwork n) => Network n -> TxHash -> ExceptT String (DB m) [(Store.BlockRef, TxSummary n)]
liveSummaries net tid = do
  rows <- lift . select $ liveSummariesQuery net tid
  forM rows $ \(Value refBytes, Value blob) -> do
    ref <- liftEither $ decodeSerial refBytes
    summary <- liftEither $ decodeSummary net tid blob
    return (ref, summary)

-- | The query of 'liveSummaries': the block and the blob of the live
-- summary of the transaction in each portfolio on the network. It goes
-- over the portfolios, and looks up the summary of each by its key. The
-- cross join tells SQLite to take the portfolios first: an inner join
-- leaves it the order, and with no statistics of the tables it reads
-- every summary instead, then their portfolios.
liveSummariesQuery :: Network n -> TxHash -> SqlQuery (SqlExpr (E.Value BS.ByteString), SqlExpr (E.Value BS.ByteString))
liveSummariesQuery net tid =
  from $ \(p `CrossJoin` t) -> do
    where_ $
      t ^. DBTxInfoPortfolio ==. p ^. DBPortfolioId
        &&. t ^. DBTxInfoNetwork ==. val (cs net.name)
        &&. t ^. DBTxInfoTxid ==. val (hashBytes tid)
        &&. t ^. DBTxInfoDead ==. val False
    return (t ^. DBTxInfoBlockRef, t ^. DBTxInfoBlob)

-- | A summary as the database stores it
decodeSummary :: (HwNetwork n) => Network n -> TxHash -> BS.ByteString -> Either String (TxSummary n)
decodeSummary _ tid blob =
  maybeToEither ("The stored summary of transaction " <> cs (txHashToHex tid) <> " does not decode") $
    Json.decodeStrict blob

-- | Mark the summary of a transaction dead: the store no longer has it, or
-- reports it replaced or dropped. The summary stays, for the history, and
-- stays where txs listed it ('Standing'). One that was confirmed keeps
-- the standing of its block. One that was in the mempool stands at the
-- height given ('DiedAt'): the one the pool had reached when the
-- transaction was last seen alive, at the sync before this one. A summary
-- that is dead already stays where it first died.
--
-- The raw transaction the summary kept goes ('rawToKeep'). The sync marks
-- dead a payment that it does not make pending again
-- ('Haskoin.Wallet.Database.PendingTx.pendingAgain'), so nothing reads
-- that copy any more.
markTxInfoDead :: (MonadUnliftIO m) => Pool n -> BlockHeight -> TxHash -> DB m ()
markTxInfoDead pool lastSeenAlive tid = do
  let key = txInfoKey pool tid
  rowM <- P.get key
  forM_ (mfilter (not . dBTxInfoDead) rowM) $ \row -> do
    let diedInMempool = dBTxInfoStanding row == mempoolStanding
    P.update key $
      [DBTxInfoDead P.=. True, DBTxInfoRawTx P.=. Nothing]
        <> [DBTxInfoStanding P.=. standingBytes (DiedAt lastSeenAlive (dBTxInfoTime row)) | diedInMempool]

-- | Delete the summary of a transaction of the pool, with the rows of its
-- addresses: nothing of it stays in the history
deleteSummary :: (MonadUnliftIO m) => Pool n -> TxHash -> DB m ()
deleteSummary pool tid = do
  P.delete (txInfoKey pool tid)
  deleteTxAddresses pool tid

-- | Delete the dead summaries of the pool that do not read. The store
-- no longer lists their transactions, so nothing can write them again, and
-- one of them would stop txs for good: it refuses a row that does not read.
-- A full sync does this last, when every live summary has just been
-- written.
dropUnreadableDead :: (MonadUnliftIO m, HwNetwork n) => Pool n -> DB m ()
dropUnreadableDead pool = do
  rows <- P.selectList [DBTxInfoPortfolio P.==. pool.poolPortfolio, DBTxInfoNetwork P.==. poolNetworkName pool, DBTxInfoDead P.==. True] []
  forM_ rows $ \(Entity key row) ->
    when (isLeft (readable row)) $ do
      P.delete key
      -- The rows of its addresses go with it
      forM_ (bytesToHash (dBTxInfoTxid row)) (deleteTxAddresses pool)
  where
    readable row = do
      tid <- bytesToHash (dBTxInfoTxid row)
      _ <- decodeSerial (dBTxInfoBlockRef row) :: Either String Store.BlockRef
      decodeSummary pool.poolNetwork tid (dBTxInfoBlob row)

-- | The raw transaction the summary of a transaction keeps, given the
-- transaction as the store reports it: that of an unconfirmed payment of
-- the pool, one that spends a coin of the pool. No other summary keeps
-- one.
--
-- A node drops an unconfirmed transaction when its mempool is full, when
-- the transaction is too old, or when the node stops without saving its
-- mempool. The store then stops listing it, and hw can ask nobody for it
-- any more. Other nodes may still hold it, and it may still confirm. So
-- the wallet keeps a copy while the transaction can be dropped, for the
-- sync to send it again
-- ('Haskoin.Wallet.Database.PendingTx.pendingAgain').
--
-- A confirmed transaction is not dropped. A payment received is not the
-- wallet's to send again: the wallet holds no coin for it, and its payer
-- may have replaced it.
rawToKeep :: Store.BlockRef -> TxSummary n -> Tx n -> Maybe (Tx n)
rawToKeep (Store.MemRef _) summary tx | paysFrom summary = Just tx
rawToKeep _ _ _ = Nothing

-- | A payment of the pool as the sync last saw it on the network,
-- unconfirmed: what it reads of the summary to make the payment pending
-- again once the store stops listing it
data DroppedPayment n = DroppedPayment
  { -- | The transaction, signed, as the store reported it
    droppedTx :: !(Tx n),
    -- | Its summary, which has the paths of the addresses of the pool
    -- that it spends from and pays
    droppedSummary :: !(TxSummary n),
    -- | The time the store gave it: when the store first saw it
    droppedTime :: !UTCTime
  }

deriving instance Eq (DroppedPayment n)

deriving instance Show (DroppedPayment n)

-- | The payment of the pool that the live summary of a transaction keeps
-- the raw transaction of: nothing when the pool has no live summary of
-- it, or one without a raw transaction. Only the summary of an
-- unconfirmed payment of the pool keeps one ('rawToKeep').
droppedPayment :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxHash -> ExceptT String (DB m) (Maybe (DroppedPayment n))
droppedPayment pool tid = do
  rowM <- lift $ P.get (txInfoKey pool tid)
  fmap join . forM (mfilter (not . dBTxInfoDead) rowM) $ \row ->
    forM (dBTxInfoRawTx row) $ \raw -> liftEither $ do
      tx <- decodeTx raw
      summary <- decodeSummary pool.poolNetwork tid (dBTxInfoBlob row)
      return (DroppedPayment tx summary (dBTxInfoTime row))

-- | The time the store gives a transaction, in seconds since 1970
storeTime :: Word64 -> UTCTime
storeTime = posixSecondsToUTCTime . fromIntegral

-- | Store the summary of a live transaction of the pool at its block,
-- with the time the store gives it, or replace the one stored, which
-- brings a summary marked dead back. Returns whether the row changed.
--
-- The summary takes the standing of its block reference ('refStanding').
-- A live summary that stays at its block reference keeps the standing it
-- has: 'orderBlock' may have given it a turn after a transaction it
-- spends from, and a full sync, which writes every summary again, must
-- not count it as changed.
--
-- The addresses of the portfolio the summary spends from and pays are
-- written as rows too ('summaryAddressRows'), here and nowhere else. So
-- the rows always say what the summary says, and a full sync, which
-- writes every summary again, rebuilds them. txs reads them to keep the
-- transactions at tagged addresses. The addresses of others the summary
-- shows are written as rows the same way ('counterpartAddresses'), for
-- txs to keep the transactions at the tagged contacts of the address
-- book.
--
-- The row keeps the raw transaction given, or none: the sync gives the
-- one of an unconfirmed payment of the pool ('rawToKeep'). It is written
-- at every write, so the summary of a payment that confirmed keeps none.
repsertSummary ::
  (MonadUnliftIO m, HwNetwork n) => Pool n -> TxHash -> Store.BlockRef -> UTCTime -> TxSummary n -> Maybe (Tx n) -> DB m Bool
repsertSummary pool tid ref time summary rawM = do
  now <- liftIO getCurrentTime
  let key = txInfoKey pool tid
      row =
        DBTxInfo
          { dBTxInfoPortfolio = pool.poolPortfolio,
            dBTxInfoNetwork = poolNetworkName pool,
            dBTxInfoTxid = hashBytes tid,
            dBTxInfoBlockRef = encodeSerial ref,
            dBTxInfoStanding = standingBytes (refStanding ref),
            dBTxInfoTime = time,
            dBTxInfoAmount = fromInteger (summaryAmount summary),
            dBTxInfoBlob = Json.encodeStrict (toJSON summary),
            dBTxInfoDead = False,
            dBTxInfoCreated = now,
            dBTxInfoRawTx = encodeTx <$> rawM
          }
  writeTxAddresses pool tid =<< summaryAddressRows pool summary
  writeTxOtherAddresses pool tid (addrToText <$> counterpartAddresses summary)
  prevM <- P.get key
  case prevM of
    Just prev -> do
      let stays = not (dBTxInfoDead prev) && dBTxInfoBlockRef prev == dBTxInfoBlockRef row
          new =
            row
              { dBTxInfoCreated = dBTxInfoCreated prev,
                dBTxInfoStanding = if stays then dBTxInfoStanding prev else dBTxInfoStanding row
              }
      P.replace key new
      return (prev /= new)
    Nothing -> do
      P.insert_ row
      return True

-- | The addresses of others a transaction is about, as its views show
-- them: those it pays, and those it was paid from. They are the ones a
-- contact of the address book is looked for among ('fillContacts'), and
-- the ones txs --address-tag finds a tagged contact at.
--
-- A payment received leaves its other outputs out. They are the change
-- of the payer and what the payer paid to others in the same
-- transaction, which the views do not show: none of them is whom the
-- portfolio dealt with. A payout of an exchange pays hundreds of
-- strangers beside the portfolio, and each would otherwise take a row
-- of the database. Every other transaction counts the outputs to others
-- and the inputs of others alike.
counterpartAddresses :: TxSummary n -> [Address n]
counterpartAddresses summary = nubOrd (paid <> Map.keys (summaryOtherInputs summary))
  where
    paid = case summaryType summary of
      TxIncoming -> []
      _ -> Map.keys (summaryOtherOutputs summary)

-- | The addresses of the portfolio a summary spends from or pays, each by
-- its account, its chain and its index, as the rows of the addresses of
-- transactions keep them. The path of each address is in the summary, and
-- the type of that path names its account in the pool.
summaryAddressRows :: (MonadUnliftIO m) => Pool n -> TxSummary n -> DB m [(DBAccountId, Bool, Int)]
summaryAddressRows pool summary = do
  accounts <- poolAccounts pool
  let accountOf kind = listToMaybe [accId | (accId, acc) <- accounts, accountKind acc == kind]
      paths =
        (myOutputsPath <$> Map.elems (summaryMyOutputs summary))
          <> (myInputsPath <$> Map.elems (summaryMyInputs summary))
  return $
    nubOrd
      [ (accId, isInternal addrType, fromIntegral index)
      | path <- paths,
        Just accId <- [accountOf (pathKind path)],
        Just (addrType, index) <- [chainIndex (pathInAccount path)]
      ]

-- | Give the live transactions of the pool confirmed at a height their
-- turns in the block again ('blockStandings'), and write the standings
-- that changed. The sync calls this for the block of every confirmed
-- summary it stored. A summary is stored at its own position, and only
-- the other transactions of its block tell whether it spends from one
-- that the block puts after it. A transaction found later in a block,
-- at an address generated since, can also move the ones stored before.
--
-- The index by block reference finds the transactions of the block. One
-- that is alone in its block spends from no other there, so its summary
-- is not decoded.
orderBlock :: (MonadUnliftIO m, HwNetwork n) => Pool n -> BlockHeight -> ExceptT String (DB m) ()
orderBlock pool height = do
  rows <- map entityVal <$> lift (select (blockSummariesQuery pool height))
  let alone = length rows < 2
  inBlock <- forM rows $ \row -> do
    tid <- liftEither $ bytesToHash (dBTxInfoTxid row)
    ref <- liftEither $ decodeSerial (dBTxInfoBlockRef row)
    spent <-
      if alone
        then return []
        else spentTxids <$> liftEither (decodeSummary pool.poolNetwork tid (dBTxInfoBlob row))
    return (tid, blockPosition ref, spent)
  let stored = Map.fromList [(tid, dBTxInfoStanding row) | ((tid, _, _), row) <- zip inBlock rows]
  lift $ forM_ (blockStandings height inBlock) $ \(tid, standing) ->
    when (Map.lookup tid stored /= Just (standingBytes standing)) $
      P.update (txInfoKey pool tid) [DBTxInfoStanding P.=. standingBytes standing]
  where
    -- The query keeps the references of the block alone, which all have a
    -- position
    blockPosition (Store.BlockRef _ position) = position
    blockPosition (Store.MemRef _) = 0

-- | The query of 'orderBlock': the live summaries of the pool whose block
-- reference is of the block at the height. The store encodes the
-- references of one block together, the last position first.
blockSummariesQuery :: Pool n -> BlockHeight -> SqlQuery (SqlExpr (Entity DBTxInfo))
blockSummariesQuery pool height =
  from $ \t -> do
    where_ $
      ofPool pool t
        &&. t ^. DBTxInfoBlockRef >=. val (encodeSerial (Store.BlockRef height maxBound))
        &&. t ^. DBTxInfoBlockRef <=. val (encodeSerial (Store.BlockRef height 0))
        &&. t ^. DBTxInfoDead ==. val False
    return t

-- | The unconfirmed summaries given, each with its decoded summary, in
-- the order of txs: the newest first, by their references in the mempool,
-- which hold the time the store first saw each, and those of one second
-- by their ids. A transaction that would come below one it spends from
-- comes right above it instead ('spendersLast'). The store can see two
-- transactions in the same second. Two stores behind one address also do
-- not see a transaction at the same time, so a payment may be dated
-- before the one it spends from.
unconfirmedOrder :: [(DBTxInfo, TxSummary n)] -> [DBTxInfo]
unconfirmedOrder rows = reverse $ fst <$> spendersLast (dBTxInfoTxid . fst) spent oldestFirst
  where
    -- The store encodes the references of the mempool the newest first
    oldestFirst = sortOn (\(row, _) -> (Down (dBTxInfoBlockRef row), Down (dBTxInfoTxid row))) rows
    spent (_, summary) = hashBytes <$> spentTxids summary

-- | The summaries of the unconfirmed transactions of the pool, the first
-- part of txs, in their order ('unconfirmedOrder'). The index on the
-- block references finds them. They are few, so they are read whole and
-- sorted here: what each spends from is in its summary.
unconfirmedSummaryRows :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT String (DB m) [DBTxInfo]
unconfirmedSummaryRows pool = do
  rows <- map entityVal <$> lift (select (unconfirmedSummariesQuery pool))
  decoded <- forM rows $ \row -> do
    tid <- liftEither $ bytesToHash (dBTxInfoTxid row)
    summary <- liftEither $ decodeSummary pool.poolNetwork tid (dBTxInfoBlob row)
    return (row, summary)
  return $ unconfirmedOrder decoded

-- | The query of 'unconfirmedSummaryRows', in no order
unconfirmedSummariesQuery :: Pool n -> SqlQuery (SqlExpr (Entity DBTxInfo))
unconfirmedSummariesQuery pool =
  from $ \t -> do
    where_ $ ofPool pool t &&. summaryUnconfirmed t
    return t

-- | The query of the second part of txs: the summaries of the pool that
-- are not of an unconfirmed transaction, in the order of their standings
-- ('Standing'), after the transaction given in that part, by its
-- standing and its id, up to the count. The index by standing gives them
-- in that order, from the one given on.
--
-- In the reverse order, they come from the oldest to the newest, and
-- those after the transaction given are the newer ones. The same index
-- gives them, read from its other end, and stops before the standing of
-- the unconfirmed transactions, which is the lowest.
--
-- With a filter of tags, only the summaries it keeps are given
-- ('txKept'). The database still walks the index in the order of txs,
-- and asks about each summary by the primary keys of the tags, so the
-- query reads the summaries it returns and no other. It stops as soon as
-- it has the count.
settledSummariesQuery :: ListingOrder -> Pool n -> Maybe TxTagFilter -> Maybe (BS.ByteString, TxHash) -> Maybe Natural -> SqlQuery (SqlExpr (Entity DBTxInfo))
settledSummariesQuery order pool keptM afterM countM =
  from $ \t -> do
    where_ $ ofPool pool t
    -- Every standing but the one of the unconfirmed transactions
    where_ $ t ^. DBTxInfoStanding >. val mempoolStanding
    forM_ keptM $ \kept -> where_ (txKept kept t)
    forM_ afterM $ \(standing, tid) ->
      where_ $
        notBeforeIn order (t ^. DBTxInfoStanding) (val standing)
          &&. (afterIn order (t ^. DBTxInfoStanding) (val standing) ||. afterIn order (t ^. DBTxInfoTxid) (val (hashBytes tid)))
    orderBy [ascendingIn order (t ^. DBTxInfoStanding), ascendingIn order (t ^. DBTxInfoTxid)]
    forM_ countM $ limit . rowLimit
    return t

-- | The summary rows of txs after the transaction given, by its standing
-- and its id, or the first ones, up to the count, or all of them. The
-- first part, of the unconfirmed transactions, comes whole from
-- 'unconfirmedSummaryRows'. The second part comes from the index by
-- standing. An unconfirmed transaction to go on after that is no longer
-- unconfirmed has the whole first part before it.
--
-- In the reverse order the two parts swap: the second part comes first,
-- from the oldest transaction on, and the unconfirmed transactions come
-- last, the oldest first ('reverseSummaryRowsAfter').
--
-- With a filter of tags, the rows are those the filter keeps. The
-- transaction to go on after need not be one of them: the rows that
-- follow it are.
summaryRowsAfter :: (MonadUnliftIO m, HwNetwork n) => ListingOrder -> Pool n -> Maybe TxTagFilter -> Maybe (BS.ByteString, TxHash) -> Maybe Natural -> ExceptT String (DB m) [DBTxInfo]
summaryRowsAfter ReverseOrder pool keptM afterM countM = reverseSummaryRowsAfter pool keptM afterM countM
summaryRowsAfter UsualOrder pool keptM afterM countM = do
  -- The transaction to go on after, when it is in the second part: the
  -- whole first part comes before it
  let inSecond = mfilter ((/= mempoolStanding) . fst) afterM
  firstPart <-
    if isJust inSecond
      then return []
      else do
        rows <- unconfirmedSummaryRows pool
        let following = case afterM of
              Nothing -> rows
              Just (_, tid) -> drop 1 (dropWhile ((/= hashBytes tid) . dBTxInfoTxid) rows)
        maybe id genericTake countM <$> keptAmong pool keptM following
  let left = (\n -> n - genericLength firstPart) <$> countM
  secondPart <-
    if left == Just 0
      then return []
      else map entityVal <$> lift (select (settledSummariesQuery UsualOrder pool keptM inSecond left))
  return (firstPart <> secondPart)

-- | Those of the unconfirmed summary rows of the pool that a filter of
-- tags keeps, in the order given, or all of them without a filter. The
-- unconfirmed rows are read whole and ordered outside the database, so
-- the filter is asked about them once they are in order.
keptAmong :: (MonadUnliftIO m) => Pool n -> Maybe TxTagFilter -> [DBTxInfo] -> ExceptT String (DB m) [DBTxInfo]
keptAmong _ Nothing rows = return rows
keptAmong _ _ [] = return []
keptAmong pool (Just kept) rows = do
  keptIds <- lift $ txsKeptAmong pool kept (dBTxInfoTxid <$> rows)
  return [row | row <- rows, dBTxInfoTxid row `Set.member` keptIds]

-- | 'summaryRowsAfter' in the reverse order: the transactions that are
-- not unconfirmed, from the oldest on, then the unconfirmed ones, in the
-- reverse of their order in txs, so that a transaction comes below the
-- ones it spends from.
--
-- The unconfirmed transactions are few and are read whole, so they are
-- read only when the rows before them did not fill the count. An
-- unconfirmed transaction to go on after that is no longer unconfirmed
-- stands among the others now, which all come before the unconfirmed
-- ones: every unconfirmed transaction follows it.
reverseSummaryRowsAfter :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Maybe TxTagFilter -> Maybe (BS.ByteString, TxHash) -> Maybe Natural -> ExceptT String (DB m) [DBTxInfo]
reverseSummaryRowsAfter pool keptM afterM countM = do
  -- The unconfirmed transaction to go on after: every transaction that
  -- is not unconfirmed comes before it
  let afterUnconfirmed = snd <$> mfilter ((== mempoolStanding) . fst) afterM
  settled <-
    if isJust afterUnconfirmed
      then return []
      else map entityVal <$> lift (select (settledSummariesQuery ReverseOrder pool keptM afterM countM))
  let left = (\n -> n - genericLength settled) <$> countM
  unconfirmed <-
    if left == Just 0
      then return []
      else do
        rows <- reverse <$> unconfirmedSummaryRows pool
        let following = case afterUnconfirmed of
              Just tid | any ((== hashBytes tid) . dBTxInfoTxid) rows -> drop 1 (dropWhile ((/= hashBytes tid) . dBTxInfoTxid) rows)
              _ -> rows
        maybe id genericTake left <$> keptAmong pool keptM following
  return (settled <> unconfirmed)

-- | The pool's transactions on the chain in the order of txs
-- ('Standing'): those after the transaction given, or the first ones, up
-- to the count, or all of them. Each is as 'chainTxInfo' reports it.
txsAfter :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Maybe TxHash -> Maybe Natural -> ExceptT String (DB m) [TxInfo n]
txsAfter pool afterM countM = do
  cursorM <- forM afterM $ txsCursorAt UsualOrder pool
  map (listedTxInfo . fst) <$> listedTxsAfter UsualOrder pool cursorM countM

-- | What a pool holds, confirmed or not: the totals of its accounts added
-- up, the balance after its newest transaction
poolTotal :: (MonadUnliftIO m) => Pool n -> DB m Integer
poolTotal pool = sum . map (accountTotal . snd) <$> poolAccounts pool

-- | The transactions of txs after the cursor, or the first ones, up to the
-- count, or all of them, in the order given. Each comes with the balance
-- after it and with the cursor to go on after it (the type t'TxsCursor').
--
-- In the usual order, the first transaction of the listing starts from
-- what the pool holds, and each one below from the balance before the one
-- above it. In the reverse order, the first transaction is the oldest. It
-- starts from the balance before every transaction ('balanceBeforeAll'),
-- and each one below adds its amount to the balance of the one above it.
-- So a transaction shows the same balance in both orders.
listedTxsAfter :: (MonadUnliftIO m, HwNetwork n) => ListingOrder -> Pool n -> Maybe TxsCursor -> Maybe Natural -> ExceptT String (DB m) [(ListedTx n, TxsCursor)]
listedTxsAfter order pool afterM countM = do
  rows <- summaryRowsAfter order pool Nothing (position <$> afterM) countM
  heightM <- bestHeight pool.poolNetwork
  listed <- forM rows $ \row -> do
    info <- chainTxInfo pool heightM row
    tid <- liftEither $ bytesToHash (dBTxInfoTxid row)
    return (info, dBTxInfoStanding row, tid)
  start <- case (afterM, order) of
    (Just cursor, _) -> return (txsCursorBalance cursor)
    (Nothing, UsualOrder) -> lift $ poolTotal pool
    (Nothing, ReverseOrder) -> lift $ balanceBeforeAll pool
  return $ snd (mapAccumL (withBalance order) start listed)
  where
    position cursor = (txsCursorStanding cursor, txsCursorTxid cursor)

-- | A transaction with the balance after it, and the cursor after it,
-- given the balance the row starts from.
--
-- In the usual order the row starts from the balance after the
-- transaction. Its cursor carries that balance without the transaction:
-- the balance before it, and after the next one down. In the reverse
-- order the row starts from the balance before the transaction, and its
-- cursor carries the balance after it, which the next one down starts
-- from. A dead transaction changes nothing, since the balance leaves it
-- out.
withBalance :: ListingOrder -> Integer -> (TxInfo n, BS.ByteString, TxHash) -> (Integer, (ListedTx n, TxsCursor))
withBalance order start (info, standing, tid)
  | txInfoDead info = (start, (ListedTx info Nothing, TxsCursor standing tid start))
  | otherwise = case order of
      UsualOrder -> (start - amount, (ListedTx info (Just start), TxsCursor standing tid (start - amount)))
      ReverseOrder -> (start + amount, (ListedTx info (Just (start + amount)), TxsCursor standing tid (start + amount)))
  where
    amount = summaryAmount (txInfoSummary info)

-- | Every transaction of the pool as txs lists it, the newest first,
-- each with the balance after it, read whole in a few queries. The
-- journal for ledger is written from it
-- ("Haskoin.Wallet.Export.Journal").
--
-- 'listedTxsAfter' asks the database several questions about each
-- transaction: its label, its tags, the labels of its addresses, its
-- contacts, the addresses other portfolios hold. A chunk of a hundred
-- rows on the screen does not feel them. The journal reads every
-- transaction of every portfolio, after each command that changes it,
-- and a history of ten thousand transactions took half a minute that
-- way. Here the rows are read at once, then every label, every tag and
-- every contact of the pool, each in one query. The time no longer
-- grows with the questions asked of each transaction.
--
-- A transaction comes with what the journal writes of it: its label,
-- its own tags, the labels of the addresses of the portfolio, and the
-- contacts among the addresses of others it shows
-- ('counterpartAddresses'), all as 'listedTxsAfter' gives them. It comes
-- without what the journal leaves out, which the views need: the colours
-- of its tags, the tags of its addresses, the labels of the coins it
-- spends, the addresses another portfolio holds, and what replaced a
-- dead transaction. So it is not for a view.
wholeHistory :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT String (DB m) [ListedTx n]
wholeHistory pool = do
  let net = pool.poolNetwork
  rows <- summaryRowsAfter UsualOrder pool Nothing Nothing Nothing
  heightM <- bestHeight net
  labels <- Map.fromList <$> lift (poolTxLabels pool)
  tags <- Map.fromList <$> lift (poolTxTags pool)
  accounts <- lift (poolAccounts pool)
  labelled <- lift (concat <$> mapM (labelledAddresses . fst) accounts)
  everyContact <- lift (networkContacts net noTagFilter)
  let addressLabels = Map.fromList [(addr, dBAddressLabel row) | row <- labelled, Just addr <- [textToAddr (dBAddressAddress row)]]
      contacts = Map.fromList [(addr, contact) | contact <- everyContact, Just addr <- [textToAddr (contactAddress contact)]]
      labelOf addr = Identity (Map.findWithDefault "" addr addressLabels)
  listed <- forM rows $ \row -> do
    tid <- liftEither $ bytesToHash (dBTxInfoTxid row)
    ref <- liftEither $ decodeSerial (dBTxInfoBlockRef row)
    summary <- liftEither $ decodeSummary net tid (dBTxInfoBlob row)
    let dead = dBTxInfoDead row
        confirmations = if dead then 0 else getConfirmations heightM ref
        status = ChainStatus tid ref (Just (dBTxInfoTime row)) confirmations dead []
        ownTags = plainTag <$> Map.findWithDefault [] tid tags
        shownContacts = Map.restrictKeys contacts (Set.fromList (counterpartAddresses summary))
        info = TxInfo summary (OnChain status) (Map.findWithDefault "" tid labels) Map.empty Map.empty noTxTags {txOwnTags = ownTags} shownContacts [] []
    return (runIdentity (relabelAddresses labelOf info), dBTxInfoStanding row, tid)
  total <- lift $ poolTotal pool
  return $ fst <$> snd (mapAccumL (withBalance UsualOrder) total listed)

-- | The transactions of txs that a filter of tags keeps, after the
-- cursor, or the first ones, up to the count, or all of them, in the
-- order given: 'listedTxsAfter' for a listing with --tag,
-- --address-tag or --untagged. A filter that keeps everything gives
-- every transaction.
--
-- A filter only leaves rows out. It changes nothing in a row: each
-- transaction shows the balance of the portfolio after it, the one it
-- shows in the whole listing, and its cursor is the one it has there. So
-- --after takes any transaction of the pool, kept or not.
--
-- The rows are no longer one after the other in txs, so the balance of
-- a row does not follow from the row above it. Each is worked out from
-- what the live transactions add up to down to it ('amountsThroughEach').
-- Each transaction is also told which tags of addresses the listing
-- keeps, for its short views to show them (the type t'TxTags').
--
-- The rows are found in one of two ways ('keptSummaryRowsAfter'): by
-- their ids when the filter keeps few transactions, or by a walk of the
-- history when it keeps many.
keptTxsAfter :: (MonadUnliftIO m, HwNetwork n) => ListingOrder -> Pool n -> TxTagFilter -> Maybe TxsCursor -> Maybe Natural -> ExceptT String (DB m) [(ListedTx n, TxsCursor)]
keptTxsAfter = keptTxsAfterBy keptLookedUpAtMost

-- | How many transactions a filter of tags may keep for txs to find them
-- by their ids rather than walk the history of the pool
-- ('keptSummaryRowsAfter'). Up to this many, each page reads them all
-- and sorts them, which takes a few hundredths of a second. Past it, the
-- walk is quicker: it stops at the count of a page, and with that many
-- matches a page is never far.
keptLookedUpAtMost :: Natural
keptLookedUpAtMost = 2000

-- | 'keptTxsAfter', finding the transactions by their ids when the
-- filter keeps at most the number given, and by a walk otherwise. Both
-- ways give the same rows: the number only decides which is quicker.
keptTxsAfterBy :: (MonadUnliftIO m, HwNetwork n) => Natural -> ListingOrder -> Pool n -> TxTagFilter -> Maybe TxsCursor -> Maybe Natural -> ExceptT String (DB m) [(ListedTx n, TxsCursor)]
keptTxsAfterBy lookedUpAtMost order pool kept afterM countM
  | not (isTxFiltered kept) = listedTxsAfter order pool afterM countM
  | otherwise = do
      rows <- keptSummaryRowsAfter lookedUpAtMost order pool kept (position <$> afterM) countM
      heightM <- bestHeight pool.poolNetwork
      total <- lift $ poolTotal pool
      throughs <- amountsThroughEach order pool rows
      forM (zip rows throughs) $ \(row, through) -> do
        info <- chainTxInfo pool heightM row
        tid <- liftEither $ bytesToHash (dBTxInfoTxid row)
        let dead = dBTxInfoDead row
            ownAmount = if dead then 0 else toInteger (dBTxInfoAmount row)
            -- The balance without the transaction, and with it
            before = total - through
            after = before + ownAmount
            shown = info {txInfoTags = (txInfoTags info) {txKeptAddressTags = keptAddressTags kept}}
            next = case order of
              UsualOrder -> before
              ReverseOrder -> after
        return (ListedTx shown (if dead then Nothing else Just after), TxsCursor (dBTxInfoStanding row) tid next)
  where
    position cursor = (txsCursorStanding cursor, txsCursorTxid cursor)

-- | The summary rows of txs that a filter of tags keeps, after the
-- transaction given, up to the count, in the order given: the rows of
-- 'summaryRowsAfter' with the filter, found the quicker way.
--
-- A filter that keeps few transactions gives their ids directly
-- ('fewKeptTxids'). Their rows are then read by their keys, and put in
-- the order of txs here. The unconfirmed ones keep the order
-- 'unconfirmedSummaryRows' gives every unconfirmed transaction, and the
-- others follow their standings and their ids, as the index by standing
-- orders them. The listing reads the matches and nothing else, however
-- long the history.
--
-- A filter that keeps more than the number given walks the history
-- instead ('summaryRowsAfter'). The database then reads the rows in the
-- order of txs and asks about each, and stops at the count.
keptSummaryRowsAfter :: (MonadUnliftIO m, HwNetwork n) => Natural -> ListingOrder -> Pool n -> TxTagFilter -> Maybe (BS.ByteString, TxHash) -> Maybe Natural -> ExceptT String (DB m) [DBTxInfo]
keptSummaryRowsAfter lookedUpAtMost order pool kept afterM countM = do
  accIds <- lift $ map fst <$> poolAccounts pool
  fewM <- lift $ fewKeptTxids lookedUpAtMost pool accIds kept
  case fewM of
    Nothing -> summaryRowsAfter order pool (Just kept) afterM countM
    Just txids -> do
      found <- lift $ mapM (\txid -> P.get (DBTxInfoKey pool.poolPortfolio (poolNetworkName pool) txid)) (Set.toList txids)
      let rows = [row | Just row <- found]
          isUnconfirmed row = dBTxInfoStanding row == mempoolStanding
          place row = (dBTxInfoStanding row, dBTxInfoTxid row)
          settled = sortOn place (filter (not . isUnconfirmed) rows)
      -- The unconfirmed ones in the order of txs, which every
      -- unconfirmed transaction of the pool decides
      everyUnconfirmed <- if any isUnconfirmed rows then unconfirmedSummaryRows pool else return []
      let keptUnconfirmed = filter ((`Set.member` txids) . dBTxInfoTxid)
          cursor = (\(standing, tid) -> (standing, hashBytes tid)) <$> afterM
          -- An unconfirmed transaction to go on after: those after it
          -- among the unconfirmed ones, in the order given
          afterAmong tid ordered = drop 1 (dropWhile ((/= tid) . dBTxInfoTxid) ordered)
          following = case (order, cursor) of
            (UsualOrder, Nothing) -> keptUnconfirmed everyUnconfirmed <> settled
            (UsualOrder, Just (standing, tid))
              | standing == mempoolStanding -> keptUnconfirmed (afterAmong tid everyUnconfirmed) <> settled
              | otherwise -> filter ((> (standing, tid)) . place) settled
            (ReverseOrder, Nothing) -> reverse settled <> keptUnconfirmed (reverse everyUnconfirmed)
            (ReverseOrder, Just (standing, tid))
              -- One that is no longer unconfirmed stands among the
              -- others now: every unconfirmed transaction follows it
              | standing == mempoolStanding ->
                  keptUnconfirmed $
                    if any ((== tid) . dBTxInfoTxid) everyUnconfirmed
                      then afterAmong tid (reverse everyUnconfirmed)
                      else reverse everyUnconfirmed
              | otherwise -> reverse (filter ((< (standing, tid)) . place) settled) <> keptUnconfirmed (reverse everyUnconfirmed)
      return (maybe id genericTake countM following)

-- | What the live transactions of the pool add up to from the top of txs
-- down to each of the summary rows given, that one included
-- ('amountsThrough'). The rows are in the order of a listing, the usual
-- one or its reverse, with rows of the pool left out between them.
--
-- The first row that is not unconfirmed is added up from the top, once.
-- Each row after it adds, or takes away, what stands between the row
-- before it and itself ('amountsBetween'). So a page reads each entry of
-- the index it spans once, however many rows it shows, and not once for
-- each row. The unconfirmed rows are few and are read whole: each is
-- added up among them.
amountsThroughEach :: (MonadUnliftIO m, HwNetwork n) => ListingOrder -> Pool n -> [DBTxInfo] -> ExceptT String (DB m) [Integer]
amountsThroughEach order pool rows = do
  unconfirmed <- if any isUnconfirmed rows then unconfirmedSummaryRows pool else return []
  let -- What the unconfirmed transactions add up to, down to each
      sums = drop 1 (scanl (+) 0 (toInteger . dBTxInfoAmount <$> unconfirmed))
      amongUnconfirmed = Map.fromList (zip (dBTxInfoTxid <$> unconfirmed) sums)
      go _ [] = return []
      go previousM (row : others) = do
        through <- case previousM of
          _
            | isUnconfirmed row ->
                liftMaybe "An unconfirmed transaction of the listing is gone" (Map.lookup (dBTxInfoTxid row) amongUnconfirmed)
          Just (previous, previousThrough) | not (isUnconfirmed previous) ->
            case order of
              UsualOrder -> (previousThrough +) <$> lift (amountsBetween pool (place previous) (place row))
              ReverseOrder -> (previousThrough -) <$> lift (amountsBetween pool (place row) (place previous))
          _ -> do
            tid <- liftEither $ bytesToHash (dBTxInfoTxid row)
            amountsThrough pool (dBTxInfoStanding row) tid
        (through :) <$> go (Just (row, through)) others
  go Nothing rows
  where
    isUnconfirmed row = dBTxInfoStanding row == mempoolStanding
    place row = (dBTxInfoStanding row, dBTxInfoTxid row)

-- | What the live transactions of the pool add up to between two places
-- of txs that are not unconfirmed, each given by a standing and the
-- bytes of an id: those below the first, down to the second, that one
-- included. The index by standing holds the amounts, so the sum reads no
-- row.
amountsBetween :: (MonadUnliftIO m) => Pool n -> (BS.ByteString, KeyBytes) -> (BS.ByteString, KeyBytes) -> DB m Integer
amountsBetween pool (aboveStanding, aboveTxid) (downToStanding, downToTxid) = do
  total <- selectOne . from $ \t -> do
    where_ $
      ofPool pool t
        &&. t ^. DBTxInfoDead ==. val False
        &&. t ^. DBTxInfoStanding >=. val aboveStanding
        &&. (t ^. DBTxInfoStanding >. val aboveStanding ||. t ^. DBTxInfoTxid >. val aboveTxid)
        &&. t ^. DBTxInfoStanding <=. val downToStanding
        &&. (t ^. DBTxInfoStanding <. val downToStanding ||. t ^. DBTxInfoTxid <=. val downToTxid)
    return $ sum_ (t ^. DBTxInfoAmount)
  return $ toInteger (joinMaybe (0 :: Int64) id total)

-- | The balance of the pool before its oldest transaction, which txs
-- starts from in the reverse order: what the pool holds, without the
-- amounts of its live transactions. It is zero when the totals of the
-- accounts and the transactions agree. It is computed all the same, so
-- that a transaction shows the same balance in both orders whatever the
-- database holds. The index by standing holds the amounts, so the sum
-- reads no row.
balanceBeforeAll :: (MonadUnliftIO m) => Pool n -> DB m Integer
balanceBeforeAll pool = do
  total <- poolTotal pool
  amounts <- selectOne $ liveAmountsQuery pool
  return $ total - toInteger (joinMaybe (0 :: Int64) id amounts)

-- | The query of 'balanceBeforeAll': what the live transactions of the
-- pool add up to
liveAmountsQuery :: Pool n -> SqlQuery (SqlExpr (E.Value (Maybe Int64)))
liveAmountsQuery pool =
  from $ \t -> do
    where_ $ ofPool pool t &&. t ^. DBTxInfoDead ==. val False
    return $ sum_ (t ^. DBTxInfoAmount)

-- | The cursor of the transaction --after names in the order given, or
-- why the pool does not have it. Its balance takes away from what the
-- pool holds every transaction from the top of txs down to that one. In
-- the usual order that one is taken away too, for the balance before it.
-- In the reverse order it is not, for the balance after it. A dead
-- transaction counts in neither.
txsCursorAt :: (MonadUnliftIO m, HwNetwork n) => ListingOrder -> Pool n -> TxHash -> ExceptT String (DB m) TxsCursor
txsCursorAt order pool tid = do
  rowM <- lift $ P.get (txInfoKey pool tid)
  row <- liftMaybe ("The transaction " <> cs (txHashToHex tid) <> " is not in the portfolio on " <> pool.poolNetwork.name) rowM
  let standing = dBTxInfoStanding row
      ownAmount = if dBTxInfoDead row then 0 else toInteger (dBTxInfoAmount row)
  through <- amountsThrough pool standing tid
  total <- lift $ poolTotal pool
  let before = total - through
  return . TxsCursor standing tid $ case order of
    UsualOrder -> before
    ReverseOrder -> before + ownAmount

-- | What the live transactions of the pool add up to, from the top of
-- txs down to the transaction given, by its standing and its id, that
-- one included. Down to an unconfirmed one, they are added up here, in
-- the order 'unconfirmedSummaryRows' gives them. Down to any other, the
-- index by standing holds the amounts, so the sum reads no row.
amountsThrough :: (MonadUnliftIO m, HwNetwork n) => Pool n -> BS.ByteString -> TxHash -> ExceptT String (DB m) Integer
amountsThrough pool standing tid
  | standing == mempoolStanding = do
      rows <- unconfirmedSummaryRows pool
      let (above, fromIt) = break ((== hashBytes tid) . dBTxInfoTxid) rows
      return $ sum (toInteger . dBTxInfoAmount <$> above <> take 1 fromIt)
  | otherwise = lift $ do
      total <- selectOne $ amountsThroughQuery pool standing tid
      return $ toInteger (joinMaybe (0 :: Int64) id total)

-- | The query of 'amountsThrough' down to a transaction that is not
-- unconfirmed. The unconfirmed ones stand before every other, so one
-- range of the index by standing holds them too. The dead ones add
-- nothing.
amountsThroughQuery :: Pool n -> BS.ByteString -> TxHash -> SqlQuery (SqlExpr (E.Value (Maybe Int64)))
amountsThroughQuery pool standing tid =
  from $ \t -> do
    where_ $
      ofPool pool t
        &&. t ^. DBTxInfoDead ==. val False
        &&. t ^. DBTxInfoStanding <=. val standing
        &&. (t ^. DBTxInfoStanding <. val standing ||. t ^. DBTxInfoTxid <=. val (hashBytes tid))
    return $ sum_ (t ^. DBTxInfoAmount)

-- | A transaction of the pool on the chain, as txs shows it, if the
-- pool has it, dead or alive
storedTxInfo :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxHash -> ExceptT String (DB m) (Maybe (TxInfo n))
storedTxInfo pool tid = do
  rowM <- lift $ P.get (txInfoKey pool tid)
  heightM <- bestHeight pool.poolNetwork
  forM rowM $ chainTxInfo pool heightM

-- | The stored summary of a transaction on the chain as hw reports it. Its
-- confirmations are counted from the best height given, none for a dead
-- transaction. Its label and the labels of its addresses are those of
-- today. So are the transactions that replaced a dead one ('replacementsOf').
chainTxInfo :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Maybe BlockHeight -> DBTxInfo -> ExceptT String (DB m) (TxInfo n)
chainTxInfo pool heightM row = do
  tid <- liftEither $ bytesToHash (dBTxInfoTxid row)
  ref <- liftEither $ decodeSerial (dBTxInfoBlockRef row)
  summary <- liftEither $ decodeSummary pool.poolNetwork tid (dBTxInfoBlob row)
  let dead = dBTxInfoDead row
      confirmations = if dead then 0 else getConfirmations heightM ref
  replacements <- if dead then replacementsOf pool (dBTxInfoStanding row) summary else return []
  let status = ChainStatus tid ref (Just (dBTxInfoTime row)) confirmations dead replacements
  label <- lift $ txLabel pool tid
  lift $ fillTxInfo pool $ TxInfo summary (OnChain status) label Map.empty Map.empty noTxTags Map.empty [] []

{- What replaced a dead transaction -}

-- | The live transactions that took the place of a dead transaction of
-- the pool, given where the dead one stands in txs and its summary.
--
-- A transaction dies when the network keeps another one that spends one
-- of its coins, or when the network drops it. txs shows it dead either
-- way, and the two mean opposite things to the user. A payment that was
-- replaced went out in another transaction. One that was dropped did
-- not. The coins tell them apart: a dead transaction was replaced by the
-- live transaction that spends a coin it spent.
--
-- The answer is worked out when the transaction is shown, and never
-- stored. bumpfee does know which transaction its replacement replaces,
-- but that is what the user meant, not what the network did. The network
-- may confirm the stuck payment after all, and a stored link would then
-- read backwards. Read from the coins, the answer turns around by itself.
-- It also covers a replacement made on another computer that holds the
-- same keys.
--
-- Each coin of the pool that the dead transaction spent is one of three
-- things.
--
-- * It is a coin of the pool again. Nothing spends it, so nothing
--   replaced the transaction through it.
--
-- * It is an output of a transaction that is dead too, so it never came
--   to be. The transaction fell with that one, and what replaced that
--   one replaced it. A payment that spent the change of a stuck payment
--   so names the replacement that bumpfee made of both.
--
-- * A live transaction spends it, which 'liveSpenders' finds.
--
-- Only the coins of the pool count: a summary keeps the outpoints of
-- those alone. A payment received that its payer replaced therefore
-- names nothing. A replacement may also pay other recipients than the
-- transaction it replaced. It is the transaction to look at, not a
-- promise that the same payment went out.
replacementsOf :: (MonadUnliftIO m, HwNetwork n) => Pool n -> BS.ByteString -> TxSummary n -> ExceptT String (DB m) [TxHash]
replacementsOf pool standing summary = do
  let spent = spentOutpoints summary
  paidBy <- lift $ forM (nubOrd [outpoint.hash | outpoint <- spent]) $ \tid -> (,) tid <$> P.get (txInfoKey pool tid)
  let deadParents = [(tid, row) | (tid, Just row) <- paidBy, dBTxInfoDead row]
      neverPaid = Set.fromList (fst <$> deadParents)
  -- What replaced the dead transactions it spent from
  inherited <- forM deadParents $ \(tid, row) -> do
    parentSummary <- liftEither $ decodeSummary pool.poolNetwork tid (dBTxInfoBlob row)
    replacementsOf pool (dBTxInfoStanding row) parentSummary
  accounts <- lift $ map fst <$> poolAccounts pool
  let isCoin outpoint = (> 0) <$> P.count [DBCoinOutpoint P.==. outpointBytes outpoint, DBCoinAccount P.<-. accounts]
  spentByAnother <- lift $ filterM (fmap not . isCoin) [outpoint | outpoint <- spent, outpoint.hash `Set.notMember` neverPaid]
  direct <- liveSpenders pool standing (Set.fromList spentByAnother)
  return $ nubOrd (direct <> concat inherited)

-- | Which way a search goes through the list of txs, from a transaction
data SearchDirection
  = -- | Up the list, towards the newest transactions
    Upwards
  | -- | Down the list, towards the oldest
    Downwards
  deriving (Eq, Show)

-- | A search for the live transactions that spend some coins: the coins
-- still looked for, and the transactions found so far, the last one
-- first
data SpenderSearch = SpenderSearch
  { coinsSought :: !(Set OutPoint),
    spendersFound :: ![TxHash]
  }
  deriving (Eq, Show)

-- | A search after a look at a live transaction. One that spends coins
-- looked for is found, and those coins are looked for no longer: a coin
-- has one live spender at most.
noteSpender :: SpenderSearch -> (TxHash, TxSummary n) -> SpenderSearch
noteSpender search (tid, summary)
  | Set.null spentHere = search
  | otherwise = SpenderSearch (coinsSought search `Set.difference` spentHere) (tid : spendersFound search)
  where
    spentHere = Set.fromList (spentOutpoints summary) `Set.intersection` coinsSought search

-- | How many summaries a search reads at a time. A replacement is a few
-- transactions away from the one it replaces as a rule, so the first
-- chunk finds it.
spenderSearchChunk :: Int
spenderSearchChunk = 100

-- | What became of a coin that the pool does not hold, as its history
-- tells: a live transaction spent it, or the network dropped the
-- transaction that made it, so that it never came to be
data CoinFate
  = -- | Spent by this transaction of the history
    SpentBy TxHash
  | -- | Made by a transaction that the network dropped
    MakerDropped
  deriving (Eq, Show)

-- | What became of a coin that the pool does not hold, from the history
-- of the pool: Nothing when the history has not the transaction that
-- made it, or has it and nothing that spent the coin, as for an index
-- that the transaction has not. A user who copies a coin from a listing
-- of an hour ago learns so whether the id is wrong or the coin is gone,
-- and importtx why a file spends a coin the wallet does not hold. The
-- spender is looked for from the transaction that made the coin
-- ('liveSpenders').
coinFate :: (MonadUnliftIO m, HwNetwork n) => Pool n -> OutPoint -> ExceptT String (DB m) (Maybe CoinFate)
coinFate pool outpoint = do
  parentM <- lift $ P.get (txInfoKey pool outpoint.hash)
  case parentM of
    Nothing -> return Nothing
    Just parent
      | dBTxInfoDead parent -> return (Just MakerDropped)
      | otherwise -> fmap SpentBy . listToMaybe <$> liveSpenders pool (dBTxInfoStanding parent) (Set.singleton outpoint)

-- | The live transactions of the pool that spend the coins given, each
-- once, in the order they are found: the search of 'replacementsOf', which
-- starts where the dead transaction stands in txs.
--
-- No index leads from a coin to the transaction that spends it. A
-- summary keeps the coins it spends in its blob, so the search reads
-- summaries, in the order that finds a replacement soonest. A
-- replacement comes after the transaction it replaces: a few blocks
-- later as a rule, or still unconfirmed. So the search first goes up the
-- list of txs from the dead transaction, the nearest transaction first,
-- to the unconfirmed ones at the top. It then goes down from the dead
-- transaction. That finds the replacement of a transaction that a
-- reorganisation left out, when the blocks that came instead put the
-- replacement lower.
--
-- The search stops as soon as every coin has its spender. Each coin
-- 'replacementsOf' gives it is spent by a live transaction, so it reads the
-- summaries between the dead transaction and its replacement, and no
-- more. A search from the top of the list would read every summary above
-- the replacement, each time an old dead transaction is shown.
--
-- The rows come in chunks, each from the row the chunk before ended at,
-- by its standing and its id, as txs reads its own.
liveSpenders :: (MonadUnliftIO m, HwNetwork n) => Pool n -> BS.ByteString -> Set OutPoint -> ExceptT String (DB m) [TxHash]
liveSpenders pool standing coins = do
  above <- searchSpenders pool standing Upwards Nothing (SpenderSearch coins [])
  below <- searchSpenders pool standing Downwards Nothing above
  return $ reverse (spendersFound below)

-- | A search carried on through the live summaries of the pool on one
-- side of a standing, one chunk after the other, from the row the chunk
-- before ended at, or from the standing. It ends once no coin is looked
-- for, or when the rows on that side run out.
searchSpenders ::
  (MonadUnliftIO m, HwNetwork n) => Pool n -> BS.ByteString -> SearchDirection -> Maybe (BS.ByteString, TxHash) -> SpenderSearch -> ExceptT String (DB m) SpenderSearch
searchSpenders pool standing direction afterM search
  | Set.null (coinsSought search) = return search
  | otherwise = do
      rows <- lift . select $ liveSummariesFromQuery pool direction standing afterM
      looked <- forM rows $ \(Value rowStanding, Value tidBytes, Value blob) -> do
        tid <- liftEither $ bytesToHash tidBytes
        summary <- liftEither $ decodeSummary pool.poolNetwork tid blob
        return (rowStanding, (tid, summary))
      let next = foldl' noteSpender search (snd <$> looked)
      case listToMaybe (reverse looked) of
        -- A full chunk may have rows after it
        Just (reached, (lastTid, _)) | length rows == spenderSearchChunk -> searchSpenders pool standing direction (Just (reached, lastTid)) next
        _ -> return next

-- | The query of 'liveSpenders': the live summaries of the pool on one
-- side of a standing, the nearest first, up to 'spenderSearchChunk' of them,
-- each with its standing and its id. Given the row the chunk before
-- ended at, by its standing and its id, it goes on after that row. The
-- index by standing gives the rows in that order, either way.
--
-- Going up takes the rows above the standing. Going down starts at the
-- standing itself: a live transaction can stand exactly where a
-- reorganisation left a dead one, at the same position of the block that
-- came instead.
liveSummariesFromQuery ::
  Pool n ->
  SearchDirection ->
  BS.ByteString ->
  Maybe (BS.ByteString, TxHash) ->
  SqlQuery (SqlExpr (E.Value BS.ByteString), SqlExpr (E.Value KeyBytes), SqlExpr (E.Value BS.ByteString))
liveSummariesFromQuery pool direction standing afterM =
  from $ \t -> do
    where_ $ ofPool pool t &&. t ^. DBTxInfoDead ==. val False
    where_ $ case (direction, afterM) of
      (Upwards, Nothing) -> t ^. DBTxInfoStanding <. val standing
      (Upwards, Just (reached, tid)) ->
        t ^. DBTxInfoStanding <=. val reached
          &&. (t ^. DBTxInfoStanding <. val reached ||. t ^. DBTxInfoTxid <. val (hashBytes tid))
      (Downwards, Nothing) -> t ^. DBTxInfoStanding >=. val standing
      (Downwards, Just (reached, tid)) ->
        t ^. DBTxInfoStanding >=. val reached
          &&. (t ^. DBTxInfoStanding >. val reached ||. t ^. DBTxInfoTxid >. val (hashBytes tid))
    orderBy $ case direction of
      Upwards -> [desc (t ^. DBTxInfoStanding), desc (t ^. DBTxInfoTxid)]
      Downwards -> [asc (t ^. DBTxInfoStanding), asc (t ^. DBTxInfoTxid)]
    limit (fromIntegral spenderSearchChunk)
    return (t ^. DBTxInfoStanding, t ^. DBTxInfoTxid, t ^. DBTxInfoBlob)

-- | At most the given number of ids of the pool's transactions on the
-- chain that start with the hexadecimal digits, in the order of their ids:
-- for the shell. The key holds the bytes of an id in the order hw shows
-- them, so hex() writes its digits as they are typed, in capitals.
txidsStarting :: (MonadUnliftIO m) => Pool n -> String -> Natural -> DB m [TxHash]
txidsStarting pool digits atMost = do
  rows <-
    rawSql
      "select txid from d_b_tx_info where portfolio = ? and network = ? and substr(hex(txid), 1, ?) = ? order by txid limit ?"
      [P.toPersistValue pool.poolPortfolio, P.toPersistValue (poolNetworkName pool), P.toPersistValue (length digits), P.toPersistValue (map toUpper digits), P.toPersistValue (rowLimit atMost :: Int)]
  return $ rights (bytesToHash . unSingle <$> rows)

-- | The txids of the pool's transactions on the chain that have the
-- short id. The key holds the bytes of a txid in the order hw shows them,
-- so the txids that start with the short id are a range of the index of
-- the keys ('shortIdRange'), which the query reads alone.
txidsWith :: (MonadUnliftIO m) => Pool n -> ShortId -> DB m [TxHash]
txidsWith pool short = do
  keys <-
    P.selectKeysList
      ( [DBTxInfoPortfolio P.==. pool.poolPortfolio, DBTxInfoNetwork P.==. poolNetworkName pool, DBTxInfoTxid P.>=. KeyBytes low]
          <> [DBTxInfoTxid P.<. KeyBytes high | Just high <- [highM]]
      )
      []
  return $ rights [bytesToHash txid | DBTxInfoKey _ _ txid <- keys]
  where
    (low, highM) = shortIdRange short

-- | Every pool of the database: each portfolio on each network it has an
-- account on, in the order of the wallets and of their portfolios
allPools :: (MonadUnliftIO m) => DB m [On Pool]
allPools = do
  portfolios <- getAllPortfolios
  concat <$> forM portfolios (portfolioPools . (.portfolioId))

-- | The txids of the transactions on the chain that have the short id,
-- in every portfolio, each once: those a command can name by a txid,
-- which it then looks for in the portfolio it acts on
walletTxidsWith :: (MonadUnliftIO m) => ShortId -> DB m [TxHash]
walletTxidsWith short = do
  pools <- allPools
  nubOrd . concat <$> forM pools (\(On _ pool) -> txidsWith pool short)

-- | The transaction with what the database knows of it now: its labels
-- ('fillTxInfoLabels'), its tags ('fillTxInfoTags'), the addresses of
-- other portfolios it spends from or pays ('fillElsewhere'), and those
-- of the address book ('fillContacts'). A transaction the wallet holds
-- is shown so.
fillTxInfo :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxInfo n -> DB m (TxInfo n)
fillTxInfo pool info = fillAddresses pool =<< fillTxInfoTags pool =<< fillTxInfoLabels pool info

-- | The transaction of the pool with what the database alone can tell of
-- the addresses of others it spends from or pays: those another
-- portfolio holds ('fillElsewhere'), and those of the address book
-- ('fillContacts'). A transaction read from a file is filled in this
-- way. Its labels stay as the file carries them, since the file is what
-- an offline computer has. No file says whose an address it pays is, so
-- the database must.
fillAddresses :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxInfo n -> DB m (TxInfo n)
fillAddresses pool info = fillContacts pool.poolNetwork =<< fillElsewhere pool info

-- | The transaction with the contacts of the address book among the
-- addresses of others it shows, on the network given
-- ('shownCounterparts', 'contactsAmong'). A transaction of no portfolio, such as a sweep to
-- addresses outside the wallet, is filled in this way too: the address
-- book is of the whole database, so the network is all it takes.
--
-- An address of the portfolio is never looked up. The commands refuse to
-- add an address of a wallet to the address book, and the views name
-- such an address by its path.
fillContacts :: (MonadUnliftIO m, HwNetwork n) => Network n -> TxInfo n -> DB m (TxInfo n)
fillContacts net info = do
  contacts <- contactsAmong net (shownCounterparts info)
  return info {txInfoContacts = contacts}

-- | The addresses of others that the views of a transaction show: its
-- 'counterpartAddresses', and for a payment received that is in
-- preparation the other addresses it pays too, which its view lists
-- until it is on the chain ('txInPreparation')
shownCounterparts :: TxInfo n -> [Address n]
shownCounterparts info
  | txInPreparation info = nubOrd (counterpartAddresses summary <> Map.keys (summaryOtherOutputs summary))
  | otherwise = counterpartAddresses summary
  where
    summary = txInfoSummary info

-- | The transaction of the pool with its tags as the database has them
-- now: its own, and those of the addresses of the portfolio it spends
-- from or pays. A transaction on the chain is tagged under its id, and
-- one in preparation under its nosigHash, which it keeps once signed.
-- The tags a listing was asked to keep stay as they are.
fillTxInfoTags :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxInfo n -> DB m (TxInfo n)
fillTxInfoTags pool info = do
  let summary = txInfoSummary info
      taggedUnder = case txInfoStatus info of
        OnChain status -> chainTxid status
        Pending status -> pendingNosigHash status
      own = Map.keys (summaryMyOutputs summary) <> Map.keys (summaryMyInputs summary)
      texts = [(addrToText addr, addr) | addr <- own]
  ownTags <- txTags pool taggedUnder
  accIds <- map fst <$> poolAccounts pool
  byText <- if null texts then return Map.empty else addressTagsAmong accIds (fst <$> texts)
  let addressTags = Map.fromList [(addr, tags) | (text, addr) <- texts, Just tags <- [Map.lookup text byText]]
  return info {txInfoTags = (txInfoTags info) {txOwnTags = ownTags, txAddressTags = addressTags}}

-- | The transaction of the pool with the addresses that another portfolio
-- of the database holds, among those its summary counts as of others
-- ('heldElsewhere')
fillElsewhere :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxInfo n -> DB m (TxInfo n)
fillElsewhere pool info = do
  let summary = txInfoSummary info
  elsewhere <- heldElsewhere pool (Map.keys (summaryOtherOutputs summary) <> Map.keys (summaryOtherInputs summary))
  return info {txInfoElsewhere = elsewhere}

-- | The addresses among the given ones that another portfolio of the
-- database holds on the network of the pool. Each comes with its
-- portfolio, its path there and its label there. An address is of one
-- portfolio at most on a network, since a key is in the database once on
-- a network.
--
-- The database knows an address of a portfolio once the portfolio gave it
-- out or a sync found it. An address further down a chain has no row, so
-- it is not found. It shows as an address of others, as it did before. An
-- offline computer that gives out no address finds none.
--
-- A database of one portfolio has no other account to look in, and reads
-- no address here. Otherwise each account of the other portfolios on the
-- network is asked for the addresses, with one query for each account.
heldElsewhere :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [Address n] -> DB m (Map (Address n) HeldElsewhere)
heldElsewhere pool addrs =
  Map.mapMaybe elsewhere <$> heldRowsOnNetwork ((/= pool.poolPortfolio) . (.portfolioId)) net addrs
  where
    net = pool.poolNetwork
    elsewhere (portfolio, row) = (\path -> HeldElsewhere (portfolioRef portfolio) path (dBAddressLabel row)) <$> addrPoolPath (AnyNetwork net) row

-- | The transaction with its labels filled in as the database has them
-- now: those of the portfolio's addresses, and those the coins it spends
-- show, by the transaction that paid each (see 'coinLabel')
fillTxInfoLabels :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxInfo n -> DB m (TxInfo n)
fillTxInfoLabels pool info = do
  labelled <- relabelAddresses (addressLabel pool) info
  inputLabels <- coinLabels pool (spentTxids (txInfoSummary info))
  return labelled {txInfoInputLabels = inputLabels}

-- | The coins of the portfolio a transaction spends
spentOutpoints :: TxSummary n -> [OutPoint]
spentOutpoints summary = concatMap myInputsOutpoints (Map.elems (summaryMyInputs summary))

-- | The transactions the coins of the portfolio a transaction spends come
-- from, each once
spentTxids :: TxSummary n -> [TxHash]
spentTxids summary = nubOrd [outpoint.hash | outpoint <- spentOutpoints summary]

-- | The label a coin of the transaction shows: the label of the
-- transaction, which paid the coin to the portfolio or moved it between
-- its own addresses. The change of a payment the portfolio made shows
-- none: the label says what the payment was for, not what its change is.
-- None either without a label, or when the pool has no such transaction.
coinLabel :: (MonadUnliftIO m, HwNetwork n) => Pool n -> TxHash -> DB m Text
coinLabel pool tid = do
  label <- txLabel pool tid
  if Text.null label
    then return ""
    else do
      rowM <- P.get (txInfoKey pool tid)
      let summaryM = decodeSummary pool.poolNetwork tid . dBTxInfoBlob =<< maybe (Left "no such transaction") Right rowM
      return $ case summaryM of
        Right summary | summaryType summary /= TxOutgoing -> label
        _ -> ""

-- | The labels the coins of the transactions show ('coinLabel'), by
-- transaction, those that have one
coinLabels :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [TxHash] -> DB m (Map TxHash Text)
coinLabels pool tids = do
  labelled <- forM (nubOrd tids) $ \tid -> (,) tid <$> coinLabel pool tid
  return $ Map.fromList [(tid, label) | (tid, label) <- labelled, not (Text.null label)]

-- | The times of transactions of the pool, by their ids, as the history
-- of the pool holds them ('chainTime'). The sync gives a coin the time
-- of the transaction that paid it, which coins shows, as txs does the
-- time of a transaction. A transaction the pool has no summary of is
-- left out.
transactionTimes :: (MonadUnliftIO m) => Pool n -> [TxHash] -> DB m (Map TxHash UTCTime)
transactionTimes pool tids = do
  found <- forM (nubOrd tids) $ \tid -> fmap (\row -> (tid, dBTxInfoTime row)) <$> P.get (txInfoKey pool tid)
  return $ Map.fromList [entry | Just entry <- found]

-- | The transaction with the labels of the portfolio's addresses, those it
-- spends from and those it pays, as the function gives them from the
-- database
relabelAddresses :: (Applicative f) => (Address n -> f Text) -> TxInfo n -> f (TxInfo n)
relabelAddresses labelOf info =
  rebuild
    <$> Map.traverseWithKey (\addr o -> labelOutput o <$> labelOf addr) (summaryMyOutputs summary)
    <*> Map.traverseWithKey (\addr i -> labelInput i <$> labelOf addr) (summaryMyInputs summary)
  where
    summary = txInfoSummary info
    rebuild outputs inputs = info {txInfoSummary = summary {summaryMyOutputs = outputs, summaryMyInputs = inputs}}
    labelOutput o label = o {myOutputsLabel = label}
    labelInput i label = i {myInputsLabel = label}

-- | The transaction with the labels of the portfolio's addresses, those it
-- spends from and those it pays, as the function gives them by the path
-- of each: from the file that carried the transaction
relabelPaths :: (PoolPath -> Text) -> TxInfo n -> TxInfo n
relabelPaths labelOf info =
  info {txInfoSummary = summary {summaryMyOutputs = outputs, summaryMyInputs = inputs}}
  where
    summary = txInfoSummary info
    outputs = Map.map (\o -> o {myOutputsLabel = labelOf (myOutputsPath o)}) (summaryMyOutputs summary)
    inputs = Map.map (\i -> i {myInputsLabel = labelOf (myInputsPath i)}) (summaryMyInputs summary)

-- | The label of an address of the pool, or none
addressLabel :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Address n -> DB m Text
addressLabel pool addr = maybe "" dBAddressLabel <$> poolAddressRow pool addr

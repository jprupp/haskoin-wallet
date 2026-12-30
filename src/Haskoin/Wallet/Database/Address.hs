{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

-- | The addresses of an account: external ones to receive with and internal
-- ones for change, generated along the two chains of the account within
-- the gap of BIP44, with their labels and balances. The address at index i
-- of a chain has the derivation path chain\/i, and is of the kind of the
-- account: P2PKH for a BIP44 account, P2WPKH for a BIP84 one
-- ("Haskoin.Wallet.Keys".'keyAddress'). An index whose child key is
-- invalid, which BIP32 says to skip, has no address and no row: the chain
-- goes on at the next index. An internal address is available for change
-- when no transaction has used it and no pending transaction pays it; the
-- pending transactions are read in "Haskoin.Wallet.Database.PendingTx", which asks
-- for the change address with them.
--
-- A row belongs to its account. The transactions and the payments work on
-- a pool, the accounts of a portfolio on one network together, so the
-- addresses of a pool are read here too, each with its t'PoolPath': the
-- kind of its account and its path below the key of that account
-- ('poolAddressesMap', 'poolPaths'). A row does not keep the kind of its
-- account. The form of its address tells it ('addrPoolPath'), so that the
-- views and the JSON answers name every address of a portfolio by its kind
-- and its path, as in bip84\/0\/3. A path the user types may start with its
-- kind the same way ('readTypedChainPath').
--
-- The test networks share their keys, so the same address may be in the
-- accounts of a portfolio on several of them. An address the user types
-- names one row only once the network is known ('addressByText'). So does
-- a path the user types, since a portfolio has an address at the same
-- path on each network it gave one out on ('heldAddressAt'). Both pick
-- the network by one rule ('chooseOnNetwork'). A command that takes an
-- address of the wallet takes its path too ('AddressNamed').
module Haskoin.Wallet.Database.Address where

import Conduit (MonadUnliftIO)
import Control.Monad
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Reader (MonadTrans (lift))
import Data.Bytewise.Json (FromJSON (..), Pair, Parser, ToJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Bytewise.Json as Json
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List (genericTake, intercalate, nub)
import Data.List.Split (chunksOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, getCurrentTime)
import Data.Word (Word64)
import Database.Esqueleto.Legacy as E
import qualified Database.Persist as P
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Portfolio (Portfolio (..), portfolioText)
import Haskoin.Wallet.Database.Tag (TagFilter (..), addressKept, isTagFiltered, noTagFilter)
import Haskoin.Wallet.Failure (Failure, failWith, failureSaying, orFail)
import Haskoin.Wallet.Keys (AccountKind, PoolPath (..), addressKind, checkKindOnNetwork, keyAddress, kindName, kindNamed, kindNames, pathStep, poolPathText, readingNetworks)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), withAnyNetwork)
import Haskoin.Wallet.Tags (ShownTag, Tag, tagText)
import Haskoin.Wallet.Util (jsonTime, liftMaybe, readNatural, rowLimit, textToAddrE)
import Numeric.Natural (Natural)

{- The two chains -}

-- | The chains of an account: external addresses to receive with, internal
-- ones for the change of its transactions
data AddrType = AddrInternal | AddrExternal
  deriving (Eq, Ord, Show)

-- | Whether the chain is the one of the change
isInternal :: AddrType -> Bool
isInternal AddrInternal = True
isInternal AddrExternal = False

-- | The next index of the chain: the indices the account has gone through,
-- its addresses and the indices skipped for an invalid child key
dBAccountCount :: AddrType -> DBAccount -> Int
dBAccountCount AddrInternal = dBAccountInternal
dBAccountCount AddrExternal = dBAccountExternal

-- | The column of the account that holds the next index of the chain
-- ('dBAccountCount')
dBAccountField :: AddrType -> EntityField DBAccount Int
dBAccountField AddrInternal = DBAccountInternal
dBAccountField AddrExternal = DBAccountExternal

-- | The path of the chain below the key of its account: 'extDeriv' or
-- 'intDeriv'
addrDeriv :: AddrType -> SoftPath
addrDeriv AddrInternal = intDeriv
addrDeriv AddrExternal = extDeriv

{- Addresses in JSON -}

-- | An address as an answer gives it: what the views show of its row,
-- without the key of its account.
--
-- That key is a number of the database. It says nothing to a reader, who
-- takes it for the index of a BIP44 account, and it changes when the
-- database is restored or built again. The answer already says where the
-- address is, by the place of its group or by the account beside it, by
-- the type of the address and by its path. A row cannot be read back from
-- an answer without the key, so an answer holds this view, and its JSON
-- and its screen show the same thing.
data AddressView = AddressView
  { -- | Whether it is on the change chain
    addressViewInternal :: !Bool,
    -- | Its index on its chain
    addressViewIndex :: !Int,
    addressViewAddress :: !Text,
    addressViewLabel :: !Text,
    -- | What the store counts at the address, as the last sync left it
    addressViewBalance :: !AddressBalance,
    -- | When the wallet created it
    addressViewCreated :: !UTCTime
  }
  deriving (Eq, Show)

-- | The view of an address from its row
addressView :: DBAddress -> AddressView
addressView row =
  AddressView
    { addressViewInternal = dBAddressInternal row,
      addressViewIndex = dBAddressIndex row,
      addressViewAddress = dBAddressAddress row,
      addressViewLabel = dBAddressLabel row,
      addressViewBalance =
        AddressBalance
          (dBAddressBalanceConfirmed row)
          (dBAddressBalanceUnconfirmed row)
          (dBAddressBalanceCoins row)
          (dBAddressBalanceTxs row)
          (dBAddressBalanceReceived row),
      addressViewCreated = dBAddressCreated row
    }

instance ToJSON AddressView where
  toJSON addr = object (addressPairs addr [])

-- | What hw knows of the funds of an address, as a view of the address
-- shows them.
--
-- Before the first sync of its pool, hw has asked no server about the
-- address. Its row then counts no transaction and no coin, which is what
-- hw has, and not what the chain says: a computer that signs offline
-- never syncs, and its addresses are paid all the same. A view that
-- wrote \"unused\" and \"Received: 0\" there stated what hw did not
-- know, to a user who reads it before giving the address out again. So
-- the views say that the address is not synced, and leave out every
-- amount and every count.
--
-- The state is that of the pool, and not of the address: a sync asks
-- about every address of a pool, and the gap past the last used one, so
-- an address given out since the last sync was looked at by it.
data AddressFunds
  = -- | No sync of the pool of the address ever finished
    -- ('Haskoin.Wallet.Database.BestBlock.poolEverSynced')
    NotSynced
  | -- | The totals of its coins, as the last sync left them
    Holds !CoinTotals
  deriving (Eq, Show)

-- | An address of the network in JSON, as an answer gives it, with the
-- totals of its coins among its balances (the type t'CoinTotals'): what
-- they are worth under "total", and what it can spend now under
-- "spendable". Nothing stores them: hw counts them from the coins
-- wherever it shows the balances of an address
-- ("Haskoin.Wallet.Database.Coin"). The type of its account comes with
-- its path ('addressTypePairs'), and its tags under "tags", each with
-- its name and its colour.
--
-- "synced" says whether its pool was ever synced (the type
-- t'AddressFunds'). When it is false, every balance is zero and says
-- nothing of the chain: a script must read the key before the amounts.
-- The amounts stay, so that the object has the same keys either way.
addressWithFunds :: AnyNetwork -> AddressView -> AddressFunds -> [ShownTag] -> Json.Value
addressWithFunds net addr funds tags =
  object (addressTypePairs net addr <> addressPairs addr ["total" .= totals.coinsTotal, "spendable" .= totals.coinsSpendable] <> ["synced" .= synced, "tags" .= tags])
  where
    (synced, totals) = case funds of
      NotSynced -> (False, mempty)
      Holds held -> (True, held)

-- | An address, what hw knows of its funds and its tags, as
-- 'addressWithFunds' writes them
parseAddressWithFunds :: Json.Value -> Parser (AddressView, AddressFunds, [ShownTag])
parseAddressWithFunds value = do
  addr <- parseJSON value
  funds <- withObject "AddressView" readFunds value
  tags <- parseAddressTags value
  return (addr, funds, tags)
  where
    readFunds o = do
      synced <- o .: "synced"
      bal <- o .: "balance"
      if synced then Holds <$> (CoinTotals <$> bal .: "total" <*> bal .: "spendable") else return NotSynced

-- | The tags of an address in JSON, none when the key is missing
parseAddressTags :: Json.Value -> Parser [ShownTag]
parseAddressTags = withObject "AddressView" (\o -> o .:? "tags" .!= [])

-- | An address of the network in JSON, as balances gives it, with the
-- balance of its coins among its balances: the total, the spendable and
-- the unspendable values, and the parts of the unspendable one, as
-- balances --verbose shows them. The type of its account comes with its
-- path ('addressTypePairs'), and its tags under "tags".
addressWithCoinBalance :: AnyNetwork -> AddressView -> CoinBalance -> [ShownTag] -> Json.Value
addressWithCoinBalance net addr balance tags =
  object $
    ["tags" .= tags]
      <> addressTypePairs net addr
      <> addressPairs addr (coinBalancePairs balance)

-- | The balance of some coins in JSON, as balances gives it for an
-- address and for the total of a network: the total, the spendable and
-- the unspendable values, and the parts of the unspendable one, as
-- balances --verbose shows them. The unspendable value and the value not
-- spendable yet follow from the others, and are written all the same: a
-- script that adds the locks alone misses the coins not spendable yet.
coinBalancePairs :: CoinBalance -> [Pair]
coinBalancePairs balance =
  [ "total" .= coinBalanceTotal balance,
    "spendable" .= coinBalanceSpendable balance,
    "unspendable" .= coinBalanceUnspendable balance,
    "lockedbytx" .= coinBalanceLockedByTx balance,
    "lockedbyuser" .= coinBalanceLockedByUser balance,
    "lockedbytag" .= coinBalanceLockedByTag balance,
    "lockedbytokens" .= coinBalanceLockedByTokens balance,
    "notspendableyet" .= coinBalanceNotSpendableYet balance
  ]

-- | An address and the balance of its coins, as 'addressWithCoinBalance'
-- writes them. The unspendable value and the value not spendable yet
-- follow from the others.
parseAddressWithCoinBalance :: Json.Value -> Parser (AddressView, CoinBalance, [ShownTag])
parseAddressWithCoinBalance value = do
  addr <- parseJSON value
  balance <- withObject "AddressView" (\o -> o .: "balance" >>= readBalance) value
  tags <- parseAddressTags value
  return (addr, balance, tags)
  where
    readBalance bal = CoinBalance <$> bal .: "total" <*> bal .: "spendable" <*> bal .: "lockedbytx" <*> bal .: "lockedbyuser" <*> bal .: "lockedbytag" <*> bal .: "lockedbytokens"

-- | The key of the type of the account of an address of the network,
-- beside its "derivation": a group of balances lists the addresses of both
-- accounts of a network, and each has one at \/0\/3. The coins and the
-- transactions write the path of an address of the wallet with its type
-- the same way. None for an address that does not read on the network,
-- which hw never stores. The view does not hold the type, which its
-- address tells, so a view read back from JSON ignores it.
addressTypePairs :: AnyNetwork -> AddressView -> [Pair]
addressTypePairs net addr = ["type" .= pathKind path | Just path <- [addressViewPoolPath net addr]]

-- | The keys of an address, with more balances than those the store
-- counts when they are given
addressPairs :: AddressView -> [Pair] -> [Pair]
addressPairs addr moreBalances =
  [ "index" .= addressViewIndex addr,
    "derivation" .= pathText (addressViewPath addr),
    "address" .= addressViewAddress addr,
    "label" .= addressViewLabel addr,
    "balance" .= object (balancePairs (addressViewBalance addr) <> moreBalances),
    "internal" .= addressViewInternal addr,
    "created" .= jsonTime (addressViewCreated addr)
  ]

instance FromJSON AddressView where
  parseJSON =
    withObject "AddressView" $ \o ->
      AddressView
        <$> o .: "internal"
        <*> o .: "index"
        <*> o .: "address"
        <*> o .: "label"
        <*> o .: "balance"
        <*> o .: "created"

-- | The balance of an address as the store reports it
data AddressBalance = AddressBalance
  { addrBalanceConfirmed :: !Word64,
    addrBalanceUnconfirmed :: !Word64,
    -- | The number of unspent outputs
    addrBalanceCoins :: !Word64,
    -- | The number of transactions
    addrBalanceTxs :: !Word64,
    -- | The total of every output paid to the address
    addrBalanceReceived :: !Word64
  }
  deriving (Show, Read, Eq, Ord)

instance ToJSON AddressBalance where
  toJSON = object . balancePairs

-- | The fields of the balance of an address in JSON
balancePairs :: AddressBalance -> [Pair]
balancePairs b =
  [ "confirmed" .= addrBalanceConfirmed b,
    "unconfirmed" .= addrBalanceUnconfirmed b,
    "coins" .= addrBalanceCoins b,
    "txs" .= addrBalanceTxs b,
    "received" .= addrBalanceReceived b
  ]

instance FromJSON AddressBalance where
  parseJSON =
    withObject "accountbalance" $ \o ->
      AddressBalance
        <$> o .: "confirmed"
        <*> o .: "unconfirmed"
        <*> o .: "coins"
        <*> o .: "txs"
        <*> o .: "received"

-- | The balance of the coins at an address: the value of all of them, of
-- those that can be spent now, and of those that a pending transaction,
-- the user, a tag or the tokens they hold lock. The rest waits for a confirmation, or for a coinbase to
-- mature. hw computes it from the coins it stores
-- ("Haskoin.Wallet.Database.Coin"), where the store reports
-- t'AddressBalance'. The parts follow the states coins gives each coin, so
-- that balances --verbose tells why a value cannot be spent.
data CoinBalance = CoinBalance
  { coinBalanceTotal :: !Word64,
    coinBalanceSpendable :: !Word64,
    -- | The value of the coins a pending transaction holds: those it
    -- spends, and those of the transactions it replaces
    coinBalanceLockedByTx :: !Word64,
    -- | The value of the coins the user locked with lockcoin
    coinBalanceLockedByUser :: !Word64,
    -- | The value of the coins a tag of the address locks, which a
    -- payment spends only when it names the tag
    coinBalanceLockedByTag :: !Word64,
    -- | The value of the coins that hold tokens of Bitcoin Cash, which hw
    -- never spends ("Haskoin.Wallet.CashTokens")
    coinBalanceLockedByTokens :: !Word64
  }
  deriving (Show, Eq)

-- | The balance of the coins of an address is the sum of the balances of
-- each coin, part by part
instance Semigroup CoinBalance where
  a <> b =
    CoinBalance
      (coinBalanceTotal a + coinBalanceTotal b)
      (coinBalanceSpendable a + coinBalanceSpendable b)
      (coinBalanceLockedByTx a + coinBalanceLockedByTx b)
      (coinBalanceLockedByUser a + coinBalanceLockedByUser b)
      (coinBalanceLockedByTag a + coinBalanceLockedByTag b)
      (coinBalanceLockedByTokens a + coinBalanceLockedByTokens b)

-- | No coin: the balance of an address without one, and the total of no
-- address
instance Monoid CoinBalance where
  mempty = CoinBalance 0 0 0 0 0 0

-- | The value of the coins at the address that cannot be spent now: those
-- a pending transaction, the user, a tag or their tokens lock, and those
-- not spendable yet
coinBalanceUnspendable :: CoinBalance -> Word64
coinBalanceUnspendable balance = coinBalanceTotal balance - coinBalanceSpendable balance

-- | The value of the coins at the address that nothing locks, but that
-- cannot be spent yet: unconfirmed payments from other wallets, and
-- coinbases that have not matured
coinBalanceNotSpendableYet :: CoinBalance -> Word64
coinBalanceNotSpendableYet balance =
  coinBalanceUnspendable balance - coinBalanceLockedByTx balance - coinBalanceLockedByUser balance - coinBalanceLockedByTag balance - coinBalanceLockedByTokens balance

{- Generating addresses -}

-- | A new receiving address, with its label. Every call gives the next
-- address of the external chain, within the gap: once the gap of them await
-- a payment, one of those is to be reused.
genExtAddress :: (MonadUnliftIO m) => Config -> DBAccountId -> Text -> ExceptT Failure (DB m) DBAddress
genExtAddress cfg accId label = do
  addr <- genNextAddress cfg accId AddrExternal
  setAddrLabel accId (dBAddressIndex addr) label

-- | The change address for a new transaction: the lowest internal address
-- that no transaction has used and that is not among the given reserved
-- paths, those the pending transactions pay their change to; the next
-- address of the chain when there is none. An address is available again as
-- soon as nothing holds it, so a deleted pending transaction gives its
-- change address back.
nextChangeAddress :: (MonadUnliftIO m) => Config -> DBAccountId -> [SoftPath] -> ExceptT Failure (DB m) DBAddress
nextChangeAddress cfg accId reserved = do
  found <- lift . selectOne . from $ \a -> do
    where_ $
      a ^. DBAddressAccount ==. val accId
        &&. a ^. DBAddressInternal ==. val True
        &&. a ^. DBAddressBalanceTxs ==. val 0
        &&. a ^. DBAddressIndex `notIn` valList [fromIntegral i | Just (AddrInternal, i) <- chainIndex <$> reserved]
    orderBy [asc $ a ^. DBAddressIndex]
    limit 1
    return a
  maybe (genNextAddress cfg accId AddrInternal) (return . entityVal) found

-- | The next address of a chain, within the gap
genNextAddress :: (MonadUnliftIO m) => Config -> DBAccountId -> AddrType -> ExceptT Failure (DB m) DBAddress
genNextAddress cfg accId addrType = do
  checkGap cfg accId addrType
  appendAddress accId addrType

-- | Generate the addresses of a chain up to the given index, as a scan of
-- the store found them used, or as the key path of a record of a file
-- says: the gap does not apply to used addresses
extendChainTo :: (MonadUnliftIO m) => DBAccountId -> AddrType -> Natural -> ExceptT Failure (DB m) ()
extendChainTo accId addrType next = do
  acc <- getAccountById accId
  when (fromIntegral (dBAccountCount addrType acc) < next) $ do
    _ <- appendAddress accId addrType
    extendChainTo accId addrType next

-- | Add the next address of a chain to the account, whatever the gap. An
-- index whose child key is invalid is passed over, as BIP32 asks: the
-- chain moves on to the next index and the skipped one has no row.
appendAddress :: (MonadUnliftIO m) => DBAccountId -> AddrType -> ExceptT Failure (DB m) DBAddress
appendAddress accId addrType = do
  acc <- getAccountById accId
  let next = dBAccountCount addrType acc
  lift $ P.update accId [dBAccountField addrType P.=. next + 1]
  case derivedAddress acc addrType (fromIntegral next) of
    Just (On _ addr) -> insertAddress accId addrType next addr
    Nothing -> appendAddress accId addrType

-- | Refuse to generate past the gap of BIP44: no more than the gap of unused
-- addresses beyond the highest used one of the chain
checkGap :: (MonadUnliftIO m) => Config -> DBAccountId -> AddrType -> ExceptT Failure (DB m) ()
checkGap cfg accId addrType = do
  acc <- getAccountById accId
  used <- lift $ afterLastUsed accId addrType
  let gap = configGap cfg
  when (fromIntegral (dBAccountCount addrType acc) >= used + gap) $
    failWith (gapReached (configDefaultNetwork cfg) addrType (accountNetwork acc) (accountKind acc) gap used)

-- | The refusal of an address past the gap, for a chain whose first
-- address after the last used one has the index given. The gap is of one
-- account, so the refusal names it: an account of the other type still
-- gives addresses. A receiving address is given out again with show, and
-- the gap is a key of the configuration file.
--
-- The refusal of a receiving address names, by their paths, the addresses
-- to give out again: the gap of them that follows the last used address,
-- which is as far as a wallet restored from the mnemonic looks. They are
-- the last addresses of the chain when receive alone generated it. They
-- are not when a wallet file or a server made hw generate further: a
-- label of a file at \/0\/25, or a server that reported unused addresses
-- as used. The refusal once named "the last 20 addresses", which then
-- sent the user to addresses that a restored wallet does not find.
--
-- A change address is free again
-- once its pending transaction is sent or deleted. A user who prepares
-- more payments than the gap before sending any, a batch for one trip to
-- the offline computer, raises the gap instead, so the refusal of a
-- change address names that way out too.
--
-- The command that shows a receiving address names its network, unless
-- it is the default network (the first argument). show takes a path on
-- the only network that has it, or else on the default network, and a
-- portfolio has its addresses at the same paths on each network: without
-- the option, the command of a refusal on bch showed the address of btc
-- at that path, which a payer of Bitcoin Cash can pay too, under a key
-- that the account of bch never looks at.
gapReached :: AnyNetwork -> AddrType -> AnyNetwork -> AccountKind -> Natural -> Natural -> String
gapReached defaultNet addrType net kind gap used = case addrType of
  AddrExternal
    | gap == 1 -> "The receiving address " <> pathAt used <> " of " <> net.name <> " awaits a payment. Give it out again with " <> showCommand (pathAt used) <> ", or raise gap in the configuration file"
    | otherwise -> "The " <> show gap <> " receiving addresses " <> pathAt used <> " to " <> pathAt (used + gap - 1) <> " of " <> net.name <> " await a payment. Give one of them out again with " <> showCommand "PATH" <> " (hw addresses lists them), or raise gap in the configuration file"
  AddrInternal
    | gap == 1 -> "The last change address of " <> account <> " is held by a pending transaction: send or delete it, or raise gap in the configuration file"
    | otherwise -> "The last " <> show gap <> " change addresses of " <> account <> " are held by pending transactions: send or delete some of them, or raise gap in the configuration file"
  where
    account = net.name <> " " <> cs (kindName kind)
    pathAt index = chainPathText (Just kind) AddrExternal (fromIntegral index)
    showCommand path = "hw show " <> path <> concat [" --network " <> net.name | net /= defaultNet]

-- | How far hw generates past the last used address of a chain on its
-- own: a thousand addresses. A scan asks whether to go on each time it
-- has found used addresses this far past the ones the chain has
-- ("Haskoin.Wallet.Sync"), and importwallet derives no address from
-- the key path of a record beyond that many past the last used one
-- ('withinScanLimit'). A thousand is far more than an account gains
-- between two syncs. A store that lies reports used addresses without
-- end, and a file can name any index up to two billion: generating them
-- would fill the gap of this wallet for good, put the next receiving
-- address past any gap a wallet looks at when it recovers the seed, and
-- take days.
scanLimit :: Natural
scanLimit = 1000

-- | Whether an index of a chain is within 'scanLimit' of the last used
-- address of the chain, or of its start when none is used: how far
-- importwallet derives an address from the key path of a record. The gap
-- does not apply, since the file says the address was used.
withinScanLimit :: (MonadUnliftIO m) => DBAccountId -> AddrType -> KeyIndex -> DB m Bool
withinScanLimit accId addrType index = do
  used <- afterLastUsed accId addrType
  return (fromIntegral index < used + scanLimit)

-- | The index after the last used address of the chain, 0 when none was
-- used: where the gap of BIP44 is counted from, by receive, which gives
-- out no more than the gap of addresses from there ('checkGap'), and by
-- the scan of a sync, which looks as far ("Haskoin.Wallet.Sync")
afterLastUsed :: (MonadUnliftIO m) => DBAccountId -> AddrType -> DB m Natural
afterLastUsed accId addrType = maybe 0 (fromIntegral . (+ 1)) <$> highestUsedIndex accId addrType

-- | The highest index of the chain with transactions, if any
highestUsedIndex :: (MonadUnliftIO m) => DBAccountId -> AddrType -> DB m (Maybe Int)
highestUsedIndex accId addrType = highestUsedWhere accId addrType (const (val True))

-- | The highest index of the chain with transactions that is not past the
-- index given, if any: the index itself when its address is in use, or
-- else the last address in use before it
highestUsedUpTo :: (MonadUnliftIO m) => DBAccountId -> AddrType -> Natural -> DB m (Maybe Natural)
highestUsedUpTo accId addrType index =
  fmap fromIntegral <$> highestUsedWhere accId addrType (\a -> a ^. DBAddressIndex <=. val (fromIntegral index))

-- | The highest index with transactions among the addresses of the chain
-- that the condition keeps, if any
highestUsedWhere :: (MonadUnliftIO m) => DBAccountId -> AddrType -> (SqlExpr (Entity DBAddress) -> SqlExpr (E.Value Bool)) -> DB m (Maybe Int)
highestUsedWhere accId addrType kept = do
  resM <- (flatMaybe <$>) . selectOne . from $ \a -> do
    where_ $
      a ^. DBAddressAccount ==. val accId
        &&. a ^. DBAddressInternal ==. val (isInternal addrType)
        &&. a ^. DBAddressBalanceTxs >. val 0
        &&. kept a
    return $ max_ $ a ^. DBAddressIndex
  return $ fromIntegral <$> resM

-- | Store an address of a chain, at its index, without a label or balances
insertAddress :: (MonadUnliftIO m, HwNetwork n) => DBAccountId -> AddrType -> Int -> Address n -> ExceptT Failure (DB m) DBAddress
insertAddress accId addrType index addr = do
  time <- liftIO getCurrentTime
  let addrT = addrToText addr
  let row = DBAddress accId (isInternal addrType) index addrT "" 0 0 0 0 0 time
  lift $ P.insert_ row
  return row

-- | Label a receiving address of the account, by its index
setAddrLabel :: (MonadUnliftIO m) => DBAccountId -> Int -> Text -> ExceptT Failure (DB m) DBAddress
setAddrLabel accId position label = do
  let key = DBAddressKey accId False position
  row <- lift (P.get key) >>= liftMaybe (failureSaying ("Address " <> show position <> " does not exist"))
  lift $ P.update key [DBAddressLabel P.=. label]
  return row {dBAddressLabel = label}

-- | Label a receiving address of an account, given its row. A change
-- address takes no label.
labelAddress :: (MonadUnliftIO m) => DBAddress -> Text -> ExceptT Failure (DB m) DBAddress
labelAddress addr label = do
  when (dBAddressInternal addr) $
    failWith changeTakesNoLabel
  setAddrLabel (dBAddressAccount addr) (dBAddressIndex addr) label

-- | The refusal of a label for a change address. Its payments are the
-- change of the transactions of the wallet, which their own labels name.
changeTakesNoLabel :: String
changeTakesNoLabel = "A change address takes no label. Only a receiving address does."

{- Addresses in the database -}

-- | Store the balances of addresses of the account, as the sync read them
-- (@balancesFromCoins@ of "Haskoin.Wallet.Sync"). A balance of an address
-- of another account changes nothing.
updateAddressBalances :: (MonadUnliftIO m, HwNetwork n) => DBAccountId -> [Store.Balance n] -> DB m ()
updateAddressBalances accId storeBals =
  forM_ storeBals $ \s ->
    update $ \a -> do
      set
        a
        [ DBAddressBalanceConfirmed =. val s.confirmed.get,
          DBAddressBalanceUnconfirmed =. val s.unconfirmed.get,
          DBAddressBalanceCoins =. val s.utxo,
          DBAddressBalanceTxs =. val s.txs,
          DBAddressBalanceReceived =. val s.received.get
        ]
      where_ $
        a ^. DBAddressAddress ==. val (addrToText s.address)
          &&. a ^. DBAddressAccount ==. val accId

-- | Every row of an address the user typed, however it is written, each
-- with its account and the portfolio of that account: see
-- 'addressesAmong'. A key is in the database once on a network, so an
-- address has one row at most on a network. It has a row on each test
-- network where the portfolio generated it, since those networks share
-- their keys.
findAddressByText :: (MonadUnliftIO m) => Text -> DB m [(Portfolio, DBAccountId, DBAddress)]
findAddressByText addrTxt = do
  accounts <- getAccounts
  fmap concat . forM accounts $ \(portfolio, accId, acc) ->
    map (portfolio,accId,) <$> addressesAmong [addrTxt] (accId, acc)

-- | The one row of an address the user typed, with its account and the
-- portfolio of that account, on the networks hw shows. An address with
-- rows on several of them names the one on the network given, the
-- --network of the command, or else the one on the default network of
-- the configuration. When neither settles it, the user is asked for
-- --network, with the networks named: hw does not guess which chain an
-- address is meant on. An address the wallet has on hidden networks alone
-- is refused, with the way to show its network ('chooseOnNetwork').
addressByText :: (MonadUnliftIO m) => Config -> Maybe AnyNetwork -> Text -> ExceptT Failure (DB m) (Portfolio, DBAccountId, DBAddress)
addressByText cfg netM addrTxt =
  addressAmong (failureSaying ("The wallet has no address " <> cs addrTxt)) cfg netM addrTxt =<< lift (findAddressByText addrTxt)

-- | The one row of an address the user typed among the rows given for
-- it, as 'addressByText' chooses it among every row of the address
-- ('findAddressByText'). A command that keeps to one portfolio gives the
-- rows of that portfolio. The first argument is the refusal when no row
-- is given: a command can say there what the user may do instead.
addressAmong :: (MonadUnliftIO m) => Failure -> Config -> Maybe AnyNetwork -> Text -> [(Portfolio, DBAccountId, DBAddress)] -> ExceptT Failure (DB m) (Portfolio, DBAccountId, DBAddress)
addressAmong notHeld cfg netM addrTxt found = do
  onNetworks <- forM found $ \row@(_, accId, _) -> (row,) . accountNetwork <$> getAccountById accId
  case chooseOnNetwork cfg netM onNetworks of
    Right row -> return row
    Left FoundNowhere -> throwError notHeld
    Left (OnHiddenNetworks networks) -> failWith (onHiddenNetworks ("The address " <> cs addrTxt) networks)
    Left (NotOnGivenNetwork net networks) ->
      failWith $ "The address " <> cs addrTxt <> " is on " <> networksText networks <> ", not on the --network " <> net.name
    Left (OnSeveralNetworks networks) -> failWith (onSeveralNetworks addrTxt networks)

-- | The row of the address at a path of a portfolio, with its account:
-- what label and signmsg take for a path, such as bip84\/0\/3. The account
-- is of the type given, or else of the default type of its network
-- ('defaultKindOn'). The wallet must hold the address. A path past the
-- addresses the portfolio gave out has no row, and is refused: only
-- receive gives out addresses, within the gap, and only a payment takes
-- a change address.
--
-- A portfolio has an address at the same path on each network it gave one
-- out on, so a path names one row only once the network is known. It is
-- the one on the network given, or the only one, or else the one on the
-- default network, as for an address ('chooseOnNetwork'). A type given
-- that the network given does not have is refused, as 'chooseKind'
-- refuses it.
heldAddressAt :: (MonadUnliftIO m) => Config -> Portfolio -> Maybe AnyNetwork -> Maybe AccountKind -> AddrType -> KeyIndex -> ExceptT Failure (DB m) (DBAccountId, DBAddress)
heldAddressAt cfg portfolio netM kindM addrType index = do
  forM_ ((,) <$> netM <*> kindM) $ \(net, kind) -> orFail (checkKindOnNetwork net kind)
  found <- lift $ rowsAtPath cfg portfolio kindM addrType index
  case chooseOnNetwork cfg netM found of
    Right held -> return held
    Left FoundNowhere ->
      failWith $ owner <> " has no address at " <> typedPath <> ": " <> listedBy
    Left (OnHiddenNetworks networks) ->
      failWith $ onHiddenNetworks ("The address of " <> owner <> " at " <> typedPath) networks
    Left (NotOnGivenNetwork net networks) ->
      failWith $ owner <> " has an address at " <> typedPath <> " on " <> networksText networks <> ", not on the --network " <> net.name
    Left (OnSeveralNetworks networks) ->
      failWith $ owner <> " has an address at " <> typedPath <> " on " <> networksText networks <> ": give the --network"
  where
    owner = portfolioText portfolio
    typedPath = chainPathText kindM addrType index
    listedBy = case addrType of
      AddrExternal -> "addresses lists the addresses it gave out"
      AddrInternal -> "addresses --change lists the change addresses it took"

-- | The rows of a portfolio at a path of one of its chains, each with its
-- account and its network: one on each network where the portfolio has
-- an address there. The account is of the type given, or else of the
-- default type of its network ('defaultKindOn'), so that a path without
-- its type, as in \/0\/3, is of the account receive gives out addresses of.
rowsAtPath :: (MonadUnliftIO m) => Config -> Portfolio -> Maybe AccountKind -> AddrType -> KeyIndex -> DB m [((DBAccountId, DBAddress), AnyNetwork)]
rowsAtPath cfg portfolio kindM addrType index = do
  accounts <- portfolioAccountRows portfolio.portfolioId
  fmap catMaybes . forM accounts $ \(accId, acc) -> do
    let net = accountNetwork acc
    if accountKind acc == fromMaybe (defaultKindOn cfg net) kindM
      then fmap (\row -> ((accId, row), net)) <$> addressAt accId addrType index
      else return Nothing

-- | The row of an account at an index of one of its chains, if the account
-- has an address there
addressAt :: (MonadUnliftIO m) => DBAccountId -> AddrType -> KeyIndex -> DB m (Maybe DBAddress)
addressAt accId addrType index = P.get (DBAddressKey accId (isInternal addrType) (fromIntegral index))

-- | A path as the user typed it, with the type of its account when it has
-- one: bip84\/1\/0, or \/1\/0
chainPathText :: Maybe AccountKind -> AddrType -> KeyIndex -> String
chainPathText kindM addrType index =
  maybe (pathToStr path) (\kind -> cs (poolPathText (PoolPath kind path))) kindM
  where
    path = addrDeriv addrType :/ pathStep index

{- An address the user names by its text or its path -}

-- | An address of the wallet as the user names it, where a command takes
-- an address of the wallet: the address itself, as typed, or its path in
-- the active portfolio, with the type of its account, as the views write
-- it (bip84\/1\/0). The views name every address of the wallet by its path,
-- so the user can type back what a view shows. A path is short to type,
-- and the network the command works on, or its --network, tells which
-- address it is.
data AddressNamed
  = NamedByAddress !Text
  | NamedByPath !AccountKind !AddrType !KeyIndex
  deriving (Eq, Show)

-- | An address of the wallet as the user types it, by its shape: a path
-- when it has the shape of one ('readTypedChainPath'), an address
-- otherwise. A path must start with the type of its account. The options
-- that read it have no --type to complete a path without it, and a
-- portfolio has an address at \/1\/0 in each of its accounts on a network.
-- A word of the shape of a path that is no path is refused, with the
-- forms to write.
readAddressNamed :: String -> Either String AddressNamed
readAddressNamed word = case readTypedChainPath (cs word) of
  Nothing -> Right (NamedByAddress (cs word))
  Just (Left refusal) -> Left refusal
  Just (Right (Just kind, addrType, index)) -> Right (NamedByPath kind addrType index)
  Just (Right (Nothing, _, _)) ->
    Left $
      "The path "
        <> word
        <> " needs the type of its account in front, as the views write it: "
        <> intercalate " or " [cs name <> word | name <- kindNames]

-- | How the messages name an address the user named: as typed, or by its
-- path with its type
addressNamedText :: AddressNamed -> String
addressNamedText = \case
  NamedByAddress typed -> cs typed
  NamedByPath kind addrType index -> chainPathText (Just kind) addrType index

-- | The address of a pool that the user named, when the pool holds it. An
-- address is read on the network of the pool, and found whatever its
-- form ('inPool'). A path is that of the account of its type in the pool.
poolAddressNamed :: (MonadUnliftIO m, HwNetwork n) => Pool n -> AddressNamed -> ExceptT Failure (DB m) (Maybe (Address n))
poolAddressNamed pool = \case
  NamedByAddress typed -> do
    addr <- orFail $ textToAddrE pool.poolNetwork typed
    held <- lift $ inPool pool addr
    return (if held then Just addr else Nothing)
  NamedByPath kind addrType index -> do
    accountM <- lift $ poolAccount pool kind
    rowM <- lift $ maybe (return Nothing) (\(accId, _) -> addressAt accId addrType index) accountM
    traverse (orFail . textToAddrE pool.poolNetwork . dBAddressAddress) rowM

-- | Why none of the rows found, each on its network, is the one a command
-- means ('chooseOnNetwork')
data NetworkMiss
  = -- | No row was found, on any network
    FoundNowhere
  | -- | The rows are on the networks listed, which are all hidden
    OnHiddenNetworks ![AnyNetwork]
  | -- | No row is on the --network given. The rows are on the networks
    -- listed.
    NotOnGivenNetwork !AnyNetwork ![AnyNetwork]
  | -- | The rows are on the networks listed, and none of them is the
    -- default network
    OnSeveralNetworks ![AnyNetwork]

-- | The one row a command means among those found, each on its network.
-- Only the rows on the networks hw shows count: a hidden network is no
-- candidate. Among those, it is the one on the --network given, or the
-- only one found, or else the one on the default network of the
-- configuration. An address the user types can be on several networks,
-- since the test networks share their keys. A portfolio has an address at
-- a path on each network it gave one out on. When none of the three
-- settles it, the user is asked for the --network: hw does not guess
-- which chain is meant. The networks a miss names are shown ones, but for
-- the rows found on hidden networks alone, which the caller refuses with
-- the way to show one ('onHiddenNetworks'). The caller says what was not
-- found, in its own words.
chooseOnNetwork :: Config -> Maybe AnyNetwork -> [(row, AnyNetwork)] -> Either NetworkMiss row
chooseOnNetwork cfg netM everywhere =
  case (netM, found) of
    (_, [])
      | null everywhere -> Left FoundNowhere
      | otherwise -> Left (OnHiddenNetworks (nub (snd <$> everywhere)))
    (Just net, _) -> firstOn net (NotOnGivenNetwork net networks)
    (Nothing, [(row, _)]) -> Right row
    (Nothing, _) -> firstOn (configDefaultNetwork cfg) (OnSeveralNetworks networks)
  where
    found = onShownNetworks cfg snd everywhere
    networks = nub (snd <$> found)
    firstOn net missing = maybe (Left missing) Right (lookup net [(rowNet, row) | (row, rowNet) <- found])

-- | The refusal of an address the user typed that the wallet has on
-- several networks, when nothing says which one is meant: the test
-- networks share their keys, and hw does not guess the chain
onSeveralNetworks :: Text -> [AnyNetwork] -> String
onSeveralNetworks addrTxt networks =
  "The address " <> cs addrTxt <> " is on " <> networksText (nub networks) <> ": give the --network"

-- | The words that give the --network of something in a command hw
-- advises, when the address typed is found on several networks, here the
-- rows or the networks found: without them, the command advised would
-- work on the one of the default network, or be refused. Nothing for an
-- address found on one network, where the command finds it by itself: an
-- advice stays as short as what the user would type.
networkWhenSeveral :: Network n -> [found] -> String
networkWhenSeveral net found
  | length found > 1 = " --network " <> net.name
  | otherwise = ""

-- | Refuse a text given to --after that is an address on no network, such
-- as a path or a word. A listing goes on after the address of one of its
-- rows, and the refusal says so: "not among the addresses listed" would
-- read as untrue for a path whose address the listing shows. A path is
-- not taken there: --after is a cursor, which a listing gives back as an
-- address.
afterAnAddress :: Text -> Either String ()
afterAnAddress text
  | null (readingNetworks text) = Left (cs text <> " is not an address: --after takes the address of a row of the listing")
  | otherwise = Right ()

-- | The section a listing goes on in after the address --after names,
-- among the sections of the listing, each given with its network and the
-- row the address has in it, if any: the index of the one section that
-- holds the address, with its row, or Nothing when none holds it.
--
-- The test networks share their keys, so the same address is in the
-- sections of several networks when the listing covers them. Starting in
-- the first of those would loop: its last row names the address again,
-- and the listing would go on in the first section each time. So an
-- address that several sections hold is refused, and the user is asked
-- for --network, as 'addressByText' asks for it.
sectionOfAddress :: Text -> [(AnyNetwork, Maybe row)] -> Either String (Maybe (Int, row))
sectionOfAddress addrTxt sections =
  case [(i, net, row) | (i, (net, Just row)) <- zip [0 ..] sections] of
    [] -> Right Nothing
    [(i, _, row)] -> Right (Just (i, row))
    several -> Left (onSeveralNetworks addrTxt [net | (_, net, _) <- several])

-- | The accounts that have some of the addresses each account reads on its
-- network, each once, with their portfolios: the addresses of a text that
-- reads differently on each network, such as a recipient with its amount
accountsHolding :: (MonadUnliftIO m) => (forall n. (HwNetwork n) => Network n -> [Address n]) -> ExceptT Failure (DB m) [(Portfolio, DBAccountId, DBAccount)]
accountsHolding readOn = lift $ filterM holds =<< getAccounts
  where
    holds (_, accId, acc) = withAnyNetwork (accountNetwork acc) $ \net ->
      not . null <$> storedAmong (readOn net) (accId, acc)

-- | The addresses among those given that the wallet holds on the network,
-- each once, in the order given, with the pool that holds it: an address
-- of any portfolio of the database, the active one or not. The same text
-- on another network is another address, which the wallet may not have:
-- a legacy address of Bitcoin reads on Bitcoin Cash too, where the
-- accounts of the wallet have other keys.
heldOnNetwork :: (MonadUnliftIO m, HwNetwork n) => Network n -> [Address n] -> DB m [(Address n, Pool n)]
heldOnNetwork net addrs = do
  pools <- poolsOnNetwork net
  holders <- forM pools $ \pool -> do
    rows <- fmap concat . mapM (storedAmong addrs) =<< poolAccounts pool
    return [(addr, pool) | row <- rows, Just addr <- [textToAddr (dBAddressAddress row)]]
  let holderOf = Map.fromList (concat holders)
  return [(addr, pool) | addr <- nub addrs, Just pool <- [Map.lookup addr holderOf]]

-- | The addresses among those given that the wallet holds on the network,
-- each with the portfolio that holds it and its row there, in the
-- portfolios the first argument keeps. An address is of one portfolio at
-- most on a network, since a key is in the database once on a network.
--
-- The database knows an address of a portfolio once the portfolio gave it
-- out or a sync found it. An address further down a chain has no row, so
-- it is not found. An offline computer that gives out no address finds
-- none.
--
-- Each account kept on the network is asked for the addresses, with one
-- query for each account, so a caller that knows which portfolios cannot
-- hold them leaves those out.
heldRowsOnNetwork :: (MonadUnliftIO m, HwNetwork n) => (Portfolio -> Bool) -> Network n -> [Address n] -> DB m (Map (Address n) (Portfolio, DBAddress))
heldRowsOnNetwork keeps net addrs
  | null addrs = return Map.empty
  | otherwise = do
      accounts <- getAccounts
      found <- forM [(portfolio, (accId, acc)) | (portfolio, accId, acc) <- accounts, keeps portfolio, accountNetwork acc == AnyNetwork net] $
        \(portfolio, account) -> do
          rows <- storedAmong addrs account
          return [(addr, (portfolio, row)) | row <- rows, Just addr <- [textToAddr (dBAddressAddress row)]]
      return $ Map.fromList (concat found)

-- | The addresses that an account got after the time given, which is the
-- end of the last sync of its portfolio on the network, and that no
-- transaction of the portfolio has: those that no sync asked about yet. A
-- transaction of the portfolio may still pay one, and counts it as an
-- address of somebody else until the next sync
-- ('Haskoin.Wallet.Database.TxInfo.learntAfter').
--
-- Both times are of the clock of this computer. An address that a scan
-- found came before the end of its sync. A clock that was set back in
-- between hides an address here, until the sync that asks about it.
givenOutAfter :: (MonadUnliftIO m) => UTCTime -> DBAccountId -> DB m [DBAddress]
givenOutAfter ended accId = map entityVal <$> select (givenOutAfterQuery ended accId)

-- | The query of 'givenOutAfter'. It reads the addresses of the account
-- alone, and looks up the transactions of the few that are that new.
givenOutAfterQuery :: UTCTime -> DBAccountId -> SqlQuery (SqlExpr (Entity DBAddress))
givenOutAfterQuery ended accId =
  from $ \a -> do
    where_ $
      a ^. DBAddressAccount ==. val accId
        &&. a ^. DBAddressCreated >. val ended
        &&. notExists
          ( from $ \x ->
              where_ $
                x ^. DBTxAddressAccount ==. a ^. DBAddressAccount
                  &&. x ^. DBTxAddressInternal ==. a ^. DBAddressInternal
                  &&. x ^. DBTxAddressIndex ==. a ^. DBAddressIndex
          )
    return a

-- | The addresses of the account among the given ones. The account reads
-- them on its network, and compares the addresses themselves, not their
-- text: a Bitcoin Cash address is found written without its prefix, or in
-- the legacy form of Bitcoin, as well as in the form hw stores.
addressesAmong :: (MonadUnliftIO m) => [Text] -> (DBAccountId, DBAccount) -> DB m [DBAddress]
addressesAmong addrs held@(_, acc) = withAnyNetwork (accountNetwork acc) $ \(_ :: Network n) ->
  storedAmong (mapMaybe (textToAddr @n) addrs) held

-- | The addresses of the account among the given addresses of its network.
-- They are looked for 'inListBatch' at a time: the sync asks about every
-- address of a pool whose balance changed, every one on its first sync,
-- and SQLite takes no more than 32766 of them in one query.
storedAmong :: (MonadUnliftIO m, HwNetwork n) => [Address n] -> (DBAccountId, DBAccount) -> DB m [DBAddress]
storedAmong = storedAmongBy inListBatch

-- | 'storedAmong', looking for the given number of addresses in each
-- query
storedAmongBy :: (MonadUnliftIO m, HwNetwork n) => Natural -> [Address n] -> (DBAccountId, DBAccount) -> DB m [DBAddress]
storedAmongBy batch addrs (accId, _) = do
  -- The text hw stores for each address
  let stored = addrToText <$> addrs
  fmap concat . flatForM (chunksOf (fromIntegral (max 1 batch)) stored) $ \some -> do
    rows <- select . from $ \a -> do
      where_ $
        a ^. DBAddressAccount ==. val accId
          &&. a ^. DBAddressAddress `in_` valList some
      return a
    return $ entityVal <$> rows

-- | The receiving addresses of the account that have a label, in the order
-- of the chain: what exportwallet writes
labelledAddresses :: (MonadUnliftIO m) => DBAccountId -> DB m [DBAddress]
labelledAddresses accId = do
  rows <- select . from $ \a -> do
    where_ $
      a ^. DBAddressAccount ==. val accId
        &&. a ^. DBAddressInternal ==. val False
        &&. a ^. DBAddressLabel !=. val ""
    orderBy [asc (a ^. DBAddressIndex)]
    return a
  return $ entityVal <$> rows

-- | Those of the addresses, among the addresses of the accounts, that
-- have transactions on the chain. The accounts are those of one network:
-- the same address on another network is another row, with a history of
-- its own.
usedAddresses :: (MonadUnliftIO m) => [DBAccountId] -> [Text] -> DB m [Text]
usedAddresses accIds addrs = do
  rows <- select . from $ \a -> do
    where_ $
      a ^. DBAddressAccount `in_` valList accIds
        &&. a ^. DBAddressAddress `in_` valList addrs
        &&. a ^. DBAddressBalanceTxs >. val 0
    return $ a ^. DBAddressAddress
  return $ unValue <$> rows

-- | The text of at most the given number of addresses of the account on
-- the chain that start with the text, oldest first, as the shell offers
-- them. A Bitcoin Cash address is typed without its prefix, so the text
-- is matched after the colon of the stored address when it has one.
addressesStarting :: (MonadUnliftIO m) => DBAccountId -> AddrType -> Text -> Natural -> DB m [Text]
addressesStarting accId addrType start atMost = do
  rows <-
    rawSql
      "select address from d_b_address where account = ? and internal = ? and substr(address, instr(address, ':') + 1, ?) = ? order by \"index\" limit ?"
      [P.toPersistValue accId, P.toPersistValue (isInternal addrType), P.toPersistValue (Text.length start), P.toPersistValue start, P.toPersistValue (rowLimit atMost :: Int)]
  return (unSingle <$> rows)

-- | The addresses of a chain of the account, newest first: those after
-- the index given, or the first ones, up to the count, or all of them
addressesAfter :: (MonadUnliftIO m) => DBAccountId -> AddrType -> Maybe Int -> Maybe Natural -> DB m [DBAddress]
addressesAfter = listedAddressesAfter UsualOrder

-- | The addresses of a chain of the account in the order of addresses,
-- the newest first, or in its reverse, from the first address on: those
-- after the index given in that order, or the first ones, up to the
-- count, or all of them. The key of an address ends with its index, so
-- either order reads the key from one of its ends.
listedAddressesAfter :: (MonadUnliftIO m) => ListingOrder -> DBAccountId -> AddrType -> Maybe Int -> Maybe Natural -> DB m [DBAddress]
listedAddressesAfter order accId addrType afterM countM =
  map entityVal <$> select (chainAddressesQuery order accId addrType noTagFilter afterM countM)

-- | The query of 'listedAddressesAfter', which walks the chain in the
-- order of addresses. With a filter of tags, it gives the addresses the
-- filter keeps, asking about each from the key of the tags
-- ('addressKept'), and stops as soon as it has the count.
chainAddressesQuery :: ListingOrder -> DBAccountId -> AddrType -> TagFilter -> Maybe Int -> Maybe Natural -> SqlQuery (SqlExpr (Entity DBAddress))
chainAddressesQuery order accId addrType kept afterM countM =
  from $ \a -> do
    where_ $
      a ^. DBAddressAccount ==. val accId
        &&. a ^. DBAddressInternal ==. val (isInternal addrType)
    when (isTagFiltered kept) $ where_ (addressKept kept a)
    forM_ afterM $ \index -> where_ $ afterIn newestLast (a ^. DBAddressIndex) (val index)
    orderBy [ascendingIn newestLast (a ^. DBAddressIndex)]
    forM_ countM $ limit . rowLimit
    return a
  where
    -- The index goes down in the usual order
    newestLast = turned order

-- | The addresses of a chain of the account that a filter of tags keeps,
-- in the order of addresses or in its reverse: those after the index
-- given in that order, or the first ones, up to the count, or all of
-- them. A filter that keeps everything gives every address.
--
-- The addresses of some tags are read from the rows of those tags, so
-- the listing reads them alone ('taggedAddressesAfter'). The addresses
-- without a tag have no such rows: the chain is walked, and each address
-- is asked about ('chainAddressesQuery'). Most addresses have no tag, so
-- the walk finds a page of them at once.
keptAddressesAfter :: (MonadUnliftIO m) => ListingOrder -> DBAccountId -> AddrType -> TagFilter -> Maybe Int -> Maybe Natural -> DB m [DBAddress]
keptAddressesAfter order accId addrType kept afterM countM
  | kept.keptUntagged || null kept.keptTags = map entityVal <$> select (chainAddressesQuery order accId addrType kept afterM countM)
  | otherwise = taggedAddressesAfter order accId addrType kept.keptTags afterM countM

-- | The addresses of a chain of the account that have any of the tags,
-- in the order of addresses or in its reverse: those after the index
-- given in that order, or the first ones, up to the count, or all of
-- them. Each comes once, however many of the tags it has.
--
-- The rows of the tags of the chain are read in the order of their key,
-- which is that of the addresses, and each gives its address by the key
-- of the addresses. So the listing reads the tagged addresses alone. A
-- chain of a hundred thousand addresses with ten tagged ones reads ten.
taggedAddressesAfter :: (MonadUnliftIO m) => ListingOrder -> DBAccountId -> AddrType -> [Tag] -> Maybe Int -> Maybe Natural -> DB m [DBAddress]
taggedAddressesAfter order accId addrType tags afterM countM =
  map entityVal <$> select (taggedAddressesQuery order accId addrType tags afterM countM)

-- | The query of 'taggedAddressesAfter'
taggedAddressesQuery :: ListingOrder -> DBAccountId -> AddrType -> [Tag] -> Maybe Int -> Maybe Natural -> SqlQuery (SqlExpr (Entity DBAddress))
taggedAddressesQuery order accId addrType tags afterM countM =
  distinct . from $ \(t `InnerJoin` a) -> do
    on $
      a ^. DBAddressAccount ==. t ^. DBAddressTagAccount
        &&. a ^. DBAddressInternal ==. t ^. DBAddressTagInternal
        &&. a ^. DBAddressIndex ==. t ^. DBAddressTagIndex
    where_ $
      t ^. DBAddressTagAccount ==. val accId
        &&. t ^. DBAddressTagInternal ==. val (isInternal addrType)
        &&. t ^. DBAddressTagTag `in_` valList (tagText <$> tags)
    forM_ afterM $ \index -> where_ $ afterIn newestLast (t ^. DBAddressTagIndex) (val index)
    orderBy [ascendingIn newestLast (t ^. DBAddressTagIndex)]
    forM_ countM $ limit . rowLimit
    return a
  where
    -- The index goes down in the usual order
    newestLast = turned order

-- | The row of an address of the account on the chain, the one --after
-- names, or why there is none
listedAddress :: (MonadUnliftIO m, HwNetwork n) => Network n -> DBAccountId -> AddrType -> Text -> ExceptT Failure (DB m) DBAddress
listedAddress net accId addrType text = do
  _ <- orFail $ textToAddrE net text
  rowM <- lift $ P.getBy (UniqueAddress accId text)
  case rowM of
    Just (Entity _ row)
      | dBAddressAccount row == accId && dBAddressInternal row == isInternal addrType -> return row
    _ -> failWith $ "The address " <> cs text <> " is not a " <> kind <> " address of the account"
  where
    kind = case addrType of
      AddrExternal -> "receiving"
      AddrInternal -> "change"

-- | Every address of the account, with its derivation path and its balance
allAddressesMap :: (MonadUnliftIO m, HwNetwork n) => Network n -> DBAccountId -> ExceptT Failure (DB m) (Map (Address n) SoftPath, Map (Address n) AddressBalance)
allAddressesMap net accId = do
  rows <- lift . select . from $ \a -> do
    where_ $
      a ^. DBAddressAccount ==. val accId
    return a
  res <- forM rows $ \(Entity _ row) -> do
    (addr, path) <- orFail $ fromDBAddr net row
    let bal = AddressBalance (dBAddressBalanceConfirmed row) (dBAddressBalanceUnconfirmed row) (dBAddressBalanceCoins row) (dBAddressBalanceTxs row) (dBAddressBalanceReceived row)
    return ((addr, path), (addr, bal))
  return (Map.fromList $ fst <$> res, Map.fromList $ snd <$> res)

-- | The derivation path of an address of the account, or Nothing for an
-- address that is not the account's
addressPath :: (MonadUnliftIO m, HwNetwork n) => DBAccountId -> Address n -> DB m (Maybe SoftPath)
addressPath accId addr = do
  rowM <- selectOne . from $ \a -> do
    where_ $
      a ^. DBAddressAddress ==. val (addrToText addr)
        &&. a ^. DBAddressAccount ==. val accId
    return (a ^. DBAddressInternal, a ^. DBAddressIndex)
  return $ (\(Value internal, Value index) -> chainPath internal index) <$> rowM

{- The addresses of a pool -}

-- | Every address of a pool, with its path in the pool and its balance:
-- the addresses of each account of the portfolio on the network, of
-- either kind. A summary of a transaction is made against all of them, so
-- that it tells what the transaction means to the portfolio.
poolAddressesMap :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT Failure (DB m) (Map (Address n) PoolPath, Map (Address n) AddressBalance)
poolAddressesMap pool = do
  accounts <- lift $ poolAccounts pool
  maps <- forM accounts $ \(accId, acc) -> do
    (paths, balances) <- allAddressesMap pool.poolNetwork accId
    return (Map.map (PoolPath (accountKind acc)) paths, balances)
  return (Map.unions (fst <$> maps), Map.unions (snd <$> maps))

-- | The path in the pool of an address of one of its accounts, with that
-- account, or Nothing for an address that is not the pool's
poolAddressPath :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Address n -> ExceptT Failure (DB m) (Maybe (DBAccountId, PoolPath))
poolAddressPath pool addr = lift $ do
  accounts <- poolAccounts pool
  found <- forM accounts $ \(accId, acc) ->
    fmap (\path -> (accId, PoolPath (accountKind acc) path)) <$> addressPath accId addr
  return (listToMaybe (catMaybes found))

-- | The addresses that belong to the pool, with their paths in it
poolPaths :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [Address n] -> ExceptT Failure (DB m) (Map (Address n) PoolPath)
poolPaths pool addrs = Map.fromList . catMaybes <$> mapM pathOf (nub addrs)
  where
    pathOf addr = fmap (\(_, path) -> (addr, path)) <$> poolAddressPath pool addr

-- | The row of an address of the pool, if one of its accounts has it
poolAddressRow :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Address n -> DB m (Maybe DBAddress)
poolAddressRow pool addr = Map.lookup addr <$> poolAddressRows pool [addr]

-- | The rows of those of the addresses that the pool has, by address:
-- each account of the pool is asked about all of them at once
-- ('storedAmong'). A listing of transactions reads the labels of its
-- addresses this way, in one query for each account and not in one for
-- each address of each transaction ('flatForM').
poolAddressRows :: (MonadUnliftIO m, HwNetwork n) => Pool n -> [Address n] -> DB m (Map (Address n) DBAddress)
poolAddressRows pool addrs = do
  accounts <- poolAccounts pool
  rows <- concat <$> mapM (storedAmong asked) accounts
  -- An address is of one account of the pool: were it in two, the first
  -- account would have it
  let byText = Map.fromListWith (\_ first -> first) [(dBAddressAddress row, row) | row <- rows]
  return $ Map.fromList [(addr, row) | addr <- asked, Just row <- [Map.lookup (addrToText addr) byText]]
  where
    asked = nubOrd addrs

-- | Whether an address is one of the pool
inPool :: (MonadUnliftIO m, HwNetwork n) => Pool n -> Address n -> DB m Bool
inPool pool addr = isJust <$> poolAddressRow pool addr

{- Derivation paths -}

-- | The path of the receiving chain below the key of an account: \/0
extDeriv :: SoftPath
extDeriv = Deriv :/ idx 0

-- | The path of the change chain below the key of an account: \/1
intDeriv :: SoftPath
intDeriv = Deriv :/ idx 1

-- | Whether the path of an address below the key of its account is on
-- the change chain: \/1\/i
isIntPath :: SoftPath -> Bool
isIntPath p =
  case pathToList p of
    [1, _] -> True
    _ -> False

-- | A derivation path as JSON and the signing data write it
pathText :: SoftPath -> Text
pathText = cs . pathToStr

-- | The derivation path of an address, from its chain and index. The index
-- is below 2^31, as the rows of the database hold and the paths the user
-- types are read ('readChainPath'): another is a bug, and fails by name
-- ('pathStep').
chainPath :: Bool -> Int -> SoftPath
chainPath internal index = (if internal then intDeriv else extDeriv) :/ pathStep index

-- | The chain and index of a derivation path, for one of the two chains
chainIndex :: SoftPath -> Maybe (AddrType, KeyIndex)
chainIndex path =
  case pathToList path of
    [0, i] -> Just (AddrExternal, i)
    [1, i] -> Just (AddrInternal, i)
    _ -> Nothing

-- | The chain and index of a path the user types, without the type of its
-- account ('readTypedChainPath' reads that): \/0\/i for the receiving
-- address i, \/1\/i for the change address i. Every other text is refused,
-- with the two forms: a hardened step, a third step, another chain, or an
-- index of 2^31 or more, which BIP32 keeps for hardened steps. The index is read here and not by the
-- path parser of haskoin-core, which reads it as a 32-bit number modulo
-- 2^32, and would take \/0\/4294967296 for \/0\/0.
readChainPath :: Text -> Either String (AddrType, KeyIndex)
readChainPath text =
  case Text.splitOn "/" text of
    ["", chain, index]
      | Just addrType <- lookup chain [("0", AddrExternal), ("1", AddrInternal)],
        Just i <- readNatural index,
        i < 0x80000000 ->
          Right (addrType, fromIntegral i)
    _ -> Left (notChainPath text)

-- | The refusal of a path typed that is not that of an address, with the
-- two forms and the largest index. One sentence serves every path that is
-- refused: it states the whole rule, and picks no reason by the look of
-- the path.
notChainPath :: Text -> String
notChainPath text = "The path " <> cs text <> " is not that of an address: /0/i is the receiving address i, and /1/i the change address i, where i is 2147483647 at most"

-- | Whether a word has the shape of a path that 'readChainPath' reads or
-- refuses: a slash, and nothing but digits, slashes and the m, h and '
-- of a BIP32 path. So 0\/3 and m\/0\/3 are paths, refused with the forms to
-- write, rather than names of files.
isChainPathShaped :: Text -> Bool
isChainPathShaped text = Text.elem '/' text && Text.all (`elem` ("0123456789/mMhH'" :: String)) text

-- | The type of account a path the user types starts with, if any, then
-- the path, as the views write it ('Haskoin.Wallet.Keys.poolPathText'):
-- bip84\/0\/3, or \/0\/3 without the type. Nothing for a word that is no path: neither of the
-- shape of 'isChainPathShaped', nor that shape after a word of the form
-- bipN. A path names an address of a portfolio only with its type, as a
-- portfolio has an address at \/0\/3 in each of its accounts on a network.
-- So what a view shows can be typed back. Without the type, the command
-- picks the account from its options. A type hw holds no account of,
-- such as bip49, is refused with the types it does hold, and so is a path
-- 'readChainPath' refuses, which the refusal names as typed, with its type.
readTypedChainPath :: Text -> Maybe (Either String (Maybe AccountKind, AddrType, KeyIndex))
readTypedChainPath text
  | isChainPathShaped text = Just (untyped <$> readChainPath text)
  | isTypeName typeName && isChainPathShaped rest && Text.isPrefixOf "/" rest = Just $ do
      kind <- maybe (Left unknownType) Right (kindNamed typeName)
      (addrType, index) <- either (const (Left (notChainPath text))) Right (readChainPath rest)
      return (Just kind, addrType, index)
  | otherwise = Nothing
  where
    (typeName, rest) = Text.breakOn "/" text
    untyped (addrType, index) = (Nothing, addrType, index)
    -- bip and digits, in any case, as the types are named
    isTypeName name = case Text.splitAt 3 (Text.toLower name) of
      ("bip", digits) -> not (Text.null digits) && Text.all isDigit digits
      _ -> False
    unknownType =
      "The path "
        <> cs text
        <> " is of no type of account hw holds: a path starts with "
        <> cs (Text.intercalate " or " kindNames)
        <> ", such as bip84/0/3, or with no type, such as /0/3"

-- | The derivation path of a row
addrPath :: DBAddress -> SoftPath
addrPath addr = chainPath (dBAddressInternal addr) (dBAddressIndex addr)

-- | The derivation path of an address of an answer
addressViewPath :: AddressView -> SoftPath
addressViewPath addr = chainPath (addressViewInternal addr) (addressViewIndex addr)

-- | Where the address of a row is in its portfolio: the type of its account
-- and its path below the key of that account (the type t'PoolPath'). A
-- portfolio has up to two accounts on a network, so the path of the row
-- alone does not tell its address. The row does not store the type. The
-- form of the address tells it, since each type of account has addresses of
-- one form ('addressKind'), and hw reads it so rather than look up the
-- account. Nothing for an address that does not read on the network given,
-- which hw never stores.
addrPoolPath :: AnyNetwork -> DBAddress -> Maybe PoolPath
addrPoolPath net = addressViewPoolPath net . addressView

-- | Where an address of an answer is in its portfolio, told as
-- 'addrPoolPath' tells it for a row
addressViewPoolPath :: AnyNetwork -> AddressView -> Maybe PoolPath
addressViewPoolPath (AnyNetwork (_ :: Network n)) addr = do
  address <- textToAddr @n (addressViewAddress addr)
  kind <- addressKind address
  return (PoolPath kind (addressViewPath addr))

-- | The address of a row with its derivation path
fromDBAddr :: (HwNetwork n) => Network n -> DBAddress -> Either String (Address n, SoftPath)
fromDBAddr net row = (,addrPath row) <$> textToAddrE net (dBAddressAddress row)

-- | The address the public key of an account derives at an index of one
-- of its chains, whether the wallet holds it or not: what show and
-- signmsg take a path for. They need no row, so they work on a computer
-- that never gave the address out, such as the offline one. An index
-- whose child key is invalid has no address, as BIP32 says, and is
-- refused.
derivedAddressAt :: (Monad m) => DBAccount -> AddrType -> KeyIndex -> ExceptT Failure m (On Address)
derivedAddressAt acc addrType index =
  liftMaybe (failureSaying invalidIndex) (derivedAddress acc addrType index)
  where
    kind = accountKind acc
    invalidIndex =
      "There is no address at "
        <> chainPathText (Just kind) addrType index
        <> ": the key at that index is invalid, and the chain skips it"

-- | The address the public key of an account derives at an index of one
-- of its chains, on the network of the account, or Nothing when the
-- child key at that index is invalid ('deriveChainAddress')
derivedAddress :: DBAccount -> AddrType -> KeyIndex -> Maybe (On Address)
derivedAddress acc addrType index = case accountNetwork acc of
  AnyNetwork net -> On net <$> deriveChainAddress (accountKind acc) (accountXPubKey acc) (addrDeriv addrType) index

-- | The address of a chain of an account of the kind at an index, or
-- Nothing when the child key at that index is invalid, where BIP32 says
-- to skip the index
deriveChainAddress :: (HwNetwork n) => AccountKind -> XPubKey -> SoftPath -> KeyIndex -> Maybe (Address n)
deriveChainAddress kind = deriveChainAddressBy (keyAddress kind)

-- | 'deriveChainAddress', with the address of a key given by the function:
-- for the accounts hw does not hold, whose addresses are of no kind of
-- 'AccountKind'. Nothing as well when the function gives the key no
-- address, as for a kind of address the network does not have.
--
-- The key of an account comes from outside, from a wallet file or the
-- database, so the derivation gives an error value, as haskoin-core's
-- 'derivePubPath' does. An index of 2^31 or more has no address either:
-- it is no step of a path.
deriveChainAddressBy :: (XPubKey -> Maybe (Address n)) -> XPubKey -> SoftPath -> KeyIndex -> Maybe (Address n)
deriveChainAddressBy addressOf pub chain i = do
  step <- pathIndex i
  addressOf =<< eitherToMaybe (derivePubPath (chain :/ step) pub)

-- | The addresses of a chain of the public key of an account of the kind
-- from an index, as many as asked, with their indices; an index with an
-- invalid child key is left out
chainAddresses :: (HwNetwork n) => AccountKind -> XPubKey -> SoftPath -> Natural -> Natural -> [(Address n, KeyIndex)]
chainAddresses kind = chainAddressesBy (keyAddress kind)

-- | 'chainAddresses', with the address of a key given by the function
chainAddressesBy :: (XPubKey -> Maybe (Address n)) -> XPubKey -> SoftPath -> Natural -> Natural -> [(Address n, KeyIndex)]
chainAddressesBy addressOf pub chain firstIndex howMany =
  [ (addr, i)
  | i <- genericTake howMany [fromIntegral firstIndex ..],
    Just addr <- [deriveChainAddressBy addressOf pub chain i]
  ]

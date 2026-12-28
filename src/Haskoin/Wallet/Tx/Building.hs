{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | Building the wallet's transactions around the coin selection of
-- "Haskoin.Wallet.Tx.CoinSelection".
--
-- A payment is made from a pool: the coins of a portfolio on one network,
-- those of its BIP44 account and of its BIP84 account together. One
-- transaction can therefore spend coins of both types.
--
-- 'buildTxSignData' is the entry point of preparetx. It fetches what the
-- builder needs from the database ('fetchWalletCoins'), chooses the coins
-- and the type of the change ('chooseWithChange'), finds the change
-- address once it knows them ('ChangeTo'), assembles the transaction
-- ('assemblePayment'), and fetches the transactions the chosen coins come
-- from. 'buildWalletTx' does the two pure steps at once, with a change
-- address given in advance.
--
-- 'CoinControl' says whether the user chose the coins of the payment, and
-- what becomes of the coins chosen: every one is spent, or the strategy
-- selects among them as it does among the coins of the pool.
--
-- The change of a payment goes to a new change address of the portfolio,
-- of the first type that applies ('changeKindRule'):
--
-- 1. the type the command asks for;
-- 2. the type of the coins the payment spends, when they are all of one
--    type;
-- 3. the default type of the configuration, when the coins are of both
--    types, which is bip44 unless the user set another.
--
-- Change of the type of the coins keeps a payment within one type, so
-- that it does not tell an observer that two types of addresses belong
-- to one wallet. A payment that already mixes them has nothing left to
-- hide, and takes the type the user prefers. The fee depends on the type
-- of the change, and the coins on the fee, so the coins are chosen for
-- one type first and again when they call for the other
-- ('chooseWithChange').
--
-- The user may send the change back to an address of the portfolio
-- instead ('ChangeTo'). The address is named in advance, or it is that of
-- the largest coin the payment spends, or of the smallest one, among the
-- coins of the type of the change ('spentCoinAddress'). That form exists
-- because the user cannot know in advance which coins the strategy will
-- select. The type of the change still follows the rule above, so the fee
-- is counted once, for the output the change gets.
--
-- The builder knows nothing of tags. With --tag-change, a new change
-- address takes the tags of the coins of its payment once the transaction
-- is kept ('Haskoin.Wallet.Database.PendingTx.changeTakesTags'), so the
-- change of a group of addresses stays in the group.
module Haskoin.Wallet.Tx.Building
  ( BuiltTx (..),
    PreparedPayment (..),
    WalletCoins (..),
    candidateCoins,
    ChosenPayment (..),
    ChangeTo (..),
    CoinControl (..),
    buildTxSignData,
    buildWalletTx,
    choosePayment,
    chooseWithChange,
    changeKindRule,
    SpentCoinPick (..),
    spentCoinAddress,
    assemblePayment,
    spentAddresses,
    fetchWalletCoins,
    coinWithPath,
    recipientsPayFee,
  )
where

import Conduit (MonadUnliftIO)
import Control.Arrow (second)
import Control.Monad (forM_, when, zipWithM)
import Control.Monad.Except
import Control.Monad.State
import Data.List (maximumBy, nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.String.Conversions (cs)
import Data.Word (Word32, Word64)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Config (Config)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account (defaultKindOn)
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.PendingTx (changeAddress)
import Haskoin.Wallet.Failure (Failure, failWith, failureSaying, orFail)
import Haskoin.Wallet.Keys (AccountKind, PoolPath (..), checkKindOnNetwork, kindName)
import Haskoin.Wallet.Network (HwNetwork)
import Haskoin.Wallet.Tags (Tag)
import Haskoin.Wallet.Tx.CoinSelection
import Haskoin.Wallet.Tx.LockTime (withHeader)
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Size (accountOutputKind, checkFeeRate, checkStandardSize, outputDustLimit, recipientOutputKind)
import Haskoin.Wallet.Util (liftMaybe, randomShuffle, safeSubtract)
import Numeric.Natural (Natural)
import System.Random (StdGen, splitGen)

{- Types -}

-- | What the builder needs from the wallet database
data WalletCoins n = WalletCoins
  { -- | The spendable coins of the pool, of either kind
    coins :: ![Store.Unspent n],
    -- | The path in the pool of every address holding one of the coins
    coinPaths :: !(Map (Address n) PoolPath),
    -- | The recipients that are addresses of the pool, with their paths
    recipientPaths :: !(Map (Address n) PoolPath)
  }
  deriving (Eq, Show)

-- | A payment whose coins are chosen, before its outputs are assembled
-- around the address of its change
data ChosenPayment n = ChosenPayment
  { -- | The coins, the change and the fee
    selection :: !(Selection n),
    -- | The recipients with what they get, less their share of the fee
    -- when they pay it
    paidRecipients :: ![(Address n, Natural)],
    -- | The type of the change output the fee was counted for
    changeType :: !AccountKind,
    -- | What is left of the generator, which shuffles the outputs
    outputGen :: !StdGen
  }
  deriving (Show)

-- | Where the change of a payment goes
data ChangeTo n
  = -- | To a new change address of the portfolio: of the type given, when
    -- the command asks for one (--change-type), or else of the type the
    -- coins call for ('changeKindRule')
    NewChangeAddress !(Maybe AccountKind)
  | -- | To the address given (--change-back ADDRESS), which must be an
    -- address of the portfolio on the network of the payment. Any other
    -- address is refused: change sent elsewhere would be a payment, and
    -- the builder would not know it as the wallet's.
    ChangeBackTo !(Address n)
  | -- | To the address of the largest coin the payment spends
    -- (--change-back largest), among the coins of the type of the change.
    -- That type is the one given (--change-type), or else the one the
    -- coins call for, as for a new change address. A payment with change
    -- that spends no coin of that type is refused ('spentCoinAddress').
    ChangeToLargestCoin !(Maybe AccountKind)
  | -- | To the address of the smallest coin the payment spends
    -- (--change-back smallest), among the coins of the type of the
    -- change: the mirror of the form above, with the same rules
    ChangeToSmallestCoin !(Maybe AccountKind)
  deriving (Eq, Show)

-- | Which coin of a payment gives the address of its change, with
-- --change-back largest or smallest
data SpentCoinPick = LargestSpent | SmallestSpent
  deriving (Eq, Show)

-- | The word of --change-back that asks for the pick
spentCoinWord :: SpentCoinPick -> String
spentCoinWord LargestSpent = "largest"
spentCoinWord SmallestSpent = "smallest"

-- | A payment preparetx built, ready to be kept as a pending transaction
data PreparedPayment n = PreparedPayment
  { signData :: !(TxSignData n),
    -- | The address the change goes to, when the payment has change: a
    -- new change address, or the one --change-back gives. The command
    -- refuses a payment whose change goes to an address it also pays
    -- ('Haskoin.Wallet.Tx.Recipient.checkChangeApart').
    changePaid :: !(Maybe (Address n)),
    -- | The address the user chose for the change with --change-back: the
    -- one named, or that of the largest or of the smallest coin, when the
    -- payment has change. Such an address may be used already, or be the
    -- change of another pending transaction, and the import takes it all
    -- the same ('Haskoin.Wallet.Database.PendingTx.importPreparedTx').
    -- It keeps the tags it has. Nothing for a new change address, which
    -- must be free.
    changeChosen :: !(Maybe (Address n))
  }
  deriving (Eq, Show)

-- | A transaction built by the wallet, before the transactions it spends
-- from are fetched
data BuiltTx n = BuiltTx
  { tx :: !(Tx n),
    -- | The coins the transaction spends, in the order of its inputs
    spentCoins :: ![Store.Unspent n],
    inputPaths :: ![PoolPath],
    outputPaths :: ![PoolPath]
  }
  deriving (Eq, Show)

-- | Coin control: whether the user chose the coins of a payment, and what
-- the builder does with the coins chosen
data CoinControl
  = -- | No coin control: the strategy selects among every spendable coin
    -- of the pool
    NoCoinControl
  | -- | Every chosen coin is spent, whatever the strategy, even one worth
    -- less than the fee of its input
    SpendChosen ![OutPoint]
  | -- | The strategy selects among the chosen coins as it does among every
    -- coin without coin control (--select): only what the payment needs is
    -- spent, and a chosen coin worth less than the fee of its input is left
    SelectAmongChosen ![OutPoint]
  deriving (Eq, Show)

{- Fetching from the database -}

-- | The signing data of a transaction paying the recipients from the
-- coins of the pool. The coins may be narrowed to one type (--coin-type).
-- The coins a tag locks are among them only for the tags the payment
-- names ("Haskoin.Wallet.Database.Coin".'spendableCoinsOpening').
-- The change address is found only for a payment with change, once its
-- coins and its type are chosen. So --change-back largest refuses nothing
-- when the payment has no change: there is nothing to send back.
buildTxSignData ::
  (MonadUnliftIO m, HwNetwork n) =>
  Config ->
  StdGen ->
  CoinSelection ->
  Pool n ->
  -- | The one type of coins the payment may spend, or any
  Maybe AccountKind ->
  -- | The recipients and their amounts
  [(Address n, Natural)] ->
  -- | Fee per virtual byte
  Natural ->
  -- | Lock time
  Word32 ->
  FeePayer ->
  -- | Minimum confirmations of the coins
  Natural ->
  -- | The tags the payment names with --spend-from-tag, whose locks it
  -- opens
  [Tag] ->
  CoinControl ->
  ChangeTo n ->
  ExceptT Failure (DB m) (PreparedPayment n)
buildTxSignData cfg gen strategy pool coinKindM recipients feeByte lockTime payer minConf opened coinControl changeTo = do
  let net = pool.poolNetwork
  when (null recipients) $ failWith "No recipients provided"
  found <- fetchWalletCoins pool coinKindM (fst <$> recipients) minConf opened
  -- The address the change goes back to, when the user names one: its
  -- type is the type of the change
  namedBack <- case changeTo of
    ChangeBackTo addr -> do
      path <-
        liftMaybe (failureSaying "The change can only go back to an address of the portfolio, on the network of the payment")
          . fmap snd
          =<< poolAddressPath pool addr
      return (Just (addr, path))
    NewChangeAddress asked -> do
      orFail $ mapM_ (checkKindOnNetwork net) asked
      return Nothing
    ChangeToLargestCoin asked -> do
      orFail $ mapM_ (checkKindOnNetwork net) asked
      return Nothing
    ChangeToSmallestCoin asked -> do
      orFail $ mapM_ (checkKindOnNetwork net) asked
      return Nothing
  let fixedKind = case changeTo of
        ChangeBackTo _ -> pathKind . snd <$> namedBack
        NewChangeAddress asked -> asked
        ChangeToLargestCoin asked -> asked
        ChangeToSmallestCoin asked -> asked
  chosen <- orFail $ chooseWithChange gen strategy found recipients feeByte payer coinControl fixedKind (defaultKindOn cfg net)
  change <-
    if chosen.selection.changeAmount > 0
      then Just <$> changeOutputAddress found chosen namedBack
      else return Nothing
  built <- orFail $ assemblePayment net found chosen change lockTime
  spentFrom <- coinParents (coinsSpentBy built.tx found.coins)
  let signData = TxSignData built.tx spentFrom built.inputPaths built.outputPaths (Just feeByte) Nothing [] noLabel
      changeChosen = case changeTo of
        ChangeBackTo addr -> Just addr
        ChangeToLargestCoin _ -> fst <$> change
        ChangeToSmallestCoin _ -> fst <$> change
        NewChangeAddress _ -> Nothing
  return PreparedPayment {signData, changePaid = fst <$> change, changeChosen}
  where
    -- The address the change of the coins chosen goes to, with its path:
    -- that of the largest or of the smallest coin, the one named, or else
    -- a new one
    changeOutputAddress found chosen namedBack = case changeTo of
      ChangeToLargestCoin _ ->
        liftMaybe (failureSaying (noCoinOfChangeType LargestSpent chosen.changeType)) (spentCoinAddress LargestSpent found chosen)
      ChangeToSmallestCoin _ ->
        liftMaybe (failureSaying (noCoinOfChangeType SmallestSpent chosen.changeType)) (spentCoinAddress SmallestSpent found chosen)
      _ -> maybe (newChange chosen.changeType) return namedBack
    -- A new change address of the pool, of the type of the change
    newChange kind = do
      row <- changeAddress cfg pool kind
      (addr, path) <- orFail $ fromDBAddr pool.poolNetwork row
      return (addr, PoolPath kind path)

-- | The refusal of --change-back largest or smallest when the payment
-- spends no coin of the type of its change. That can only happen with --change-type:
-- without it, the change takes the type of the coins spent, or the
-- default type when they mix both, so one of them is always of that type.
-- The message gives the two ways out. --coin-type spends coins of the type
-- asked alone, and without --change-type the coins set the type.
noCoinOfChangeType :: SpentCoinPick -> AccountKind -> String
noCoinOfChangeType pick kind =
  "The payment spends no "
    <> name
    <> " coin, so --change-back "
    <> spentCoinWord pick
    <> " has no address of the type --change-type asks for. Add --coin-type "
    <> name
    <> " to spend only "
    <> name
    <> " coins, or leave out --change-type."
  where
    name = cs (kindName kind)

-- | The address of the largest coin a payment spends, or of the smallest
-- one, among the coins of the type of its change, with its path: where
-- --change-back largest or smallest sends the change. Of coins of equal
-- value, the one at the lowest path wins, so the answer never depends on
-- the order the strategy drew them in. The lowest path puts a receiving address before a change address,
-- and a lower index first. Nothing when the payment spends no coin of
-- that type: the change cannot go to an address of the other type, since
-- the fee was counted for an output of this one.
--
-- The user cannot name such an address in advance, since the strategy
-- selects the coins. Picking among the coins of one type, and not the
-- largest of all, keeps the rule that sets the type of the change the
-- same with or without --change-back. The rejected alternative, the
-- largest coin of any type, would override the default type in a payment
-- that mixes both, and would need the fee counted again.
--
-- smallest is the mirror of largest. It sends the change to the address
-- that held the least, which a user who gathers small coins may want to
-- top up, where largest keeps the funds at the address that held the
-- most.
spentCoinAddress :: SpentCoinPick -> WalletCoins n -> ChosenPayment n -> Maybe (Address n, PoolPath)
spentCoinAddress pick found chosen =
  case spentOfChangeType found chosen of
    [] -> Nothing
    candidates -> Just (addressOf (maximumBy (comparing rank) candidates))
  where
    -- The highest value first, or the lowest, then the lowest path
    rank (value, _, path) = case pick of
      LargestSpent -> (Right value, Down path)
      SmallestSpent -> (Left (Down value), Down path)
    addressOf (_, addr, path) = (addr, path)

-- | The coins a payment spends that are of the type of its change, each
-- with its value, its address and the path of that address
spentOfChangeType :: WalletCoins n -> ChosenPayment n -> [(Word64, Address n, PoolPath)]
spentOfChangeType found chosen =
  [ (coin.value.get, addr, path)
  | coin <- chosen.selection.selected,
    Just addr <- [coin.address],
    Just path <- [Map.lookup addr found.coinPaths],
    pathKind path == chosen.changeType
  ]

-- | Fetch the spendable coins of the pool with their paths, those of one
-- type alone when one is given, and the paths of the recipients that are
-- its own addresses. The coins a tag locks are fetched for the tags
-- given only.
fetchWalletCoins ::
  (MonadUnliftIO m, HwNetwork n) =>
  Pool n ->
  -- | The one type of coins to fetch, or any
  Maybe AccountKind ->
  -- | The recipients
  [Address n] ->
  -- | Minimum confirmations of the coins
  Natural ->
  -- | The tags whose locks are open
  [Tag] ->
  ExceptT Failure (DB m) (WalletCoins n)
fetchWalletCoins pool coinKindM recipients minConf opened = do
  spendable <- spendableCoinsOpening opened pool minConf
  let coins = filter (\coin -> maybe True (== coinKind coin) coinKindM) spendable
  coinPaths <- Map.fromList <$> mapM (coinWithPath pool) coins
  recipientPaths <- poolPaths pool recipients
  return WalletCoins {coins, coinPaths, recipientPaths}

-- | The address of a coin of the pool, with its path in the pool
coinWithPath ::
  (MonadUnliftIO m, HwNetwork n) =>
  Pool n -> Store.Unspent n -> ExceptT Failure (DB m) (Address n, PoolPath)
coinWithPath pool coin = do
  addr <- orFail $ maybeToEither "A spendable coin has no address" coin.address
  found <- poolAddressPath pool addr >>= liftMaybe (failureSaying "A spendable coin has no derivation path")
  return (addr, snd found)

{- Building -}

-- | The fee rate at which spending a coin is expected to cost in the future,
-- in satoshis per virtual byte: the value Bitcoin Core uses. It only weighs
-- consolidating small coins now against spending them later, so it is not a
-- setting of the user.
longTermRate :: Word64
longTermRate = 10

-- | Build a transaction paying the recipients from the wallet's coins, its
-- change, if any, at the given change address: 'choosePayment' for the
-- type of that address, then 'assemblePayment'
buildWalletTx ::
  (HwNetwork n) =>
  Network n ->
  StdGen ->
  CoinSelection ->
  WalletCoins n ->
  -- | The change address, with its path
  (Address n, PoolPath) ->
  -- | The recipients and their amounts
  [(Address n, Natural)] ->
  -- | Fee per virtual byte
  Natural ->
  -- | Lock time
  Word32 ->
  FeePayer ->
  CoinControl ->
  Either String (BuiltTx n)
buildWalletTx net gen strategy found change recipients feeByte lockTime payer coinControl = do
  chosen <- choosePayment gen strategy found recipients feeByte payer coinControl (pathKind (snd change))
  assemblePayment net found chosen (Just change) lockTime

-- | The type of the change of a payment that spends the coins, when no
-- option names it: the type of the coins when they are all of one type,
-- or else the default type given, that of the configuration. A payment of
-- one type keeps its change in that type. One that mixes the types
-- already links them, and takes the type the user prefers.
changeKindRule :: AccountKind -> [Store.Unspent n] -> AccountKind
changeKindRule defaultKind spent = case coinKinds spent of
  [only] -> only
  _ -> defaultKind

-- | Choose the coins of a payment and the type of its change together.
-- With a type given, by --change-type or by the address of --change-back,
-- the coins are chosen for it ('choosePayment'). Without one, the type
-- follows from the coins ('changeKindRule'), and the coins from the fee,
-- which the type of the change is a part of.
--
-- When the candidates are all of one type, the change is of that type and
-- the coins are chosen once. When they are of both, the coins are chosen
-- for the default type first. If the coins chosen turn out to be all of
-- the other type, the rule gives the change that type, so the coins are
-- chosen again, among the candidates of that type alone and for change of
-- that type. Those candidates held the first choice, so they cover the
-- payment, and the second choice is of one type, as the rule wants.
chooseWithChange ::
  StdGen ->
  CoinSelection ->
  WalletCoins n ->
  -- | The recipients and their amounts
  [(Address n, Natural)] ->
  -- | Fee per virtual byte
  Natural ->
  FeePayer ->
  CoinControl ->
  -- | The type of the change, when the command fixes it
  Maybe AccountKind ->
  -- | The default type, for a payment of coins of both types
  AccountKind ->
  Either String (ChosenPayment n)
chooseWithChange gen strategy found recipients feeByte payer coinControl fixedKind defaultKind =
  case fixedKind of
    Just kind -> choose found coinControl kind
    Nothing -> do
      candidates <- candidateCoins found.coins coinControl
      case coinKinds candidates of
        [only] -> choose found coinControl only
        _ -> do
          first <- choose found coinControl defaultKind
          case changeKindRule defaultKind first.selection.selected of
            kind
              | kind == defaultKind -> return first
              | otherwise -> choose (ofKind kind found) (controlOfKind kind coinControl) kind
  where
    choose from control = choosePayment gen strategy from recipients feeByte payer control
    ofKind kind from = from {coins = filter ((== kind) . coinKind) from.coins}
    -- The coins chosen under coin control that are of the kind
    controlOfKind kind control =
      let kept outpoints = [coin.outpoint | coin <- found.coins, coin.outpoint `elem` outpoints, coinKind coin == kind]
       in case control of
            NoCoinControl -> NoCoinControl
            SpendChosen outpoints -> SpendChosen (kept outpoints)
            SelectAmongChosen outpoints -> SelectAmongChosen (kept outpoints)

-- | The coins a payment may spend: every spendable coin of the pool, or
-- those chosen under coin control
candidateCoins :: [Store.Unspent n] -> CoinControl -> Either String [Store.Unspent n]
candidateCoins coins control = case control of
  NoCoinControl -> Right coins
  SpendChosen chosen -> controlledCoins coins chosen
  SelectAmongChosen chosen -> controlledCoins coins chosen

-- | Choose the coins of a payment to the recipients among the wallet's
-- coins, for change of the type given: by the strategy, or as coin control
-- says ('CoinControl'). When the recipients pay the fee, it is deducted
-- from their amounts in equal parts, the first recipient also paying the
-- remainder. A fee rate of zero is refused: the network would not relay
-- the transaction. So is a recipient paid less than the dust limit of its
-- output ('outputDustLimit'), and a payment that takes more coins than a
-- transaction nodes relay can hold ('checkStandardSize').
choosePayment ::
  StdGen ->
  CoinSelection ->
  WalletCoins n ->
  -- | The recipients and their amounts
  [(Address n, Natural)] ->
  -- | Fee per virtual byte
  Natural ->
  FeePayer ->
  CoinControl ->
  -- | The type of the change output
  AccountKind ->
  Either String (ChosenPayment n)
choosePayment gen strategy found recipients feeByte payer coinControl changeType = do
  when (null recipients) $ Left "No recipients provided"
  checkFeeRate feeByte
  -- The coin selection draws from a generator of its own; the outputs are
  -- shuffled with what is left
  let (drawGen, outputGen) = splitGen gen
  selection <- case coinControl of
    NoCoinControl -> selectCoins strategy drawGen payment found.coins
    SpendChosen chosen -> spendCoins payment =<< controlledCoins found.coins chosen
    SelectAmongChosen chosen -> selectCoins strategy drawGen payment =<< controlledCoins found.coins chosen
  paidRecipients <- case payer of
    SenderPays -> return recipients
    RecipientsPay -> do
      -- A fee at or above the amount leaves the recipients nothing
      when (selection.paid == 0) $ Left ("The fee takes the whole amount of the recipients, who would get nothing. Raise their amounts, " <> senderPays)
      recipientsPayFee (payment.amount - selection.paid) recipients
  -- The change is never below the dust limit: below it, it goes to the fee
  forM_ paidRecipients $ \(addr, amount) ->
    when (amount < dustOf addr) $ Left (belowDustLimit amount (dustOf addr))
  checkStandardSize
    (coinInput <$> selection.selected)
    (payment.outputKinds <> [changeOutput | selection.changeAmount > 0])
  return ChosenPayment {selection, paidRecipients, changeType, outputGen}
  where
    -- The change is an output of the type given
    changeOutput = accountOutputKind changeType
    -- The dust limit of the output that pays an address
    dustOf addr = outputDustLimit (recipientOutputKind addr)
    payment =
      Payment
        { changeKind = changeType,
          rates = FeeRates {feeRate = fromIntegral feeByte, longTermFeeRate = longTermRate},
          payer,
          dust = fromIntegral (outputDustLimit changeOutput),
          outputKinds = recipientOutputKind . fst <$> recipients,
          amount = sum $ fromIntegral . snd <$> recipients
        }

-- | What a payment is refused with when a recipient would get less than
-- the dust limit of its output: the amount, after its share of the fee
-- when the recipients pay it, and the limit. The limit depends on the kind
-- of the address, 546 satoshis for a legacy one and 294 for a native
-- SegWit one, so the message gives it. It said only that an output was
-- smaller than the dust value before, and the user had to find which
-- value.
belowDustLimit :: Natural -> Natural -> String
belowDustLimit amount limit =
  "A recipient would get "
    <> show amount
    <> " satoshis, less than the dust limit of "
    <> show limit
    <> " satoshis for its kind of address. Nodes do not relay an output that small"

-- | The addresses the chosen coins come from, each once, in the order of
-- the coins
spentAddresses :: ChosenPayment n -> [Address n]
spentAddresses chosen = nub $ mapMaybe (.address) chosen.selection.selected

-- | The transaction of a payment whose coins are chosen: its recipients,
-- and its change at the given address, in an order drawn at random, with
-- the lock time given (see "Haskoin.Wallet.Tx.LockTime"). A payment with
-- change needs the address, which must be of the type the coins were
-- chosen for; one without ignores it. Every output to the wallet, the
-- change and a recipient of the portfolio, has its path, and so has every
-- input.
assemblePayment :: forall n. (HwNetwork n) => Network n -> WalletCoins n -> ChosenPayment n -> Maybe (Address n, PoolPath) -> Word32 -> Either String (BuiltTx n)
assemblePayment net found chosen changeM lockTime = do
  change <- case (chosen.selection.changeAmount, changeM) of
    (0, _) -> Right []
    (amount, Just (addr, path))
      | pathKind path == chosen.changeType -> Right [((addr, amount), path)]
      | otherwise -> Left ("The change address is not a " <> cs (kindName chosen.changeType) <> " address, the type the fee was counted for")
    (_, Nothing) -> Left "The payment has change, and no address for it"
  let outputs = (fst <$> change) <> (second fromIntegral <$> chosen.paidRecipients)
      shuffledOutputs = evalState (randomShuffle outputs) chosen.outputGen
  tx <- withHeader net lockTime <$> buildAddrTx ((.outpoint) <$> chosen.selection.selected) (recipientText <$> shuffledOutputs)
  inputPaths <- nub <$> mapM coinPath chosen.selection.selected
  let outputPaths =
        nub $ (snd <$> change) <> mapMaybe ((`Map.lookup` found.recipientPaths) . fst) chosen.paidRecipients
  return BuiltTx {tx, spentCoins = chosen.selection.selected, inputPaths, outputPaths}
  where
    -- The builder of haskoin takes the recipients as address text
    recipientText (addr, amount) = (addrToText addr, Satoshi amount)
    coinPath :: Store.Unspent n -> Either String PoolPath
    coinPath coin = do
      addr <- maybeToEither "A chosen coin has no address" coin.address
      maybeToEither "A chosen coin has no derivation path" $ Map.lookup addr found.coinPaths

-- | The coins chosen under coin control, among the spendable coins of the
-- pool, those of one type when the payment is narrowed to it. Every chosen
-- coin must be one of them: the command checks it first, and tells which
-- are not and why.
controlledCoins :: [Store.Unspent n] -> [OutPoint] -> Either String [Store.Unspent n]
controlledCoins coins control
  | length controlled < length (nub control) = Left "A chosen coin does not exist or is not spendable"
  | otherwise = Right controlled
  where
    controlled = filter ((`elem` control) . (.outpoint)) coins

-- | Deduct the fee from the recipients in equal parts; the first recipient
-- also pays the remainder, like Bitcoin Core. A recipient whose share is
-- more than its amount is refused by that amount, in satoshis as the
-- other refusals of the builder give their amounts: the builder knows no
-- network to write its address with, and no unit of the command.
recipientsPayFee :: Word64 -> [(Address n, Natural)] -> Either String [(Address n, Natural)]
recipientsPayFee fee recipients = zipWithM pay (remainder : repeat 0) recipients
  where
    (each, remainder) = fromIntegral fee `quotRem` fromIntegral (length recipients) :: (Natural, Natural)
    pay extra (addr, amount) =
      (addr,) <$> maybeToEither (shareRefused amount (each + extra)) (amount `safeSubtract` (each + extra))
    shareRefused amount share =
      "The recipient paid " <> show amount <> " satoshis would pay " <> show share <> " satoshis of the fee, more than it gets. Raise its amount, " <> senderPays

-- | The way out of a fee the recipients cannot pay: the sender pays it
senderPays :: String
senderPays = "or leave out --recipients-pay for the sender to pay the fee"

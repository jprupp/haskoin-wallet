{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | The summary of a transaction: what it means to a portfolio on its
-- network (the type t'TxSummary'), what a summary tells by itself, and
-- its JSON.
--
-- A summary holds the type and the amount of the transaction, its fee,
-- and the inputs and outputs that are the portfolio's. It is what the
-- database keeps of a transaction on the chain, as JSON, and what every
-- view is drawn from ("Haskoin.Wallet.Database.TxInfo").
--
-- Nothing here reads the database. The summary is a module of its own,
-- below the one that stores it, for the rules that read a summary alone:
-- which output of a payment is its change ("Haskoin.Wallet.Tx.Change")
-- is one, and the JSON of an answer states it, so the module that writes
-- that JSON must stand above the rule. "Haskoin.Wallet.Database.TxInfo"
-- exports all of this module again.
module Haskoin.Wallet.Tx.Summary where

import Data.Bytewise.Json (Pair, Parser, object, parseJSON, withObject, (.:), (.:?), (.=))
import qualified Data.Bytewise.Json as Json
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Word (Word32)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Keys (AccountKind, PoolPath (..))
import Haskoin.Wallet.Network (HwNetwork)
import Haskoin.Wallet.Tx.Size (PaidRate, paidRate)
import Haskoin.Wallet.Util
import Numeric.Natural (Natural)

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

{- JSON -}

instance Json.ToJSON MyOutputs where
  toJSON = object . myOutputsPairs

-- | The keys of an address of the portfolio that a transaction pays
myOutputsPairs :: MyOutputs -> [Pair]
myOutputsPairs (MyOutputs v p l) =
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

instance (HwNetwork n) => Json.ToJSON (TxSummary n) where
  toJSON = object . summaryPairs

instance (HwNetwork n) => Json.FromJSON (TxSummary n) where
  parseJSON = withObject "TxSummary" summaryParser

-- | The fields of a summary in JSON, as a row of the database keeps them
-- ('Haskoin.Wallet.Database.TxInfo.repsertSummary'). \"myoutputs\" and
-- \"otheroutputs\" give one amount for an address, its total.
-- \"repeatedoutputs\" gives what each output pays, in the order of the
-- transaction, for an address that several outputs pay: a script that
-- reads the first two keys alone finds what it found before.
summaryPairs :: (HwNetwork n) => TxSummary n -> [Pair]
summaryPairs = summaryPairsWith (const [])

-- | The fields of a summary in JSON, with more keys for each address of
-- \"myoutputs\": those the function gives for the address.
--
-- An answer writes a summary this way
-- ('Haskoin.Wallet.Database.TxInfo.txInfoPairs'), to say of each output
-- to the portfolio what follows from the summary and is no part of it,
-- as whether it is the change. The row of the database has the summary
-- alone ('summaryPairs'): its bytes do not move when a view says more.
summaryPairsWith :: (HwNetwork n) => (Address n -> [Pair]) -> TxSummary n -> [Pair]
summaryPairsWith moreOf s =
  [ "type" .= summaryType s,
    "amount" .= summaryAmount s,
    "myoutputs" .= mapAddrText (Map.mapWithKey ownOutput (summaryMyOutputs s)),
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
  where
    ownOutput addr paid = object (myOutputsPairs paid <> moreOf addr)

-- | A summary read from the fields 'summaryPairs' writes. One without
-- \"repeatedoutputs\" has no address that several outputs pay. A key
-- that an answer added to an address of \"myoutputs\"
-- ('summaryPairsWith') is left aside: it follows from the summary, and
-- the summary read writes it again.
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

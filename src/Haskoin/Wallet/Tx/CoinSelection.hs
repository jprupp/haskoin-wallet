{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Choosing the coins of a transaction: the strategies, the change and
-- the fee.
--
-- The coins are chosen the way Bitcoin Core does it. Every coin pays the fee
-- of its own input, so a coin is worth its amount minus that fee (its
-- effective value), and the target to cover is the amount to send plus the
-- fee of the rest of the transaction. Several strategies propose a set of
-- coins, and the default keeps the proposal with the least waste: the fee
-- spent on inputs beyond what they would cost at a long-term fee rate, plus
-- the cost of the change output, or the excess paid as fee when there is no
-- change. At a low fee rate this favours spending many small coins, which
-- consolidates them while it is cheap; at a high fee rate it favours few
-- inputs. When the recipients pay the fee out of what they receive, the
-- coins only need to cover the amount, but the waste is still measured at
-- the real fee rate: the recipients are not charged for consolidating.
--
-- The candidates are the coins of a portfolio on a network, which may be
-- of both kinds: P2PKH coins of its BIP44 account and P2WPKH coins of its
-- BIP84 one. Each coin is sized by its own kind ('coinInput'), 148
-- virtual bytes for the first and 68 for the second, so a SegWit coin is
-- worth more than a legacy coin of the same amount. The change output is
-- sized by the type the builder gives it ('changeKind').
--
-- Under coin control, the user chooses the coins. 'spendCoins' spends every
-- chosen coin, whatever the strategy. With --select, 'selectCoins' takes
-- the chosen coins as its candidates instead, and treats them as it treats
-- every coin of the portfolio.
module Haskoin.Wallet.Tx.CoinSelection
  ( CoinSelection (..),
    FeePayer (..),
    FeeRates (..),
    Payment (..),
    Selection (..),
    selectCoins,
    coinsDoNotCover,
    chosenDoNotCover,
    spendCoins,
    waste,
    coinKind,
    coinInput,
    coinKinds,
  )
where

import Control.Monad.State (evalState)
import Data.List (minimumBy, sortOn)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Word (Word64)
import Haskoin (InputKind, OutputKind, Satoshi (..))
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Keys (AccountKind (..), addressKind)
import Haskoin.Wallet.Tx.Size (SizeTally, accountInput, accountInputSize, accountOutputKind, accountOutputSize, inputTally, inputVirtualSize, outputTally, tallySize, txSize)
import Haskoin.Wallet.Util (randomShuffle, safeSubtract)
import System.Random (StdGen)

{- Types -}

-- | How the coins to spend are selected among the candidates: the
-- spendable coins of the portfolio on the network, or the coins chosen
-- with coin control and --select
data CoinSelection
  = -- | The proposal with the least waste among the strategies below and an
    -- exact match without change, like Bitcoin Core
    LeastWaste
  | -- | The candidates in random order: an unpredictable set of coins
    RandomDraw
  | -- | The largest coins first: the fewest inputs, so the smallest fee
    LargestFirst
  | -- | The smallest coins first: consolidates small coins, at the cost of
    -- a bigger transaction
    SmallestFirst
  deriving (Eq, Show)

-- | Who pays the fee
data FeePayer
  = -- | The coins cover the amount and the fee
    SenderPays
  | -- | The coins cover the amount only: the fee is deducted from what the
    -- recipients receive
    RecipientsPay
  deriving (Eq, Show)

-- | The fee rates of a selection, in satoshis per virtual byte
data FeeRates = FeeRates
  { -- | What the transaction pays
    feeRate :: !Word64,
    -- | What spending a coin is expected to cost in the future (Bitcoin Core
    -- uses 10): it prices consolidating small coins now, and spending the
    -- change later
    longTermFeeRate :: !Word64
  }
  deriving (Eq, Show)

-- | What the coins must pay for
data Payment = Payment
  { -- | The type of the change address, which sizes the change output
    -- and says the smallest change worth one. The inputs are sized by
    -- the coins themselves.
    changeKind :: !AccountKind,
    rates :: !FeeRates,
    payer :: !FeePayer,
    -- | Dust: the smallest change worth an output, like Bitcoin Core's dust
    -- limit (546 for P2PKH), below which an output is dust
    dust :: !Word64,
    -- | The kinds of the outputs paid, by the scripts of the recipients,
    -- which size them
    outputKinds :: ![OutputKind],
    -- | The amount paid, over all the outputs
    amount :: !Word64
  }
  deriving (Eq, Show)

-- | The coins chosen for a transaction, and how their value is split
data Selection n = Selection
  { -- | The coins to spend
    selected :: ![Store.Unspent n],
    -- | What the recipients receive: the amount, less the fee when they pay it
    paid :: !Word64,
    -- | The change, or 0 when what is left goes to the fee
    changeAmount :: !Word64,
    feeAmount :: !Word64
  }
  deriving (Eq, Show)

{- The kinds of the coins -}

-- | The kind of account a coin belongs to, by the form of its address: a
-- P2PKH coin is of a BIP44 account, a P2WPKH one of a BIP84 account. A
-- coin of the wallet has an address of one of the two forms. A coin
-- without one is taken for a BIP44 coin, the larger input, so that its
-- fee is never underestimated.
coinKind :: Store.Unspent n -> AccountKind
coinKind coin = fromMaybe Bip44 (addressKind =<< coin.address)

-- | The input a coin makes once signed, by its kind
coinInput :: Store.Unspent n -> InputKind
coinInput = accountInput . coinKind

-- | The kinds of the coins, each once, BIP44 first
coinKinds :: [Store.Unspent n] -> [AccountKind]
coinKinds coins = [kind | kind <- [minBound .. maxBound], any ((== kind) . coinKind) coins]

{- Choosing the coins -}

-- | The size of the payment transaction that spends the given coins, with
-- its outputs, and a change output or not: each input of the kind of its
-- coin, the change of the type of the payment
paymentSize :: Payment -> [Store.Unspent n] -> Bool -> Word64
paymentSize payment coins hasChange =
  txSize (coinInput <$> coins) (payment.outputKinds <> [accountOutputKind payment.changeKind | hasChange])

-- | Select the coins of a payment among the candidates: the spendable coins
-- of the portfolio, or the coins chosen with coin control and --select
selectCoins ::
  CoinSelection ->
  -- | The randomness of the random draw
  StdGen ->
  Payment ->
  -- | The candidates
  [Store.Unspent n] ->
  Either String (Selection n)
selectCoins strategy gen payment candidates
  | null proposals = Left coinsDoNotCover
  | otherwise = Right $ minimumBy (comparing (waste payment)) proposals
  where
    -- A candidate whose fee exceeds its amount never helps
    usable = filter ((> 0) . effectiveValue payment.rates) candidates
    proposals = selectionOf payment <$> mapMaybe ($ usable) strategies
    strategies = case strategy of
      LeastWaste -> [exactMatch payment, largestFirst, smallestFirst, randomDraw]
      RandomDraw -> [randomDraw]
      LargestFirst -> [largestFirst]
      SmallestFirst -> [smallestFirst]
    randomDraw = greedy payment . flip evalState gen . randomShuffle
    largestFirst = greedy payment . sortOn (Down . (.value))
    smallestFirst = greedy payment . sortOn (.value)

-- | The refusal of a payment that the coins the portfolio can spend do
-- not cover. The command that prepares the payment adds what the
-- portfolio holds and cannot spend yet, which this module does not know
-- (@tellingHeldBack@ of "Haskoin.Wallet.Commands").
coinsDoNotCover :: String
coinsDoNotCover = "The coins do not cover the amount and the fee"

-- | The refusal of coins chosen under coin control without --select that
-- do not cover the payment. The command adds the chosen coins it may not
-- spend now, each with why (@withWhatCoinsHold@ of
-- "Haskoin.Wallet.Commands.Payment").
chosenDoNotCover :: String
chosenDoNotCover = "The chosen coins do not cover the amount and the fee"

-- | Spend exactly the given coins, under coin control without --select.
-- The strategy does not apply. The coins must cover the payment; a coin
-- worth less than the fee of its input is spent all the same.
spendCoins :: Payment -> [Store.Unspent n] -> Either String (Selection n)
spendCoins payment coins
  | not (covered payment coins) =
      Left chosenDoNotCover
  | otherwise = Right $ selectionOf payment coins

{- Values and the split -}

-- | What the coins must cover: the amount, plus the fee of the transaction
-- around the inputs when the sender pays it
target :: Payment -> Word64
target payment = case payment.payer of
  SenderPays -> payment.amount + payment.rates.feeRate * paymentSize payment [] False
  RecipientsPay -> payment.amount

-- | Whether the coins cover the payment: the amount, and the fee of the
-- whole transaction without change when the sender pays it, its size
-- counted for the coins themselves. The target and the effective values
-- add up the parts of the transaction, which is a little less than the
-- whole: a SegWit transaction has two bytes of marker and flag, half a
-- virtual byte rounded up, and from 253 inputs on their count takes three
-- bytes instead of one. Counted by the parts, a BIP84 coin of 21090 would
-- pay 20000 at 10 sat\/vB with a fee of 1090, where the 110 virtual bytes
-- of the transaction need 1100. So the parts only say what coins are
-- worth trying, and the whole decides ('surplus').
covered :: Payment -> [Store.Unspent n] -> Bool
covered payment coins = surplus payment (foldl' (flip takeCoin) (noneTaken payment) coins) >= 0

-- | The coins a search has taken so far, with the sums that its decisions
-- need. The sums are kept as the coins are taken, so that a step of a
-- search costs the same whatever the number of coins before it. Counted
-- again from the coins at each of the 100000 steps of 'exactMatch', a
-- payment of 200 coins among 1000 took 25 seconds to select.
data Taken n = Taken
  { -- | The coins, the last taken first
    coins :: ![Store.Unspent n],
    -- | Their value
    total :: !Integer,
    -- | The payment without change that spends them, for its size
    tally :: !SizeTally
  }

-- | No coin yet, for the payment
noneTaken :: Payment -> Taken n
noneTaken payment = Taken [] 0 (foldMap outputTally payment.outputKinds)

-- | The coins taken, and one more
takeCoin :: Store.Unspent n -> Taken n -> Taken n
takeCoin coin taken =
  Taken
    { coins = coin : taken.coins,
      total = taken.total + fromIntegral coin.value.get,
      tally = taken.tally <> inputTally (coinInput coin)
    }

-- | What the coins taken hold beyond the payment without change: beyond
-- the amount and, when the sender pays it, the fee of the whole
-- transaction that spends them. Negative while they do not cover the
-- payment.
surplus :: Payment -> Taken n -> Integer
surplus payment taken = case payment.payer of
  SenderPays -> taken.total - fromIntegral payment.amount - fromIntegral (payment.rates.feeRate * tallySize taken.tally)
  RecipientsPay -> taken.total - fromIntegral payment.amount

-- | What a coin brings towards the target: its effective value when the
-- sender pays for its input, its full value when the recipients do
covers :: Payment -> Store.Unspent n -> Integer
covers payment coin = case payment.payer of
  SenderPays -> effectiveValue payment.rates coin
  RecipientsPay -> fromIntegral coin.value.get

-- | What a coin is worth once its input, of its own kind, is paid for.
-- Negative for a coin smaller than the fee of spending it.
effectiveValue :: FeeRates -> Store.Unspent n -> Integer
effectiveValue rates coin = fromIntegral coin.value.get - fromIntegral (rates.feeRate * inputVirtualSize (coinInput coin))

-- | How the value of coins covering the target is split between the
-- recipients, the change and the fee
selectionOf :: Payment -> [Store.Unspent n] -> Selection n
selectionOf payment coins = Selection {selected = coins, paid, changeAmount, feeAmount}
  where
    total = sum $ (.value.get) <$> coins
    -- What the coins hold beyond the amount and, when the sender pays, the
    -- fee of the transaction with a change output: as an Integer, it may be
    -- negative
    change :: Integer
    change = case payment.payer of
      SenderPays ->
        fromIntegral total - fromIntegral payment.amount - fromIntegral (payment.rates.feeRate * paymentSize payment coins True)
      RecipientsPay -> fromIntegral total - fromIntegral payment.amount
    hasChange = change > 0 && change >= fromIntegral payment.dust
    changeAmount = if hasChange then fromIntegral change else 0
    -- The fee of the whole transaction, deducted from the recipients. A fee
    -- above the amount leaves them nothing, which the builder rejects.
    deducted = case payment.payer of
      SenderPays -> 0
      RecipientsPay -> payment.rates.feeRate * paymentSize payment coins hasChange
    paid = fromMaybe 0 $ payment.amount `safeSubtract` deducted
    feeAmount = total - paid - changeAmount

{- Searches -}

-- | The coins, in order, until they cover the payment ('surplus')
greedy :: Payment -> [Store.Unspent n] -> Maybe [Store.Unspent n]
greedy payment = go (noneTaken payment)
  where
    go taken rest
      | surplus payment taken >= 0 = Just (reverse taken.coins)
      | otherwise = case rest of
          [] -> Nothing
          c : cs -> go (takeCoin c taken) cs

-- | A set of coins covering the payment without exceeding it by more than a
-- change output would cost (creating it now, spending it later), so that no
-- change is needed: a depth-first search over the coins, largest first,
-- bounded to 100000 steps like Bitcoin Core's branch and bound
exactMatch :: Payment -> [Store.Unspent n] -> Maybe [Store.Unspent n]
exactMatch payment coins =
  snd $ search (100000 :: Int) (noneTaken payment) 0 (zip sorted fromEachOn)
  where
    sorted = sortOn (Down . (.value)) coins
    -- What each coin and those after it bring together, by the parts
    fromEachOn = scanr1 (+) (covers payment <$> sorted)
    lower = fromIntegral (target payment) :: Integer
    spare = fromIntegral (changeCost payment) :: Integer
    -- (steps left, solution): try with the next coin, then without it.
    -- The coins taken so far bring acc by the parts ('covers'). With
    -- what the coins left bring, it says when the target is out of reach.
    search steps taken acc cs
      | over >= 0 && over <= spare = (steps, Just [])
      | steps <= 0 || over > spare || acc + maybe 0 snd (listToMaybe cs) < lower = (steps, Nothing)
      | otherwise = case cs of
          [] -> (steps, Nothing)
          (c, _) : rest -> case search (steps - 1) (takeCoin c taken) (acc + covers payment c) rest of
            (steps', Just found) -> (steps', Just (c : found))
            (steps', Nothing) -> search steps' taken acc rest
      where
        over = surplus payment taken

-- | What a change output costs: creating it now, at the rate of the
-- transaction, and spending it later, at the long-term rate, as an input
-- of the type of the change
changeCost :: Payment -> Word64
changeCost payment =
  payment.rates.feeRate * accountOutputSize payment.changeKind
    + payment.rates.longTermFeeRate * accountInputSize payment.changeKind

{- Waste -}

-- | The waste of a selection, as Bitcoin Core measures it: what its inputs
-- cost beyond the long-term fee rate, plus the cost of its change output
-- (creating it now, spending it later) or, without change, the excess paid
-- as fee beyond the fee of the transaction. Lower is better; it can be
-- negative when consolidating is cheap.
waste :: Payment -> Selection n -> Integer
waste payment selection = inputs + changeOrExcess
  where
    rates = payment.rates
    -- Each input costs its own size, beyond what it would at the long-term rate
    inputs =
      sum (fromIntegral . inputVirtualSize . coinInput <$> selection.selected)
        * (fromIntegral rates.feeRate - fromIntegral rates.longTermFeeRate)
    changeOrExcess
      | selection.changeAmount > 0 = fromIntegral (changeCost payment)
      | otherwise = fromIntegral selection.feeAmount - fromIntegral (rates.feeRate * paymentSize payment selection.selected False)

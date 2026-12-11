{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The fee rates recent blocks paid, so that the user chooses a fee rate
-- with some perspective rather than from one number: a low, a median and
-- a high rate, read from the transactions of the latest blocks of the
-- store. They are what got into blocks, not how long transactions waited:
-- after a quiet spell, a sudden backlog makes them too low for a while,
-- and bumpfee is then the remedy. The question of the fee rate, which
-- offers them beside a number, is here too.
module Haskoin.Wallet.Tx.FeeRates where

import Control.Monad (when)
import Control.Monad.Except (ExceptT, throwError)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.List (intercalate, maximumBy, sortOn)
import Data.Maybe (listToMaybe)
import Data.Ord (comparing)
import Data.Ratio ((%))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word32)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Store
import Haskoin.Wallet.Ticks (latestIntervals)
import Haskoin.Wallet.Tx.Size (checkFeeRate, storeTxSize)
import Haskoin.Wallet.Util (jsonTime, readNatural)
import Numeric.Natural (Natural)

{- The rates -}

-- | The fee rates the transactions of recent blocks paid, in satoshis per
-- virtual byte: the rates below which a quarter, half and nine tenths of
-- the virtual bytes of those blocks paid less. With them, the blocks they
-- come from, and when the latest of them was mined.
data FeeRates = FeeRates
  { rateLow :: !Natural,
    rateMedian :: !Natural,
    rateHigh :: !Natural,
    ratesFromHeight :: !BlockHeight,
    ratesToHeight :: !BlockHeight,
    ratesLatestTime :: !UTCTime
  }
  deriving (Eq, Show)

instance ToJSON FeeRates where
  toJSON r =
    object
      [ "low" .= r.rateLow,
        "median" .= r.rateMedian,
        "high" .= r.rateHigh,
        "fromheight" .= r.ratesFromHeight,
        "toheight" .= r.ratesToHeight,
        "latesttime" .= jsonTime r.ratesLatestTime
      ]

instance FromJSON FeeRates where
  parseJSON =
    withObject "FeeRates" $ \o ->
      FeeRates
        <$> o .: "low"
        <*> o .: "median"
        <*> o .: "high"
        <*> o .: "fromheight"
        <*> o .: "toheight"
        <*> o .: "latesttime"

-- | A level of the rates: the low, the median or the high one
data FeeLevel = Low | Median | High
  deriving (Eq, Show, Enum, Bounded)

-- | The name of a level, as the command line and the answers give it
levelName :: FeeLevel -> Text
levelName Low = "low"
levelName Median = "median"
levelName High = "high"

-- | The share of the virtual bytes that paid less than the rate of a level
levelShare :: FeeLevel -> Rational
levelShare Low = 1 % 4
levelShare Median = 1 % 2
levelShare High = 9 % 10

-- | The rate of a level
rateAt :: FeeLevel -> FeeRates -> Natural
rateAt Low = (.rateLow)
rateAt Median = (.rateMedian)
rateAt High = (.rateHigh)

-- | How the fee rate of a transaction is chosen: a whole number of
-- satoshis per virtual byte, or a level of the rates recent blocks paid.
--
-- A rate asked for has no decimal: 1.5 is refused. The builders, the
-- file of a transaction and the rates of fees all count in whole
-- satoshis per virtual byte. Every text that asks for a rate says "a
-- whole number", since "a number" reads as taking 1.5.
data FeeRateChoice = FeeRateOf !Natural | FeeLevelOf !FeeLevel
  deriving (Eq, Show)

-- | A fee rate choice as the command line gives it: a level by its name, or
-- a whole number of satoshis per virtual byte
readFeeRateChoice :: String -> Either String FeeRateChoice
readFeeRateChoice text =
  case [level | level <- [minBound .. maxBound], levelName level == Text.pack text] of
    level : _ -> Right (FeeLevelOf level)
    [] -> maybe (Left ("Give " <> aNumber <> ", or low, median or high")) (Right . FeeRateOf) (readNatural (Text.pack text))

{- The question -}

-- | The levels a transaction that must pay at least the given rate can
-- take: those whose rate is that high, from the lowest
offeredLevels :: Natural -> FeeRates -> [FeeLevel]
offeredLevels lowest rates = [level | level <- [minBound .. maxBound], rateAt level rates >= lowest]

-- | The level an empty answer takes among those offered: the median, or
-- the lowest level offered when the median is not. None when no level is
-- offered.
defaultLevel :: [FeeLevel] -> Maybe FeeLevel
defaultLevel offered
  | Median `elem` offered = Just Median
  | otherwise = listToMaybe offered

-- | The question of the fee rate of a transaction that must pay at least
-- the given rate. It takes the same answers as --fee-rate: a level
-- offered or a number. When no level is offered, it asks for a number
-- alone, and has no default.
feeRateQuestion :: Natural -> FeeRates -> String
feeRateQuestion lowest rates =
  case defaultLevel offered of
    Just level -> "Which fee rate? Type " <> orList (map levelString offered <> [aNumber]) <> " [" <> levelString level <> "] "
    Nothing -> "Which fee rate? Type " <> aNumber <> ", at least " <> show lowest <> ": "
  where
    offered = offeredLevels lowest rates
    orList names = intercalate ", " (init names) <> " or " <> last names

-- | The fee rate of a transaction, in satoshis per virtual byte, with who
-- said the number: the user, who typed it, or the store, whose recent
-- blocks paid it at the level the user named. The two are kept apart
-- because hw cannot check the second one: a store that lies, or a miner
-- who pays himself a fee in his own block, sets the rate of a level.
-- So --yes takes a rate above 'Haskoin.Wallet.Tx.Size.highFeeRate' from
-- the user alone.
data ChosenRate
  = TypedRate !Natural
  | LevelRate !FeeLevel !Natural
  deriving (Eq, Show)

-- | The rate chosen, whoever said it
chosenRate :: ChosenRate -> Natural
chosenRate (TypedRate rate) = rate
chosenRate (LevelRate _ rate) = rate

-- | The rate of a level, as the store gives it
levelRate :: FeeRates -> FeeLevel -> ChosenRate
levelRate rates level = LevelRate level (rateAt level rates)

-- | The fee rate an answer to 'feeRateQuestion' picks: a level offered,
-- a number of at least the lowest rate, or the default level for an empty
-- answer. Any other answer is a mistake, told with what to type instead.
feeRateAnswer :: Natural -> FeeRates -> Text -> Either String ChosenRate
feeRateAnswer lowest rates typed
  | Text.null typed = maybe (Left whatToType) (Right . levelRate rates) (defaultLevel offered)
  | otherwise =
      case readFeeRateChoice (Text.unpack typed) of
        Right (FeeRateOf rate)
          | rate < lowest -> Left $ "The fee rate must be at least " <> perByte lowest
          | otherwise -> TypedRate rate <$ checkFeeRate rate
        Right (FeeLevelOf level)
          | level `elem` offered -> Right (levelRate rates level)
          | otherwise ->
              Left $
                "The "
                  <> levelString level
                  <> " rate is "
                  <> perByte (rateAt level rates)
                  <> ", and the fee rate must be at least "
                  <> show lowest
        Left _ -> Left whatToType
  where
    offered = offeredLevels lowest rates
    whatToType = case defaultLevel offered of
      Just level -> "Type " <> intercalate ", " (map levelString offered <> [aNumber]) <> ", or nothing for " <> levelString level
      Nothing -> "Type " <> aNumber <> ", at least " <> show lowest

-- | What hw calls a rate given as a number, in the refusal of --fee-rate
-- and in the fee rate question
aNumber :: String
aNumber = "a whole number of satoshis per virtual byte"

-- | The name of a level, as a question shows it
levelString :: FeeLevel -> String
levelString = Text.unpack . levelName

-- | A fee rate in words: 1 satoshi per virtual byte, 2 satoshis per
-- virtual byte
perByte :: Natural -> String
perByte = rateWords . show

-- | A fee rate in words, from the number as hw writes it, such as "1" or
-- "8.6" ('Haskoin.Wallet.Tx.Size.paidRateText'): "1 satoshi per virtual
-- byte" in the singular, and the plural for any other rate. 1 sat\/vB is
-- the usual rate on Bitcoin Cash, so the singular is met at every payment
-- there.
rateWords :: String -> String
rateWords "1" = "1 satoshi per virtual byte"
rateWords rate = rate <> " satoshis per virtual byte"

{- Computing them -}

-- | The fee rates of the transactions of the blocks, each with its
-- transactions: Nothing when none of them pays a fee. A coinbase pays no
-- fee, and no other transaction gets mined without one.
feeRatesOf :: [(Store.BlockData, [Store.Transaction])] -> Maybe FeeRates
feeRatesOf [] = Nothing
feeRatesOf blocks
  | null paying = Nothing
  | otherwise =
      Just
        FeeRates
          { rateLow = at Low,
            rateMedian = at Median,
            rateHigh = at High,
            ratesFromHeight = minimum heights,
            ratesToHeight = maximum heights,
            ratesLatestTime = posixSecondsToUTCTime (fromIntegral (maximumBy (comparing (.height)) (fst <$> blocks)).header.timestamp)
          }
  where
    paying = sortOn fst [(txRate tx, storeTxSize tx) | (_, txs) <- blocks, tx <- txs, tx.fee > 0]
    heights = (.height) . fst <$> blocks
    at level = rateAtShare (levelShare level) paying

-- | The rate below which the share of the virtual bytes paid less, among
-- rates sorted from the lowest, each with the virtual bytes it bought: the
-- rate of the transaction where the bytes, counted from the cheapest,
-- reach the share. Rounded up to a whole satoshi, so that paying it is paying at
-- least as much, and at least 1.
rateAtShare :: Rational -> [(Rational, Natural)] -> Natural
rateAtShare share sorted = max 1 (ceiling (reached 0 sorted))
  where
    needed = share * fromIntegral (sum (snd <$> sorted))
    reached _ [] = 0
    reached seen ((rate, bytes) : rest)
      | fromIntegral (seen + bytes) >= needed || null rest = rate
      | otherwise = reached (seen + bytes) rest

-- | The fee rate of a transaction, in satoshis per virtual byte
txRate :: Store.Transaction -> Rational
txRate tx = fromIntegral tx.fee % fromIntegral (max 1 (storeTxSize tx))

{- Reading them from the store -}

-- | How much of the chain the rates are read from, in ticks, the seconds
-- of target time between blocks: an hour. It is enough to even out the
-- luck of one block, and little enough to stay recent. It is six blocks
-- while the blocks are ten minutes apart, and sixty on Bitcoin Cash after
-- it switches to one minute ('hourOfBlocks').
ticksRead :: Word32
ticksRead = 3600

-- | The newest of the blocks given, each with its target time, newest
-- first, until those taken reach 'ticksRead': a block is taken while the
-- target times of the newer ones taken add up to less. That is six blocks
-- of ten minutes, sixty of one minute, and a mix of the two right after
-- the switch (the first block of one minute and six of ten minutes), so
-- the sample stays an hour of target time across the switch.
hourOfBlocks :: [(Store.BlockData, Word32)] -> [Store.BlockData]
hourOfBlocks = go 0
  where
    go seen ((b, interval) : rest)
      | seen < ticksRead = b : go (seen + interval) rest
    go _ _ = []

-- | The fee rates of the latest blocks of the store: the newest blocks
-- that hold a transaction paying a fee, an hour of them in ticks
-- ('hourOfBlocks'), since an empty block says nothing of the rates. With
-- empty blocks among them they reach back further than an hour, as far
-- as the latest blocks the store gives. The target time of each block is
-- told by the times of the same latest blocks ('latestIntervals'), so the
-- rates cost no request but the transactions of those blocks, which are
-- asked the given number at a time.
recentFeeRates :: Network -> Natural -> Store -> ExceptT String IO FeeRates
recentFeeRates net atATime store = do
  latest <- storeLatestBlocks store
  let blocks = hourOfBlocks [(b, interval) | (b, interval) <- latestIntervals net latest, b.fee > 0]
  when (null blocks) $ throwError noFeesPaid
  txs <- inParallel atATime [storeBlockTransactions store (headerHash b.header) | b <- blocks]
  maybe (throwError noFeesPaid) return (feeRatesOf (zip blocks txs))

-- | The refusal of rates when no recent block paid a fee. On a real
-- network that is a store behind it; on a test chain, a quiet chain.
noFeesPaid :: String
noFeesPaid = "No recent block of the store holds a transaction paying a fee: the chain is quiet, or the store is behind"

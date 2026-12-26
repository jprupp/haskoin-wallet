{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the commands that prepare a payment say before they ask: the
-- payment prepared, the coins left out, the dust coins and the tags a
-- payment would mix. And the fee rates that fees shows.
module Haskoin.Wallet.Cli.PrettyPrinter.Payment
  ( preparedDoc,
    reportCoinDoc,
    dustReportDoc,
    dustCoinsSaid,
    dustReportWith,
    mixingDoc,
    feeRatesDoc,
  )
where

import Control.Monad
import Data.List (genericLength, intersperse, nub, partition)
import qualified Data.Map.Strict as Map
import Data.String.Conversions (cs)
import Data.Time (UTCTime, diffUTCTime, utcToLocalZonedTime)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Amounts
import Haskoin.Wallet.Cli.Command (CoinsListed (..))
import Haskoin.Wallet.Cli.PrettyPrinter.Base (agoText, cellsLine, commaList, counted, flow, leftCell, neutralAmount, prose, rateDoc, rightCell, sentence, shownWidth, styled, tagMarks, text, valueText, wordsOf)
import Haskoin.Wallet.Cli.PrettyPrinter.Coin (compactCoinDoc)
import Haskoin.Wallet.Cli.PrettyPrinter.Place (PathNaming (..), SeenFrom (..), ownPathsAlone, pathsSeenFrom)
import Haskoin.Wallet.Cli.PrettyPrinter.Transaction (txAnswerDoc)
import Haskoin.Wallet.Cli.Response (Prepared (..))
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Network (AnyNetwork, HwNetwork)
import Haskoin.Wallet.Tags (ShownTag (..), tagText)
import Haskoin.Wallet.Tx.Dust (DustPlace (..), DustReport (..), SizedCoin (..), inputFee, valueOf, worthSpendingUpTo)
import Haskoin.Wallet.Tx.FeeRates (FeeRates (..), levelName, rateAt)
import Haskoin.Wallet.Tx.Mixing (SpentGroup (..))
import Prettyprinter (Doc, indent, vcat, (<+>))

{- The questions of the commands that prepare a transaction -}

-- The reports the commands show on stderr before they ask. A sentence
-- wraps at the width of the screen, as the help does. A coin is shown as
-- coins shows it, then what the report says of it ('reportCoinDoc'). The
-- amounts are in the unit asked for.

-- | A transaction of a portfolio just prepared, as preparetx,
-- preparesendall and bumpfee answer with it: the transaction with every
-- detail ('txAnswerDoc'), then the coins the command lists, if any,
-- below it and apart from it (@leftCoinsDoc@): the chosen coins a
-- payment does not spend, or every coin a send-all leaves, as given.
-- send and sendall show the same before they ask for the mnemonic, so
-- that the user reads there what preparetx or preparesendall would have
-- answered. The last argument is the active portfolio, which may be
-- another one than that of the transaction.
preparedDoc :: (HwNetwork n) => WalletNaming -> UnitChoice -> CoinsListed -> Network n -> Prepared n -> Maybe PortfolioRef -> IO (Doc Style)
preparedDoc naming choice listed net prepared activeM = do
  let seen = SeenFrom prepared.preparedPortfolio activeM
      left = prepared.preparedLeft
      unit = unitOn net choice
  txDoc <- txAnswerDoc naming net (Just seen) choice prepared.preparedInfo
  leftDocs <-
    if null left
      then return []
      else (\leftDoc -> [mempty, leftDoc]) <$> leftCoinsDoc listed (pathsSeenFrom naming seen) unit left
  return (vcat (txDoc : leftDocs))

-- | The coins a transaction just prepared leaves in the portfolio on its
-- network, each with why it stays ('reportCoinDoc'), a blank line between
-- them, under a heading that says which coins they are. Their paths are
-- written as those of the transaction above them are.
--
-- A send-all counts the coins the user chose to leave
-- ('leftByChoice'), in a line for each reason, with what they hold: a
-- send-all of one address of a wallet of 500 coins listed the 499
-- others, 2000 lines above the question, and the coin a lock held was
-- lost among them. The coins that stay for another reason are listed
-- one by one, below these lines. A payment lists every coin: they are
-- the coins the user named, which are few. --json gives every coin.
leftCoinsDoc :: (HwNetwork n) => CoinsListed -> PathNaming -> AmountUnit -> [LeftCoin n] -> IO (Doc Style)
leftCoinsDoc listed paths unit left = do
  coins <- forM listedCoins $ \coin -> reportCoinDoc paths unit [prose (leftCoinWhy coin)] coin.leftCoin
  return . vcat . intersperse mempty $ prose (heading <> ":") : (countedCoinsDoc unit <$> countedGroups) <> coins
  where
    count = length left
    heading = case listed of
      ChosenNotSpent -> show count <> " of the coins chosen " <> (if count == 1 then "is" else "are") <> " not spent"
      LeftInPortfolio -> counted (fromIntegral count) "coin stays" "coins stay" <> " in the portfolio"
    (byChoice, listedCoins) = case listed of
      ChosenNotSpent -> ([], left)
      LeftInPortfolio -> partition (leftByChoice . (.leftCoinReason)) left
    -- In the order of the reasons, each once
    countedGroups = [(reason, group) | reason <- leftReasons, let group = filter ((== reason) . (.leftCoinReason)) byChoice, not (null group)]

-- | The coins a send-all leaves for one reason the user chose, in a
-- line: how many they are, what they hold, and why they stay. The
-- reason comes last: it is the longest part, and the line breaks
-- between its words on a screen of 80 columns.
countedCoinsDoc :: AmountUnit -> (LeftReason, [LeftCoin n]) -> Doc Style
countedCoinsDoc unit (reason, coins) =
  flow $ wordsOf (counted (genericLength coins) "coin" "coins" <> ",") <> [held] <> wordsOf (leftReasonText [] Nothing reason)
  where
    total = neutralAmount unit (sum [fromIntegral coin.leftCoin.jsonCoinValue | coin <- coins])
    held
      | length coins > 1 = total <+> "in all:"
      | otherwise = total <> ":"

-- | A coin in a report, before a question or after a transaction just
-- prepared: as the compact view of coins shows it, then what the report
-- says of it, a line each. A coin looks the same wherever hw shows it, and
-- the user tells it by its short id, its time, its value and its address,
-- as coins lists it. Its path names its portfolio when the report is on
-- another portfolio than the active one (the type t'PathNaming'), as a
-- replacement by bumpfee may be.
reportCoinDoc :: (HwNetwork n) => PathNaming -> AmountUnit -> [Doc Style] -> JsonCoin n -> IO (Doc Style)
reportCoinDoc paths unit said coin = do
  time <- traverse utcToLocalZonedTime (jsonCoinTime coin)
  return $ vcat (compactCoinDoc paths unit time coin : (indent 2 <$> said))

-- | The report on the coins worth less than their fee, as preparesendall
-- shows it before its question: the coins, each as coins shows it among
-- the views given, with the rates it is worth spending at, then what
-- spending them and leaving them does. preparesendall works in the active
-- portfolio, so the paths are alone ('ownPathsAlone').
dustReportDoc :: (HwNetwork n) => AmountUnit -> [JsonCoin n] -> DustReport n -> IO (Doc Style)
dustReportDoc unit views report =
  dustReportWith unit report
    <$> sequence [reportCoinDoc ownPathsAlone unit said view | (sized, said) <- dustCoinsSaid unit report, Just view <- [Map.lookup sized.coin.outpoint byOutpoint]]
  where
    byOutpoint = Map.fromList [(jsonCoinOutpoint view, view) | view <- views]

-- | The dust coins of a report, each with what the report says of it: the
-- fee of its input when the dust coins do not all cost the same, since the
-- header then gives none, and the fee rates at which it is worth spending
dustCoinsSaid :: AmountUnit -> DustReport n -> [(SizedCoin n, [Doc Style])]
dustCoinsSaid unit report = [(sized, [flow (ownFee sized <> worthAt sized)]) | sized <- report.dustCoins]
  where
    severalFees = length (nub (inputFee report.rate <$> report.dustCoins)) > 1
    ownFee sized = concat [wordsOf "costs" <> [neutralAmount unit (fromIntegral (inputFee report.rate sized)) <> ","] | severalFees]
    worthAt sized = case worthSpendingUpTo sized of
      0 -> wordsOf "worth less than its fee at any rate"
      upTo -> wordsOf "worth spending at" <> [rateDoc upTo] <> wordsOf "or less"

-- | The report on the dust coins around the coins as their command shows
-- them: how many they are and what each costs, the coins, then what
-- spending them and leaving them does, with what remains for the
-- recipients either way. Where the coins are (the type t'DustPlace') words
-- what the two choices leave behind.
dustReportWith :: AmountUnit -> DustReport n -> [Doc Style] -> Doc Style
dustReportWith unit report coins =
  vcat . intersperse mempty $ [header] <> coins <> [vcat [spent, left]]
  where
    count = length report.dustCoins
    one = count == 1
    them = if one then "it" else "them"
    their = if one then "its address" else "their addresses"
    amount v = neutralAmount unit (fromIntegral v)
    -- The fee of an input depends on the kind of its coin. The header
    -- gives it when the dust coins all cost the same, and each coin
    -- gives its own otherwise.
    header = case nub (inputFee report.rate <$> report.dustCoins) of
      [fee]
        | one -> sentence $ wordsOf "1 coin costs more to spend than it is worth at" <> [rateDoc report.rate <> ",", amount fee <> ":"]
        | otherwise -> sentence $ wordsOf (show count <> " coins cost more to spend than they are worth at") <> [rateDoc report.rate <> ",", amount fee] <> wordsOf "each:"
      _ -> sentence $ wordsOf (show count <> " coins cost more to spend than they are worth at") <> [rateDoc report.rate <> ":"]
    dustValue = valueOf report.dustCoins
    spent =
      sentence $
        wordsOf ("Spending " <> them <> " adds")
          <> [amount report.addedFee]
          <> wordsOf "of fee for"
          <> [amount dustValue]
          <> wordsOf "of coins. What remains for the addresses without an amount is"
          <> [amount report.withDust]
          <> wordsOf "instead of"
          <> [amount report.withoutDust <> ",", amount (report.withoutDust - report.withDust)]
          <> wordsOf ("less" <> emptied)
    -- A portfolio that spends its dust coins too may have no coin left
    emptied = case report.place of
      InPortfolio False -> ", and the portfolio has no coin left on the network."
      _ -> "."
    left = sentence $ kept <> wordsOf "Once the other coins are gone," <> later
    kept = case report.place of
      InPortfolio _ -> wordsOf ("Leaving " <> them <> ", the portfolio keeps") <> [amount dustValue <> "."]
      AtSweptAddresses -> wordsOf ("Leaving " <> them <> " keeps") <> [amount dustValue] <> wordsOf ("at " <> their <> ".")
    later = case report.laterRate of
      Just upTo
        | one -> wordsOf "it can only be spent at" <> [rateDoc upTo] <> wordsOf "or less."
        | otherwise -> wordsOf "they can only be spent together, at" <> [rateDoc upTo] <> wordsOf "or less."
      Nothing -> wordsOf ((if one then "it" else "they") <> " can never be spent: any fee would leave less than") <> [amount report.dustLimit <> "."]

-- | What a command says of a transaction that joins groups of coins,
-- before it asks whether to go on ("Haskoin.Wallet.Tx.Mixing"): each
-- group on a line, with its tags, how many of its coins the transaction
-- spends and what they are worth, then why it matters. The coins at
-- addresses without a tag are a group too, named "no tag". The values are
-- right-aligned, so that their points line up.
--
-- The groups are told and not the coins: the transaction is shown after
-- the question, with the tags of each address it spends from under it.
mixingDoc :: AmountUnit -> [SpentGroup] -> Doc Style
mixingDoc unit groups =
  vcat $
    [sentence (wordsOf "The transaction spends coins that do not all have the same tags:")]
      <> [indent 2 (cellsLine (cells spent)) | spent <- groups]
      <> [sentence (wordsOf "A transaction shows that its coins have one owner, so it joins these groups.")]
  where
    cells spent =
      [ leftCell (widest groupName) (groupName spent) (nameDoc spent),
        leftCell (widest groupCount) (groupCount spent) (text (groupCount spent)),
        rightCell (widest groupWorth) (groupWorth spent) (text (groupWorth spent))
      ]
    -- The text of the tags is what 'tagMarks' shows, without its colours
    groupName spent
      | null spent.spentGroupTags = "no tag"
      | otherwise = unwords ["[" <> cs (tagText (shownTag shown)) <> "]" | shown <- spent.spentGroupTags]
    nameDoc spent
      | null spent.spentGroupTags = styled Muted "no tag"
      | otherwise = flow (tagMarks spent.spentGroupTags)
    groupCount spent = counted (genericLength spent.spentGroupCoins) "coin" "coins"
    groupWorth spent = valueText unit spent.spentGroupValue
    widest :: (SpentGroup -> String) -> Int
    widest cell = maximum (0 : map (shownWidth . cell) groups)

{- Fee rates -}

-- | The fee rates recent blocks paid on the network, with how fresh they
-- are: the age of the latest of those blocks, which also tells when the
-- network is slow. A latest block mined an hour ago or more waits: its
-- rates may be too low, as the help of fees says.
feeRatesDoc :: AnyNetwork -> UTCTime -> FeeRates -> Doc Style
feeRatesDoc net now rates =
  vcat
    [ prose ("Fee rates of " <> net.name <> ", from " <> blocks),
      indent 2 $ flow [commaList [flow [text (cs (levelName level)), text (show (rateAt level rates))] | level <- [minBound .. maxBound]], "sat/vB"],
      indent 2 $ flow (wordsOf "the latest block was mined" <> [age])
    ]
  where
    latest = rates.ratesLatestTime
    age
      | diffUTCTime now latest >= 3600 = styled Waiting (agoText now latest)
      | otherwise = text (agoText now latest)
    blocks
      | rates.ratesFromHeight == rates.ratesToHeight = "block " <> show rates.ratesToHeight
      | otherwise = "blocks " <> show rates.ratesFromHeight <> " to " <> show rates.ratesToHeight

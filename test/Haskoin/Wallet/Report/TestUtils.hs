{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the specs of the statements of report share: the story of
-- their transactions, the days and the times they are made at, and how
-- they read a report. The specs of activity share that story, and the
-- figures of a month as they write them. And how any spec reads a page
-- that is laid out.
module Haskoin.Wallet.Report.TestUtils
  ( received,
    spent,
    spentUnconfirmed,
    datedAt,
    savings,
    spending,
    paidInPart,
    withLearntAddress,
    beforeItsPayment,
    day14,
    day13,
    syncedInJanuary,
    bestInJanuary,
    reaching,
    reachingStale,
    whole,
    upToSync,
    preparedAt,
    hashOfBlock2,
    labelWords,
    wordsInRoom,
    factsNamed,
    tablesOf,
    notesOf,
    textsOf,
    textsInRoom,
    marksOf,
  )
where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, LocalTime (..), TimeOfDay (..), UTCTime (..), ZonedTime (..), fromGregorian)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Activity (Coverage (..), MonthFigures (..))
import Haskoin.Wallet.Database.BestBlock (BestBlock (..), Staleness (..))
import Haskoin.Wallet.Database.Portfolio (PortfolioRef (..))
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Keys (legacyPath)
import Haskoin.Wallet.Network (On (..))
import Haskoin.Wallet.Report.Layout
import Haskoin.Wallet.Report.Pdf (Mark (..))
import Haskoin.Wallet.Report.Statement
-- The rows of a table are those of a report here, not those of a
-- table of the database
import Haskoin.Wallet.TestUtils hiding (tableRows)
import Numeric.Natural (Natural)

-- The story is that of the shared summaries. portfolio0 of wallet0
-- receives 50000 at its first receiving address,
-- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, in block 800000. It then spends
-- that coin in block 800001: 40000 to an address of others, 9000 of
-- change to its first change address,
-- 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn, and 1000 of fee.
--
-- Both blocks are dated at seenTime, 14 Nov 2023 22:13:20 UTC, unless a
-- test says otherwise. A clock of Central Europe in winter reads that as
-- 23:13:20 on the same day.

-- | The payment received, confirmed in block 800000
received :: TxInfo 'Btc
received = txOnChain paymentSummary 1 (Store.BlockRef 800000 1) 3 False ""

-- | The payment made, confirmed in block 800001
spent :: TxInfo 'Btc
spent = txOnChain spendSummary 2 (Store.BlockRef 800001 1) 2 False ""

-- | The payment made, still in the mempool
spentUnconfirmed :: TxInfo 'Btc
spentUnconfirmed = txOnChain spendSummary 2 (Store.MemRef 1700000000) 0 False ""

-- | A transaction of the chain with its block dated at the time given
datedAt :: UTCTime -> TxInfo 'Btc -> TxInfo 'Btc
datedAt time info = case txInfoStatus info of
  OnChain status -> info {txInfoStatus = OnChain status {chainTime = Just time}}
  Pending _ -> info

-- | portfolio0 of wallet0, described as "Savings", with the transactions
-- given on btc
savings :: [TxInfo 'Btc] -> PortfolioHistory
savings transactions = PortfolioHistory mainPortfolioRef "" "Savings" [On btc (PoolHistory PoolNeverSynced [ListedTx info Nothing | info <- transactions])]

-- | portfolio1 of wallet0, described as "Spending", which the payment
-- made pays: it sees the 40000 of the transaction 2 come to one of its
-- addresses ('spendSeenByPortfolio1')
spending :: PortfolioHistory
spending = PortfolioHistory (PortfolioRef 0 1) "" "Spending" [On btc (PoolHistory PoolNeverSynced [ListedTx (txOnChain spendSeenByPortfolio1 2 (Store.BlockRef 800001 1) 2 False "") Nothing])]

-- | The two portfolios when portfolio0 pays portfolio1 and somebody else
-- at once ('batchSummary'). portfolio0 receives 50000 twice in block
-- 800000, then pays 60000 to portfolio1 and 30000 to another wallet in
-- block 800001, with 1000 of fee: it loses 91000 and holds 9000.
-- portfolio1 gains the 60000 ('batchSeenByPortfolio1').
paidInPart :: [PortfolioHistory]
paidInPart =
  [ savings [txOnChain batchSummary 5 (Store.BlockRef 800001 1) 2 False "", txOnChain paymentSummary 3 (Store.BlockRef 800000 2) 3 False "", received],
    PortfolioHistory (PortfolioRef 0 1) "" "Spending" [On btc (PoolHistory PoolNeverSynced [ListedTx (txOnChain batchSeenByPortfolio1 5 (Store.BlockRef 800001 1) 2 False "") Nothing])]
  ]

-- | The transaction of portfolio0 as the database gives it once
-- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, which it pays, is an address of
-- portfolio1. The summary still counts it as one of others.
withLearntAddress :: TxInfo 'Btc -> TxInfo 'Btc
withLearntAddress info = info {txInfoElsewhere = Map.fromList [(otherAddr 0, HeldElsewhere (PortfolioRef 0 1) (legacyPath (Deriv :/ idx 0 :/ idx 4)) "")]}

-- | portfolio1 without the payment that portfolio0 made to it: it gave out
-- the address after its last sync, which reached the block 800002
beforeItsPayment :: PortfolioHistory
beforeItsPayment = reaching syncedInJanuary (PortfolioHistory (PortfolioRef 0 1) "" "Spending" [On btc (PoolHistory PoolNeverSynced [])])

-- | 14 Nov 2023, the day of seenTime on a clock of Central Europe
day14, day13 :: Day
day14 = fromGregorian 2023 11 14
day13 = fromGregorian 2023 11 13

-- | The block 800002, dated 2 Jan 2024 at 12:00 UTC, 13:00 in Central
-- Europe: a sync that reached it knows the whole of 2023
syncedInJanuary :: SyncedTo
syncedInJanuary = SyncedTo 800002 (fakeBlockHash 2) (UTCTime (fromGregorian 2024 1 2) (12 * 3600))

-- | The same block as the best block of a network, which the newest
-- sync of any portfolio reached: 2 Jan 2024 at 12:00 UTC is 1704196800
-- seconds after 1970
bestInJanuary :: BestBlock
bestInJanuary = BestBlock (fakeBlockHash 2) 800002 (Just 1704196800)

-- | A portfolio whose last sync reached the block given on each of its
-- networks. The portfolios of the story have an address on each of
-- their networks and never synced, until a test says so with this. The
-- block is in the chain, as 'poolSyncedTo' stores it: a test of a block
-- that the chain replaced says so with 'reachingStale'.
reaching :: SyncedTo -> PortfolioHistory -> PortfolioHistory
reaching = reachingWith InMainChain

-- | A portfolio whose last sync reached the block given on each of its
-- networks, which a later sync of another portfolio no longer found in
-- the chain
reachingStale :: SyncedTo -> PortfolioHistory -> PortfolioHistory
reachingStale = reachingWith Stale

-- | A portfolio whose last sync reached the block given on each of its
-- networks, with whether that block is stale
reachingWith :: Staleness -> SyncedTo -> PortfolioHistory -> PortfolioHistory
reachingWith staleness reached history =
  history {historyPools = [On net (PoolHistory (PoolReached reached staleness) transactions) | On net (PoolHistory _ transactions) <- historyPools history]}

-- | The figures of a month the wallet knows whole, as activity gives
-- them: how many transactions, what came in, what went out, the fees, and
-- the closing balance
whole :: Natural -> Natural -> Natural -> Natural -> Natural -> Maybe (Coverage, MonthFigures)
whole transactions incoming outgoing fees closing = Just (WholeMonth, MonthFigures transactions incoming outgoing fees closing)

-- | The figures of the month the figures stop in, up to the last sync
upToSync :: Natural -> Natural -> Natural -> Natural -> Natural -> Maybe (Coverage, MonthFigures)
upToSync transactions incoming outgoing fees closing = Just (UpToSync, MonthFigures transactions incoming outgoing fees closing)

-- | 15 Nov 2026 at 14:32:07 on a clock of Central Europe in winter
preparedAt :: ZonedTime
preparedAt = ZonedTime (LocalTime (fromGregorian 2026 11 15) (TimeOfDay 14 32 7)) cet

-- | The hash of the block 2 of the tests as hw writes it: 62 zeros, then
-- 02
hashOfBlock2 :: Text
hashOfBlock2 = "0000000000000000000000000000000000000000000000000000000000000002"

-- | The words w0000, w0001 and on, as many as given: the words of a
-- label higher than a page of a report. A report holds no other word
-- like them.
labelWords :: Int -> [Text]
labelWords count = ["w" <> Text.justifyRight 4 '0' (Text.pack (show number)) | number <- [0 .. count - 1]]

-- | The words given that pages show in the room of their blocks
-- ('textsInRoom'), in the order they are drawn
wordsInRoom :: [Text] -> [[Mark]] -> [Text]
wordsInRoom given pages = [word | page <- pages, text <- textsInRoom page, word <- Text.words text, word `Set.member` wanted]
  where
    wanted = Set.fromList given

-- | The facts of a report under a name
factsNamed :: Text -> Report -> [[Text]]
factsNamed name report = [factLines fact | FactsBlock facts <- reportBlocks report, fact <- facts, factName fact == name]

-- | The rows of each table of a report, each row as the texts of its
-- cells
tablesOf :: Report -> [[[Text]]]
tablesOf report = [[cellText <$> rowCells row | row <- tableRows table] | TableBlock table <- reportBlocks report]

-- | The notes of a report
notesOf :: Report -> [Text]
notesOf report = concat [notes | NotesBlock notes <- reportBlocks report]

-- | The texts of a page, in the order they are drawn
textsOf :: [Mark] -> [Text]
textsOf page = [text | TextMark _ _ _ _ _ _ text <- page]

-- | The texts of a page that stand in the room of its blocks: their line
-- is no lower than 767.89 points down, above the foot of the page. A text
-- lower than that runs into the foot, or off the paper.
textsInRoom :: [Mark] -> [Text]
textsInRoom page = [text | TextMark _ baseline _ _ _ _ text <- page, baseline <= 767.89]

-- | The marks of a page that draw the text given
marksOf :: Text -> [Mark] -> [Mark]
marksOf text page = [mark | mark@(TextMark _ _ _ _ _ _ shown) <- page, shown == text]

{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the statements of the command report share: the balance
-- statement ("Haskoin.Wallet.Report.BalanceStatement") and the account
-- statement ("Haskoin.Wallet.Report.AccountStatement").
--
-- The two statements answer different questions. The first says what
-- the wallets held on a day. The second says what happened to them over
-- a period. They must still agree: the closing balance of an account
-- statement is the balance a balance statement gives for the same day.
-- So they count the transactions by one rule, which is kept here, and
-- neither has a copy of its own.
--
-- They also say the same things about themselves: what kind of asset
-- they are about, who prepared them, that the wallets are self-custody
-- wallets, what they cover, which blocks they were worked out from. A
-- reader who has seen one statement finds the same facts at the same
-- place in the other.
--
-- = What is here
--
-- * The date a statement stops at (the type t'StatementDate'), and the rule
--   that says which transactions count up to it ('lastBlockCounted',
--   'firstDaysCounted'). The rule is explained in
--   "Haskoin.Wallet.Report.BalanceStatement".
--
-- * What a statement is made from: the history of each portfolio
--   (the type t'PortfolioHistory'), and with it how far the last sync of
--   that portfolio went on each network (the type t'PoolSync').
--
-- * How far a statement knows each network: the block every portfolio it
--   covers has reached ('reachedByAll'), the portfolio that holds a
--   statement back ('refuseBehind', 'refuseNeverSynced'), the portfolio
--   that stopped under a block the statement counts ('refuseAhead'), the
--   portfolio whose last sync reached a block that the chain replaced
--   since ('refuseTwoChains', 'refuseStaleBlock'), and the portfolio that
--   holds an address of a transaction and did not count it
--   ('refuseUnread'). The confirmation of a
--   payment goes by the same rules, those of a day aside
--   ("Haskoin.Wallet.Report.PaymentConfirmation"), and so do the journal
--   and the spreadsheet of every portfolio ('refuseExport',
--   'refuseUnreadExport').
--
-- * What a statement covers (the type t'StatementScope'): every wallet, one
--   wallet, or one portfolio.
--
-- * The prices the user gives (the type t'Valuation'), and the check that no
--   asset is left without one ('checkPrices').
--
-- * The reference of a statement ('referenceOf').
--
-- * The title, the facts and the notes both statements state in the
--   same words.
--
-- What a statement shows of the balances or of the transactions is not
-- here. Each statement has its own module for that.
module Haskoin.Wallet.Report.Statement
  ( -- * What a statement is made from
    StatementDate (..),
    PortfolioHistory (..),
    PoolHistory (..),
    PoolSync (..),
    SyncedTo (..),
    syncedTo,
    BlockNamed (..),
    Valuation (..),
    walletsOf,
    networksOf,
    statementTimes,

    -- * What a statement covers
    StatementScope (..),
    covers,
    coveredBy,
    scopeAmong,
    databaseNaming,
    scopeStated,

    -- * How far a statement knows a network
    refuseBehind,
    refuseNeverSynced,
    refuseAhead,
    refuseTwoChains,
    refuseStaleBlock,
    SharedTx (..),
    sharedTxs,
    refuseUnread,
    refuseUnreadStatement,
    refuseUnreadExport,
    refuseExport,
    staleUnder,
    reachedByAll,

    -- * Which transactions count
    dayAt,
    confirmedIn,
    firstDaysCounted,
    knownThrough,
    lastBlockCounted,
    unconfirmedLeftOut,
    syncedBlock,
    countedBlock,
    withBlockHash,

    -- * Prices
    checkPrices,
    priceOf,

    -- * The reference
    referenceOf,
    dateStated,
    valuationStated,

    -- * Naming things
    assetName,
    assetUnit,
    assetTitle,
    longDate,
    longTime,
    counted,
    inZone,

    -- * What both statements say of themselves
    statementTitle,
    statementKind,
    holderFacts,
    preparationFacts,
    coverageFacts,
    valuationFacts,
    syncFacts,
    blockLines,
    preparationNotes,
    leftOutSentence,
    blockNote,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, when)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Containers.ListUtils (nubOrd)
import Data.List (mapAccumL, nub, sortOn, (\\))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (Day, LocalTime (..), TimeZone, UTCTime, ZonedTime (..), defaultTimeLocale, formatTime, utcToLocalTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Type.Equality ((:~:) (..))
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Amounts (showCoins)
import Haskoin.Wallet.Database.BestBlock (LastReached (..), Staleness (..), SyncedBlock (..))
import Haskoin.Wallet.Database.Portfolio (PortfolioRef (..), WalletNaming (..), portfolioRefName, walletName, walletNamingOf)
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, Reason (SyncFirst), failureBecause)
import Haskoin.Wallet.Network (AnyNetwork (..), NetworkRecord, On (..), onNetwork, sameNetwork)
import Haskoin.Wallet.Report.Layout (Fact (..))
import Haskoin.Wallet.Report.Price (Price, priceText)
import Haskoin.Wallet.ShortId (shortHashText)
import Haskoin.Wallet.Util (ZoneAt, offsetText, wholeList)
import Numeric.Natural (Natural)

{- What a statement is made from -}

-- | The date a statement stops at: the end of a day that is over, on the
-- clock of the computer, or the moment the statement is made. The end of
-- a day comes with the zone the clock has at that midnight, so that the
-- statement can say which midnight it means.
data StatementDate = AtEndOf !Day !TimeZone | AtPreparation
  deriving (Eq, Show)

-- | A portfolio as a statement reads it: how the answers name it, the
-- description of its wallet and its own, and its transactions on each
-- network hw shows, as the history gives them
-- ('Haskoin.Wallet.Database.TxInfo.wholeHistory')
data PortfolioHistory = PortfolioHistory
  { historyRef :: !PortfolioRef,
    historyWalletDescription :: !Text,
    historyDescription :: !Text,
    historyPools :: ![On PoolHistory]
  }
  deriving (Eq, Show)

-- | A portfolio on one network: how far its last sync went there, and
-- its transactions, as the history gives them. It is what a
-- t'PortfolioHistory' holds for each network, with it.
data PoolHistory n = PoolHistory !PoolSync ![ListedTx n]
  deriving (Eq, Show)

-- | How far a portfolio knows a network: the block its own last sync
-- reached there, with whether that block is stale, or that it never
-- synced there.
--
-- Each portfolio has its own. The database also keeps the best block of
-- each network, which the newest sync of any portfolio wrote, and a
-- statement does not go by it: a portfolio is often behind that block.
-- The sync that follows a sending reads the portfolios of the payment
-- alone, a block can come between the syncs of two portfolios of one
-- sync, and a sync that fails for one portfolio keeps the others. What
-- a portfolio knows stops at its own block, so a statement goes by the
-- sync of each portfolio it covers ('refuseBehind', 'refuseAhead',
-- 'reachedByAll').
--
-- The portfolios did not always read one state of the chain: the chain
-- can replace its last blocks, and a sync that then ends for one
-- portfolio alone leaves the others on the blocks that were replaced.
-- Their heights do not show it. That sync says it, in the row of each
-- other portfolio (the type t'Staleness'), and a statement rests on no
-- portfolio whose block is stale ('refuseTwoChains').
data PoolSync
  = -- | The last sync of the portfolio on the network reached this block,
    -- and this is whether a later sync of another portfolio still found
    -- it in the chain
    PoolReached !SyncedTo !Staleness
  | -- | The portfolio has an address on the network and never synced
    -- there. hw asked no server about that address, and the views say
    -- that it is not synced.
    PoolNeverSynced
  | -- | The portfolio never synced on the network and has no address
    -- there, so it holds nothing there. Most portfolios use one network
    -- of the several that hw shows.
    PoolWithoutAddress
  deriving (Eq, Show)

-- | The block the last sync of a portfolio reached on a network: its
-- height, its hash, and the time of the block, which the sync stores
-- with it
data SyncedTo = SyncedTo
  { syncedToHeight :: !BlockHeight,
    syncedToHash :: !BlockHash,
    syncedToTime :: !UTCTime
  }
  deriving (Eq, Show)

-- | The block the last sync of a portfolio reached on a network, from
-- what the database keeps of that sync: the block, and the time its
-- header gives, in seconds of Unix time
-- ('Haskoin.Wallet.Database.BestBlock.lastReached')
syncedTo :: LastReached -> SyncedTo
syncedTo kept = SyncedTo kept.reachedBlock.syncedHeight kept.reachedBlock.syncedHash (posixSecondsToUTCTime (fromIntegral kept.reachedTime))

-- | The prices a statement values the balances at: the currency, the
-- price of a coin of each network that has one, and where the prices
-- come from, as the user says it, or nothing
data Valuation = Valuation
  { valuationCurrency :: !Text,
    valuationPrices :: ![(AnyNetwork, Price)],
    valuationSource :: !Text
  }
  deriving (Eq, Show)

-- | A block as a statement names it: its height, its hash when it is
-- known, and the time of the block on the clock of the computer when it
-- is known
data BlockNamed = BlockNamed
  { blockNamedHeight :: !BlockHeight,
    blockNamedHash :: !(Maybe BlockHash),
    blockNamedTime :: !(Maybe LocalTime)
  }
  deriving (Eq, Show)

-- | The wallets of the portfolios, each once, in the order of their
-- indexes: its index, its description, and how many portfolios it has
walletsOf :: [PortfolioHistory] -> [(Natural, Text, Int)]
walletsOf histories =
  [ (index, description, length [() | history <- histories, refWallet (historyRef history) == index])
  | (index, description) <- Map.toAscList (Map.fromList [(refWallet (historyRef history), historyWalletDescription history) | history <- histories])
  ]

-- | The networks of the histories, each once, in the order they come:
-- those hw shows. In a statement every portfolio has the same ones.
networksOf :: [PortfolioHistory] -> [AnyNetwork]
networksOf = nub . concatMap (map onNetwork . historyPools)

-- | Every time a statement reads a day or a time of day from, in UTC:
-- those of the confirmed transactions, and those of the blocks the last
-- syncs of the portfolios reached. The caller asks the computer for the
-- zone at each ('ZoneAt').
statementTimes :: [PortfolioHistory] -> [UTCTime]
statementTimes histories =
  nubOrd . concat $
    [ [syncedToTime reached | PoolReached reached _ <- [sync]]
        <> [time | Just (_, Just time) <- confirmedIn . listedTxInfo <$> transactions]
    | history <- histories,
      On _ (PoolHistory sync transactions) <- historyPools history
    ]

{- What a statement covers -}

-- | What a statement covers among the portfolios of the database: all
-- of them, those of one wallet, or one portfolio. The options --wallet
-- and --portfolio of report narrow a statement down.
--
-- A statement of everything is the default: a declaration of assets
-- that left a wallet out without a word would be wrong. A user still
-- has reasons to narrow one down. A wallet may be that of a business or
-- of another person, with a declaration of its own. A portfolio may be
-- the one account an accountant asked about.
--
-- A statement that is narrowed down says so, in its facts and in the
-- note on what it covers, so that no reader takes it for the whole.
--
-- The portfolios left out still play a part. The rule that says which
-- blocks count looks at the transactions of every portfolio
-- ('lastBlockCounted'), so a portfolio has the same balance in a
-- narrowed statement as in the statement of everything. A payment to a
-- portfolio left out is still known as a transfer, to a portfolio that
-- its line names.
-- So the statements are always worked out from the history of every
-- portfolio, and the scope says which of them are shown.
data StatementScope
  = EveryWallet
  | -- | The portfolios of the wallet of this index
    OneWallet !Natural
  | OnePortfolio !PortfolioRef
  deriving (Eq, Show)

-- | Whether a statement of a scope covers a portfolio
covers :: StatementScope -> PortfolioRef -> Bool
covers scope ref = case scope of
  EveryWallet -> True
  OneWallet wallet -> refWallet ref == wallet
  OnePortfolio portfolio -> ref == portfolio

-- | The portfolios a statement of a scope covers, among those given
coveredBy :: StatementScope -> [PortfolioHistory] -> [PortfolioHistory]
coveredBy scope = filter (covers scope . historyRef)

-- | The scope of a statement among the portfolios of the database: a
-- scope that covers every one of them is that of every wallet. The one
-- wallet of a database, or its one portfolio, is the whole of it, and
-- its statement is then the same as the statement of everything, to the
-- reference.
scopeAmong :: [PortfolioHistory] -> StatementScope -> StatementScope
scopeAmong histories scope
  | all (covers scope . historyRef) histories = EveryWallet
  | otherwise = scope

-- | Whether a statement names the wallets, given every portfolio of
-- the database: only when the database has several wallets, as in every
-- view. A statement narrowed down to one wallet of several still names
-- it, so that a portfolio has one name in every statement.
databaseNaming :: [PortfolioHistory] -> WalletNaming
databaseNaming histories = walletNamingOf (length (walletsOf histories))

-- | The scope of a statement, as its reference states it. A statement
-- of every wallet has no line for it.
scopeStated :: StatementScope -> [Text]
scopeStated scope = case scope of
  EveryWallet -> []
  OneWallet wallet -> ["scope wallet " <> shown wallet]
  OnePortfolio ref -> ["scope portfolio " <> shown (refWallet ref) <> " " <> shown (refPortfolio ref)]
  where
    shown = Text.pack . show

{- How far a statement knows a network -}

-- | Refuse a statement that a portfolio it covers holds back, given the
-- scope of the statement, the date it stops at, and the histories of
-- every portfolio of the database. The networks are looked at in their
-- order, and on each the portfolios in theirs, first for one that never
-- synced ('refuseNeverSynced'). The refusal names the first portfolio
-- that is behind, as the views name a portfolio ('portfolioRefName').
--
-- A statement for the end of a day needs every portfolio it covers to
-- know that day whole (@refuseDayNotWhole@). A statement of now does not: a
-- portfolio is behind the others in normal use (the type t'PoolSync'),
-- and the statement then names the block they all reached
-- ('reachedByAll'). It is still refused when it counts a block above
-- that one ('refuseAhead').
--
-- A portfolio the statement leaves out holds nothing back: --wallet and
-- --portfolio give the statement of the portfolios that are up to date.
--
-- The refusal has a reason ('SyncFirst'), as those of @refuseDayNotWhole@,
-- 'refuseNeverSynced', 'refuseAhead', 'refuseTwoChains' and 'refuseUnread'
-- have: each ends
-- by saying to run hw sync first, and a plain sync is all that it takes. A
-- program that runs hw offers that sync without reading the sentence. Only
-- this code knows that a refusal of a statement is one of these, so it
-- makes the failure itself.
refuseBehind :: StatementScope -> ZoneAt -> StatementDate -> [PortfolioHistory] -> Either Failure ()
refuseBehind scope zoneAt date histories =
  forM_ (networksOf histories) $ \net -> do
    refuseNeverSynced "statement" scope net histories
    forM_ [(ref, reached) | (ref, PoolReached reached _) <- syncsOn net (coveredBy scope histories)] $ \(ref, reached) ->
      refuseDayNotWhole zoneAt date (portfolioRefName (databaseNaming histories) ref) net reached

-- | Refuse a statement, the confirmation of a payment, or an export, when a
-- portfolio it covers has an address on the network and never synced
-- there, while another portfolio of the database did. It is given what is
-- refused, as the sentence names it, the scope, the network and the
-- histories of every portfolio of the database.
--
-- hw asked no server about that address. A statement would show the
-- portfolio with a balance of zero and no transaction, under a block that
-- its sync never reached, and a reader would take the zero for what the
-- chain says. A confirmation would take the address for one of somebody
-- else.
--
-- Two cases refuse nothing. A portfolio without an address on a network
-- holds nothing there. And a network that no portfolio of the database
-- ever synced with holds no statement back: an offline computer never
-- syncs, and must still get its statements. The statement is made, and
-- says that the network was never synced.
refuseNeverSynced :: String -> StatementScope -> AnyNetwork -> [PortfolioHistory] -> Either Failure ()
refuseNeverSynced counting scope net histories =
  when everSynced . forM_ (listToMaybe neverSynced) $ \ref ->
    syncFirst $
      "The addresses of "
        <> cs (portfolioRefName (databaseNaming histories) ref)
        <> " on "
        <> net.name
        <> " were never synced: the "
        <> counting
        <> " could miss their transactions. Run hw sync first"
  where
    everSynced = not (null [() | (_, PoolReached _ _) <- syncsOn net histories])
    neverSynced = [ref | (ref, PoolNeverSynced) <- syncsOn net (coveredBy scope histories)]

-- | Refuse a statement that stops at the end of a day when the last sync
-- of a portfolio, named as given, reached a block of the network dated
-- on that day or before, on the clock of the computer. The portfolio
-- knows every day before the day of that block whole, and that day in
-- part: later blocks may be dated on it too. So it does not know what
-- happened up to the end of the day of the statement, and the statement
-- would leave it out without a word.
refuseDayNotWhole :: (NetworkRecord net) => ZoneAt -> StatementDate -> Text -> net -> SyncedTo -> Either Failure ()
refuseDayNotWhole zoneAt date portfolio net reached = case date of
  AtEndOf day _ ->
    unless (reachedDay > day) . syncFirst $
      "The last sync of "
        <> cs portfolio
        <> " on "
        <> net.name
        <> " reached a block dated "
        <> cs (longDate reachedDay)
        <> ", and the statement is for the end of "
        <> cs (longDate day)
        <> ": it could miss transactions. Run hw sync first"
  AtPreparation -> Right ()
  where
    reachedDay = dayAt zoneAt (syncedToTime reached)

-- | Refuse a statement that counts a block above the block that a
-- portfolio it covers reached on a network, given what is refused, as the
-- sentence names it, the scope of the statement, the network, the last
-- block the statement counts there ('lastBlockCounted') and the histories
-- of every portfolio of the database. The refusal names the first such
-- portfolio, in the order of the portfolios. The confirmation of a payment
-- counts one block, that of its transaction. An export counts the blocks
-- of every transaction ('refuseExport').
--
-- A statement must show one state of the chain for each portfolio it
-- covers. The last block counted is found among the transactions of
-- every portfolio of the database, so that a portfolio has the same
-- balance in every statement. A portfolio whose last sync stopped under
-- that block was never asked about the blocks between the two: it may
-- have a transaction there that hw has not read. The statement would
-- then show one portfolio as of the higher block and another as of a
-- lower one, which is a state the chain never had. A portfolio the
-- statement leaves out can set that block too: the refusal then holds
-- for a statement narrowed down to a portfolio that is behind.
--
-- When every portfolio the statement covers reached the last block
-- counted, nothing is refused here, whatever heights they stopped at: a
-- statement of now is made with a portfolio behind another
-- ('reachedByAll'). A portfolio that never synced on the network, or
-- has no address there, is the matter of 'refuseBehind'.
refuseAhead :: String -> StatementScope -> AnyNetwork -> Maybe BlockHeight -> [PortfolioHistory] -> Either Failure ()
refuseAhead counting scope net lastBlock histories =
  forM_ lastBlock $ \height ->
    forM_ (syncsOn net (coveredBy scope histories)) $ \(ref, sync) -> case sync of
      PoolReached reached _
        | syncedToHeight reached < height ->
            syncFirst $
              "The last sync of "
                <> cs (portfolioRefName (databaseNaming histories) ref)
                <> " on "
                <> net.name
                <> " stopped at block "
                <> show (syncedToHeight reached)
                <> ", and the "
                <> counting
                <> " counts a transaction of block "
                <> show height
                <> ": it could miss transactions. Run hw sync first"
      _ -> Right ()

-- | Refuse a statement, or an export, that would add up two states of the
-- chain of a network. It is given what is refused, as the sentence names
-- it, the scope, the network and the histories of every portfolio of the
-- database. The rule and the sentence are those of 'refuseStaleBlock'.
--
-- The portfolios looked at are those the statement rests on
-- (@staleUnder@): the ones it covers, and any other that has a confirmed
-- transaction on the network, since the blocks of every portfolio say
-- where a statement stops ('lastBlockCounted'). A portfolio that the
-- statement leaves out and that has no such transaction holds nothing
-- back.
refuseTwoChains :: String -> StatementScope -> AnyNetwork -> [PortfolioHistory] -> Either Failure ()
refuseTwoChains counting scope net histories = refuseStaleBlock counting (databaseNaming histories) net (staleUnder scope net histories)

-- | Refuse what would rest on a stale block of a network: a statement,
-- the confirmation of a payment
-- ("Haskoin.Wallet.Report.PaymentConfirmation"), an export
-- ('refuseExport'), or the figures of activity
-- ("Haskoin.Wallet.Activity"), as the word given names it in the
-- sentence. It is given how the portfolios are named, the network, and
-- each portfolio that this rests on and whose last sync reached a block
-- that is stale ('Stale'), with the height of that block, in the order of
-- the portfolios. The refusal names the first one.
--
-- The chain sometimes replaces its last blocks with others: a
-- reorganisation. A sync that ends for one portfolio alone after that,
-- as when the server fails partway or after a sending, leaves another
-- portfolio with the balances of the blocks that were replaced. A
-- statement of both would add up balances of two states of the chain
-- that never stood together, and name one block for them. A confirmation
-- would count the blocks of the new chain on top of a transaction that
-- this chain may not have.
--
-- Nothing a portfolio keeps of its own sync shows it. The chain that
-- replaces a block ends higher than that block, so the two portfolios
-- most often stopped at two heights, and two heights are what a
-- portfolio behind another has in normal use. So the sync says it: each
-- one asks its store whether the block that every other portfolio of
-- the network reached is still in the chain, and keeps the answer with
-- that portfolio (the type t'Staleness'). After any sync, the portfolios
-- that are not stale all reached a block of one chain, whatever their
-- heights: a statement of portfolios that stopped at different heights
-- of it is made ('reachedByAll').
--
-- The refusal has the reason of the others ('SyncFirst'): the sync of
-- the portfolio that was left behind reads the new blocks. This is the
-- one place that states the rule and makes the sentence.
--
-- A block is also taken for stale when the server of the later sync had
-- not reached it. So the sentence states only what @hw@ knows: that
-- the block was not in the chain that sync saw.
refuseStaleBlock :: (NetworkRecord net) => String -> WalletNaming -> net -> [(PortfolioRef, BlockHeight)] -> Either Failure ()
refuseStaleBlock counting naming net stale =
  forM_ (listToMaybe stale) $ \(ref, height) ->
    syncFirst $
      "The block that the last sync of "
        <> cs (portfolioRefName naming ref)
        <> " on "
        <> net.name
        <> " reached, at height "
        <> show height
        <> ", was not in the chain at a later sync of another portfolio: the "
        <> counting
        <> " would count blocks that the chain may have replaced. Run hw sync first"

-- | A live transaction of a portfolio that also has addresses of a
-- portfolio of the database among those it counts as of others: what
-- 'refuseUnread' needs of it, and nothing of the transaction itself. An
-- export reads its portfolios one after the other, and keeps these alone.
data SharedTx n = SharedTx
  { sharedTxid :: !TxHash,
    -- | The portfolio that has the transaction
    sharedOf :: !PortfolioRef,
    -- | The height of its block. Nothing for an unconfirmed one.
    sharedBlock :: !(Maybe BlockHeight),
    -- | The addresses that the portfolio counts as of others and that a
    -- portfolio of the database holds, with the one that holds each
    sharedHeld :: !(Map.Map (Address n) PortfolioRef),
    -- | The addresses that the portfolio counts as its own
    sharedOwn :: !(Set.Set (Address n))
  }

-- | The live transactions of a portfolio that have addresses of a
-- portfolio of the database among those of others ('txInfoElsewhere'),
-- all worked out before this ends ('wholeList')
sharedTxs :: PortfolioRef -> [TxInfo n] -> [SharedTx n]
sharedTxs ref infos =
  wholeList
    [ SharedTx (chainTxid status) ref block (Map.map elsewherePortfolio (txInfoElsewhere info)) (Map.keysSet (summaryMyOutputs summary) <> Map.keysSet (summaryMyInputs summary))
    | info <- infos,
      not (Map.null (txInfoElsewhere info)),
      OnChain status <- [txInfoStatus info],
      not (chainDead status),
      let summary = txInfoSummary info
          block = case chainBlock status of
            Store.BlockRef height _ -> Just height
            Store.MemRef _ -> Nothing
    ]

-- | Refuse a statement, the confirmation of a payment, or an export, when
-- a transaction it counts has an address of a portfolio it covers, and the
-- last sync of that portfolio did not count the address as its own. It is
-- given what is refused, as the sentence names it, the scope, whether it
-- counts a transaction of a block, or an unconfirmed one, how the
-- portfolios are named, the network, and the transactions there that
-- portfolios share, those of every portfolio of the database
-- ('sharedTxs'). The refusal names the first such portfolio.
--
-- A sync knows the addresses its portfolio has at that time. Two things
-- leave a transfer half read, with no height that shows it:
--
-- * The portfolio gave out the address later. Its last sync may be far
--   above the block of the transaction, which it never asked about. When
--   the portfolio also made the transaction, it has it, and counts its own
--   address as one of somebody else.
--
-- * The transaction is unconfirmed, and the sync that read it ended for
--   one portfolio and failed for the other.
--
-- The transfer would then pass for a payment to somebody else, though the
-- database knows whose the address is. The next sync asks about every
-- address of the portfolio, and makes the summaries of an address that it
-- sees paid for the first time again.
--
-- Each portfolio that has a transaction has an address in it. So when two
-- have it, each finds the address of the other, and both are among the
-- transactions given: one that is not there does not have it.
--
-- As for the other rules, a portfolio that is left out holds nothing back:
-- the one that paid still gets the confirmation of its own side.
refuseUnread :: (NetworkRecord net) => String -> StatementScope -> (Maybe BlockHeight -> Bool) -> WalletNaming -> net -> [SharedTx n] -> Either Failure ()
refuseUnread counting scope counts naming net shared =
  forM_ (listToMaybe unread) $ \(txid, holder) ->
    syncFirst $
      "The transaction "
        <> shortHashText txid
        <> " on "
        <> net.name
        <> " has an address of "
        <> nameOf holder
        <> ", which the last sync of "
        <> nameOf holder
        <> " did not count as its own: the "
        <> counting
        <> " would count it as an address of somebody else. Run hw sync first"
  where
    nameOf = cs . portfolioRefName naming
    unread =
      [ (sharedTxid tx, holder)
      | tx <- shared,
        counts (sharedBlock tx),
        (address, holder) <- Map.toList (sharedHeld tx),
        covers scope holder,
        (sharedTxid tx, holder, address) `Set.notMember` owned
      ]
    owned = Set.fromList [(sharedTxid tx, sharedOf tx, address) | tx <- shared, address <- Set.toList (sharedOwn tx)]

-- | 'refuseUnread' for a statement, given its scope, its date, the network,
-- the last block it counts there and the transactions of every portfolio
-- on that network. A statement for the end of a day looks at the blocks it
-- counts alone. A statement of now also looks at the unconfirmed
-- transactions: it leaves them out, and states what they would change
-- ('unconfirmedLeftOut'), which one side of a transfer gives wrong.
refuseUnreadStatement :: (NetworkRecord net) => StatementScope -> StatementDate -> WalletNaming -> net -> Maybe BlockHeight -> [(PortfolioHistory, [ListedTx n])] -> Either Failure ()
refuseUnreadStatement scope date naming net lastBlock pools =
  refuseUnread "statement" scope counts naming net (concat [sharedTxs (historyRef history) (listedTxInfo <$> transactions) | (history, transactions) <- pools])
  where
    counts block = if isJust block then block <= lastBlock else date == AtPreparation

-- | 'refuseUnread' for an export, which covers every portfolio and has
-- every transaction, given the transactions that portfolios share on each
-- network
refuseUnreadExport :: String -> WalletNaming -> [On SharedTx] -> Either Failure ()
refuseUnreadExport export naming shared =
  forM_ (nubOrd (onNetwork <$> shared)) $ \(AnyNetwork net) ->
    refuseUnread export EveryWallet (const True) naming net [tx | On txNet tx <- shared, Just Refl <- [sameNetwork txNet net]]

-- | Refuse an export of every portfolio of the database, named as the
-- sentence names it: the journal of exportjournal or the spreadsheet of
-- exportsheet. It is given the last block with a confirmed transaction of
-- any portfolio on each network that has some, and the histories of every
-- portfolio. Only the syncs of the histories are read, so they need no
-- transaction.
--
-- An export goes to an accountant, as a statement does. A payment that
-- the chain no longer has must not be in it. Neither must a transfer
-- between two portfolios of which one side is not read yet, since it would
-- pass for a payment to somebody else. So it goes by the rules of a
-- statement of now that covers every wallet: it has every transaction up
-- to now, and the rule about the end of a day has no use for it.
--
-- These rules go by the syncs, and come before the export reads its
-- transactions. The last rule needs the transactions, and comes once the
-- export has read them ('refuseUnreadExport').
--
-- As for a statement, a network that no portfolio ever synced with refuses
-- nothing ('refuseNeverSynced'): an offline computer gets its exports.
refuseExport :: String -> Map.Map AnyNetwork BlockHeight -> [PortfolioHistory] -> Either Failure ()
refuseExport export lastBlocks histories =
  forM_ (networksOf histories) $ \net -> do
    refuseNeverSynced export EveryWallet net histories
    refuseTwoChains export EveryWallet net histories
    refuseAhead export EveryWallet net (Map.lookup net lastBlocks) histories

-- | The portfolios under a statement of a scope, on a network, whose
-- last sync reached a block that is stale, each with the height of that
-- block: among the portfolios the statement covers, and each other
-- portfolio that has a confirmed transaction there, in the order of the
-- portfolios ('refuseTwoChains')
staleUnder :: StatementScope -> AnyNetwork -> [PortfolioHistory] -> [(PortfolioRef, BlockHeight)]
staleUnder scope net histories =
  [ (historyRef history, syncedToHeight reached)
  | history <- histories,
    pool@(On _ (PoolHistory (PoolReached reached Stale) transactions)) <- historyPools history,
    onNetwork pool == net,
    covers scope (historyRef history) || any (isJust . confirmedIn . listedTxInfo) transactions
  ]

-- | The refusal of a statement, of a confirmation, of an export, or of the
-- figures of activity, that a plain sync clears, with its sentence: the
-- failure with the reason that says so ('SyncFirst')
syncFirst :: String -> Either Failure a
syncFirst = Left . failureBecause SyncFirst

-- | The block every portfolio given has reached on a network: the
-- lowest of the blocks their last syncs reached there, which is what a
-- statement of these portfolios names as the block it is synced to.
-- Nothing when none of them ever synced there.
--
-- The portfolios are those a statement covers. One that is ahead of the
-- others knows more, and the statement still says no more than what
-- holds for each of them: it must not name a block that one of its
-- portfolios never reached. They all reached it, the higher ones on
-- their way: a statement of a portfolio that reached a block of another
-- state of the chain is refused ('refuseTwoChains'). No block the
-- statement counts is above it ('refuseAhead').
reachedByAll :: AnyNetwork -> [PortfolioHistory] -> Maybe SyncedTo
reachedByAll net histories = listToMaybe (sortOn syncedToHeight [reached | (_, PoolReached reached _) <- syncsOn net histories])

-- | How far each of the portfolios given knows a network, in their order
syncsOn :: AnyNetwork -> [PortfolioHistory] -> [(PortfolioRef, PoolSync)]
syncsOn net histories =
  [ (historyRef history, sync)
  | history <- histories,
    pool@(On _ (PoolHistory sync _)) <- historyPools history,
    onNetwork pool == net
  ]

{- Which transactions count -}

-- | The day a time falls on, on the clock of the computer
dayAt :: ZoneAt -> UTCTime -> Day
dayAt zoneAt time = localDay (utcToLocalTime (zoneAt time) time)

-- | The block of a live confirmed transaction: its height, and the time
-- of the block. Nothing for an unconfirmed transaction, for a dead one
-- and for one in preparation.
confirmedIn :: TxInfo n -> Maybe (BlockHeight, Maybe UTCTime)
confirmedIn info = case txInfoStatus info of
  OnChain status
    | not (chainDead status),
      Store.BlockRef height _ <- chainBlock status ->
        Just (height, chainTime status)
  _ -> Nothing

-- | The first day each block counts for, given the blocks of the confirmed
-- transactions of every portfolio on a network, each with its time: the
-- lowest day among its own and those of the higher blocks, on the clock
-- of the computer. A statement that stops at the end of a day counts the
-- block when that day is this one or a later one. No day for a block that
-- has no time, when no higher block has one: only a statement of now
-- counts it.
--
-- This is the one rule that says which transactions count
-- ('lastBlockCounted'). A block counts as soon as it, or a block above
-- it, is dated in time: the dates of the blocks do not always follow
-- their order, and a statement that left such a block out would show a
-- state the chain never had. Stated by block, the rule answers every day
-- in one pass over the blocks, which the figures of every month and the
-- balance of every day need ("Haskoin.Wallet.Activity").
firstDaysCounted :: ZoneAt -> [(BlockHeight, Maybe UTCTime)] -> Map.Map BlockHeight (Maybe Day)
firstDaysCounted zoneAt blocks =
  Map.fromDistinctDescList (snd (mapAccumL lowest Nothing (Map.toDescList dated)))
  where
    -- A block has one time, whichever transaction gives it
    dated = Map.fromListWith earliest [(height, dayAt zoneAt <$> time) | (height, time) <- blocks]
    -- From the highest block down, the lowest day so far
    lowest above (height, own) = let firstDay = earliest above own in (firstDay, (height, firstDay))

-- | The day a portfolio knows a network up to, and not whole, given the
-- first day each block of the confirmed transactions of every portfolio
-- counts for ('firstDaysCounted') and the block its last sync reached:
-- the first day that block counts for. It is the day the block is dated
-- on, or an earlier day that a higher block is dated on.
--
-- The portfolio knows every day before it whole. From that day on, a
-- block above the one it reached may count, which its sync never read:
-- the higher block that another portfolio has a transaction in, or one
-- that no sync has read yet. A height against the last block counted is
-- what refuses a statement ('refuseBehind', 'refuseAhead'), and this is
-- the same comparison, stated as a day: a statement of the portfolio
-- for the end of a day is refused for its last sync from this day on,
-- and for no day before it. The figures of activity stop on this day
-- ("Haskoin.Wallet.Activity"), so the two agree on what a portfolio
-- knows.
--
-- The day of the block alone would not do. The dates of the blocks do
-- not always follow their order, so a block above the one the portfolio
-- reached can be dated a day before it, and it then counts for a day
-- that the portfolio would take for whole.
knownThrough :: ZoneAt -> Map.Map BlockHeight (Maybe Day) -> SyncedTo -> Day
knownThrough zoneAt firstDays reached = maybe own (min own) (snd =<< Map.lookupGT (syncedToHeight reached) firstDays)
  where
    own = dayAt zoneAt (syncedToTime reached)

-- | The earlier of two days, where one may not be known
earliest :: Maybe Day -> Maybe Day -> Maybe Day
earliest (Just one) (Just other) = Just (min one other)
earliest one other = one <|> other

-- | The last block a statement counts on a network, given the
-- transactions of every portfolio there: the highest block that is
-- dated on the day of the statement or before, among those of the
-- confirmed transactions. A statement of now counts every confirmed
-- transaction. Nothing when no transaction counts.
--
-- Every block up to that one counts, even one dated after the day: the
-- dates of the blocks do not always follow their order, and a statement
-- that left such a block out would show a state the chain never had
-- ('firstDaysCounted').
lastBlockCounted :: ZoneAt -> StatementDate -> [TxInfo n] -> Maybe BlockHeight
lastBlockCounted zoneAt date transactions = fst <$> Map.lookupMax inTime
  where
    firstDays = firstDaysCounted zoneAt (mapMaybe confirmedIn transactions)
    inTime = case date of
      AtPreparation -> firstDays
      -- A block without a day cannot be said to be dated in time
      AtEndOf day _ -> Map.filter (maybe False (<= day)) firstDays

-- | The unconfirmed transactions among those given, of one portfolio or
-- of several on a network: how many, each counted once even when two
-- portfolios see it, and what they add up to over the portfolios. A
-- payment from one portfolio to another adds up to its fee.
unconfirmedLeftOut :: [TxInfo n] -> (Int, Integer)
unconfirmedLeftOut transactions = (length (nubOrd (fst <$> unconfirmed)), sum (snd <$> unconfirmed))
  where
    unconfirmed =
      [ (chainTxid status, summaryAmount (txInfoSummary info))
      | info <- transactions,
        OnChain status <- [txInfoStatus info],
        not (chainDead status),
        Store.MemRef _ <- [chainBlock status]
      ]

-- | The block the last syncs reached, as a statement names it, with its
-- time on the clock of the computer
syncedBlock :: ZoneAt -> SyncedTo -> BlockNamed
syncedBlock zoneAt reached =
  BlockNamed (syncedToHeight reached) (Just (syncedToHash reached)) (Just (utcToLocalTime (zoneAt time) time))
  where
    time = syncedToTime reached

-- | A block a report counts up to, at the height given, as the report
-- names it. Its time is that of the transactions it holds, among those
-- given. Its hash is known when it is the block the report names as the
-- one the last sync reached, which is given when there is one, and is
-- otherwise asked of the server ('withBlockHash'). The height alone
-- tells the block here: a statement that rests on a portfolio whose
-- block the chain replaced is refused, one that it leaves out and that
-- has a transaction too ('refuseTwoChains').
countedBlock :: ZoneAt -> Maybe BlockNamed -> [TxInfo n] -> BlockHeight -> BlockNamed
countedBlock zoneAt synced transactions height =
  BlockNamed
    height
    (listToMaybe [hash | Just reached <- [synced], blockNamedHeight reached == height, Just hash <- [blockNamedHash reached]])
    (listToMaybe [utcToLocalTime (zoneAt time) time | (confirmedAt, Just time) <- mapMaybe confirmedIn transactions, confirmedAt == height])

-- | A block of a network with the hash given for its network and its
-- height, among the hashes the server gave. A block whose hash is
-- already known keeps it, and one no hash is given for stays without.
withBlockHash :: (NetworkRecord net) => [(AnyNetwork, BlockHeight, BlockHash)] -> net -> BlockNamed -> BlockNamed
withBlockHash hashes net block = case blockNamedHash block of
  Just _ -> block
  Nothing -> block {blockNamedHash = listToMaybe [hash | (hashNet, height, hash) <- hashes, hashNet.name == net.name, height == blockNamedHeight block]}

{- Prices -}

-- | Check the prices of a statement against the networks it covers and
-- those the wallets hold coins on. The prices are refused when one
-- names a network the statement does not cover, when a network has two
-- prices, and when an asset the wallets hold has no price: the total
-- value would leave that asset out and still look complete.
checkPrices :: Valuation -> [AnyNetwork] -> [AnyNetwork] -> Either String ()
checkPrices valuation covered held = do
  forM_ priced $ \net ->
    unless (net `elem` covered) . Left $
      "The statement does not cover " <> net.name <> ", which --price names: it covers " <> listed covered
  forM_ (priced \\ nub priced) $ \net ->
    Left ("--price names " <> net.name <> " twice: give one price for each network")
  forM_ held $ \net ->
    unless (net `elem` priced) . Left $
      "The wallets hold coins on " <> net.name <> ", which has no price: give one with --price " <> net.name <> "=PRICE, or the total value would leave them out"
  where
    priced = fst <$> valuationPrices valuation
    listed :: [AnyNetwork] -> String
    listed networks = cs (Text.intercalate ", " [cs net.name | net <- networks])

-- | The price of an asset, when the statement has prices and one for it
priceOf :: (NetworkRecord net) => Maybe Valuation -> net -> Maybe Price
priceOf valuation net = listToMaybe [price | Just prices <- [valuation], (priced, price) <- valuationPrices prices, priced.name == net.name]

{- The reference -}

-- | The reference of a statement, given what it states as lines of
-- text in a fixed order: eight hexadecimal digits in two groups, as in
-- 3F9A-52C1. It is the start of the SHA-256 hash of the lines.
--
-- Two statements with the same reference state the same. When a tax
-- office asks about a statement, both sides can tell which one it is.
referenceOf :: [Text] -> Text
referenceOf stated = Text.toUpper (Text.take 4 digest <> "-" <> Text.take 4 (Text.drop 4 digest))
  where
    digest = Text.pack (show (hashWith SHA256 (encodeUtf8 (Text.unlines stated))))

-- | The date a statement stops at, as its reference states it. A
-- statement of now, made at the time given, is dated to the minute, so
-- each has a reference of its own.
dateStated :: ZonedTime -> StatementDate -> Text
dateStated prepared date = case date of
  AtEndOf day _ -> "end of " <> Text.pack (show day)
  AtPreparation -> "at " <> Text.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (zonedTimeToLocalTime prepared))

-- | The prices of a statement, as its reference states them: the
-- currency, then each price. No line without prices.
valuationStated :: Maybe Valuation -> [Text]
valuationStated valuation =
  concat
    [ ("currency " <> valuationCurrency prices)
        : [Text.unwords ["price", cs net.name, priceText price] | (net, price) <- valuationPrices prices]
    | Just prices <- [valuation]
    ]

{- Naming things -}

-- | The name of the asset of a network, as a reader outside of hw knows
-- it. A test network has no name of its own, and is named after the
-- word hw has for it.
assetName :: (NetworkRecord net) => net -> Text
assetName net = case net.name of
  "btc" -> "Bitcoin"
  "bch" -> "Bitcoin Cash"
  name -> "Test network " <> cs name

-- | The unit of the amounts of a network: its name in capitals, as in
-- BTC and BCH. The journal for ledger names its commodities the same
-- way.
assetUnit :: (NetworkRecord net) => net -> Text
assetUnit net = Text.toUpper (cs net.name)

-- | An asset with its unit, as in Bitcoin (BTC)
assetTitle :: (NetworkRecord net) => net -> Text
assetTitle net = assetName net <> " (" <> assetUnit net <> ")"

-- | A day written in full, as in 31 December 2025. The month is a word,
-- so that no reader takes the day for the month.
longDate :: Day -> Text
longDate = Text.pack . formatTime defaultTimeLocale "%-d %B %Y"

-- | A time on a clock as a day and a time of day, as in 15 November
-- 2026, 14:32
longTime :: LocalTime -> Text
longTime time = longDate (localDay time) <> ", " <> Text.pack (formatTime defaultTimeLocale "%H:%M" (localTimeOfDay time))

-- | A count with its noun, in the singular for one: 1 portfolio, 2
-- portfolios
counted :: Int -> Text -> Text
counted count noun = Text.pack (show count) <> " " <> noun <> (if count == 1 then "" else "s")

-- | The zone of a time, as a statement writes it after the time: a
-- space, then the offset in brackets, as in (UTC+01:00)
inZone :: TimeZone -> Text
inZone zone = " (" <> offsetText zone <> ")"

{- What both statements say of themselves -}

-- | The title of a statement, given its name, as in Digital Asset
-- Balance Statement.
--
-- A statement is laid out as a bank lays out its own, and it is filed
-- with them. "Balance Statement" alone would read as the statement of
-- a bank account. So the title says first what kind of asset the
-- statement is about. The title is also at the foot of every page and
-- in the properties of the file, so a page on its own says it too.
--
-- "Digital asset" is the term of tax forms and of accounting for what
-- the wallets hold. The line above the title says "cryptocurrency",
-- the word most readers know ('statementKind'). A reader who knows
-- either word is told.
statementTitle :: Text -> Text
statementTitle name = "Digital Asset " <> name

-- | The line above the title of a statement, given what the statement
-- lists, as in Statement of cryptocurrency holdings. See
-- 'statementTitle' for why it names the kind of asset.
statementKind :: Text -> Text
statementKind listed = "Statement of cryptocurrency " <> listed

-- | The fact that names the holder, when the user gave one
holderFacts :: Text -> [Fact]
holderFacts holder = [Fact "Holder" [holder] | not (Text.null holder)]

-- | The facts about how a statement was made: when, by whom, its
-- reference, and that the wallets are self-custody wallets. A statement
-- looks like one a bank sends, and no bank made it, so it says who did.
preparationFacts :: ZonedTime -> Text -> [Fact]
preparationFacts prepared reference =
  [ Fact "Prepared on" [longTime (zonedTimeToLocalTime prepared) <> inZone (zonedTimeZone prepared)],
    Fact "Prepared by" ["The holder, from public blockchain data. Not audited."],
    Fact "Reference" [reference],
    Fact "Custody" ["Self-custody: the holder keeps the keys. No exchange or online wallet."]
  ]

-- | The facts about what a statement covers: its wallets, each with its
-- description and how many portfolios it has, and its assets. A wallet
-- is named only when the database has several, as in every view.
--
-- A statement narrowed down to one wallet or to one portfolio says
-- "only" after its name, so that the fact alone tells that the holder
-- has more.
coverageFacts :: StatementScope -> WalletNaming -> [(Natural, Text, Int)] -> [AnyNetwork] -> [Fact]
coverageFacts scope naming wallets networks =
  [ Fact "Wallets" walletLines,
    Fact "Assets" [Text.intercalate ", " (assetTitle <$> networks)]
  ]
  where
    walletLines = case (scope, naming, wallets) of
      (OnePortfolio ref, _, _) -> [portfolioRefName naming ref <> " only"]
      (OneWallet _, _, _) -> [walletLine " only" wallet | wallet <- wallets]
      (EveryWallet, WithoutWallets, [(_, description, portfolios)]) ->
        ("1 wallet, " <> counted portfolios "portfolio") : [description | not (Text.null description)]
      (EveryWallet, _, _) -> walletLine "" <$> wallets
    walletLine only (index, description, portfolios) =
      walletName index <> only <> ", " <> counted portfolios "portfolio" <> (if Text.null description then "" else ": " <> description)

-- | The fact about the prices of a statement, when it has some: their
-- currency, that the holder gave them, and where they came from
valuationFacts :: Maybe Valuation -> [Fact]
valuationFacts valuation =
  [ Fact "Valuation" (("In " <> valuationCurrency prices <> ", at the prices the holder gave") : ["Source of the prices: " <> valuationSource prices | not (Text.null (valuationSource prices))])
  | Just prices <- [valuation]
  ]

-- | The fact that says how far each network was synced: the block the
-- last syncs of the portfolios of the statement reached
-- ('reachedByAll'), with its date, or that it was never synced
syncFacts :: [(AnyNetwork, Maybe BlockNamed)] -> [Fact]
syncFacts networks = [Fact "Blockchain data" (syncedLine <$> networks)]
  where
    syncedLine (net, synced) =
      assetName net <> ": " <> case synced of
        Nothing -> "not synchronised"
        Just block -> "synchronised to block " <> shown (blockNamedHeight block) <> maybe "" (\time -> ", dated " <> longTime time) (blockNamedTime block)
    shown = Text.pack . show

-- | A block as the section Blockchain data names it, on two lines: its
-- height and its date, then its hash, or that the server did not give
-- it
blockLines :: BlockNamed -> [Text]
blockLines block =
  [ "Block " <> Text.pack (show (blockNamedHeight block)) <> maybe "" (\time -> ", dated " <> longTime time) (blockNamedTime block),
    maybe "Hash not available: the server did not give it" (\hash -> "Hash " <> blockHashToHex hash) (blockNamedHash block)
  ]

-- | The first notes of a statement: who prepared it, that the wallets
-- are self-custody wallets, and what it covers. A reader must not take
-- a statement for the confirmation of a third party, or its figures for
-- all that the holder owns. A statement narrowed down to one wallet or
-- to one portfolio names it, and says that the holder has others.
preparationNotes :: StatementScope -> WalletNaming -> [Text]
preparationNotes scope naming =
  [ "This statement was prepared by the holder of the wallets, from the data of public blockchains. No third party has audited or confirmed it.",
    "The wallets are self-custody wallets: the holder keeps the keys that control the assets. They are not accounts at an exchange, at a bank or with an online wallet service, and no third party holds the assets.",
    case scope of
      EveryWallet -> "The statement covers only the wallets it was prepared from. Assets the holder keeps elsewhere, such as at an exchange or in another wallet, are not part of it."
      OneWallet wallet -> narrowedTo (walletName wallet)
      OnePortfolio ref -> narrowedTo (portfolioRefName naming ref)
  ]
  where
    narrowedTo name =
      "The statement covers only "
        <> name
        <> ". The other wallets and portfolios of the holder are not part of it, and neither are assets the holder keeps elsewhere, such as at an exchange."

-- | The sentence of a note that says what the unconfirmed transactions
-- of a network would change, given how many a statement of now left out
-- and what they add up to. Nothing when it left none out.
leftOutSentence :: (NetworkRecord net) => net -> (Int, Integer) -> Maybe Text
leftOutSentence net leftOut = case leftOut of
  (0, _) -> Nothing
  (unconfirmed, amount) ->
    Just $
      "On "
        <> assetName net
        <> ", "
        <> counted unconfirmed "unconfirmed transaction"
        <> (if unconfirmed == 1 then " was" else " were")
        <> " left out, which would change the balance by "
        <> (if amount >= 0 then "+" else "")
        <> showCoins amount
        <> " "
        <> assetUnit net
        <> "."

-- | The note that says how a statement names a block
blockNote :: Text
blockNote = "A block is named by its height and by its hash, which identifies it on the blockchain."

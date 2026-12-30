{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | The store, as the wallet asks it: a record of questions that hw fills
-- with the web client of a haskoin-store ('webStore') and that the tests
-- fill with scripted answers, so that the sync and the commands can be
-- played out without a network. The connections a run of hw keeps open to
-- the store are here ('newConnections'). Sending a transaction through the
-- store and waiting for the store to see it is here too.
module Haskoin.Wallet.Store where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader (MonadIO (..), MonadTrans (lift))
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, find, intercalate, isPrefixOf)
import Data.List.Split (chunksOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Haskoin
import Haskoin.Store.Api.Addresses (getAddrTxs, getAddrsBalance, getAddrsUnspent)
import Haskoin.Store.Api.Blocks (getBlockBest, getBlockHeights, getBlockLatest)
import Haskoin.Store.Api.Client (StoreClient, StoreConfig (..), StoreFailure, newStoreClient, storeCall, storeStrict)
import Haskoin.Store.Api.Common (unknownLimits)
import Haskoin.Store.Api.Errors (ApiError (..))
import Haskoin.Store.Api.Health (getHealth)
import Haskoin.Store.Api.Transactions (Published (..), getTxs, getTxsBlock, getTxsRaw, postTx)
import qualified Haskoin.Store.Data as Store
import Haskoin.Store.WebCommon (GetAddrTxs (..), GetAddrsBalance (..), GetAddrsUnspent (..), GetBlockBest (..), GetBlockHeights (..), GetBlockLatest (..), GetHealth (..), GetTxs (..), GetTxsBlock (..), GetTxsRaw (..), HeightsParam (..), LimitParam (..), LimitsParam (..), NoTx (..), PostTx (..), defaultLimitsParam)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Failure (Failure, ServerReason (..), failureBecause, failureSaying, failureText, orFail, reworded, serverFailure)
import qualified Haskoin.Wallet.Failure as Reason (Reason (..))
import Haskoin.Wallet.Indexer.Address (indexerOfAddress)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, NetworkRecord, On (..), sameNetwork, withAnyNetwork)
import Haskoin.Wallet.Util (quotedStart, quotedText)
import Network.HTTP.Types.Status (statusCode)
import Numeric.Natural (Natural)
import UnliftIO.Async (pooledMapConcurrentlyN)
import Warpy.Client (TransportSettings (..), defaultTransportSettings)
import Warpy.Endpoint (Endpoint)
import qualified Warpy.Error as Warpy
import Warpy.Stream (Stream, Whole)

{- The questions -}

-- | The questions the sync asks the store. Every answer is complete: a
-- function that lists things lists all of them, and the sync checks the
-- counts the store gives against the lists it returns, so that a truncated
-- answer is an error rather than lost coins or transactions.
data Store n = Store
  { -- | Fails when the store is not in a state to be trusted, or when the
    -- network has no server at all ('HealthFailure')
    storeHealth :: ExceptT HealthFailure IO (),
    -- | The same check by a new report of the store, which fails as
    -- 'storeHealth' does: the second check of a sync that found a
    -- transaction of the wallet gone from the store
    -- ('Haskoin.Wallet.Sync.asksHealthAgain'). The store of a run asks
    -- for that report a second or more after its last answer to any
    -- question ('checkedOnce'), which is the whole point of it:
    -- 'healthNewsAge' says why.
    storeHealthAgain :: ExceptT HealthFailure IO (),
    -- | The best block of the chain, without its list of transactions:
    -- hw reads its header and its height, and the list of a full block of
    -- Bitcoin is some 400 kB of an answer. The web store refuses a height
    -- that no chain reaches ('reachableBest').
    storeBestBlock :: ExceptT Failure IO (Store.BlockData n),
    -- | The blocks the store knows at each of the heights, in the main
    -- chain or not, without their lists of transactions: one question for
    -- all the heights, which the web store sends a hundred heights at a
    -- time ('requestBatch'). A height the store has no block at gives none.
    storeBlocksAtHeights :: [BlockHeight] -> ExceptT Failure IO [Store.BlockData n],
    -- | The latest blocks of the main chain, newest first: a hundred at
    -- most, without their lists of transactions
    storeLatestBlocks :: ExceptT Failure IO [Store.BlockData n],
    -- | The transactions of a block, in their order in it
    storeBlockTransactions :: BlockHash -> ExceptT Failure IO [Store.Transaction n],
    -- | The balance of each of the addresses, including its transaction
    -- and coin counts
    storeBalances :: [Address n] -> ExceptT Failure IO [Store.Balance n],
    -- | The newest n transactions of an address, newest first
    storeAddressTxs :: Address n -> Natural -> ExceptT Failure IO [Store.TxRef],
    -- | The transactions with the given ids, deleted ones included; a
    -- transaction the store does not know is left out. Its failure tells
    -- an answer too large from any other ('TxsFailure'): the sync asks
    -- again about fewer transactions. Every other caller takes
    -- 'transactionsOf'.
    storeTransactions :: [TxHash] -> ExceptT TxsFailure IO [Store.Transaction n],
    -- | Every unspent output of the addresses
    storeUnspents :: [Address n] -> ExceptT Failure IO [Store.Unspent n],
    -- | The raw transactions with the given ids; a transaction the store
    -- does not know is left out
    storeRawTransactions :: [TxHash] -> ExceptT Failure IO [Tx n],
    -- | Hand a signed transaction to the network. A haskoin-store
    -- hands it to its node over RPC, and answers 202 when the node took
    -- it, 200 when the transaction is in a block already, and an error
    -- with the reason of the node when it refused it. The failure says
    -- whether the node can have the transaction ('PublishFailure'). The
    -- store lists the transaction a moment later; hw waits for that
    -- before it tells the user that the network has it ('listingOf').
    storePublish :: Tx n -> ExceptT PublishFailure IO (),
    -- | The longest pause between two asks whether the store lists a
    -- transaction it was handed, in microseconds ('listedSoon'): a second
    -- for a haskoin-store, whose node announces a transaction it took
    -- within about that time, and nothing for a store of the tests, which
    -- lists a transaction at once or never, and is asked once.
    storeListingPause :: Int,
    -- | Told of each failure of the store: a question it did not answer,
    -- and an answer hw refused ('refusedAnswer'). It does nothing, unless
    -- 'notingFailures' makes it note them, for a command that must tell a
    -- failure of the store from one of its own.
    storeFailed :: Failure -> IO ()
  }

-- | The network of a store, which its type names. A failure of the store
-- comes with it ('failedHealth'), so that a program learns which server
-- failed a command over several networks.
networkOfStore :: forall n. (HwNetwork n) => Store n -> AnyNetwork
networkOfStore _ = AnyNetwork (network @n)

-- | Why the store gave no transactions ('storeTransactions')
data TxsFailure
  = -- | The answer passed 'answerLimit', and hw read no more of it. A
    -- question about fewer transactions may pass: the sync asks again
    -- about each half of them ('Haskoin.Wallet.Sync.storeFetched').
    TxsTooLarge !String
  | -- | Any other failure, as the failure of a command, with its reason
    TxsFailed !Failure
  deriving (Eq, Show)

-- | The failure of a command that got no transactions, whichever way the
-- question failed. An answer too large has no reason: it tells nothing
-- of the state of the server.
txsFailed :: TxsFailure -> Failure
txsFailed (TxsTooLarge message) = failureSaying message
txsFailed (TxsFailed failure) = failure

-- | The transactions with the given ids, as 'storeTransactions' gives
-- them, an answer too large failing as any other failure does. A caller
-- other than the sync asks about a few transactions, whose honest answer
-- is far below the limit, and asks no smaller question: asking again in
-- halves would only let a store that lies make hw hold more answers.
transactionsOf :: Store n -> [TxHash] -> ExceptT Failure IO [Store.Transaction n]
transactionsOf store = withExceptT txsFailed . storeTransactions store

{- The health of a store -}

-- | Why a store cannot be asked about its network. The cases are told
-- apart because sync and recover go over every network, and few users
-- have a server for them all: a network has none until the user gives it
-- one, the public server has four of the eight, and nobody serves a
-- regtest chain to the public. A network without a server is no failure,
-- and is reported as such: the user gave it none.
-- A store that is down is one: its network was not looked at, and a
-- payment there may have been missed. A server that hw could not reach
-- at all is told apart too, because it fails the same way for every
-- network it serves ('servedNetworks').
--
-- A failure of a store that is there comes with its reason, when what
-- happened establishes one (the type t'ServerReason'): a program that
-- runs hw acts on it. It is set here, where the store is asked and the
-- kind of its failure is known, and never read out of the message.
data HealthFailure
  = -- | The network has no server: the configuration names none for it
    -- ('Haskoin.Wallet.Config.networkHost'). The message says so, with
    -- the command that sets one.
    NoServer !String
  | -- | The server was reached, and the store of the network answers
    -- with an error, does not answer in time, sends an answer hw cannot
    -- read, reports that it is not well or that it is still loading the
    -- unconfirmed transactions of its nodes, is not there at all, or is
    -- the store of another network. The message says which, and the
    -- reason is that of the case, if it has one.
    Unhealthy !(Maybe ServerReason) !String
  | -- | hw could not reach the server of the store at the address given:
    -- the connection failed or timed out, or its TLS handshake failed
    -- ('callFailure'). The text says which ('unreachedReason'). No
    -- part of the request was sent, so the store of every other network
    -- at that server would fail the same way. The reason is that the
    -- server is down, but for an address that is no web address
    -- ('askFailure'): hw then tried no server.
    Unreachable !(Maybe ServerReason) !Text !String
  deriving (Eq, Show)

-- | The message of a health failure, for a command that needs the store
healthMessage :: HealthFailure -> String
healthMessage failure = case failure of
  NoServer message -> message
  Unhealthy _ message -> message
  Unreachable _ host why -> unreachableStore host why

-- | The failure of a command that a failed health check of the store of
-- the network stops, with the message of the check as its sentence and
-- the reason of the check. It is the one place where a failure of the
-- health of a store becomes the failure of a command.
failedHealth :: AnyNetwork -> HealthFailure -> Failure
failedHealth net failure = case failure of
  NoServer message -> failureBecause Reason.NoServer message
  Unhealthy reason message -> serverFailure net reason message
  Unreachable reason host why -> serverFailure net reason (unreachableStore host why)

-- | Check the health of a store, any failure as its message: for a
-- command on one network, which stops there
checkHealth :: (HwNetwork n) => Store n -> ExceptT Failure IO ()
checkHealth store = withExceptT (failedHealth (networkOfStore store)) (storeHealth store)

-- | Check the health of a store a second time ('storeHealthAgain'), any
-- failure as its message. Only a sync asks it, and only before it takes
-- a transaction of the wallet for gone: every other command lives by the
-- one check of its run ('checkedOnce').
checkHealthAgain :: (HwNetwork n) => Store n -> ExceptT Failure IO ()
checkHealthAgain store = withExceptT (failedHealth (networkOfStore store)) (storeHealthAgain store)

-- | Whether a store can serve hw, by the report of its health check: no
-- check of the report fails. Haskoin Store 4 fails a check when it cannot
-- answer rightly: it has lost its node, its index is behind the node's
-- blocks, the node's best block is older than the store allows, or it is
-- still preparing its database.
-- Nothing of its mempool decides it: the checks of the mempool and of
-- the prices never fail. Some states of its mempool still keep hw away
-- from a healthy store for a while ('storeRefusal').
--
-- A degraded check leaves the store healthy and says that its operator
-- should look, as a price service that does not answer. hw neither counts
-- them nor shows them: a user of hw cannot act on them.
storeIsWell :: Store.Health -> Bool
storeIsWell health = health.ok

-- | The message of a store that answers its health check and is not well
-- ('storeIsWell'), with the reason of each check that fails
-- ('failingReasons'). hw said "The indexer health check has failed"
-- before, whatever the reason, and the user could not tell a store that
-- lost its node from one that is catching up, which only needs a moment.
--
-- The reasons are in the words of hw, from the data of each check. The
-- store has a text for each check too, which hw does not show for a check
-- it knows: it is written for the operator of the store, with the names of
-- its parts (ZeroMQ, the keeper of a fleet), and its words change
-- between versions of the store. hw shows that text for a check that it
-- does not know, or that fails for a reason its data does not show, so
-- that a failure is never left without a reason.
--
-- The store of a quiet chain says it is not well too: one whose last
-- block is older than the store allows. A test network can stay that
-- quiet for hours, with a store that has all of its chain. The message
-- gives the two ages then, so that the user sees that nothing else is
-- wrong. A store of a regtest chain allows any age, unless its operator
-- gives it a limit.
unhealthyStore :: Text -> Store.Health -> String
unhealthyStore host health =
  "The store at " <> cs host <> " says it is not healthy" <> known <> inItsWords
  where
    -- The first failing check of each kind: a report may hold as many
    -- checks of a kind as the store likes, each with words of its own
    failing = nubOrdOn (Store.checkType . (.detail)) [check | check <- health.checks, not check.ok]
    reasons = failingReasons <$> failing
    known = case concat [found | Right found <- reasons] of
      [] -> ""
      found -> ": " <> intercalate ", and " found
    inItsWords = case [said | Left said <- reasons] of
      [] -> ""
      said -> ". In its words: " <> storeWords (Text.unwords said)

-- | Why a check of a store fails, in the words of hw, from the data of
-- the check: 'Right', with a reason for each thing that fails it. 'Left',
-- with the text of the store, for a check of a kind that hw does not know
-- and for one whose data shows nothing that fails: a later version of the
-- store may fail a check for a reason that this hw cannot read.
failingReasons :: Store.Check -> Either Text [String]
failingReasons check = case reasons of
  [] -> Left check.text
  found -> Right found
  where
    reasons = case check.detail of
      Store.PreparationDetail preparation -> [preparationReason preparation.phase]
      Store.NodeDetail node -> nodeReasons node
      Store.BlocksDetail blocks -> blocksReasons blocks
      Store.FleetDetail fleet -> fleetReasons fleet
      _ -> []

-- | What a store that is not ready yet is doing, which fails its health
-- until it is done: a start takes a moment, and a store that builds its
-- database for the first time takes hours
preparationReason :: Store.PreparePhase -> String
preparationReason phase = case phase of
  Store.PrepareStarting -> "it is starting"
  Store.PrepareAsking -> "it is starting"
  Store.PrepareWaitingForNode -> "it is starting, and its node does not answer yet"
  Store.PrepareWaitingForDownload -> "its node is still downloading the chain"
  Store.PrepareWaitingForIndex -> "its node is still building an index that the store needs"
  Store.PrepareBootstrap -> "it is building its database"

-- | What fails the check of the node of a store. A store reads the chain
-- and the unconfirmed transactions from one node, so it is only as good
-- as that node. The reason of a store that stopped following its node is
-- the store's own: it has no fixed list of them.
nodeReasons :: Store.NodeHealth -> [String]
nodeReasons node =
  ["its node does not answer" | not node.rpc]
    -- The first check of every start, which needs the node: a node that
    -- does not answer is the reason then
    <> ["it is checking its chain against its node, as after each start" | node.rpc, Nothing <- [node.stop], Just _ <- [node.checking]]
    <> ["it gets no news of new blocks and transactions from its node" | not node.zmq]
    <> ["its node is still downloading the chain" | not node.synced]
    <> ["it stopped following its node (" <> storeWords why <> ")" | Just why <- [node.stop]]

-- | What fails the check of the blocks of a store: its index is further
-- behind the best block of its node than it allows, or that block is
-- older than it allows. A store may allow any age, as one on a regtest
-- chain does by default (@max-age@ of @-1@, read as 'Nothing'): its last
-- block is then never too old.
blocksReasons :: Store.BlocksHealth -> [String]
blocksReasons blocks =
  [behind | maybe True (> toInteger blocks.maxLag) lag]
    <> [ "its last block is " <> spanText (toInteger blocks.age) <> " old, and it allows " <> spanText (toInteger limit)
       | Just limit <- [blocks.maxAge],
         toInteger blocks.age > toInteger limit
       ]
  where
    lag = Store.blocksLag blocks
    behind = case lag of
      Nothing -> "it does not know the best block of its node yet"
      Just 1 -> "its index is 1 block behind the chain it knows"
      Just far -> "its index is " <> show far <> " blocks behind the chain it knows"

-- | What fails the check of the fleet of a store. The stores of one
-- operator that share their unconfirmed transactions answer from one
-- block, and one whose node disagrees with the others answers nothing.
fleetReasons :: Store.FleetHealth -> [String]
fleetReasons fleet =
  ["its node follows another chain than the stores it works with" | fleet.conflict]
    <> ["its node is behind the stores it works with" | fleet.behind]

-- | A number of seconds in round words, by the largest unit that gives a
-- whole count of at least two: "45 seconds", "30 minutes", "4 hours",
-- "3 days"
spanText :: Integer -> String
spanText seconds
  | seconds < 120 = count seconds "second"
  | seconds < 2 * 3600 = count (seconds `div` 60) "minute"
  | seconds < 2 * 86400 = count (seconds `div` 3600) "hour"
  | otherwise = count (seconds `div` 86400) "day"
  where
    count 1 unit = "1 " <> unit
    count n unit = show n <> " " <> unit <> "s"

-- | Why a store that answers its health check cannot serve hw, if it
-- cannot: it is not well ('unhealthyStore'), it does not have every
-- unconfirmed transaction of its node ('mempoolLoading'), or it does not
-- say so in a way hw can read ('mempoolUnread'). A store that is not well
-- gets that message alone, since it says what to wait for.
--
-- A store that is not well, or that still loads, is not ready: it says
-- so itself, and the same command works once it is. A report hw cannot
-- read has no reason: waiting does not help, and nothing says what does.
storeRefusal :: Text -> Store.Health -> Maybe HealthFailure
storeRefusal host health
  | not (storeIsWell health) = Just (Unhealthy (Just ServerNotReady) (unhealthyStore host health))
  | mempoolUnread health = Just (Unhealthy Nothing (unreadMempool host health))
  | mempoolLoading health = Just (Unhealthy (Just ServerNotReady) ("The store at " <> cs host <> " is still loading its unconfirmed transactions. Try again in a few minutes"))
  | otherwise = Nothing

-- | Whether a store says that its mempool may lack transactions of its
-- node: it has not taken in the mempool of its node once since it started
-- (the check @mempool@ is not @primed@), a reorganisation of the chain took
-- transactions out of it and it has not taken them back (@restoring@), it
-- may have missed some and is about to read the mempool of its node again
-- (@dirty@), or the shared mempool of its fleet fills again from a node
-- after it lost what it had (the check @fleet@ is @rebuilding@).
--
-- The store returns part of the unconfirmed transactions of its node until
-- then. A sync would take a transaction of the wallet that the store does
-- not return for one that left the network, and mark it dead
-- ('Haskoin.Wallet.Sync.deadTransactions'), and the store may list the
-- coins it spends as unspent. So every command that asks the store about
-- its chain refuses it until then, as it refuses a store that is not
-- well: the alternative is a balance that is wrong until the next sync.
-- A store may say @restoring@ and @rebuilding@ up to a second late, which
-- is why a sync asks a second time before it marks a transaction dead
-- ('healthNewsAge').
--
-- A store that is only not @synced@ is taken. It has taken in every
-- transaction that it read of its node but one or more that it refused or
-- still takes in, and a single refused transaction keeps it so until the
-- next block: hw would refuse it for minutes with nothing missing that hw
-- could see.
--
-- A report without these checks is taken.
mempoolLoading :: Store.Health -> Bool
mempoolLoading health = any loading health.checks
  where
    loading check = case check.detail of
      Store.MempoolDetail mempool -> not mempool.primed || mempool.restoring || mempool.dirty
      Store.FleetDetail fleet -> fleet.rebuilding
      _ -> False

-- | Whether the store has a check of its mempool or of its fleet that hw
-- cannot read: haskoin-client keeps the data of such a check as it came. It
-- is the answer of another version of Haskoin Store than the one hw is
-- built for, with a field more or less. hw cannot tell then whether the
-- store has every unconfirmed transaction of its node, and a guess either
-- way is wrong for some store: hw refuses it, as the safe side
-- ('mempoolLoading' says what a store that lacks some would cost).
mempoolUnread :: Store.Health -> Bool
mempoolUnread health = or [kind `elem` ["mempool", "fleet"] | check <- health.checks, Store.OtherDetail kind _ <- [check.detail]]

-- | The message of a store whose report of its mempool hw cannot read
-- ('mempoolUnread'), with the version of the store when it says it
unreadMempool :: Text -> Store.Health -> String
unreadMempool host health =
  "hw cannot read what the store at " <> cs host <> version <> " says of its unconfirmed transactions. This hw and that store do not go together: one of them needs an upgrade"
  where
    version = case [service.version | check <- health.checks, Store.ServiceDetail service <- [check.detail]] of
      said : _ -> " (Haskoin Store " <> storeWords said <> ")"
      [] -> ""

-- | The network that a store serves, as the check @service@ of its health
-- names it, if it has one
healthNetwork :: Store.Health -> Maybe Text
healthNetwork health = case [service.net | check <- health.checks, Store.ServiceDetail service <- [check.detail]] of
  served : _ -> Just served
  [] -> Nothing

-- | The message of a store whose health check names no network: it has no
-- check @service@, which every Haskoin Store 4 has
noNetworkStore :: Text -> String
noNetworkStore host =
  "The store at " <> cs host <> " does not say which network it serves: its health check has no check service. hw needs Haskoin Store 4 or later"

{- Publishing -}

-- | Why hw has no answer of the store that it took a transaction it was
-- handed. The three cases are told apart because two readers ask two
-- questions of a failure.
--
-- A sending asks whether the network can have the transaction
-- ('handOver'). It cannot after 'NotPublished' and 'PublishFailed': the
-- transaction stays as it was, signed and not sent. It can after
-- 'MaybePublished': the request went, so the wallet records the
-- transaction as sent, as for one the store took. Recorded as not sent,
-- its coins were free at the next deletetx, and a second payment could
-- pay the recipient twice.
--
-- 'Haskoin.Wallet.Sync.sync' sends again the transactions the user sent
-- that the store has lost, at the end of its work on a network, and asks
-- whether the store failed. A store that says it did not publish one
-- ('NotPublished') has answered: it is well, and what the sync read from
-- it stands. The transaction stays pending, and the user is told why the
-- network does not have it. In the two other cases the store gave no
-- such answer: it has failed, as on any other question, and the sync of
-- its network fails with it.
--
-- Taking each refusal for a failure of the store would make a sync fail
-- for good on one transaction that no node takes any more: one whose coin
-- a reorganisation removed, or whose fee the network no longer relays.
data PublishFailure
  = -- | The store answered that it did not publish the transaction: its
    -- node refused it, or the store refused the request. The message
    -- names the store and says why ('notPublished').
    NotPublished !String
  | -- | The transaction did not get to the node of the store: hw sent no
    -- request, or a server answered that it did not pass the request on.
    -- The failure says which, with its reason as for any other question
    -- to the store ('failedCall').
    PublishFailed !Failure
  | -- | The request went, and no answer says what came of it: the store
    -- may have taken the transaction. The failure says what hw got
    -- instead of an answer.
    MaybePublished !Failure
  deriving (Eq, Show)

-- | The failure of a command that handed a transaction to a store which
-- did not say it took it. The refusal of a store has no reason: the
-- store is well, and the transaction is what it refuses.
publishFailed :: PublishFailure -> Failure
publishFailed failure = case failure of
  NotPublished message -> failureSaying message
  PublishFailed failed -> failed
  MaybePublished failed -> failed

-- | The failure of the request that hands a transaction to the store at
-- the host, the store of the network given, from what the client said of
-- it ("Warpy.Error"), by whether the node of the store can have the
-- transaction.
--
-- It cannot when hw sent nothing: a host not reached, an address that is
-- none, a request hw could not write. Nor when a server answered that it
-- did not pass the request on: a redirect, which hw does not follow, a
-- status 4xx that is no error of the store, as a proxy answers, and the
-- two errors that a store answers before it reads the transaction (too
-- busy, a method it does not take).
--
-- An error of a store with a status 4xx is its refusal: the reason of
-- its node, or its own ('notPublished').
--
-- In every other case the request went, and the node may have the
-- transaction. No answer came, or one hw cannot read, or one too large:
-- a haskoin-store answers after its node took the transaction, so the
-- answer alone was lost. A status 5xx is what a proxy answers when the
-- store behind it was too slow. A haskoin-store itself answers a server
-- error when its node gave no answer in 30 seconds, as a busy node that
-- takes the transaction later, and when the request failed after its
-- node was asked. It answers that it is behind its fleet when the block
-- it answers from kept moving while it answered, which can be after its
-- node took the transaction too.
publishFailure :: AnyNetwork -> Text -> Either Text StoreFailure -> PublishFailure
publishFailure net host failure = case failure of
  Right (Warpy.Refused _ (ApiExcept Store.ServerError)) -> MaybePublished (failureSaying (nodeUnheard host))
  Right (Warpy.Refused _ WalletFailed) -> MaybePublished (failureSaying (nodeUnheard host))
  Right (Warpy.Refused _ (ApiExcept err))
    | err `elem` [Store.ServerTimeout, Store.BehindFleet] -> MaybePublished (failureSaying (storeError host err))
    | otherwise -> NotPublished (notPublished host err)
  Right (Warpy.Unanswered _) -> MaybePublished failed
  Right (Warpy.Undecodable _ _) -> MaybePublished failed
  Right (Warpy.AnswerTooLarge _) -> MaybePublished failed
  Right (Warpy.Unexpected status _)
    | statusCode status < 400 || statusCode status >= 500 -> MaybePublished (reworded (const (unreadableStatus host (statusCode status))) failed)
  _ -> PublishFailed failed
  where
    -- The failure of the request as that of any question to the store,
    -- which gives it its reason
    failed = failedCall net host (askFailure host failure)

-- | What the store answered when it did not publish a transaction, as a
-- message for the user. The store answers 400 with the reason of its
-- node when the node refuses the transaction, or with its own when it
-- cannot read it.
notPublished :: Text -> Store.Except -> String
notPublished host err = case err of
  Store.UserError why -> "The store at " <> cs host <> " refused the transaction: " <> storeWords (cs why)
  other -> storeError host other

-- | The message of a store that answered a server error to a transaction
-- it was handed. A haskoin-store answers it when its node gave no answer
-- about the transaction, or one it could not read, and when the request
-- failed inside the store. The node may have the transaction
-- ('publishFailure'), so the message does not say that it has not.
nodeUnheard :: Text -> String
nodeUnheard host = "The store at " <> cs host <> " failed while it handed the transaction to its node"

-- | The message of an address that has no store: the server there
-- answered the health check with 404, Not Found. It is what an address
-- with a wrong path gets, and what the public server answers for a
-- network it does not have. The message names the key to correct, and
-- how to go without a server for the network.
noStoreThere :: (NetworkRecord net) => Text -> net -> String
noStoreThere host net =
  "There is no haskoin-store at "
    <> cs host
    <> ": the server answered its health check with 404 Not Found. Check the key "
    <> cs (hostKey net)
    <> " of the configuration file. To leave "
    <> net.name
    <> " without a server:\n  hw setconfig --host "
    <> net.name
    <> "="
    <> cs offlineHostWord

-- | The message of a store that serves another network than the one hw
-- asks it about, which its health check names. The addresses of two test
-- networks of a coin are the same, so such a store would answer about
-- them, with the payments of another chain. hw asks it nothing more.
otherNetworkStore :: (NetworkRecord net) => Text -> net -> Text -> String
otherNetworkStore host net served =
  "The store at "
    <> cs host
    <> " serves "
    <> storeWords served
    <> ", not "
    <> net.name
    <> ". Check the key "
    <> cs (hostKey net)
    <> " of the configuration file"

{- The web client -}

-- | Why a call to the store failed, told apart by whether it reached the
-- host, and by whether its answer passed 'answerLimit'. The health check
-- needs to know the first: a host that could not be reached would fail
-- the same way for every network, so the checks of the other networks are
-- not made ('servedNetworks'). The question about transactions needs to
-- know the second, for the sync ('TxsFailure').
--
-- A failure comes with its reason, when what the client said establishes
-- one (the type t'ServerReason'): 'callFailure' says which case has
-- which.
data CallFailure
  = -- | hw could not reach the host, and sent no part of the request: why
    -- ('unreachedReason')
    HostUnreached !(Maybe ServerReason) !String
  | -- | The host was reached, or the request could not be written, and the
    -- call failed: an error the store answered, no answer, or an answer hw
    -- could not read
    CallFailed !(Maybe ServerReason) !String
  | -- | The answer passed 'answerLimit', and hw read no more of it
    TooLargeAnswer !String
  deriving (Eq, Show)

-- | The message of a failed call to the store at the host, whichever way
-- it failed
callFailureMessage :: Text -> CallFailure -> String
callFailureMessage host failure = case failure of
  HostUnreached _ why -> unreachableStore host why
  CallFailed _ message -> message
  TooLargeAnswer message -> message

-- | The reason of a failed call to a store, if it has one. An answer too
-- large has none: it tells nothing of the state of the server.
callReason :: CallFailure -> Maybe ServerReason
callReason failure = case failure of
  HostUnreached reason _ -> reason
  CallFailed reason _ -> reason
  TooLargeAnswer _ -> Nothing

-- | The failure of a command that a failed call to the store of the
-- network at the host stops, with its message and its reason. It is the
-- one place where a failed call becomes the failure of a command.
failedCall :: AnyNetwork -> Text -> CallFailure -> Failure
failedCall net host failure = serverFailure net (callReason failure) (callFailureMessage host failure)

-- | A failure of the client of Haskoin Store ("Haskoin.Store.Api.Client")
-- in the words of hw, told apart by whether the host was reached.
--
-- The client says whether a request went: nothing is sent when no
-- connection is made, the TLS handshake included ('Unreachable'). Up to
-- there only the scheme, the name and the port of the host count, so the
-- call for every other network at the host would fail the same way.
-- Every other failure comes after the request was sent, and may be of one
-- network alone: a proxy in front of several stores sends the path of
-- each network to a store of its own, and one of them can be slow or
-- down.
--
-- An answer that is not the JSON of what was asked fails the call
-- (@Undecodable@ of warpy), and so does an error that is not one of haskoin-store
-- (@Unexpected@). The readers of haskoin-client refuse a value they cannot
-- read when they read the answer. So an answer that was read holds
-- nothing that can still fail when a command uses it.
--
-- The reason of a failure is set here, from the case alone. The server
-- is down ('ServerDown') when hw could not reach it, when it gave no
-- answer, and when what answered is no store: an answer that does not
-- follow HTTP, the error page of a server that fails or limits the
-- requests ('errorPageReason'), or an answer that is not the JSON asked
-- for. The store is not ready ('ServerNotReady') when it answers that it
-- is busy ('apiErrorReason'). Every other case has no reason, since it
-- does not say what a program could do: another error of the store, a
-- redirect, a request hw could not write, an answer too large.
callFailure :: Text -> StoreFailure -> CallFailure
callFailure host failure = case failure of
  Warpy.Unreachable why -> HostUnreached (Just ServerDown) (unreachedReason why)
  Warpy.Unanswered why -> CallFailed (Just ServerDown) (unansweredStore host why)
  Warpy.Refused _ err -> CallFailed (apiErrorReason err) (apiError host err)
  Warpy.Unexpected status _ -> CallFailed (errorPageReason (statusCode status)) (unreadableError host (statusCode status))
  Warpy.Undecodable _ why -> CallFailed (Just ServerDown) (unreadableAnswer host why)
  Warpy.AnswerTooLarge limit -> TooLargeAnswer ("The store at " <> cs host <> " sent an answer of more than " <> show (limit `div` (1024 * 1024)) <> " MiB, which hw does not read")
  Warpy.Redirected status location -> CallFailed Nothing (redirectedStore host (statusCode status) location)
  Warpy.Unwritable _ why -> CallFailed Nothing ("hw cannot ask the store at " <> cs host <> " this question: " <> cs why)

-- | The message of a store that answered a question with a redirect, with
-- its HTTP status and the address it names. hw follows none: it asks the
-- address that the configuration names, and no other, so that a server
-- cannot send the addresses of a wallet to a server the user did not
-- choose.
redirectedStore :: Text -> Int -> Text -> String
redirectedStore host status location =
  "The store at " <> cs host <> " sent hw to " <> storeWords location <> " (HTTP " <> show status <> "). hw follows no redirect: if the store is there, give that address in the configuration"

-- | The address of a store, from the address a redirect of its health
-- check names, which is that of the page of the check: a server that
-- moved to https:\/\/ sends @http:\/\/host\/btc\/health@ to
-- @https:\/\/host\/btc\/health@. The message tells the user to give the
-- address in the configuration, so it must be the address of the store.
-- The health check is the first question of every command, so it is the
-- one a redirect answers.
storeOfHealthPage :: Text -> Text
storeOfHealthPage location = fromMaybe location (Text.stripSuffix "health" location)

-- | Why a question to the store at the host failed: its address is no
-- web address, and nothing was sent, as for a host hw could not reach;
-- or the client failed ('callFailure'). An address that is no web
-- address has no reason: hw tried no server, so it does not know that
-- one is down, and the configuration is what to correct.
askFailure :: Text -> Either Text StoreFailure -> CallFailure
askFailure host failure = case failure of
  Left why -> HostUnreached Nothing ("the address " <> cs host <> " is not valid: " <> cs why)
  Right failed -> callFailure host failed

-- | The message of an error that the store answered
apiError :: Text -> ApiError -> String
apiError host err = case err of
  ApiExcept answered -> storeError host answered
  ServerBusy _ -> "The store at " <> cs host <> " is busy: wait, then try again"
  WalletFailed -> "The store at " <> cs host <> " failed to read the addresses asked about: try again later"
  MethodNotAllowed _ -> "The store at " <> cs host <> " does not take this request. hw needs Haskoin Store 4 or later"

-- | The reason of an HTTP error that is not one of haskoin-store, by its
-- status: the page of a proxy, or of another server at the address. The
-- server is down ('ServerDown') for a status that says the server
-- failed, 500 and above, as the 502 of a proxy in front of a store that
-- is gone, and for 429, the limit on the requests: the user can only
-- wait. Any other status has no reason. It says that the server refuses
-- the request, as 401 and 403 do, or that nothing is at that path, as
-- 404 does ('noStoreThere'): waiting clears neither, and the address of
-- the configuration is what to look at.
errorPageReason :: Int -> Maybe ServerReason
errorPageReason status
  | status == 429 || status >= 500 = Just ServerDown
  | otherwise = Nothing

-- | The reason of an error that the store answered, if it has one: a
-- store that answers that it is busy is not ready, and the same question
-- works later. The other errors are about the question, or do not say
-- whether waiting helps.
apiErrorReason :: ApiError -> Maybe ServerReason
apiErrorReason err = case err of
  ServerBusy _ -> Just ServerNotReady
  ApiExcept _ -> Nothing
  WalletFailed -> Nothing
  MethodNotAllowed _ -> Nothing

-- | Why hw could not reach a store, from what the client said: the
-- connection timed out (the client says it took longer than the bound on
-- the call), its TLS handshake failed, or it failed. A TLS handshake that
-- fails is most often an address that starts with https:\/\/ for a server
-- that takes plain HTTP, so the reason says it. It keeps what the TLS
-- library said ('tlsWords'): a certificate hw refuses fails the handshake
-- too.
unreachedReason :: Text -> String
unreachedReason why
  | "took longer than the bound" `Text.isInfixOf` why = "the connection timed out"
  | "HandshakeFailed" `Text.isInfixOf` why =
      "its TLS handshake failed (" <> tlsWords why <> "). A server that takes plain HTTP fails this way when its address starts with https://"
  | otherwise = "the connection failed"

-- | What the TLS library said of a handshake that failed, from the text
-- the client gives of it: the Haskell value of the failure, as
-- @HandshakeFailed (Error_Protocol \"record exceeding maximum size\"
-- RecordOverflow)@. The words in quotes are the reason, and the names
-- around them mean nothing to a user. A failure with no words in quotes
-- is shown whole.
tlsWords :: Text -> String
tlsWords why = case reads (cs (snd (Text.breakOn "\"" why))) of
  (said, _) : _ -> said
  [] -> cs why

-- | The message of a store that was reached and gave no answer hw could
-- read, from what the client said ('unansweredReason'). An answer that
-- does not follow HTTP, as one whose first line is no HTTP status, is an
-- answer hw could not read: the server is there, and something else than
-- a store may answer at its address.
unansweredStore :: Text -> Text -> String
unansweredStore host why
  | failure `elem` ["InvalidStatusLine", "InvalidHeader", "OverlongHeaders", "InvalidChunkHeaders"] =
      "The store at " <> cs host <> " gave an answer hw could not read: it does not follow HTTP (" <> cs failure <> ")"
  | otherwise = unreachableStore host (unansweredReason why)
  where
    failure = failureName why

-- | The name of a failure of the HTTP library, the first word of what
-- the client said of it. The values the failure holds come after the
-- name, and some are bytes of the server ('unansweredReason').
failureName :: Text -> Text
failureName = Text.takeWhile (/= ' ')

-- | Why a store that was reached gave no answer, from what the client
-- said. It says it with the name of the failure of its HTTP library, as
-- @NoResponseDataReceived@, or @InternalException Network.Socket.recvBuf:
-- resource vanished (Connection reset by peer)@, which hw puts in words.
-- A connection that is made and then dropped ends that way: with no
-- answer at all, or broken by the system in the middle. A port that
-- something forwards to a server that is gone does that, where a server
-- that is gone alone refuses the connection.
--
-- A failure that hw does not put in words is given by its name alone,
-- the first word of what the client said: the client writes the values
-- the failure holds after the name, and those can be bytes of the server,
-- as the 4 kB of a first line that is no HTTP status.
unansweredReason :: Text -> String
unansweredReason why
  | closedUnanswered why = "it closed the connection without an answer"
  | why == "ResponseTimeout" = "it did not answer in time"
  | lostBySystem why = "the connection was lost (" <> cs (systemWords why) <> ")"
  | otherwise = cs (failureName why)

-- | Whether the client says that the server closed the connection before
-- any answer
closedUnanswered :: Text -> Bool
closedUnanswered why = why `elem` ["NoResponseDataReceived", "ConnectionClosed", "IncompleteHeaders"]

-- | Whether the client says that the system broke the connection, as a
-- connection reset by the server
lostBySystem :: Text -> Bool
lostBySystem = Text.isPrefixOf "InternalException"

-- | What the system said of a failure, the words in the last brackets of
-- a message of the network library, as "Connection refused" in
-- @Network.Socket.connect: \<socket: 12\>: does not exist (Connection
-- refused)@: the whole message when it has none
systemWords :: Text -> Text
systemWords message = case Text.breakOnEnd "(" message of
  ("", _) -> message
  (_, rest) -> Text.takeWhile (/= ')') rest

-- | The longest hw waits for the store to begin an answer, once a request
-- is sent: 30 seconds, as hw always waited, with the default of its HTTP
-- library. The client of Haskoin Store sets no bound of its own.
answerWait :: Int
answerWait = 30 * 1000000

-- | The most bytes hw reads of one answer of the store: 64 MiB. The
-- transactions of a block are one answer. In JSON, those of a full block
-- of 1.6 MB took 6.7 MB, so the limit leaves room for about ten of them.
-- The answers about a wallet's addresses and transactions, a hundred at a
-- time ('requestBatch'), are most often far smaller, but not always: a
-- hundred honest transactions of some 4000 outputs each pass the limit.
-- The sync asks again in halves such a batch of transactions, and stores
-- each half before it asks the next ('TxsTooLarge'). The answers about a
-- wallet have no lower limit of their own for that reason. A store that sends more is refused before the answer is
-- decoded: a body without end, read in full, filled 1.28 GB in half a
-- second. The client of Haskoin Store reads 512 MiB unless it is told.
--
-- The limit bounds one answer, not the memory of a command: a decoded
-- answer takes some twenty times its JSON. So a command that reads many
-- answers keeps what it needs of each one before it asks the next: the
-- sync stores the transactions of each answer
-- ('Haskoin.Wallet.Sync.storeFetched'), and the fee rates keep the rates
-- of each block ('Haskoin.Wallet.Tx.FeeRates.recentFeeRates').
-- The other questions about a wallet are not asked again in halves: their
-- honest answers are far below the limit, and each smaller question would
-- let a store that lies make hw hold one more answer.
answerLimit :: Int
answerLimit = 64 * 1024 * 1024

{- Connections -}

-- | The clients of one run of hw to the stores, one for each address,
-- made when the first request goes there. Every request of the run goes
-- through them.
--
-- A connection that answered a request stays open and carries the next
-- one. So a sync of a hundred requests shakes hands with a store once,
-- not a hundred times. The requests hw sends in parallel each take a
-- connection, and those stay open the same way.
--
-- Nothing is made before the first request, and no certificate is read.
-- So a command that ends up asking the store nothing pays nothing.
-- preparetx with a fee rate given as a number is one. Each address has a
-- client of its own, which reads the certificates of the system once, for
-- an address in https:\/\/.
--
-- A transaction goes on a connection of its own ('sendingClient'), never
-- on one kept from a question.
newtype Connections = Connections (MVar (Map (Carried, String, Text) (On MadeClient)))

-- | The client of a store of a network, as the first request there made
-- it, or why its address is none. The type t'Connections' keeps the clients
-- of every network in one map, each with its network (the type t'On').
newtype MadeClient n = MadeClient (Either Text (StoreClient n))

-- | What a client of a store carries: its questions, over connections
-- that stay open, or the transactions hw hands to it, each over a
-- connection of its own
data Carried = Questions | Sendings
  deriving (Eq, Ord)

-- | The connections of a run of hw, none of them open yet
newConnections :: IO Connections
newConnections = Connections <$> newMVar Map.empty

-- | The client of the store of a network at the address given, as the
-- user typed it, made by the first request there, or why the address is
-- none. Requests in parallel wait for the first one to make it, so that
-- the run never has two.
--
-- hw adds nothing to the address of a store. A haskoin-store serves its
-- network at the root of its address, and a store behind a proxy has the
-- path the proxy gives it, which its user writes in the address. Users
-- type the address with a slash at the end or without one, and both give
-- one slash before the path of a request.
storeClient :: (HwNetwork n) => Connections -> Network n -> Text -> IO (Either Text (StoreClient n))
storeClient = clientCarrying Questions

-- | The client that hands a transaction to the store of a network at the
-- address given: each of its requests opens a connection and closes it.
--
-- A store closes a connection on which nothing came for a while, thirty
-- seconds for a haskoin-store and for the indexer of hw, and hw keeps one
-- about as long. A user who types a mnemonic takes that long. The request
-- written on such a connection gets no answer, and nothing tells it from
-- a request that the store read before its answer was lost.
--
-- A question changes nothing in the store, and each one goes as a @GET@.
-- So the client library (warpy) sends it again on a new connection when a
-- kept one fails it before any answer, and hw sees the answer alone. The
-- library knows a kept connection from a new one, which hw does not.
--
-- A transaction must not go twice, and the library never sends a @POST@
-- again. Written on a closed connection, it would be a transaction that
-- never left the computer, which hw would take for one the network may
-- have ('publishFailure'). On a connection of its own, a sending that
-- gets no answer is one the store was there to read.
sendingClient :: (HwNetwork n) => Connections -> Network n -> Text -> IO (Either Text (StoreClient n))
sendingClient = clientCarrying Sendings

-- | The client of the store of a network at an address for its questions
-- or for its sendings, made by the first request of that kind
clientCarrying :: forall n. (HwNetwork n) => Carried -> Connections -> Network n -> Text -> IO (Either Text (StoreClient n))
clientCarrying carried (Connections cell) net host =
  modifyMVar cell $ \clients -> case kept =<< Map.lookup key clients of
    Just made -> return (clients, made)
    Nothing -> do
      made <- newStoreClient config
      return (Map.insert key (On net (MadeClient made)) clients, made)
  where
    key = (carried, net.name, host)
    -- The client kept under the name of the network is of the network
    kept :: On MadeClient -> Maybe (Either Text (StoreClient n))
    kept (On other (MadeClient made)) = (\Refl -> made) <$> sameNetwork other net
    config :: StoreConfig n
    config =
      StoreConfig
        { url = host,
          socket = Nothing,
          settings =
            defaultTransportSettings
              { timeout = Just answerWait,
                maxAnswer = Just answerLimit,
                connectionPerCall = carried == Sendings
              },
          limits = unknownLimits,
          -- No recovery: it would follow a redirect of the store to
          -- another server, which the user did not choose
          -- ('redirectedStore')
          recovery = Nothing
        }

-- | The whole report of the health check of the store at an address, or
-- why there is none: the reason alone when the address cannot be reached,
-- as "the connection failed", else the message of the failure. It is for
-- indexerstatus, which shows what the indexer of hw says of itself: the
-- text of each check, and the data of the checks that only the indexer
-- has. A command that asks the chain takes 'storeHealth', which says
-- whether the store can be asked.
healthIn :: (HwNetwork n) => Network n -> Text -> IO (Either String Store.Health)
healthIn net host = do
  connections <- newConnections
  answer <-
    storeClient connections net host >>= \case
      Left why -> return (Left (Left why))
      Right client -> first Right <$> storeCall client getHealth GetHealth
  return $ case answer of
    Right health -> Right health
    Left failure -> case askFailure host failure of
      HostUnreached _ why -> Left why
      failed -> Left (callFailureMessage host failed)

-- | The message of an answer of the store that hw could not read, and
-- why. The reader says why in its own words, with the value it could not
-- read, which the store wrote.
unreadableAnswer :: Text -> Text -> String
unreadableAnswer host reason = "The store at " <> cs host <> " gave an answer hw could not read: " <> storeWords reason

-- | The message of an error the store answered, by its name. The words
-- of the store follow the name ('storeWords'). The list of ids of
-- @TxIndexConflict@ is given by its count: it has no bound, and hw never
-- asks by the short number of a transaction that the error is about.
-- Every other error is its name alone.
storeError :: Text -> Store.Except -> String
storeError host err = "The store at " <> cs host <> " answered with an error: " <> named
  where
    named = case err of
      Store.UserError said -> "UserError " <> storeWords (cs said)
      Store.StringError said -> "StringError " <> storeWords (cs said)
      Store.KeyExposure said -> "KeyExposure " <> storeWords (cs said)
      Store.TxIndexConflict txids -> "TxIndexConflict (" <> show (length txids) <> " transactions)"
      Store.ThingNotFound -> show err
      Store.ServerError -> show err
      Store.BadRequest -> show err
      Store.ServerTimeout -> show err
      Store.RequestTooLarge -> show err
      Store.BehindFleet -> show err

-- | Words of the store in a message of hw: between quotes, with every
-- character that is an order to the terminal written out, a line break
-- too ('quotedText'), and cut once they take 'storeWordsLimit' columns as
-- written ('quotedStart'), or that many characters. The store chooses
-- them, and so does a node of the network for the reason it refuses a
-- transaction, which the store passes on. A line break of theirs would
-- start a line that reads as one of hw, such as \"Sent, txid ...\" after
-- a refusal, and a long text would push the line of the error off the
-- screen. A character written as an escape takes up to ten columns, so
-- the cut counts columns: 300 characters of escapes would take 3000. The
-- count of characters bounds a text of characters that take no column,
-- such as combining accents. A message keeps the line breaks hw writes
-- itself.
storeWords :: Text -> String
storeWords said = cs (quotedText shown) <> leftOut
  where
    shown = quotedStart storeWordsLimit (Text.take storeWordsLimit said)
    leftOut = case Text.length said - Text.length shown of
      more | more > 0 -> " (" <> show more <> " more characters not shown)"
      _ -> ""

-- | How many columns, and characters, of the words of the store a message
-- shows ('storeWords'). The longest reasons a node gives for refusing a
-- transaction have about 190 characters, with the words of haskoin-store
-- before them.
storeWordsLimit :: Int
storeWordsLimit = 300

-- | The message of an answer that is not a success of the store, and
-- whose body is no error of haskoin-store, with its HTTP status. The error
-- page of a proxy in front of a store that is down is such an answer, with
-- 502. So is the refusal of a server that limits the requests, with 429.
--
-- A status alone reads as if hw had failed to understand something. For
-- the statuses a proxy gives when the user can only wait, the message says
-- so: 502, 503 and 504 for a server that is down, overloaded or too slow,
-- and 429 for a limit on the requests. The body is a page written for a
-- browser, which would only fill the screen, so hw does not show it.
unreadableError :: Text -> Int -> String
unreadableError host status = unreadableStatus host status <> wayOn
  where
    wayOn
      | status `elem` [502, 503, 504] = ". The server behind this address is down or too busy: try again later."
      | status == 429 = ". The server limits the number of requests: wait, then try again."
      | otherwise = ""

-- | The message of an error hw could not read, with its HTTP status
-- alone ('unreadableError'). A transaction handed to the store gets it
-- without the advice to try again: the store may have taken the
-- transaction ('publishFailure'), and the user must not pay again.
unreadableStatus :: Text -> Int -> String
unreadableStatus host status = "The store at " <> cs host <> " answered with an error hw could not read: HTTP " <> show status

-- | The message of a store hw could not reach, at the address given, with
-- why ('unreachedReason'). The address of the indexer of hw is one where
-- nothing answers while the indexer does not run: the message then says
-- which command tells why ('Haskoin.Wallet.Indexer.Address.indexerOfAddress').
unreachableStore :: Text -> String -> String
unreachableStore host reason =
  "The store at " <> cs host <> " could not be reached: " <> reason <> maybe "" indexerHint (indexerOfAddress host)
  where
    indexerHint net =
      ". It is the indexer that hw runs for " <> net.name <> ", which may not run. To see why:\n  hw indexerstatus --network " <> net.name

-- | How many addresses, transactions or heights one request to the store
-- asks about. A question about more of them goes in several requests. A
-- store refuses a request that names too many (Haskoin Store 4 takes five
-- thousand unless it is set otherwise), and a hundred keeps each one
-- short. The sync asks again in halves a batch of transactions whose
-- answer passes 'answerLimit' ('TxsTooLarge').
requestBatch :: Natural
requestBatch = 100

-- | The store of each network, for a command that works on several, or
-- on one that it learns as it runs: 'storeOn' gives the store of a
-- network, whose answers are of that network. A function from a network
-- to its store cannot be an argument as it is, since the type of the
-- store depends on the network: this type carries it.
newtype Stores = Stores {storeOn :: forall n. (HwNetwork n) => Network n -> Store n}

-- | The store of hw on each network, for one run: the web API of the
-- haskoin-store the configuration names for the network, or a store that
-- answers nothing for a network without a server ('noStore'). The stores
-- of all the networks share the connections of the run, which none of
-- them has opened yet ('newConnections'). A command builds its stores
-- once, here, and asks every network through them.
--
-- Each store checks its health before its first answer, and once in the
-- run ('checkedOnce'). So no command reads anything from a store that
-- fails the check, whatever it asks and wherever it asks it.
webStores :: Config -> IO Stores
webStores cfg = do
  stores <- uncheckedWebStores cfg
  answers <- newHealthAnswers
  return $ Stores (\net -> checkedOnce answers net (storeOn stores net))

-- | The stores of 'webStores' as they answer each question, without the
-- health check before the first answer. No command takes them: they are
-- for a test of one question and of its answer, whose server answers
-- nothing else.
uncheckedWebStores :: Config -> IO Stores
uncheckedWebStores cfg = do
  connections <- newConnections
  return $ Stores (\net -> maybe (noStore net) (webStore connections net) (networkHost cfg net))

-- | What a run of hw keeps of the store of each network, by the name of
-- the network: nothing for a store that was not asked yet
newtype HealthAnswers = HealthAnswers (MVar (Map String StoreAnswers))

-- | What a run of hw keeps of the answers of one store
data StoreAnswers = StoreAnswers
  { -- | What the store answered to its first health check, which serves
    -- every later check of the run
    firstHealth :: !(Either HealthFailure ()),
    -- | When hw had the last answer of the store to any question, its
    -- first health check included, in nanoseconds on the clock that never
    -- goes back ('getMonotonicTimeNSec'). The second check of a sync
    -- counts from it ('waitForNews').
    lastAnswerAt :: !Word64
  }

-- | The answers of a run, none of them given yet
newHealthAnswers :: IO HealthAnswers
newHealthAnswers = HealthAnswers <$> newMVar Map.empty

-- | The store of a network, with its health checked before its first
-- answer and asked once in the run: a later check, and every question,
-- gets the answer of the first check, a failure too.
--
-- The rule is that a command asks nothing of a store that fails its
-- health check. It was the business of each command before, and several
-- had no check: fees and a payment at a fee level read their rates from a
-- store of another network, deletetx asked such a store whether the
-- network had a payment, and a statement took the hash of a block from
-- it. Here no command can forget the check, and a command that asks the
-- store nothing still sends no request.
--
-- Once is enough for a run. A command that prepares, signs and sends
-- asked four times before, in the preparation, before the mnemonic,
-- before the sending and in the sync after it. A store can still fail
-- between two questions of a run, as it always could between the check
-- and the question after it: the question then fails, in its own words.
--
-- A command still asks for the check itself ('checkHealth') where the
-- moment matters: before it asks for the mnemonic, so that nobody types
-- it for a store that is down, and at the start of a sync, which sorts
-- the networks by their failure ('servedNetworks').
--
-- The one exception is 'storeHealthAgain', which a sync asks before it
-- takes a transaction of the wallet for gone. It gets a new report of
-- the store, never the answer of the first check, and no sooner than
-- 'healthNewsAge' after hw had the last answer of the store: it waits for
-- the rest of that time first ('waitForNews'). A first check that failed
-- fails it too, with nothing asked. Its answer is not kept: each sync
-- that asks gets a report of its own, since the store may have lost
-- transactions since the last one.
--
-- The time of the last answer is noted here, for every question alike,
-- and not by the sync for the questions that its conclusion rests on:
-- the balances, the listings of the addresses and the transactions
-- fetched. The last answer of all never comes before the last of those,
-- so the wait is never too short, and a question that a sync asks one
-- day is covered with nothing to remember. The wait is hardly longer for
-- it: a sync asks nothing else between those questions and the second
-- check.
checkedOnce :: (HwNetwork n) => HealthAnswers -> Network n -> Store n -> Store n
checkedOnce (HealthAnswers cell) net store =
  store
    { storeHealth = health,
      storeHealthAgain = do
        health
        liftIO $ waitForNews . (.lastAnswerAt) =<< answers
        storeHealthAgain store,
      storeBestBlock = checked (storeBestBlock store),
      storeBlocksAtHeights = checked . storeBlocksAtHeights store,
      storeLatestBlocks = checked (storeLatestBlocks store),
      storeBlockTransactions = checked . storeBlockTransactions store,
      storeBalances = checked . storeBalances store,
      storeAddressTxs = \addr count -> checked (storeAddressTxs store addr count),
      storeTransactions = checkedAs (TxsFailed . unhealthy) . storeTransactions store,
      storeUnspents = checked . storeUnspents store,
      storeRawTransactions = checked . storeRawTransactions store,
      storePublish = checkedAs (PublishFailed . unhealthy) . storePublish store
    }
  where
    -- The failure of a question that the health check of the store stops
    unhealthy :: HealthFailure -> Failure
    unhealthy = failedHealth (AnyNetwork net)
    -- Requests in parallel wait for the first one to ask, so that the
    -- run never asks twice
    answers :: IO StoreAnswers
    answers = modifyMVar cell $ \stores -> case Map.lookup net.name stores of
      Just known -> return (stores, known)
      Nothing -> do
        answer <- runExceptT (storeHealth store)
        known <- StoreAnswers answer <$> getMonotonicTimeNSec
        return (Map.insert net.name known stores, known)
    health :: ExceptT HealthFailure IO ()
    health = ExceptT ((.firstHealth) <$> answers)
    checked :: ExceptT Failure IO a -> ExceptT Failure IO a
    checked = checkedAs unhealthy
    -- A question, asked once the store has passed its health check, whose
    -- failure is given in the form of the failures of the question
    checkedAs :: (HealthFailure -> e) -> ExceptT e IO a -> ExceptT e IO a
    checkedAs failure question =
      withExceptT failure health >> question <* liftIO noteAnswer
    -- The time is read with the answers held, so that of two answers that
    -- come together the later time stays
    noteAnswer :: IO ()
    noteAnswer = modifyMVar_ cell $ \stores -> do
      now <- getMonotonicTimeNSec
      return $ Map.adjust (\known -> known {lastAnswerAt = now}) net.name stores

-- | How old a store's word that its mempool lacks nothing can be, in
-- microseconds: one second.
--
-- A Haskoin Store 4 says the flags @restoring@ and @rebuilding@ of its
-- health report ('mempoolLoading') from a view of the shared mempool that
-- it keeps in memory, which may be that old: reading them from the fleet
-- for each report would cost every request a round trip. So in the second
-- after a reorganisation of the chain, or after the shared mempool
-- started again, a store may report that it lacks nothing while it lacks
-- transactions. Its documentation tells a client that must not miss a
-- transaction to ask for its health before it reads the mempool, and
-- again a second or more after.
--
-- hw must not miss one where a sync takes a transaction of the wallet
-- that the store no longer returns for gone from the network: there a
-- transaction that is only missing for a moment is marked dead, and the
-- coins it spends show as unspent again, until the next sync. So a sync
-- that is about to do this asks again ('storeHealthAgain'), no sooner
-- than this after the last answer of the store. Counted from the first
-- check, the time would not do: a long sync may find the store well, read
-- a mempool that a reorganisation cut short some seconds later, and get
-- its second report at once, from a view older than that reorganisation.
-- Counted from the last answer, the view is no older than what the sync
-- read. Every other reading of a store goes by the first check alone: a
-- transaction that such a reading misses is one the wallet does not have
-- yet, which the next sync brings.
healthNewsAge :: Int
healthNewsAge = 1000000

-- | How long hw still waits before it asks a store for its health a
-- second time, in microseconds, given the nanoseconds since it had the
-- last answer of the store: the rest of 'healthNewsAge', and nothing once
-- that time has passed. A sync that asks has just read the store, and
-- waits for about the whole second: only what it wrote to the database
-- since that answer is taken off.
newsWait :: Word64 -> Int
newsWait sinceLast = max 0 (healthNewsAge - fromIntegral (sinceLast `div` 1000))

-- | Wait until a report of the health of a store asked for now is made
-- 'healthNewsAge' or more after the last answer of the store, which hw had
-- at the time given ('lastAnswerAt'). The one place where a second health
-- check waits.
waitForNews :: Word64 -> IO ()
waitForNews lastAt = do
  now <- getMonotonicTimeNSec
  threadDelay (newsWait (now - lastAt))

-- | The store of a network without a server: every question fails, with
-- the command that sets a server ('noServer'). Its health check says that
-- the network has no server, which is no failure for sync and recover:
-- they leave such a network alone ('servedNetworks'). A command on that
-- one network stops on the refusal.
noStore :: (NetworkRecord net) => net -> Store n
noStore net =
  Store
    { storeHealth = throwError (NoServer refusal),
      storeHealthAgain = throwError (NoServer refusal),
      storeBestBlock = refused,
      storeBlocksAtHeights = const refused,
      storeLatestBlocks = refused,
      storeBlockTransactions = const refused,
      storeBalances = const refused,
      storeAddressTxs = \_ _ -> refused,
      storeTransactions = const (throwError (TxsFailed unserved)),
      storeUnspents = const refused,
      storeRawTransactions = const refused,
      storePublish = const (throwError (PublishFailed unserved)),
      storeListingPause = 0,
      storeFailed = const (return ())
    }
  where
    refusal = noServer net
    -- The failure of a question, as that of the health check
    -- ('failedHealth')
    unserved = failureBecause Reason.NoServer refusal
    refused :: ExceptT Failure IO a
    refused = throwError unserved

-- | The store of hw on a network: the web API of the haskoin-store at
-- the address given, asked through the clients of the run
-- ('newConnections'). Each question is an endpoint of the API of Haskoin
-- Store 4 (the modules under @Haskoin.Store.Api@ of haskoin-client),
-- which says its path, its parameters and the JSON of its answer.
webStore :: forall n. (HwNetwork n) => Connections -> Network n -> Text -> Store n
webStore connections net host =
  Store
    { storeHealth = health,
      -- A new report, read as the first one is: this store keeps no
      -- answer, and waits for nothing ('checkedOnce' does both)
      storeHealthAgain = health,
      storeBestBlock = orFail . reachableBest host =<< call getBlockBest (GetBlockBest (NoTx True)),
      storeBlocksAtHeights =
        batched callFailed $ \heights -> askList getBlockHeights (GetBlockHeights (HeightsParam (fromIntegral <$> heights)) (NoTx True)),
      storeLatestBlocks = callList getBlockLatest (GetBlockLatest (NoTx True)),
      storeBlockTransactions = callList getTxsBlock . GetTxsBlock,
      storeBalances =
        batched callFailed $ askList getAddrsBalance . GetAddrsBalance,
      storeAddressTxs = \addr count ->
        callList (getAddrTxs unknownLimits) (GetAddrTxs addr defaultLimitsParam {limit = Just (LimitParam count)}),
      storeTransactions =
        batched txsFailure $ askList getTxs . GetTxs,
      storeUnspents =
        batched callFailed $ \addrs -> askList (getAddrsUnspent unknownLimits) (GetAddrsUnspent addrs everything),
      storeRawTransactions =
        batched callFailed $ askList getTxsRaw . GetTxsRaw,
      storePublish = \tx -> do
        published <- withExceptT (publishFailure (AnyNetwork net) host) (ExceptT (askOn sendingClient (\client -> storeCall client postTx (PostTx tx))))
        -- The store took a transaction, and hw cannot tell that it is not
        -- the one it handed over
        unless (published.txid == txHash tx) $
          throwError $
            MaybePublished (failureSaying ("The store returned the wrong transaction id: " <> cs (txHashToHex published.txid))),
      storeListingPause = 1000000,
      storeFailed = const (return ())
    }
  where
    -- The health check: one report of the store, asked for and read. An
    -- address without a store answers 404, which gets a message of its
    -- own. A server hw could not reach at all is told apart from every
    -- other failure. A store that is not healthy answers 503 with its
    -- report, which is an answer.
    --
    -- Each failure gets the reason that the case establishes: that of
    -- the failed call ('callFailure'), another network when the report
    -- names one, and that of a store which cannot serve
    -- ('storeRefusal'). An address without a store, a redirect and a
    -- report that names no network have none: they say that the address
    -- is to be corrected, or the store upgraded, and not which.
    health :: ExceptT HealthFailure IO ()
    health = do
      answer <- liftIO $ ask getHealth GetHealth
      case answer of
        Left (Right (Warpy.Refused status _)) | statusCode status == 404 -> throwError (Unhealthy Nothing (noStoreThere host net))
        Left (Right (Warpy.Unexpected status _)) | statusCode status == 404 -> throwError (Unhealthy Nothing (noStoreThere host net))
        Left (Right (Warpy.Redirected status location)) -> throwError (Unhealthy Nothing (redirectedStore host (statusCode status) (storeOfHealthPage location)))
        Left failure -> case askFailure host failure of
          HostUnreached reason why -> throwError (Unreachable reason host why)
          failed -> throwError (Unhealthy (callReason failed) (callFailureMessage host failed))
        Right report -> do
          -- The network comes first: the health of the store of
          -- another network says nothing of this one
          case healthNetwork report of
            Just served | served == cs net.name -> return ()
            Just served -> throwError (Unhealthy (Just WrongNetwork) (otherNetworkStore host net served))
            Nothing -> throwError (Unhealthy Nothing (noNetworkStore host))
          forM_ (storeRefusal host report) throwError
    -- A question to the store at the address, through the client of the
    -- run that keeps its connections ('storeClient'). hw asks it once: the
    -- client sends it again by itself, on a new connection, when the store
    -- had closed the kept one ('sendingClient' says when).
    askWith :: (StoreClient n -> IO (Either StoreFailure o)) -> IO (Either (Either Text StoreFailure) o)
    askWith = askOn storeClient
    -- A request to the store at the address, through the client given,
    -- made by the first request of its kind. An address that is no web
    -- address is Left, the same for every request, and nothing is sent.
    askOn :: (Connections -> Network n -> Text -> IO (Either Text (StoreClient n))) -> (StoreClient n -> IO (Either StoreFailure o)) -> IO (Either (Either Text StoreFailure) o)
    askOn clientOf request =
      clientOf connections net host >>= \case
        Left why -> return (Left (Left why))
        Right client -> first Right <$> request client
    -- A question whose answer is one value
    ask :: (Whole o) => Endpoint i o -> i -> IO (Either (Either Text StoreFailure) o)
    ask endpoint question = askWith (\client -> storeCall client endpoint question)
    call :: (Whole o) => Endpoint i o -> i -> ExceptT Failure IO o
    call endpoint = failing . ask endpoint
    -- A question whose answer is a list, which the store streams: read
    -- whole, within the limit of one answer ('answerLimit')
    askList :: Endpoint i (Stream a) -> i -> ExceptT CallFailure IO [a]
    askList endpoint question = withExceptT (askFailure host) (ExceptT (askWith (\client -> storeStrict client endpoint question)))
    callList :: Endpoint i (Stream a) -> i -> ExceptT Failure IO [a]
    callList endpoint = withExceptT callFailed . askList endpoint
    -- The failure of the question about transactions, which tells an
    -- answer too large apart for the sync
    txsFailure = \case
      TooLargeAnswer message -> TxsTooLarge message
      failure -> TxsFailed (callFailed failure)
    failing :: IO (Either (Either Text StoreFailure) o) -> ExceptT Failure IO o
    failing = withExceptT (callFailed . askFailure host) . ExceptT
    -- The failure of a command that a failed call to this store stops
    callFailed :: CallFailure -> Failure
    callFailed = failedCall (AnyNetwork net) host
    -- The items asked about, a hundred at a time, each request its own
    -- answer, the answers in the order asked. A failure of any request,
    -- in the form given, fails the question.
    batched :: (CallFailure -> e) -> ([a] -> ExceptT CallFailure IO [b]) -> [a] -> ExceptT e IO [b]
    batched failure ask' items = withExceptT failure $ concat <$> mapM ask' (chunksOf (fromIntegral requestBatch) items)
    -- A limit of zero asks the store for as many as it gives in one
    -- answer, two hundred thousand for a haskoin-store. Without a limit,
    -- the store answers with its default page and says nothing about the
    -- rest. The counts of the balances tell a sync whether it got them
    -- all.
    everything = defaultLimitsParam {limit = Just (LimitParam 0)}

{- Failures of the store -}

-- | The store, noting each of its failures in the list, in the order
-- they happen: each question it did not answer, its health
-- check included, and each answer hw refused ('refusedAnswer'). A command
-- over several networks tells this way a failure of a store, after which
-- it goes on with the other networks, from a failure of its own, after
-- which it stops ('storeFailureApart').
--
-- A failure of the store is a fact of the network. Its message alone
-- would not tell it: the question a scan asks at its limit says "The
-- store reports ..." too, and the answer of the user to it is no failure
-- of the store.
--
-- Each failure is noted whole, as the command gets it, with its reason:
-- the failure of a health check as 'failedHealth' gives it, and that of
-- a question about transactions or of a sending as 'txsFailed' and
-- 'publishFailed' do.
notingFailures :: (HwNetwork n) => IORef [Failure] -> Store n -> Store n
notingFailures noted store =
  store
    { storeHealth = notedHealth (storeHealth store),
      storeHealthAgain = notedHealth (storeHealthAgain store),
      storeBestBlock = noted' (storeBestBlock store),
      storeBlocksAtHeights = noted' . storeBlocksAtHeights store,
      storeLatestBlocks = noted' (storeLatestBlocks store),
      storeBlockTransactions = noted' . storeBlockTransactions store,
      storeBalances = noted' . storeBalances store,
      storeAddressTxs = \addr count -> noted' (storeAddressTxs store addr count),
      -- An answer too large that the sync then asks about in halves is
      -- noted too: only the failure that ends the action counts
      -- ('storeFailureApart')
      storeTransactions = \txids -> storeTransactions store txids `catchError` \failure -> liftIO (note (txsFailed failure)) >> throwError failure,
      storeUnspents = noted' . storeUnspents store,
      storeRawTransactions = noted' . storeRawTransactions store,
      -- A store that says it did not publish a transaction has not
      -- failed: only the other cases are noted ('PublishFailure')
      storePublish = \tx ->
        storePublish store tx `catchError` \failure -> do
          case failure of
            NotPublished _ -> return ()
            _ -> liftIO (note (publishFailed failure))
          throwError failure,
      storeFailed = \failure -> storeFailed store failure >> note failure
    }
  where
    -- The questions may be asked in parallel ('inParallel')
    note failure = atomicModifyIORef' noted (\failures -> (failures <> [failure], ()))
    noted' :: ExceptT Failure IO a -> ExceptT Failure IO a
    noted' question = question `catchError` \failure -> liftIO (note failure) >> throwError failure
    notedHealth :: ExceptT HealthFailure IO () -> ExceptT HealthFailure IO ()
    notedHealth check = check `catchError` \failure -> liftIO (note (failedHealth (networkOfStore store) failure)) >> throwError failure

-- | Run something the store answers, the checks of its answer included:
-- any failure of it is a failure of the store, which it is told of
-- ('storeFailed'), as if it had not answered. An answer whose counts do
-- not match, or that is about other things than those asked, is wrong on
-- the side of the store: a transaction that came in between two
-- questions, or a store that lies. The action must ask the store and
-- check its answer, and do nothing else: a failure of the database in it
-- would pass for one of the store.
answeredBy :: (MonadIO m) => Store n -> ExceptT Failure m a -> ExceptT Failure m a
answeredBy store action = action `catchError` \failure -> liftIO (storeFailed store failure) >> throwError failure

-- | Refuse an answer of the store, for the reason given as Left: a
-- failure of the store ('answeredBy')
refusedAnswer :: (MonadIO m) => Store n -> Either String a -> ExceptT Failure m a
refusedAnswer store = answeredBy store . orFail

-- | Run an action on the store, and tell a failure of the store from any
-- other one. A failure of the store, a question it did not answer or an
-- answer hw refused, is Left with that failure: the action ended there. A
-- failure of anything else fails the action: the user who answers no to
-- a question, or a row of the database that does not read. The action is
-- given the store that notes its failures ('notingFailures').
--
-- The failure that ends the action is one of the store when it equals
-- one the store noted, whole: the sentence and the reason. Code between
-- the store and the end of the action that put other words around a
-- failure of the store would make it a failure of the action itself, as
-- it always did.
--
-- sync and recover go over every network this way. When the store of a
-- network fails, they report that network and go on with the others,
-- since the other stores have nothing to do with it. A failure of their
-- own would fail on every network alike, and stops them.
storeFailureApart :: (MonadIO m, HwNetwork n) => Store n -> (Store n -> ExceptT Failure m a) -> ExceptT Failure m (Either Failure a)
storeFailureApart store action = do
  noted <- liftIO $ newIORef []
  result <- lift $ runExceptT (action (notingFailures noted store))
  case result of
    Right answer -> return (Right answer)
    Left failure -> do
      byStore <- liftIO $ readIORef noted
      if failure `elem` byStore then return (Left failure) else throwError failure

{- Asking -}

-- | Ask the store from inside another monad, a database action usually
fromStore :: (MonadIO m) => ExceptT Failure IO a -> ExceptT Failure m a
fromStore action = ExceptT $ liftIO $ runExceptT action

-- | Why the store fails its health check, or Nothing when it passes. A
-- command over several networks asks this of each store first. It then
-- leaves out the networks whose store fails, rather than failing whole,
-- so that one store out of service does not hold back the others.
healthFailure :: Store n -> IO (Maybe HealthFailure)
healthFailure store = either Just (const Nothing) <$> runExceptT (storeHealth store)

-- | What the health checks of the stores of several networks say, each
-- network in one of three groups, in the order given: those to work on,
-- those without a server, and those whose store fails, with the failure.
-- The networks at a server hw could not reach are among those that fail,
-- with the same failure ('servedNetworks').
data Served = Served
  { servedUp :: ![AnyNetwork],
    servedNot :: ![AnyNetwork],
    servedDown :: ![(AnyNetwork, Failure)]
  }
  deriving (Eq, Show)

-- | Ask the store of each network whether it is up, in the order given.
-- The first argument gives the address of the store of a network, as the
-- configuration has it ('Haskoin.Wallet.Config.networkHost'), so that
-- two networks at one server are known as such
-- ('Haskoin.Wallet.Config.sameServer').
--
-- Once hw could not reach a server ('Unreachable'), it asks that server
-- no further. The stores of the other networks there would fail the same
-- way, so they are down for the same reason, each at its own address.
-- hw waits 30 seconds for a connection ('answerWait'). Asked again for each
-- network at the public server, a server that does not answer would take
-- two minutes. A network at another server is still asked: that server
-- may be up.
--
-- A store that answers that it is down tells nothing of the others, and
-- the checks go on. A proxy can send each network to a store of its own.
servedNetworks :: (AnyNetwork -> Maybe Text) -> Stores -> [AnyNetwork] -> IO Served
servedNetworks hostOn stores nets = do
  checked <- checkEach [] nets
  return
    Served
      { servedUp = [net | (net, Nothing) <- checked],
        servedNot = [net | (net, Just (NoServer _)) <- checked],
        servedDown = [(net, failedHealth net failure) | (net, Just failure) <- checked, isDown failure]
      }
  where
    -- The checks of the networks, given the addresses hw could not reach
    -- so far, each with why, which the other networks there fail with
    checkEach _ [] = return []
    checkEach unreached (net : rest)
      | Just host <- hostOn net,
        Just (_, unreachable) <- find (sameServer host . fst) unreached =
          ((net, Just (unreachable host)) :) <$> checkEach unreached rest
      | otherwise = do
          failure <- withAnyNetwork net (healthFailure . storeOn stores)
          let unreachedNow = [(host, \other -> Unreachable reason other why) | Just (Unreachable reason host why) <- [failure]] <> unreached
          ((net, failure) :) <$> checkEach unreachedNow rest
    isDown (NoServer _) = False
    isDown _ = True

-- | Refuse to go on when no network can be worked on: every store that
-- is there fails, with the failure of the first, or none of the networks
-- asked for has a server, which the refusal says with the command that
-- sets one.
requireSomeNetwork :: Served -> Either Failure ()
requireSomeNetwork served
  | not (null (servedUp served)) = Right ()
  | (_, failure) : _ <- servedDown served = Left failure
  | otherwise = Left (failureBecause Reason.NoServer (noServers (servedNot served)))

-- | The refusal of a command over several networks, none of which has a
-- server: the networks, and the command that sets the server of one. One
-- network alone has the refusal of a command on that network ('noServer').
noServers :: [AnyNetwork] -> String
noServers nets = case nets of
  [net] -> noServer net
  _ ->
    "None of the networks "
      <> networksText nets
      <> " has a server to ask about its chain. To set one, give the address of a haskoin-store of the network:\n  hw setconfig --host NETWORK=URL"

-- | Ask the store several questions, at most the given number at a time,
-- and answer them in the order asked. One failed question fails them all.
inParallel :: Natural -> [ExceptT Failure IO a] -> ExceptT Failure IO [a]
inParallel atATime questions = do
  answers <- liftIO $ pooledMapConcurrentlyN (workersFor atATime (length questions)) runExceptT questions
  liftEither $ sequence answers

-- | How many threads ask the given number of questions, with at most so
-- many requests at a time: one for each question, up to the requests
-- allowed, and one at least, which the pool needs. The pool starts every
-- thread it is given, with work or without, so a thread for each request
-- allowed would cost memory by the setting and not by the work. The
-- smaller of the two is taken as a 'Natural', before it becomes an 'Int':
-- a number of requests past the largest 'Int' would wrap around.
workersFor :: Natural -> Int -> Int
workersFor atATime questions = max 1 (fromIntegral (min atATime (fromIntegral questions)))

-- | The raw transactions with the given ids, in their places. The store
-- must return each of them once, and no other ('rawAnswer'). A raw
-- transaction is named by its hash, so hw checks the hash of each against
-- the ids asked: a store that answered with another transaction would
-- have it taken for the one asked, and the coins of the sync shown at the
-- values the store reports, which nothing could check against their
-- transactions. A refused answer is a failure of the store
-- ('refusedAnswer'). Nothing is asked for no id.
rawTransactions :: (Traversable t) => Store n -> t TxHash -> ExceptT Failure IO (t (Tx n))
rawTransactions store tids = do
  answer <- if null tids then return [] else storeRawTransactions store (nubOrd (toList tids))
  refusedAnswer store (rawAnswer tids answer)

-- | The answer of the store about the raw transactions with the ids asked,
-- each in the place of its id: Left the reason to refuse the answer, for
-- a transaction not asked for, one returned twice, or one asked for and
-- not returned
rawAnswer :: forall t n. (Traversable t) => t TxHash -> [Tx n] -> Either String (t (Tx n))
rawAnswer asked answer = do
  byHash <- foldM returned Map.empty answer
  forM asked $ \tid ->
    maybe (Left ("The store did not return the raw transaction " <> hex tid)) Right (Map.lookup tid byHash)
  where
    askedSet = Set.fromList (toList asked)
    returned :: Map TxHash (Tx n) -> Tx n -> Either String (Map TxHash (Tx n))
    returned before tx
      | tid `Set.notMember` askedSet = Left ("The store returned a raw transaction it was not asked for: " <> hex tid)
      | tid `Map.member` before = Left ("The store returned the raw transaction " <> hex tid <> " twice")
      | otherwise = Right (Map.insert tid tx before)
      where
        tid = txHash tx
    hex = cs . txHashToHex

-- | Refuse a best block at a height of 'lockTimeThreshold' or more, which
-- no chain reaches in thousands of years. hw takes the height of the best
-- block as the lock time of a payment ("Haskoin.Wallet.Tx.LockTime"),
-- and from that height on a lock time is a time: a store that lied so
-- would have the payment wait for a date, as far as the year 2106. sync
-- would keep the height too, and refuse the honest store after it.
reachableBest :: Text -> Store.BlockData n -> Either String (Store.BlockData n)
reachableBest host best
  | best.height >= lockTimeThreshold =
      Left ("The store at " <> cs host <> " reports its best block at height " <> show best.height <> ", which no chain reaches in thousands of years")
  | otherwise = Right best

{- Broadcasting -}

-- | How long hw waits for the store to list a transaction it was handed,
-- in seconds
acceptanceWait :: Int
acceptanceWait = 10

-- | Whether the network has a transaction that hw handed to the store, as
-- far as hw can tell
data Listing
  = -- | The store lists the transaction: the network has it
    Listed
  | -- | The store does not list it, with why hw cannot tell more, in a
    -- sentence without its full stop: the wait ended ('notAccepted'),
    -- the store failed while hw waited ('listingUnknown'), or no answer
    -- said that the store took the transaction ('maybeHandedOver'). The
    -- network may have the transaction all the same.
    NotListed !String
  deriving (Eq, Show)

-- | What came of handing a transaction to a store, when the network may
-- have the transaction from then on
data Handed
  = -- | The store answered that it took the transaction
    Taken
  | -- | The request went, and no answer says that the store took the
    -- transaction, with what hw got instead ('MaybePublished')
    MaybeTaken !String
  deriving (Eq, Show)

-- | Hand a signed transaction to a store that is well, for the network.
--
-- It fails only when the node of the store cannot have the transaction:
-- the store fails its health check, hw sent no request, or the store
-- said that it did not publish the transaction ('publishFailure').
-- Nothing is recorded then, and the transaction stays signed and not
-- sent.
--
-- In every other case hw can no longer say that the transaction was not
-- sent, and the caller records it as sent before anything else. A store
-- that took it hands it to its node, which may keep it, and answers the
-- same when it only passed it to its peers. A request that got no
-- answer hw can read may have been taken too ('MaybeTaken'). What
-- follows is then an answer and no failure ('listingOf'): the store
-- lists the transaction, or it does not, and the transaction may then
-- have been refused, for a fee below what the nodes relay for instance,
-- or may just be slow to come back.
handOver :: (HwNetwork n) => Store n -> Tx n -> ExceptT Failure IO Handed
handOver store tx = do
  checkHealth store
  ExceptT $ handed <$> runExceptT (storePublish store tx)
  where
    handed answer = case answer of
      Right () -> Right Taken
      Left (MaybePublished failure) -> Right (MaybeTaken (failureText failure))
      Left failure -> Left (publishFailed failure)

-- | Whether the store lists a transaction that hw handed to it
-- ('handOver'), once the wait for it is over ('listedSoon'): the only
-- sign that the network accepted it. A store that fails meanwhile has
-- not listed it: the transaction was handed over, so this is no failure
-- of the sending. The caller records the sending before it asks: the
-- wait lasts seconds, and a command that ends there has handed the
-- transaction over all the same.
listingOf :: Store n -> Handed -> Tx n -> IO Listing
listingOf store = listingWithin (storeListingPause store) (acceptanceWait * 1000000) store

-- | 'listingOf' with the longest pause between two asks and the whole
-- wait, both in microseconds ('listedWithin')
listingWithin :: Int -> Int -> Store n -> Handed -> Tx n -> IO Listing
listingWithin longest wait store handed tx = listing <$> runExceptT (listedWithin longest wait store [txHash tx])
  where
    listing asked = case (asked, handed) of
      (Right (_ : _), _) -> Listed
      (_, MaybeTaken failure) -> NotListed (maybeHandedOver failure)
      (Right [], Taken) -> NotListed notAccepted
      (Left failure, Taken) -> NotListed (listingUnknown (failureText failure))

-- | Which of the transactions handed to the store it lists, in a block or
-- in its mempool, within the time hw waits: asked at once, then again
-- after pauses that grow to the one of the store ('listingPauses'), for
-- 'acceptanceWait' seconds with a haskoin-store.
--
-- A store that took a transaction has not said that the network keeps it
-- ('storePublish'). A sending asks this of the transaction it handed
-- over ('listingOf'), and sync of those it sent again.
listedSoon :: Store n -> [TxHash] -> ExceptT Failure IO [TxHash]
listedSoon store = listedWithin (storeListingPause store) (acceptanceWait * 1000000) store

-- | Which of the transactions the store lists, asked at once and then
-- after each pause of 'listingPauses' for the longest pause and the wait
-- given, in microseconds. A store that has them all answers without a
-- wait, and one that lists them a moment after it took them, as a
-- haskoin-store does, is not kept waiting a whole second. Each later ask
-- is about those still missing. Nothing pauses after the last ask, and no
-- transaction asks nothing.
listedWithin :: Int -> Int -> Store n -> [TxHash] -> ExceptT Failure IO [TxHash]
listedWithin longest wait store = asking (listingPauses longest wait)
  where
    asking pauses txids
      | null txids = return []
      | otherwise = do
          known <- transactionsOf store txids
          let listed = [t.txid | t <- known, t.txid `elem` txids, not t.deleted]
              missing = filter (`notElem` listed) txids
          case pauses of
            pause : later | not (null missing) -> liftIO (threadDelay pause) >> (listed <>) <$> asking later missing
            _ -> return listed

-- | The pauses between the asks of 'listedWithin', in microseconds: 50 ms
-- first, then each twice the one before, up to the longest pause given,
-- until they add up to the wait given, which the last one ends on. None
-- when the longest pause or the wait is nothing.
listingPauses :: Int -> Int -> [Int]
listingPauses longest wait = pausing (min longest 50000) 0
  where
    pausing next waited
      | longest <= 0 || waited >= wait = []
      | otherwise = let pause = min next (wait - waited) in pause : pausing (min longest (2 * next)) (waited + pause)

-- | What a sending answers when the store took the transaction and has
-- not listed it when the wait ended, and what sync says of a transaction
-- it sent again that ends so. A Haskoin Store hands a transaction to its
-- node and answers with the reason of the node when the node refuses it,
-- so the node has this one: the store is late, or its own mempool did not
-- take the transaction. What the wallet keeps of the transaction is not
-- said here: the command says it, and a transaction from outside the
-- wallet is not kept.
notAccepted :: String
notAccepted =
  "The transaction was handed to the network but the store has not seen it after "
    <> show acceptanceWait
    <> " seconds"

-- | What a sending answers when the store took the transaction and then
-- failed, with its failure, before it said whether it lists the
-- transaction
listingUnknown :: String -> String
listingUnknown failure =
  "The transaction was handed to the network, and the store then failed before it said whether it has seen it. " <> failure

-- | What a sending answers when the request went, no answer said that the
-- store took the transaction, and the store does not list it: the
-- failure of the request, then that the network may have the transaction
-- ('MaybeTaken'). Some failures end with a full stop, which is left out.
maybeHandedOver :: String -> String
maybeHandedOver failure =
  failure `followedBy` ". The transaction may have been handed to the network all the same"

-- | A failure of a sending, then what the command adds to it, which
-- starts with a full stop. Some failures of a store end with one, as the
-- advice to try again later: the two would make \"later..\".
--
-- Some failures end with a command on a line of its own, for the user to
-- copy, as the one that tells why the indexer of hw does not answer. A
-- full stop there would be copied with the command. The note then starts
-- the next line, as a sentence of its own, as a refusal of recover puts
-- its advice below such a command.
followedBy :: String -> String -> String
followedBy failure note
  | endsWithCommand = failure <> "\n" <> dropWhile (`elem` (". " :: String)) note
  | otherwise = dropWhileEnd (== '.') failure <> note
  where
    endsWithCommand = case reverse (lines failure) of
      lastLine : _ : _ -> "  hw " `isPrefixOf` lastLine
      _ -> False

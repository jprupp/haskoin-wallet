{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The store, as the wallet asks it: a record of questions that hw fills
-- with the web client of a haskoin-store ('webStore') and that the tests
-- fill with scripted answers, so that the sync and the commands can be
-- played out without a network. The connections a run of hw keeps open to
-- the store are here ('newConnections'). Sending a transaction through the
-- store and waiting for the store to see it is here too.
module Haskoin.Wallet.Store where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader (MonadIO (..), MonadTrans (lift))
import Data.Bifunctor (first)
import Data.Default (def)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List.Split (chunksOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin
import Haskoin.Store.Api.Addresses (getAddrTxs, getAddrsBalance, getAddrsUnspent)
import Haskoin.Store.Api.Blocks (getBlockBest, getBlockHeights, getBlockLatest)
import Haskoin.Store.Api.Client (StoreClient, StoreConfig (..), StoreFailure, newStoreClient, storeCall)
import Haskoin.Store.Api.Common (unknownLimits)
import Haskoin.Store.Api.Errors (ApiError (..))
import Haskoin.Store.Api.Health (getHealth)
import Haskoin.Store.Api.Transactions (Published (..), getTxs, getTxsBlock, getTxsRaw, postTx)
import qualified Haskoin.Store.Data as Store
import Haskoin.Store.WebCommon (GetAddrTxs (..), GetAddrsBalance (..), GetAddrsUnspent (..), GetBlockBest (..), GetBlockHeights (..), GetBlockLatest (..), GetHealth (..), GetTxs (..), GetTxsBlock (..), GetTxsRaw (..), HeightsParam (..), LimitParam (..), LimitsParam (..), NoTx (..), PostTx (..))
import Haskoin.Wallet.Config
import Network.HTTP.Types.Status (statusCode)
import Numeric.Natural (Natural)
import UnliftIO.Async (pooledMapConcurrentlyN)
import Warpy.Client (TransportSettings (..), defaultTransportSettings)
import Warpy.Endpoint (Endpoint)
import qualified Warpy.Error as Warpy

{- The questions -}

-- | The questions the sync asks the store. Every answer is complete: a
-- function that lists things lists all of them, and the sync checks the
-- counts the store gives against the lists it returns, so that a truncated
-- answer is an error rather than lost coins or transactions.
data Store = Store
  { -- | Fails when the store is not in a state to be trusted, or when the
    -- network has no server at all ('HealthFailure')
    storeHealth :: ExceptT HealthFailure IO (),
    -- | The best block of the chain, without its list of transactions:
    -- hw reads its header and its height, and the list of a full block of
    -- Bitcoin is some 400 kB of an answer
    storeBestBlock :: ExceptT String IO Store.BlockData,
    -- | The blocks the store knows at each of the heights, in the main
    -- chain or not, without their lists of transactions: one question for
    -- all the heights. A height the store has no block at gives none.
    storeBlocksAtHeights :: [BlockHeight] -> ExceptT String IO [Store.BlockData],
    -- | The latest blocks of the main chain, newest first: a hundred at
    -- most, without their lists of transactions
    storeLatestBlocks :: ExceptT String IO [Store.BlockData],
    -- | The transactions of a block, in their order in it
    storeBlockTransactions :: BlockHash -> ExceptT String IO [Store.Transaction],
    -- | The balance of each of the addresses, including its transaction
    -- and coin counts
    storeBalances :: [Address] -> ExceptT String IO [Store.Balance],
    -- | The newest n transactions of an address, newest first
    storeAddressTxs :: Address -> Natural -> ExceptT String IO [Store.TxRef],
    -- | The transactions with the given ids, deleted ones included; a
    -- transaction the store does not know is left out
    storeTransactions :: [TxHash] -> ExceptT String IO [Store.Transaction],
    -- | Every unspent output of the addresses
    storeUnspents :: [Address] -> ExceptT String IO [Store.Unspent],
    -- | The raw transactions with the given ids; a transaction the store
    -- does not know is left out
    storeRawTransactions :: [TxHash] -> ExceptT String IO [Tx],
    -- | Hand a signed transaction to the network. A haskoin-store 3
    -- hands it to its node over RPC, and answers 202 when the node took
    -- it, 200 when the transaction is in a block already, and an error
    -- with the reason of the node when it refused it ('PublishFailure').
    -- The store lists the transaction a moment later; hw waits for that
    -- before it tells the user that the network has it ('listedSoon').
    storePublish :: Tx -> ExceptT PublishFailure IO (),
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
    storeFailed :: String -> IO ()
  }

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
data HealthFailure
  = -- | The network has no server: the configuration names none for it
    -- ('Haskoin.Wallet.Config.networkHost'). The message says so, with
    -- the command that sets one.
    NoServer !String
  | -- | The server was reached, and the store of the network answers
    -- with an error, does not answer in time, sends an answer hw cannot
    -- read, reports that it is not well or that it is still loading the
    -- unconfirmed transactions of its nodes, is not there at all, or is
    -- the store of another network. The message says which.
    Unhealthy !String
  | -- | hw could not reach the server of the store at the address given:
    -- the connection failed or timed out, or its TLS handshake failed
    -- ('callFailure'). The text says which ('unreachedReason'). No
    -- part of the request was sent, so the store of every other network
    -- at that server would fail the same way.
    Unreachable !Text !String
  deriving (Eq, Show)

-- | The message of a health failure, for a command that needs the store
healthMessage :: HealthFailure -> String
healthMessage failure = case failure of
  NoServer message -> message
  Unhealthy message -> message
  Unreachable host reason -> unreachableStore host reason

-- | Check the health of a store, any failure as its message: for a
-- command on one network, which stops there
checkHealth :: Store -> ExceptT String IO ()
checkHealth = withExceptT healthMessage . storeHealth

-- | Whether a store can serve hw, by the report of its health check: no
-- check of the report fails. Haskoin Store 3 fails a check when it cannot
-- answer rightly: it has lost its node, its index is behind the node's
-- blocks, the node's best block is older than the store allows, its
-- database takes no writes, or it is still preparing its database.
-- Nothing of its mempool decides it: the checks of the mempool and of
-- the prices never fail. One state of its mempool still keeps hw away
-- from a healthy store for a while ('storeRefusal').
--
-- A degraded check leaves the store healthy and says that its operator
-- should look, as a price service that does not answer. hw neither counts
-- them nor shows them: a user of hw cannot act on them.
storeIsWell :: Store.Health -> Bool
storeIsWell health = health.ok

-- | The message of a store that answers its health check and is not well
-- ('storeIsWell'): what each check that fails found, in the words of the
-- store. hw said "The indexer health check has failed" before, whatever
-- the reason, and the user could not tell a store that lost its node from
-- one that is catching up, which only needs a moment.
--
-- The store of a quiet chain says it is not well too: one whose best block
-- is older than the store allows. A test network can stay that quiet for
-- hours, with a store that has all of its chain. The check of the blocks
-- gives the two ages then, so that the user sees that nothing else is
-- wrong.
unhealthyStore :: Text -> Store.Health -> String
unhealthyStore host health =
  "The store at " <> cs host <> " says it is not healthy. " <> unwords reasons
  where
    reasons = case [cs check.text | check <- health.checks, not check.ok] of
      [] -> [cs health.text]
      texts -> texts

-- | Why a store that answers its health check cannot serve hw, if it
-- cannot: it is not well ('unhealthyStore'), or it is still loading the
-- unconfirmed transactions of its node ('mempoolLoading'). A store that is
-- not well gets that message alone, since it says what to wait for.
storeRefusal :: Text -> Store.Health -> Maybe String
storeRefusal host health
  | not (storeIsWell health) = Just (unhealthyStore host health)
  | mempoolLoading health = Just ("The store at " <> cs host <> " is still loading its unconfirmed transactions. Try again in a few minutes")
  | otherwise = Nothing

-- | Whether a store says that its mempool does not hold its node's yet:
-- from its start, until it has taken in the node's mempool once (the
-- check @mempool@ is not @primed@), or while the shared mempool of its
-- fleet fills again from a node after it lost what it had (the check
-- @fleet@ is @rebuilding@). The store returns part of the unconfirmed
-- transactions of its node until then. A sync would take a transaction of
-- the wallet that the store does not return for one that left the
-- network, and mark it dead ('Haskoin.Wallet.Sync.deadTransactions'), and
-- the store may list the coins it spends as unspent. So every command
-- that asks the store about its chain refuses it until then, as it
-- refuses a store that is not well: the wait is short, and the
-- alternative is a balance that is wrong until the next sync.
--
-- A store whose mempool was full once and is not @synced@ for a moment,
-- as when it reads its node's mempool again after a gap in the node's
-- messages, is taken: it still has what it had. So is a report without
-- these checks.
mempoolLoading :: Store.Health -> Bool
mempoolLoading health = any loading health.checks
  where
    loading check = case check.detail of
      Store.MempoolDetail mempool -> not mempool.primed
      Store.FleetDetail fleet -> fleet.rebuilding
      _ -> False

-- | The network that a store serves, as the check @service@ of its health
-- names it, if it has one
healthNetwork :: Store.Health -> Maybe Text
healthNetwork health = case [service.net | check <- health.checks, Store.ServiceDetail service <- [check.detail]] of
  served : _ -> Just served
  [] -> Nothing

-- | The message of a store whose health check names no network: it has no
-- check @service@, which every Haskoin Store 3 has
noNetworkStore :: Text -> String
noNetworkStore host =
  "The store at " <> cs host <> " does not say which network it serves: its health check has no check service. hw needs Haskoin Store 3 or later"

{- Publishing -}

-- | Why the store did not publish a transaction it was handed. The two
-- cases are told apart because 'Haskoin.Wallet.Sync.sync' sends again the
-- transactions the user sent that the store has lost, at the end of its
-- work on a network.
--
-- A store that says it did not publish one has answered: it is well, and
-- what the sync read from it stands. The transaction stays pending, and
-- the user is told why the network does not have it. A store that gave no
-- such answer has failed, as on any other question, and the sync of its
-- network fails with it.
--
-- Taking each refusal for a failure of the store would make a sync fail
-- for good on one transaction that no node takes any more: one whose coin
-- a reorganisation removed, or whose fee the network no longer relays.
data PublishFailure
  = -- | The store answered that it did not publish the transaction. The
    -- message names the store and says why ('notPublished').
    NotPublished !String
  | -- | The store did not answer, or gave an answer hw could not read, or
    -- named another transaction than the one it was handed. The message
    -- says which.
    PublishFailed !String
  deriving (Eq, Show)

-- | The message of a transaction that was not published
publishFailureMessage :: PublishFailure -> String
publishFailureMessage failure = case failure of
  NotPublished message -> message
  PublishFailed message -> message

-- | What the store answered when it did not publish a transaction, as a
-- message for the user. The store answers 400 with the reason of its
-- node when the node refuses the transaction, or with its own when it
-- cannot read it. A store whose node gave no answer answers a server
-- error, which hw puts in words here.
notPublished :: Text -> Store.Except -> String
notPublished host err = case err of
  Store.UserError why -> "The store at " <> cs host <> " refused the transaction: " <> why
  Store.ServerError -> "The store at " <> cs host <> " could not hand the transaction to a node"
  other -> storeError host other

-- | The message of an address that has no store: the server there
-- answered the health check with 404, Not Found. It is what an address
-- with a wrong path gets, and what the public server answers for a
-- network it does not have. The message names the key to correct, and
-- how to go without a server for the network.
noStoreThere :: Text -> Network -> String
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
    <> cs noHostWord

-- | The message of a store that serves another network than the one hw
-- asks it about, which its health check names. The addresses of two test
-- networks of a coin are the same, so such a store would answer about
-- them, with the payments of another chain. hw asks it nothing more.
otherNetworkStore :: Text -> Network -> String -> String
otherNetworkStore host net served =
  "The store at "
    <> cs host
    <> " serves "
    <> served
    <> ", not "
    <> net.name
    <> ". Check the key "
    <> cs (hostKey net)
    <> " of the configuration file"

{- The web client -}

-- | Why a call to the store failed, told apart by whether it reached the
-- host. Only the health check needs to know. A host that could not be
-- reached would fail the same way for every network, so the checks of the
-- other networks are not made ('servedNetworks').
data CallFailure
  = -- | hw could not reach the host, and sent no part of the request: why
    -- ('unreachedReason')
    HostUnreached !String
  | -- | The host was reached, or the request could not be written, and the
    -- call failed: an error the store answered, no answer, or an answer hw
    -- could not read
    CallFailed !String
  deriving (Eq, Show)

-- | The message of a failed call to the store at the host, whichever way
-- it failed
callFailureMessage :: Text -> CallFailure -> String
callFailureMessage host failure = case failure of
  HostUnreached reason -> unreachableStore host reason
  CallFailed message -> message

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
-- (@Unexpected@). The readers of haskoin-core refuse a value they cannot
-- read when they read the answer. So an answer that was read holds
-- nothing that can still fail when a command uses it.
callFailure :: Text -> StoreFailure -> CallFailure
callFailure host failure = case failure of
  Warpy.Unreachable why -> HostUnreached (unreachedReason why)
  Warpy.Unanswered why -> CallFailed (unreachableStore host (unansweredReason why))
  Warpy.Refused _ err -> CallFailed (apiError host err)
  Warpy.Unexpected status _ -> CallFailed (unreadableError host (statusCode status))
  Warpy.Undecodable _ why -> CallFailed (unreadableAnswer host (cs why))
  Warpy.AnswerTooLarge limit -> CallFailed ("The store at " <> cs host <> " sent an answer larger than " <> show limit <> " bytes, the most hw reads")
  Warpy.Redirected status location ->
    CallFailed ("The store at " <> cs host <> " sent hw to " <> cs location <> " (HTTP " <> show (statusCode status) <> "). hw follows no redirect: if the store is there, give that address in the configuration")
  Warpy.Unwritable _ why -> CallFailed ("hw cannot ask the store at " <> cs host <> " this question: " <> cs why)

-- | Why a question to the store at the host failed: its address is no
-- web address, and nothing was sent, as for a host hw could not reach;
-- or the client failed ('callFailure')
askFailure :: Text -> Either Text StoreFailure -> CallFailure
askFailure host failure = case failure of
  Left why -> HostUnreached ("the address " <> cs host <> " is not valid: " <> cs why)
  Right failed -> callFailure host failed

-- | The message of an error that the store answered
apiError :: Text -> ApiError -> String
apiError host err = case err of
  ApiExcept answered -> storeError host answered
  ServerBusy _ -> "The store at " <> cs host <> " is busy: wait, then try again"
  WalletFailed -> "The store at " <> cs host <> " failed to read the addresses asked about: try again later"
  MethodNotAllowed _ -> "The store at " <> cs host <> " does not take this request. hw needs Haskoin Store 3 or later"

-- | Why hw could not reach a store, from what the client said: the
-- connection timed out (the client says it took longer than the bound on
-- the call), its TLS handshake failed, or it failed. A TLS handshake that
-- fails is most often an address that starts with https:\/\/ for a server
-- that takes plain HTTP, so the reason says it.
unreachedReason :: Text -> String
unreachedReason why
  | "took longer than the bound" `Text.isInfixOf` why = "the connection timed out"
  | "HandshakeFailed" `Text.isInfixOf` why =
      "its TLS handshake failed (" <> cs why <> "). A server that takes plain HTTP fails this way when its address starts with https://"
  | otherwise = "the connection failed"

-- | Why a store that was reached gave no answer, from what the client
-- said. It says it with the name of the failure of its HTTP library, as
-- @NoResponseDataReceived@, or @InternalException Network.Socket.recvBuf:
-- resource vanished (Connection reset by peer)@, which hw puts in words.
-- A connection that is made and then dropped ends that way: with no
-- answer at all, or broken by the system in the middle. A port that
-- something forwards to a server that is gone does that, where a server
-- that is gone alone refuses the connection.
unansweredReason :: Text -> String
unansweredReason why
  | why `elem` ["NoResponseDataReceived", "ConnectionClosed", "IncompleteHeaders"] = "it closed the connection without an answer"
  | why == "ResponseTimeout" = "it did not answer in time"
  | "InternalException" `Text.isPrefixOf` why = "the connection was lost (" <> cs (systemWords why) <> ")"
  | otherwise = cs why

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
newtype Connections = Connections (MVar (Map (String, Text) (Either Text StoreClient)))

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
storeClient :: Connections -> Network -> Text -> IO (Either Text StoreClient)
storeClient (Connections cell) net host =
  modifyMVar cell $ \clients -> case Map.lookup (net.name, host) clients of
    Just made -> return (clients, made)
    Nothing -> do
      made <- newStoreClient config
      return (Map.insert (net.name, host) made clients, made)
  where
    config =
      StoreConfig
        { network = net,
          url = host,
          socket = Nothing,
          settings = defaultTransportSettings {timeout = Just answerWait},
          limits = unknownLimits,
          recovery = Nothing
        }

-- | The message of an answer of the store that hw could not read, and
-- why
unreadableAnswer :: Text -> String -> String
unreadableAnswer host reason = "The store at " <> cs host <> " gave an answer hw could not read: " <> reason

-- | The message of an error the store answered
storeError :: Text -> Store.Except -> String
storeError host err = "The store at " <> cs host <> " answered with an error: " <> show err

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
unreadableError host status = "The store at " <> cs host <> " answered with an error hw could not read: HTTP " <> show status <> wayOn
  where
    wayOn
      | status `elem` [502, 503, 504] = ". The server behind this address is down or too busy: try again later."
      | status == 429 = ". The server limits the number of requests: wait, then try again."
      | otherwise = ""

-- | The message of a store hw could not reach, at the address given, with
-- why ('unreachedReason')
unreachableStore :: Text -> String -> String
unreachableStore host reason = "The store at " <> cs host <> " could not be reached: " <> reason

-- | How many addresses or transactions one request to the store asks
-- about. A question about more of them goes in several requests. The store
-- puts no limit on a request; a hundred keeps each one short.
requestBatch :: Natural
requestBatch = 100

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
webStores :: Config -> IO (Network -> Store)
webStores cfg = do
  storeOn <- uncheckedWebStores cfg
  answers <- newHealthAnswers
  return $ \net -> checkedOnce answers net (storeOn net)

-- | The stores of 'webStores' as they answer each question, without the
-- health check before the first answer. No command takes them: they are
-- for a test of one question and of its answer, whose server answers
-- nothing else.
uncheckedWebStores :: Config -> IO (Network -> Store)
uncheckedWebStores cfg = do
  connections <- newConnections
  return $ \net -> maybe (noStore net) (webStore connections net) (networkHost cfg net)

-- | What the store of each network answered to its health check in this
-- run of hw, by the name of the network: nothing for a store that was not
-- asked yet
newtype HealthAnswers = HealthAnswers (MVar (Map String (Either HealthFailure ())))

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
checkedOnce :: HealthAnswers -> Network -> Store -> Store
checkedOnce (HealthAnswers cell) net store =
  store
    { storeHealth = health,
      storeBestBlock = checked (storeBestBlock store),
      storeBlocksAtHeights = checked . storeBlocksAtHeights store,
      storeLatestBlocks = checked (storeLatestBlocks store),
      storeBlockTransactions = checked . storeBlockTransactions store,
      storeBalances = checked . storeBalances store,
      storeAddressTxs = \addr count -> checked (storeAddressTxs store addr count),
      storeTransactions = checked . storeTransactions store,
      storeUnspents = checked . storeUnspents store,
      storeRawTransactions = checked . storeRawTransactions store,
      storePublish = \tx -> withExceptT (PublishFailed . healthMessage) health >> storePublish store tx
    }
  where
    -- Requests in parallel wait for the first one to ask, so that the
    -- run never asks twice
    health :: ExceptT HealthFailure IO ()
    health = ExceptT . modifyMVar cell $ \answers -> case Map.lookup net.name answers of
      Just answer -> return (answers, answer)
      Nothing -> do
        answer <- runExceptT (storeHealth store)
        return (Map.insert net.name answer answers, answer)
    checked :: ExceptT String IO a -> ExceptT String IO a
    checked question = withExceptT healthMessage health >> question

-- | The store of a network without a server: every question fails, with
-- the command that sets a server ('noServer'). Its health check says that
-- the network has no server, which is no failure for sync and recover:
-- they leave such a network alone ('servedNetworks'). A command on that
-- one network stops on the refusal.
noStore :: Network -> Store
noStore net =
  Store
    { storeHealth = throwError (NoServer refusal),
      storeBestBlock = refused,
      storeBlocksAtHeights = const refused,
      storeLatestBlocks = refused,
      storeBlockTransactions = const refused,
      storeBalances = const refused,
      storeAddressTxs = \_ _ -> refused,
      storeTransactions = const refused,
      storeUnspents = const refused,
      storeRawTransactions = const refused,
      storePublish = const (throwError (PublishFailed refusal)),
      storeListingPause = 0,
      storeFailed = const (return ())
    }
  where
    refusal = noServer net
    refused :: ExceptT String IO a
    refused = throwError refusal

-- | The store of hw on a network: the web API of the haskoin-store at
-- the address given, asked through the clients of the run
-- ('newConnections'). Each question is an endpoint of the API of Haskoin
-- Store 3 ("Haskoin.Store.Api"), which says its path, its parameters and
-- the JSON of its answer.
webStore :: Connections -> Network -> Text -> Store
webStore connections net host =
  Store
    { storeHealth = do
        -- An address without a store answers 404, which gets a message
        -- of its own. A server hw could not reach at all is told apart
        -- from every other failure. A store that is not healthy answers
        -- 503 with its report, which is an answer.
        answer <- liftIO $ ask getHealth GetHealth
        case answer of
          Left (Right (Warpy.Refused status _)) | statusCode status == 404 -> throwError (Unhealthy (noStoreThere host net))
          Left (Right (Warpy.Unexpected status _)) | statusCode status == 404 -> throwError (Unhealthy (noStoreThere host net))
          Left failure -> case askFailure host failure of
            HostUnreached reason -> throwError (Unreachable host reason)
            CallFailed message -> throwError (Unhealthy message)
          Right health -> do
            -- The network comes first: the health of the store of
            -- another network says nothing of this one
            case healthNetwork health of
              Just served | served == cs net.name -> return ()
              Just served -> throwError (Unhealthy (otherNetworkStore host net (cs served)))
              Nothing -> throwError (Unhealthy (noNetworkStore host))
            forM_ (storeRefusal host health) (throwError . Unhealthy),
      storeBestBlock = call (getBlockBest net) (GetBlockBest (NoTx True)),
      storeBlocksAtHeights = \heights ->
        call (getBlockHeights net) (GetBlockHeights (HeightsParam (fromIntegral <$> heights)) (NoTx True)),
      storeLatestBlocks = call (getBlockLatest net) (GetBlockLatest (NoTx True)),
      storeBlockTransactions = call (getTxsBlock net) . GetTxsBlock,
      storeBalances =
        batched $ call (getAddrsBalance net) . GetAddrsBalance,
      storeAddressTxs = \addr count ->
        call (getAddrTxs net unknownLimits) (GetAddrTxs addr def {limit = Just (LimitParam count)}),
      storeTransactions =
        batched $ call (getTxs net) . GetTxs,
      storeUnspents =
        batched $ \addrs -> call (getAddrsUnspent net unknownLimits) (GetAddrsUnspent addrs everything),
      storeRawTransactions =
        batched $ \tids -> raw <$> call (getTxsRaw net) (GetTxsRaw tids),
      storePublish = \tx -> do
        answer <- liftIO $ ask (postTx net) (PostTx tx)
        published <- case answer of
          Right published -> return published
          Left (Right (Warpy.Refused _ (ApiExcept err))) -> throwError (NotPublished (notPublished host err))
          Left failure -> throwError (PublishFailed (callFailureMessage host (askFailure host failure)))
        unless (published.txid == txHash tx) $
          throwError $
            PublishFailed ("The store returned the wrong transaction id: " <> cs (txHashToHex published.txid)),
      storeListingPause = 1000000,
      storeFailed = const (return ())
    }
  where
    -- The question to the store at the address, through the client of
    -- the run, made by the first question. An address that is no web
    -- address is Left, the same for every question, and nothing is sent.
    ask :: Endpoint i o -> i -> IO (Either (Either Text StoreFailure) o)
    ask endpoint question =
      storeClient connections net host >>= \case
        Left why -> return (Left (Left why))
        Right client -> first Right <$> storeCall client endpoint question
    call :: Endpoint i o -> i -> ExceptT String IO o
    call endpoint question = withExceptT (callFailureMessage host . askFailure host) (ExceptT (ask endpoint question))
    -- The items asked about, a hundred at a time, each request its own
    -- answer, the answers in the order asked
    batched ask' items = concat <$> mapM ask' (chunksOf (fromIntegral requestBatch) items)
    raw (Store.RawResultList txs) = txs
    -- A limit of zero asks the store for as many as it gives in one
    -- answer, two hundred thousand for a haskoin-store 3. Without a limit,
    -- the store answers with its default page and says nothing about the
    -- rest. The counts of the balances tell a sync whether it got them
    -- all.
    everything = def {limit = Just (LimitParam 0)}

{- Failures of the store -}

-- | The store, noting the message of each of its failures in the list, in
-- the order they happen: each question it did not answer, its health
-- check included, and each answer hw refused ('refusedAnswer'). A command
-- over several networks tells this way a failure of a store, after which
-- it goes on with the other networks, from a failure of its own, after
-- which it stops ('storeFailureApart').
--
-- A failure of the store is a fact of the network. Its message alone
-- would not tell it: the question a scan asks at its limit says "The
-- store reports ..." too, and the answer of the user to it is no failure
-- of the store.
notingFailures :: IORef [String] -> Store -> Store
notingFailures noted store =
  store
    { storeHealth = storeHealth store `catchError` \failure -> liftIO (note (healthMessage failure)) >> throwError failure,
      storeBestBlock = noted' (storeBestBlock store),
      storeBlocksAtHeights = noted' . storeBlocksAtHeights store,
      storeLatestBlocks = noted' (storeLatestBlocks store),
      storeBlockTransactions = noted' . storeBlockTransactions store,
      storeBalances = noted' . storeBalances store,
      storeAddressTxs = \addr count -> noted' (storeAddressTxs store addr count),
      storeTransactions = noted' . storeTransactions store,
      storeUnspents = noted' . storeUnspents store,
      storeRawTransactions = noted' . storeRawTransactions store,
      -- A store that says it did not publish a transaction has not
      -- failed: only the other case is noted ('PublishFailure')
      storePublish = \tx ->
        storePublish store tx `catchError` \failure -> do
          case failure of
            PublishFailed message -> liftIO (note message)
            NotPublished _ -> return ()
          throwError failure,
      storeFailed = \failure -> storeFailed store failure >> note failure
    }
  where
    -- The questions may be asked in parallel ('inParallel')
    note failure = atomicModifyIORef' noted (\failures -> (failures <> [failure], ()))
    noted' :: ExceptT String IO a -> ExceptT String IO a
    noted' question = question `catchError` \failure -> liftIO (note failure) >> throwError failure

-- | Run something the store answers, the checks of its answer included:
-- any failure of it is a failure of the store, which it is told of
-- ('storeFailed'), as if it had not answered. An answer whose counts do
-- not match, or that is about other things than those asked, is wrong on
-- the side of the store: a transaction that came in between two
-- questions, or a store that lies. The action must ask the store and
-- check its answer, and do nothing else: a failure of the database in it
-- would pass for one of the store.
answeredBy :: (MonadIO m) => Store -> ExceptT String m a -> ExceptT String m a
answeredBy store action = action `catchError` \failure -> liftIO (storeFailed store failure) >> throwError failure

-- | Refuse an answer of the store, for the reason given as Left: a
-- failure of the store ('answeredBy')
refusedAnswer :: (MonadIO m) => Store -> Either String a -> ExceptT String m a
refusedAnswer store = answeredBy store . liftEither

-- | Run an action on the store, and tell a failure of the store from any
-- other one. A failure of the store, a question it did not answer or an
-- answer hw refused, is Left with its message: the action ended there. A
-- failure of anything else fails the action: the user who answers no to
-- a question, or a row of the database that does not read. The action is
-- given the store that notes its failures ('notingFailures').
--
-- sync and recover go over every network this way. When the store of a
-- network fails, they report that network and go on with the others,
-- since the other stores have nothing to do with it. A failure of their
-- own would fail on every network alike, and stops them.
storeFailureApart :: (MonadIO m) => Store -> (Store -> ExceptT String m a) -> ExceptT String m (Either String a)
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
fromStore :: (MonadIO m) => ExceptT String IO a -> ExceptT String m a
fromStore action = ExceptT $ liftIO $ runExceptT action

-- | Why the store fails its health check, or Nothing when it passes. A
-- command over several networks asks this of each store first. It then
-- leaves out the networks whose store fails, rather than failing whole,
-- so that one store out of service does not hold back the others.
healthFailure :: Store -> IO (Maybe HealthFailure)
healthFailure store = either Just (const Nothing) <$> runExceptT (storeHealth store)

-- | What the health checks of the stores of several networks say, each
-- network in one of three groups, in the order given: those to work on,
-- those without a server, and those whose store fails, with the failure.
-- The networks at a server hw could not reach are among those that fail,
-- with the same failure ('servedNetworks').
data Served = Served
  { servedUp :: ![Network],
    servedNot :: ![Network],
    servedDown :: ![(Network, String)]
  }
  deriving (Eq, Show)

-- | Ask the store of each network whether it is up, in the order given.
-- The first argument gives the address of the store of a network, as the
-- configuration has it ('Haskoin.Wallet.Config.networkHost'), so that
-- two networks at one server are known as such ('serverOf').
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
servedNetworks :: (Network -> Maybe Text) -> (Network -> Store) -> [Network] -> IO Served
servedNetworks hostOn storeOn nets = do
  checked <- checkEach [] nets
  return
    Served
      { servedUp = [net | (net, Nothing) <- checked],
        servedNot = [net | (net, Just (NoServer _)) <- checked],
        servedDown = [(net, healthMessage failure) | (net, Just failure) <- checked, isDown failure]
      }
  where
    -- The checks of the networks, given the servers hw could not reach
    -- so far, each with the reason
    checkEach _ [] = return []
    checkEach unreached (net : rest)
      | Just host <- hostOn net,
        Just reason <- lookup (serverOf host) unreached =
          ((net, Just (Unreachable host reason)) :) <$> checkEach unreached rest
      | otherwise = do
          failure <- healthFailure (storeOn net)
          let unreachedNow = [(serverOf host, reason) | Just (Unreachable host reason) <- [failure]] <> unreached
          ((net, failure) :) <$> checkEach unreachedNow rest
    isDown (NoServer _) = False
    isDown _ = True

-- | The server of an address, as far as a connection goes: its scheme,
-- its name and its port, without the path, as in https:\/\/api.haskoin.com
-- of https:\/\/api.haskoin.com\/btc\/. Two stores at one server fail the
-- same way when the server cannot be reached ('callFailure').
serverOf :: Text -> Text
serverOf address = scheme <> separator <> Text.takeWhile (/= '/') afterScheme
  where
    (scheme, rest) = Text.breakOn "://" address
    (separator, afterScheme) = Text.splitAt 3 rest

-- | Refuse to go on when no network can be worked on: every store that
-- is there fails, with the failure of the first, or none of the networks
-- asked for has a server, which the refusal says with the command that
-- sets one.
requireSomeNetwork :: Served -> Either String ()
requireSomeNetwork served
  | not (null (servedUp served)) = Right ()
  | (_, failure) : _ <- servedDown served = Left failure
  | otherwise = Left (noServers (servedNot served))

-- | The refusal of a command over several networks, none of which has a
-- server: the networks, and the command that sets the server of one. One
-- network alone has the refusal of a command on that network ('noServer').
noServers :: [Network] -> String
noServers nets = case nets of
  [net] -> noServer net
  _ ->
    "None of the networks "
      <> networksText nets
      <> " has a server to ask about its chain. To set one, give the address of a haskoin-store of the network:\n  hw setconfig --host NETWORK=URL"

-- | Ask the store several questions, at most the given number at a time,
-- and answer them in the order asked. One failed question fails them all.
inParallel :: Natural -> [ExceptT String IO a] -> ExceptT String IO [a]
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

-- | The raw transactions with the given ids, which the store must all have
rawTransactions :: Store -> [TxHash] -> ExceptT String IO [Tx]
rawTransactions _ [] = return []
rawTransactions store tids = do
  txs <- storeRawTransactions store tids
  when (length txs /= length tids) $
    throwError $
      "The store was asked for " <> show (length tids) <> " raw transactions but returned " <> show (length txs)
  return txs

{- Broadcasting -}

-- | How long hw waits for the store to list a transaction it was handed,
-- in seconds
acceptanceWait :: Int
acceptanceWait = 10

-- | Whether the network has a transaction that the store took, as far as
-- hw can tell
data Listing
  = -- | The store lists the transaction: the network has it
    Listed
  | -- | The store does not list it, with why hw cannot tell more, in a
    -- sentence without its full stop: the wait ended ('notAccepted'), or
    -- the store failed while hw waited ('listingUnknown'). The network
    -- may have the transaction all the same.
    NotListed !String
  deriving (Eq, Show)

-- | Hand a signed transaction to the network, and wait for the store to
-- list it, the only sign that the network accepted it ('listedSoon').
--
-- It fails only when the store did not take the transaction: the store
-- said so, or did not answer. Once the store took it, hw can no longer
-- say that the transaction was not sent. A store hands it to its node,
-- which may keep it, and answers the same when it only passed it to its
-- peers. So what follows is an answer and no failure: the store lists the
-- transaction, or it does not, and the transaction may then have been
-- refused, for a fee below what the nodes relay for instance, or may just
-- be slow to come back.
broadcast :: Store -> Tx -> ExceptT String IO Listing
broadcast store = broadcastWith (storeListingPause store) (acceptanceWait * 1000000) store

-- | 'broadcast' with the longest pause between two asks and the whole
-- wait, both in microseconds ('listedWithin')
broadcastWith :: Int -> Int -> Store -> Tx -> ExceptT String IO Listing
broadcastWith longest wait store tx = do
  withExceptT publishFailureMessage (storePublish store tx)
  listing <$> liftIO (runExceptT (listedWithin longest wait store [txHash tx]))
  where
    listing (Right (_ : _)) = Listed
    listing (Right []) = NotListed notAccepted
    listing (Left failure) = NotListed (listingUnknown failure)

-- | Which of the transactions handed to the store it lists, in a block or
-- in its mempool, within the time hw waits: asked at once, then again
-- after pauses that grow to the one of the store ('listingPauses'), for
-- 'acceptanceWait' seconds with a haskoin-store.
--
-- A store that took a transaction has not said that the network keeps it
-- ('storePublish'). broadcast asks this of the transaction it sent, and
-- sync of those it sent again.
listedSoon :: Store -> [TxHash] -> ExceptT String IO [TxHash]
listedSoon store = listedWithin (storeListingPause store) (acceptanceWait * 1000000) store

-- | Which of the transactions the store lists, asked at once and then
-- after each pause of 'listingPauses' for the longest pause and the wait
-- given, in microseconds. A store that has them all answers without a
-- wait, and one that lists them a moment after it took them, as a
-- haskoin-store does, is not kept waiting a whole second. Each later ask
-- is about those still missing. Nothing pauses after the last ask, and no
-- transaction asks nothing.
listedWithin :: Int -> Int -> Store -> [TxHash] -> ExceptT String IO [TxHash]
listedWithin longest wait store = asking (listingPauses longest wait)
  where
    asking pauses txids
      | null txids = return []
      | otherwise = do
          known <- storeTransactions store txids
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

-- | What a sending answers when the store has not listed the
-- transaction. What the wallet keeps of the transaction is not said
-- here: the command says it, and a transaction from outside the wallet
-- is not kept.
notAccepted :: String
notAccepted = handedNotListed

-- | What a sending answers when the store took the transaction and then
-- failed, with its failure, before it said whether it lists the
-- transaction
listingUnknown :: String -> String
listingUnknown failure =
  "The transaction was handed to the network, and the store then failed before it said whether it has seen it. " <> failure

-- | What sync says of a transaction it sent again that the store took and
-- has not listed. The store gave no reason, and the usual one is a fee
-- under what the nodes relay: a node of Bitcoin says nothing to a peer of
-- a transaction it refuses.
notListedAgain :: String
notListedAgain = handedNotListed <> ". A node says nothing of a transaction it refuses, so its fee may be too low for the network"

-- | The first sentence of both, without its full stop: the store took
-- the transaction, and the wait for it ended
handedNotListed :: String
handedNotListed =
  "The transaction was handed to the network but the store has not seen it after "
    <> show acceptanceWait
    <> " seconds"

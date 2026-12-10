{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | The store, as the wallet asks it: a record of questions that hw fills
-- with the web client of a haskoin-store ('webStore') and that the tests
-- fill with scripted answers, so that the sync and the commands can be
-- played out without a network. The connections a run of hw keeps open to
-- the store are here ('newConnections'). Sending a transaction through the
-- store and waiting for the store to see it is here too.
module Haskoin.Wallet.Store where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (Exception, Handler (..), catches, fromException, throwIO, try)
import Control.Lens ((&), (.~), (?~), (^.))
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader (MonadIO (..), MonadTrans (lift))
import qualified Data.Aeson as Json
import qualified Data.Aeson.Types as Json (parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Default (def)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import GHC.IO.Exception (IOException (ioe_description))
import Data.List (intercalate, isSuffixOf)
import Data.List.Split (chunksOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Monoid (Endo (..), appEndo)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Store.WebClient
import Haskoin.Store.WebCommon (ApiResource (..), ApiResponse (..), Param (..), ParamBox (..), PostBox (..), asProxy, paramLabel, pathEncodes, queryPath)
import Haskoin.Wallet.Config
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), Request, RequestBody (RequestBodyBS))
import qualified Network.HTTP.Client as HTTP
import Network.TLS (TLSError (Error_Protocol), TLSException (HandshakeFailed))
import Network.HTTP.Types (StdMethod (..))
import Network.HTTP.Types.Status (statusCode, statusIsSuccessful)
import qualified Network.Wreq as Wreq
import Network.Wreq.Types (Payload (Raw))
import Numeric.Natural (Natural)
import UnliftIO.Async (pooledMapConcurrentlyN)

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
    -- | Hand a signed transaction to the network. haskoin-store answers
    -- as soon as a node has the transaction, before the node says
    -- whether it keeps it. It says why when it can tell that no node will
    -- take the transaction ('PublishFailure'). It cannot always tell: a
    -- node of Bitcoin gives its reason over its RPC alone, which a store
    -- may lack. So only the store listing the transaction afterwards
    -- tells that the network took it ('listedSoon').
    storePublish :: Tx -> ExceptT PublishFailure IO (),
    -- | The pause between two asks whether the store lists a transaction
    -- it was handed, in microseconds ('listedSoon'): a second for a
    -- haskoin-store, whose node announces a transaction it took within
    -- about that time, and nothing for a store of the tests, which lists
    -- a transaction at once or never.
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
    -- ('beforeRequest'). The text says which ('unreachableReason'). No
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

-- | Whether a store can serve hw, by the report of its health check: it
-- is healthy as haskoin-store-data counts it, and its Redis server
-- answers. haskoin-store-data counts a store whose Redis does not answer
-- as healthy, since it can still import blocks, but such a store answers
-- no request but this one.
--
-- A healthy store has the blocks of its nodes: its index keeps up with
-- its headers, its last block is recent, it has enough peers, and its
-- database takes writes. Nothing of its mempool decides it. The report
-- has two checks of transactions, the age of the last one and the
-- transactions waiting to be indexed, and says how the store stands with
-- the mempool of its nodes (@MempoolHealth@). A store that fails them, or
-- that may have missed a transaction, answers every request rightly from
-- what it has, and is well: it lists a transaction that it missed once a
-- block has it. A store whose peers are all strangers on Bitcoin is in
-- that state for good. One state of its mempool still keeps hw away from
-- a healthy store for a while ('storeRefusal').
--
-- The warnings of the report are for the operator of the store, on how
-- it is set up, such as a node given with its RPC and without its ZeroMQ
-- socket. hw neither counts them nor shows them: a user of hw cannot act
-- on them.
storeIsWell :: Store.HealthCheck -> Bool
storeIsWell health = Store.isOK health && health.redis /= Just False

-- | The message of a store that answers its health check and is not well
-- ('storeIsWell'), with each reason its report gives: one for each of the
-- five checks that decide it. What the report says of transactions and
-- of the mempool of its nodes decides nothing, and is no reason here: a
-- mempool still loading has a message of its own ('storeRefusal'). hw
-- said "The indexer health check has failed" before, whatever the
-- reason, and the user could not tell a store that lost its node from one
-- that is catching up, which only needs a moment.
--
-- The store of a quiet chain says it is not well too: one whose last
-- block is older than the store allows. A test network can stay that
-- quiet for hours, with a store that has all of its chain. The message
-- gives the two ages then, so that the user sees that nothing else is
-- wrong.
unhealthyStore :: Text -> Store.HealthCheck -> String
unhealthyStore host health =
  "The store at " <> cs host <> " says it is not healthy: " <> intercalate ", and " reasons
  where
    reasons = concat [behind, noPeers, oldBlock, stopped, noRedis]
    behind =
      [ "its index is " <> counted lag "block" <> " behind the chain it knows"
        | not (Store.isOK health.blocks),
          let lag = toInteger health.blocks.headers - toInteger health.blocks.blocks
      ]
    noPeers =
      [ if health.peers.count <= 0 then "it has no peer" else "it has " <> counted (toInteger health.peers.count) "peer" <> " and needs " <> show health.peers.min
        | not (Store.isOK health.peers)
      ]
    oldBlock = ["its last block is " <> aged health.lastBlock | not (Store.isOK health.lastBlock)]
    -- RocksDB stops the writes of the store when it falls behind with its
    -- compactions: the store then imports nothing
    stopped = ["its database takes no writes, so it imports nothing" | Just database <- [health.database], not (Store.isOK database)]
    -- A haskoin-store keeps its mempool in a Redis server
    noRedis = ["its Redis server does not answer" | health.redis == Just False]
    aged :: Store.TimeHealth -> String
    aged check = spanText (toInteger check.age) <> " old, and it allows " <> spanText (toInteger check.max)
    counted :: Integer -> String -> String
    counted 1 what = "1 " <> what
    counted n what = show n <> " " <> what <> "s"

-- | Why a store that answers its health check cannot serve hw, if it
-- cannot: it is not well ('unhealthyStore'), or it is still loading the
-- unconfirmed transactions of its nodes ('mempoolLoading'). A store that
-- is not well gets that message alone, since it says what to wait for.
storeRefusal :: Text -> Store.HealthCheck -> Maybe String
storeRefusal host health
  | not (storeIsWell health) = Just (unhealthyStore host health)
  | mempoolLoading health = Just ("The store at " <> cs host <> " is still loading its unconfirmed transactions. Try again in a few minutes")
  | otherwise = Nothing

-- | Whether a store says that it has not yet taken in the mempool of each
-- node of its operator: from its start, from a loss of its mempool, or
-- from a move of its chain by more than two blocks at once, until each of
-- those nodes has answered. In haskoin-store 2.1.0, a node reached
-- through its RPC says when it has, a moment later; a node reached as a
-- peer is given the time of the store's @--mempool-wait@, twenty seconds
-- by default, since the protocol has no word for it. The store
-- returns other unconfirmed transactions than its nodes have until then.
-- A sync would take a transaction of the wallet that the store does not
-- return for one that left the network, and mark it dead
-- ('Haskoin.Wallet.Sync.deadTransactions'), and the store may list the
-- coins it spends as unspent. So every command that asks the store about
-- its chain refuses it until then, as it refuses a store that is not
-- well: the wait is short, and the alternative is a balance that is wrong
-- until the next sync.
--
-- A store that cannot tell (@MempoolUnknown@), having no node of its
-- operator to read a whole mempool from, is taken: a store that has none
-- stays so for as long as it runs. One that lost its node for a moment,
-- as when the node restarts, says so too until the node is back, with the
-- mempool that it had. So is a report without the mempool taken.
mempoolLoading :: Store.HealthCheck -> Bool
mempoolLoading health = ((.sync) <$> health.mempool) == Just Store.MempoolSyncing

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
-- message for the user. The store gives a reason in a sentence of its own
-- when it refuses one, or when a node does and says why: the nodes of
-- Bitcoin Cash always do, and a node of Bitcoin does over its RPC alone,
-- when the store has it. A store with no node to hand the transaction to
-- answers a server error, which hw puts in words here.
notPublished :: Text -> Store.Except -> String
notPublished host err = case err of
  Store.UserError why -> "The store at " <> cs host <> " refused the transaction: " <> why
  Store.ServerError -> "The store at " <> cs host <> " could not hand the transaction to a node"
  other -> storeError host other

-- | The answer of an address that has no store: 404 to the health check
data NoStoreThere = NoStoreThere
  deriving (Show)

instance Exception NoStoreThere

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

-- | A call of the web client to the store at the host, every failure shown
-- as a message: an error the store answered, a store hw could not reach,
-- or an answer it could not read ('webCallApart')
webCall :: Text -> ExceptT Store.Except IO a -> ExceptT String IO a
webCall host = withExceptT (callFailureMessage host) . webCallApart host

-- | Why a call of the web client failed, told apart by whether it reached
-- the host. Only the health check needs to know. A host that could not be
-- reached would fail the same way for every network, so the checks of the
-- other networks are not made ('servedNetworks').
data CallFailure
  = -- | hw could not reach the host, and sent no part of the request
    -- ('beforeRequest'): why ('unreachableReason')
    HostUnreached !String
  | -- | The host was reached, and the call failed after that: an error the
    -- store answered, no answer in time, or an answer hw could not read
    CallFailed !String
  deriving (Eq, Show)

-- | The message of a failed call to the store at the host, whichever way
-- it failed
callFailureMessage :: Text -> CallFailure -> String
callFailureMessage host failure = case failure of
  HostUnreached reason -> unreachableStore host reason
  CallFailed message -> message

-- | 'webCall', with its failures told apart by whether the host was
-- reached.
--
-- An answer that is not the JSON of what was asked fails the call
-- (the type t'AnswerUnreadable'), and so does an error that is not one of
-- haskoin-store (the type t'ErrorUnreadable').
--
-- The readers of haskoin-store-data refuse a value they cannot read when
-- they read the answer. So an answer that was read holds nothing that can
-- still fail when a command uses it. Up to version 2.0.0 of that library,
-- the time of a health check failed that late, with an error call. hw
-- then read every answer in full here, to catch it. That is gone.
webCallApart :: Text -> ExceptT Store.Except IO a -> ExceptT CallFailure IO a
webCallApart host = withExceptT (either (CallFailed . storeError host) id) . webCallAnswered host

-- | 'webCallApart', with an error the store answered kept as the store
-- gave it, on the left, and any other failure of the call on the right.
-- Publishing reads the error itself: it is the answer of the store about
-- the transaction ('notPublished').
webCallAnswered :: Text -> ExceptT Store.Except IO a -> ExceptT (Either Store.Except CallFailure) IO a
webCallAnswered host action =
  ExceptT $ (answered <$> runExceptT action) `catches` [Handler unreachable, Handler unreadable, Handler noStoreError, Handler tooLong]
  where
    answered (Left err) = Left (Left err)
    answered (Right answer) = Right answer
    failed = return . Left . Right
    unreachable e
      | beforeRequest e = failed (HostUnreached (unreachableReason e))
      | otherwise = failed (CallFailed (unreachableStore host (unreachableReason e)))
    unreadable (AnswerUnreadable reason) = failed (CallFailed (unreadableAnswer host reason))
    noStoreError (ErrorUnreadable status) = failed (CallFailed (unreadableError host status))
    tooLong AnswerTooLong =
      failed (CallFailed ("The store at " <> cs host <> " sent an answer of more than " <> show (answerLimit `div` (1024 * 1024)) <> " MiB, which hw does not read"))

-- | Whether the web client failed before it sent any part of the request.
-- That is when the connection to the host failed or timed out, or when
-- its TLS handshake failed. Up to there, only the scheme, the name and the
-- port of the host count. The path, which names the network, is not sent
-- yet. So the call for every other network at the host would fail the
-- same way.
--
-- Every other failure comes after the request was sent, and may be of one
-- network alone. A proxy in front of several stores sends the path of
-- each network to a store of its own, and one of them can be slow or
-- down. A store that does not answer in time is such a failure, and so is
-- a TLS failure after the handshake.
beforeRequest :: HttpException -> Bool
beforeRequest e = case e of
  HttpExceptionRequest _ (ConnectionFailure _) -> True
  HttpExceptionRequest _ ConnectionTimeout -> True
  -- http-client passes the failures of the TLS library on inside its
  -- catch-all constructor, which holds other failures too
  HttpExceptionRequest _ (InternalException inner) -> handshakeFailed inner
  _ -> False
  where
    handshakeFailed inner = case fromException inner of
      Just (HandshakeFailed _) -> True
      _ -> False

{- Calls -}

-- | The most bytes hw reads of one answer of the store: 64 MiB. The
-- largest answer hw asks for is the transactions of a block. In JSON,
-- those of a full block of 1.6 MB took 6.7 MB, so the limit leaves room
-- for about ten of them. The answers about a wallet's addresses and
-- transactions, a hundred at a time ('requestBatch'), are far smaller. A
-- store that sends more is refused before the answer is decoded: the web
-- client of haskoin-store reads a body in full, and a body without end
-- filled 1.28 GB in half a second.
answerLimit :: Int
answerLimit = 64 * 1024 * 1024

-- | The failure of an answer over 'answerLimit'
data AnswerTooLong = AnswerTooLong
  deriving (Show)

instance Exception AnswerTooLong

-- | The failure of an answer that is not the JSON of what was asked, with
-- the reason the JSON reader gave. A server that is not a haskoin-store
-- sends such an answer, and so does a proxy that answers 200 with a page of
-- its own.
newtype AnswerUnreadable = AnswerUnreadable String
  deriving (Show)

instance Exception AnswerUnreadable

-- | The failure of an answer that is not a success, and whose body is no
-- error of haskoin-store, with the HTTP status of the answer. The error
-- page of a proxy in front of a store that is down is such an answer, with
-- 502. So is the refusal of a server that limits the requests, with 429.
--
-- The status is all hw keeps of the answer. It tells those cases apart.
-- The body is a page written for a browser, which would only fill the
-- screen, so hw does not show it. The web client of haskoin-store keeps
-- the first 200 characters of it.
newtype ErrorUnreadable = ErrorUnreadable Int
  deriving (Show)

instance Exception ErrorUnreadable

-- | The most bytes hw reads of the body of an error: 64 KiB, as the web
-- client of haskoin-store does. No error of the store comes near that
-- size.
errorLimit :: Int
errorLimit = 64 * 1024

{- Connections -}

-- | The connections of one run of hw to the store. Every request of the
-- run goes through them.
--
-- A connection that answered a request stays open and carries the next
-- one. So a sync of a hundred requests shakes hands with the server
-- once, not a hundred times. The requests hw sends in parallel each take
-- a connection, and those stay open the same way.
--
-- hw opened a new connection for every request before. Each one read the
-- certificates of the system again, some 250 files, and did the TLS
-- handshake again. A sync spent most of its time there.
--
-- Nothing is opened before the first request, and no certificate is read
-- ('connectionManager'). So a command that ends up asking the store
-- nothing pays nothing. preparetx with a fee rate given as a number is
-- one.
newtype Connections = Connections (MVar (Maybe HTTP.Manager))

-- | The connections of a run of hw, none of them open yet
newConnections :: IO Connections
newConnections = Connections <$> newMVar Nothing

-- | The manager of the HTTP library that keeps the connections open. The
-- first request creates it, and every later request gets the same one.
-- Requests in parallel wait for the first one to create it, so that the
-- run never has two.
connectionManager :: Connections -> IO HTTP.Manager
connectionManager (Connections cell) =
  modifyMVar cell $ \held -> case held of
    Just manager -> return (held, manager)
    Nothing -> do
      manager <- newStoreManager
      return (Just manager, manager)

-- | A new manager, with the settings wreq gives a request by default, and
-- the limit on the size of an answer ('boundedAnswers'). Creating one
-- reads the certificates of the system, so a run creates one at most
-- ('connectionManager').
newStoreManager :: IO HTTP.Manager
newStoreManager = case Wreq.defaults ^. Wreq.manager of
  Left settings -> HTTP.newManager (boundedAnswers settings)
  Right manager -> return manager

-- | A call to the store, and its answer, read from JSON.
--
-- hw talks to the store in JSON, and in nothing else: haskoin-store
-- answers in JSON alone.
--
-- The request is the one of the web client of haskoin-store ('apiCall'):
-- the path and the query of the resource, a transaction posted in hex, and
-- an error the store answers read from its body ('checkStatus'). hw makes
-- the request itself, because that client cannot do four things hw needs.
-- It reads a body without end in full, where hw stops at 'answerLimit'
-- bytes. It puts the name of the network after the host, where hw asks
-- the address of the store as it is ('resourceUrl'). It does not tell an
-- address without a store from a store that fails (the type
-- t'NoStoreThere'). And it answers a host it could not reach as an error
-- with a text, where hw must know whether any part of the request was
-- sent ('beforeRequest').
--
-- The request goes over the connections of the run ('connectionManager').
-- Without a manager of its own to use, wreq would create one for this
-- request alone, and open a connection that serves nothing else.
--
-- An answer that does not read fails with t'AnswerUnreadable', and not as
-- an error of the store: the store answered no error.
--
-- A question the network cannot write is refused before anything is sent,
-- as that client refuses it. An address of another network is the case: a
-- SegWit address has no form on Bitcoin Cash. 'queryPath' fails with an
-- error call on such an address in the path, so 'pathEncodes' is asked
-- first.
storeCall :: (ApiResource a b) => Connections -> ApiConfig -> a -> ExceptT Store.Except IO b
storeCall connections (ApiConfig net apiHost _) res = do
  query <- liftEither $ queryOptions net res
  unless (pathEncodes net res) $ throwError (Store.UserError "Invalid Param")
  manager <- liftIO $ connectionManager connections
  let url = resourceUrl apiHost (cs (queryPath net res))
      options = appEndo (query <> json) (Wreq.defaults & Wreq.manager .~ Right manager)
  body <- case resourceMethod (asProxy res) of
    GET -> answerBody =<< liftIO (try (Wreq.getWith options url))
    POST -> case resourceBody res of
      Just (PostBox text) -> answerBody =<< liftIO (try (Wreq.postWith options url (plainText text)))
      Nothing -> throwError $ Store.StringError "Could not post resource"
    _ -> throwError $ Store.StringError "Unsupported HTTP method"
  either (liftIO . throwIO . AnswerUnreadable) return (readAnswer net body)
  where
    answerBody :: Either Store.Except (Wreq.Response BL.ByteString) -> ExceptT Store.Except IO BL.ByteString
    answerBody = either throwError (return . (^. Wreq.responseBody))
    json = Endo $ (Wreq.header "Accept" .~ ["application/json"]) . (Wreq.checkResponse ?~ checkStatus)
    -- The body of a request, which the store reads as text: a transaction
    -- to publish goes in hex
    plainText text = Raw "text/plain" (RequestBodyBS (encodeUtf8 text))

-- | The answer in the body of a response of the store, read from its JSON,
-- or why it does not read. The reader is the one haskoin-store-data gives
-- for the type of the answer ('parseResponse'). It takes the network
-- because an address is written as its network writes it.
readAnswer :: (ApiResponse b) => Network -> BL.ByteString -> Either String b
readAnswer net body = Json.eitherDecode body >>= Json.parseEither (parseResponse net)

-- | The web address of a resource of a store. It is the address of the
-- store, then the path of the resource, which starts with a slash:
-- http://localhost:3000/block/best for a haskoin-store at
-- http://localhost:3000/, and https://api.haskoin.com/btc/block/best for
-- the public store of btc.
--
-- hw adds nothing else to the address of a store. A haskoin-store serves
-- its network at the root of its address, and a store behind a proxy has
-- the path the proxy gives it, which its user writes in the address.
--
-- Users type the address with a slash at the end or without one, and
-- both give one slash before the path. The slash is dropped here, where
-- the address is made, and not when the configuration is read. So the
-- messages about a store name its address as the user typed it.
resourceUrl :: String -> String -> String
resourceUrl host path = withoutSlash <> path
  where
    withoutSlash
      | "/" `isSuffixOf` host = init host
      | otherwise = host

-- | The query of a resource, as the web client of haskoin-store writes it
queryOptions :: (ApiResource a b) => Network -> a -> Either Store.Except (Endo Wreq.Options)
queryOptions net res = mconcat <$> mapM option (snd (queryParams res))
  where
    option (ParamBox p) = do
      values <- maybe (Left (Store.UserError "Invalid Param")) Right (encodeParam net p)
      return $ Endo $ Wreq.param (paramLabel p) .~ [Text.intercalate "," values]

-- | Refuse an answer of the store that is not a success, with the error
-- the store gave in its body, as the web client of haskoin-store does
-- ('answeredError'). A health check answers 503 with its report when the
-- store is not well. A health check answered with 404 comes from an
-- address that has no store: t'NoStoreThere'. A body that is no error of
-- haskoin-store fails with the status alone: t'ErrorUnreadable'.
checkStatus :: Request -> HTTP.Response HTTP.BodyReader -> IO ()
checkStatus req res
  | statusIsSuccessful status = return ()
  | isHealthCheck && statusCode status == 503 = return ()
  | isHealthCheck && statusCode status == 404 = throwIO NoStoreThere
  | otherwise = do
      body <- errorBody (HTTP.responseBody res)
      maybe (throwIO (ErrorUnreadable (statusCode status))) throwIO (answeredError body)
  where
    status = HTTP.responseStatus res
    isHealthCheck = "/health" `Text.isSuffixOf` cs (HTTP.path req)

-- | The body of an answer that is an error, read whole from the action
-- that gives its next piece. That action gives no bytes once the body is
-- over.
--
-- A body comes in pieces, and an error of the store can be cut between
-- two of them. hw read the first piece alone before. An error cut that
-- way was then no JSON, and hw could not read it.
--
-- The reading stops once 'errorLimit' bytes are read. The limit on the
-- answers ('boundedAnswers') does not cover this body: the HTTP library
-- checks the status of an answer before it applies that limit.
errorBody :: IO BS.ByteString -> IO BS.ByteString
errorBody nextPiece = BS.concat <$> pieces errorLimit
  where
    -- The pieces of the body, while this many bytes may still be read
    pieces left
      | left <= 0 = return []
      | otherwise = do
          piece <- nextPiece
          if BS.null piece then return [] else (piece :) <$> pieces (left - BS.length piece)

-- | The error in the body of an answer of the store, which is JSON.
--
-- An error with a name hw does not know is read as a @Store.StringError@
-- of its name and its message. A newer haskoin-store may answer one, and
-- so may a proxy that writes its errors the same way.
--
-- Nothing when the body is no such JSON at all, as the error page of a
-- proxy in front of a store that is down.
answeredError :: BS.ByteString -> Maybe Store.Except
answeredError = Json.decodeStrict

-- | The settings of the connections, their answers read no further than
-- 'answerLimit' bytes: past it, t'AnswerTooLong'
boundedAnswers :: HTTP.ManagerSettings -> HTTP.ManagerSettings
boundedAnswers settings = settings {HTTP.managerModifyResponse = bounded <=< HTTP.managerModifyResponse settings}
  where
    bounded res = do
      count <- newIORef (0 :: Int)
      let body = do
            chunk <- HTTP.responseBody res
            total <- atomicModifyIORef' count (\n -> let m = n + BS.length chunk in (m, m))
            when (total > answerLimit) $ throwIO AnswerTooLong
            return chunk
      return res {HTTP.responseBody = body}

-- | The message of an answer of the store that hw could not read, and
-- why
unreadableAnswer :: Text -> String -> String
unreadableAnswer host reason = "The store at " <> cs host <> " gave an answer hw could not read: " <> reason

-- | The message of an error the store answered
storeError :: Text -> Store.Except -> String
storeError host err = "The store at " <> cs host <> " answered with an error: " <> show err

-- | The message of an error hw could not read, with the HTTP status of
-- the answer (the type t'ErrorUnreadable').
--
-- Such an answer comes from a proxy in front of the store, and a status
-- alone reads as if hw had failed to understand something. For the
-- statuses a proxy gives when the user can only wait, the message says
-- so: 502, 503 and 504 for a server that is down, overloaded or too
-- slow, and 429 for a limit on the requests.
unreadableError :: Text -> Int -> String
unreadableError host status = "The store at " <> cs host <> " answered with an error hw could not read: HTTP " <> show status <> wayOn
  where
    wayOn
      | status `elem` [502, 503, 504] = ". The server behind this address is down or too busy: try again later."
      | status == 429 = ". The server limits the number of requests: wait, then try again."
      | otherwise = ""

-- | The message of a store hw could not reach, at the address given, with
-- why ('unreachableReason')
unreachableStore :: Text -> String -> String
unreachableStore host reason = "The store at " <> cs host <> " could not be reached: " <> reason

-- | Why hw could not reach a store, or lost it.
--
-- A connection that is made and then dropped is told in words too: with
-- no answer at all, or broken by the system in the middle. A port that
-- something forwards to a server that is gone ends that way, where a
-- server that is gone alone refuses the connection. hw showed the name of
-- the exception of its HTTP library before, as in "InternalException
-- Network.Socket.recvBuf: resource vanished (Connection reset by peer)".
--
-- A TLS handshake that fails is most often an address that starts with
-- https:\/\/ for a server that takes plain HTTP, so the reason says it.
-- It keeps what the TLS library said: a certificate hw refuses fails the
-- handshake too.
unreachableReason :: HttpException -> String
unreachableReason e = case e of
  HttpExceptionRequest _ (ConnectionFailure _) -> "the connection failed"
  HttpExceptionRequest _ ConnectionTimeout -> "the connection timed out"
  HttpExceptionRequest _ ResponseTimeout -> "it did not answer in time"
  HttpExceptionRequest _ NoResponseDataReceived -> closed
  HttpExceptionRequest _ ConnectionClosed -> closed
  HttpExceptionRequest _ IncompleteHeaders -> closed
  HttpExceptionRequest _ (InternalException inner)
    | Just lost <- fromException inner -> "the connection was lost (" <> ioe_description (lost :: IOException) <> ")"
    | Just (HandshakeFailed why) <- fromException inner ->
        "its TLS handshake failed (" <> tlsReason why <> "). A server that takes plain HTTP fails this way when its address starts with https://"
  HttpExceptionRequest _ content -> show content
  InvalidUrlException url why -> "the address " <> url <> " is not valid: " <> why
  where
    closed = "it closed the connection without an answer"
    tlsReason why = case why of
      Error_Protocol said _ -> said
      other -> show other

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
-- the address given, asked over the connections given
webStore :: Connections -> Network -> Text -> Store
webStore connections net host =
  Store
    { storeHealth = do
        -- An address without a store answers 404, which gets a message
        -- of its own. A server hw could not reach at all is told apart
        -- from every other failure.
        answer <- liftIO $ try (runExceptT (webCallApart host (storeCall connections api GetHealth)))
        case answer of
          Left NoStoreThere -> throwError (Unhealthy (noStoreThere host net))
          Right (Left (HostUnreached reason)) -> throwError (Unreachable host reason)
          Right (Left (CallFailed failure)) -> throwError (Unhealthy failure)
          Right (Right health) -> do
            -- The network comes first: the health of the store of
            -- another network says nothing of this one
            unless (health.network == net.name) $
              throwError (Unhealthy (otherNetworkStore host net health.network))
            forM_ (storeRefusal host health) (throwError . Unhealthy),
      storeBestBlock = call (GetBlockBest (NoTx True)),
      storeBlocksAtHeights = \heights ->
        serial <$> call (GetBlockHeights (HeightsParam (fromIntegral <$> heights)) (NoTx True)),
      storeLatestBlocks = serial <$> call (GetBlockLatest (NoTx True)),
      storeBlockTransactions = \hash -> serial <$> call (GetTxsBlock hash),
      storeBalances =
        batched $ \addrs -> serial <$> call (GetAddrsBalance addrs),
      storeAddressTxs = \addr count ->
        serial <$> call (GetAddrTxs addr def {limit = Just (fromIntegral count)}),
      storeTransactions =
        batched $ \tids -> serial <$> call (GetTxs tids),
      storeUnspents =
        batched $ \addrs -> serial <$> call (GetAddrsUnspent addrs everything),
      storeRawTransactions =
        batched $ \tids -> raw <$> call (GetTxsRaw tids),
      storePublish = \tx -> do
        Store.TxId published <-
          withExceptT (either (NotPublished . notPublished host) (PublishFailed . callFailureMessage host)) $
            webCallAnswered host (storeCall connections api (PostTx tx))
        unless (published == txHash tx) $
          throwError $
            PublishFailed ("The store returned the wrong transaction id: " <> cs (txHashToHex published)),
      storeListingPause = 1000000,
      storeFailed = const (return ())
    }
  where
    -- hw reaches a store by its URL alone, never by a Unix socket
    api = ApiConfig net (cs host) Nothing
    call req = webCall host $ storeCall connections api req
    -- The items asked about, a hundred at a time, each request its own
    -- answer, the answers in the order asked
    batched ask items = concat <$> mapM ask (chunksOf (fromIntegral requestBatch) items)
    serial (Store.SerialList xs) = xs
    raw (Store.RawResultList txs) = txs
    -- A limit of zero asks the store for everything. Without a limit, the
    -- store answers with its default page of a hundred items and says
    -- nothing about the rest.
    everything = def {limit = Just 0}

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
-- The web client waits 30 seconds for a connection. Asked again for each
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
-- same way when the server cannot be reached ('beforeRequest').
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
broadcast store = broadcastWith (storeListingPause store) (acceptanceWait + 1) store

-- | 'broadcast' asking the store the given number of times at most, with
-- a pause of the given microseconds between two asks ('listedWithin')
broadcastWith :: Int -> Int -> Store -> Tx -> ExceptT String IO Listing
broadcastWith pause asks store tx = do
  withExceptT publishFailureMessage (storePublish store tx)
  listing <$> liftIO (runExceptT (listedWithin pause asks store [txHash tx]))
  where
    listing (Right (_ : _)) = Listed
    listing (Right []) = NotListed notAccepted
    listing (Left failure) = NotListed (listingUnknown failure)

-- | Which of the transactions handed to the store it lists, in a block or
-- in its mempool, within the time hw waits: asked at once, then at each
-- pause of the store, for 'acceptanceWait' seconds with a haskoin-store.
-- That is one ask more than the seconds it waits.
--
-- A store that took a transaction has not said that the network keeps it
-- ('storePublish'). broadcast asks this of the transaction it sent, and
-- sync of those it sent again.
listedSoon :: Store -> [TxHash] -> ExceptT String IO [TxHash]
listedSoon store = listedWithin (storeListingPause store) (acceptanceWait + 1) store

-- | Which of the transactions the store lists, asked the given number of
-- times at most. The first ask comes at once: a store that has them all
-- answers without a wait. Each later ask comes after a pause of the given
-- microseconds, and is about those still missing. Nothing pauses after
-- the last ask, and no transaction asks nothing.
listedWithin :: Int -> Int -> Store -> [TxHash] -> ExceptT String IO [TxHash]
listedWithin pause asks store txids
  | asks <= 0 || null txids = return []
  | otherwise = do
      known <- storeTransactions store txids
      let listed = [t.txid | t <- known, t.txid `elem` txids, not t.deleted]
          missing = filter (`notElem` listed) txids
      if null missing || asks <= 1
        then return listed
        else liftIO (threadDelay pause) >> (listed <>) <$> listedWithin pause (asks - 1) store missing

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

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The web client of hw, as it tells why it could not ask the store: an
-- error the store answered, a store out of reach, or an answer it could
-- not read, and whether it reached the host at all. Then the answers of
-- the store, which are JSON: the raw transactions, the health check, and
-- the error in an answer, whose body may come in pieces. Then the health
-- checks of the stores of several
-- networks, which tell a network without a server from a store that is
-- down, and ask no more of a server hw could not reach.
-- The questions themselves are played out against scripted stores in the
-- specs of the sync and of the pending transactions.
module Haskoin.Wallet.StoreSpec (spec) where

import Control.Monad (forM_)
import Control.Exception (ErrorCall (..), throwIO, toException)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.Default (def)
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', modifyIORef, newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Time (diffUTCTime, getCurrentTime)
import Data.Word (Word64)
import GHC.IO.Exception (IOErrorType (ResourceVanished), IOException (IOError))
import qualified Haskoin.Store.Data as Store
import Haskoin (Network, bch, bchRegTest, btc, btcRegTest, btcTest4, txHash, txHashToHex)
import Haskoin.Wallet.HwTestUtils (withServerAnswering, withServerCountingConnections, withServerNotingRequests, withServerRefusing)
import Haskoin.Wallet.Store
import Haskoin.Wallet.TestUtils (emptyStore, fakeTxHash, otherAddr, replaced, segwitAddr, spendingTx, storeTx, storesAt, toStore, typedTxid, unhealthy, unreachableHost, withoutServer)
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), defaultRequest)
import Network.TLS (AlertDescription (..), TLSError (..), TLSException (..))
import System.Timeout (timeout)
import Test.Hspec
import Text.RawString.QQ (r)

-- | A call of the web client to the store at http://store.test/
called :: ExceptT Store.Except IO [Word64] -> IO (Either String [Word64])
called = runExceptT . webCall "http://store.test/"

-- | A call that fails as the web client fails on a request it could not
-- complete
-- | The store of a run of hw: 'checkedOnce', over stores that count the
-- times their health is asked
checkedOnceSpec :: Spec
checkedOnceSpec =
  describe "The store of a network, in one run of hw" $ do
    it "is asked about its health once, whatever is asked of it and how often" $ do
      asked <- newIORef (0 :: Int)
      answers <- newHealthAnswers
      let store = checkedOnce answers btc up {storeHealth = liftIO (modifyIORef asked (+ 1))}
      _ <- runExceptT (storeBestBlock store)
      _ <- runExceptT (storeBalances store [otherAddr 0])
      _ <- runExceptT (storeHealth store)
      _ <- runExceptT (storeLatestBlocks store)
      readIORef asked `shouldReturn` 1

    it "is asked about its health before its first answer, when the command has not asked" $ do
      asked <- newIORef (0 :: Int)
      answers <- newHealthAnswers
      let store = checkedOnce answers btc up {storeHealth = liftIO (modifyIORef asked (+ 1))}
      readIORef asked `shouldReturn` 0
      _ <- runExceptT (storeBestBlock store)
      readIORef asked `shouldReturn` 1

    it "answers no question when it fails its health check: each one fails with the message of the check" $ do
      answers <- newHealthAnswers
      let store = checkedOnce answers btc (unhealthy up)
      (() <$) <$> runExceptT (storeBestBlock store) `shouldReturn` Left "The store is down"
      (() <$) <$> runExceptT (storeTransactions store [fakeTxHash 1]) `shouldReturn` Left "The store is down"
      (() <$) <$> runExceptT (storeLatestBlocks store) `shouldReturn` Left "The store is down"

    it "is handed no transaction when it fails its health check" $ do
      handed <- newIORef (0 :: Int)
      answers <- newHealthAnswers
      let store = checkedOnce answers btc (unhealthy up) {storePublish = \_ -> liftIO (modifyIORef handed (+ 1))}
      runExceptT (storePublish store (spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 1000)]))
        `shouldReturn` Left (PublishFailed "The store is down")
      readIORef handed `shouldReturn` 0

    it "keeps the failure of its health check for the run, and does not ask again" $ do
      asked <- newIORef (0 :: Int)
      answers <- newHealthAnswers
      let store = checkedOnce answers btc up {storeHealth = liftIO (modifyIORef asked (+ 1)) >> throwError (Unhealthy "The store is down")}
      runExceptT (storeHealth store) `shouldReturn` Left (Unhealthy "The store is down")
      runExceptT (storeHealth store) `shouldReturn` Left (Unhealthy "The store is down")
      readIORef asked `shouldReturn` 1

    -- The stores of a run share the answers, by network
    it "answers on a network whose store is up when the store of another network is down" $ do
      answers <- newHealthAnswers
      let onBtc = checkedOnce answers btc (unhealthy up)
          onBch = checkedOnce answers bch up
      (() <$) <$> runExceptT (storeBestBlock onBtc) `shouldReturn` Left "The store is down"
      (() <$) <$> runExceptT (storeBestBlock onBch) `shouldReturn` Right ()
  where
    up = toStore emptyStore

failingWith :: HttpExceptionContent -> ExceptT Store.Except IO [Word64]
failingWith content = liftIO $ throwIO (HttpExceptionRequest defaultRequest content)

spec :: Spec
spec = do
  callSpec
  urlSpec
  answeredErrorSpec
  errorBodySpec
  reachedSpec
  answerSpec
  unwritableSpec
  blockQuestionSpec
  connectionsSpec
  workersSpec
  healthSpec
  checkedOnceSpec
  failureSpec
  broadcastSpec

callSpec :: Spec
callSpec =
  describe "A call of the web client" $ do
    it "gives the answer of the store" $
      called (return [5, 7]) `shouldReturn` Right [5, 7]

    it "fails with the error the store answered, naming the store" $
      called (throwError Store.ServerError)
        `shouldReturn` Left "The store at http://store.test/ answered with an error: ServerError"

    -- The error page of a proxy in front of a store that is down: it is
    -- not the JSON of an error of haskoin-store, and it came with the
    -- status 502, Bad Gateway
    it "fails with the HTTP status of an error it could not read" $
      called (liftIO (throwIO (ErrorUnreadable 500)))
        `shouldReturn` Left "The store at http://store.test/ answered with an error hw could not read: HTTP 500"

    -- 502, 503 and 504 are what a proxy answers for a server that is
    -- down, overloaded or too slow. The user is not at fault, and can
    -- only wait.
    it "says that the server is down or too busy, and to try again later, for the statuses 502, 503 and 504" $
      forM_ [502, 503, 504] $ \status ->
        called (liftIO (throwIO (ErrorUnreadable status)))
          `shouldReturn` Left ("The store at http://store.test/ answered with an error hw could not read: HTTP " <> show status <> ". The server behind this address is down or too busy: try again later.")

    it "says that the server limits the requests, and to wait, for the status 429" $
      called (liftIO (throwIO (ErrorUnreadable 429)))
        `shouldReturn` Left "The store at http://store.test/ answered with an error hw could not read: HTTP 429. The server limits the number of requests: wait, then try again."

    it "fails when the connection to the store fails" $
      called (failingWith (ConnectionFailure (toException (userError "Connection refused"))))
        `shouldReturn` Left "The store at http://store.test/ could not be reached: the connection failed"

    it "fails when the connection to the store times out" $
      called (failingWith ConnectionTimeout)
        `shouldReturn` Left "The store at http://store.test/ could not be reached: the connection timed out"

    it "fails when the store does not answer in time" $
      called (failingWith ResponseTimeout)
        `shouldReturn` Left "The store at http://store.test/ could not be reached: it did not answer in time"

    -- What the system says of a connection that the other side reset
    it "fails when the connection to the store is lost, with what the system says of it" $
      called (failingWith (InternalException (toException (IOError Nothing ResourceVanished "Network.Socket.recvBuf" "Connection reset by peer" Nothing Nothing))))
        `shouldReturn` Left "The store at http://store.test/ could not be reached: the connection was lost (Connection reset by peer)"

    it "fails when the store closes the connection without an answer" $
      called (failingWith NoResponseDataReceived)
        `shouldReturn` Left "The store at http://store.test/ could not be reached: it closed the connection without an answer"

    it "fails when the address of the store is not valid" $
      called (liftIO (throwIO (InvalidUrlException "store.test/btc/health" "Invalid URL")))
        `shouldReturn` Left "The store at http://store.test/ could not be reached: the address store.test/btc/health is not valid: Invalid URL"

-- | The error in an answer of the store, which is JSON
answeredErrorSpec :: Spec
answeredErrorSpec =
  describe "The error in an answer of the store" $ do
    it "is read from the JSON of its body" $
      answeredError [r|{"error":"not-found-or-invalid-arg","message":"Item not found"}|]
        `shouldBe` Just Store.ThingNotFound

    it "keeps the reason the store gives" $
      answeredError [r|{"error":"user-error","message":"Failed to parse request body"}|]
        `shouldBe` Just (Store.UserError "Failed to parse request body")

    it "is none for the error page of a proxy in front of a store that is down" $
      answeredError "<html><body><h1>502 Bad Gateway</h1></body></html>"
        `shouldBe` Nothing

    -- What the public server answered for a network whose store was down.
    -- A newer haskoin-store can name an error hw does not know, too.
    it "keeps the name of an error that haskoin-store does not have" $
      answeredError [r|{"error":"Bad Gateway"}|]
        `shouldBe` Just (Store.StringError "Bad Gateway")

-- | The body of an answer that is an error. It comes in pieces, as the
-- connection delivers them, and the error can be cut between two of them.
errorBodySpec :: Spec
errorBodySpec =
  describe "The body of an error of the store" $ do
    -- The pieces are given one at a time, then no bytes, as the HTTP
    -- library gives the body of an answer
    it "is read whole when it comes in two pieces" $ do
      left <- newIORef ["{\"error\":\"server-", "error\",\"message\":\"Server error\"}"]
      let nextPiece = atomicModifyIORef' left (\pieces -> (drop 1 pieces, mconcat (take 1 pieces)))
      (answeredError <$> errorBody nextPiece) `shouldReturn` Just Store.ServerError

    -- Every piece is 1024 bytes of the letter x, and 64 of them make
    -- 64 KiB: 64 × 1024 = 65536
    it "is read no further than 64 KiB when it has no end" $ do
      body <- errorBody (return (BS.replicate 1024 120))
      BS.length body `shouldBe` 65536

-- | The failures of a call, told apart by whether the host was reached.
-- The health check needs to know: a host that could not be reached would
-- fail the same way for every network.
reachedSpec :: Spec
reachedSpec =
  describe "A call of the web client, for a health check" $ do
    it "tells that the host could not be reached when the connection fails" $
      runExceptT (webCallApart "http://store.test/" (failingWith (ConnectionFailure (toException (userError "Connection refused")))))
        `shouldReturn` Left (HostUnreached "the connection failed")

    it "tells that the host could not be reached when the connection times out" $
      runExceptT (webCallApart "http://store.test/" (failingWith ConnectionTimeout))
        `shouldReturn` Left (HostUnreached "the connection timed out")

    -- What hw gets from a store that speaks plain HTTP, at a host given
    -- as https://
    it "tells that the host could not be reached when the TLS handshake fails, and that an address in https:// of a server in plain HTTP fails so" $
      runExceptT (webCallApart "https://store.test/" (failingWith (InternalException (toException (HandshakeFailed (Error_Protocol "record exceeding maximum size" RecordOverflow))))))
        `shouldReturn` Left (HostUnreached "its TLS handshake failed (record exceeding maximum size). A server that takes plain HTTP fails this way when its address starts with https://")

    it "names the store and its address in the message of a host it could not reach" $
      callFailureMessage "https://store.test/" (HostUnreached "the connection timed out")
        `shouldBe` "The store at https://store.test/ could not be reached: the connection timed out"

    -- The request was sent, and a proxy can send the path of each network
    -- to a store of its own
    it "tells that the host was reached when the store does not answer in time" $
      runExceptT (webCallApart "http://store.test/" (failingWith ResponseTimeout))
        `shouldReturn` Left (CallFailed "The store at http://store.test/ could not be reached: it did not answer in time")

    -- http-client wraps more than the failures of TLS this way
    it "does not take any other failure inside the web client for a host it could not reach" $
      runExceptT (webCallApart "http://store.test/" (failingWith (InternalException (toException (ErrorCall "boom")))))
        `shouldReturn` Left (CallFailed "The store at http://store.test/ could not be reached: InternalException boom")

-- | The answers of the store, which hw reads from JSON: haskoin-store
-- answers in JSON alone.
answerSpec :: Spec
answerSpec =
  describe "An answer of the web store" $ do
    -- The store lists each raw transaction as a string of hex. This one
    -- is the first transaction of Bitcoin, mined on 3 January 2009.
    it "gives the raw transactions of a list of transactions in hex" $
      withServerAnswering
        [r|["01000000010000000000000000000000000000000000000000000000000000000000000000ffffffff4d04ffff001d0104455468652054696d65732030332f4a616e2f32303039204368616e63656c6c6f72206f6e206272696e6b206f66207365636f6e64206261696c6f757420666f722062616e6b73ffffffff0100f2052a01000000434104678afdb0fe5548271967f1a67130b7105cd6a828e03909a67962e0ea1f61deb649f6bc3f4cef38c4f35504e51ec112de5c384df7ba0b8d578a4c702b6bf11d5fac00000000"]|]
        $ \_ url -> do
          storeOn <- uncheckedWebStores (storesAt (cs url))
          runExceptT (map (txHashToHex . txHash) <$> storeRawTransactions (storeOn btc) [typedTxid "4a5e1e4baab89f3a32518a88c31bc87f618f76673e2cc77ab2127b7afdeda33b"])
            `shouldReturn` Right ["4a5e1e4baab89f3a32518a88c31bc87f618f76673e2cc77ab2127b7afdeda33b"]

    -- The best block is an object, and this server answers a list
    it "fails as an answer hw could not read when it is not the JSON of what was asked" $
      withServerAnswering "[]" $ \_ url -> do
        storeOn <- uncheckedWebStores (storesAt (cs url))
        failed <- runExceptT (storeBestBlock (storeOn btc))
        failed `shouldSatisfy` either (isPrefixOf ("The store at " <> url <> " gave an answer hw could not read: ")) (const False)

-- | The questions of the web store that its network cannot write
unwritableSpec :: Spec
unwritableSpec =
  describe "A question to the web store" $
    -- Bitcoin Cash has no SegWit, so it has no way to write this address
    -- in a request
    it "is refused, and nothing is sent, when it is about an address its network cannot write" $
      withServerCountingConnections "[]" $ \url opened -> do
        storeOn <- uncheckedWebStores (storesAt (cs url))
        refused <- runExceptT (storeAddressTxs (storeOn bch) segwitAddr 1)
        refused `shouldSatisfy` isLeft
        opened `shouldReturn` 0

-- | hw reads the header and the height of a block, never the list of its
-- transactions: a full block of Bitcoin lists thousands of them, some
-- 400 kB of an answer. With notx=true, haskoin-store lists the first
-- transaction of the block alone.
blockQuestionSpec :: Spec
blockQuestionSpec =
  describe "A question to the web store about blocks" $ do
    it "asks for the best block without the list of its transactions" $
      withServerNotingRequests "[]" $ \url asked -> do
        storeOn <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeBestBlock (storeOn btc))
        asked `shouldReturn` ["/block/best?notx=true"]

    it "asks for the blocks at some heights in one request, without the lists of their transactions" $
      withServerNotingRequests "[]" $ \url asked -> do
        storeOn <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeBlocksAtHeights (storeOn btc) [799902, 800002])
        -- A comma inside a parameter is written %2C in a request
        asked `shouldReturn` ["/block/heights?heights=799902%2C800002&notx=true"]

    it "asks for the latest blocks without the lists of their transactions" $
      withServerNotingRequests "[]" $ \url asked -> do
        storeOn <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeLatestBlocks (storeOn btc))
        asked `shouldReturn` ["/block/latest?notx=true"]

-- | The connections of a run of hw to the store: a sync asks a hundred
-- questions, and a connection opened for each would read the
-- certificates of the system and shake hands with the server each time
connectionsSpec :: Spec
connectionsSpec =
  describe "The connections of a run of hw to the web store" $
    -- The server answers that it knows none of the transactions asked.
    -- Two questions go to the store of Bitcoin, and one to that of
    -- Bitcoin Cash, at the same host.
    it "carry every request of the run over the one connection the first request opened" $
      withServerCountingConnections "[]" $ \url opened -> do
        storeOn <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeRawTransactions (storeOn btc) [fakeTxHash 1])
        _ <- runExceptT (storeRawTransactions (storeOn btc) [fakeTxHash 2])
        _ <- runExceptT (storeRawTransactions (storeOn bch) [fakeTxHash 3])
        opened `shouldReturn` 1

-- | A worker is a thread that asks the store one question at a time. With
-- a worker for each request allowed, and not for each question, a large
-- parallel-requests took all the memory of the computer on a wallet with
-- nothing to ask about (finding J-13 of the usability review of 0.10).
workersSpec :: Spec
workersSpec =
  describe "The workers that ask the store several questions at once" $ do
    it "are as many as the questions when more requests are allowed" $
      workersFor 100 3 `shouldBe` 3

    it "are as many as the requests allowed when there are more questions" $
      workersFor 2 10 `shouldBe` 2

    it "are one when there is nothing to ask" $
      workersFor 100 0 `shouldBe` 1

-- | The web address of a question to a store, made from the address of
-- the store in the configuration. Users type that address with a slash
-- at the end or without, and hw adds nothing to it but the question.
urlSpec :: Spec
urlSpec =
  describe "The web address of the store" $ do
    -- A haskoin-store serves its network at the root of its address
    it "puts the question right after the address of the store, with no name of a network" $
      resourceUrl "http://localhost:3000" "/block/best"
        `shouldBe` "http://localhost:3000/block/best"

    it "adds no second slash after an address that ends with one" $
      resourceUrl "http://localhost:3000/" "/block/best"
        `shouldBe` "http://localhost:3000/block/best"

    -- The public server has each store under the name of its network,
    -- which is then a part of the address of the store
    it "keeps the path of the address in front of the question" $
      resourceUrl "https://api.haskoin.com/btc/" "/block/best"
        `shouldBe` "https://api.haskoin.com/btc/block/best"

    -- The server answers that it knows none of the transactions asked. The
    -- host is its address with the slash at the end taken off.
    it "is reached with a host typed without a slash at the end" $
      withServerAnswering "[]" $ \_ url -> do
        let hostWithoutSlash = cs (init url)
        storeOn <- uncheckedWebStores (storesAt hostWithoutSlash)
        runExceptT (storeRawTransactions (storeOn btc) [fakeTxHash 1])
          `shouldReturn` Right []

-- | The health checks of the stores of several networks. sync and recover
-- go over every network, and no host serves them all.
healthSpec :: Spec
healthSpec = do
  describe "The health check of a store" $ do
    it "passes for a store that is up" $
      healthFailure up `shouldReturn` Nothing

    it "tells a store that is down, with its failure" $
      healthFailure (unhealthy up) `shouldReturn` Just (Unhealthy "The store is down")

    it "tells a network without a server apart from a store that is down" $
      healthFailure (withoutServer up) `shouldReturn` Just (NoServer "The network has no server")

    -- The configuration of a new hw names no server for a regtest chain
    it "of a network the configuration names no server for says so, with the command that sets one" $ do
      storeOn <- uncheckedWebStores def
      runExceptT (storeHealth (storeOn btcRegTest))
        `shouldReturn` Left (NoServer "The network btcreg has no server to ask about its chain. To set one, give the address of a haskoin-store of btcreg:\n  hw setconfig --host btcreg=URL")

    -- Nothing listens at port 1 of this computer, so the connection is
    -- refused
    it "of the web store tells a host hw could not reach apart from a store that is down" $ do
      storeOn <- uncheckedWebStores (storesAt "http://127.0.0.1:1/")
      runExceptT (storeHealth (storeOn btc))
        `shouldReturn` Left (Unreachable "http://127.0.0.1:1/" "the connection failed")

    it "of a server hw could not reach reads as the store at its address, and why" $
      healthMessage (Unreachable "http://127.0.0.1:1/" "the connection failed")
        `shouldBe` "The store at http://127.0.0.1:1/ could not be reached: the connection failed"

    -- The answer of a haskoin-store of version 2.0.0, with the figures of
    -- a store of the fourth test network of Bitcoin
    it "of the web store passes for the JSON of a store that is up" $
      withServerAnswering
        [r|{"blocks":{"blocks":160880,"diff":0,"headers":160880,"max":3,"ok":true},"last-block":{"age":335,"max":14400,"ok":true},"last-tx":{"age":1,"max":1800,"ok":true},"net":"btctest4","ok":true,"peers":{"count":5,"min":1,"ok":true},"pending-txs":{"count":0,"max":10000,"ok":true},"database":{"background-errors":0,"delayed-write-rate":0,"immutable-memtables":0,"live-data-bytes":11208732114,"ok":true,"pending-compaction-bytes":0,"running-compactions":0,"running-flushes":0,"size-bytes":11840220544,"text":"RocksDB writes at full speed. Its files hold 11.8 GB, 11.2 GB of them live data. Nothing waits to be compacted or flushed.","writes":"flowing"},"redis":{"ok":true,"text":"Redis answers."},"time":"2026-11-12 16:54:00 UTC","version":"2.0.0"}|]
        $ \_ url -> do
          storeOn <- uncheckedWebStores (storesAt (cs url))
          runExceptT (storeHealth (storeOn btcTest4)) `shouldReturn` Right ()

    -- The same store, just started: it has not yet read the mempool of
    -- its node, its one source
    it "of the web store refuses a store whose JSON says that it is still loading its mempool, with when to try again" $
      withServerAnswering
        [r|{"blocks":{"blocks":160880,"diff":0,"headers":160880,"max":3,"ok":true},"last-block":{"age":335,"max":14400,"ok":true},"last-tx":{"age":1,"max":1800,"ok":true},"net":"btctest4","ok":true,"peers":{"count":5,"min":1,"ok":true},"pending-txs":{"count":0,"max":10000,"ok":true},"database":{"background-errors":0,"delayed-write-rate":0,"immutable-memtables":0,"live-data-bytes":11208732114,"ok":true,"pending-compaction-bytes":0,"running-compactions":0,"running-flushes":0,"size-bytes":11840220544,"text":"RocksDB writes at full speed. Its files hold 11.8 GB, 11.2 GB of them live data. Nothing waits to be compacted or flushed.","writes":"flowing"},"redis":{"ok":true,"text":"Redis answers."},"mempool":{"sources":1,"dirty":false,"known":0,"held":0,"sync":"syncing","text":"The store has 1 source to read a whole mempool from again, which it does when it may have missed a transaction. Its mempool is still syncing: it has not yet taken in all that its nodes have, and shows fewer unconfirmed transactions than its node until it has."},"time":"2026-11-12 16:54:00 UTC","version":"2.0.0"}|]
        $ \_ url -> do
          storeOn <- uncheckedWebStores (storesAt (cs url))
          runExceptT (storeHealth (storeOn btcTest4))
            `shouldReturn` Left (Unhealthy ("The store at " <> url <> " is still loading its unconfirmed transactions. Try again in a few minutes"))

    -- The addresses of btctest and of btctest4 are the same, so this
    -- store would answer about the addresses of a wallet on btctest
    it "of the web store refuses a store that says it serves another network than the one asked" $
      withServerAnswering
        [r|{"blocks":{"blocks":160880,"diff":0,"headers":160880,"max":3,"ok":true},"last-block":{"age":335,"max":14400,"ok":true},"last-tx":{"age":1,"max":1800,"ok":true},"net":"btctest4","ok":true,"peers":{"count":5,"min":1,"ok":true},"pending-txs":{"count":0,"max":10000,"ok":true},"time":"2026-11-12 16:54:00 UTC","version":"2.0.0"}|]
        $ \_ url -> do
          storeOn <- uncheckedWebStores (storesAt (cs url))
          runExceptT (storeHealth (storeOn btcTestnet3))
            `shouldReturn` Left (Unhealthy ("The store at " <> url <> " serves btctest4, not btctest. Check the key host-btctest of the configuration file"))

    -- What the public server answers for a network it does not have, and
    -- what an address with a wrong path gets
    it "of the web store tells an address that answers 404 as one without a store, with the key to check and the way to go without a server" $
      withServerRefusing 404 [r|{"error":"Not Found"}|] $ \url -> do
        storeOn <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn btc))
          `shouldReturn` Left (Unhealthy ("There is no haskoin-store at " <> url <> ": the server answered its health check with 404 Not Found. Check the key host-btc of the configuration file. To leave btc without a server:\n  hw setconfig --host btc=none"))

    -- The same store without a peer, where it needs one
    it "of the web store tells a store whose JSON reports that it is not well" $
      withServerAnswering
        [r|{"blocks":{"blocks":160880,"diff":0,"headers":160880,"max":3,"ok":true},"last-block":{"age":335,"max":14400,"ok":true},"last-tx":{"age":1,"max":1800,"ok":true},"net":"btctest4","ok":false,"peers":{"count":0,"min":1,"ok":false},"pending-txs":{"count":0,"max":10000,"ok":true},"database":{"background-errors":0,"delayed-write-rate":0,"immutable-memtables":0,"live-data-bytes":11208732114,"ok":true,"pending-compaction-bytes":0,"running-compactions":0,"running-flushes":0,"size-bytes":11840220544,"text":"RocksDB writes at full speed. Its files hold 11.8 GB, 11.2 GB of them live data. Nothing waits to be compacted or flushed.","writes":"flowing"},"redis":{"ok":true,"text":"Redis answers."},"time":"2026-11-12 16:54:00 UTC","version":"2.0.0"}|]
        $ \_ url -> do
          storeOn <- uncheckedWebStores (storesAt (cs url))
          runExceptT (storeHealth (storeOn btcTest4)) `shouldReturn` Left (Unhealthy ("The store at " <> url <> " says it is not healthy: it has no peer"))

    -- The same store, with a time that is none. haskoin-store-data
    -- refuses the answer when it reads it.
    it "of the web store tells a store whose health check has a time it cannot read as down, without a crash" $
      withServerAnswering
        [r|{"blocks":{"blocks":160880,"diff":0,"headers":160880,"max":3,"ok":true},"last-block":{"age":335,"max":14400,"ok":true},"last-tx":{"age":1,"max":1800,"ok":true},"net":"btctest4","ok":true,"peers":{"count":5,"min":1,"ok":true},"pending-txs":{"count":0,"max":10000,"ok":true},"database":{"background-errors":0,"delayed-write-rate":0,"immutable-memtables":0,"live-data-bytes":11208732114,"ok":true,"pending-compaction-bytes":0,"running-compactions":0,"running-flushes":0,"size-bytes":11840220544,"text":"RocksDB writes at full speed. Its files hold 11.8 GB, 11.2 GB of them live data. Nothing waits to be compacted or flushed.","writes":"flowing"},"redis":{"ok":true,"text":"Redis answers."},"time":"soon","version":"2.0.0"}|]
        $ \_ url -> do
          storeOn <- uncheckedWebStores (storesAt (cs url))
          failed <- runExceptT (storeHealth (storeOn btcTest4))
          failed `shouldSatisfy` \answer -> case answer of
            Left (Unhealthy message) -> ("The store at " <> url <> " gave an answer hw could not read: ") `isPrefixOf` message
            _ -> False

    -- A command on one network stops there, whichever way its store fails
    it "fails a command on one network with the message of either failure" $ do
      runExceptT (checkHealth up) `shouldReturn` Right ()
      runExceptT (checkHealth (unhealthy up)) `shouldReturn` Left "The store is down"
      runExceptT (checkHealth (withoutServer up)) `shouldReturn` Left "The network has no server"

    it "fails every question about a network the configuration names no server for, with the command that sets one" $ do
      storeOn <- uncheckedWebStores def
      runExceptT (storeBestBlock (storeOn btcRegTest))
        `shouldReturn` Left "The network btcreg has no server to ask about its chain. To set one, give the address of a haskoin-store of btcreg:\n  hw setconfig --host btcreg=URL"

  describe "The message of a store that says it is not well" $ do
    -- What a store reports of its checks: its index against its
    -- headers, the age of its last block and of its last transaction,
    -- the transactions waiting, its peers, its Redis server, which
    -- answers here, and its database, which takes writes here. And what
    -- is no check: how it stands with the mempool of its nodes. Here it
    -- has one source to read a whole mempool from, has read it whole and
    -- has missed nothing. It has no warning for its operator.
    let report index block tx waiting peers =
          Store.HealthCheck index block tx waiting peers "btc" "2.0.0" 1700000000 (Just True) (Just (database Store.WritesFlowing)) (Just (Store.MempoolHealth 1 False 0 0 Store.MempoolSynced)) []
        -- The database of a store whose writes are in this state, with
        -- 11.8 GB of files and nothing else in hand
        database writes = Store.DatabaseHealth writes 0 0 0 0 0 11840220544 11208732114 0
        -- Each check as a store that is well reports it: its index at its
        -- headers, a block and a transaction a minute ago, nothing
        -- waiting, and eight peers
        atHeaders = Store.BlockHealth 800000 800000 3
        blockNow = Store.TimeHealth 60 14400
        txNow = Store.TimeHealth 60 1800
        noneWaiting = Store.MaxHealth 0 10000
        eightPeers = Store.CountHealth 8 1
        said = unhealthyStore "https://api.haskoin.com/"

    it "says that the store has no peer" $
      said (report atHeaders blockNow txNow noneWaiting (Store.CountHealth 0 1))
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it has no peer"

    it "says how many peers the store has when it needs more" $
      said (report atHeaders blockNow txNow noneWaiting (Store.CountHealth 1 2))
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it has 1 peer and needs 2"

    -- 800006 headers - 800000 blocks = 6
    it "says how far the index of the store is behind its headers" $
      said (report (Store.BlockHealth 800006 800000 3) blockNow txNow noneWaiting eightPeers)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its index is 6 blocks behind the chain it knows"

    -- 18000 seconds are 5 hours, and 14400 are 4
    it "says how old the last block is, and what the store allows" $
      said (report atHeaders (Store.TimeHealth 18000 14400) txNow noneWaiting eightPeers)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its last block is 5 hours old, and it allows 4 hours"

    it "says that the Redis server of the store does not answer" $
      said (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.redis = Just False}
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its Redis server does not answer"

    it "says that the database of the store takes no writes" $
      said (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.database = Just (database Store.WritesStopped)}
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its database takes no writes, so it imports nothing"

    it "counts a store whose Redis server does not answer as not well, since it answers no other request" $
      storeIsWell (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.redis = Just False} `shouldBe` False

    it "counts a store whose database writes slowly as well" $
      storeIsWell (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.database = Just (database Store.WritesDelayed)} `shouldBe` True

    -- The store has nothing to read a whole mempool from again, may have
    -- missed transactions, and has 3 on their way, 1 of them held. It
    -- still answers every request.
    it "counts as well a store that has no source for the mempool of its nodes and may have missed transactions" $
      storeIsWell (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.mempool = Just (Store.MempoolHealth 0 True 3 1 Store.MempoolUnknown)} `shouldBe` True

    -- The one reason is the peer: the mempool is no check
    it "gives no reason about the mempool of a store that is not well" $
      said (report atHeaders blockNow txNow noneWaiting (Store.CountHealth 0 1)) {Store.mempool = Just (Store.MempoolHealth 0 True 3 1 Store.MempoolUnknown)}
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it has no peer"

    -- 2400 seconds are 40 minutes, and the store allows 1800, 30 minutes.
    -- A store that has every block answers every request rightly.
    it "counts as well a store whose last transaction is older than it allows" $
      storeIsWell (report atHeaders blockNow (Store.TimeHealth 2400 1800) noneWaiting eightPeers) `shouldBe` True

    -- 12000 transactions wait, and the store allows 10000
    it "counts as well a store with more transactions waiting to be indexed than it allows" $
      storeIsWell (report atHeaders blockNow txNow (Store.MaxHealth 12000 10000) eightPeers) `shouldBe` True

    -- The one reason is the peer: the checks of transactions decide nothing
    it "gives no reason about the transactions of a store that is not well" $
      said (report atHeaders blockNow (Store.TimeHealth 2400 1800) (Store.MaxHealth 12000 10000) (Store.CountHealth 0 1))
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it has no peer"

    -- A warning is for the operator, and decides nothing
    it "counts as well a store that has a warning for its operator" $
      storeIsWell (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.warnings = ["It has the RPC of its node and not its ZeroMQ socket"]} `shouldBe` True

    it "gives every reason when the store fails several checks" $
      said (report (Store.BlockHealth 800006 800000 3) blockNow txNow noneWaiting (Store.CountHealth 0 1))
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its index is 6 blocks behind the chain it knows, and it has no peer"

    -- A store returns fewer unconfirmed transactions than its nodes have
    -- until it has read the mempool of each of them. hw waits for it.
    describe "and a store that is still loading the mempool of its nodes" $ do
      -- One source, nothing missed, nothing on its way, and not read yet
      let mempoolIn state = Just (Store.MempoolHealth 1 False 0 0 state)
          refusal = storeRefusal "https://api.haskoin.com/"

      it "refuses a healthy store whose mempool is still loading, and says to try again in a few minutes" $
        refusal (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.mempool = mempoolIn Store.MempoolSyncing}
          `shouldBe` Just "The store at https://api.haskoin.com/ is still loading its unconfirmed transactions. Try again in a few minutes"

      it "takes a healthy store that has the mempool of its nodes" $
        refusal (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.mempool = mempoolIn Store.MempoolSynced}
          `shouldBe` Nothing

      -- Such a store has no node of its operator to read a whole mempool
      -- from, and stays so for as long as it runs
      it "takes a healthy store that cannot tell how its mempool stands" $
        refusal (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.mempool = Just (Store.MempoolHealth 0 False 0 0 Store.MempoolUnknown)}
          `shouldBe` Nothing

      it "takes a healthy store whose report says nothing of its mempool" $
        refusal (report atHeaders blockNow txNow noneWaiting eightPeers) {Store.mempool = Nothing}
          `shouldBe` Nothing

      -- What to wait for is the peer: the mempool comes after it
      it "gives only the reasons of a store that is not well and is still loading its mempool" $
        refusal (report atHeaders blockNow txNow noneWaiting (Store.CountHealth 0 1)) {Store.mempool = mempoolIn Store.MempoolSyncing}
          `shouldBe` Just "The store at https://api.haskoin.com/ says it is not healthy: it has no peer"

  describe "The health checks of the stores of several networks" $ do
    -- btc is up, btctest has no server, and the store of bch is down
    it "sort each network: those to work on, those without a server, and those whose store is down with its failure" $
      servedNetworks oneServer mixed [btc, btcTestnet3, bch]
        `shouldReturn` Served {servedUp = [btc], servedNot = [btcTestnet3], servedDown = [(bch, "The store is down")]}

    -- The store of btctest would have answered that it is up
    it "name every network at a server hw could not reach as down for the same reason, each at its own address, the ones after it too" $
      servedNetworks oneServer hostGoneAtBch [btc, bch, btcTestnet3]
        `shouldReturn` Served
          { servedUp = [btc],
            servedNot = [],
            servedDown =
              [ (bch, "The store at https://api.haskoin.com/bch/ could not be reached: the connection timed out"),
                (btcTestnet3, "The store at https://api.haskoin.com/btctest/ could not be reached: the connection timed out")
              ]
          }

    it "ask no store of the networks after it at a server hw could not reach" $ do
      asked <- newIORef []
      let noting net = (hostGoneAtBch net) {storeHealth = liftIO (modifyIORef asked (<> [net])) >> storeHealth (hostGoneAtBch net)}
      _ <- servedNetworks oneServer noting [btc, bch, btcTestnet3, btcRegTest]
      readIORef asked `shouldReturn` [btc, bch]

    -- The store of btcreg is at a server of its own, which may be up
    it "still ask the store of a network at another server than the one hw could not reach" $
      servedNetworks regtestApart hostGoneAtBch [btc, bch, btcTestnet3, btcRegTest]
        `shouldReturn` Served
          { servedUp = [btc, btcRegTest],
            servedNot = [],
            servedDown =
              [ (bch, "The store at https://api.haskoin.com/bch/ could not be reached: the connection timed out"),
                (btcTestnet3, "The store at https://api.haskoin.com/btctest/ could not be reached: the connection timed out")
              ]
          }

    -- The server was reached, and a proxy can send each network to a
    -- store of its own
    it "go on after a store that answers that it is down" $
      servedNetworks oneServer mixed [bch, btc]
        `shouldReturn` Served {servedUp = [btc], servedNot = [], servedDown = [(bch, "The store is down")]}

    it "keep the networks of each group in the order asked" $
      servedNetworks oneServer (const up) [bch, btcTestnet3, btc]
        `shouldReturn` Served {servedUp = [bch, btcTestnet3, btc], servedNot = [], servedDown = []}

    it "let a command go on when one network at least can be worked on" $ do
      served <- servedNetworks oneServer mixed [btc, btcTestnet3, bch]
      requireSomeNetwork served `shouldBe` Right ()

    -- Nothing to work on, and a store that is there fails: its failure
    -- is what the user must see
    it "stop a command with the failure of the first store that is down, when no network can be worked on" $ do
      served <- servedNetworks oneServer mixed [btcTestnet3, bch]
      requireSomeNetwork served `shouldBe` Left "The store is down"

    it "stop a command when none of the networks asked for has a server, naming them and the command that sets one" $ do
      served <- servedNetworks (const Nothing) (const (withoutServer up)) [btcRegTest, bchRegTest]
      requireSomeNetwork served
        `shouldBe` Left "None of the networks btcreg and bchreg has a server to ask about its chain. To set one, give the address of a haskoin-store of the network:\n  hw setconfig --host NETWORK=URL"

    it "stop a command on one network without a server with the command that sets the server of that network" $ do
      served <- servedNetworks (const Nothing) (const (withoutServer up)) [btcRegTest]
      requireSomeNetwork served
        `shouldBe` Left "The network btcreg has no server to ask about its chain. To set one, give the address of a haskoin-store of btcreg:\n  hw setconfig --host btcreg=URL"

  describe "The server of the address of a store" $ do
    -- Two stores at one server fail the same way when it cannot be reached
    it "is its scheme, its name and its port, without the path" $
      serverOf "https://api.haskoin.com/btc/" `shouldBe` "https://api.haskoin.com"

    it "is the whole of an address without a path" $
      serverOf "http://localhost:3000" `shouldBe` "http://localhost:3000"

    it "is the same for the stores of two networks at the public server" $
      (serverOf <$> ["https://api.haskoin.com/btc/", "https://api.haskoin.com/bch/"]) `shouldBe` ["https://api.haskoin.com", "https://api.haskoin.com"]

    it "differs for two stores at two ports of one computer" $
      (serverOf <$> ["http://localhost:3001/", "http://localhost:3002/"]) `shouldBe` ["http://localhost:3001", "http://localhost:3002"]
  where
    up = toStore emptyStore
    -- Every network is at the one server, under its name, as at the
    -- public server
    oneServer :: Network -> Maybe Text
    oneServer net
      | net == btc = Just "https://api.haskoin.com/btc/"
      | net == bch = Just "https://api.haskoin.com/bch/"
      | net == btcTestnet3 = Just "https://api.haskoin.com/btctest/"
      | otherwise = Just "https://api.haskoin.com/btcreg/"
    -- The same, but for btcreg, which is at a server of its own
    regtestApart :: Network -> Maybe Text
    regtestApart net
      | net == btcRegTest = Just "http://localhost:3000/"
      | otherwise = oneServer net
    mixed :: Network -> Store
    mixed net
      | net == btc = up
      | net == bch = unhealthy up
      | otherwise = withoutServer up
    -- Every store is up, but hw cannot reach the host when it asks about bch
    hostGoneAtBch :: Network -> Store
    hostGoneAtBch net
      | net == bch = unreachableHost up
      | otherwise = up

-- | A command over several networks goes on with the others when the
-- store of one fails, and stops at any other failure: it tells the two
-- apart
failureSpec :: Spec
failureSpec =
  describe "A failure during the work on a store" $ do
    let down = (toStore emptyStore) {storeBestBlock = throwError "The store at http://store.test/ could not be reached: the connection failed"}
        bestBlock store = fromStore (storeBestBlock store)

    it "is given apart when it is a question the store did not answer" $
      runExceptT (storeFailureApart down (fmap (const ()) . bestBlock))
        `shouldReturn` Right (Left "The store at http://store.test/ could not be reached: the connection failed")

    it "is given apart when it is an answer hw refused" $
      runExceptT (storeFailureApart (toStore emptyStore) (\store -> refusedAnswer store (Left "The store counts 2 coins for the addresses to update but listed 1" :: Either String ())))
        `shouldReturn` Right (Left "The store counts 2 coins for the addresses to update but listed 1")

    -- The user answered no to the question of a scan
    it "fails the work when it is not the store's" $
      runExceptT (storeFailureApart (toStore emptyStore) (\_ -> throwError "The scan stopped there." :: ExceptT String IO ()))
        `shouldReturn` Left "The scan stopped there."

    -- The store failed first, and the work went on to fail otherwise
    it "fails the work when it ends on a failure that is not the store's, though the store failed before" $
      runExceptT (storeFailureApart down (\store -> (fmap (const ()) (bestBlock store) `catchError` \_ -> return ()) >> throwError "The scan stopped there." :: ExceptT String IO ()))
        `shouldReturn` Left "The scan stopped there."

    it "gives the answer of the work when nothing failed" $
      runExceptT (storeFailureApart (toStore emptyStore) (\_ -> return (2 :: Int)))
        `shouldReturn` (Right (Right 2) :: Either String (Either String Int))

-- | Sending a transaction: only the store listing it afterwards tells that
-- the network took it. The store also says when it did not publish one.
broadcastSpec :: Spec
broadcastSpec = do
  describe "A transaction the web store did not publish" $ do
    let tx = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 20000)]
        published :: String -> IO (Either PublishFailure ())
        published url = do
          storeOn <- uncheckedWebStores (storesAt (cs url))
          runExceptT (storePublish (storeOn btc) tx)

    -- The store checked the transaction itself, and says what is wrong
    it "is told with the reason of a store that refuses it" $
      withServerRefusing 400 [r|{"error":"user-error","message":"The transaction spends an output that this server does not know: 0000000000000000000000000000000000000000000000000000000000000001:0"}|] $ \url ->
        published url
          `shouldReturn` Left (NotPublished ("The store at " <> url <> " refused the transaction: The transaction spends an output that this server does not know: 0000000000000000000000000000000000000000000000000000000000000001:0"))

    it "is told as not handed over when the store reached no node" $
      withServerRefusing 500 [r|{"error":"server-error","message":"Server error"}|] $ \url ->
        published url `shouldReturn` Left (NotPublished ("The store at " <> url <> " could not hand the transaction to a node"))

    -- The error page of a proxy is no answer of the store about the
    -- transaction
    it "is a failure of the store when the answer is no error of a store" $
      withServerRefusing 502 "<html><body><h1>502 Bad Gateway</h1></body></html>" $ \url ->
        published url `shouldReturn` Left (PublishFailed ("The store at " <> url <> " answered with an error hw could not read: HTTP 502. The server behind this address is down or too busy: try again later."))

    -- The answer of a store names the transaction it took. Another id
    -- is no answer about the transaction that hw handed over.
    it "is a failure of the store when the store answers with the id of another transaction" $
      withServerAnswering [r|{"txid":"0000000000000000000000000000000000000000000000000000000000000009"}|] $ \_ url ->
        published url
          `shouldReturn` Left (PublishFailed "The store returned the wrong transaction id: 0000000000000000000000000000000000000000000000000000000000000009")

  describe "A transaction handed to the network" $ do
    let tx = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 20000)]
        -- A store that lists the transactions given, whatever it is asked
        listing listed = (toStore emptyStore) {storeTransactions = \_ -> return listed}
    it "is listed once the store lists it" $
      runExceptT (broadcastWith 0 1 (listing [storeTx (txHash tx) (Store.MemRef 0) [] [] 0]) tx) `shouldReturn` Right Listed
    -- A transaction replaced or dropped stays in the store, marked deleted
    it "is not listed while the store lists it as deleted, which is an answer and no failure" $
      runExceptT (broadcastWith 0 1 (listing [replaced (storeTx (txHash tx) (Store.MemRef 0) [] [] 0)]) tx)
        `shouldReturn` Right (NotListed "The transaction was handed to the network but the store has not seen it after 10 seconds")
    -- The pause is an hour, and the test allows a second: a pause
    -- before the first ask would outlast it
    it "is listed at once when the store lists it at once, before any pause" $
      timeout 1000000 (runExceptT (broadcastWith 3600000000 3 (listing [storeTx (txHash tx) (Store.MemRef 0) [] [] 0]) tx))
        `shouldReturn` Just (Right Listed)
    -- The store never lists it. Three asks have two pauses between
    -- them: 2 x 20 ms = 40 ms.
    it "is asked for again only after a pause: three asks 20 ms apart take 40 ms at least" $ do
      started <- getCurrentTime
      runExceptT (broadcastWith 20000 3 (listing []) tx)
        `shouldReturn` Right (NotListed "The transaction was handed to the network but the store has not seen it after 10 seconds")
      ended <- getCurrentTime
      (diffUTCTime ended started >= 0.04) `shouldBe` True
    -- The store took the transaction, so the network may have it: a
    -- store that fails afterwards does not make the sending a failure
    it "is not listed, with the failure of the store, when the store fails after it took the transaction" $
      runExceptT (broadcastWith 0 1 ((toStore emptyStore) {storeTransactions = \_ -> throwError "The store at http://store.test/ could not be reached: the connection failed"}) tx)
        `shouldReturn` Right (NotListed "The transaction was handed to the network, and the store then failed before it said whether it has seen it. The store at http://store.test/ could not be reached: the connection failed")
    it "fails when the store did not take the transaction" $
      runExceptT (broadcastWith 0 1 ((toStore emptyStore) {storePublish = \_ -> throwError (NotPublished "The store at http://store.test/ refused the transaction: The fee is too low")}) tx)
        `shouldReturn` Left "The store at http://store.test/ refused the transaction: The fee is too low"

  describe "Two transactions handed to a store that lists the first one alone" $ do
    let first = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 20000)]
        second = spendingTx [(fakeTxHash 2, 0)] [(otherAddr 0, 30000)]
        store = (toStore emptyStore) {storeTransactions = \_ -> return [storeTx (txHash first) (Store.MemRef 0) [] [] 0]}
    it "are told apart: the first is listed, and the second is not" $
      runExceptT (listedWithin 0 2 store [txHash first, txHash second]) `shouldReturn` Right [txHash first]

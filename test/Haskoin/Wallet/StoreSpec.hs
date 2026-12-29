{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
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

import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Lazy as BL
import Data.Bytewise.Json (object, toJSON)
import qualified Data.Bytewise.Json as Json
import Data.Default (def)
import Data.IORef (atomicModifyIORef', modifyIORef, newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (diffUTCTime, getCurrentTime)
import Haskoin (Net (..), bch, bchRegTest, btc, btcRegTest, btcTest4, txHash, txHashToHex)
import Haskoin.Store.Api.Client (StoreFailure)
import Haskoin.Store.Api.Errors (ApiError (..))
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Failure (Failure, ServerReason (..), failureBecause, failureSaying, failureText, serverFailure)
import qualified Haskoin.Wallet.Failure as Reason (Reason (..))
import Haskoin.Wallet.HwTestUtils (withServerAnswering, withServerClosingIdle, withServerCountingConnections, withServerNotingRequests, withServerNotingSending, withServerRedirecting, withServerRefusing)
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.Store
import Haskoin.Wallet.TestUtils
  ( blockAt,
    blocksWell,
    blocksWith,
    emptyStore,
    fakeBlockHash,
    fakeTxHash,
    fleetWell,
    fleetWith,
    generationReport,
    healthAnswer,
    indexerReport,
    mempoolWell,
    mempoolWith,
    nodeWell,
    nodeWith,
    otherAddr,
    replaced,
    sameStores,
    spendingTx,
    storeAmong,
    storeReport,
    storeTx,
    storesAt,
    toStore,
    typedTxid,
    unhealthy,
    unreachableHost,
    wellReport,
    withoutServer,
  )
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Network.HTTP.Types.Status (status200, status400, status500)
import System.Timeout (timeout)
import Test.Hspec
import Text.RawString.QQ (r)
import qualified Warpy.Error as Warpy

-- | A failure of the client of Haskoin Store, at http://store.test/, as
-- the message of hw
called :: StoreFailure -> String
called = callFailureMessage "http://store.test/" . callFailure "http://store.test/"

-- | The text warpy gives for a failure of a call, after the system or
-- the HTTP library
resetByPeer, refusedByHost :: Text
resetByPeer = "InternalException Network.Socket.recvBuf: resource vanished (Connection reset by peer)"
refusedByHost = "Network.Socket.connect: <socket: 12>: does not exist (Connection refused)"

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

    -- Every question of a store but the sending of a transaction, which
    -- the next test asks. The store underneath answers each of them.
    it "answers no question when it fails its health check: each one fails with the message of the check" $ do
      answers <- newHealthAnswers
      let store = checkedOnce answers btc (unhealthy up)
          failure :: ExceptT Failure IO a -> IO (Either Failure ())
          failure question = (() <$) <$> runExceptT question
      failures <-
        sequence
          [ failure (storeBestBlock store),
            failure (storeBlocksAtHeights store [800002]),
            failure (storeLatestBlocks store),
            failure (storeBlockTransactions store (fakeBlockHash 1)),
            failure (storeBalances store [otherAddr 0]),
            failure (storeAddressTxs store (otherAddr 0) 10),
            failure (transactionsOf store [fakeTxHash 1]),
            failure (storeUnspents store [otherAddr 0]),
            failure (storeRawTransactions store [fakeTxHash 1])
          ]
      failures `shouldBe` replicate 9 (Left (serverFailure (AnyNetwork btc) (Just ServerNotReady) "The store is down"))

    it "is handed no transaction when it fails its health check" $ do
      handed <- newIORef (0 :: Int)
      answers <- newHealthAnswers
      let store = checkedOnce answers btc (unhealthy up) {storePublish = \_ -> liftIO (modifyIORef handed (+ 1))}
      runExceptT (storePublish store (spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 1000)]))
        `shouldReturn` Left (PublishFailed (serverFailure (AnyNetwork btc) (Just ServerNotReady) "The store is down"))
      readIORef handed `shouldReturn` 0

    it "keeps the failure of its health check for the run, and does not ask again" $ do
      asked <- newIORef (0 :: Int)
      answers <- newHealthAnswers
      let store = checkedOnce answers btc up {storeHealth = liftIO (modifyIORef asked (+ 1)) >> throwError (Unhealthy (Just ServerNotReady) "The store is down")}
      runExceptT (storeHealth store) `shouldReturn` Left (Unhealthy (Just ServerNotReady) "The store is down")
      runExceptT (storeHealth store) `shouldReturn` Left (Unhealthy (Just ServerNotReady) "The store is down")
      readIORef asked `shouldReturn` 1

    -- What a sync asks before it marks a transaction dead: the store may
    -- have said too early that it lacked nothing
    it "is asked for a new report each time that a sync asks again, not given the answer of the first check" $ do
      asked <- newIORef (0 :: Int)
      answers <- newHealthAnswers
      let store = checkedOnce answers btc up {storeHealthAgain = counted asked}
      _ <- runExceptT (storeHealth store)
      _ <- runExceptT (storeHealthAgain store)
      _ <- runExceptT (storeHealthAgain store)
      readIORef asked `shouldReturn` 2

    it "is not asked again when it failed the first check, which fails the later ones too" $ do
      asked <- newIORef (0 :: Int)
      answers <- newHealthAnswers
      let store = checkedOnce answers btc (unhealthy up) {storeHealthAgain = counted asked}
      runExceptT (storeHealthAgain store) `shouldReturn` Left (Unhealthy (Just ServerNotReady) "The store is down")
      readIORef asked `shouldReturn` 0

    -- The stores of a run share the answers, by network
    it "answers on a network whose store is up when the store of another network is down" $ do
      answers <- newHealthAnswers
      let onBtc = checkedOnce answers btc (unhealthy up)
          onBch = checkedOnce answers bch up
      (() <$) <$> runExceptT (storeBestBlock onBtc) `shouldReturn` Left (serverFailure (AnyNetwork btc) (Just ServerNotReady) "The store is down")
      (() <$) <$> runExceptT (storeBestBlock onBch) `shouldReturn` Right ()
  where
    up = toStore emptyStore

    counted asked = MempoolGeneration [] <$ liftIO (modifyIORef asked (+ 1))

-- | A reading that misses nothing: 'readSteadily', over a store that
-- answers its health checks with the generations given, in turn, or fails
steadySpec :: Spec
steadySpec = do
  describe "A reading of the store that must miss nothing" $ do
    let word = MempoolGeneration . (: [])
        -- The store, with the answers to its next checks, noting each
        -- check and each reading in the order they come
        saying told answers =
          (toStore emptyStore :: Store 'Btc)
            { storeHealthAgain = do
                liftIO $ modifyIORef told (<> ["health" :: String])
                next <- liftIO $ atomicModifyIORef' answers (\list -> (drop 1 list, take 1 list))
                case next of
                  [answer] -> either (throwError . Unhealthy Nothing) return answer
                  _ -> throwError (Unhealthy Nothing "asked too often")
            }
        reading given = do
          told <- newIORef []
          answers <- newIORef given
          got <- runExceptT $ readSteadily (saying told answers) ('x' <$ liftIO (modifyIORef told (<> ["reading"])))
          (,) got <$> readIORef told

    it "comes between two health checks, and holds when both name one generation" $
      reading [Right (word "a"), Right (word "a")] `shouldReturn` (Right 'x', ["health", "reading", "health"])

    it "holds when neither check names a generation, as those of the indexer, which has no fleet" $
      reading [Right (MempoolGeneration []), Right (MempoolGeneration [])]
        `shouldReturn` (Right 'x', ["health", "reading", "health"])

    it "is refused when the generation changed" $
      reading [Right (word "a"), Right (word "b")]
        `shouldReturn` ( Left
                           "The store lost some of its unconfirmed transactions while hw read them. \
                           \Try again in a few minutes",
                         ["health", "reading", "health"]
                       )

    it "is refused when the second check fails, with the failure of the check" $
      reading [Right (word "a"), Left "The store is loading"]
        `shouldReturn` (Left "The store is loading", ["health", "reading", "health"])

    it "is not made when the first check fails" $
      reading [Left "The store is loading"]
        `shouldReturn` (Left "The store is loading", ["health"])

  describe "The generation of the mempool of a store" $ do
    it "is the word of its fleet" $
      mempoolGeneration "http://localhost/" (generationReport (Just "8ae9ea7f20661c42") "btc") `shouldBe` Right (MempoolGeneration ["8ae9ea7f20661c42"])

    it "is empty for a server without a fleet" $
      mempoolGeneration "http://localhost/" (indexerReport [] 0 (Just 800000) Nothing) `shouldBe` Right (MempoolGeneration [])

    it "is refused when the store has a fleet and gives no word" $
      mempoolGeneration "http://localhost/" (generationReport Nothing "btc")
        `shouldBe` Left "The store at http://localhost/ does not say whether it lost unconfirmed transactions, so hw cannot tell whether a transaction is gone. Try again in a few minutes. If it goes on, that store needs an upgrade"

spec :: Spec
spec = do
  steadySpec
  callSpec
  urlSpec
  reachedSpec
  answerSpec
  blockQuestionSpec
  connectionsSpec
  workersSpec
  batchSpec
  healthSpec
  checkedOnceSpec
  failureSpec
  broadcastSpec

callSpec :: Spec
callSpec =
  describe "A failure of a call to the store" $ do
    it "is the error the store answered, naming the store" $
      called (Warpy.Refused status500 (ApiExcept Store.ServerError))
        `shouldBe` "The store at http://store.test/ answered with an error: ServerError"

    -- The error page of a proxy in front of a store that is down: it is
    -- not the JSON of an error of haskoin-store
    it "gives the HTTP status of an error it could not read" $
      called (Warpy.Unexpected status500 "<html>")
        `shouldBe` "The store at http://store.test/ answered with an error hw could not read: HTTP 500"

    -- 502, 503 and 504 are what a proxy answers for a server that is
    -- down, overloaded or too slow. The user is not at fault, and can
    -- only wait.
    it "says that the server is down or too busy, and to try again later, for the statuses 502, 503 and 504" $
      forM_ [502, 503, 504] $ \status ->
        called (Warpy.Unexpected (toEnum status) "<html>")
          `shouldBe` ("The store at http://store.test/ answered with an error hw could not read: HTTP " <> show status <> ". The server behind this address is down or too busy: try again later.")

    it "says that the server limits the requests, and to wait, for the status 429" $
      called (Warpy.Unexpected (toEnum 429) "")
        `shouldBe` "The store at http://store.test/ answered with an error hw could not read: HTTP 429. The server limits the number of requests: wait, then try again."

    it "is an answer hw could not read when it is not the JSON of what was asked" $
      called (Warpy.Undecodable status200 "expected an object")
        `shouldBe` "The store at http://store.test/ gave an answer hw could not read: \"expected an object\""

    -- The reader repeats the value of the store that it could not read
    it "writes out a line break of an answer it could not read, between quotes" $
      called (Warpy.Undecodable status200 "Not a time: x\nSynced portfolio0 on btc")
        `shouldBe` "The store at http://store.test/ gave an answer hw could not read: \"Not a time: x\\nSynced portfolio0 on btc\""

    it "writes out a line break of an error that the store answered, between quotes" $
      called (Warpy.Refused status400 (ApiExcept (Store.StringError "Bad\nGateway")))
        `shouldBe` "The store at http://store.test/ answered with an error: StringError \"Bad\\nGateway\""

    -- hw never asks by the short number that this error is about, and the
    -- list of the error has no bound
    it "names an error with a list of transactions by the count of the transactions, without their ids" $
      called (Warpy.Refused (toEnum 409) (ApiExcept (Store.TxIndexConflict (fakeTxHash <$> [1 .. 60]))))
        `shouldBe` "The store at http://store.test/ answered with an error: TxIndexConflict (60 transactions)"

    it "says that the store gave an answer hw could not read when its answer does not start with an HTTP status, without its words" $
      called (Warpy.Unanswered "InvalidStatusLine \"Sent, txid 00\"")
        `shouldBe` "The store at http://store.test/ gave an answer hw could not read: it does not follow HTTP (InvalidStatusLine)"

    -- A failure of the HTTP library that hw does not put in words, with
    -- the two lengths it holds
    it "names a failure of the HTTP library that it does not put in words by its name alone" $
      called (Warpy.Unanswered "WrongRequestBodyStreamSize 10 20")
        `shouldBe` "The store at http://store.test/ could not be reached: WrongRequestBodyStreamSize"

    it "says that the connection to the store failed" $
      called (Warpy.Unreachable refusedByHost)
        `shouldBe` "The store at http://store.test/ could not be reached: the connection failed"

    it "says when the connection to the store took too long" $
      called (Warpy.Unreachable "the connection took longer than the bound on the call")
        `shouldBe` "The store at http://store.test/ could not be reached: the connection timed out"

    it "says when the store does not answer in time" $
      called (Warpy.Unanswered "ResponseTimeout")
        `shouldBe` "The store at http://store.test/ could not be reached: it did not answer in time"

    it "says when the connection to the store is lost, with what the system says of it" $
      called (Warpy.Unanswered resetByPeer)
        `shouldBe` "The store at http://store.test/ could not be reached: the connection was lost (Connection reset by peer)"

    it "says when the store closes the connection without an answer" $
      called (Warpy.Unanswered "NoResponseDataReceived")
        `shouldBe` "The store at http://store.test/ could not be reached: it closed the connection without an answer"

    it "names where a store sent hw, which follows no redirect" $
      called (Warpy.Redirected (toEnum 301) "https://store.test/")
        `shouldBe` "The store at http://store.test/ sent hw to \"https://store.test/\" (HTTP 301). hw follows no redirect: if the store is there, give that address in the configuration"

    -- A server that moved to https:// redirects the page of the health
    -- check, and the configuration takes the address of the store
    it "names the address of the store, without the page of its health check, when the health check is redirected" $
      storeOfHealthPage "https://store.test/btc/health" `shouldBe` "https://store.test/btc/"

    it "names the address of a redirect as it is when it is not that of a health check" $
      storeOfHealthPage "https://other.test/" `shouldBe` "https://other.test/"

    it "says when the address of the store is not valid" $
      callFailureMessage "store.test" (askFailure "store.test" (Left "no scheme"))
        `shouldBe` "The store at store.test could not be reached: the address store.test is not valid: no scheme"

    it "is a store hw could not reach for an address that names no server" $
      withServerAnswering "[]" $ \_ _ -> do
        stores <- uncheckedWebStores (storesAt "store.test")
        failed <- runExceptT (storeBestBlock (storeOn stores btc))
        failed `shouldSatisfy` either (isPrefixOf "The store at store.test could not be reached: the address store.test is not valid: " . failureText) (const False)

-- | The failures of a call, told apart by whether the host was reached.
-- The health check needs to know: a host that could not be reached would
-- fail the same way for every network.
reachedSpec :: Spec
reachedSpec =
  describe "A failure of a call to the store, for a health check" $ do
    it "tells that the host could not be reached when the connection fails" $
      callFailure "http://store.test/" (Warpy.Unreachable refusedByHost)
        `shouldBe` HostUnreached (Just ServerDown) "the connection failed"

    -- What hw gets from a store that speaks plain HTTP, at a host given
    -- as https://
    it "tells that the host could not be reached when the TLS handshake fails, and that an address in https:// of a server in plain HTTP fails so" $
      callFailure "https://store.test/" (Warpy.Unreachable "HandshakeFailed (Error_Protocol \"record exceeding maximum size\" RecordOverflow)")
        `shouldBe` HostUnreached (Just ServerDown) "its TLS handshake failed (record exceeding maximum size). A server that takes plain HTTP fails this way when its address starts with https://"

    -- The TLS library gave no words of its own for this failure
    it "shows the failure of a TLS handshake as the client gives it when it has no words in quotes" $
      callFailure "https://store.test/" (Warpy.Unreachable "HandshakeFailed Error_EOF")
        `shouldBe` HostUnreached (Just ServerDown) "its TLS handshake failed (HandshakeFailed Error_EOF). A server that takes plain HTTP fails this way when its address starts with https://"

    it "names the store and its address in the message of a host it could not reach" $
      callFailureMessage "https://store.test/" (HostUnreached (Just ServerDown) "the connection failed")
        `shouldBe` "The store at https://store.test/ could not be reached: the connection failed"

    -- The request was sent, and a proxy can send the path of each network
    -- to a store of its own
    it "tells that the host was reached when the store does not answer in time" $
      callFailure "http://store.test/" (Warpy.Unanswered "ResponseTimeout")
        `shouldBe` CallFailed (Just ServerDown) "The store at http://store.test/ could not be reached: it did not answer in time"

    it "tells that the host was reached when the store answered an error" $
      callFailure "http://store.test/" (Warpy.Refused status500 (ApiExcept Store.ServerError))
        `shouldBe` CallFailed Nothing "The store at http://store.test/ answered with an error: ServerError"

    -- A proxy in front of a store that is gone: waiting may clear it
    it "tells that the server is down when a proxy answers its error page with the status 502" $
      callFailure "http://store.test/" (Warpy.Unexpected (toEnum 502) "<html>")
        `shouldBe` CallFailed (Just ServerDown) "The store at http://store.test/ answered with an error hw could not read: HTTP 502. The server behind this address is down or too busy: try again later."

    -- A server that refuses the request is not down: waiting clears
    -- nothing, and the address of the configuration is what to look at
    it "gives no reason when a server that is no store refuses the request with the status 403" $
      callFailure "http://store.test/" (Warpy.Unexpected (toEnum 403) "<html>")
        `shouldBe` CallFailed Nothing "The store at http://store.test/ answered with an error hw could not read: HTTP 403"

-- | The answers of the store, which hw reads from JSON: haskoin-store
-- answers in JSON alone.
answerSpec :: Spec
answerSpec =
  describe "An answer of the web store" $ do
    -- The store lists each raw transaction as a string of hex. This one
    -- is the first transaction of Bitcoin, mined on 3 January 2009.
    it "gives the raw transactions of a list of transactions in hex"
      $ withServerAnswering
        [r|["01000000010000000000000000000000000000000000000000000000000000000000000000ffffffff4d04ffff001d0104455468652054696d65732030332f4a616e2f32303039204368616e63656c6c6f72206f6e206272696e6b206f66207365636f6e64206261696c6f757420666f722062616e6b73ffffffff0100f2052a01000000434104678afdb0fe5548271967f1a67130b7105cd6a828e03909a67962e0ea1f61deb649f6bc3f4cef38c4f35504e51ec112de5c384df7ba0b8d578a4c702b6bf11d5fac00000000"]|]
      $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (map (txHashToHex . txHash) <$> storeRawTransactions (storeOn stores btc) [typedTxid "4a5e1e4baab89f3a32518a88c31bc87f618f76673e2cc77ab2127b7afdeda33b"])
          `shouldReturn` Right ["4a5e1e4baab89f3a32518a88c31bc87f618f76673e2cc77ab2127b7afdeda33b"]

    -- From 500,000,000 on, the lock time of a payment, which hw takes
    -- from the height of the best block, is a time and not a height
    it "refuses a best block at height 4000000000, which no chain reaches" $
      withServerAnswering (cs (Json.encode (toJSON (blockAt 4000000000 1 :: Store.BlockData 'Btc)))) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        (fmap (.height) <$> runExceptT (storeBestBlock (storeOn stores btc)))
          `shouldReturn` Left (failureSaying ("The store at " <> url <> " reports its best block at height 4000000000, which no chain reaches in thousands of years"))

    it "refuses a best block at height 500000000, the lowest lock time that is a time" $
      withServerAnswering (cs (Json.encode (toJSON (blockAt 500000000 1 :: Store.BlockData 'Btc)))) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        (fmap (.height) <$> runExceptT (storeBestBlock (storeOn stores btc)))
          `shouldReturn` Left (failureSaying ("The store at " <> url <> " reports its best block at height 500000000, which no chain reaches in thousands of years"))

    it "takes a best block at height 499999999, the highest lock time that is a height" $
      withServerAnswering (cs (Json.encode (toJSON (blockAt 499999999 1 :: Store.BlockData 'Btc)))) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        (fmap (.height) <$> runExceptT (storeBestBlock (storeOn stores btc))) `shouldReturn` Right 499999999

    -- The best block is an object, and this server answers a list
    it "fails as an answer hw could not read when it is not the JSON of what was asked" $
      withServerAnswering "[]" $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        failed <- runExceptT (storeBestBlock (storeOn stores btc))
        failed `shouldSatisfy` either (isPrefixOf ("The store at " <> url <> " gave an answer hw could not read: ") . failureText) (const False)

-- | hw reads the header and the height of a block, never the list of its
-- transactions: a full block of Bitcoin lists thousands of them, some
-- 400 kB of an answer. With notx=true, haskoin-store lists the first
-- transaction of the block alone.
blockQuestionSpec :: Spec
blockQuestionSpec =
  describe "A question to the web store about blocks" $ do
    it "asks for the best block without the list of its transactions" $
      withServerNotingRequests "[]" $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeBestBlock (storeOn stores btc))
        asked `shouldReturn` ["/block/best?notx=true"]

    it "asks for the blocks at some heights in one request, without the lists of their transactions" $
      withServerNotingRequests "[]" $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeBlocksAtHeights (storeOn stores btc) [799902, 800002])
        -- A comma inside a parameter is written %2C in a request
        asked `shouldReturn` ["/block/heights?heights=799902%2C800002&notx=true"]

    -- A store refuses a request that names too many heights. A wallet
    -- asks about the height each of its portfolios reached: 250 heights
    -- go in requests of 100, 100 and 50, and a comma, written %2C,
    -- stands between two heights.
    it "asks for the blocks at more than a hundred heights in several requests, a hundred heights each at most" $
      withServerNotingRequests "[]" $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeBlocksAtHeights (storeOn stores btc) [800001 .. 800250])
        (map (Text.count "%2C") <$> asked) `shouldReturn` [99, 99, 49]

    it "asks for the latest blocks without the lists of their transactions" $
      withServerNotingRequests "[]" $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeLatestBlocks (storeOn stores btc))
        asked `shouldReturn` ["/block/latest?notx=true"]

-- | The connections of a run of hw to the store: a sync asks a hundred
-- questions, and a connection opened for each would read the
-- certificates of the system and shake hands with the server each time
connectionsSpec :: Spec
connectionsSpec =
  describe "The connections of a run of hw to the web store" $ do
    -- The server answers that it knows none of the transactions asked.
    -- Two questions go to the store of Bitcoin, and one to that of
    -- Bitcoin Cash, at the same host. Each network has a client of its
    -- own, with its own connections.
    it "carry every request of the run to a network over the one connection its first request opened" $
      withServerCountingConnections "[]" $ \url opened -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeRawTransactions (storeOn stores btc) [fakeTxHash 1])
        _ <- runExceptT (storeRawTransactions (storeOn stores btc) [fakeTxHash 2])
        _ <- runExceptT (storeRawTransactions (storeOn stores bch) [fakeTxHash 3])
        opened `shouldReturn` 2

    -- A haskoin-store closes a connection on which nothing came for 30
    -- seconds, and hw keeps one for 30 to 35: a user who takes that long
    -- to type a mnemonic meets it. The server of the test closes one
    -- after one to two seconds, and the test waits two and a half.
    it "hand a transaction to a store that closed the connection of the question before" $
      let tx = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 20000)]
       in withServerClosingIdle ("{\"txid\":\"" <> txHashToHex (txHash tx) <> "\"}") $ \url asked -> do
            stores <- uncheckedWebStores (storesAt (cs url))
            _ <- runExceptT (storeBestBlock (storeOn stores btc))
            threadDelay 2500000
            runExceptT (storePublish (storeOn stores btc) tx) `shouldReturn` Right ()
            asked `shouldReturn` ["GET /block/best", "POST /transactions"]

    -- hw asks once: the client library sends a question again, on a new
    -- connection, when the kept one was closed
    it "get the answer to a question from a store that closed the connection of the question before" $
      withServerClosingIdle (cs (Json.encode (toJSON (blockAt 499999999 1 :: Store.BlockData 'Btc)))) $ \url _ -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeBestBlock (storeOn stores btc))
        threadDelay 2500000
        (fmap (.height) <$> runExceptT (storeBestBlock (storeOn stores btc))) `shouldReturn` Right 499999999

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

-- | The questions about many items, to a store whose answer passes the
-- limit of one answer, 64 MiB (67108864 bytes). The question about
-- transactions tells that failure apart, so that the sync can ask again
-- about fewer of them ("Haskoin.Wallet.SyncSpec"). No question asks
-- again by itself: an honest answer about a wallet is far below the
-- limit, and each smaller question would let a store that lies make hw
-- hold one more answer.
batchSpec :: Spec
batchSpec =
  describe "A question to the store about many items, whose answer passes 64 MiB" $ do
    let tooLarge = BL.replicate 67108865 0
    it "fails, for transactions, as an answer too large, after one request" $
      withServerNotingSending tooLarge $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        (() <$) <$> runExceptT (storeTransactions (storeOn stores btc) [fakeTxHash 1, fakeTxHash 2])
          `shouldReturn` Left (TxsTooLarge ("The store at " <> url <> " sent an answer of more than 64 MiB, which hw does not read"))
        length <$> asked `shouldReturn` 1

    it "fails, for the coins of addresses, with the message of an answer too large, after one request" $
      withServerNotingSending tooLarge $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        (() <$) <$> runExceptT (storeUnspents (storeOn stores btc) [otherAddr 0, otherAddr 1])
          `shouldReturn` Left (failureSaying ("The store at " <> url <> " sent an answer of more than 64 MiB, which hw does not read"))
        length <$> asked `shouldReturn` 1

    it "fails, for transactions asked by a command other than sync, with the message of an answer too large, after one request" $
      withServerNotingSending tooLarge $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        (() <$) <$> runExceptT (transactionsOf (storeOn stores btc) [fakeTxHash 1, fakeTxHash 2])
          `shouldReturn` Left (failureSaying ("The store at " <> url <> " sent an answer of more than 64 MiB, which hw does not read"))
        length <$> asked `shouldReturn` 1

-- | The web address of a question to a store, made from the address of
-- the store in the configuration. Users type that address with a slash
-- at the end or without, and hw adds nothing to it but the question.
urlSpec :: Spec
urlSpec =
  describe "The web address of the store" $ do
    -- A haskoin-store serves its network at the root of its address
    it "puts the question right after the address of the store, with no name of a network" $
      withServerNotingRequests "[]" $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        _ <- runExceptT (storeRawTransactions (storeOn stores btc) [fakeTxHash 1])
        asked `shouldReturn` ["/transactions/raw?txids=" <> txHashToHex (fakeTxHash 1)]

    -- The public server has each store under the name of its network,
    -- which is then a part of the address of the store
    it "keeps the path of the address in front of the question" $
      withServerNotingRequests "[]" $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url <> "btc/"))
        _ <- runExceptT (storeBestBlock (storeOn stores btc))
        asked `shouldReturn` ["/btc/block/best?notx=true"]

    it "adds a slash after a path typed without one" $
      withServerNotingRequests "[]" $ \url asked -> do
        stores <- uncheckedWebStores (storesAt (cs url <> "btc"))
        _ <- runExceptT (storeBestBlock (storeOn stores btc))
        asked `shouldReturn` ["/btc/block/best?notx=true"]

    -- The server answers that it knows none of the transactions asked. The
    -- host is its address with the slash at the end taken off.
    it "is reached with a host typed without a slash at the end" $
      withServerAnswering "[]" $ \_ url -> do
        let hostWithoutSlash = cs (init url)
        stores <- uncheckedWebStores (storesAt hostWithoutSlash)
        runExceptT (storeRawTransactions (storeOn stores btc) [fakeTxHash 1])
          `shouldReturn` Right []

-- | The health checks of the stores of several networks. sync and recover
-- go over every network, and no host serves them all.
healthSpec :: Spec
healthSpec = do
  let up = storeOn (sameStores (toStore emptyStore)) btc
  describe "The health check of a store" $ do
    it "passes for a store that is up" $
      healthFailure up `shouldReturn` Nothing

    it "tells a store that is down, with its failure" $
      healthFailure (unhealthy up) `shouldReturn` Just (Unhealthy (Just ServerNotReady) "The store is down")

    it "tells a network without a server apart from a store that is down" $
      healthFailure (withoutServer up) `shouldReturn` Just (NoServer "The network has no server")

    -- The configuration of a new hw names no server for a regtest chain
    it "of a network the configuration names no server for says so, with the command that sets one" $ do
      stores <- uncheckedWebStores def
      runExceptT (storeHealth (storeOn stores btcRegTest))
        `shouldReturn` Left (NoServer "The network btcreg has no server to ask about its chain. To set one, give the address of a haskoin-store of btcreg:\n  hw setconfig --host btcreg=URL")

    -- Nothing listens at port 1 of this computer, so the connection is
    -- refused
    it "of the web store tells a host hw could not reach apart from a store that is down" $ do
      stores <- uncheckedWebStores (storesAt "http://127.0.0.1:1/")
      runExceptT (storeHealth (storeOn stores btc))
        `shouldReturn` Left (Unreachable (Just ServerDown) "http://127.0.0.1:1/" "the connection failed")

    it "of a server hw could not reach reads as the store at its address, and why" $
      healthMessage (Unreachable (Just ServerDown) "http://127.0.0.1:1/" "the connection failed")
        `shouldBe` "The store at http://127.0.0.1:1/ could not be reached: the connection failed"

    -- The answer of a haskoin-store of version 4, with the figures of a
    -- store of the fourth test network of Bitcoin
    it "of the web store passes for the JSON of a store that is up" $
      withServerAnswering (healthAnswer (wellReport "btctest4")) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn stores btcTest4)) `shouldReturn` Right ()

    -- The same store, with no limit on the age of its last block, as a
    -- store of a regtest chain has by default: -1 in the JSON
    it "of the web store passes for the JSON of a store that allows its last block any age" $ do
      let answer = Text.replace "\"max-age\":14400" "\"max-age\":-1" (healthAnswer (wellReport "btctest4"))
      answer `shouldSatisfy` Text.isInfixOf "\"max-age\":-1"
      withServerAnswering answer $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn stores btcTest4)) `shouldReturn` Right ()

    -- The same store, just started: it has not yet read the mempool of
    -- its node, its one source
    it "of the web store refuses a store whose JSON says that it is still loading its mempool, with when to try again" $
      withServerAnswering (healthAnswer (storeReport "btctest4" nodeWell blocksWell (mempoolWith False False False False 0 0 0 60) fleetWell)) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn stores btcTest4))
          `shouldReturn` Left (Unhealthy (Just ServerNotReady) ("The store at " <> url <> " is still loading its unconfirmed transactions. Try again in a few minutes"))

    -- The addresses of btctest and of btctest4 are the same, so this
    -- store would answer about the addresses of a wallet on btctest
    it "of the web store refuses a store that says it serves another network than the one asked" $
      withServerAnswering (healthAnswer (wellReport "btctest4")) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn stores btcTestnet3))
          `shouldReturn` Left (Unhealthy (Just WrongNetwork) ("The store at " <> url <> " serves \"btctest4\", not btctest. Check the key host-btctest of the configuration file"))

    it "writes out a line break in the network that a store names, between quotes" $
      otherNetworkStore "http://store.test/" btc "bch\nSynced portfolio0 on btc"
        `shouldBe` "The store at http://store.test/ serves \"bch\\nSynced portfolio0 on btc\", not btc. Check the key host-btc of the configuration file"

    -- U+E0001, a format character, is written \U000e0001: 10 columns.
    -- 300 columns show 300 / 10 = 30 of the 300 characters, and 300 - 30
    -- = 270 are not shown.
    it "shows 300 columns at most of the network that a store names, its escapes counted, with the count of the characters not shown" $
      otherNetworkStore "http://store.test/" btc (Text.replicate 300 "\x0E0001")
        `shouldBe` ("The store at http://store.test/ serves \"" <> concat (replicate 30 "\\U000e0001") <> "\" (270 more characters not shown), not btc. Check the key host-btc of the configuration file")

    -- What the public server answers for a network it does not have, and
    -- what an address with a wrong path gets
    it "of the web store tells an address that answers 404 as one without a store, with the key to check and the way to go without a server" $
      withServerRefusing 404 [r|{"error":"Not Found"}|] $ \url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn stores btc))
          `shouldReturn` Left (Unhealthy Nothing ("There is no haskoin-store at " <> url <> ": the server answered its health check with 404 Not Found. Check the key host-btc of the configuration file. To leave btc without a server:\n  hw setconfig --host btc=offline"))

    -- A store can send the computer of the user to a server it cannot
    -- reach itself, as a device of the local network, which then acts on
    -- a request it did not expect. A 307 keeps the method and the body.
    it "of the web store sends no request to the server a redirect names, and names where the store sent hw" $
      withServerNotingRequests "[]" $ \device asked ->
        withServerRedirecting 307 (device <> "admin/reboot?confirm=yes") $ \url -> do
          stores <- uncheckedWebStores (storesAt (cs url))
          runExceptT (storeHealth (storeOn stores btc))
            `shouldReturn` Left (Unhealthy Nothing ("The store at " <> url <> " sent hw to \"" <> device <> "admin/reboot?confirm=yes\" (HTTP 307). hw follows no redirect: if the store is there, give that address in the configuration"))
          asked `shouldReturn` []

    -- The same store, whose node does not answer its RPC
    it "of the web store tells a store whose JSON reports that it is not well" $
      withServerAnswering (healthAnswer (storeReport "btctest4" (nodeWith False True) blocksWell mempoolWell fleetWell)) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn stores btcTest4))
          `shouldReturn` Left (Unhealthy (Just ServerNotReady) ("The store at " <> url <> " says it is not healthy: its node does not answer"))

    -- A store of another version, whose check of the mempool has no field
    -- primed: haskoin-client cannot read it
    it "of the web store refuses a store whose check of the mempool it cannot read, with the version of the store" $
      withServerAnswering (Text.replace "4.0.0" "3.0.0" (Text.replace "\"primed\":true," "" (healthAnswer (wellReport "btctest4")))) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn stores btcTest4))
          `shouldReturn` Left (Unhealthy Nothing ("hw cannot read what the store at " <> url <> " (Haskoin Store \"3.0.0\") says of its unconfirmed transactions. This hw and that store do not go together: one of them needs an upgrade"))

    -- The same store, with a time that is none. haskoin-client reads the
    -- check of its service as one of a kind it does not know, so the store
    -- names no network, and hw refuses it, without a crash.
    it "of the web store tells a store whose service check has a time it cannot read as one that names no network, without a crash" $
      withServerAnswering (Text.replace "2023-11-14T22:13:20Z" "none" (healthAnswer (wellReport "btctest4"))) $ \_ url -> do
        stores <- uncheckedWebStores (storesAt (cs url))
        runExceptT (storeHealth (storeOn stores btcTest4))
          `shouldReturn` Left (Unhealthy Nothing (noNetworkStore (cs url)))

    -- A command on one network stops there, whichever way its store fails
    it "fails a command on one network with the message of either failure" $ do
      runExceptT (checkHealth up) `shouldReturn` Right ()
      runExceptT (checkHealth (unhealthy up)) `shouldReturn` Left (serverFailure (AnyNetwork btc) (Just ServerNotReady) "The store is down")
      runExceptT (checkHealth (withoutServer up)) `shouldReturn` Left (failureBecause Reason.NoServer "The network has no server")

    it "fails every question about a network the configuration names no server for, with the command that sets one" $ do
      stores <- uncheckedWebStores def
      runExceptT (storeBestBlock (storeOn stores btcRegTest))
        `shouldReturn` Left (failureBecause Reason.NoServer "The network btcreg has no server to ask about its chain. To set one, give the address of a haskoin-store of btcreg:\n  hw setconfig --host btcreg=URL")

  describe "The message of a store that says it is not well" $ do
    -- What a store of Haskoin Store 4 reports of its checks: its node, its
    -- blocks, its mempool and its fleet, each as it is for a
    -- store that is well ('wellReport'); the check of a service passes
    -- always. The test changes the one it is about.
    let report = storeReport "btc"
        said = unhealthyStore "https://api.haskoin.com/"
        -- A node that answers, and that the store stopped following
        stopped why = Store.NodeHealth True True True (Just why) Nothing False

    it "says that the node of the store does not answer" $
      said (report (nodeWith False True) blocksWell mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its node does not answer"

    it "says that the store gets no news from its node" $
      said (report (nodeWith True False) blocksWell mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it gets no news of new blocks and transactions from its node"

    it "says that the node of the store is still downloading the chain" $
      said (report (Store.NodeHealth True True False Nothing Nothing False) blocksWell mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its node is still downloading the chain"

    -- The store looked at 120 blocks of 800000
    it "says that the store is checking its chain, as after each start" $
      said (report (Store.NodeHealth True True True Nothing (Just (120, 800000)) False) blocksWell mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it is checking its chain against its node, as after each start"

    it "gives the reason of the store when it stopped following its node" $
      said (report (Store.NodeHealth True True True (Just "the node is pruned") Nothing False) blocksWell mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it stopped following its node (\"the node is pruned\")"

    -- 800006 headers - 800000 blocks = 6
    it "says how far the index of the store is behind its headers" $
      said (report nodeWell (blocksWith 800006 60) mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its index is 6 blocks behind the chain it knows"

    it "says that the store does not know the best block of its node yet" $
      said (report nodeWell (Store.BlocksHealth Nothing 800000 3 60 (Just 14400)) mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it does not know the best block of its node yet"

    -- 18000 seconds are 5 hours, and 14400 are 4
    it "says how old the last block is, and what the store allows" $
      said (report nodeWell (blocksWith 800000 18000) mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its last block is 5 hours old, and it allows 4 hours"

    -- A store of a regtest chain allows its last block any age. This one
    -- is 6 blocks behind, and its last block is 5 hours old (18000
    -- seconds): the blocks are the one reason.
    it "gives no reason about the age of the last block of a store that allows any age" $
      said (report nodeWell (Store.BlocksHealth (Just 800006) 800000 3 18000 Nothing) mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its index is 6 blocks behind the chain it knows"

    it "says that a store which builds its database is doing so" $
      said (Store.healthOf [Store.serviceCheck (Store.ServiceHealth "4.0.0" "btc" 1700000000), Store.preparationCheck (Store.PreparationHealth Store.PrepareBootstrap True True (Just 800000) (Just 800000) (Just 800000) Nothing Nothing Nothing)])
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it is building its database"

    -- A check of a later store, which this hw does not know
    it "gives the words of the store for a failing check of a kind it does not know" $
      said (Store.healthOf [Store.serviceCheck (Store.ServiceHealth "4.0.0" "btc" 1700000000), Store.Check Store.Failing "The disk of the store is full." (Store.OtherDetail "disk" (object []))])
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy. In its words: \"The disk of the store is full.\""

    it "writes out a line break in the words of the store, between quotes" $
      said (Store.healthOf [Store.serviceCheck (Store.ServiceHealth "4.0.0" "btc" 1700000000), Store.Check Store.Failing "Full.\nSynced portfolio0 on btc" (Store.OtherDetail "disk" (object []))])
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy. In its words: \"Full.\\nSynced portfolio0 on btc\""

    it "gives its own reasons first, then the words of the store for a check it does not know" $
      said (Store.healthOf [Store.serviceCheck (Store.ServiceHealth "4.0.0" "btc" 1700000000), Store.nodeCheck (nodeWith False True), Store.Check Store.Failing "The disk of the store is full." (Store.OtherDetail "disk" (object []))])
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its node does not answer. In its words: \"The disk of the store is full.\""

    -- The store has nothing to read a whole mempool from again, may have
    -- missed transactions, and has 3 on their way, 1 of them held. It
    -- still answers every request.
    it "counts as well a store whose mempool may have missed transactions" $
      storeIsWell (report nodeWell blocksWell (mempoolWith False True False True 3 1 0 60) fleetWell) `shouldBe` True

    -- The one reason is the node: the mempool is no reason
    it "gives no reason about the mempool of a store that is not well" $
      said (report (nodeWith False True) blocksWell (mempoolWith True True False True 3 1 0 60) fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its node does not answer"

    -- 2400 seconds are 40 minutes, and the store allows 1800, 30 minutes,
    -- without a transaction or a block. A store that has every block
    -- answers every request rightly.
    it "counts as well a store whose mempool has seen nothing for longer than it allows" $
      storeIsWell (report nodeWell blocksWell (mempoolWith True True False False 0 0 0 2400) fleetWell) `shouldBe` True

    -- 12000 transactions wait, and the store allows 10000
    it "counts as well a store with more transactions waiting to be imported than it allows" $
      storeIsWell (report nodeWell blocksWell (mempoolWith True True False False 0 0 12000 60) fleetWell) `shouldBe` True

    -- The node of the store follows a chain that the keeper does not hold
    it "says that the node of the store follows another chain than the fleet" $
      said (report nodeWell blocksWell mempoolWell (fleetWith False True))
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its node follows another chain than the stores it works with"

    it "says that the node of the store is behind the fleet" $
      said (report nodeWell blocksWell mempoolWell (Store.FleetHealth False True False True (Just "5d1f0c8e27ab9346")))
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its node is behind the stores it works with"

    it "gives every reason when the store fails several checks" $
      said (report (nodeWith False True) (blocksWith 800006 60) mempoolWell fleetWell)
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: its node does not answer, and its index is 6 blocks behind the chain it knows"

    -- A report may hold several checks of one kind: as many as the store
    -- likes, each with words of its own
    it "gives the reasons of the first failing check of a kind alone, when the store fails several checks of that kind" $
      said (Store.healthOf [Store.serviceCheck (Store.ServiceHealth "4.0.0" "btc" 1700000000), Store.nodeCheck (stopped "the node is pruned"), Store.nodeCheck (stopped "the disk is full"), Store.nodeCheck (stopped "the node is gone")])
        `shouldBe` "The store at https://api.haskoin.com/ says it is not healthy: it stopped following its node (\"the node is pruned\")"

    -- A store returns fewer unconfirmed transactions than its nodes have
    -- until it has read the mempool of each of them. hw waits for it.
    describe "and a store that is still loading the mempool of its nodes" $ do
      let refusal = storeRefusal "https://api.haskoin.com/"
          loading = Unhealthy (Just ServerNotReady) "The store at https://api.haskoin.com/ is still loading its unconfirmed transactions. Try again in a few minutes"
          notRead = (mempoolWith False False False False 0 0 0 60)

      it "refuses a healthy store whose mempool is still loading, and says to try again in a few minutes" $
        refusal (report nodeWell blocksWell notRead fleetWell)
          `shouldBe` Just loading

      it "takes a healthy store that has the mempool of its nodes" $
        refusal (report nodeWell blocksWell mempoolWell fleetWell)
          `shouldBe` Nothing

      -- It had the mempool once, and may have missed transactions of its
      -- node since: it reads the mempool of its node again
      it "refuses a healthy store whose mempool was full once and may have missed transactions since" $
        refusal (report nodeWell blocksWell (mempoolWith False True False True 0 0 0 60) fleetWell)
          `shouldBe` Just loading

      -- A reorganisation of the chain took transactions out of its
      -- mempool, and it has not taken back all that its node kept
      it "refuses a healthy store whose mempool a reorganisation of the chain left short" $
        refusal (report nodeWell blocksWell (mempoolWith False True True False 0 0 0 60) fleetWell)
          `shouldBe` Just loading

      -- It took in all it read of its node but a transaction that it
      -- refused, which keeps it not synced until the next block
      it "takes a healthy store whose mempool was full once and is only not synced" $
        refusal (report nodeWell blocksWell (mempoolWith False True False False 0 1 0 60) fleetWell)
          `shouldBe` Nothing

      -- The check of a mempool of another version of the store, whose data
      -- hw cannot read
      it "refuses a healthy store whose check of the mempool it cannot read, and says that hw and the store do not go together" $
        refusal (Store.healthOf [Store.serviceCheck (Store.ServiceHealth "3.0.0" "btc" 1700000000), Store.nodeCheck nodeWell, Store.Check Store.Passing "The shared mempool holds what the node's holds." (Store.OtherDetail "mempool" (object []))])
          `shouldBe` Just (Unhealthy Nothing "hw cannot read what the store at https://api.haskoin.com/ (Haskoin Store \"3.0.0\") says of its unconfirmed transactions. This hw and that store do not go together: one of them needs an upgrade")

      it "refuses a healthy store whose check of the fleet it cannot read" $
        refusal (Store.healthOf [Store.serviceCheck (Store.ServiceHealth "3.0.0" "btc" 1700000000), Store.nodeCheck nodeWell, Store.mempoolCheck mempoolWell, Store.Check Store.Passing "The store is the keeper of its fleet." (Store.OtherDetail "fleet" (object []))])
          `shouldBe` Just (Unhealthy Nothing "hw cannot read what the store at https://api.haskoin.com/ (Haskoin Store \"3.0.0\") says of its unconfirmed transactions. This hw and that store do not go together: one of them needs an upgrade")

      -- The pool of its fleet lost what it had, and fills again from the node
      it "refuses a healthy store whose fleet is filling its shared mempool again" $
        refusal (report nodeWell blocksWell mempoolWell (fleetWith True False))
          `shouldBe` Just loading

      it "takes a healthy store whose report says nothing of its mempool or its fleet" $
        refusal (Store.healthOf [Store.serviceCheck (Store.ServiceHealth "4.0.0" "btc" 1700000000), Store.nodeCheck nodeWell, Store.blocksCheck blocksWell])
          `shouldBe` Nothing

      -- What to wait for is the node: the mempool comes after it
      it "gives only the reasons of a store that is not well and is still loading its mempool" $
        refusal (report (nodeWith False True) blocksWell notRead fleetWell)
          `shouldBe` Just (Unhealthy (Just ServerNotReady) "The store at https://api.haskoin.com/ says it is not healthy: its node does not answer")

  describe "The health checks of the stores of several networks" $ do
    -- btc is up, btctest has no server, and the store of bch is down
    it "sort each network: those to work on, those without a server, and those whose store is down with its failure" $
      servedNetworks oneServer mixed [AnyNetwork btc, AnyNetwork btcTestnet3, AnyNetwork bch]
        `shouldReturn` Served {servedUp = [AnyNetwork btc], servedNot = [AnyNetwork btcTestnet3], servedDown = [(AnyNetwork bch, serverFailure (AnyNetwork bch) (Just ServerNotReady) "The store is down")]}

    -- The store of btctest would have answered that it is up
    it "name every network at a server hw could not reach as down for the same reason, each at its own address, the ones after it too" $
      servedNetworks oneServer hostGoneAtBch [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTestnet3]
        `shouldReturn` Served
          { servedUp = [AnyNetwork btc],
            servedNot = [],
            servedDown =
              [ (AnyNetwork bch, serverFailure (AnyNetwork bch) (Just ServerDown) "The store at https://api.haskoin.com/bch/ could not be reached: the connection timed out"),
                (AnyNetwork btcTestnet3, serverFailure (AnyNetwork btcTestnet3) (Just ServerDown) "The store at https://api.haskoin.com/btctest/ could not be reached: the connection timed out")
              ]
          }

    it "ask no store of the networks after it at a server hw could not reach" $ do
      asked <- newIORef []
      let noting = Stores $ \net -> (storeOn hostGoneAtBch net) {storeHealth = liftIO (modifyIORef asked (<> [AnyNetwork net])) >> storeHealth (storeOn hostGoneAtBch net)}
      _ <- servedNetworks oneServer noting [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTestnet3, AnyNetwork btcRegTest]
      readIORef asked `shouldReturn` [AnyNetwork btc, AnyNetwork bch]

    -- The store of btcreg is at a server of its own, which may be up
    it "still ask the store of a network at another server than the one hw could not reach" $
      servedNetworks regtestApart hostGoneAtBch [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTestnet3, AnyNetwork btcRegTest]
        `shouldReturn` Served
          { servedUp = [AnyNetwork btc, AnyNetwork btcRegTest],
            servedNot = [],
            servedDown =
              [ (AnyNetwork bch, serverFailure (AnyNetwork bch) (Just ServerDown) "The store at https://api.haskoin.com/bch/ could not be reached: the connection timed out"),
                (AnyNetwork btcTestnet3, serverFailure (AnyNetwork btcTestnet3) (Just ServerDown) "The store at https://api.haskoin.com/btctest/ could not be reached: the connection timed out")
              ]
          }

    -- The server was reached, and a proxy can send each network to a
    -- store of its own
    it "go on after a store that answers that it is down" $
      servedNetworks oneServer mixed [AnyNetwork bch, AnyNetwork btc]
        `shouldReturn` Served {servedUp = [AnyNetwork btc], servedNot = [], servedDown = [(AnyNetwork bch, serverFailure (AnyNetwork bch) (Just ServerNotReady) "The store is down")]}

    it "keep the networks of each group in the order asked" $
      servedNetworks oneServer (sameStores (toStore emptyStore)) [AnyNetwork bch, AnyNetwork btcTestnet3, AnyNetwork btc]
        `shouldReturn` Served {servedUp = [AnyNetwork bch, AnyNetwork btcTestnet3, AnyNetwork btc], servedNot = [], servedDown = []}

    it "let a command go on when one network at least can be worked on" $ do
      served <- servedNetworks oneServer mixed [AnyNetwork btc, AnyNetwork btcTestnet3, AnyNetwork bch]
      requireSomeNetwork served `shouldBe` Right ()

    -- Nothing to work on, and a store that is there fails: its failure
    -- is what the user must see
    it "stop a command with the failure of the first store that is down, when no network can be worked on" $ do
      served <- servedNetworks oneServer mixed [AnyNetwork btcTestnet3, AnyNetwork bch]
      requireSomeNetwork served `shouldBe` Left (serverFailure (AnyNetwork bch) (Just ServerNotReady) "The store is down")

    it "stop a command when none of the networks asked for has a server, naming them and the command that sets one" $ do
      served <- servedNetworks (const Nothing) (sameStores (withoutServer (toStore emptyStore))) [AnyNetwork btcRegTest, AnyNetwork bchRegTest]
      requireSomeNetwork served
        `shouldBe` Left (failureBecause Reason.NoServer "None of the networks btcreg and bchreg has a server to ask about its chain. To set one, give the address of a haskoin-store of the network:\n  hw setconfig --host NETWORK=URL")

    it "stop a command on one network without a server with the command that sets the server of that network" $ do
      served <- servedNetworks (const Nothing) (sameStores (withoutServer (toStore emptyStore))) [AnyNetwork btcRegTest]
      requireSomeNetwork served
        `shouldBe` Left (failureBecause Reason.NoServer "The network btcreg has no server to ask about its chain. To set one, give the address of a haskoin-store of btcreg:\n  hw setconfig --host btcreg=URL")
  where
    -- Every network is at the one server, under its name, as at the
    -- public server
    oneServer :: AnyNetwork -> Maybe Text
    oneServer net
      | net == AnyNetwork btc = Just "https://api.haskoin.com/btc/"
      | net == AnyNetwork bch = Just "https://api.haskoin.com/bch/"
      | net == AnyNetwork btcTestnet3 = Just "https://api.haskoin.com/btctest/"
      | otherwise = Just "https://api.haskoin.com/btcreg/"
    -- The same, but for btcreg, which is at a server of its own
    regtestApart :: AnyNetwork -> Maybe Text
    regtestApart net
      | net == AnyNetwork btcRegTest = Just "http://localhost:3000/"
      | otherwise = oneServer net
    mixed :: Stores
    mixed =
      storeAmong btc (toStore emptyStore) $
        storeAmong bch (unhealthy (toStore emptyStore)) $
          sameStores (withoutServer (toStore emptyStore))
    -- Every store is up, but hw cannot reach the host when it asks about bch
    hostGoneAtBch :: Stores
    hostGoneAtBch = storeAmong bch (unreachableHost (toStore emptyStore)) (sameStores (toStore emptyStore))

-- | A command over several networks goes on with the others when the
-- store of one fails, and stops at any other failure: it tells the two
-- apart
failureSpec :: Spec
failureSpec =
  describe "A failure during the work on a store" $ do
    let up = storeOn (sameStores (toStore emptyStore)) btc
        down = up {storeBestBlock = throwError "The store at http://store.test/ could not be reached: the connection failed"}
        bestBlock store = fromStore (storeBestBlock store)

    it "is given apart when it is a question the store did not answer" $
      runExceptT (storeFailureApart down (fmap (const ()) . bestBlock))
        `shouldReturn` Right (Left "The store at http://store.test/ could not be reached: the connection failed")

    it "is given apart when it is an answer hw refused" $
      runExceptT (storeFailureApart up (\store -> refusedAnswer store (Left "The store counts 2 coins for the addresses to update but listed 1" :: Either String ())))
        `shouldReturn` Right (Left "The store counts 2 coins for the addresses to update but listed 1")

    -- The user answered no to the question of a scan
    it "fails the work when it is not the store's" $
      runExceptT (storeFailureApart up (\_ -> throwError "The scan stopped there." :: ExceptT Failure IO ()))
        `shouldReturn` Left "The scan stopped there."

    -- The store failed first, and the work went on to fail otherwise
    it "fails the work when it ends on a failure that is not the store's, though the store failed before" $
      runExceptT (storeFailureApart down (\store -> (fmap (const ()) (bestBlock store) `catchError` \_ -> return ()) >> throwError "The scan stopped there." :: ExceptT Failure IO ()))
        `shouldReturn` Left "The scan stopped there."

    it "gives the answer of the work when nothing failed" $
      runExceptT (storeFailureApart up (\_ -> return (2 :: Int)))
        `shouldReturn` (Right (Right 2) :: Either Failure (Either Failure Int))

-- | Sending a transaction: only the store listing it afterwards tells that
-- the network took it. The store also says when it did not publish one,
-- and hw tells apart a request that never got to the node of the store
-- from one that may have.
broadcastSpec :: Spec
broadcastSpec = do
  describe "A transaction the web store did not publish" $ do
    let tx = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 20000)]
        published :: String -> IO (Either PublishFailure ())
        published url = do
          stores <- uncheckedWebStores (storesAt (cs url))
          runExceptT (storePublish (storeOn stores btc) tx)

    -- The store checked the transaction itself, and says what is wrong
    it "is told with the reason of a store that refuses it" $
      withServerRefusing 400 [r|{"error":"user-error","message":"The transaction spends an output that this server does not know: 0000000000000000000000000000000000000000000000000000000000000001:0"}|] $ \url ->
        published url
          `shouldReturn` Left (NotPublished ("The store at " <> url <> " refused the transaction: \"The transaction spends an output that this server does not know: 0000000000000000000000000000000000000000000000000000000000000001:0\""))

    -- A node chooses the reason it refuses a transaction, and the store
    -- passes it on
    it "is told with a line break of the reason written out, between quotes" $
      notPublished "http://store.test/" (Store.UserError "x\nSent, txid 00")
        `shouldBe` "The store at http://store.test/ refused the transaction: \"x\\nSent, txid 00\""

    -- 350 characters: the first 300 are shown, and 350 - 300 = 50 are not
    it "is told with the first 300 characters of a longer reason, and the count of the others" $
      notPublished "http://store.test/" (Store.UserError (replicate 350 'a'))
        `shouldBe` ("The store at http://store.test/ refused the transaction: \"" <> replicate 300 'a' <> "\" (50 more characters not shown)")

    -- A haskoin-store answers so when its node gave no answer in time,
    -- and the node may have taken the transaction by then
    it "may have been taken when the store answers a server error: its node may have the transaction" $
      withServerRefusing 500 [r|{"error":"server-error","message":"Server error"}|] $ \url ->
        published url `shouldReturn` Left (MaybePublished (failureSaying ("The store at " <> url <> " failed while it handed the transaction to its node")))

    -- The error page of a proxy in front of a store that was too slow:
    -- the proxy passed the request on. The message has no advice to try
    -- again, which would pay a second time.
    it "may have been taken when a proxy answers that the store behind it did not answer" $
      withServerRefusing 502 "<html><body><h1>502 Bad Gateway</h1></body></html>" $ \url ->
        published url `shouldReturn` Left (MaybePublished (serverFailure (AnyNetwork btc) (Just ServerDown) ("The store at " <> url <> " answered with an error hw could not read: HTTP 502")))

    -- The answer of a store names the transaction it took. Another id
    -- says that the store took a transaction, and not which.
    it "may have been taken when the store answers with the id of another transaction" $
      withServerAnswering [r|{"txid":"0000000000000000000000000000000000000000000000000000000000000009"}|] $ \_ url ->
        published url
          `shouldReturn` Left (MaybePublished "The store returned the wrong transaction id: 0000000000000000000000000000000000000000000000000000000000000009")

  describe "A request that hands a transaction to the store, when it fails" $ do
    let failed = publishFailure (AnyNetwork btc) "http://store.test/" . Right

    it "sent nothing when hw could not reach the store" $
      failed (Warpy.Unreachable refusedByHost)
        `shouldBe` PublishFailed (serverFailure (AnyNetwork btc) (Just ServerDown) "The store at http://store.test/ could not be reached: the connection failed")

    it "sent nothing when the address of the store is not valid" $
      publishFailure (AnyNetwork btc) "store.test" (Left "no scheme")
        `shouldBe` PublishFailed "The store at store.test could not be reached: the address store.test is not valid: no scheme"

    it "sent nothing when hw could not write the request" $
      failed (Warpy.Unwritable "body" "not a transaction")
        `shouldBe` PublishFailed "hw cannot ask the store at http://store.test/ this question: not a transaction"

    -- hw follows no redirect, so the server it names got nothing
    it "left no transaction with a server that answers a redirect" $
      failed (Warpy.Redirected (toEnum 307) "https://other.test/")
        `shouldBe` PublishFailed "The store at http://store.test/ sent hw to \"https://other.test/\" (HTTP 307). hw follows no redirect: if the store is there, give that address in the configuration"

    -- A store answers so to a transaction posted with protect=true, which
    -- hw never asks for: the store says that it did not send it
    it "was not published when the store refuses the transaction for a key that it would show" $
      failed (Warpy.Refused status400 (ApiExcept (Store.KeyExposure "the address 1Abc is paid again")))
        `shouldBe` NotPublished "The store at http://store.test/ answered with an error: KeyExposure \"the address 1Abc is paid again\""

    -- A proxy that limits the requests did not pass this one on
    it "left no transaction with a proxy that answers a status 4xx" $
      failed (Warpy.Unexpected (toEnum 429) "")
        `shouldBe` PublishFailed (serverFailure (AnyNetwork btc) (Just ServerDown) "The store at http://store.test/ answered with an error hw could not read: HTTP 429. The server limits the number of requests: wait, then try again.")

    -- A haskoin-store refuses a request when it is too busy, before it
    -- reads the transaction
    it "left no transaction with a store that answers that it is too busy" $
      failed (Warpy.Refused (toEnum 429) (ServerBusy Nothing))
        `shouldBe` PublishFailed (serverFailure (AnyNetwork btc) (Just ServerNotReady) "The store at http://store.test/ is busy: wait, then try again")

    it "may have left the transaction with a store that did not answer in time" $
      failed (Warpy.Unanswered "ResponseTimeout")
        `shouldBe` MaybePublished (serverFailure (AnyNetwork btc) (Just ServerDown) "The store at http://store.test/ could not be reached: it did not answer in time")

    it "may have left the transaction with a store that closed the connection without an answer" $
      failed (Warpy.Unanswered "NoResponseDataReceived")
        `shouldBe` MaybePublished (serverFailure (AnyNetwork btc) (Just ServerDown) "The store at http://store.test/ could not be reached: it closed the connection without an answer")

    it "may have left the transaction when the connection was lost after the request" $
      failed (Warpy.Unanswered resetByPeer)
        `shouldBe` MaybePublished (serverFailure (AnyNetwork btc) (Just ServerDown) "The store at http://store.test/ could not be reached: the connection was lost (Connection reset by peer)")

    -- A success that does not decode is still a success of the store
    it "may have left the transaction with a store whose answer hw cannot read" $
      failed (Warpy.Undecodable status200 "expected an object")
        `shouldBe` MaybePublished (serverFailure (AnyNetwork btc) (Just ServerDown) "The store at http://store.test/ gave an answer hw could not read: \"expected an object\"")

    -- 67108864 bytes are 64 MiB
    it "may have left the transaction with a store whose answer is too large" $
      failed (Warpy.AnswerTooLarge 67108864)
        `shouldBe` MaybePublished "The store at http://store.test/ sent an answer of more than 64 MiB, which hw does not read"

    it "may have left the transaction with a store behind a proxy that answers a status 5xx" $
      failed (Warpy.Unexpected (toEnum 504) "<html>")
        `shouldBe` MaybePublished (serverFailure (AnyNetwork btc) (Just ServerDown) "The store at http://store.test/ answered with an error hw could not read: HTTP 504")

    -- A haskoin-store answers so when the block it answers from moved
    -- while it answered, which can be after its node took the transaction
    it "may have left the transaction with a store that answers that it is behind its fleet" $
      failed (Warpy.Refused (toEnum 503) (ApiExcept Store.BehindFleet))
        `shouldBe` MaybePublished "The store at http://store.test/ answered with an error: BehindFleet"

  describe "A transaction handed to a store" $ do
    let tx = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 20000)]
        failing failure = (toStore emptyStore) {storePublish = \_ -> throwError failure}
    it "is taken when the store took it" $
      runExceptT (handOver (toStore emptyStore) tx) `shouldReturn` Right Taken
    it "may be taken, with what hw got instead of an answer, when the request went and no answer says that the store took it" $
      runExceptT (handOver (failing (MaybePublished "The store at http://store.test/ could not be reached: it did not answer in time")) tx)
        `shouldReturn` Right (MaybeTaken "The store at http://store.test/ could not be reached: it did not answer in time")
    it "fails when the store says that it did not publish the transaction" $
      runExceptT (handOver (failing (NotPublished "The store at http://store.test/ refused the transaction: The fee is too low")) tx)
        `shouldReturn` Left "The store at http://store.test/ refused the transaction: The fee is too low"
    it "fails when the transaction did not get to the store" $
      runExceptT (handOver (failing (PublishFailed "The store at http://store.test/ could not be reached: the connection failed")) tx)
        `shouldReturn` Left "The store at http://store.test/ could not be reached: the connection failed"
    it "fails, and hands nothing over, when the store fails its health check" $ do
      handed <- newIORef (0 :: Int)
      runExceptT (handOver (unhealthy (toStore emptyStore)) {storePublish = \_ -> liftIO (modifyIORef handed (+ 1))} tx)
        `shouldReturn` Left (serverFailure (AnyNetwork btc) (Just ServerNotReady) "The store is down")
      readIORef handed `shouldReturn` 0

  describe "A transaction handed to the network" $ do
    let tx = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 20000)]
        -- A store that lists the transactions given, whatever it is asked
        listing listed = (toStore emptyStore) {storeTransactions = \_ -> return listed}
        unanswered = MaybeTaken "The store at http://store.test/ could not be reached: it did not answer in time"
    it "is listed once the store lists it" $
      listingWithin 0 0 (listing [storeTx (txHash tx) (Store.MemRef 0) [] [] 0]) Taken tx `shouldReturn` Listed
    -- A transaction replaced or dropped stays in the store, marked deleted
    it "is not listed while the store lists it as deleted, which is an answer and no failure" $
      listingWithin 0 0 (listing [replaced (storeTx (txHash tx) (Store.MemRef 0) [] [] 0)]) Taken tx
        `shouldReturn` NotListed "The transaction was handed to the network but the store has not seen it after 10 seconds"
    -- The pauses grow to an hour, and the test allows a second: a pause
    -- before the first ask would outlast it
    it "is listed at once when the store lists it at once, before any pause" $
      timeout 1000000 (listingWithin 3600000000 7200000000 (listing [storeTx (txHash tx) (Store.MemRef 0) [] [] 0]) Taken tx)
        `shouldReturn` Just Listed
    -- The store never lists it. Pauses of 20 ms at most, for 40 ms in
    -- all, are two pauses of 20 ms.
    it "is asked for again only after a pause: a wait of 40 ms takes 40 ms at least" $ do
      started <- getCurrentTime
      listingWithin 20000 40000 (listing []) Taken tx
        `shouldReturn` NotListed "The transaction was handed to the network but the store has not seen it after 10 seconds"
      ended <- getCurrentTime
      (diffUTCTime ended started >= 0.04) `shouldBe` True
    -- The store took the transaction, so the network may have it: a
    -- store that fails afterwards does not make the sending a failure
    it "is not listed, with the failure of the store, when the store fails after it took the transaction" $
      listingWithin 0 0 ((toStore emptyStore) {storeTransactions = \_ -> throwError (TxsFailed "The store at http://store.test/ could not be reached: the connection failed")}) Taken tx
        `shouldReturn` NotListed "The transaction was handed to the network, and the store then failed before it said whether it has seen it. The store at http://store.test/ could not be reached: the connection failed"
    -- The answer alone was lost
    it "is listed once the store lists it, when no answer said that the store took it" $
      listingWithin 0 0 (listing [storeTx (txHash tx) (Store.MemRef 0) [] [] 0]) unanswered tx `shouldReturn` Listed
    it "is not listed, with what hw got instead of an answer and that the network may have it, when no answer said that the store took it" $
      listingWithin 0 0 (listing []) unanswered tx
        `shouldReturn` NotListed "The store at http://store.test/ could not be reached: it did not answer in time. The transaction may have been handed to the network all the same"
    -- The first failure is the one of the sending
    it "is not listed, with what hw got instead of an answer, when no answer said that the store took it and the store fails again" $
      listingWithin 0 0 ((toStore emptyStore) {storeTransactions = \_ -> throwError (TxsFailed "The store at http://store.test/ could not be reached: the connection failed")}) unanswered tx
        `shouldReturn` NotListed "The store at http://store.test/ could not be reached: it did not answer in time. The transaction may have been handed to the network all the same"
    -- The advice of a failure ends with a full stop, which the sentence
    -- after it replaces
    it "is not listed, in sentences with one full stop between them, when the failure ends with one" $
      listingWithin 0 0 (listing []) (MaybeTaken "The store at http://store.test/ answered with an error: try again later.") tx
        `shouldReturn` NotListed "The store at http://store.test/ answered with an error: try again later. The transaction may have been handed to the network all the same"
    -- The failure of the indexer of hw ends with a command for the user
    -- to copy: a full stop after it would be copied too
    it "is not listed, with the next sentence on a line of its own, when the failure ends with a command to copy" $
      listingWithin 0 0 (listing []) (MaybeTaken "The store at http://127.0.0.1:3000/ could not be reached: it did not answer in time. It is the indexer that hw runs for btc, which may not run. To see why:\n  hw indexerstatus --network btc") tx
        `shouldReturn` NotListed "The store at http://127.0.0.1:3000/ could not be reached: it did not answer in time. It is the indexer that hw runs for btc, which may not run. To see why:\n  hw indexerstatus --network btc\nThe transaction may have been handed to the network all the same"

  describe "The pauses between the asks whether the store lists a transaction" $ do
    it "start at 50 ms and double up to a second, and add up to the ten seconds hw waits" $
      listingPauses 1000000 10000000 `shouldBe` [50000, 100000, 200000, 400000, 800000] <> replicate 8 1000000 <> [450000]
    it "are as long as the longest pause when that is under 50 ms" $
      listingPauses 1000 2000 `shouldBe` [1000, 1000]
    it "are none for a store of the tests, which has no pause" $
      listingPauses 0 10000000 `shouldBe` []

  describe "Two transactions handed to a store that lists the first one alone" $ do
    let first = spendingTx [(fakeTxHash 1, 0)] [(otherAddr 0, 20000)]
        second = spendingTx [(fakeTxHash 2, 0)] [(otherAddr 0, 30000)]
        store = (toStore emptyStore) {storeTransactions = \_ -> return [storeTx (txHash first) (Store.MemRef 0) [] [] 0]}
    it "are told apart: the first is listed, and the second is not" $
      runExceptT (listedWithin 0 0 store [txHash first, txHash second]) `shouldReturn` Right [txHash first]

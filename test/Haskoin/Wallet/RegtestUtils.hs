{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Live regtest chains for the tests of @Haskoin.Wallet.Regtest@: a
-- Bitcoin Core and a Bitcoin Cash Node, each with a haskoin-store 4 and the
-- Valkey of that store. The tests run the hw of the build against the two
-- stores, each at its own address, and drive the nodes over their JSON-RPC.
--
-- The library testbed finds the programs ("Haskoin.Wallet.RegtestPrograms")
-- and runs them, as processes of this computer or with Podman. A test that
-- cannot have them is pending, with the reason, or fails where
-- @TESTBED_NO_SKIP=1@ is set.
--
-- Each chain has a workspace of testbed, whose folder is the home of its
-- programs. The node keeps its data in @.bitcoin@ there, as it does for any
-- user, and the store finds the node as @bitcoin-cli@ would: by the
-- @bitcoin.conf@ and the cookie of that folder. So no test makes a password,
-- and none is on a command line. The RPC and the store are on free ports of
-- @127.0.0.1@, since hw takes its store as a URL and no node serves its RPC
-- on a socket. Valkey and the ZeroMQ of the node are on Unix sockets.
--
-- The fake stores of the other tests answer what a test tells them to.
-- That is how a store that lies is tested, and a failure at one step of a
-- sync. It is also their limit: a fake answers as its author thought a
-- store answers. haskoin-store 1.11 began to refuse a transaction that no
-- node would take, the fakes went on taking every one, and a sync that
-- failed for good on such a transaction passed every test. Here the store
-- is the real one, and so are the nodes behind it: every signature hw
-- makes is checked by a node, and a reorganisation is one a node made.
--
-- A regtest chain has rules that cost a timeout each to find. They are in
-- @regtest\/README.md@, and the functions here keep them:
--
-- * a chain that replaces another must be longer, since a node keeps the
--   chain it saw first until another has more work ('takeOff');
-- * the store learns of a block and of a transaction a moment after its
--   node, so every change waits for the store ('waitSynced');
-- * the store says up to a second late that a reorganisation or its own
--   start left its mempool short, so the wait after either takes only
--   what the store says after it ('mempoolMayFallShort');
-- * the wallet of a node puts its own transactions back in its mempool at
--   start, so a transaction a node must forget pays an address outside it
--   ('forgetMempool', 'outsideAddress').
--
-- Every test has one or two empty chains of its own ('onChain', 'onChains').
-- The clock of each node is set, and every block has a time that follows
-- from its height alone, so that heights, times and amounts are the same on
-- every run.
-- The clock starts on 1 January 2026, which is long ago for hw: it then
-- takes a lock time of 0 with @--yes@, where it would otherwise take an
-- earlier block one time in ten. What still varies is the id of a payment
-- with change, since hw shuffles its outputs. No test states one.
module Haskoin.Wallet.RegtestUtils
  ( -- * The chains
    Regtest,
    Chain (..),
    networkOf,
    onChain,
    onChains,
    storeOf,

    -- * Histories
    withPaidWallet,
    withTwoComputers,
    withPayer,
    Received (..),
    withReceived,
    replaceWithRival,
    firstChainBack,
    withSignerAndOnline,
    withManyPayments,
    withCoinsOfKey,
    withTokenWallet,

    -- * A wallet on the chains
    withHomeOn,
    withWallet,
    recoverWith,
    receiveOn,
    syncNow,
    pay,
    payUnseen,
    payWithSend,
    payAll,
    payAllWithSendAll,
    prepared,
    signedBy,
    sent,
    replacedWith,
    payOffline,
    sweep,
    keyFileIn,
    txsOn,
    coinsOn,
    locksOn,
    spendableOf,
    pendingOf,
    deadOn,
    notPublishedOn,
    notListedOn,
    conflictedOn,
    sentAgainOn,
    tokenCoinsOn,
    notSyncedOn,
    syncedOn,
    errorOf,

    -- * The nodes
    rpc,
    heightOf,
    mempoolOf,
    minerAddress,
    outsideAddress,
    otherOutsideAddress,
    outsideKey,
    outsideKeyUncompressed,
    outsideKeyLegacy,
    outsideKeyLegacyUncompressed,
    outsideKeySegwit,
    outsideKeyNested,
    outsideScriptAddress,
    outsideCashScriptAddress,
    outsideSegwitScriptAddress,
    outsideTaprootAddress,
    nodeFeeOf,
    lockTimeOf,
    rawTxOf,
    sendRawTx,
    mine,
    mineNow,
    mineTo,
    mineLeavingMempool,
    payFromNode,
    payTokensFromNode,
    tokensOf,
    raiseFeeFromNode,
    takeOff,
    giveBack,
    forgetMempool,
    restartNode,
    startAgain,
    waitGeneration,
    waitSynced,

    -- * The services
    Service (..),
    stopService,
    startStoreAgain,
    startStoreWith,
    waitForNodeLost,

    -- * JSON
    field,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Bytewise.Json as Json
import qualified Data.Bytewise.Json.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import Haskoin (OutPoint (..), txHashToHex)
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Database.Coin (CoinLock)
import Haskoin.Wallet.Database.Portfolio (Place (..))
import Haskoin.Wallet.Database.TxInfo (ChainStatus (..), ListedTx (..), PendingStatus (..), TxInfo (..), TxStatus (..), TxSummary (..), TxType, pendingShownHash, pendingSigned)
import Haskoin.Wallet.Failure (failureText)
import Haskoin.Wallet.HwTestUtils
  ( awayOnce,
    hwJson,
    setConfigKey,
    setDefaultNetwork,
    setShownNetworks,
    useStoreOf,
    withHome,
  )
import Haskoin.Wallet.Keys (MnemonicPass)
import Haskoin.Wallet.RegtestPrograms (bitcoinCashNode, bitcoinCore, haskoinStore, valkey)
import Haskoin.Wallet.Sync (SyncRes (..))
import Haskoin.Wallet.TestUtils (testMnemonic, testMnemonic2)
import Haskoin.Wallet.Workflow.TestUtils (answer, coinsShown, listedRows, newPortfolioOf, nosigOf, placedInfo, receiveWith, seedOnceOf, txOf, txidOf)
import Network.HTTP.Client (HttpException, Manager, ManagerSettings (managerIdleConnectionCount), RequestBody (RequestBodyLBS), applyBasicAuth, defaultManagerSettings, httpLbs, method, newManager, parseRequest, requestBody, requestHeaders, responseBody, responseHeaders, responseStatus)
import Network.HTTP.Types (hContentType, statusCode, statusIsSuccessful)
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Numeric.Natural (Natural)
import System.Directory (createDirectory, doesDirectoryExist, removePathForcibly)
import System.FilePath ((</>))
import Test.Hspec (Expectation, shouldReturn)
import Testbed (Program, Ready (..), Server, Workspace, folder, freePort, kill, start, stop, withWorkspace)
import qualified Toml
import UnliftIO.Async (mapConcurrently_)

{- The chains -}

-- | One of the two chains
data Chain
  = -- | The regtest chain of Bitcoin Core, which hw calls btcreg
    Btc
  | -- | The regtest chain of Bitcoin Cash Node, which hw calls bchreg
    Bch
  deriving (Eq, Show)

-- | The name hw gives the network of a chain, as @--network@ takes it
networkOf :: Chain -> String
networkOf Btc = "btcreg"
networkOf Bch = "bchreg"

-- | The short name of a chain, in the messages of a failure
chainName :: Chain -> String
chainName Btc = "btc"
chainName Bch = "bch"

-- | The chain or chains of a test
data Regtest = Regtest
  { -- | The chains started for this test, in order
    regtestChains :: [Chain],
    -- | The programs of each chain
    regtestServers :: Chain -> Servers,
    -- | The connections to the nodes and to the stores
    regtestManager :: Manager
  }

-- | The programs of one chain, which keep their ports and their folders when
-- they start again
data Servers = Servers
  { workspace :: Workspace,
    -- | The port of the RPC of the node
    rpcPort :: Int,
    storePort :: Int,
    -- | The programs that run
    running :: IORef [(Service, Server)],
    -- | The time the clock of the node is set to, to start the node again
    -- at that time: a node whose clock is two hours behind its best block
    -- refuses to start, since the block then comes from the future
    clock :: IORef Integer,
    -- | Whether the store may begin to lack transactions of its mempool, and
    -- say so up to a second late ('mempoolMayFallShort'): 'waitSynced' then
    -- looks at it a second time
    lateNews :: IORef Bool
  }

-- | One of the programs of a chain
data Service = Valkey | Node | Store
  deriving (Eq, Show)

-- | Run a test on one empty chain of its own, with the clock of its node at
-- its start. The programs end with the test.
onChain :: Chain -> (Regtest -> IO ()) -> Expectation
onChain chain = on [chain]

-- | Run a test on two empty chains of its own, with the clock of both nodes
-- at its start. The programs end with the test.
onChains :: (Regtest -> IO ()) -> Expectation
onChains = on [Btc, Bch]

-- | Run a test on the empty chains given, with the clock of each node at its
-- start. The programs end with the test.
on :: [Chain] -> (Regtest -> IO ()) -> Expectation
on active test =
  withAll active [] $ \started -> do
    -- No connection is kept between two requests: a program that started
    -- again does not know it
    manager <- newManager defaultManagerSettings {managerIdleConnectionCount = 0}
    let serversOf chain = case lookup chain started of
          Just servers -> servers
          Nothing -> error ("The chain " <> chainName chain <> " was not started for this test")
        chains = Regtest {regtestChains = active, regtestServers = serversOf, regtestManager = manager}
    startAgain chains
    test chains
  where
    withAll [] acc use = use (reverse acc)
    withAll (chain : rest) acc use = withServers $ \servers -> withAll rest ((chain, servers) : acc) use
    withServers use = withWorkspace $ \space -> do
      nodePort <- freePort space
      port <- freePort space
      servers <- Servers space nodePort port <$> newIORef [] <*> newIORef epoch <*> newIORef False
      createDirectory (nodeFolder servers)
      -- The store reads this file too, to find its node
      writeFile (nodeFolder servers </> "bitcoin.conf") . unlines $
        ["regtest=1", "[regtest]", "rpcbind=127.0.0.1", "rpcallowip=127.0.0.1", "rpcport=" <> show servers.rpcPort]
      use servers

-- | Start the chains of the test from their first block, with nothing of what
-- they held before, and the clock of each node at its start. Every test begins
-- with this. A test also calls it to put a new chain under a wallet that has a
-- history: the stores keep their addresses.
startAgain :: Regtest -> IO ()
startAgain chains = mapConcurrently_ fresh (regtestChains chains)
  where
    fresh chain = do
      let servers = regtestServers chains chain
      mapM_ (kill . snd) =<< readIORef servers.running
      writeIORef servers.running []
      removePathForcibly (chainFolder servers)
      removePathForcibly (storeFolder servers)
      writeIORef servers.clock epoch
      startValkey servers
      startNode chains chain []
      startStore chains chain Nothing defaultTxAge
      waitSynced chains chain

{- The programs -}

-- | The data folder of the node of a chain, the folder of its regtest chain
-- there, and the folder of the store
nodeFolder, chainFolder, storeFolder :: Servers -> FilePath
nodeFolder servers = folder servers.workspace </> ".bitcoin"
chainFolder servers = nodeFolder servers </> "regtest"
storeFolder servers = folder servers.workspace </> "store"

-- | The socket of the Valkey of a chain
valkeySocket :: Servers -> FilePath
valkeySocket servers = folder servers.workspace </> "valkey"

-- | Start a program of a chain, and wait until it is ready
startService :: Servers -> Service -> Program -> [String] -> Ready -> IO ()
startService servers service program arguments ready = do
  server <- start servers.workspace program arguments ready
  modifyIORef' servers.running ((service, server) :)

-- | Ask a program of a chain to end, and wait until it has: a node writes its
-- mempool to its folder, and a store closes its database
stopService :: Regtest -> Chain -> Service -> IO ()
stopService chains chain service = do
  let servers = regtestServers chains chain
  found <- lookup service <$> readIORef servers.running
  case found of
    Nothing -> ioError (userError ("The " <> show service <> " of " <> chainName chain <> " does not run"))
    Just server -> stop server >> modifyIORef' servers.running (filter ((/= service) . fst))

-- | Start the Valkey of a chain, the Redis of its store, with nothing saved
-- to disk.
--
-- It evicts the keys that expire, the least used first (@volatile-lru@):
-- haskoin-store refuses to start on a Redis that never evicts,
-- whose cache of extended keys would grow without end.
startValkey :: Servers -> IO ()
startValkey servers =
  startService servers Valkey valkey arguments (Prints "Ready to accept connections")
  where
    arguments =
      ["--port", "0", "--unixsocket", valkeySocket servers]
        <> ["--save", "", "--appendonly", "no"]
        <> ["--maxmemory", "128mb", "--maxmemory-policy", "volatile-lru"]

-- | Start the node of a chain, with its clock at the time it was set to and
-- more options, such as @-minrelaytxfee=0.0002@, and give it its wallet.
--
-- The node has no peers. Its last block is always old, as the clock of the
-- tests is in 2026 and the first block of regtest of 2011; @-maxtipage@ of
-- some sixty years keeps it out of its initial block download. It tells its
-- store of each block and transaction over ZeroMQ, with the topics the store
-- reads.
--
-- Bitcoin Cash Node makes and loads a wallet of its own; Bitcoin Core loads
-- none until it is told to, and the tests make it one, @miner@, at the start
-- of a chain. Its wallet is made with the clock of the node, which then holds
-- every block of the chain as one that it may hold coins of.
startNode :: Regtest -> Chain -> [String] -> IO ()
startNode chains chain more = do
  let servers = regtestServers chains chain
  time <- readIORef servers.clock
  -- Both nodes print this line once their RPC answers
  startService servers Node program (arguments servers time) (Prints "Done loading")
  wallets <- rpc chains chain "listwallets" []
  when (wallets == Json.Array mempty) $ do
    made <- doesDirectoryExist (chainFolder servers </> "wallets" </> "miner")
    void $ rpc chains chain (if made then "loadwallet" else "createwallet") [Json.String "miner"]
  where
    program = case chain of
      Btc -> bitcoinCore
      Bch -> bitcoinCashNode
    arguments servers time =
      [ "-printtoconsole",
        "-server",
        "-listen=0",
        "-txindex=1",
        "-fallbackfee=0.0002",
        "-dbcache=16",
        "-maxmempool=16",
        "-maxtipage=2000000000",
        "-mocktime=" <> show time,
        "-zmqpubhashtx=" <> zmq servers,
        "-zmqpubhashblock=" <> zmq servers
      ]
        <> ( case chain of
               -- each block connected and disconnected
               Btc -> ["-nodebuglogfile", "-zmqpubsequence=" <> zmq servers]
               -- releases of Bitcoin Cash Node stop serving RPC some
               -- months after they come out unless told not to
               Bch -> ["-expire=0", "-zmqpubhashds=" <> zmq servers]
           )
        <> more
    -- Bitcoin Core writes a Unix socket as unix:, Bitcoin Cash Node as ipc://
    zmq :: Servers -> String
    zmq servers = (if chain == Btc then "unix:" else "ipc://") <> folder servers.workspace </> "zmq"

-- | Start the store of a chain, with limits on the age of its last block and
-- of its last transaction, in seconds, and wait until it answers. With no
-- limit on the age of its last block, the store takes the one of its chain,
-- which on regtest is none: @max-age@ is @-1@ in its @/health@.
--
-- It has no prices, which would ask a server on the Internet. Its
-- Haskell runtime takes two cores and a small allocation area: by itself
-- it takes every core, and 64 MiB for each.
startStore :: Regtest -> Chain -> Maybe Int -> Int -> IO ()
startStore chains chain blockAge txAge = do
  mempoolMayFallShort chains chain
  startService servers Store haskoinStore arguments . Answers $ do
    answered <- storeJson chains chain "health"
    when (answered == Nothing) $ ioError (userError "The store does not answer")
  where
    servers = regtestServers chains chain
    arguments =
      ["--net", networkOf chain, "--dir", storeFolder servers]
        <> ["--host", "127.0.0.1", "--port", show servers.storePort]
        <> ["--redis-url", "unix:" <> valkeySocket servers]
        <> ["--tx-timeout", show txAge]
        <> concat [["--block-timeout", show limit] | Just limit <- [blockAge]]
        <> ["--no-blockchain-info"]
        <> ["+RTS", "-N2", "-A8m", "-RTS"]

-- | The limit of a store on the age of its last transaction, unless a test
-- sets another ('startStoreWith'): a hundred years. A regtest chain is as
-- old as its last test, and the store would otherwise call its mempool
-- check degraded.
defaultTxAge :: Int
defaultTxAge = 3153600000

-- | Wait until the check holds, or throw after two minutes, with what the
-- action given last says of it
waitUntil :: IO Bool -> IO String -> IO ()
waitUntil check why = do
  held <- heldWithin 120 check
  unless held $ why >>= \said -> ioError (userError (said <> ", after two minutes"))

-- | Try the check until it holds, more slowly each time, for the given
-- seconds at most: whether it held
heldWithin :: Double -> IO Bool -> IO Bool
heldWithin seconds check = do
  started <- getMonotonicTime
  let trying pause = do
        holds <- check
        late <- (> started + seconds) <$> getMonotonicTime
        -- The pause between two questions to a program that says nothing
        -- by itself
        if holds || late then return holds else threadDelay pause >> trying (min 200000 (2 * pause))
  trying 10000

{- The clock -}

-- | The time the clock of every node starts at: 1 January 2026, 00:00:00
-- UTC
epoch :: Integer
epoch = 1767225600

-- | Set the clock of the node of a chain, and keep the time, to start the
-- node again at that time
setClock :: Regtest -> Chain -> Integer -> IO ()
setClock chains chain time = do
  void $ rpc chains chain "setmocktime" [Json.Number (fromIntegral time)]
  writeIORef (regtestServers chains chain).clock time

{- The nodes -}

-- | Call a method of the node of a chain, which must succeed
rpc :: Regtest -> Chain -> Text -> [Json.Value] -> IO Json.Value
rpc chains chain name params = do
  let servers = regtestServers chains chain
  request <- parseRequest ("http://127.0.0.1:" <> show servers.rpcPort <> "/")
  -- The node writes a new cookie each time it starts
  (user, password) <- Char8.break (== ':') <$> ByteString.readFile (chainFolder servers </> ".cookie")
  let body = Json.object ["jsonrpc" Json..= ("1.0" :: Text), "id" Json..= ("test" :: Text), "method" Json..= name, "params" Json..= params]
      posted =
        applyBasicAuth user (ByteString.drop 1 password) $
          request {method = "POST", requestBody = RequestBodyLBS (Json.encode body), requestHeaders = [("Content-Type", "text/plain")]}
  response <- httpLbs posted (regtestManager chains)
  case Json.decode (responseBody response) of
    Just answered
      | Just result <- field "result" answered, field "error" answered `elem` [Nothing, Just Json.Null] -> return result
      | Just failure <- field "error" answered -> ioError (userError (Text.unpack name <> " failed on the node of " <> chainName chain <> ": " <> show failure))
    _ -> ioError (userError ("The node of " <> chainName chain <> " gave no answer to " <> Text.unpack name))

-- | A field of a JSON object
field :: Text -> Json.Value -> Maybe Json.Value
field key (Json.Object object) = KeyMap.lookup (key) object
field _ _ = Nothing

-- | A JSON text
textOf :: Json.Value -> Text
textOf (Json.String text) = text
textOf other = Text.pack (show other)

-- | The texts of a JSON list
textsOf :: Json.Value -> [Text]
textsOf (Json.Array items) = textOf <$> toList items
textsOf _ = []

-- | A whole number of an answer of a node: a height, a size, or an amount
-- in satoshis
wholeNumber :: Json.Number -> Maybe Integer
wholeNumber n = toInteger <$> (Json.toBoundedInteger n :: Maybe Int64)

-- | The height of the best block of the node of a chain
heightOf :: Regtest -> Chain -> IO Integer
heightOf chains chain = do
  count <- rpc chains chain "getblockcount" []
  case count of
    Json.Number n | Just height <- wholeNumber n -> return height
    other -> ioError (userError ("Not a height: " <> show other))

-- | The ids of the transactions in the mempool of the node of a chain
mempoolOf :: Regtest -> Chain -> IO [Text]
mempoolOf chains chain = textsOf <$> rpc chains chain "getrawmempool" []

-- | A new address of the wallet of the node of a chain, which mines and
-- pays the wallets of the tests
minerAddress :: Regtest -> Chain -> IO Text
minerAddress chains chain = textOf <$> rpc chains chain "getnewaddress" []

-- | An address that no wallet of the tests holds, the wallets of the
-- nodes included, for a payment that is nobody's. A node forgets a
-- transaction that pays it, where it would put back one that pays its own
-- wallet ('forgetMempool'). Its key hash is twenty bytes of 0x11, so
-- nobody has its key. It is the same address on both chains, written in
-- the form of each: hw refuses the legacy form for a payment on Bitcoin
-- Cash.
outsideAddress :: Chain -> String
outsideAddress Btc = "mh5CE8Nbj38iND267s4XnvhSmhDW7yWc6Q"
outsideAddress Bch = "bchreg:qqg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zy8lyg7mcr"

-- | Another address that nobody holds: its key hash is twenty bytes of
-- 0x22
otherOutsideAddress :: Chain -> String
otherOutsideAddress Btc = "midSACfDe3qAxJZZXA9gkwBZgPqJJUpy1w"
otherOutsideAddress Bch = "bchreg:qq3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygax8t2fxn"

-- | A private key that no wallet of the tests holds, as the owner of an
-- old wallet keeps one, for the sweeps: its 32 bytes are 0x01. This is
-- its text for a compressed public key, on the test networks. The
-- addresses of the key below are the ones Bitcoin Core derives from it
-- (@deriveaddresses@), so a sweep that finds a coin there, and that a
-- node takes, has matched the key and the address as a node does.
outsideKey :: String
outsideKey = "cMceqPhHedrhbcR9eXgzmfWy7kRqLyAxMYwFT6ABDWsiwUp9Nsq9"

-- | The same key, in its text for an uncompressed public key, as wallets
-- wrote keys until 2012
outsideKeyUncompressed :: String
outsideKeyUncompressed = "91bMom7Qi9oc2VsLBKHK5EFwrZVjfxmrFAxLb1GDjiCwpGS6u85"

-- | The legacy address of the compressed public key of 'outsideKey':
-- @pkh(KEY)@. The same address reads on both chains.
outsideKeyLegacy :: String
outsideKeyLegacy = "mrcNu71ztWjAQA6ww9kHiW3zBWSQidHXTQ"

-- | The legacy address of the uncompressed public key of 'outsideKey'. Its
-- input is 32 bytes longer than the one of a compressed key, 180 bytes.
outsideKeyLegacyUncompressed :: String
outsideKeyLegacyUncompressed = "mqitioYrN1kLMUngbCDV1k72uPJZe5x22N"

-- | The native SegWit address of 'outsideKey' on btcreg: @wpkh(KEY)@
outsideKeySegwit :: String
outsideKeySegwit = "bcrt1q0xcqpzrky6eff2g52qdye53xkk9jxkvrl4xfg5"

-- | The address of 'outsideKey' on btcreg for SegWit nested in a script
-- address: @sh(wpkh(KEY))@
outsideKeyNested :: String
outsideKeyNested = "2MvtZ4txAvbaWRW2gXRmmrcUpQfsqNgpfUm"

-- | An address of nobody on btcreg that pays the hash of a script: the
-- script that pays 'outsideKey', @sh(pk(KEY))@, as Bitcoin Core derives it
outsideScriptAddress :: String
outsideScriptAddress = "2MtPBzgKuhnYGEk67u43QtTkJE9rq2xpLnV"

-- | The same script address, as Bitcoin Cash Node writes it on bchreg
outsideCashScriptAddress :: String
outsideCashScriptAddress = "bchreg:pqx8nj3x8zx8zv9t4grekxtg9zy3r5m8wvxprwdr99"

-- | An address of nobody on btcreg that pays a SegWit script:
-- @wsh(pk(KEY))@
outsideSegwitScriptAddress :: String
outsideSegwitScriptAddress = "bcrt1q0g8nfnsvxzt8amgutgszrv0fxgwdn9yakprztj29sqzqhpw8gvuqfhcz2l"

-- | An address of nobody on btcreg that pays a Taproot key: @tr(KEY)@
outsideTaprootAddress :: String
outsideTaprootAddress = "bcrt1p33wm0auhr9kkahzd6l0kqj85af4cswn276hsxg6zpz85xe2r0y8s7hfsm7"

-- | What the node of a chain counts for a transaction of its mempool: its
-- fee in satoshis, and its size, in virtual bytes on Bitcoin and in bytes
-- on Bitcoin Cash. A node relays and mines by these two numbers, whatever
-- hw estimated before it signed.
nodeFeeOf :: Regtest -> Chain -> Text -> IO (Integer, Integer)
nodeFeeOf chains chain txid = do
  entry <- rpc chains chain "getmempoolentry" [Json.String txid]
  let sizeKey = case chain of
        Btc -> "vsize"
        Bch -> "size"
  case (field "base" =<< field "fees" entry, field sizeKey entry) of
    (Just (Json.Number fee), Just (Json.Number size))
      | Just satoshis <- wholeNumber (fee * 100000000), Just bytes <- wholeNumber size -> return (satoshis, bytes)
    _ -> ioError (userError ("The node of " <> chainName chain <> " gave no fee and size for " <> Text.unpack txid <> ": " <> show entry))

-- | The bytes of a transaction that the node of a chain has in its
-- mempool, in hex, to hand it back later
rawTxOf :: Regtest -> Chain -> Text -> IO Text
rawTxOf chains chain txid = textOf <$> rpc chains chain "getrawtransaction" [Json.String txid]

-- | Hand the node of a chain a transaction, in hex. Nothing waits for
-- the store here: a test that hands a node what the chain of the store
-- cannot hold yet mines the block that holds it next, and 'mine' waits.
sendRawTx :: Regtest -> Chain -> Text -> IO ()
sendRawTx chains chain raw = void $ rpc chains chain "sendrawtransaction" [Json.String raw]

-- | The lock time of a transaction, as the node of a chain reads it
lockTimeOf :: Regtest -> Chain -> Text -> IO Integer
lockTimeOf chains chain txid = do
  decoded <- rpc chains chain "getrawtransaction" [Json.String txid, Json.Bool True]
  case field "locktime" decoded of
    Just (Json.Number lockTime) | Just height <- wholeNumber lockTime -> return height
    _ -> ioError (userError ("The node of " <> chainName chain <> " gave no lock time for " <> Text.unpack txid))

-- | Mine blocks on a chain, paid to the wallet of its node, and wait for
-- the store
mine :: Regtest -> Chain -> Int -> IO ()
mine chains chain count = mineTo chains chain count =<< minerAddress chains chain

-- | Mine blocks on a chain, paid to the address, and wait for the store.
-- The clock of the node is first set ten minutes for each block after its
-- start, so that the blocks of one call share the time of the last.
--
-- The blocks come 50 at most at once, with a wait for the store after
-- each 50. A store that moves by more than 50 blocks at once starts its
-- shared mempool again about a second after it said that its mempool is
-- synced, and says that it is loading for ten seconds more: a wait that
-- ended in between let hw be refused.
mineTo :: Regtest -> Chain -> Int -> Text -> IO ()
mineTo chains chain count address = do
  height <- heightOf chains chain
  setClock chains chain (epoch + 600 * (height + fromIntegral count))
  forM_ (steps count) $ \step -> do
    void $ rpc chains chain "generatetoaddress" [Json.Number (fromIntegral step), Json.String address]
    waitSynced chains chain
  where
    steps n
      | n <= 50 = [n]
      | otherwise = 50 : steps (n - 50)

-- | Mine one block dated now, by the clock of this computer, and wait for
-- the store. Every other block of the tests is dated in January 2026,
-- which is long ago for hw: it takes such a chain for one that stopped,
-- and gives its payments no lock time. After this block the chain is
-- fresh, and hw sets the lock time it sets on a live network.
mineNow :: Regtest -> Chain -> IO ()
mineNow chains chain = do
  now <- round <$> getPOSIXTime
  setClock chains chain now
  address <- minerAddress chains chain
  void $ rpc chains chain "generatetoaddress" [Json.Number 1, Json.String address]
  waitSynced chains chain

-- | Mine blocks that leave the mempool of the node as it is, and wait for
-- the store. Bitcoin Core is told what a block holds. Bitcoin Cash Node
-- cannot be, so every transaction of its mempool is first made the last a
-- miner would take, and is given its place back afterwards.
mineLeavingMempool :: Regtest -> Chain -> Int -> IO ()
mineLeavingMempool chains chain count = do
  address <- minerAddress chains chain
  height <- heightOf chains chain
  setClock chains chain (epoch + 600 * (height + fromIntegral count))
  case chain of
    Btc -> forM_ [1 .. count] $ \_ -> rpc chains chain "generateblock" [Json.String address, Json.Array mempty]
    Bch -> do
      held <- mempoolOf chains chain
      forM_ held $ \txid -> rpc chains chain "prioritisetransaction" [Json.String txid, Json.Number 0, Json.Number (-100000000000)]
      void $ rpc chains chain "generatetoaddress" [Json.Number (fromIntegral count), Json.String address]
      forM_ held $ \txid -> rpc chains chain "prioritisetransaction" [Json.String txid, Json.Number 0, Json.Number 100000000000]
  waitSynced chains chain

-- | Pay an address from the wallet of the node of a chain, an amount in
-- satoshis, and wait for the store. Returns the id of the payment. The
-- wallet of the node needs coins a hundred blocks old first.
payFromNode :: Regtest -> Chain -> Text -> Word64 -> IO Text
payFromNode chains chain address satoshis = do
  txid <- textOf <$> rpc chains chain "sendtoaddress" [Json.String address, Json.Number (fromIntegral satoshis / 100000000)]
  waitSynced chains chain
  return txid

-- | Pay an address of bchreg a coin that holds 100 tokens (CashTokens),
-- with an amount in satoshis, from the wallet of the node, and wait for
-- the store. Returns the coin, as @TXID:INDEX@.
--
-- The wallet of Bitcoin Cash Node has no command that sends tokens, so
-- the node builds the transaction from its parts. The tokens are of a
-- new category, which the network names after a coin the transaction
-- spends, and that coin must be the first output of its own transaction.
-- A mined coin always is, and the node needs one a hundred blocks old.
-- The transaction pays a fee of 1000 satoshis, and its change goes back
-- to the node.
payTokensFromNode :: Regtest -> Text -> Word64 -> IO String
payTokensFromNode chains address satoshis = do
  held <- rpc chains Bch "listunspent" []
  (spent, coinSatoshis) <- case [(txid, sats) | coin <- toList' held, Just (Json.String txid) <- [field "txid" coin], field "vout" coin == Just (Json.Number 0), Just (Json.Number value) <- [field "amount" coin], Just sats <- [wholeNumber (value * 100000000)]] of
    first : _ -> return first
    [] -> ioError (userError "The wallet of the node of bch holds no coin that can start a category of tokens: mine 101 blocks first")
  change <- minerAddress chains Bch
  let bch sats = Json.Number (fromIntegral (sats :: Integer) / 100000000)
      inputs = [Json.object ["txid" Json..= spent, "vout" Json..= (0 :: Int)]]
      tokens = Json.object ["category" Json..= spent, "amount" Json..= (100 :: Int)]
      outputs =
        [ Json.object [address Json..= Json.object ["amount" Json..= bch (fromIntegral satoshis), "tokenData" Json..= tokens]],
          Json.object [change Json..= bch (coinSatoshis - fromIntegral satoshis - 1000)]
        ]
  raw <- rpc chains Bch "createrawtransaction" [Json.toJSON inputs, Json.toJSON outputs]
  signed <- rpc chains Bch "signrawtransactionwithwallet" [raw]
  hex <- maybe (ioError (userError ("The node of bch signed no transaction: " <> show (Json.encode signed)))) return (field "hex" signed)
  txid <- textOf <$> rpc chains Bch "sendrawtransaction" [hex]
  waitSynced chains Bch
  return (Text.unpack txid <> ":0")
  where
    toList' (Json.Array items) = toList items
    toList' _ = []

-- | How many tokens the node of bchreg has in a coin, given as
-- @TXID:INDEX@: nothing when the coin is spent, or holds no tokens. The
-- node gives the number as a text.
tokensOf :: Regtest -> String -> IO (Maybe Text)
tokensOf chains coin = do
  let (txid, index) = break (== ':') coin
  unspent <- rpc chains Bch "gettxout" [Json.String (Text.pack txid), Json.Number (fromIntegral (read (drop 1 index) :: Int))]
  return (textOf <$> (field "amount" =<< field "tokenData" unspent))

-- | Have the wallet of the node of btcreg raise the fee of a payment it
-- made that no block holds yet, and wait for the store. The node
-- replaces the payment by one that pays the same address the same amount,
-- with another id, which is returned. Only Bitcoin replaces a payment.
raiseFeeFromNode :: Regtest -> Text -> IO Text
raiseFeeFromNode chains txid = do
  raised <- rpc chains Btc "bumpfee" [Json.String txid]
  waitSynced chains Btc
  maybe (ioError (userError ("bumpfee gave no txid: " <> show raised))) (return . textOf) (field "txid" raised)

-- | Take the last blocks off the chain of a node. Their transactions go
-- back to its mempool, when they are still valid there. Returns the hash
-- of the lowest block taken off, for 'giveBack'.
--
-- The store does not follow: it keeps the chain it has until its node
-- shows one with more work. So mine more blocks afterwards than were
-- taken off, and nothing waits for the store here. Take off fewer than
-- 50: 'mineTo' waits for the store after each 50 blocks, and the store
-- is not on the chain of its node until that chain is the longer. The
-- wait that then finds the store on the new chain looks at it twice
-- ('mempoolMayFallShort').
takeOff :: Regtest -> Chain -> Int -> IO Text
takeOff chains chain count = do
  mempoolMayFallShort chains chain
  height <- heightOf chains chain
  lowest <- textOf <$> rpc chains chain "getblockhash" [Json.Number (fromIntegral (height - fromIntegral count + 1))]
  void $ rpc chains chain "invalidateblock" [Json.String lowest]
  return lowest

-- | Give a node back the blocks 'takeOff' took off, from the lowest one
giveBack :: Regtest -> Chain -> Text -> IO ()
giveBack chains chain lowest = do
  mempoolMayFallShort chains chain
  void $ rpc chains chain "reconsiderblock" [Json.String lowest]

-- | Make the node of a chain forget its mempool: it stops, its file of
-- the mempool is deleted, and it starts again with its clock where it
-- was. This waits until its store is in step with it: the store holds what
-- its node holds, and drops what its node forgot.
forgetMempool :: Regtest -> Chain -> IO ()
forgetMempool chains chain = do
  stopService chains chain Node
  removePathForcibly (chainFolder (regtestServers chains chain) </> "mempool.dat")
  startNode chains chain []
  waitSynced chains chain

-- | Start the node of a chain again with more options, such as
-- @-minrelaytxfee=0.0002@, with its clock where it was, and wait for its
-- store. The node keeps its mempool, which it writes to its folder when
-- it stops. The options last until the node next starts.
restartNode :: Regtest -> Chain -> String -> IO ()
restartNode chains chain more = do
  stopService chains chain Node
  startNode chains chain (words more)
  waitSynced chains chain

-- | Wait until the store of a chain has the best block of its node, holds
-- the mempool of its node and no more, says it is healthy, and says that
-- its mempool has every transaction of its node. hw
-- refuses a store that says less of its mempool
-- ('Haskoin.Wallet.Store.mempoolLoading').
--
-- After a change that may leave the mempool of the store short for a
-- moment ('mempoolMayFallShort'), the store is in step only once what it
-- says is news from after the change: it has said that its mempool is
-- short, or 'newsAge' has passed since it was first found in step.
waitSynced :: Regtest -> Chain -> IO ()
waitSynced chains chain = do
  saidShort <- newIORef False
  let health = do
        answered <- fromStore "health"
        when (saysShort answered) $ writeIORef saidShort True
        return answered
      inStep = waitUntil (null <$> behind health) $ do
        why <- behind health
        return ("The store of " <> chainName chain <> " is not in step with its node: " <> unwords why)
  inStep
  late <- atomicModifyIORef' (regtestServers chains chain).lateNews (False,)
  when late $ do
    _ <- heldWithin newsAge (health >> readIORef saidShort)
    inStep
  where
    -- What the store is behind in, each as a few words: nothing when it
    -- is in step. The store is also asked for each transaction of the
    -- mempool of its node by its id, which it answers from its database:
    -- its list of the mempool may be ahead of that by a moment, and a
    -- wallet that synced in that moment saw the transaction dead.
    behind askHealth = do
      best <- textOf <$> rpc chains chain "getbestblockhash" []
      pool <- mempoolOf chains chain
      storeBest <- fromStore "block/best?notx=true"
      storePool <- fromStore "mempool"
      held <- if null pool then return (Just (Json.Array mempty)) else fromStore ("transactions?txids=" <> Text.unpack (Text.intercalate "," pool))
      health <- askHealth
      let live = [textOf txid | Just (Json.Array txs) <- [held], tx <- toList txs, field "deleted" tx /= Just (Json.Bool True), Just txid <- [field "txid" tx]]
          missing = filter (`notElem` live) pool
          listed = sort [txidIn tx | Just (Json.Array txs) <- [storePool], tx <- toList txs]
          mempoolRead = [() | check <- checksOf "mempool" health, all (says check) ["synced", "primed"], not (says check "dirty")]
      return $
        ["its best block is " <> maybe "unknown" show (field "hash" =<< storeBest) <> " and the node has " <> Text.unpack best <> "." | (field "hash" =<< storeBest) /= Just (Json.String best)]
          <> ["its mempool lists " <> show listed <> " and the node has " <> show (sort pool) <> "." | listed /= sort pool]
          <> ["it has no transaction " <> Text.unpack (Text.intercalate ", " missing) <> "." | not (null missing)]
          <> ["its health check says " <> maybe "nothing" (show . Json.encode) health <> "." | (field "ok" =<< health) /= Just (Json.Bool True)]
          <> ["its mempool lacks transactions: " <> show (Json.encode (checksOf "mempool" health <> checksOf "fleet" health)) <> "." | null mempoolRead || saysShort health]
    -- Whether a store says that its mempool is short of what a change
    -- took out: a reorganisation, or a start of the mempool that the
    -- stores of a fleet share
    saysShort health = or [says check key | (kind, key) <- [("mempool", "restoring"), ("fleet", "rebuilding")], check <- checksOf kind health]
    checksOf kind health = [check | Just (Json.Array checks) <- [field "checks" =<< health], check <- toList checks, field "type" check == Just (Json.String kind)]
    says check key = (field key =<< field "data" check) == Just (Json.Bool True)
    -- An entry of the mempool of a store, as a txid or as an object
    -- with one
    txidIn tx = maybe (textOf tx) textOf (field "txid" tx)
    fromStore = storeJson chains chain

-- | Note that the store of a chain may begin to lack transactions of its
-- mempool: it starts, and fills the mempool that the stores of a fleet
-- share from nothing (@rebuilding@ of its check @fleet@), or its node
-- replaces blocks, which takes transactions out of that mempool until the
-- store has read the mempool of its node again (@restoring@ of its check
-- @mempool@). hw refuses a store that says either.
--
-- A Haskoin Store 4 says both from a view of the shared mempool that it
-- keeps in memory, 'newsAge' old at most, where a Haskoin Store 3 asked
-- Valkey for each answer. So for a moment after the change the store has
-- the block of its node and still says that it lacks nothing, and for a
-- moment more it says that it lacks something when it no longer does. A
-- sync in the second moment is refused, and one in the first may read a
-- mempool without what the change took out. 'waitSynced' therefore takes
-- the word of the store of a chain noted here only when it is news from
-- after the change. The word that its mempool is short is such news, and
-- so is all the store says after that word. A store that never says so,
-- because its mempool was whole again before it looked, is asked again
-- 'newsAge' after it was first found in step.
mempoolMayFallShort :: Regtest -> Chain -> IO ()
mempoolMayFallShort chains chain = writeIORef (regtestServers chains chain).lateNews True

-- | Wait until the store of a chain names the generation of its mempool
-- ('Haskoin.Wallet.Store.mempoolGeneration'). A new store
-- names none until its mempool has held a transaction, and says so from a
-- view up to 'newsAge' old. hw refuses such a store when a sync finds a
-- transaction gone.
waitGeneration :: Regtest -> Chain -> IO ()
waitGeneration chains chain =
  waitUntil (names <$> storeJson chains chain "health") $
    return ("The store of " <> chainName chain <> " names no generation of its mempool")
  where
    names health =
      or
        [ True
        | Just (Json.Array checks) <- [field "checks" =<< health],
          check <- toList checks,
          field "type" check == Just (Json.String "fleet"),
          Just (Json.String _) <- [field "generation" =<< field "data" check]
        ]

-- | The age, in seconds, past which a Haskoin Store 4 no longer answers
-- from its view of the shared mempool: the freshness window of
-- @docs\/design\/pool-view-cache.md@ of haskoin-store. The store says nothing
-- when its view is renewed, so this is a time, and not an event.
newsAge :: Double
newsAge = 1

-- | The JSON answer of the store of a chain to the path given, after its
-- address: nothing while the store does not answer, as when it is
-- starting. A health check that fails answers 503, with its report.
storeJson :: Regtest -> Chain -> String -> IO (Maybe Json.Value)
storeJson chains chain path = do
  request <- parseRequest (storeOf chains chain <> path)
  answered <- try (httpLbs request (regtestManager chains))
  return $ case answered of
    Right response | statusCode (responseStatus response) `elem` [200, 503] -> Json.decode (responseBody response)
    Right _ -> Nothing
    Left failure -> const Nothing (failure :: HttpException)

{- The services -}

-- | Start a store that was stopped ('stopService'), and wait until it is
-- in step with its node
startStoreAgain :: Regtest -> Chain -> IO ()
startStoreAgain chains chain = startStore chains chain Nothing defaultTxAge >> waitSynced chains chain

-- | Start the store of a chain again with other limits on the age of its
-- last block and of its last transaction, in seconds ('startStore'),
-- and wait until it is ready: its health has checks, none of type
-- @preparation@, which a store has while it waits for its node, and it
-- follows its node. On a quiet chain, it then says it is not healthy when
-- its last block is too old. A last transaction too old makes its mempool
-- check degraded, which fails nothing.
startStoreWith :: Regtest -> Chain -> Maybe Int -> Int -> IO ()
startStoreWith chains chain blockAge txAge = do
  stopService chains chain Store
  startStore chains chain blockAge txAge
  waitUntil (ready <$> storeJson chains chain "health") $
    return ("The store of " <> chainName chain <> " is not ready again")
  where
    -- Past its preparation, and past what every start fails for a moment:
    -- the check of its node, while it checks its chain against the node,
    -- and the best block of the node, which it has not heard yet. A test
    -- then reads the one reason it is about.
    ready health = case field "checks" =<< health of
      Just (Json.Array checks) ->
        not (null checks)
          && all ((/= Just (Json.String "preparation")) . field "type") checks
          && and [field "ok" check == Just (Json.Bool True) | check <- toList checks, field "type" check == Just (Json.String "node")]
          && and [(field "headers" =<< field "data" check) `notElem` [Nothing, Just Json.Null] | check <- toList checks, field "type" check == Just (Json.String "blocks")]
      _ -> False

-- | Wait until the store of a chain says that its node does not answer:
-- @rpc@ of its check of the node is false.
--
-- A store first notices that the messages of its node stopped, and fails
-- the check for that alone: it then says that it owes a check of its
-- chain, as after a start, and still that its node answers. It learns
-- that the node does not answer from the question that each request of
-- its health makes it ask the node, so the next request says so.
waitForNodeLost :: Regtest -> Chain -> IO ()
waitForNodeLost chains chain =
  waitUntil (lost <$> storeJson chains chain "health") $
    return ("The store of " <> chainName chain <> " does not say that its node does not answer")
  where
    lost health =
      or
        [ (field "rpc" =<< field "data" check) == Just (Json.Bool False)
        | Just (Json.Array checks) <- [field "checks" =<< health],
          check <- toList checks,
          field "type" check == Just (Json.String "node")
        ]

{- A wallet on the chains -}

-- | Run a test with the home of a wallet of the mnemonic, set up for the
-- chains: each started regtest network has its store, it shows only those
-- regtest networks, and the first of them is its default network. The
-- wallet has its portfolio0, made without the store.
withWallet :: Regtest -> MnemonicPass -> (FilePath -> IO a) -> IO a
withWallet chains mnemonic test =
  withHomeOn chains $ \home -> do
    newPortfolioOf home mnemonic
    test home

-- | Run a test with a home set up for the chains as 'withWallet' sets it
-- up, and no wallet in it: what recover starts from
withHomeOn :: Regtest -> (FilePath -> IO a) -> IO a
withHomeOn chains test =
  withHome $ \home -> do
    useStoreOf [] home ""
    let active = regtestChains chains
        shown = [Text.pack (networkOf chain) | chain <- active]
        defaultNet = case active of
          chain : _ -> Just (Text.pack (networkOf chain))
          [] -> Just "btcreg"
    forM_ active $ \chain -> useStore home chain (storeOf chains chain)
    setShownNetworks home shown
    setDefaultNetwork home defaultNet
    test home

-- | Point the hw of a home at a store for the network of a chain, and
-- leave the rest of its configuration as it is
useStore :: FilePath -> Chain -> String -> IO ()
useStore home chain url = setConfigKey home ("host-" <> Text.pack (networkOf chain)) (Toml.Text (Text.pack url))

-- | The address of the store of a chain, as the configuration of hw has
-- it and as the messages of hw name it
storeOf :: Regtest -> Chain -> String
storeOf chains chain = "http://127.0.0.1:" <> show (regtestServers chains chain).storePort <> "/"

-- | Run recover in a home with the mnemonic, and the options given, and
-- its answer
recoverWith :: FilePath -> MnemonicPass -> [String] -> IO Response
recoverWith home mnemonic options = hwJson home ("recover" : options) (seedOnceOf mnemonic)

-- | The next receiving address of a wallet on a chain, of the type given,
-- @bip44@ or @bip84@
receiveOn :: FilePath -> Chain -> String -> IO Text
receiveOn home chain kind = Text.pack <$> receiveWith home (["--network", networkOf chain] <> ["--type" | kind /= "bip44"] <> [kind | kind /= "bip44"])

-- | Sync a wallet, and its answer
syncNow :: FilePath -> IO Response
syncNow home = hwJson home ["sync"] []

-- | 'syncNow', which the store of a chain must not have refused: after
-- 'waitSynced', a store is healthy and in step, and stays so until
-- something changes. A sync whose answer a test reads only for the
-- wallet's state afterwards uses it, so that a refusal says so, rather
-- than a pending payment missing from the history. (A store before
-- haskoin-store 25100169 said it followed its node, after the node
-- started again, a moment before it began the check that it owed, and
-- 'waitSynced' could pass in that moment.)
syncedOn :: Chain -> FilePath -> IO Response
syncedOn chain home = do
  answered <- syncNow home
  notSyncedOn chain answered `shouldReturn` Nothing
  return answered

-- | Prepare a payment of a wallet on a chain, with the options of
-- preparetx after the recipients, and its nosigHash. The chains are old
-- for hw, so every payment takes @--yes@, and a lock time of 0.
prepared :: FilePath -> Chain -> [String] -> IO String
prepared home chain options = nosigOf =<< txOf =<< answer home (["preparetx", "--network", networkOf chain, "--yes"] <> options) []

-- | Sign a pending transaction of a wallet with its mnemonic, and its txid
signedBy :: FilePath -> MnemonicPass -> String -> IO String
signedBy home mnemonic nosig = txidOf =<< txOf =<< answer home ["signtx", nosig] (seedOnceOf mnemonic)

-- | Send a signed pending transaction of a wallet, and wait for the store
sent :: Regtest -> Chain -> FilePath -> String -> IO ()
sent chains chain home txid = do
  _ <- answer home ["broadcast", txid, "--yes"] []
  waitSynced chains chain

-- | Prepare, sign and send a payment of a wallet on a chain, and its txid
pay :: Regtest -> Chain -> FilePath -> MnemonicPass -> [String] -> IO String
pay chains chain home mnemonic options = do
  txid <- signedBy home mnemonic =<< prepared home chain options
  sent chains chain home txid
  return txid

-- | 'pay', with the store away for the sync that follows the sending
-- ('withStoreAwayAfterSending'). The payment is sent, and no sync has
-- seen it: the wallet holds it as pending and sent, and still lists the
-- coins it spent. The home names the store itself again afterwards.
payUnseen :: Regtest -> Chain -> FilePath -> MnemonicPass -> [String] -> IO String
payUnseen chains chain home mnemonic options = do
  txid <- signedBy home mnemonic =<< prepared home chain options
  withStoreAwayAfterSending chains chain $ \host -> do
    useStore home chain host
    _ <- answer home ["broadcast", txid, "--yes"] []
    useStore home chain (storeOf chains chain)
  waitSynced chains chain
  return txid

-- | Run a test with the address of a server in front of the store of a
-- chain. The server hands every request on to the store, and is away for
-- one question about its best block each time the store took a
-- transaction ('awayOnce'):
-- hw sends a transaction through it, and cannot sync after the sending.
-- The fake store of the workflow tests does the same
-- (@withChainAwayAfterSending@). Its address ends in the name of the
-- network, as the paths of the fake store do, which 'awayOnce' takes off:
-- a request of @\/btcreg\/block\/best@ goes to @block\/best@ of the store.
withStoreAwayAfterSending :: Regtest -> Chain -> (String -> IO a) -> IO a
withStoreAwayAfterSending chains chain test = do
  away <- newIORef False
  let prefix = "/" <> networkOf chain <> "/"
      handedOn req respond = do
        body <- Wai.strictRequestBody req
        let path = Text.unpack (decodeUtf8 (Wai.rawPathInfo req <> Wai.rawQueryString req))
        unless (prefix `isPrefixOf` path) $ ioError (userError ("The server in front of the store of " <> chainName chain <> " was asked " <> path <> ", outside " <> prefix))
        asked <- parseRequest (storeOf chains chain <> drop (length prefix) path)
        answered <-
          httpLbs
            asked
              { method = Wai.requestMethod req,
                requestBody = RequestBodyLBS body,
                requestHeaders = filter ((== hContentType) . fst) (Wai.requestHeaders req)
              }
            (regtestManager chains)
        when (Wai.requestMethod req == "POST" && statusIsSuccessful (responseStatus answered)) $ writeIORef away True
        respond $ Wai.responseLBS (responseStatus answered) (filter ((== hContentType) . fst) (responseHeaders answered)) (responseBody answered)
  testWithApplication (return (awayOnce away handedOn)) $ \port -> test ("http://127.0.0.1:" <> show port <> prefix)

-- | Make a payment of a wallet on a chain with send, the one command that
-- prepares it, signs it and sends it: its txid. The options are those of
-- 'pay', and the payment must be the same.
payWithSend :: Regtest -> Chain -> FilePath -> MnemonicPass -> [String] -> IO String
payWithSend chains chain home mnemonic options = do
  txid <- txidOf =<< txOf =<< answer home (["send", "--network", networkOf chain, "--yes"] <> options) (seedOnceOf mnemonic)
  waitSynced chains chain
  return txid

-- | Prepare, sign and send a payment of everything a wallet can spend on
-- a chain to one address, with the options of preparesendall, and its
-- txid. It has one output, so its txid is the same on every run.
payAll :: Regtest -> Chain -> FilePath -> MnemonicPass -> [String] -> IO String
payAll chains chain home mnemonic options = do
  nosig <- nosigOf =<< txOf =<< answer home (["preparesendall", "--network", networkOf chain, "--yes"] <> options) []
  txid <- signedBy home mnemonic nosig
  sent chains chain home txid
  return txid

-- | Send everything a wallet can spend on a chain to one address with
-- sendall, the one command that prepares the transaction, signs it and
-- sends it: its txid. The options are those of 'payAll', and the payment
-- must be the same.
payAllWithSendAll :: Regtest -> Chain -> FilePath -> MnemonicPass -> [String] -> IO String
payAllWithSendAll chains chain home mnemonic options = do
  txid <- txidOf =<< txOf =<< answer home (["sendall", "--network", networkOf chain, "--yes"] <> options) (seedOnceOf mnemonic)
  waitSynced chains chain
  return txid

-- | Prepare, sign and send the replacement of a payment at a higher fee
-- rate, as bumpfee makes it, and its txid
replacedWith :: Regtest -> Chain -> FilePath -> MnemonicPass -> String -> Natural -> IO String
replacedWith chains chain home mnemonic stuck feeRate = do
  nosig <- nosigOf =<< txOf =<< answer home ["bumpfee", stuck, "--fee-rate", show feeRate, "--yes"] []
  txid <- signedBy home mnemonic nosig
  sent chains chain home txid
  return txid

-- | Prepare a payment on the online computer, to a file, sign the file on
-- the signer with the test mnemonic, and send the signed file from the
-- online computer: the txid of the payment. The signer has no store, and
-- knows of the coins only what the file tells it.
payOffline :: Regtest -> Chain -> FilePath -> FilePath -> [String] -> IO String
payOffline chains chain signer online options = do
  let unsigned = online </> "unsigned.psbt"
      signed = signer </> "signed.psbt"
  _ <- answer online (["preparetx", "--network", networkOf chain, "--yes", "--output", unsigned] <> options) []
  txid <- txidOf =<< txOf =<< answer signer ["signtx", "--input", unsigned, "--output", signed] (seedOnceOf testMnemonic)
  _ <- answer online ["broadcast", "--input", signed, "--yes"] []
  waitSynced chains chain
  return txid

-- | Prepare a sweep in a wallet, with the options of preparesweep, sign
-- it with the keys of the file, and send it: its txid
sweep :: Regtest -> Chain -> FilePath -> FilePath -> [String] -> IO String
sweep chains chain home keyFile options = do
  nosig <- nosigOf =<< txOf =<< answer home ("preparesweep" : options) []
  txid <- txidOf =<< txOf =<< answer home ["signsweep", nosig, "--key-file", keyFile] []
  sent chains chain home txid
  return txid

-- | Write a private key to a file of a home, as the owner of an old
-- wallet keeps it, and give the path of the file
keyFileIn :: FilePath -> String -> IO FilePath
keyFileIn home key = do
  let file = home </> "keys.txt"
  writeFile file (key <> "\n")
  return file

-- | The transactions of the active portfolio of a wallet on a chain, the
-- newest first: the type of each, what it adds to the portfolio or takes
-- from it in satoshis, and its confirmations. An unconfirmed one has 0,
-- and a dead one none.
txsOn :: FilePath -> Chain -> IO [(TxType, Integer, Maybe Natural)]
txsOn home chain = do
  listed <- hwJson home ["txs", "--network", networkOf chain] []
  case listed of
    ResponseTxs groups -> return (row . listedTxInfo <$> listedRows groups)
    other -> fail ("Not a listing of transactions: " <> show other)
  where
    row info = (summaryType (txInfoSummary info), summaryAmount (txInfoSummary info), confirmationsOf (txInfoStatus info))
    confirmationsOf (OnChain status)
      | chainDead status = Nothing
      | otherwise = Just (chainConfirmations status)
    confirmationsOf (Pending _) = Nothing

-- | The dead transactions of the active portfolio of a wallet on a chain:
-- the txid of each, as typed, with the txids of the transactions that
-- replaced it
deadOn :: FilePath -> Chain -> IO [(String, [String])]
deadOn home chain = do
  listed <- hwJson home ["txs", "--network", networkOf chain] []
  case listed of
    ResponseTxs groups ->
      return [(typed (chainTxid status), typed <$> chainReplacedBy status) | tx <- listedRows groups, OnChain status <- [txInfoStatus (listedTxInfo tx)], chainDead status]
    other -> fail ("Not a listing of transactions: " <> show other)
  where
    typed = Text.unpack . txHashToHex

-- | The coins of the active portfolio of a wallet on a chain, the newest
-- first: the value of each in satoshis, its confirmations, and whether it
-- can be spent now
coinsOn :: FilePath -> Chain -> IO [(Word64, Natural, Bool)]
coinsOn home chain = do
  shown <- either fail return . coinsShown =<< hwJson home ["coins", "--network", networkOf chain] []
  return [(value, confirmations, spendable) | (_, value, confirmations, _, spendable) <- shown]

-- | The coins of the active portfolio of a wallet on a chain, the newest
-- first: each as lockcoin takes it, TXID:INDEX in full, and what locks it
locksOn :: FilePath -> Chain -> IO [(String, Maybe CoinLock)]
locksOn home chain = do
  shown <- either fail return . coinsShown =<< hwJson home ["coins", "--network", networkOf chain] []
  return [(Text.unpack (txHashToHex outpoint.hash) <> ":" <> show outpoint.index, lock) | (outpoint, _, _, lock, _) <- shown]

-- | What the active portfolio of a wallet can spend now on a chain, in
-- satoshis
spendableOf :: FilePath -> Chain -> IO Word64
spendableOf home chain = sum . map (\(value, _, _) -> value) . filter (\(_, _, spendable) -> spendable) <$> coinsOn home chain

-- | The pending transactions of a wallet: each by the id the listings
-- show, its txid once signed and its nosigHash before, as typed, with
-- whether it is signed, sent, and in conflict
pendingOf :: FilePath -> IO [(String, Bool, Bool, Bool)]
pendingOf home = do
  listed <- hwJson home ["pendingtxs"] []
  case listed of
    ResponsePendingTxs _ held -> return [state status | Pending status <- txInfoStatus . placedInfo <$> held]
    other -> fail ("Not the pending transactions: " <> show other)
  where
    state status = (Text.unpack (txHashToHex (pendingShownHash status)), pendingSigned status, pendingOnline status, pendingConflicted status)

-- | What a sync says of a chain in its answer, given what to read of the
-- result of each portfolio there
syncOnChain :: Chain -> (SyncRes -> a) -> Response -> IO [a]
syncOnChain chain reading = \case
  ResponseSync results _ _ _ _ -> return [reading result | result <- results, (placeNetwork (syncResPlace result)).name == networkOf chain]
  other -> fail ("Not the answer of a sync: " <> show other)

-- | The pending transactions that a sync sent again on a chain and that
-- the store did not publish: the txid of each, as typed, with what the
-- store said
notPublishedOn :: Chain -> Response -> IO [(String, String)]
notPublishedOn chain answered = do
  refused <- concat <$> syncOnChain chain syncResNotPublished answered
  return [(Text.unpack (txHashToHex txid), why) | (txid, why) <- refused]

-- | The pending transactions that a sync sent again on a chain, that the
-- store took and that it does not list: the txid of each, as typed, with
-- what hw says of it
notListedOn :: Chain -> Response -> IO [(String, String)]
notListedOn chain answered = do
  missing <- concat <$> syncOnChain chain syncResNotListed answered
  return [(Text.unpack (txHashToHex txid), why) | (txid, why) <- missing]

-- | How many pending transactions a sync found in conflict on a chain
conflictedOn :: Chain -> Response -> IO Natural
conflictedOn chain answered = sum <$> syncOnChain chain syncResConflicted answered

-- | How many pending transactions a sync sent again on a chain, which the
-- store published
sentAgainOn :: Chain -> Response -> IO Natural
sentAgainOn chain answered = sum <$> syncOnChain chain syncResRebroadcast answered

-- | The new coins that hold tokens, as a sync tells them on a chain: the
-- value of each in satoshis
tokenCoinsOn :: Chain -> Response -> IO [Word64]
tokenCoinsOn chain answered = concat <$> syncOnChain chain syncResTokenCoins answered

-- | The failure of the store of a chain that a sync left out, if any
notSyncedOn :: Chain -> Response -> IO (Maybe Text)
notSyncedOn chain = \case
  ResponseSync _ _ notSynced _ _ -> return (lookup (networkOf chain) [(net.name, Text.pack (failureText failure)) | (net, failure) <- notSynced])
  other -> fail ("Not the answer of a sync: " <> show other)

-- | The message of a command that failed
errorOf :: Response -> IO Text
errorOf (ResponseError message) = return (Text.pack (failureText message))
errorOf other = fail ("The command did not fail: " <> show other)

{- Histories -}

-- | Run a test with the wallet of the first test mnemonic, paid once on a
-- chain by the wallet of the node: 100000 satoshis at its first legacy
-- address, in block 102, which is the best block. The wallet is synced.
withPaidWallet :: Regtest -> Chain -> (FilePath -> IO a) -> IO a
withPaidWallet chains chain test = do
  mine chains chain 101
  withWallet chains testMnemonic $ \home -> do
    address <- receiveOn home chain "bip44"
    _ <- payFromNode chains chain address 100000
    mine chains chain 1
    _ <- syncNow home
    test home

-- | 'withPaidWallet', with a second computer that holds the same
-- mnemonic and is synced too: the home of each
withTwoComputers :: Regtest -> Chain -> (FilePath -> FilePath -> IO a) -> IO a
withTwoComputers chains chain test =
  withPaidWallet chains chain $ \home ->
    withWallet chains testMnemonic $ \other -> do
      _ <- syncNow other
      test home other

-- | Run a test with two computers of a payer, who holds the second test
-- mnemonic: the home of each. The payer mined the first block of the
-- chain, and its 50 coins are 101 blocks old, so they can be spent. Both
-- computers are synced.
withPayer :: Regtest -> Chain -> (FilePath -> FilePath -> IO a) -> IO a
withPayer chains chain test =
  withWallet chains testMnemonic2 $ \payer ->
    withWallet chains testMnemonic2 $ \other -> do
      address <- receiveOn payer chain "bip44"
      mineTo chains chain 1 address
      mine chains chain 100
      _ <- syncNow payer
      _ <- syncNow other
      test payer other

-- | A payment that its payer can still take back
data Received = Received
  { -- | The home of the wallet that was paid
    receivedHome :: FilePath,
    -- | The home of the other computer of the payer
    receivedRivalHome :: FilePath,
    -- | The transaction that computer holds, signed and not sent, which
    -- spends the coin of the payment to somebody else: its txid
    receivedRival :: String
  }

-- | Run a test with the wallet of the first test mnemonic, paid 100000
-- satoshis at its first legacy address by the payer of 'withPayer', in
-- block 102, which is the best block. The other computer of the payer
-- holds a rival of that payment: 40000 satoshis to an address of nobody,
-- at 20 satoshis per byte, from the same coin. The wallet is synced.
withReceived :: Regtest -> Chain -> (Received -> IO a) -> IO a
withReceived chains chain test =
  withPayer chains chain $ \payer other ->
    withWallet chains testMnemonic $ \home -> do
      address <- receiveOn home chain "bip44"
      rival <- signedBy other testMnemonic2 =<< prepared other chain [otherOutsideAddress chain <> ":0.0004", "--fee-rate", "20"]
      _ <- pay chains chain payer testMnemonic2 [Text.unpack address <> ":0.001", "--fee-rate", "10"]
      mine chains chain 1
      _ <- syncNow home
      test (Received home other rival)

-- | Replace the best block of a chain by three, where a rival of a
-- transaction of that block takes its place. The block is taken off, and
-- the node forgets its mempool, so the transaction is in none. Two empty
-- blocks make the new chain the longer one. The home given then sends the
-- rival it holds, and a third block
-- confirms it. Returns the hash of the block taken off, for
-- 'firstChainBack'.
replaceWithRival :: Regtest -> Chain -> FilePath -> String -> IO Text
replaceWithRival chains chain rivalHome rival = do
  lowest <- takeOff chains chain 1
  forgetMempool chains chain
  mine chains chain 2
  sent chains chain rivalHome rival
  mine chains chain 1
  return lowest

-- | Bring back the chain that 'replaceWithRival' replaced, longer than
-- the one that took its place: the three blocks of that one are taken
-- off, the block of the first chain is given back, and three blocks are
-- mined on top of it
firstChainBack :: Regtest -> Chain -> Text -> IO ()
firstChainBack chains chain lowest = do
  _ <- takeOff chains chain 3
  giveBack chains chain lowest
  mine chains chain 3

-- | Run a test with a signer and an online computer: the home of each.
-- The signer holds the first test mnemonic and has no store. The online
-- computer holds the same portfolio without its keys, from the file
-- exportwallet wrote on the signer. Its first address of the type given,
-- @bip44@ or @bip84@, was paid 100000 satoshis by the wallet of the node,
-- in block 102, which is the best block. It is synced.
withSignerAndOnline :: Regtest -> Chain -> String -> (FilePath -> FilePath -> IO a) -> IO a
withSignerAndOnline chains chain kind test = do
  mine chains chain 101
  withHome $ \signer -> do
    newPortfolioOf signer testMnemonic
    _ <- answer signer ["exportwallet", signer </> "wallet.jsonl"] []
    withHomeOn chains $ \online -> do
      _ <- answer online ["importwallet", signer </> "wallet.jsonl"] []
      address <- receiveOn online chain kind
      _ <- payFromNode chains chain address 100000
      mine chains chain 1
      _ <- syncNow online
      test signer online

-- | Run a test with the wallet of the first test mnemonic, whose first
-- legacy address the wallet of the node paid the given number of times,
-- 10000 satoshis each time, a payment a transaction. The store answers a
-- question without a limit with a page of a hundred items, so more
-- payments than that show whether hw asks for every one. A block follows
-- every twenty payments, and the last: a node takes no more than 25
-- unconfirmed transactions in a row. The wallet is synced.
withManyPayments :: Regtest -> Chain -> Int -> (FilePath -> IO a) -> IO a
withManyPayments chains chain count test = do
  mine chains chain 101
  withWallet chains testMnemonic $ \home -> do
    address <- receiveOn home chain "bip44"
    forM_ [1 .. count] $ \n -> do
      void $ rpc chains chain "sendtoaddress" [Json.String address, Json.Number 0.0001]
      when (n `mod` 20 == 0 || n == count) $ mine chains chain 1
    _ <- syncNow home
    test home

-- | Run a test with the wallet of the first test mnemonic, which nobody
-- paid, on a chain where the wallet of the node paid 100000 satoshis to
-- each of the addresses given, in block 102, which is the best block.
-- The addresses are those of 'outsideKey', whose coins a sweep moves.
withCoinsOfKey :: Regtest -> Chain -> [String] -> (FilePath -> IO a) -> IO a
withCoinsOfKey chains chain addresses test = do
  mine chains chain 101
  forM_ addresses $ \address -> payFromNode chains chain (Text.pack address) 100000
  mine chains chain 1
  withWallet chains testMnemonic test

-- | Run a test with the wallet of the first test mnemonic, paid twice on
-- bchreg by the wallet of the node, at its first legacy address: a coin
-- of 30000 satoshis that holds 100 tokens, in block 102, then 50000
-- satoshis without tokens, in block 103, which is the best block. The
-- test gets the home of the wallet, which is not synced yet, and the coin
-- that holds the tokens, as @TXID:INDEX@.
withTokenWallet :: Regtest -> (FilePath -> String -> IO a) -> IO a
withTokenWallet chains test = do
  mine chains Bch 101
  withWallet chains testMnemonic $ \home -> do
    address <- receiveOn home Bch "bip44"
    withTokens <- payTokensFromNode chains address 30000
    mine chains Bch 1
    _ <- payFromNode chains Bch address 50000
    mine chains Bch 1
    test home withTokens

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Live regtest chains for the tests of @Haskoin.Wallet.Regtest@: a
-- Bitcoin Core and a Bitcoin Cash Node, a haskoin-store 3 for each, and the
-- Valkey of both stores, each in a container of one Podman pod. The images
-- are published ones, pulled by their digest ("Haskoin.Wallet.RegtestImages"):
-- the nodes and Valkey are the test images of haskoin-store, and the stores
-- its regtest pod images. The tests run the hw of the build against the two
-- stores, each at its own address, and drive the nodes over their JSON-RPC.
--
-- The pod is run by the library podman-test ("Test.Podman"), as the
-- integration tests of haskoin-store run theirs: it pulls the images,
-- starts the containers, says which ports Podman gave them, and removes the
-- pod when the tests of the spec end. It also removes the pods of a run
-- that was killed, at the start of the next one. What a test changes, it
-- changes with Podman and with the programs' own commands, and no script
-- runs in a container: a node or a store that must start with other
-- options is a new container of the same image in its place ('replace'),
-- the Valkey is emptied with its own @valkey-cli@, and a node is driven
-- over its RPC.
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
-- The tests are skipped, each marked pending with the reason, when Podman
-- cannot run containers here, or when @HW_NO_REGTEST@ is set. When Podman
-- runs containers and the pod does not start, each test fails, with the
-- reason. The first run on a computer pulls the five images
-- (some hundreds of megabytes); later runs find them.
--
-- A regtest chain has rules that cost a timeout each to find. They are in
-- @regtest\/README.md@, and the functions here keep them:
--
-- * a chain that replaces another must be longer, since a node keeps the
--   chain it saw first until another has more work ('takeOff');
-- * the store learns of a block and of a transaction a moment after its
--   node, so every change waits for the store ('waitSynced');
-- * the wallet of a node puts its own transactions back in its mempool at
--   start, so a transaction a node must forget pays an address outside it
--   ('forgetMempool', 'outsideAddress').
--
-- Every test starts from two empty chains ('onChains'). The clock of each
-- node is set, and every block has a time that follows from its height
-- alone, so that heights, times and amounts are the same on every run.
-- The clock starts on 1 January 2026, which is long ago for hw: it then
-- takes a lock time of 0 with @--yes@, where it would otherwise take an
-- earlier block one time in ten. What still varies is the id of a payment
-- with change, since hw shuffles its outputs. No test states one.
module Haskoin.Wallet.RegtestUtils
  ( -- * The chains
    Regtest,
    NoChains (..),
    Chain (..),
    networkOf,
    withRegtest,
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
    waitSynced,

    -- * The services
    stopService,
    startService,
    startStoreWith,
    waitForNodeLost,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, Handler (..), SomeException, catches, throwIO, try)
import Control.Monad (filterM, forM_, unless, void, when)
import qualified Data.Aeson as Json
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (dropWhileEnd, isPrefixOf, sort, stripPrefix)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import qualified Data.Text.IO as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import Haskoin (Network (..), OutPoint (..), txHashToHex)
import Haskoin.Wallet.Cli.Response (Group (..), Response (..))
import Haskoin.Wallet.Database.Coin (CoinLock)
import Haskoin.Wallet.Database.Portfolio (Place (..))
import Haskoin.Wallet.Database.TxInfo (ChainStatus (..), ListedTx (..), PendingStatus (..), TxInfo (..), TxStatus (..), TxSummary (..), TxType, pendingShownHash, pendingSigned)
import Haskoin.Wallet.HwTestUtils (awayOnce, hwJson, hwRunsFile, setConfigKey, setDefaultNetwork, setShownNetworks, useStoreOf, withHome)
import Haskoin.Wallet.Keys (MnemonicPass)
import Haskoin.Wallet.RegtestImages (publishedImage)
import Haskoin.Wallet.Sync (SyncRes (..))
import Haskoin.Wallet.TestUtils (testMnemonic, testMnemonic2)
import Haskoin.Wallet.Workflow.TestUtils (answer, coinsShown, newPortfolioOf, nosigOf, receiveWith, seedOnceOf, txOf, txidOf)
import Network.HTTP.Client (HttpException, Manager, ManagerSettings (managerIdleConnectionCount), RequestBody (RequestBodyLBS), applyBasicAuth, defaultManagerSettings, httpLbs, method, newManager, parseRequest, requestBody, requestHeaders, responseBody, responseHeaders, responseStatus)
import Network.HTTP.Types (hContentType, statusCode, statusIsSuccessful)
import qualified Network.Wai as Wai
import Network.Wai.Handler.Warp (testWithApplication)
import Numeric.Natural (Natural)
import System.Directory (createFileLink, removePathForcibly)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import Test.Hspec (Expectation, expectationFailure, pendingWith, shouldReturn)
import Test.Podman (Address (..), ContainerSpec (..), Endpoint (..), Pod, PodError, PodSpec (..), Readiness (..), container, containerName, pod, podName, socketFolder, socketInside, withPod)
import qualified Test.Podman as Podman
import Test.Podman.Command (PodmanError, podmanStatus, podmanUsable)
import Test.Podman.Image (ensureImage)
import Test.Podman.Run (runLabel, runName)
import qualified Toml
import UnliftIO.Async (mapConcurrently_)

{- The chains -}

-- | One of the two chains of the pod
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

-- | The short name of a chain, in the names of its containers and folders
chainName :: Chain -> String
chainName Btc = "btc"
chainName Bch = "bch"

-- | The running pod, and how to reach it from here
data Regtest = Regtest
  { -- | The pod, for the names of its containers
    regtestPod :: Pod,
    -- | The folder of the pod on this computer, which its containers see
    -- as 'socketFolder': the data of the nodes and of the stores
    regtestFolder :: FilePath,
    -- | The address of the store of each chain ('storeOf')
    regtestStore :: Chain -> String,
    -- | The JSON-RPC address of the node of each chain
    regtestRpc :: Chain -> String,
    -- | The connections to the nodes and to the stores
    regtestManager :: Manager,
    -- | The time the clock of each node is set to, to start the node again
    -- at that time
    regtestClock :: IORef [(Chain, Integer)],
    -- | The reference of each image already ensured, by its name, so that
    -- a container starts without asking Podman about its image again
    regtestImages :: IORef [(String, String)],
    -- | The chains that may have changed since they last started again:
    -- 'startAgain' starts only these again, as one that nothing touched is
    -- as it was when it started
    regtestTouched :: IORef [Chain]
  }

-- | Why a spec has no chains
data NoChains
  = -- | The regtests cannot run here: Podman cannot run containers, or
    -- @HW_NO_REGTEST@ is set. Each test is pending, with the reason.
    Skipped String
  | -- | Podman can run containers, and the pod did not start. Each test
    -- fails, with the reason: a run that skipped them would pass without
    -- them.
    NotStarted String

-- | Run the tests of a spec with the chains, or with the reason there are
-- none. One pod serves every test of the spec, and is removed when they
-- end. Used with 'Test.Hspec.aroundAll'.
--
-- A failure after the start is not caught here.
withRegtest :: (Either NoChains Regtest -> IO ()) -> IO ()
withRegtest tests = do
  usable <- regtestUsable
  case usable of
    Left why -> tests (Left (Skipped why))
    Right () -> do
      started <- newIORef False
      let onPod running = writeIORef started True >> regtestOf running >>= tests . Right
          notStarted :: (Exception failure) => failure -> IO ()
          notStarted failure = do
            ran <- readIORef started
            if ran
              then throwIO failure
              else tests (Left (NotStarted ("The regtest pod did not start, on a machine where Podman runs containers: " <> show failure)))
      withPod regtestPodSpec onPod
        `catches` [ Handler (\failure -> notStarted (failure :: PodError)),
                    Handler (\failure -> notStarted (failure :: PodmanError))
                  ]

-- | Run one test on two empty chains, with the clock of both nodes at its
-- start, or mark the test pending or failed with the reason there are no
-- chains ('NoChains')
onChains :: (Regtest -> IO ()) -> Either NoChains Regtest -> Expectation
onChains _ (Left (Skipped why)) = pendingWith why
onChains _ (Left (NotStarted why)) = expectationFailure why
onChains test (Right chains) = startAgain chains >> test chains

-- | Start both chains again from their first block, with the clock of
-- both nodes at its start. Every test begins with this. A test also calls
-- it to put a new chain under a wallet that has a history.
--
-- A chain that nothing changed since it last started is as it was then,
-- and stays: starting it again takes seconds, and most tests use one
-- chain. A chain counts as changed ('touch') after a call of its node
-- that is not 'readOnly', a container of it replaced, stopped or started,
-- a run of hw that named its network ('chainsOfHwRuns'), or with a
-- transaction in the mempool of its node, which hw may have sent.
--
-- The store and the node of each changed chain go, with their data, and
-- Valkey is emptied of the keys of that store. Then both chains start at
-- once: the node, with an empty wallet, then the store, and this waits
-- until the store is in step with its node.
startAgain :: Regtest -> IO ()
startAgain chains = do
  mapM_ (touch chains) =<< chainsOfHwRuns chains
  touched <- readIORef (regtestTouched chains)
  -- hw changes a chain only by sending a transaction through its store,
  -- which hands it to its node: a sending on a chain that nothing marked
  -- left the transaction in the mempool of the node
  holding <- filterM (fmap (not . null) . mempoolOf chains) (filter (`notElem` touched) [Btc, Bch])
  let again = filter (`elem` (touched <> holding)) [Btc, Bch]
  unless (null again) $ do
    void . podmanChecked $
      ["rm", "--force", "--ignore", "--time", "0"] <> [containerName (regtestPod chains) (name chain) | chain <- again, name <- [storeName, nodeName]]
    -- Each store keeps its keys in Valkey under the name of its network
    forM_ again $ \chain -> void $ inContainer chains "valkey" (forget chain)
    forM_ again $ \chain -> do
      removePathForcibly (regtestFolder chains </> nodeFolder chain)
      removePathForcibly (regtestFolder chains </> storeFolder chain)
    times <- readIORef (regtestClock chains)
    writeIORef (regtestClock chains) ([(chain, epoch) | chain <- again] <> filter ((`notElem` again) . fst) times)
    mapConcurrently_ fresh again
    writeIORef (regtestTouched chains) []
  where
    fresh chain = do
      runContainer chains (nodeContainer chain epoch [])
      nodeStarted chains chain
      runContainer chains (storeContainer chain defaultAge defaultAge)
      waitSynced chains chain
    forget chain = ["valkey-cli", "-s", socketInside "redis", "EVAL", "for _, k in ipairs(redis.call('KEYS', ARGV[1])) do redis.call('DEL', k) end", "0", "hs3:" <> networkOf chain <> ":*"]

-- | Whether the regtests can run here, or why not: a variable set to skip
-- them, or a Podman that cannot run containers
regtestUsable :: IO (Either String ())
regtestUsable = do
  skip <- lookupEnv "HW_NO_REGTEST"
  case skip of
    Just set | set `notElem` ["", "0"] -> return (Left "HW_NO_REGTEST is set")
    _ -> podmanUsable

{- The pod -}

-- | The pod of the chains: Valkey alone at first. The node and the store
-- of each chain are containers that the first 'startAgain' of the pod
-- starts, as it would start them again anyway: a pod that started them
-- too would start each twice.
--
-- The data of the nodes and of the stores is in the folder of the pod,
-- which is in memory and goes with the pod. The RPC port of each node and
-- the port of each store are published on random ports of the loopback
-- interface, so that several test runs share a computer: hw takes its
-- store as a URL, and so do the tests the RPC of a node, so a socket would
-- not do. Valkey listens on a socket of the pod alone. Podman publishes
-- the ports of a pod when it makes the pod, and podman-test takes them
-- from the containers of the spec: the container of Valkey carries those
-- of the nodes and of the stores.
--
-- The pod is ready when the socket of Valkey takes connections.
-- 'startAgain' waits for the nodes and the stores. podman-test would wait
-- for a published port with a helper container of one more image, and the
-- tests pull only the images of their table.
regtestPodSpec :: PodSpec
regtestPodSpec =
  (pod "hw-regtest" [valkeyContainer {endpoints = valkeyContainer.endpoints <> published}])
    { ready = [Accepts "redis"],
      readyWithin = 120
    }
  where
    published =
      concat [(nodeContainer chain epoch []).endpoints <> (storeContainer chain defaultAge defaultAge).endpoints | chain <- [Btc, Bch]]

-- | Valkey, the Redis of both stores, from its image and as its user, on
-- the socket @redis@ of the pod, with nothing saved to disk. Each store
-- keeps its keys under the name of its network, so one Valkey does for
-- both.
valkeyContainer :: ContainerSpec
valkeyContainer =
  (container "valkey" (publishedImage "valkey"))
    { command = ["--port", "0", "--unixsocket", socketInside "redis", "--unixsocketperm", "777", "--save", "", "--appendonly", "no", "--maxmemory", "128mb"],
      memory = Just "256m",
      endpoints = [Native "redis"]
    }

-- | The container of the node of a chain, with its clock at the time given
-- and more options, such as @-minrelaytxfee=0.0002@.
--
-- A shell makes the data directory in the folder of the pod, which the
-- nodes do not make themselves, and gives way to @bitcoind@, which is then
-- the first process of the container and takes the signals sent to it. It
-- runs as root of its container, which is the user of the tests on this
-- computer, as the store must read its block files, and the tests remove
-- them.
--
-- The node has no peers. Its last block is always old, as the clock of the
-- tests is in 2026 and the first block of regtest of 2011; @-maxtipage@ of
-- some sixty years keeps it from saying that it is still loading the chain,
-- which a store waits out. It tells its store of each block and transaction
-- over ZeroMQ, on a socket of the pod, with the topics the store reads.
nodeContainer :: Chain -> Integer -> [String] -> ContainerSpec
nodeContainer chain time more =
  (container (nodeName chain) (publishedImage (if chain == Btc then "bitcoin-core" else "bitcoin-cash-node")))
    { entrypoint = Just "/bin/sh",
      memory = Just "1g",
      options = ["--user", "0:0"],
      command =
        [ "-c",
          "mkdir -p " <> dataDir <> " && exec bitcoind \"$@\"",
          "node",
          "-regtest",
          "-datadir=" <> dataDir,
          "-printtoconsole",
          "-server",
          "-rpcuser=test",
          "-rpcpassword=test",
          "-rpcbind=0.0.0.0",
          "-rpcallowip=0.0.0.0/0",
          "-rpcport=" <> show (rpcPort chain),
          "-listen=0",
          "-txindex=1",
          "-fallbackfee=0.0002",
          "-dbcache=16",
          "-maxmempool=16",
          "-maxtipage=2000000000",
          clockOption time,
          "-zmqpubhashtx=" <> zmq,
          "-zmqpubhashblock=" <> zmq
        ]
          <> ( case chain of
                 -- each block connected and disconnected; Bitcoin Core
                 -- writes a Unix socket as unix:
                 Btc -> ["-nodebuglogfile", "-zmqpubsequence=" <> zmq]
                 -- releases of Bitcoin Cash Node stop serving RPC some
                 -- months after they come out unless told not to; it
                 -- writes a Unix socket as ipc://
                 Bch -> ["-expire=0", "-zmqpubhashds=" <> zmq]
             )
          <> more,
      endpoints = [Published (rpcEndpoint chain) (rpcPort chain)]
    }
  where
    dataDir = socketFolder </> nodeFolder chain
    zmq = case chain of
      Btc -> "unix:" <> socketInside "zmq-btc"
      Bch -> "ipc://" <> socketInside "zmq-bch"

-- | The container of the store of a chain, with limits on the age of its
-- last block and of its last transaction, in seconds.
--
-- The store is the program of its pod image, run as root of its container
-- as the node is. It trusts its node: it reads the chain over the RPC of
-- the node and from its block files, and hears of each change over
-- ZeroMQ. It has no prices, which would ask a server on the Internet, and
-- a small cache of blocks. Its Haskell runtime takes two cores and a small
-- allocation area: by itself it takes every core, and 64 MiB for each.
storeContainer :: Chain -> Int -> Int -> ContainerSpec
storeContainer chain blockAge txAge =
  (container (storeName chain) (publishedImage ("store-" <> networkOf chain)))
    { entrypoint = Just "/bin/haskoin-store",
      memory = Just "1g",
      options = ["--user", "0:0"],
      command =
        [ "--net",
          networkOf chain,
          "--dir",
          socketFolder </> storeFolder chain,
          "--port",
          show (storePort chain),
          "--node-rpc",
          "http://test:test@127.0.0.1:" <> show (rpcPort chain) <> "/",
          "--node-blocks",
          socketFolder </> nodeFolder chain </> "regtest" </> "blocks",
          "--redis-url",
          "unix:" <> socketInside "redis",
          "--block-timeout",
          show blockAge,
          "--tx-timeout",
          show txAge,
          "--no-blockchain-info",
          "--block-cache-mb",
          "16",
          "+RTS",
          "-N2",
          "-A8m",
          "-RTS"
        ],
      endpoints = [Published (storeEndpoint chain) (storePort chain)]
    }

-- | The limit of a store on the age of its last block, and of its last
-- transaction, unless a test sets others ('startStoreWith'): a hundred
-- years. A regtest chain is as old as its last test, and the store would
-- otherwise say that it is not healthy.
defaultAge :: Int
defaultAge = 3153600000

-- | The names of the containers of a chain, and of their folders in the
-- folder of the pod
nodeName, storeName, nodeFolder, storeFolder :: Chain -> String
nodeName chain = "node-" <> chainName chain
storeName chain = "store-" <> chainName chain
nodeFolder = chainName
storeFolder = storeName

-- | The ports of a chain in the pod: the RPC of its node, and its store
rpcPort, storePort :: Chain -> Int
rpcPort Btc = 18443
rpcPort Bch = 18453
storePort Btc = 3001
storePort Bch = 3002

-- | The names of the endpoints of a chain: the RPC of its node, and its
-- store
rpcEndpoint, storeEndpoint :: Chain -> String
rpcEndpoint chain = "rpc-" <> chainName chain
storeEndpoint chain = "store-" <> chainName chain

-- | How to reach the chains of a pod that runs.
--
-- No connection is kept open between two requests. A node that starts
-- again leaves the connections to its published port open on this side,
-- and the next request on one of them waited thirty seconds for an
-- answer.
regtestOf :: Pod -> IO Regtest
regtestOf running = do
  folder <- case Podman.address running "redis" of
    UnixSocket path -> return (takeDirectory path)
    TcpPort _ _ -> ioError (userError "The endpoint redis is a port, not a socket in the folder of the pod")
  core <- urlOf (rpcEndpoint Btc)
  cash <- urlOf (rpcEndpoint Bch)
  coreStore <- urlOf (storeEndpoint Btc)
  cashStore <- urlOf (storeEndpoint Bch)
  manager <- newManager defaultManagerSettings {managerIdleConnectionCount = 0}
  clock <- newIORef []
  images <- newIORef []
  touched <- newIORef [Btc, Bch]
  writeFile (folder </> hwRunsFile) ""
  return
    Regtest
      { regtestPod = running,
        regtestFolder = folder,
        regtestStore = \chain -> if chain == Btc then coreStore else cashStore,
        regtestRpc = \chain -> if chain == Btc then core else cash,
        regtestManager = manager,
        regtestClock = clock,
        regtestImages = images,
        regtestTouched = touched
      }
  where
    urlOf endpoint = case Podman.address running endpoint of
      TcpPort host port -> return ("http://" <> host <> ":" <> show port <> "/")
      UnixSocket path -> ioError (userError ("The endpoint " <> endpoint <> " is the socket " <> path <> ", not a port"))

-- | Put a new container of the spec in the place of the container of that
-- name in the pod, which is removed at once if it is still there: a node or
-- a store that starts with other options, or from empty. The container
-- has what podman-test gives every container of a pod: its label, which
-- removes it with the pod, and the folder of the pod.
replace :: Regtest -> ContainerSpec -> IO ()
replace chains spec = do
  touchContainer chains spec.name
  removeContainer chains spec.name
  runContainer chains spec

-- | Start a container of the spec in the pod, where no container of that
-- name is
runContainer :: Regtest -> ContainerSpec -> IO ()
runContainer chains spec = do
  ref <- imageOf chains spec
  void . podmanChecked $
    [ "run",
      "--detach",
      "--pod",
      podName (regtestPod chains),
      "--name",
      containerName (regtestPod chains) spec.name,
      "--label",
      runLabel <> "=" <> runName,
      "--volume",
      regtestFolder chains <> ":" <> socketFolder <> ":z"
    ]
      <> maybe [] (\limit -> ["--memory", limit]) spec.memory
      <> concat [["--env", key <> "=" <> value] | (key, value) <- spec.env]
      <> maybe [] (\program -> ["--entrypoint", program]) spec.entrypoint
      <> spec.options
      <> [ref]
      <> spec.command

-- | The reference of the image of a container, ensured once for the pod
imageOf :: Regtest -> ContainerSpec -> IO String
imageOf chains spec = do
  let key = show spec.image
  known <- lookup key <$> readIORef (regtestImages chains)
  case known of
    Just ref -> return ref
    Nothing -> do
      ref <- ensureImage spec.image
      modifyIORef' (regtestImages chains) ((key, ref) :)
      return ref

-- | Note that a chain may have changed, so that 'startAgain' starts it again
touch :: Regtest -> Chain -> IO ()
touch chains chain = modifyIORef' (regtestTouched chains) (chain :)

-- | The chains that the runs of hw since the last call named with
-- @--network@, from the file of the pod that every home of 'withHomeOn'
-- links to ('hwRunsFile'), which this empties. A run that names no network
-- is on the default one, or on all of them for sync: what it may have
-- changed, 'startAgain' finds in the mempools of the nodes.
chainsOfHwRuns :: Regtest -> IO [Chain]
chainsOfHwRuns chains = do
  let runs = regtestFolder chains </> hwRunsFile
  noted <- lines . Text.unpack <$> Text.readFile runs
  writeFile runs ""
  return [chain | line <- noted, name <- named (read line), chain <- [Btc, Bch], networkOf chain == name]
  where
    named args =
      [name | (flag, name) <- zip args (drop 1 args), flag `elem` ["--network", "-n"]]
        <> [name | arg <- args, Just name <- [stripPrefix "--network=" arg]]

-- | Note that the chains a container of the pod serves may have changed,
-- by the name of the container: those of its node or of its store, or
-- both for Valkey, which serves both stores
touchContainer :: Regtest -> String -> IO ()
touchContainer chains name = mapM_ (touch chains) (if null served then [Btc, Bch] else served)
  where
    served = [chain | chain <- [Btc, Bch], name `elem` [nodeName chain, storeName chain]]

-- | Remove a container of the pod at once, if it is there
removeContainer :: Regtest -> String -> IO ()
removeContainer chains name = void $ podmanChecked ["rm", "--force", "--ignore", "--time", "0", containerName (regtestPod chains) name]

-- | Stop a container of the pod as its program asks to be stopped, and
-- wait until it has: a node writes its mempool to its folder, and a store
-- closes its database. Half a minute at most, then it is killed.
stopContainer :: Regtest -> String -> IO ()
stopContainer chains name = touchContainer chains name >> void (podmanChecked ["stop", "--time", "30", containerName (regtestPod chains) name])

-- | Run podman with the arguments, and give its exit code and what it
-- printed. A call that has not ended after ten minutes is stuck, and
-- throws.
podman :: [String] -> IO (ExitCode, String, String)
podman = podmanStatus 600

-- | Run podman with the arguments, which must succeed, and give what it
-- printed
podmanChecked :: [String] -> IO String
podmanChecked arguments = do
  (code, out, err) <- podman arguments
  when (code /= ExitSuccess) $
    ioError (userError ("podman " <> unwords arguments <> " failed: " <> trim (out <> err)))
  return out

-- | Run a command in a container of the pod, which must succeed
inContainer :: Regtest -> String -> [String] -> IO String
inContainer chains name command = podmanChecked (["exec", containerName (regtestPod chains) name] <> command)

-- | Try the check until it holds, with a pause of the given microseconds
-- after each try, for the given seconds at most: whether it held
waitFor :: Int -> Int -> IO Bool -> IO Bool
waitFor pause seconds check = do
  started <- getMonotonicTime
  let trying = do
        holds <- check
        late <- (> started + fromIntegral seconds) <$> getMonotonicTime
        if holds || late then return holds else threadDelay pause >> trying
  trying

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

{- The clock -}

-- | The time the clock of every node starts at: 1 January 2026, 00:00:00
-- UTC
epoch :: Integer
epoch = 1767225600

-- | The option that starts a node with its clock at the time given
clockOption :: Integer -> String
clockOption time = "-mocktime=" <> show time

-- | Set the clock of the node of a chain, and keep the time, to start the
-- node again at that time
setClock :: Regtest -> Chain -> Integer -> IO ()
setClock chains chain time = do
  void $ rpc chains chain "setmocktime" [Json.Number (fromIntegral time)]
  times <- readIORef (regtestClock chains)
  writeIORef (regtestClock chains) ((chain, time) : filter ((/= chain) . fst) times)

-- | The time the clock of the node of a chain is set to. A node that
-- starts with a clock two hours behind its best block refuses to start,
-- since the block then comes from the future, so a node starts again at
-- this time.
clockOf :: Regtest -> Chain -> IO Integer
clockOf chains chain = do
  times <- readIORef (regtestClock chains)
  maybe (ioError (userError ("The clock of the node of " <> chainName chain <> " was never set"))) return (lookup chain times)

{- The nodes -}

-- | Call a method of the node of a chain, which must succeed
rpc :: Regtest -> Chain -> Text -> [Json.Value] -> IO Json.Value
rpc chains chain name params = do
  unless (name `elem` readOnly) $ touch chains chain
  request <- parseRequest (regtestRpc chains chain)
  let body = Json.object ["jsonrpc" Json..= ("1.0" :: Text), "id" Json..= ("test" :: Text), "method" Json..= name, "params" Json..= params]
      posted =
        applyBasicAuth "test" "test" $
          request {method = "POST", requestBody = RequestBodyLBS (Json.encode body), requestHeaders = [("Content-Type", "text/plain")]}
  response <- httpLbs posted (regtestManager chains)
  case Json.decode (responseBody response) of
    Just answered
      | Just result <- field "result" answered, field "error" answered `elem` [Nothing, Just Json.Null] -> return result
      | Just failure <- field "error" answered -> ioError (userError (Text.unpack name <> " failed on the node of " <> chainName chain <> ": " <> show failure))
    _ -> ioError (userError ("The node of " <> chainName chain <> " gave no answer to " <> Text.unpack name))

-- | The methods of a node that change nothing in it
readOnly :: [Text]
readOnly = ["getbestblockhash", "getblockchaininfo", "getblockcount", "getblockhash", "getmempoolentry", "getrawmempool", "getrawtransaction", "gettxout", "listunspent", "listwallets"]

-- | A field of a JSON object
field :: Text -> Json.Value -> Maybe Json.Value
field key (Json.Object object) = KeyMap.lookup (Key.fromText key) object
field _ _ = Nothing

-- | A JSON text
textOf :: Json.Value -> Text
textOf (Json.String text) = text
textOf other = Text.pack (show other)

-- | The texts of a JSON list
textsOf :: Json.Value -> [Text]
textsOf (Json.Array items) = textOf <$> toList items
textsOf _ = []

-- | The height of the best block of the node of a chain
heightOf :: Regtest -> Chain -> IO Integer
heightOf chains chain = do
  count <- rpc chains chain "getblockcount" []
  case count of
    Json.Number n -> return (round n)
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
    (Just (Json.Number fee), Just (Json.Number size)) -> return (round (fee * 100000000), round size)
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
    Just (Json.Number lockTime) -> return (round lockTime)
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
  (spent, coinValue) <- case [(txid, value) | coin <- toList' held, Just (Json.String txid) <- [field "txid" coin], field "vout" coin == Just (Json.Number 0), Just (Json.Number value) <- [field "amount" coin]] of
    first : _ -> return first
    [] -> ioError (userError "The wallet of the node of bch holds no coin that can start a category of tokens: mine 101 blocks first")
  change <- minerAddress chains Bch
  let bch sats = Json.Number (fromIntegral (sats :: Integer) / 100000000)
      inputs = [Json.object ["txid" Json..= spent, "vout" Json..= (0 :: Int)]]
      tokens = Json.object ["category" Json..= spent, "amount" Json..= (100 :: Int)]
      outputs =
        [ Json.object [Key.fromText address Json..= Json.object ["amount" Json..= bch (fromIntegral satoshis), "tokenData" Json..= tokens]],
          Json.object [Key.fromText change Json..= bch (round (coinValue * 100000000) - fromIntegral satoshis - 1000)]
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
-- is not on the chain of its node until that chain is the longer.
takeOff :: Regtest -> Chain -> Int -> IO Text
takeOff chains chain count = do
  height <- heightOf chains chain
  lowest <- textOf <$> rpc chains chain "getblockhash" [Json.Number (fromIntegral (height - fromIntegral count + 1))]
  void $ rpc chains chain "invalidateblock" [Json.String lowest]
  return lowest

-- | Give a node back the blocks 'takeOff' took off, from the lowest one
giveBack :: Regtest -> Chain -> Text -> IO ()
giveBack chains chain lowest = do
  void $ rpc chains chain "reconsiderblock" [Json.String lowest]

-- | Make the node of a chain forget its mempool: it stops, its file of
-- the mempool is deleted, and it starts again with its clock where it
-- was. This waits until its store is in step with it: the store holds what
-- its node holds, and drops what its node forgot.
forgetMempool :: Regtest -> Chain -> IO ()
forgetMempool chains chain = do
  stopContainer chains (nodeName chain)
  removePathForcibly (regtestFolder chains </> nodeFolder chain </> "regtest" </> "mempool.dat")
  startNode chains chain []
  waitSynced chains chain

-- | Start the node of a chain again with more options, such as
-- @-minrelaytxfee=0.0002@, with its clock where it was, and wait for its
-- store. The node keeps its mempool, which it writes to its folder when
-- it stops. The options last until the node next starts.
restartNode :: Regtest -> Chain -> String -> IO ()
restartNode chains chain more = do
  stopContainer chains (nodeName chain)
  startNode chains chain (words more)
  waitSynced chains chain

-- | Start a new container of the node of a chain, with its clock at the
-- time it was set to and the options given, and wait until it answers
startNode :: Regtest -> Chain -> [String] -> IO ()
startNode chains chain more = do
  time <- clockOf chains chain
  replace chains (nodeContainer chain time more)
  nodeStarted chains chain

-- | Wait until the node of a chain that started answers its RPC, and give
-- it its wallet: a minute and a half at most. Bitcoin Cash Node makes and
-- loads a wallet of its own; Bitcoin Core loads none until it is told to,
-- and the tests make it one, @miner@, at the start of a chain. Its wallet
-- is made with the clock of the node, which then holds every block of the
-- chain as one that it may hold coins of.
nodeStarted :: Regtest -> Chain -> IO ()
nodeStarted chains chain = do
  up <- waitFor 10000 90 (either (const False) (const True) <$> attempt (rpc chains chain "getblockchaininfo" []))
  unless up $ do
    said <- Podman.logs (regtestPod chains) (nodeName chain)
    ioError (userError ("The node of " <> chainName chain <> " did not start: " <> unlines (lastLines 20 said)))
  wallets <- rpc chains chain "listwallets" []
  when (wallets == Json.Array mempty) $ do
    loaded <- attempt (rpc chains chain "loadwallet" [Json.String "miner"])
    either (const (void (rpc chains chain "createwallet" [Json.String "miner"]))) (const (return ())) loaded
  where
    lastLines count = reverse . take count . reverse . lines

-- | Wait until the store of a chain has the best block of its node, holds
-- the mempool of its node and no more, says it is healthy, and says that
-- its mempool is synced: a minute at most. hw refuses a store whose
-- mempool is not yet primed ('Haskoin.Wallet.Store.mempoolLoading').
waitSynced :: Regtest -> Chain -> IO ()
waitSynced chains chain = do
  inStep <- waitFor 10000 60 (null <$> behind)
  unless inStep $ do
    why <- behind
    ioError (userError ("The store of " <> chainName chain <> " is not in step with its node after a minute: " <> unwords why))
  where
    -- What the store is behind in, each as a few words: nothing when it
    -- is in step. The store is also asked for each transaction of the
    -- mempool of its node by its id, which it answers from its database:
    -- its list of the mempool may be ahead of that by a moment, and a
    -- wallet that synced in that moment saw the transaction dead.
    behind = do
      best <- textOf <$> rpc chains chain "getbestblockhash" []
      pool <- mempoolOf chains chain
      storeBest <- fromStore "block/best?notx=true"
      storePool <- fromStore "mempool"
      held <- if null pool then return (Just (Json.Array mempty)) else fromStore ("transactions?txids=" <> Text.unpack (Text.intercalate "," pool))
      health <- fromStore "health"
      let live = [textOf txid | Just (Json.Array txs) <- [held], tx <- toList txs, field "deleted" tx /= Just (Json.Bool True), Just txid <- [field "txid" tx]]
          missing = filter (`notElem` live) pool
          listed = sort [txidIn tx | Just (Json.Array txs) <- [storePool], tx <- toList txs]
          checks = [check | Just (Json.Array all') <- [field "checks" =<< health], check <- toList all']
          mempoolCheck = [check | check <- checks, field "type" check == Just (Json.String "mempool")]
          mempoolSynced = [() | check <- mempoolCheck, (field "synced" =<< field "data" check) == Just (Json.Bool True), (field "primed" =<< field "data" check) == Just (Json.Bool True)]
      return $
        ["its best block is " <> maybe "unknown" show (field "hash" =<< storeBest) <> " and the node has " <> Text.unpack best <> "." | (field "hash" =<< storeBest) /= Just (Json.String best)]
          <> ["its mempool lists " <> show listed <> " and the node has " <> show (sort pool) <> "." | listed /= sort pool]
          <> ["it has no transaction " <> Text.unpack (Text.intercalate ", " missing) <> "." | not (null missing)]
          <> ["its health check says " <> maybe "nothing" (show . Json.encode) health <> "." | (field "ok" =<< health) /= Just (Json.Bool True)]
          <> ["its mempool is not synced: " <> show (Json.encode mempoolCheck) <> "." | null mempoolSynced]
    -- An entry of the mempool of a store, as a txid or as an object
    -- with one
    txidIn tx = maybe (textOf tx) textOf (field "txid" tx)
    fromStore = storeJson chains chain

-- | The JSON answer of the store of a chain to the path given, after its
-- address: nothing while the store does not answer, as when it is
-- starting. A health check that fails answers 503, with its report.
storeJson :: Regtest -> Chain -> String -> IO (Maybe Json.Value)
storeJson chains chain path = do
  request <- parseRequest (regtestStore chains chain <> path)
  answered <- try (httpLbs request (regtestManager chains))
  return $ case answered of
    Right response | statusCode (responseStatus response) `elem` [200, 503] -> Json.decode (responseBody response)
    Right _ -> Nothing
    Left failure -> const Nothing (failure :: HttpException)

{- The services -}

-- | Stop a container of the pod: @node-btc@, @node-bch@, @store-btc@ or
-- @store-bch@. Podman keeps the port of a stopped container published:
-- it takes a connection there, finds nothing behind it, and drops it.
stopService :: Regtest -> String -> IO ()
stopService = stopContainer

-- | Start a store that was stopped ('stopService'), and wait until it is
-- in step with its node
startService :: Regtest -> Chain -> IO ()
startService chains chain = do
  touch chains chain
  void $ podmanChecked ["start", containerName (regtestPod chains) (storeName chain)]
  waitSynced chains chain

-- | Start the store of a chain again with other limits on the age of its
-- last block and of its last transaction, in seconds, as a haskoin-store
-- has them by default, and wait until it is ready: its health has checks,
-- and none of type @preparation@, which a store has while it waits for its
-- node. On a quiet chain, it then says it is not healthy when its last
-- block is too old. A last transaction too old makes its mempool check
-- degraded, which fails nothing.
startStoreWith :: Regtest -> Chain -> Int -> Int -> IO ()
startStoreWith chains chain blockAge txAge = do
  stopContainer chains (storeName chain)
  replace chains (storeContainer chain blockAge txAge)
  up <- waitFor 100000 60 (ready <$> storeJson chains chain "health")
  unless up $ ioError (userError ("The store of " <> chainName chain <> " was not ready again within a minute"))
  where
    ready health = case field "checks" =<< health of
      Just (Json.Array checks) -> not (null checks) && all ((/= Just (Json.String "preparation")) . field "type") checks
      _ -> False

-- | Wait until the store of a chain says that it lost its node: its check
-- of the node fails. A minute at most.
waitForNodeLost :: Regtest -> Chain -> IO ()
waitForNodeLost chains chain = do
  told <- waitFor 100000 60 $ do
    health <- storeJson chains chain "health"
    return $ or [field "ok" check == Just (Json.Bool False) | Just (Json.Array checks) <- [field "checks" =<< health], check <- toList checks, field "type" check == Just (Json.String "node")]
  unless told $ ioError (userError ("The store of " <> chainName chain <> " did not say within a minute that it lost its node"))

-- | Run an action, and give its exception if it throws one
attempt :: IO a -> IO (Either SomeException a)
attempt = try

{- A wallet on the chains -}

-- | Run a test with the home of a wallet of the mnemonic, set up for the
-- chains: each regtest network has its store of the pod, it shows the two
-- regtest networks and no other, and btcreg is its default network. The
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
    -- Each run of hw notes its arguments for 'startAgain'
    createFileLink (regtestFolder chains </> hwRunsFile) (home </> hwRunsFile)
    useStoreOf [] home ""
    forM_ [Btc, Bch] $ \chain -> useStore home chain (storeOf chains chain)
    setShownNetworks home regtestNetworks
    setDefaultNetwork home (Just "btcreg")
    test home

-- | The names of the two regtest networks, the only ones with a server
-- in the home of a regtest
regtestNetworks :: [Text]
regtestNetworks = ["btcreg", "bchreg"]

-- | Point the hw of a home at a store for the network of a chain, and
-- leave the rest of its configuration as it is
useStore :: FilePath -> Chain -> String -> IO ()
useStore home chain url = setConfigKey home ("host-" <> Text.pack (networkOf chain)) (Toml.Text (Text.pack url))

-- | The address of the store of a chain, as the configuration of hw has
-- it and as the messages of hw name it
storeOf :: Regtest -> Chain -> String
storeOf = regtestStore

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
    ResponseTxs groups -> return [row (listedTxInfo tx) | group <- groups, tx <- groupRows group]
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
      return [(typed (chainTxid status), typed <$> chainReplacedBy status) | group <- groups, tx <- groupRows group, OnChain status <- [txInfoStatus (listedTxInfo tx)], chainDead status]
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
    ResponsePendingTxs _ held -> return [state status | (_, info) <- held, Pending status <- [txInfoStatus info]]
    other -> fail ("Not the pending transactions: " <> show other)
  where
    state status = (Text.unpack (txHashToHex (pendingShownHash status)), pendingSigned status, pendingOnline status, pendingConflicted status)

-- | What a sync says of a chain in its answer, given what to read of the
-- result of each portfolio there
onChain :: Chain -> (SyncRes -> a) -> Response -> IO [a]
onChain chain reading = \case
  ResponseSync results _ _ _ _ -> return [reading result | result <- results, (placeNetwork (syncResPlace result)).name == networkOf chain]
  other -> fail ("Not the answer of a sync: " <> show other)

-- | The pending transactions that a sync sent again on a chain and that
-- the store did not publish: the txid of each, as typed, with what the
-- store said
notPublishedOn :: Chain -> Response -> IO [(String, String)]
notPublishedOn chain answered = do
  refused <- concat <$> onChain chain syncResNotPublished answered
  return [(Text.unpack (txHashToHex txid), why) | (txid, why) <- refused]

-- | The pending transactions that a sync sent again on a chain, that the
-- store took and that it does not list: the txid of each, as typed, with
-- what hw says of it
notListedOn :: Chain -> Response -> IO [(String, String)]
notListedOn chain answered = do
  missing <- concat <$> onChain chain syncResNotListed answered
  return [(Text.unpack (txHashToHex txid), why) | (txid, why) <- missing]

-- | How many pending transactions a sync found in conflict on a chain
conflictedOn :: Chain -> Response -> IO Natural
conflictedOn chain answered = sum <$> onChain chain syncResConflicted answered

-- | How many pending transactions a sync sent again on a chain, which the
-- store published
sentAgainOn :: Chain -> Response -> IO Natural
sentAgainOn chain answered = sum <$> onChain chain syncResRebroadcast answered

-- | The new coins that hold tokens, as a sync tells them on a chain: the
-- value of each in satoshis
tokenCoinsOn :: Chain -> Response -> IO [Word64]
tokenCoinsOn chain answered = concat <$> onChain chain syncResTokenCoins answered

-- | The failure of the store of a chain that a sync left out, if any
notSyncedOn :: Chain -> Response -> IO (Maybe Text)
notSyncedOn chain = \case
  ResponseSync _ _ notSynced _ _ -> return (lookup (networkOf chain) [(net.name, failure) | (net, failure) <- notSynced])
  other -> fail ("Not the answer of a sync: " <> show other)

-- | The message of a command that failed
errorOf :: Response -> IO Text
errorOf (ResponseError message) = return message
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

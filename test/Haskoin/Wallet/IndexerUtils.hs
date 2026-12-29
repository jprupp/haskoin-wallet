{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | What the tests of the indexer of hw share: hw run with a bitcoind
-- alone on its PATH, a folder locked by another process, a unit of
-- systemd in a home that has no systemd. And what its regtest needs
-- ("Haskoin.Wallet.Regtest.IndexerSpec"): a bitcoind of Bitcoin Core, a
-- home whose hw asks its indexer of btcreg, that indexer run by hw
-- runindexer in the background, and the calls of its node.
--
-- The bitcoind is the one the indexer would run: that of the PATH of the
-- tests, unless it is Bitcoin Cash Node, else one that the indexer
-- downloads into the cache of the tests once, and checks:
-- @$XDG_CACHE_HOME\/haskoin-wallet-tests@, or
-- @~\/.cache\/haskoin-wallet-tests@. A lock in that folder keeps two runs
-- of the tests from downloading it at once. The folders of the user's own
-- indexers are never used.
module Haskoin.Wallet.IndexerUtils
  ( hwWithNode,
    hwWithNodePiped,
    holdingLock,
    placeUnit,
    testBitcoind,
    withIndexerHome,
    IndexerRun,
    startIndexerRun,
    stopIndexerRun,
    withIndexerRun,
    waitIndexed,
    nodeCall,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (unless, when)
import qualified Data.ByteString.Char8 as C8
import qualified Data.Bytewise.Json as Json
import qualified Data.Bytewise.Json.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Maybe (isNothing, maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.IO.Handle.Lock (LockMode (..), hLock)
import Haskoin (btcRegTest)
import Haskoin.Indexer.Embedded (Folders (..), NodeProgram (..), describeFailure, downloadNode, findNode)
import Haskoin.Wallet.HwTestUtils (Piped, Run, hwBinary, hwPipedWithEnv, hwWithEnv, setConfigKey, withHome)
import Haskoin.Wallet.RegtestUtils (field)
import Haskoin.Wallet.Workflow.TestUtils (newTestPortfolio)
import Network.HTTP.Client (applyBasicAuth, defaultManagerSettings, httpLbs, method, newManager, parseRequest, requestBody, requestHeaders, responseBody, responseStatus)
import qualified Network.HTTP.Client as Http
import Network.HTTP.Types (statusCode)
import System.Directory (XdgDirectory (..), createDirectory, createDirectoryIfMissing, createFileLink, getXdgDirectory)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, openFile, withFile)
import qualified System.Process as Process
import System.Process.Typed (Process, createPipe, getExitCode, getStdin, getStdout, nullStream, proc, setEnv, setStderr, setStdin, setStdout, startProcess, stopProcess, unsafeProcessHandle, useHandleClose, waitExitCode, withProcessTerm)
import qualified Toml

-- | Run hw in a home with the folder bin of the home alone on its PATH,
-- which holds the bitcoind of the test
hwWithNode :: FilePath -> [String] -> IO Run
hwWithNode home args = hwWithEnv [("PATH", home </> "bin")] home args []

-- | Run hw as 'hwWithNode' does, with a pipe on each of its three
-- streams, and run the test while it runs ('hwPiped'): the test reads
-- what hw says before a question, and answers it when it chooses
hwWithNodePiped :: FilePath -> [String] -> (Piped -> IO a) -> IO a
hwWithNodePiped home = hwPipedWithEnv [("PATH", home </> "bin")] home

-- | Run an action while another process holds the lock of the file given,
-- as the indexer locks the folders that a run uses: flock(2), which the
-- program flock takes. Its shell ends when its input closes, so nothing
-- holds the lock after the action.
--
-- The input is closed, and the end of flock waited for, before
-- 'withProcessTerm' cleans up. Its cleanup closes the input too, and so
-- ends flock while it stops its own wait for flock: on a busy computer,
-- that wait may have taken flock out of the processes of the system
-- already, and the second wait of the cleanup fails with
-- \"waitForProcess: does not exist (No child processes)\". @withHwRunning@
-- of "Haskoin.Wallet.HwTestUtils" waits for hw the same way.
holdingLock :: FilePath -> IO a -> IO a
holdingLock file action =
  withProcessTerm (setStdin createPipe . setStdout createPipe $ proc "flock" ["--close", file, "sh", "-c", "echo held; read line"]) $ \holder -> do
    -- flock runs the shell once it holds the lock
    _ <- C8.hGetLine (getStdout holder)
    action `finally` (hClose (getStdin holder) >> waitExitCode holder)

-- | Place the unit of systemd of the indexer of a network, by its name,
-- in a home, where startindexer writes it: a home of the tests has no
-- systemd, so the unit stands for a service that hw cannot reach
placeUnit :: FilePath -> String -> IO ()
placeUnit home name = do
  let folder = home </> ".config" </> "systemd" </> "user"
  createDirectoryIfMissing True folder
  writeFile (folder </> ("hw-indexer-" <> name <> ".service")) ""

-- | A bitcoind of Bitcoin Core for the regtest of the indexer, or why
-- there is none
testBitcoind :: IO (Either String FilePath)
testBitcoind = do
  cache <- getXdgDirectory XdgCache "haskoin-wallet-tests"
  createDirectoryIfMissing True cache
  -- Only the folder of the programs is used: by the question of the
  -- version, and by the download
  let folders = Folders {index = cache, node = cache, programs = cache}
      found = fmap (.path) <$> findNode folders btcRegTest
      download =
        downloadNode folders btcRegTest (\_ -> return ()) >>= \case
          Left failure -> return (Left ("No bitcoind of Bitcoin Core is on the PATH, and none was downloaded into " <> cache <> ": " <> Text.unpack (describeFailure failure)))
          Right program -> return (Right program.path)
  found >>= \case
    Just path -> return (Right path)
    -- Looked for again under the lock: another run may have downloaded it
    Nothing -> withFile (cache </> "download-lock") ReadWriteMode $ \lock -> do
      hLock lock ExclusiveLock
      found >>= maybe download (return . Right)

-- | Run a test in a home with the test wallet, whose hw asks its indexer
-- about btcreg, with the bitcoind given alone on its PATH
withIndexerHome :: FilePath -> (FilePath -> IO a) -> IO a
withIndexerHome bitcoind test =
  withHome $ \home -> do
    newTestPortfolio home
    setConfigKey home "host-btcreg" (Toml.Text "local")
    createDirectory (home </> "bin")
    createFileLink bitcoind (home </> "bin" </> "bitcoind")
    test home

-- | hw runindexer of btcreg, run in the background, with its lines in the
-- file indexer.log of its home
data IndexerRun = IndexerRun
  { home :: FilePath,
    process :: Process () () ()
  }

-- | Start hw runindexer of btcreg in a home, and wait until the indexer
-- answers at its port: a minute at most
startIndexerRun :: FilePath -> IO IndexerRun
startIndexerRun home = do
  binary <- hwBinary
  logFile <- openFile (home </> "indexer.log") AppendMode
  started <-
    startProcess
      . setStdin nullStream
      . setStdout (useHandleClose logFile)
      . setStderr (useHandleClose logFile)
      . setEnv [("HOME", home), ("PATH", home </> "bin")]
      $ proc binary ["runindexer", "--network", "btcreg"]
  let run = IndexerRun home started
  waitFor run 60 answering
  return run
  where
    answering = either (const False) (const True) <$> healthAnswer

-- | Stop hw runindexer as systemd stops it, with SIGTERM, and its exit
-- code once it stopped its node. The file of its lines is closed then, and
-- can be read or opened again. A run stopped already is left as it is.
stopIndexerRun :: IndexerRun -> IO ExitCode
stopIndexerRun run = do
  ended <- getExitCode run.process
  when (isNothing ended) $ Process.terminateProcess (unsafeProcessHandle run.process)
  code <- waitExitCode run.process
  stopProcess run.process
  return code

-- | Run an action while hw runindexer of btcreg runs in a home, and stop
-- it after, whatever happens
withIndexerRun :: FilePath -> (IndexerRun -> IO a) -> IO a
withIndexerRun home = bracket (startIndexerRun home) stopIndexerRun

-- | Wait until the indexer is healthy and has the best block of its node:
-- a minute at most. Health alone does not say it: on regtest a best block
-- may be of any age (@max-age@ is @-1@), so the indexer is healthy at the
-- block it has until it hears of the blocks just mined.
waitIndexed :: IndexerRun -> IO ()
waitIndexed run = waitFor run 60 $ do
  best <- nodeCall run.home "getblockcount" []
  answered <- healthAnswer
  return $ case answered of
    Right (200, Just health) -> Just best `elem` indexHeights health
    _ -> False
  where
    -- the height of the index, in the data of the check of type blocks
    indexHeights health =
      [ field "blocks" =<< field "data" check
      | Json.Array checks <- maybeToList (field "checks" health),
        check <- toList checks,
        field "type" check == Just (Json.String "blocks")
      ]

-- | Call a method of the node of the indexer of btcreg in a home, which
-- must succeed: at the port of its RPC that the node folder names, with
-- the cookie of the node
nodeCall :: FilePath -> Text -> [Json.Value] -> IO Json.Value
nodeCall home name params = do
  let nodeFolder = home </> ".hw" </> "indexer" </> "btcreg" </> "node"
  described <- lines <$> readFile (nodeFolder </> "indexer-node")
  port <- case [port | ["rpc", port] <- words <$> described] of
    port : _ -> return port
    [] -> fail ("The node folder names no port of its RPC: " <> show described)
  cookie <- C8.strip <$> C8.readFile (nodeFolder </> "regtest" </> ".cookie")
  let (user, password) = C8.break (== ':') cookie
  manager <- newManager defaultManagerSettings
  request <- parseRequest ("http://127.0.0.1:" <> port <> "/")
  let body = Json.object ["jsonrpc" Json..= ("1.0" :: Text), "id" Json..= ("test" :: Text), "method" Json..= name, "params" Json..= params]
      posted =
        applyBasicAuth user (C8.drop 1 password) $
          request {method = "POST", requestBody = Http.RequestBodyLBS (Json.encode body), requestHeaders = [("Content-Type", "text/plain")]}
  answered <- Json.decode . responseBody <$> httpLbs posted manager
  case answered of
    Just (Json.Object fields)
      | Just result <- KeyMap.lookup ("result") fields,
        KeyMap.lookup ("error") fields `elem` [Nothing, Just Json.Null] ->
          return result
    other -> fail (Text.unpack name <> " failed on the node of the indexer: " <> show other)

-- | The answer of the indexer of btcreg to its health check, its status
-- and its JSON, or why there is none
healthAnswer :: IO (Either String (Int, Maybe Json.Value))
healthAnswer = do
  manager <- newManager defaultManagerSettings
  request <- parseRequest "http://127.0.0.1:3104/health"
  either (\failure -> Left (show (failure :: SomeException))) answerOf <$> try (httpLbs request manager)
  where
    answerOf response = Right (statusCode (responseStatus response), Json.decode (responseBody response))

-- | Wait, a second at a time, until the check holds, for the seconds
-- given at most. A run that ended, or a check that never holds, fails
-- the test with the lines of the indexer, once the run stopped: nothing
-- is left running at the port.
waitFor :: IndexerRun -> Int -> IO Bool -> IO ()
waitFor run seconds check = go seconds
  where
    go left = do
      held <- check
      ended <- getExitCode run.process
      unless held $ case ended of
        Just code -> failWithLog ("hw runindexer ended with " <> show code)
        Nothing
          | left <= 0 -> failWithLog ("The indexer was not ready within " <> show seconds <> " seconds")
          | otherwise -> threadDelay 1000000 >> go (left - 1)
    failWithLog why = do
      _ <- stopIndexerRun run
      said <- readFile (run.home </> "indexer.log")
      fail (why <> ". Its lines:\n" <> said)

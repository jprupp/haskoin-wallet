{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | hw as a user runs it, for the tests of whole workflows: the hw binary
-- of this build, run in a home of its own, with the lines the user types
-- on its input. A fake haskoin-store serves it a small chain over HTTP, as
-- the real one would: the tests write the chain, mine its mempool, and see
-- what hw sends to the network.
module Haskoin.Wallet.HwTestUtils
  ( -- * Running hw
    Run (..),
    unwrapped,
    unwrappedParagraphs,
    openToOthersIn,
    withHome,
    withHomeOnStoreOf,
    onStoreOf,
    withNewHome,
    configOf,
    databaseOf,
    setDefaultNetwork,
    setShownNetworks,
    configKeysOf,
    configKeyOf,
    setConfigKey,
    removeConfigKey,
    setUnit,
    setListingView,
    setListingReverse,
    setJournalAccounts,
    hw,
    hwBinary,
    hwWithEnv,
    linkProgram,
    ClosedStream (..),
    hwWithClosed,
    hwWithBytes,
    hwReadingFrom,
    hwOnTerminal,
    hwOnTerminalOfRows,
    hwOnScreen,
    hwOnScreenOf,
    hwOnScreenTyped,
    hwAtKeyboard,
    hwAtKeyboardOfRows,
    hwThenShell,
    Typed (..),
    hwAtKeyboardTyping,
    hwThenShellTyping,
    hwThenShellErrorsIn,
    whileHwWaitsAt,
    Piped (..),
    hwPiped,
    hwPipedWithEnv,
    errorLinesTo,
    hwPipedSignalledOnce,
    hwSignalledAt,
    hwInterruptedOnce,
    hwSignalledTwiceInPaste,
    hwStoppedAt,
    hwStoppedThenInBackground,
    centralEurope,
    hwJson,
    hwJsonValue,
    jsonOfRun,
    tabAfter,
    bashCompletion,
    bashCompletionIn,
    bashCompletionBy,

    -- * The chain of the fake store
    Chain (..),
    mine,
    takingTx,
    withoutMempool,
    inMempool,
    chainStore,
    withChain,
    withChainDownOn,
    withChainServing,
    withChainMissing,
    withChainOnTwoServers,
    useStoreOf,
    serverOf,
    storeAddress,
    withChainFailingOn,
    withChainFailingAt,
    withChainSaying,
    HealthChecks (..),
    aroundReadings,
    failingAfterHealth,
    withChainMinedAgo,
    withLyingChain,
    withChainReporting,
    withChainWithoutWitnesses,
    withChainNotListing,
    withChainAskedToTake,
    withChainAskedToList,
    withChainAskedForBalances,
    withChainAskedForBalancesLater,
    withChainActingAtTransactions,
    whileSyncWaits,
    whileHwWaits,
    withChainLosingAnswer,
    withChainAwayOnceItTook,
    withChainNotPublishing,
    withChainNotPublishingAgain,
    withChainNotPublishingAtFirst,
    withChainAwayAfterSending,
    awayOnce,
    withServerAnswering,
    misnameStore,
    withChainStore,
    withChainLyingOn,
    withChainReplacing,
    withServerSending,
    withServerHolding,
    withServerCountingConnections,
    withServerClosingIdle,
    withServerNotingRequests,
    withServerNotingSending,
    withServerRefusing,
    withServerRedirecting,
  )
where

import Control.Concurrent (newEmptyMVar, putMVar, readMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (takeMVar)
import Control.Exception (IOException, finally, onException, try)
import Control.Monad (filterM, forM_, forever, join, unless, void, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Bytewise.Json as Json
import Data.IORef (IORef, atomicModifyIORef', modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (groupBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import qualified Data.Text.IO as Text.IO
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (STM, atomically)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Store.WebCommon (HeightsParam (..), LimitParam (..), Param (..))
import Haskoin.Wallet.Cli.Response (Response)
import Haskoin.Wallet.Failure (Failure, failWith, failureText)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, networkNamed, portfolioNetworks, withAnyNetwork)
import Haskoin.Wallet.Store (MempoolGeneration (..), PublishFailure (..), Store (..), checkHealth, transactionsOf)
import Haskoin.Wallet.TestUtils (addressScript, blockMinedAt, keyHashOn, otherAddr, retypedTx, unlessHung, wellReport, whenAskedForTransactions)
import Network.HTTP.Types (Status, hContentType, hLocation, status200, status202, status400, status404, status429, status500, status502)
import Network.Wai (Application, pathInfo, queryString, rawPathInfo, rawQueryString, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (defaultSettings, setOnOpen, setTimeout, testWithApplication, testWithApplicationSettings)
import System.Directory (createDirectoryIfMissing, createFileLink, doesFileExist, findExecutable, makeAbsolute)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import qualified System.IO as IO
import System.Posix.Files (setFileMode)
import System.Posix.IO (closeFd, dup, fdToHandle)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Signals (Signal, sigCONT, sigINT, sigKILL, sigTSTP, signalProcess)
import System.Posix.Terminal (TerminalMode (EnableEcho, ProcessInput), getTerminalAttributes, openPseudoTerminal, terminalMode)
import System.Posix.Types (Fd, ProcessID)
import qualified System.Process as Process
import System.Process.Typed (Process, ProcessConfig, byteStringInput, byteStringOutput, createPipe, getExitCode, getStderr, getStdin, getStdout, nullStream, proc, readProcessStderr, readProcessStdout, runProcess_, setCreateGroup, setEnv, setNewSession, setStderr, setStdin, setStdout, setWorkingDir, unsafeProcessHandle, useHandleClose, useHandleOpen, waitExitCode, waitExitCodeSTM, withProcessTerm, withProcessWait)
import qualified Toml
import UnliftIO.Async (race, wait, withAsync)
import UnliftIO.Temporary (withSystemTempDirectory)

{- Running hw -}

-- | What a run of hw left: its exit code, and what it wrote on its output
-- and on its error output
data Run = Run
  { runExit :: ExitCode,
    runOut :: Text,
    runErr :: Text
  }
  deriving (Show)

-- | What hw printed as one line: each line break read as a space. hw
-- wraps a long sentence between words, at 80 columns, and where the
-- breaks fall depends on the paths the sentence names, which change
-- from one run of the tests to the next. A text compared through this
-- keeps its words, their order and its indented lines.
unwrapped :: Text -> Text
unwrapped = Text.unwords . Text.lines

-- | What hw printed with each paragraph as one line: the lines that
-- follow each other are joined by a space, as 'unwrapped' does for the
-- whole text. An empty line and an indented line, a command to copy,
-- stay lines of their own, so a message of several paragraphs keeps its
-- shape.
unwrappedParagraphs :: Text -> Text
unwrappedParagraphs = Text.unlines . map Text.unwords . groupBy bothFlow . Text.lines
  where
    bothFlow before line = flows before && flows line
    flows line = not (Text.null line) && not (" " `Text.isPrefixOf` line)

-- | The warning about a directory ~/.hw that other users may open, by its
-- path and its mode, with each paragraph on one line ('unwrappedParagraphs')
openToOthersIn :: FilePath -> Text -> Text
openToOthersIn dir mode =
  "Other users of this computer can open the directory "
    <> Text.pack dir
    <> " (mode "
    <> mode
    <> "), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\n  chmod 700 "
    <> Text.pack dir
    <> "\n"

-- | Run a test with a home of its own for hw, removed afterwards. Its
-- config.toml points at a store that refuses every connection: a command
-- that needs the network fails at once, and no test reaches a real store.
-- The real wallet in ~/.hw is out of reach, since hw only sees this home.
withHome :: (FilePath -> IO a) -> IO a
withHome test =
  withSystemTempDirectory "hw-home" $ \home -> do
    useStore home "http://127.0.0.1:1/"
    test home

-- | Run a test with one more home, whose hw talks to the store of the
-- home given: a second computer of the user, which sees the same chain
-- and holds nothing yet
withHomeOnStoreOf :: FilePath -> (FilePath -> IO a) -> IO a
withHomeOnStoreOf first test = withHome $ \home -> onStoreOf first home >> test home

-- | Point the hw of a home at the store of the home given first, for
-- every network, as a user does who gives the address of another server
-- in the configuration file. What the home holds stays as it is: a
-- wallet that synced with its own store then asks a store that may have
-- another chain.
onStoreOf :: FilePath -> FilePath -> IO ()
onStoreOf first home = do
  hosts <- Map.filterWithKey (\key _ -> "host-" `Text.isPrefixOf` key) <$> configKeysOf first
  when (Map.null hosts) $ fail "The configuration file of the home names no store"
  writeFile (storeUrlFile home) =<< readFile (storeUrlFile first)
  editConfig home (Map.union hosts)

-- | Run a test with a home hw never ran in, removed afterwards. It has no
-- ~/.hw, so hw is not set up there: plain hw runs its setup, and a
-- command is refused. Nothing points hw at a store, so a test that needs
-- one writes the configuration file first. The real wallet in ~/.hw is
-- out of reach, as with 'withHome'.
withNewHome :: (FilePath -> IO a) -> IO a
withNewHome = withSystemTempDirectory "hw-new-home"

-- | Point the hw of a home at a server that has the store of each
-- network under the name of the network, as the public server does and
-- as the server of the tests does: the store of btc is at the address
-- given, then btc and a slash. hw works on Bitcoin by default. Unlike the
-- configuration file hw writes for a new home, which shows btc and bch,
-- this one shows every network, so that the tests work on the test
-- networks too. A test of the hidden networks sets the ones its home
-- shows ('setShownNetworks').
useStore :: FilePath -> String -> IO ()
useStore home url = useStoreOf everyNetworkName home url

-- | 'useStore', with a server for the networks named alone: the others
-- are shown offline, with no server
useStoreOf :: [Text] -> FilePath -> String -> IO ()
useStoreOf served home url = do
  -- The mode hw gives the ~/.hw it makes: one that others may open gets
  -- a warning at every command
  createDirectoryIfMissing True (home </> ".hw")
  setFileMode (home </> ".hw") 0o700
  writeFile (storeUrlFile home) url
  writeConfigKeys home $
    Map.fromList $
      ("default-network", "btc")
        : [("host-" <> name, Toml.Text (if name `elem` served then storeAddress url name else "offline")) | name <- everyNetworkName]

-- | Link a program of test/data/programs into a folder, and give the path
-- of the link. No test writes a program that it then runs: see the README
-- there.
linkProgram :: String -> FilePath -> IO FilePath
linkProgram name folder = do
  program <- makeAbsolute ("test/data/programs" </> name)
  let link = folder </> name
  createFileLink program link
  return link

-- | Name the store of another network as the server of a network of a
-- home, as a mistake in the configuration file does: the address of the
-- store of bch under the key host-btc. The address, as a message of hw
-- names it. The store answers its health check with its own network.
misnameStore :: FilePath -> Text -> Text -> IO Text
misnameStore home net other = do
  held <- configKeyOf home ("host-" <> other)
  case held of
    Just (Toml.Text address) -> address <$ setConfigKey home ("host-" <> net) (Toml.Text address)
    _ -> fail $ "The home has no server for " <> Text.unpack other

-- | The address of the store of a network at a server that has each store
-- under the name of its network: http://127.0.0.1:1/btc/ for btc at
-- http://127.0.0.1:1/
storeAddress :: String -> Text -> Text
storeAddress url name = Text.pack url <> name <> "/"

-- | The names of the eight networks of a portfolio, in their order
everyNetworkName :: [Text]
everyNetworkName = ["btc", "bch", "btctest", "btctest4", "btcreg", "bchtest3", "bchtest4", "bchreg"]

-- | Show these networks alone in the configuration file of a home, by
-- their names: the key of each other network is none, which hides it. A
-- network named keeps its server. A hidden one gets back the store of the
-- home ('useStoreOf'), as a user who shows a network again gives it its
-- server: a test may hide a network, then show it again.
setShownNetworks :: FilePath -> [Text] -> IO ()
setShownNetworks home names = do
  url <- readFile (storeUrlFile home)
  let shownAs name held
        | name `notElem` names = Just (Toml.Text "none")
        | held `elem` [Nothing, Just (Toml.Text "none")] = Just (Toml.Text (storeAddress url name))
        | otherwise = held
  editConfig home $ \keys -> foldr (\name -> Map.alter (shownAs name) ("host-" <> name)) keys everyNetworkName

-- | The file of a home that keeps the address of its server, where
-- 'setShownNetworks' finds the store of a network it shows again. It is
-- out of the data directory, so hw never reads it.
storeUrlFile :: FilePath -> FilePath
storeUrlFile home = home </> "store-url"

-- | The address of the server of a home, as 'useStore' was given it:
-- http:\/\/127.0.0.1:1\/ for a server on the port 1. Its port differs from
-- run to run, and a message of hw that names a store has it.
serverOf :: FilePath -> IO Text
serverOf home = Text.pack <$> readFile (storeUrlFile home)

-- | The configuration file of a home
configOf :: FilePath -> FilePath
configOf home = home </> ".hw" </> "config.toml"

-- | The database of a home
databaseOf :: FilePath -> FilePath
databaseOf home = home </> ".hw" </> "portfolios.sqlite"

-- | Set the default network of the configuration file of a home, or take
-- it away
setDefaultNetwork :: FilePath -> Maybe Text -> IO ()
setDefaultNetwork home netM =
  editConfig home $ maybe (Map.delete "default-network") (Map.insert "default-network" . Toml.Text) netM

-- | The keys of the configuration file of a home, each with its value,
-- as the file has them now. The TOML library reads the file, not hw, so
-- a test of what hw wrote does not ask hw.
configKeysOf :: FilePath -> IO (Map.Map Text Toml.Value)
configKeysOf home = do
  text <- Text.IO.readFile (configOf home)
  case Toml.parse text of
    Right (Toml.MkTable keys) -> return (Toml.forgetValueAnns . snd <$> keys)
    Left problem -> fail ("The configuration file of the home is not TOML: " <> problem)

-- | The value of a key of the configuration file of a home, as the file
-- has it now: Nothing when the file has no such key
configKeyOf :: FilePath -> Text -> IO (Maybe Toml.Value)
configKeyOf home key = Map.lookup key <$> configKeysOf home

-- | Set a key of the configuration file of a home, such as default-type
-- to "bip84"
setConfigKey :: FilePath -> Text -> Toml.Value -> IO ()
setConfigKey home key value = editConfig home (Map.insert key value)

-- | Remove a key from the configuration file of a home, as a user does
-- who deletes its line: hw then takes the default of the key
removeConfigKey :: FilePath -> Text -> IO ()
removeConfigKey home key = editConfig home (Map.delete key)

-- | Set the unit of the amounts without --unit, by its name, in the
-- configuration file of a home
setUnit :: FilePath -> Text -> IO ()
setUnit home name = setConfigKey home "unit" (Toml.Text name)

-- | Set the view of the listings without --compact, --verbose or
-- --tabular, by its name, in the configuration file of a home
setListingView :: FilePath -> Text -> IO ()
setListingView home name = setConfigKey home "listing-view" (Toml.Text name)

-- | Set whether the listings list their rows in the reverse order
-- without --reverse or --no-reverse, in the configuration file of a home
setListingReverse :: FilePath -> Bool -> IO ()
setListingReverse home reversed = setConfigKey home "listing-reverse" (Toml.Bool reversed)

-- | Give tags an account of the journal for ledger, in the table
-- journal-accounts of the configuration file of a home: each tag with
-- its account
setJournalAccounts :: FilePath -> [(Text, Text)] -> IO ()
setJournalAccounts home accounts =
  setConfigKey home "journal-accounts" (Toml.Table (Toml.MkTable (Map.fromList [(tag, ((), Toml.Text account)) | (tag, account) <- accounts])))

-- | Change the keys of the configuration file of a home. The file is
-- written whole again, as the TOML library writes it, without the
-- comments it had: a test that looks at the text of the file writes that
-- text itself.
editConfig :: FilePath -> (Map.Map Text Toml.Value -> Map.Map Text Toml.Value) -> IO ()
editConfig home edit = writeConfigKeys home . edit =<< configKeysOf home

-- | Write the configuration file of a home with these keys alone
writeConfigKeys :: FilePath -> Map.Map Text Toml.Value -> IO ()
writeConfigKeys home keys =
  writeFile (configOf home) (show (Toml.prettyToml (Toml.MkTable ((,) () <$> keys))) <> "\n")

-- | The hw binary of this build. The one on the PATH may be another
-- version, so it is never looked up there: it is next to the binary of the
-- tests, as stack and cabal build them (build-tool-depends).
hwBinary :: IO FilePath
hwBinary = do
  tests <- getExecutablePath
  let builds = takeDirectory (takeDirectory tests)
      -- stack: build/spec/spec, build/hw/hw; cabal: t/spec/build/spec/spec,
      -- x/hw/build/hw/hw; cabal -O0: t/spec/noopt/build/spec/spec,
      -- x/hw/noopt/build/hw/hw
      candidates =
        [ builds </> "hw" </> "hw",
          takeDirectory (takeDirectory builds) </> "x" </> "hw" </> "build" </> "hw" </> "hw",
          takeDirectory (takeDirectory (takeDirectory (takeDirectory builds))) </> "x" </> "hw" </> "noopt" </> "build" </> "hw" </> "hw"
        ]
  found <- filterM doesFileExist candidates
  case found of
    binary : _ -> return binary
    [] -> fail $ "The hw binary of this build is not next to the tests: " <> show candidates

-- | Run hw in a home, with the given arguments and the given lines typed
-- on its input, which then ends. Nothing but HOME is in its environment:
-- no locale, as cron jobs and containers run it. A run longer than five
-- minutes fails the test.
hw :: FilePath -> [String] -> [Text] -> IO Run
hw = hwWithEnv []

-- | Run hw as 'hw' does, with these variables added to its environment:
-- TZ, for instance, to show the times on a clock the test knows
hwWithEnv :: [(String, String)] -> FilePath -> [String] -> [Text] -> IO Run
hwWithEnv extra home args typed = do
  binary <- hwBinary
  withinFiveMinutes args $
    runAlone "" (("HOME", home) : extra) home (binary : args) (encodeUtf8 (Text.unlines typed))

-- | A standard stream of hw that the program that starts it closed, as a
-- shell does with @\<&-@, @>&-@ or @2>&-@
data ClosedStream = ClosedInput | ClosedOutput | ClosedErrorOutput

-- | Run hw as 'hw' does, with nothing typed, but with one of its three
-- standard streams closed. The 'Run' holds what hw wrote to the open
-- outputs, and an empty text for a closed one. An hw that never ends is
-- killed after five minutes: with its output closed, a kill (SIGTERM) did
-- not end it.
hwWithClosed :: ClosedStream -> FilePath -> [String] -> IO Run
hwWithClosed stream home args = do
  binary <- hwBinary
  withinFiveMinutes args $ runAlone closing [("HOME", home)] home (binary : args) ""
  where
    closing = case stream of
      ClosedInput -> "<&-"
      ClosedOutput -> ">&-"
      ClosedErrorOutput -> "2>&-"

-- | Run hw as 'hw' does, with nothing typed and one argument, given as bash
-- writes it between @$'@ and @'@: @caf\\xe9@ ends with the byte 0xE9. An
-- argument of 'hw' is text, and can hold no byte that is not UTF-8.
hwWithBytes :: FilePath -> String -> IO Run
hwWithBytes home argument = do
  binary <- hwBinary
  withinFiveMinutes [argument] $ runAlone ("$'" <> argument <> "'") [("HOME", home)] home [binary] ""

-- | Run hw as 'hw' does, with its input read from the path given, as a
-- shell does with @hw \< path@: a file, whose text hw gets as it is, with
-- no new line added, or a directory, which cannot be read
hwReadingFrom :: FilePath -> FilePath -> [String] -> IO Run
hwReadingFrom input home args = do
  binary <- hwBinary
  withinFiveMinutes args $ runAlone ("< '" <> input <> "'") [("HOME", home)] home (binary : args) ""

-- | Run a program by its path until it ends, with nothing in its
-- environment but the variables given, in the working directory given, and
-- with an input. The first text is what a shell writes after a command, to
-- redirect or close its streams or to add an argument, or nothing.
runAlone :: String -> [(String, String)] -> FilePath -> [String] -> BS.ByteString -> IO Run
runAlone after vars workingDir line input = do
  process <- case (after, line) of
    ("", program : arguments) -> return (proc program arguments)
    _ -> do
      bash <- maybe (fail "There is no bash on the PATH") return =<< findExecutable "bash"
      return (proc bash (["-c", "exec \"$@\" " <> after, "bash"] <> line))
  let configured =
        setStdin (byteStringInput (BL.fromStrict input))
          . setStdout byteStringOutput
          . setStderr byteStringOutput
          . setEnv vars
          . setWorkingDir workingDir
          $ process
  (code, out, err) <- runOrKill configured $ \running ->
    (,,) <$> waitExitCodeSTM running <*> getStdout running <*> getStderr running
  return $ Run code (textOf out) (textOf err)

-- | The process of a run of 'hwWithEnv', with the lines typed on its input
hwProcess :: [(String, String)] -> FilePath -> [String] -> [Text] -> IO (ProcessConfig () () ())
hwProcess extra home args typed = do
  binary <- hwBinary
  return
    . setStdin (byteStringInput (BL.fromStrict (encodeUtf8 (Text.unlines typed))))
    . setEnv (("HOME", home) : extra)
    . setWorkingDir home
    $ proc binary args

-- | Fail the test when a run of hw with these arguments takes more than five
-- minutes
withinFiveMinutes :: [String] -> IO a -> IO a
withinFiveMinutes args action =
  unlessHung action >>= maybe (fail $ "hw " <> unwords args <> " did not finish within five minutes") return

-- | What a program wrote, as text
textOf :: BL.ByteString -> Text
textOf = decodeUtf8 . BL.toStrict

-- | Run hw as 'hw' does, with its error output on a terminal, as a user
-- has it, and these variables added to its environment. 'runErr' is all
-- the terminal received, its control codes included, and a new line comes
-- as a carriage return and a line feed.
hwOnTerminal :: [(String, String)] -> FilePath -> [String] -> [Text] -> IO Run
hwOnTerminal = hwOnTerminalSized Nothing

-- | Run hw as 'hwOnTerminal' does, on a terminal of the rows given and
-- of 80 columns
hwOnTerminalOfRows :: Int -> [(String, String)] -> FilePath -> [String] -> [Text] -> IO Run
hwOnTerminalOfRows rows = hwOnTerminalSized (Just rows)

-- | Give a terminal the rows given, if any, and 80 columns, as the
-- program stty sets them. A terminal no window was set on tells no size.
ofRows :: Maybe Int -> IO.Handle -> IO ()
ofRows rowsM terminal =
  forM_ rowsM $ \rows ->
    runProcess_ (setStdin (useHandleOpen terminal) (proc "stty" ["cols", "80", "rows", show rows]))

-- | Run hw with its error output on a terminal, of the rows given if any
hwOnTerminalSized :: Maybe Int -> [(String, String)] -> FilePath -> [String] -> [Text] -> IO Run
hwOnTerminalSized rowsM extra home args typed = do
  binary <- hwBinary
  (screenFd, terminalFd) <- openPseudoTerminal
  screen <- fdToHandle screenFd
  terminal <- fdToHandle terminalFd
  ofRows rowsM terminal
  let process =
        setStdin (byteStringInput (BL.fromStrict (encodeUtf8 (Text.unlines typed))))
          . setStderr (useHandleClose terminal)
          . setEnv (("HOME", home) : ("TERM", "xterm") : extra)
          . setWorkingDir home
          $ proc binary args
  -- Read as it comes: hw would stop on a terminal nobody reads
  done <- unlessHung $ withAsync (shownOn screen) $ \shown -> do
    (code, out) <- readProcessStdout process
    (,,) code out <$> wait shown
  case done of
    Nothing -> fail $ "hw " <> unwords args <> " did not finish within five minutes"
    Just (code, out, shown) -> return $ Run code (decodeUtf8 (BL.toStrict out)) (decodeUtf8 shown)

-- | Run hw as a user at a keyboard has it: its input and its error output
-- on one terminal, with keys pressed on it, and these variables added to
-- its environment. Each step waits for a text to show on the terminal,
-- after what the step before waited for, then presses its keys, given as
-- the bytes the terminal sends for them: an arrow key is an escape
-- sequence. hw reads the keys of a menu one by one, so the keys of a step
-- are pressed only once its menu shows. 'runErr' is all the terminal
-- received, its control codes included, and a new line comes as a
-- carriage return and a line feed. 'runOut' is the answer, which is not
-- on the terminal. A text that never shows ends the steps: hw is left to
-- end, or the five minutes run out.
hwAtKeyboard :: [(String, String)] -> FilePath -> [String] -> [(Text, BS.ByteString)] -> IO Run
hwAtKeyboard extra home args steps = do
  binary <- hwBinary
  atKeyboard Nothing extra home binary args steps

-- | Run hw as 'hwAtKeyboard' does, on a terminal of the rows given and
-- of 80 columns: hw then knows how tall the screen is
hwAtKeyboardOfRows :: Int -> [(String, String)] -> FilePath -> [String] -> [(Text, BS.ByteString)] -> IO Run
hwAtKeyboardOfRows rows extra home args steps = do
  binary <- hwBinary
  atKeyboard (Just rows) extra home binary args steps

-- | Run hw at a keyboard as 'hwAtKeyboard' does, from a shell that reads
-- a line of the terminal once hw has ended, as the shell of the user
-- reads its next command: the run, and the line the shell read, empty
-- when the terminal had none. What is typed ahead of the questions of hw
-- and that hw does not read waits on the terminal for the shell, which
-- shows it, runs it as a command and keeps it in its history. A paste of
-- several lines is typed ahead so: give it as the keys of one step.
hwThenShell :: FilePath -> [String] -> [(Text, BS.ByteString)] -> IO (Run, Text)
hwThenShell home args steps = hwThenShellTyping home args [(shown, Keys keys) | (shown, keys) <- steps]

-- | What a step of a run at a keyboard puts on the terminal
data Typed
  = -- | Keys pressed, or a short paste: the terminal gets them at once
    Keys BS.ByteString
  | -- | A long paste, as the program of a terminal writes one: in pieces
    -- of the bytes given, with a pause of the microseconds given after
    -- each. xterm writes 128 bytes at a turn of its loop with no pause,
    -- and a paste over ssh comes in pieces of 4095 bytes, some
    -- milliseconds apart. The steps after it wait for the last piece.
    -- The terminal is one that never marks a paste.
    InPieces Int Int BS.ByteString
  | -- | A paste written as 'InPieces' writes it, by a terminal that marks
    -- a paste when the program asked it to, as the terminals of today
    -- do: the paste is between the two marks of a bracketed paste when
    -- the program has turned them on and not off since, and without them
    -- otherwise.
    MarkedPaste Int Int BS.ByteString

-- | Run hw at a keyboard as 'hwAtKeyboard' does, with a paste that comes
-- in pieces among its steps
hwAtKeyboardTyping :: FilePath -> [String] -> [(Text, Typed)] -> IO Run
hwAtKeyboardTyping home args steps = do
  binary <- hwBinary
  atKeyboardTyping Nothing [] home binary args steps

-- | 'hwThenShell', with a paste that comes in pieces among its steps
hwThenShellTyping :: FilePath -> [String] -> [(Text, Typed)] -> IO (Run, Text)
hwThenShellTyping = thenShell "" []

-- | 'hwThenShellTyping', with the error output of hw in the file given
-- and not on the terminal, as hw 2> file has it: the terminal shows no
-- prompt, and 'runErr' is what hw wrote to the terminal itself
hwThenShellErrorsIn :: FilePath -> FilePath -> [String] -> [(Text, Typed)] -> IO (Run, Text)
hwThenShellErrorsIn file = thenShell " 2> \"$HW_ERRORS\"" [("HW_ERRORS", file)]

-- | Run hw at a keyboard from a shell that reads a line of the terminal
-- once hw has ended, as 'hwThenShell' tells, with the redirection given
-- after the command of hw and these variables in the environment
thenShell :: String -> [(String, String)] -> FilePath -> [String] -> [(Text, Typed)] -> IO (Run, Text)
thenShell redirection extra home args steps = do
  binary <- hwBinary
  -- bash waits half a second for a line, and writes it after the answer
  let script = "\"$0\" \"$@\"" <> redirection <> "; code=$?; IFS= read -r -t 0.5 line; printf '\\n" <> marker <> "%s' \"$line\"; exit $code"
      marker = "left on the terminal: "
  run <- atKeyboardTyping Nothing extra home "bash" ("-c" : script : binary : args) steps
  let (out, left) = Text.breakOnEnd (Text.pack marker) (runOut run)
  return (run {runOut = fromMaybe out (Text.stripSuffix (Text.pack ("\n" <> marker)) out)}, left)

-- | Run a program as a user at a keyboard has it, as 'hwAtKeyboard'
-- tells, on a terminal of the rows given if any
atKeyboard :: Maybe Int -> [(String, String)] -> FilePath -> FilePath -> [String] -> [(Text, BS.ByteString)] -> IO Run
atKeyboard rowsM extra home program args steps = atKeyboardTyping rowsM extra home program args [(shown, Keys keys) | (shown, keys) <- steps]

-- | 'atKeyboard', with what each step puts on the terminal ('Typed'). A
-- thread of its own writes it, one step after the other, while the
-- screen is read: a terminal that echoes a long paste would otherwise
-- wait for a reader, and the paste for the terminal.
atKeyboardTyping :: Maybe Int -> [(String, String)] -> FilePath -> FilePath -> [String] -> [(Text, Typed)] -> IO Run
atKeyboardTyping rowsM extra home program args steps = do
  (screenFd, terminalFd) <- openPseudoTerminal
  -- The keys go in through a descriptor of their own: a handle on a
  -- terminal cannot be read and written in turns
  keyboard <- dup screenFd
  screen <- fdToHandle screenFd
  terminal <- fdToHandle terminalFd
  ofRows rowsM terminal
  toType <- newChan
  let process =
        setStdin (useHandleOpen terminal)
          . setStderr (useHandleClose terminal)
          -- A variable given takes the place of the one set here: a
          -- program reads the first of two with one name
          . setEnv (extra <> [variable | variable@(name, _) <- [("HOME", home), ("TERM", "xterm")], name `notElem` map fst extra])
          . setWorkingDir home
          $ proc program args
      found marker seen = encodeUtf8 marker `BS.isInfixOf` seen
      -- All the terminal showed, with the keys of each step pressed once
      -- its text showed in what came after the step before
      pressing seen from pending = case pending of
        (marker, keys) : later
          | found marker (BS.drop from seen) -> do
              writeChan toType (asTerminalWrites seen keys)
              pressing seen (BS.length seen) later
        _ -> do
          more <- try (BS.hGetSome screen 4096) :: IO (Either IOException BS.ByteString)
          case more of
            Right bytes | not (BS.null bytes) -> pressing (seen <> bytes) from pending
            _ -> return seen
      -- A terminal whose program has ended takes no more keys
      typing = forever $ do
        keys <- readChan toType
        try (typeOn keyboard keys) :: IO (Either IOException ())
  done <- unlessHung $ withAsync typing $ \_ -> withAsync (pressing BS.empty 0 steps) $ \shown -> do
    (code, out) <- runOrKill (setStdout byteStringOutput process) $ \running ->
      (,) <$> waitExitCodeSTM running <*> getStdout running
    (,,) code out <$> wait shown
  closeFd keyboard
  case done of
    Nothing -> fail $ program <> " " <> unwords args <> " did not finish within five minutes"
    Just (code, out, shown) -> return $ Run code (decodeUtf8 (BL.toStrict out)) (decodeUtf8 shown)

-- | Run a program to its end, and read what the caller takes of it once
-- it ended: its exit code, and what it wrote. When the caller gives up on
-- it, as after five minutes, the program is killed, and those that it started
-- before it: an hw that waits for a key would keep the test waiting with
-- it, for good. The library that runs the program cannot do it: it first
-- stops its own wait for the program, which did not stop in a run of the
-- tests.
runOrKill :: ProcessConfig stdin stdout stderr -> (Process stdin stdout stderr -> STM a) -> IO a
runOrKill process readEnd =
  withProcessWait process $ \running ->
    atomically (readEnd running) `onException` killed running
  where
    killed running = do
      pidM <- Process.getPid (unsafeProcessHandle running)
      forM_ pidM $ \pid -> do
        children <- childrenOf pid
        forM_ (children <> [pid]) $ \each ->
          try (signalProcess sigKILL each) :: IO (Either IOException ())
      -- Its end is known before the library looks for it
      void (atomically (waitExitCodeSTM running))

-- | The processes a process started and that still run, or none when it
-- has ended
childrenOf :: ProcessID -> IO [ProcessID]
childrenOf pid = do
  -- Linux lists the children of a thread there
  listed <- try (readFile ("/proc/" <> show pid <> "/task/" <> show pid <> "/children")) :: IO (Either IOException String)
  return (either (const []) (map read . words) listed)

-- | What a step types, as its terminal writes it given all that the
-- program has shown so far: a paste of a terminal that marks its pastes
-- gets the two marks when the last word of the program on them turned
-- them on
asTerminalWrites :: BS.ByteString -> Typed -> Typed
asTerminalWrites seen typed = case typed of
  MarkedPaste size pause bytes
    | marksPastes seen -> InPieces size pause ("\ESC[200~" <> bytes <> "\ESC[201~")
    | otherwise -> InPieces size pause bytes
  _ -> typed

-- | Whether a terminal marks its pastes, given all that the program has
-- written to it: the last word of the program on the marks turned them
-- on. A terminal marks none before it is asked.
marksPastes :: BS.ByteString -> Bool
marksPastes = lastWord False
  where
    -- The program turns the marks on with ESC [ ? 2004 h, and off with
    -- the same and an l: 7 bytes before the letter
    lastWord on shown = case BS.breakSubstring "\ESC[?2004" shown of
      (_, rest)
        | BS.null rest -> on
        | otherwise -> lastWord ("h" `BS.isPrefixOf` BS.drop 7 rest) (BS.drop 7 rest)

-- | Put on a terminal, through the descriptor of its keyboard, what a
-- step types
typeOn :: Fd -> Typed -> IO ()
typeOn keyboard typed = case typed of
  Keys keys -> written keys
  InPieces size pause bytes -> forM_ (pieces size bytes) $ \piece -> written piece >> threadDelay pause
  MarkedPaste size pause bytes -> typeOn keyboard (InPieces size pause bytes)
  where
    written bytes = unless (BS.null bytes) $ do
      count <- fdWrite keyboard bytes
      written (BS.drop (fromIntegral count) bytes)
    pieces size bytes
      | BS.null bytes = []
      | otherwise = BS.take size bytes : pieces size (BS.drop size bytes)

-- | Run hw as 'hw' does, with its answer on a terminal, as a user reads it,
-- and these variables added to its environment. 'runOut' is all the
-- terminal received, its control codes included, and a new line comes as a
-- carriage return and a line feed.
--
-- The terminal tells hw no width, as one no window was ever set on, so hw
-- lays its answer out as it does for a file ('hwOnScreenOf' gives one a
-- width).
hwOnScreen :: [(String, String)] -> FilePath -> [String] -> IO Run
hwOnScreen extra home args = hwOnScreenSized Nothing extra home args []

-- | Run hw as 'hwOnScreen' does, on a terminal of the columns given and
-- of 24 rows: hw lays its answer out for that width
hwOnScreenOf :: Int -> [(String, String)] -> FilePath -> [String] -> IO Run
hwOnScreenOf columns extra home args = hwOnScreenSized (Just columns) extra home args []

-- | Run hw as 'hwOnScreen' does, with these lines on its standard input:
-- the answers to its questions, as a mnemonic, which hw then reads from
-- a pipe while its answer is on a terminal
hwOnScreenTyped :: [(String, String)] -> FilePath -> [String] -> [Text] -> IO Run
hwOnScreenTyped = hwOnScreenSized Nothing

-- | Run hw with its answer on a terminal, of the columns given if any
-- (the program stty sets them), and the lines given on its standard input
hwOnScreenSized :: Maybe Int -> [(String, String)] -> FilePath -> [String] -> [Text] -> IO Run
hwOnScreenSized columnsM extra home args typed = do
  binary <- hwBinary
  (screenFd, terminalFd) <- openPseudoTerminal
  screen <- fdToHandle screenFd
  terminal <- fdToHandle terminalFd
  forM_ columnsM $ \columns ->
    runProcess_ (setStdin (useHandleOpen terminal) (proc "stty" ["cols", show columns, "rows", "24"]))
  let process =
        setStdin (byteStringInput (BL.fromStrict (encodeUtf8 (Text.unlines typed))))
          . setStdout (useHandleClose terminal)
          . setEnv (("HOME", home) : ("TERM", "xterm") : extra)
          . setWorkingDir home
          $ proc binary args
  -- Read as it comes: hw would stop on a terminal nobody reads
  done <- unlessHung $ withAsync (shownOn screen) $ \shown -> do
    (code, err) <- readProcessStderr process
    (,,) code err <$> wait shown
  case done of
    Nothing -> fail $ "hw " <> unwords args <> " did not finish within five minutes"
    Just (code, err, out) -> return $ Run code (decodeUtf8 out) (decodeUtf8 (BL.toStrict err))

-- | All a terminal shows until the last program on it ends. Linux then
-- fails the read rather than giving an end of file.
shownOn :: IO.Handle -> IO BS.ByteString
shownOn screen = go BS.empty
  where
    go seen = do
      more <- try (BS.hGetSome screen 4096) :: IO (Either IOException BS.ByteString)
      case more of
        Right bytes | not (BS.null bytes) -> go (seen <> bytes)
        _ -> return seen

-- | Run hw in a home and look at its process while it waits for a line to
-- be typed. The test gets the id of the process once hw has shown the
-- prompt given on its error output. Nothing is ever typed, and hw is
-- stopped when the test is done. A prompt that does not show within five
-- minutes fails the test.
whileHwWaitsAt :: FilePath -> [String] -> Text -> (ProcessID -> IO a) -> IO a
whileHwWaitsAt home args prompt look = do
  binary <- hwBinary
  let process =
        setStdin createPipe
          . setStdout nullStream
          . setStderr createPipe
          . setEnv [("HOME", home)]
          . setWorkingDir home
          $ proc binary args
  withHwRunning process $ \running -> do
    shown <- unlessHung (shownUpTo prompt (getStderr running))
    pid <- Process.getPid (unsafeProcessHandle running)
    case (shown, pid) of
      (Just seen, Just waiting) | prompt `shownIn` seen -> look waiting
      (Just seen, _) -> fail $ "hw " <> unwords args <> " ended without asking, after: " <> show seen
      (Nothing, _) -> fail $ "hw " <> unwords args <> " did not ask within five minutes"

-- | hw while it runs with a pipe on each of its three streams, as a
-- program that starts it has it: there is no terminal
data Piped = Piped
  { -- | Its process, for a signal
    pipedProcess :: ProcessID,
    -- | Wait for the next line of its error output, and give it without
    -- its new line: nothing once that output has ended
    nextErrorLine :: IO (Maybe Text),
    -- | Write a line on its input
    writeLine :: Text -> IO (),
    -- | End its input, as a program that closes the pipe does
    endInput :: IO (),
    -- | Whether hw still runs
    stillRuns :: IO Bool,
    -- | Wait for hw to end: how it ended, and all it wrote on its output
    pipedEnd :: IO (ExitCode, Text)
  }

-- | Run hw in a home with a pipe on each of its three streams, and run
-- the test while it runs: the test reads its error output line by line
-- as hw writes it, writes on its input, and waits for its end. hw is
-- killed when the test is done with it, if it still runs. A test that
-- takes more than five minutes fails.
hwPiped :: FilePath -> [String] -> (Piped -> IO a) -> IO a
hwPiped = hwPipedWithEnv []

-- | Run hw as 'hwPiped' does, with these variables added to its
-- environment
hwPipedWithEnv :: [(String, String)] -> FilePath -> [String] -> (Piped -> IO a) -> IO a
hwPipedWithEnv extra home args test = do
  binary <- hwBinary
  let process =
        setStdin createPipe
          . setStdout byteStringOutput
          . setStderr createPipe
          . setEnv (("HOME", home) : extra)
          . setWorkingDir home
          $ proc binary args
  withinFiveMinutes args . withHwRunning process $ \running -> do
    pid <- maybe (fail ("hw " <> unwords args <> " has no process")) return =<< Process.getPid (unsafeProcessHandle running)
    test
      Piped
        { pipedProcess = pid,
          nextErrorLine = either (const Nothing) (Just . decodeUtf8) <$> (try (C8.hGetLine (getStderr running)) :: IO (Either IOException BS.ByteString)),
          writeLine = \line -> BS.hPut (getStdin running) (encodeUtf8 line <> "\n") >> IO.hFlush (getStdin running),
          endInput = IO.hClose (getStdin running),
          stillRuns = (== Nothing) <$> getExitCode running,
          pipedEnd = (,) <$> waitExitCode running <*> (textOf <$> atomically (getStdout running))
        }

-- | The lines hw writes on its error output from now on, up to the first
-- one the test names, which is the last of them. An output that ends
-- before that line fails the test, with the lines it had.
errorLinesTo :: Piped -> (Text -> Bool) -> IO [Text]
errorLinesTo run isLast = go []
  where
    go seen = do
      next <- nextErrorLine run
      case next of
        Just line | isLast line -> return (seen <> [line])
        Just line -> go (seen <> [line])
        Nothing -> fail ("The error output of hw ended before the line the test waits for, after: " <> show seen)

-- | Run hw as 'hwPiped' does, and send it the signal once the action
-- given returns, as the program that started it does to stop it: how hw
-- ended, and all it wrote on its output. The action gets the run, to
-- wait for a line of the error output.
hwPipedSignalledOnce :: Signal -> (Piped -> IO ()) -> FilePath -> [String] -> IO (ExitCode, Text)
hwPipedSignalledOnce signal moment home args =
  hwPiped home args $ \run -> do
    moment run
    signalProcess signal (pipedProcess run)
    pipedEnd run

-- | Start hw, and end it when the test is done with it, if it still runs.
-- hw is killed, and seen to be gone, before anything else is cleaned up.
--
-- 'withProcessTerm' alone is not enough for a hw that waits for a line. It
-- closes the pipes of hw first, so hw reads the end of its input and ends
-- by itself. It then stops its own wait for hw, and waits a second time
-- when that wait had not ended. On a busy computer, the first wait may
-- have taken hw out of the processes of the system already, and the
-- second one fails: \"waitForProcess: does not exist (No child
-- processes)\". Here the one wait of 'waitExitCode' sees hw end, and
-- 'withProcessTerm' finds nothing left to stop.
--
-- The signal is SIGKILL, which no program can catch or miss: this is the
-- cleanup of a test, and not a test of how hw ends.
withHwRunning :: ProcessConfig stdin stdout stderr -> (Process stdin stdout stderr -> IO a) -> IO a
withHwRunning process test =
  withProcessTerm process $ \running ->
    test running `finally` do
      mapM_ (signalProcess sigKILL) =<< Process.getPid (unsafeProcessHandle running)
      waitExitCode running

-- | Run hw in a home with its input and its error output on a terminal,
-- as a user has it, and send it a signal once it shows the prompt given
-- there: how hw ended, whether the terminal echoed what is typed while
-- hw waited at the prompt, and whether it does once hw has ended. A
-- terminal echoes when it is opened. A prompt that does not show within five
-- minutes fails the test.
hwSignalledAt :: Signal -> FilePath -> [String] -> Text -> IO (ExitCode, Bool, Bool)
hwSignalledAt signal home args prompt =
  hwWaitingAt home args prompt $ \waiting -> do
    echoedAtPrompt <- waiting.modeOn EnableEcho
    signalProcess signal waiting.waitingProcess
    code <- waiting.hwEnd
    (,,) code echoedAtPrompt <$> waiting.modeOn EnableEcho

-- | Run hw as 'hw' does, and interrupt it once the action given returns,
-- as Ctrl-C does: a command that the user ends in the middle of its
-- work. A test gives the moment with a fake store that tells what it
-- was asked ('withChainAskedToTake', 'withChainAskedToList'). What hw wrote is
-- not read. An hw
-- that ends by itself before that moment fails the test, and so does one
-- that the interrupt does not end within five minutes.
hwInterruptedOnce :: IO () -> FilePath -> [String] -> [Text] -> IO ()
hwInterruptedOnce moment home args typed = do
  process <- setStdout nullStream . setStderr nullStream <$> hwProcess [] home args typed
  withinFiveMinutes args . withHwRunning process $ \running -> do
    first <- race (waitExitCode running) moment
    case first of
      Left code -> fail $ "hw " <> unwords args <> " ended by itself before it was interrupted: " <> show code
      Right () -> do
        mapM_ (signalProcess sigINT) =<< Process.getPid (unsafeProcessHandle running)
        void (waitExitCode running)

-- | Run hw as 'hwSignalledAt' does, and send it the signal twice, half a
-- second apart, while it waits for the end of a paste as it ends: how hw
-- ended, whether the terminal echoes then, and whether it gives its input
-- by lines then. At the prompt, the terminal starts a paste with a line
-- that answers nothing, and never marks its end. hw asks again, the first
-- signal ends it there, and hw waits two seconds for the end of the
-- paste before it goes.
hwSignalledTwiceInPaste :: Signal -> FilePath -> [String] -> Text -> IO (ExitCode, Bool, Bool)
hwSignalledTwiceInPaste signal home args prompt =
  hwWaitingAt home args prompt $ \waiting -> do
    typeOn waiting.itsKeyboard (Keys "\ESC[200~a paste with no end\n")
    asked <- shownUpTo prompt waiting.onScreen
    unless (prompt `shownIn` asked) $ fail ("hw " <> unwords args <> " did not ask again, after: " <> show asked)
    signalProcess signal waiting.waitingProcess
    threadDelay 500000
    signalProcess signal waiting.waitingProcess
    code <- waiting.hwEnd
    (,,) code <$> waiting.modeOn EnableEcho <*> waiting.modeOn ProcessInput

-- | Run hw as 'hwSignalledAt' does, stop it as Ctrl-Z does once it shows
-- the prompt, then continue it as fg does: whether the terminal echoes
-- what is typed, and whether it marks its pastes, first while hw is
-- stopped, then once hw has continued. The terminal marks its pastes
-- when the last word of hw on them asked so ('marksPastes'). The test
-- waits at each step for hw to say its word: to turn the marks off before
-- it stops, and on once it continues.
hwStoppedAt :: FilePath -> [String] -> Text -> IO ((Bool, Bool), (Bool, Bool))
hwStoppedAt home args prompt =
  hwWaitingAt home args prompt $ \waiting -> do
    let wordOnMarks word = fromMaybe BS.empty <$> unlessHung (shownUpTo word waiting.onScreen)
    signalProcess sigTSTP waiting.waitingProcess
    stopped <- stoppedWithin 300000000 waiting.waitingProcess
    unless stopped $ fail ("hw " <> unwords args <> " did not stop")
    atStop <- (waiting.shownAtPrompt <>) <$> wordOnMarks "\ESC[?2004l"
    whileStopped <- (,) <$> waiting.modeOn EnableEcho <*> pure (marksPastes atStop)
    signalProcess sigCONT waiting.waitingProcess
    atContinue <- (atStop <>) <$> wordOnMarks "\ESC[?2004h"
    -- The word on the marks comes after the modes
    onceContinued <- (,) <$> waiting.modeOn EnableEcho <*> pure (marksPastes atContinue)
    return (whileStopped, onceContinued)

-- | Run hw in a home from an interactive shell on a terminal, as a user
-- types a command there, and once the action given says that hw is busy,
-- stop it as Ctrl-Z does, then continue it in the background as bg does:
-- whether hw was stopped then, and whether it is stopped again within a
-- second of bg. The terminal is the controlling terminal of bash, which
-- gives each command a process group of its own: Ctrl-Z stops the group
-- that has the terminal, and bg continues hw in a group that no longer
-- has it, as a shell does for the user.
hwStoppedThenInBackground :: FilePath -> [String] -> IO () -> IO (Bool, Bool)
hwStoppedThenInBackground home args busy = do
  binary <- hwBinary
  bash <- maybe (fail "There is no bash on the PATH") return =<< findExecutable "bash"
  tty <- maybe (fail "There is no tty on the PATH") return =<< findExecutable "tty"
  -- A session leader with no controlling terminal takes the first one it
  -- opens: the shell opens its terminal again, and runs hw from "$@"
  let shell = "export PS1='" <> shellPrompt <> "'; exec \"" <> bash <> "\" --norc --noprofile -i -s -- \"$@\" <>\"$(\"" <> tty <> "\")\" >&0 2>&0"
      shellPrompt = "shell> "
  waitingAt (setNewSession True) home bash (["-c", shell, "bash", binary] <> args) (Text.pack shellPrompt) $ \waiting -> do
    let atShell keys = do
          typeOn waiting.itsKeyboard (Keys keys)
          void (shownUpTo (Text.pack shellPrompt) waiting.onScreen)
    typeOn waiting.itsKeyboard (Keys "\"$@\"\n")
    busy
    started <- childrenOf waiting.waitingProcess
    case started of
      [itsHw] ->
        flip finally (signalProcess sigKILL itsHw) $ do
          -- The shell shows its prompt once it saw hw stop
          atShell "\x1a"
          stopped <- stoppedWithin 0 itsHw
          atShell "bg\n"
          (,) stopped <$> stoppedWithin 1000000 itsHw
      _ -> fail ("The shell did not start hw " <> unwords args)

-- | Whether a process is stopped within the microseconds given, as Ctrl-Z
-- stops it: it is looked at every 10 milliseconds, and once at least
stoppedWithin :: Int -> ProcessID -> IO Bool
stoppedWithin within pid = do
  stat <- Text.IO.readFile ("/proc/" <> show pid <> "/stat")
  -- The state of the process follows its name, in parentheses: T when it
  -- is stopped
  let state = Text.take 1 (Text.stripStart (Text.drop 1 (Text.dropWhile (/= ')') stat)))
  if state == "T" || within <= 0
    then return (state == "T")
    else threadDelay 10000 >> stoppedWithin (within - 10000) pid

-- | A program while it waits at a prompt on a terminal of its own
data Waiting = Waiting
  { -- | The process of the program
    waitingProcess :: ProcessID,
    -- | All the terminal showed up to the prompt
    shownAtPrompt :: BS.ByteString,
    -- | Where the test reads what the terminal shows after the prompt
    onScreen :: IO.Handle,
    -- | Where the test presses the keys of the terminal
    itsKeyboard :: Fd,
    -- | Whether a mode of the terminal is on now
    modeOn :: TerminalMode -> IO Bool,
    -- | Wait for the program to end, and give how it ended
    hwEnd :: IO ExitCode
  }

-- | Run hw in a home with its input and its error output on a terminal,
-- as a user has it, and run the test once hw shows the prompt given
-- there. hw is in a process group of its own, as a shell with job
-- control starts it: the system stops no program on Ctrl-Z in a group
-- that no shell watches. A prompt that does not show within five minutes
-- fails the test, and so does a test that takes longer.
hwWaitingAt :: FilePath -> [String] -> Text -> (Waiting -> IO a) -> IO a
hwWaitingAt home args prompt test = do
  binary <- hwBinary
  waitingAt (setCreateGroup True) home binary args prompt test

-- | Run a program as 'hwWaitingAt' runs hw, in the process group or the
-- session the setting given starts it in
waitingAt :: (ProcessConfig () () () -> ProcessConfig () () ()) -> FilePath -> FilePath -> [String] -> Text -> (Waiting -> IO a) -> IO a
waitingAt grouped home program args prompt test = do
  (screenFd, terminalFd) <- openPseudoTerminal
  keys <- dup screenFd
  screen <- fdToHandle screenFd
  terminal <- fdToHandle terminalFd
  let command =
        setStdin (useHandleOpen terminal)
          . setStdout nullStream
          . setStderr (useHandleOpen terminal)
          . setEnv [("HOME", home), ("TERM", "xterm")]
          . setWorkingDir home
          . grouped
          $ proc program args
  done <- unlessHung $ withHwRunning command $ \running -> do
    seen <- shownUpTo prompt screen
    pid <- Process.getPid (unsafeProcessHandle running)
    case pid of
      Just waiting
        | prompt `shownIn` seen ->
            test
              Waiting
                { waitingProcess = waiting,
                  shownAtPrompt = seen,
                  onScreen = screen,
                  itsKeyboard = keys,
                  modeOn = \mode -> terminalMode mode <$> getTerminalAttributes terminalFd,
                  hwEnd = waitExitCode running
                }
      _ -> fail (named <> " ended without asking, after: " <> show seen)
  closeFd keys
  IO.hClose screen
  IO.hClose terminal
  maybe (fail $ named <> " did not ask within five minutes") return done
  where
    named = unwords (takeFileName program : args)

-- | What a program writes on a handle, read as it comes, up to the text
-- given, or all of it when it ends first: a prompt ends with no new line
shownUpTo :: Text -> IO.Handle -> IO BS.ByteString
shownUpTo prompt output = go BS.empty
  where
    go seen
      | prompt `shownIn` seen = return seen
      | otherwise = do
          more <- try (BS.hGetSome output 4096) :: IO (Either IOException BS.ByteString)
          case more of
            Right bytes | not (BS.null bytes) -> go (seen <> bytes)
            _ -> return seen

-- | Whether a text is among the bytes a program wrote
shownIn :: Text -> BS.ByteString -> Bool
shownIn text seen = encodeUtf8 text `BS.isInfixOf` seen

-- | The arguments the completion script of bash passes hw when Tab is
-- pressed after the words typed after hw. They are the index of the last
-- word, the one to complete, then every word, hw first.
tabAfter :: [String] -> [String]
tabAfter typed = ["--bash-completion-index", show (length typed)] <> concatMap (\w -> ["--bash-completion-word", w]) ("hw" : typed)

-- | What the completion script of bash offers for the words typed after
-- hw, with the cursor at the end of the last one: bash sources the script
-- from the hw binary of this build, in the home, and lists what the
-- script put in COMPREPLY, one a line
bashCompletion :: FilePath -> [String] -> IO [Text]
bashCompletion home = bashCompletionIn home home

-- | What the completion script of bash offers, as 'bashCompletion' has
-- it, with bash in the working directory given rather than in the home.
-- A path from the home, such as ~/docs, tells the two apart.
bashCompletionIn :: FilePath -> FilePath -> [String] -> IO [Text]
bashCompletionIn home workingDir typed = do
  binary <- hwBinary
  bashCompletionBy binary home workingDir typed

-- | What the completion script of bash offers, as 'bashCompletionIn' has
-- it, with the script made by the hw at the path given, and run by that
-- path at each Tab. It tells how the script keeps a name that holds
-- spaces or a command, as a link to the binary has.
bashCompletionBy :: FilePath -> FilePath -> FilePath -> [String] -> IO [Text]
bashCompletionBy hwPath home workingDir typed = do
  let script =
        unlines
          [ "source <(\"$1\" --bash-completion-script \"$1\")",
            "shift",
            "COMP_WORDS=(hw \"$@\")",
            "COMP_CWORD=$#",
            "_hw",
            "printf '%s\\n' \"${COMPREPLY[@]}\""
          ]
  bash <- maybe (fail "There is no bash on the PATH") return =<< findExecutable "bash"
  ended <- runAlone "" [("HOME", home)] workingDir ([bash, "-c", script, "bash", hwPath] <> typed) ""
  case runExit ended of
    ExitSuccess -> return $ filter (not . Text.null) $ Text.lines (runOut ended)
    _ -> fail $ "The completion script of bash failed: " <> Text.unpack (runErr ended)

-- | The time zone of Central Europe, for TZ, written as POSIX rules that
-- need no zone files: CET, an hour ahead of UTC, and CEST, two hours
-- ahead, from the last Sunday of March to the last Sunday of October
centralEurope :: String
centralEurope = "CET-1CEST,M3.5.0,M10.5.0/3"

-- | Run hw with --json, and its answer, which must read as one
hwJson :: FilePath -> [String] -> [Text] -> IO Response
hwJson = hwJsonAs

-- | Run hw with --json, and its answer as the JSON hw wrote, for the keys
-- that a 'Response' does not keep, such as the descriptor of an account
hwJsonValue :: FilePath -> [String] -> [Text] -> IO Json.Value
hwJsonValue = hwJsonAs

-- | Run hw with --json, and its answer, which must read as the type asked
hwJsonAs :: (Json.FromJSON a) => FilePath -> [String] -> [Text] -> IO a
hwJsonAs home args typed = jsonOfRun args =<< hw home (args <> ["--json"]) typed

-- | The answer that a run of hw with --json wrote, for a test that holds
-- the run, as one that waited for hw: it must read as the type asked.
-- The words typed after hw name the run in the failure.
jsonOfRun :: (Json.FromJSON a) => [String] -> Run -> IO a
jsonOfRun args run =
  either (\e -> fail $ "hw " <> unwords args <> " did not answer in JSON (" <> e <> "): " <> show run) return $
    Json.eitherDecodeStrict (encodeUtf8 run.runOut)

{- The chain of the fake store -}

-- | The chain the fake store serves: the height of its best block, and its
-- transactions in the order they came, each with the height of its block,
-- or none while in the mempool. The fake store serves the one chain on every
-- network, so the type of its transactions says nothing of the network a
-- test works on: 'retypedTx' takes one of another network in.
data Chain = Chain
  { chainHeight :: BlockHeight,
    chainTxs :: [(Tx 'Btc, Maybe BlockHeight)]
  }

-- | The chain with a new block, which holds the transactions of its mempool
mine :: Chain -> Chain
mine (Chain height txs) = Chain (height + 1) [(tx, Just (fromMaybe (height + 1) block)) | (tx, block) <- txs]

-- | The chain without the transactions of the mempool that spend a coin the
-- transaction spends, and those that spend theirs: a node of Bitcoin Core
-- takes a replacement in their place, as long as it pays more
withoutConflicts :: Tx 'Btc -> Chain -> Chain
withoutConflicts tx chain = chain {chainTxs = [entry | entry@(t, _) <- chain.chainTxs, txHash t `notElem` evicted]}
  where
    mempool = [t | (t, Nothing) <- chain.chainTxs]
    spends :: [OutPoint] -> Tx 'Btc -> Bool
    spends spent t = any ((`elem` spent) . (.outpoint)) t.inputs
    direct = [txHash t | t <- mempool, spends ((.outpoint) <$> tx.inputs) t]
    evicted = grow direct
    grow :: [TxHash] -> [TxHash]
    grow ids =
      let more = [txHash t | t <- mempool, txHash t `notElem` ids, any ((`elem` ids) . (.outpoint.hash)) t.inputs]
       in if null more then ids else grow (ids <> more)

-- | The chain once the network took the transaction: it joins the
-- mempool, in the place of the transactions it conflicts with
-- ('withoutConflicts'). A transaction the chain has already changes nothing.
takingTx :: Tx 'Btc -> Chain -> Chain
takingTx tx chain
  | any ((== txHash tx) . txHash . fst) chain.chainTxs = chain
  | otherwise = kept {chainTxs = kept.chainTxs <> [(tx, Nothing)]}
  where
    kept = withoutConflicts tx chain

-- | The chain once its node forgot its mempool: the transactions that no
-- block holds are gone, as when the node stopped without saving them. The
-- store stops listing them. It takes each of them back when it is handed
-- it again.
withoutMempool :: Chain -> Chain
withoutMempool chain = chain {chainTxs = [entry | entry@(_, Just _) <- chain.chainTxs]}

-- | The transactions of the mempool: what hw sent to the network, until the
-- chain is mined
inMempool :: Chain -> [Tx 'Btc]
inMempool chain = [tx | (tx, Nothing) <- chain.chainTxs]

-- | The transactions with their places: a block and a position in it, or
-- the mempool
placed :: Chain -> [(Tx 'Btc, Store.BlockRef)]
placed chain = [(tx, place i block) | (i, (tx, block)) <- zip [0 :: Int ..] chain.chainTxs]
  where
    place _ Nothing = Store.MemRef 1700000000
    place i (Just height) = Store.BlockRef height (fromIntegral (length [() | (_, b) <- take i chain.chainTxs, b == Just height]))

-- | The outputs of the chain, by outpoint, with their places
outputsOf :: Chain -> [(OutPoint, TxOut, Store.BlockRef)]
outputsOf chain = [(OutPoint (txHash tx) i, out, ref) | (tx, ref) <- placed chain, (i, out) <- zip [0 ..] tx.outputs]

-- | The input of the chain that spends each outpoint it spends
spenders :: Chain -> Map.Map OutPoint Store.Spender
spenders chain = Map.fromList [(input.outpoint, Store.Spender (txHash tx) i) | (tx, _) <- chain.chainTxs, (i, input) <- zip [0 ..] tx.inputs]

-- | The address an output pays, if a standard one of the network that the
-- store is asked about. An output that holds tokens of
-- Bitcoin Cash pays the address of its locking script, the script after
-- the token prefix: haskoin-store 2.0.0 lists such an output at that
-- address, with the prefix still in its script field.
addressOf :: (HwNetwork n) => TxOut -> Maybe (Address n)
addressOf out = either (const Nothing) Just (scriptToAddressBS . snd =<< splitTokenData out.script)

-- | The outputs of the chain that no transaction of it spends
unspentsOf :: (HwNetwork n) => Chain -> [Store.Unspent n]
unspentsOf chain =
  [Store.Unspent ref outpoint out.value out.script (addressOf out) | (outpoint, out, ref) <- outputsOf chain, outpoint `Map.notMember` spenders chain]

-- | The transactions of an address, newest first: those paying it, and
-- those spending its outputs
refsOf :: (HwNetwork n) => Chain -> Address n -> [Store.TxRef]
refsOf chain addr = reverse [Store.TxRef ref (txHash tx) | (tx, ref) <- placed chain, touches tx]
  where
    paid = Map.fromList [(outpoint, addressOf out) | (outpoint, out, _) <- outputsOf chain]
    touches :: Tx 'Btc -> Bool
    touches tx =
      any ((== Just addr) . addressOf) tx.outputs
        || any (\input -> Map.lookup input.outpoint paid == Just (Just addr)) tx.inputs

-- | The balance of an address, from its coins and its transactions
balanceOf :: (HwNetwork n) => Chain -> Address n -> Store.Balance n
balanceOf chain addr =
  Store.Balance
    addr
    (mconcat [coin.value | coin <- coins, Store.confirmed coin.block])
    (mconcat [coin.value | coin <- coins, not (Store.confirmed coin.block)])
    (fromIntegral (length coins))
    (fromIntegral (length (refsOf chain addr)))
    (mconcat [out.value | (_, out, _) <- outputsOf chain, addressOf out == Just addr])
  where
    coins = [coin | coin <- unspentsOf chain, coin.address == Just addr]

-- | A transaction of the chain as the store describes it. Its inputs from
-- outside the chain come from another wallet, worth what makes its fee
-- 1000 satoshis, as the funding transactions of the tests are.
storeTxOf :: forall n. (HwNetwork n) => Chain -> (Tx 'Btc, Store.BlockRef) -> Store.Transaction n
storeTxOf chain (tx, ref) =
  Store.Transaction
    { Store.block = ref,
      Store.version = tx.version,
      Store.locktime = tx.locktime,
      Store.inputs = inputs,
      Store.outputs = [Store.StoreOutput out.value out.script (Map.lookup (OutPoint (txHash tx) i) (spenders chain)) (addressOf out) | (i, out) <- zip [0 ..] tx.outputs],
      Store.deleted = False,
      Store.rbf = False,
      Store.timestamp = 1700000000,
      Store.txid = txHash tx,
      Store.size = size,
      Store.weight = 4 * size,
      Store.fee = Satoshi (fromChain + outside - paid)
    }
  where
    known = Map.fromList [(outpoint, out) | (outpoint, out, _) <- outputsOf chain]
    paid = sum ((.value.get) <$> tx.outputs)
    fromChain = sum [out.value.get | i <- tx.inputs, Just out <- [Map.lookup i.outpoint known]]
    outside = if fromChain >= paid + 1000 then 0 else paid + 1000 - fromChain
    firstOutside = length (takeWhile (\i -> i.outpoint `Map.member` known) tx.inputs)
    witnessOf :: Int -> WitnessStack
    witnessOf n = if n < length tx.witness then tx.witness !! n else []
    inputs = zipWith input [0 ..] tx.inputs
    input :: Int -> TxIn -> Store.StoreInput n
    input n i = case Map.lookup i.outpoint known of
      Just out -> Store.StoreInput i.outpoint i.sequence i.script out.script out.value (witnessOf n) (addressOf out)
      Nothing ->
        Store.StoreInput i.outpoint i.sequence i.script (addressScript (otherAddr 0)) (if n == firstOutside then Satoshi outside else Satoshi 0) (witnessOf n) (Just (keyHashOn (otherAddr 0)))
    size = fromIntegral (BS.length (encodeSerial tx))

-- | The store of a chain held in a reference: each answer reads the chain
-- as it is then, and a transaction handed to the network joins its mempool.
-- The latest blocks it lists are timed from the given Unix time of its
-- best block, ten minutes apart, and hold the fees of their transactions:
-- what the fee rates are read from. The other block questions answer with
-- untimed blocks, whose hashes the sync keeps, so that time does not move
-- the chain under it.
chainStore :: forall n. (HwNetwork n) => IORef Chain -> Word32 -> Store n
chainStore ref bestTime =
  Store
    { storeHealth = return (),
      storeHealthAgain = return (MempoolGeneration []),
      storeNewsPause = 0,
      storeBestBlock = (\chain -> blockOf chain.chainHeight) <$> now,
      storeBlocksAtHeights = \heights -> (\chain -> [blockOf height | height <- heights, height <= chain.chainHeight]) <$> now,
      storeLatestBlocks = (\chain -> timedBlock chain <$> latestHeights chain) <$> now,
      storeBlockTransactions = \hash ->
        (\chain -> [storeTxOf chain p | height <- latestHeights chain, headerHash (timedBlock chain height).header == hash, p@(_, Store.BlockRef h _) <- placed chain, h == height]) <$> now,
      storeBalances = \addrs -> (\chain -> balanceOf chain <$> addrs) <$> now,
      storeAddressTxs = \addr count -> (\chain -> (if count == 0 then id else take (fromIntegral count)) (refsOf chain addr)) <$> now,
      storeTransactions = \tids -> (\chain -> [storeTxOf chain p | tid <- tids, p@(tx, _) <- placed chain, txHash tx == tid]) <$> now,
      storeUnspents = \addrs -> (\chain -> [coin | coin <- unspentsOf chain, maybe False (`elem` addrs) coin.address]) <$> now,
      storeRawTransactions = \tids -> (\chain -> [retypedTx tx | tid <- tids, (tx, _) <- chain.chainTxs, txHash tx == tid]) <$> now,
      storePublish = liftIO . modifyIORef ref . takingTx . retypedTx,
      storeListingPause = 0,
      storeFailed = \_ -> return ()
    }
  where
    now :: (MonadIO m) => m Chain
    now = liftIO (readIORef ref)
    -- A block of the main chain, its hash its own at each height. Every
    -- block has the time of the best one, which does not move with the
    -- chain: the sync keeps the hash of the best block, and a time of its
    -- own at each height would change it as the chain grows.
    blockOf height = blockMinedAt height (fromIntegral height) bestTime 0
    -- The hundred latest heights, newest first, as the store lists them
    latestHeights :: Chain -> [BlockHeight]
    latestHeights chain = [chain.chainHeight, chain.chainHeight - 1 .. max 1 (chain.chainHeight - 99)]
    timedBlock :: Chain -> BlockHeight -> Store.BlockData n
    timedBlock chain height =
      let fees = sum [(storeTxOf @n chain p).fee.get | p@(_, Store.BlockRef h _) <- placed chain, h == height]
       in blockMinedAt height (fromIntegral height) (bestTime - 600 * fromIntegral (chain.chainHeight - height)) fees

{- The fake store -}

-- | Run a test with a home whose hw talks to a fake store, which serves the
-- chain held in the reference it gives the test, on every network
withChain :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChain = withChainDownOn []

-- | 'withChain', with the store down on the given networks. The best block
-- was mined three minutes before the test.
withChainDownOn :: [AnyNetwork] -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainDownOn downs = withChainMinedAgo downs 180

-- | 'withChainDownOn', with the best block of the chain mined the given
-- number of seconds before the test: more than eight hours, and a wallet
-- synced with it is behind the chain
withChainMinedAgo :: [AnyNetwork] -> Word32 -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainMinedAgo = withChainStore id

-- | 'withChain', with a server for the given networks only, which is
-- down on those of the second list: every other network has no server
-- in the configuration, as every network of a portfolio has none until
-- the user gives it one.
withChainServing :: [AnyNetwork] -> [AnyNetwork] -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainServing served downs chain test = do
  ref <- newIORef chain
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  testWithApplication (return (servingOnly (served <> downs) (downOn downs (storeApp (chainStore ref bestTime))))) $ \port ->
    withHome $ \home -> do
      useStoreOf [Text.pack net.name | net <- served <> downs] home ("http://127.0.0.1:" <> show port <> "/")
      test home ref

-- | 'withChain', with a server that has no store for the given networks,
-- while the configuration names it for every network: a question about
-- one of them gets a 404, as the public server answers for a network it
-- has dropped, and as an address with a wrong path answers
withChainMissing :: [AnyNetwork] -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainMissing missing chain test = do
  ref <- newIORef chain
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  let served = [net | net <- portfolioNetworks, net `notElem` missing]
  testWithApplication (return (servingOnly served (storeApp (chainStore ref bestTime)))) $ \port ->
    withHome $ \home -> do
      useStore home ("http://127.0.0.1:" <> show port <> "/")
      test home ref

-- | 'withChain', with btc at one server and bch at another, as for a user
-- who runs a store of Bitcoin and takes the server of someone else for
-- Bitcoin Cash. The other networks have no server. The function alters
-- the server of bch, as 'downOn' does. The test gets the addresses the
-- server of bch was asked about so far, in the order asked: a key hash
-- is one address on both chains, so a Bitcoin address of the seed is
-- among them when that server learned it.
withChainOnTwoServers :: (Application -> Application) -> Chain -> (FilePath -> IO [Address 'Bch] -> IO a) -> IO a
withChainOnTwoServers alterBch chain test = do
  ref <- newIORef chain
  asked <- newIORef []
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  let -- A P2PKH address alone: the tests ask about no other kind
      noting :: (MonadIO m) => [Address n] -> m ()
      noting addrs = liftIO (modifyIORef asked (<> map keyHashOn addrs))
      notingStore :: Store n -> Store n
      notingStore store =
        store
          { storeBalances = \addrs -> noting addrs >> storeBalances store addrs,
            storeUnspents = \addrs -> noting addrs >> storeUnspents store addrs,
            storeAddressTxs = \addr count -> noting [addr] >> storeAddressTxs store addr count
          }
  testWithApplication (return (servingOnly [AnyNetwork btc] (storeApp (chainStore ref bestTime)))) $ \btcPort ->
    testWithApplication (return (alterBch (servingOnly [AnyNetwork bch] (storeApp (notingStore (chainStore ref bestTime)))))) $ \bchPort ->
      withHome $ \home -> do
        useStoreOf ["btc"] home (local btcPort)
        setConfigKey home "host-bch" (Toml.Text (storeAddress (local bchPort) "bch"))
        test home (readIORef asked)
  where
    local port = "http://127.0.0.1:" <> show port <> "/"

-- | The server, with a store for the given networks only: a question
-- about another network gets a 404
servingOnly :: [AnyNetwork] -> Application -> Application
servingOnly served app req respond
  | any (\net -> [Text.pack net.name] == take 1 (pathInfo req)) served = app req respond
  | otherwise = respond $ responseLBS status404 [] "Not found"

-- | 'withChain', with the store of the given networks failing once hw has
-- checked its health: the health check is answered as a store that is up
-- answers it, and every later question about those networks gets the
-- error page of a proxy in front of a store that stopped answering. hw
-- finds the network up when a command starts, and its store failing in
-- the middle of the work, which 'withChainDownOn' cannot show.
withChainFailingOn :: [AnyNetwork] -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainFailingOn failing chain test = do
  ref <- newIORef chain
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  testWithApplication (return (failingAfterHealth failing (storeApp (chainStore ref bestTime)))) $ \port ->
    withHome $ \home -> do
      useStore home ("http://127.0.0.1:" <> show port <> "/")
      test home ref

-- | The server, failing on the given networks after their health check:
-- any question about one of them but the health check gets the error page
-- of 'downOn'
failingAfterHealth :: [AnyNetwork] -> Application -> Application
failingAfterHealth failing app req respond
  | any (\net -> [Text.pack net.name] == take 1 (pathInfo req)) failing && drop 1 (pathInfo req) /= ["health"] =
      respond $ responseLBS status502 [] "<html><body><h1>502 Bad Gateway</h1></body></html>"
  | otherwise = app req respond

-- | 'withChain', with a store that fails in the middle of a sync once the
-- test has it do so. The store answers every question at first, so that a
-- test sets up its home. The test gets the action that turns the failure
-- on: from then on, each question that names the address given gets the
-- error page of 'downOn'. A sync asks for the balances of the addresses of
-- a portfolio as it starts on that portfolio. So hw finds the network up,
-- syncs the portfolios before the one that holds the address, and finds
-- the store failing at that one, which 'withChainFailingOn' cannot show:
-- its store fails at the first portfolio.
withChainFailingAt :: Text -> Chain -> (FilePath -> IORef Chain -> IO () -> IO a) -> IO a
withChainFailingAt address chain test =
  withChainFlagged (failingWhenNamed address) chain $ \home ref failing -> test home ref (writeIORef failing True)

-- | The server, failing on each question that names the address while the
-- flag is up: such a question gets the error page of 'downOn'
failingWhenNamed :: Text -> IORef Bool -> Application -> Application
failingWhenNamed address failing app req respond = do
  failingNow <- readIORef failing
  if failingNow && address `Text.isInfixOf` decodeUtf8 (rawQueryString req)
    then respond $ responseLBS status502 [] "<html><body><h1>502 Bad Gateway</h1></body></html>"
    else app req respond

-- | The health checks of the store of 'withChainSaying', which a test
-- scripts and reads, with the times of its other answers
data HealthChecks = HealthChecks
  { -- | Give the reports that the store answers its next health checks
    -- with, one for each check in turn, each made for the network that is
    -- asked about: a report of 'Haskoin.Wallet.TestUtils.storeReport',
    -- without its network. The checks after them get the report of a
    -- store that is well. The checks and the answers that came before
    -- are forgotten.
    reportNext :: [Text -> Store.Health] -> IO (),
    -- | When each health check came since the reports were last given,
    -- the first one first, in nanoseconds on the clock that never goes
    -- back ('getMonotonicTimeNSec'), which is the clock of hw too: how
    -- many times a command asked, and how long it waited between two
    checksAt :: IO [Word64],
    -- | When the store answered each question that is no health check
    -- since the reports were last given, on the same clock. Each time is
    -- noted before the answer is sent, so hw has the answer later than
    -- that: an hw that waits for some time after an answer asks its next
    -- question that much after the time noted, or later.
    answersAt :: IO [Word64]
  }

-- | What an hw leaves on each side of each reading between two health
-- checks, the check of every command left out, in nanoseconds: from the
-- check before to the first answer after it, and from the last answer to
-- the check after. Two checks with no answer between them give nothing.
aroundReadings :: HealthChecks -> IO [(Word64, Word64)]
aroundReadings checks = do
  checked <- drop 1 <$> checksAt checks
  answered <- answersAt checks
  return
    [ (minimum between - before, after - maximum between)
    | (before, after) <- zip checked (drop 1 checked),
      let between = filter (\at -> at > before && at < after) answered,
      not (null between)
    ]

-- | 'withChain', with a store whose health reports the test gives, and
-- whose health checks it reads (the type t'HealthChecks'). A store may say
-- that its mempool lacks nothing at the first check of a command, and
-- that it lacks transactions at a later one: a sync that is about to mark
-- a transaction dead asks twice more. Until the test gives a report,
-- the store answers as a store that is well.
withChainSaying :: Chain -> (FilePath -> IORef Chain -> HealthChecks -> IO a) -> IO a
withChainSaying chain test = do
  ref <- newIORef chain
  script <- newIORef ([], [])
  answered <- newIORef []
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  testWithApplication (return (notingAnswers answered (sayingHealth script (storeApp (chainStore ref bestTime))))) $ \port ->
    withHome $ \home -> do
      useStore home ("http://127.0.0.1:" <> show port <> "/")
      test home ref $
        HealthChecks
          { reportNext = \reports -> writeIORef script (reports, []) >> writeIORef answered [],
            checksAt = snd <$> readIORef script,
            answersAt = readIORef answered
          }

-- | The server, noting when it answers each question that is no health
-- check, just before it sends the answer
notingAnswers :: IORef [Word64] -> Application -> Application
notingAnswers answered app req respond
  | drop 1 (pathInfo req) == ["health"] = app req respond
  | otherwise = app req $ \response -> do
      now <- getMonotonicTimeNSec
      atomicModifyIORef' answered $ \times -> (times <> [now], ())
      respond response

-- | The server, answering each health check with the next report of the
-- list, and as it does without one once the list is used up, and noting
-- when each check came, after those noted
sayingHealth :: IORef ([Text -> Store.Health], [Word64]) -> Application -> Application
sayingHealth script app req respond
  | drop 1 (pathInfo req) == ["health"] = do
      now <- getMonotonicTimeNSec
      said <- atomicModifyIORef' script $ \(reports, times) -> ((drop 1 reports, times <> [now]), listToMaybe reports)
      case said of
        Just report -> respond $ responseLBS status200 [(hContentType, "application/json")] (Json.encode (report (fromMaybe "" (listToMaybe (pathInfo req)))))
        Nothing -> app req respond
  | otherwise = app req respond

-- | 'withChain', with a store that is away for a moment each time it
-- took a transaction: it publishes the transaction and lists it, then
-- answers the next question about its best block with the error page of
-- 'downOn', and the ones after as a store that is up. hw sends a
-- transaction, finds the store down for the sync that follows the
-- sending, and up again for the next command. The store of the tests of a payment that is sent and
-- that no sync has seen.
withChainAwayAfterSending :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainAwayAfterSending = withStoreAwayAfterSending id

-- | 'withChainAwayAfterSending', with the store altered by the function.
-- A transaction the altered store does not publish does not send it
-- away.
withStoreAwayAfterSending :: (forall n. (HwNetwork n) => Store n -> Store n) -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withStoreAwayAfterSending alter chain test = do
  ref <- newIORef chain
  away <- newIORef False
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  let noting :: Store n -> Store n
      noting store = store {storePublish = \tx -> storePublish store tx <* liftIO (writeIORef away True)}
  testWithApplication (return (awayOnce away (storeApp (noting (alter (chainStore ref bestTime)))))) $ \port ->
    withHome $ \home -> do
      useStore home ("http://127.0.0.1:" <> show port <> "/")
      test home ref

-- | The server, away for one question about its best block each time the
-- flag is set: that question gets the error page of 'downOn', and takes
-- the flag down. The best block is the first thing a sync asks a store
-- about. A sending asks nothing about it, and hw checks the health of a
-- store once in a run, before the sending: so the sync that follows a
-- sending fails there, and nothing before it.
awayOnce :: IORef Bool -> Application -> Application
awayOnce away app req respond = do
  failing <- if drop 1 (pathInfo req) == ["block", "best"] then atomicModifyIORef' away (\wasAway -> (False, wasAway)) else return False
  if failing
    then respond $ responseLBS status502 [] "<html><body><h1>502 Bad Gateway</h1></body></html>"
    else app req respond

-- | 'withChain', with a store that reports every address used, as a store
-- that lies does
withLyingChain :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withLyingChain = withChainStore everyAddressUsed [] 180

-- | 'withChain', with a store that reports every address used on the
-- networks given while the test has it lie. The store tells the truth
-- at first, so that a test sets up its home, and the test gets the
-- action that turns the lie on, or off again: a sync against a store
-- that lies for good asks its question without end, and never completes.
withChainLyingOn :: [String] -> Chain -> (FilePath -> IORef Chain -> (Bool -> IO ()) -> IO a) -> IO a
withChainLyingOn liars chain test = do
  lying <- newIORef False
  let lyingNow :: forall n. (HwNetwork n) => Store n -> Store n
      lyingNow store =
        store
          { storeBalances = \addrs -> do
              lies <- liftIO (readIORef lying)
              storeBalances (if lies && (network @n).name `elem` liars then everyAddressUsed store else store) addrs
          }
  withChainStore lyingNow [] 180 chain $ \home ref -> test home ref (writeIORef lying)

-- | 'withChain', with a store that gets other blocks at the height given
-- and above it once the test says so, as after a reorganisation: the test
-- gets the action that replaces them. The new blocks have the heights of
-- the old ones and other hashes, and the transactions stay as they were.
withChainReplacing :: BlockHeight -> Chain -> (FilePath -> IO () -> IO a) -> IO a
withChainReplacing lowest chain test = do
  replaced <- newIORef False
  let replacing :: forall n. (HwNetwork n) => Store n -> Store n
      replacing store =
        store
          { storeBlocksAtHeights = \heights -> do
              isReplaced <- liftIO (readIORef replaced)
              blocks <- storeBlocksAtHeights store heights
              return (if isReplaced then newBlock <$> blocks else blocks)
          }
      -- The nonce makes the hash another one
      newBlock block
        | block.height >= lowest = blockMinedAt block.height (909090 + fromIntegral block.height) 1700000000 0
        | otherwise = block
  withChainStore replacing [] 180 chain $ \home _ -> test home (writeIORef replaced True)

-- | 'withChain', with a store that reports each transaction changed by
-- the function, as a store that lies does: its raw transactions stay
-- true
withChainReporting :: (forall n. Store.Transaction n -> Store.Transaction n) -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainReporting change = withChainStore (\store -> store {storeTransactions = fmap (map change) . storeTransactions store}) [] 180

-- | 'withChain', with a store that returns each raw transaction without
-- its witnesses, as a store that lies does: the id of a transaction does
-- not cover them, so each still hashes to the id asked
withChainWithoutWitnesses :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainWithoutWitnesses = withChainStore (\store -> store {storeRawTransactions = fmap (map (\tx -> tx {witness = []})) . storeRawTransactions store}) [] 180

-- | 'withChain', with a store that takes every transaction it is handed
-- and never lists it: a store whose node refused the transaction and gave
-- no reason, or held it, or one that hides it. hw cannot tell which. Each
-- sending there waits the ten seconds hw gives a store to list a
-- transaction.
withChainNotListing :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainNotListing = withChainStore (\store -> store {storePublish = \_ -> return ()}) [] 180

-- | 'withChain', for a test that ends hw while the store holds a
-- transaction it was handed, with no answer: the store neither takes it
-- nor refuses it. The test gets an action that returns once the store was
-- handed a transaction. hw then waits for the answer until the test ends
-- it ('hwInterruptedOnce').
withChainAskedToTake :: Chain -> (FilePath -> IORef Chain -> IO () -> IO a) -> IO a
withChainAskedToTake = withChainHolding $ \hold store -> store {storePublish = \_ -> liftIO hold}

-- | 'withChain', for a test that ends hw while it waits for the store to
-- list a transaction. The store takes each transaction it is handed. The
-- test gets an action that returns once the store is then asked whether
-- it lists a transaction: hw has handed the transaction over, and waits.
-- The store keeps that question without an answer, so that hw stays there
-- until the test ends it ('hwInterruptedOnce').
withChainAskedToList :: Chain -> (FilePath -> IORef Chain -> IO () -> IO a) -> IO a
withChainAskedToList chain test = do
  took <- newIORef False
  let listing :: IO () -> Store n -> Store n
      listing hold store =
        store
          { storePublish = \tx -> storePublish store tx <* liftIO (writeIORef took True),
            storeTransactions = \tids -> do
              handed <- liftIO (readIORef took)
              if handed then liftIO hold >> return [] else storeTransactions store tids
          }
  withChainHolding listing chain test

-- | 'withChain', with a store that the function alters. The function is
-- given an action that never returns: a question of the store that runs
-- it gets no answer. The test gets an action that returns once the store
-- ran it.
withChainHolding :: (forall n. (HwNetwork n) => IO () -> Store n -> Store n) -> Chain -> (FilePath -> IORef Chain -> IO () -> IO a) -> IO a
withChainHolding alter chain test = do
  asked <- newEmptyMVar
  let hold = tryPutMVar asked () >> forever (threadDelay 1000000)
  withChainStore (alter hold) [] 180 chain $ \home ref -> test home ref (takeMVar asked)

-- | 'withChain', for a test whose chain changes between two answers of the
-- store to one sync. The test gets a function that takes an action, such
-- as a change of the chain: the store runs it once, just before it next
-- answers a question about transactions, which a sync asks after the
-- listings of the addresses and before the coins.
withChainActingAtTransactions :: Chain -> (FilePath -> IORef Chain -> (IO () -> IO ()) -> IO a) -> IO a
withChainActingAtTransactions chain test = do
  next <- newIORef (return ())
  let act = join (atomicModifyIORef' next (\action -> (return (), action)))
  withChainStore (whenAskedForTransactions act) [] 180 chain $ \home ref -> test home ref (writeIORef next)

-- | 'withChain', for a test that looks at the wallet while a sync waits
-- for the store, and again once the sync is done. The store keeps every
-- question about the balances of addresses, which a sync asks as it
-- starts on a pool, until the test lets it answer. The test gets an
-- action that returns once the store was asked, and the action that lets
-- the store answer, from then on.
withChainAskedForBalances :: Chain -> (FilePath -> IORef Chain -> IO () -> IO () -> IO a) -> IO a
withChainAskedForBalances chain test =
  withChainAskedForBalancesLater chain $ \home ref keepNow asked answerNow -> keepNow >> test home ref asked answerNow

-- | 'withChainAskedForBalances', for a test whose home syncs before the
-- command that must wait: a payment, which needs the coins of a sync,
-- and waits at the sync that follows its sending. The store answers
-- every question at first. It keeps the questions about balances once
-- the test ran the first action it gets. The other two actions are those
-- of 'withChainAskedForBalances'.
withChainAskedForBalancesLater :: Chain -> (FilePath -> IORef Chain -> IO () -> IO () -> IO () -> IO a) -> IO a
withChainAskedForBalancesLater chain test = do
  keeping <- newIORef False
  asked <- newEmptyMVar
  answering <- newEmptyMVar
  let answerNow = void (tryPutMVar answering ())
      waiting :: Store n -> Store n
      waiting store =
        store
          { storeBalances = \addrs -> do
              kept <- liftIO (readIORef keeping)
              when kept $ liftIO (tryPutMVar asked () >> readMVar answering)
              storeBalances store addrs
          }
  -- The store answers at the end whatever the test did, so that no
  -- question keeps the server from closing
  withChainStore waiting [] 180 chain $ \home ref -> test home ref (writeIORef keeping True) (readMVar asked) answerNow `finally` answerNow

-- | Run a test while hw sync runs in a home and waits for its store:
-- the test starts once the moment given has come, as when the store was
-- asked a question that it keeps ('withChainAskedForBalances'). The
-- sync holds the database meanwhile. The test gets the action that
-- waits for the sync to end, with what it wrote on its output: it must
-- first let the store answer. A sync that ends before the moment fails
-- the test.
whileSyncWaits :: FilePath -> IO () -> (IO Run -> IO a) -> IO a
whileSyncWaits home = whileHwWaits home ["sync"] []

-- | 'whileSyncWaits', for any command of hw that waits for its store,
-- with the lines typed as the answers to its questions: a payment waits
-- at the sync that follows its sending
whileHwWaits :: FilePath -> [String] -> [Text] -> IO () -> (IO Run -> IO a) -> IO a
whileHwWaits home args typed moment test =
  withAsync (hw home args typed) $ \running -> do
    started <- race (wait running) moment
    case started of
      Left ended -> fail ("hw " <> unwords args <> " ended before it waited for the store: " <> show ended)
      Right () -> test (wait running)

-- | 'withChain', with a store whose answer to a transaction is lost: the
-- store takes each transaction it is handed, which joins its mempool, and
-- hw gets the error page of a proxy in the place of the answer
-- ('answerLost'). The store answers every other question, so it lists
-- the transaction when hw asks next.
withChainLosingAnswer :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainLosingAnswer = withChainThrough (answerLost False)

-- | 'withChainLosingAnswer', with a store that is away from then on, for
-- the rest of the command: it took the transaction, and every question
-- after that gets the same error page, so hw cannot learn whether the
-- store lists the transaction, and does not wait ten seconds for it. The
-- store is back for the next command.
withChainAwayOnceItTook :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainAwayOnceItTook = withChainThrough (answerLost True)

-- | 'withChain', with the server altered by the function, which is given
-- a flag of its own, down at first
withChainThrough :: (IORef Bool -> Application -> Application) -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainThrough alter chain test = withChainFlagged alter chain $ \home ref _ -> test home ref

-- | 'withChainThrough', for a test that moves the flag itself: it gets the
-- flag after the chain
withChainFlagged :: (IORef Bool -> Application -> Application) -> Chain -> (FilePath -> IORef Chain -> IORef Bool -> IO a) -> IO a
withChainFlagged alter chain test = do
  ref <- newIORef chain
  flag <- newIORef False
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  testWithApplication (return (alter flag (storeApp (chainStore ref bestTime)))) $ \port ->
    withHome $ \home -> do
      useStore home ("http://127.0.0.1:" <> show port <> "/")
      test home ref flag

-- | The server, with the answer to each transaction it is handed lost on
-- its way: the store behind it takes the transaction, and the request
-- gets the error page of 'downOn'. When the server then goes away, it
-- sets the flag, and every question gets that page while the flag is up.
-- The health check takes the flag down: hw checks the health of a store
-- once in a run, first, so the server is away for the rest of the command
-- that sent the transaction, and back for the next one.
answerLost :: Bool -> IORef Bool -> Application -> Application
answerLost thenAway away app req respond
  | (requestMethod req, drop 1 (pathInfo req)) == ("POST", ["transactions"]) =
      app req $ \_ -> writeIORef away thenAway >> respond badGateway
  | drop 1 (pathInfo req) == ["health"] = writeIORef away False >> app req respond
  | otherwise = do
      isAway <- readIORef away
      if isAway then respond badGateway else app req respond
  where
    badGateway = responseLBS status502 [] "<html><body><h1>502 Bad Gateway</h1></body></html>"

-- | 'withChain', with a store that publishes no transaction it is handed,
-- and fails the way given ('storeApp'). One that says why
-- ('NotPublished') answers 400 with the reason, as haskoin-store does for
-- a transaction it can tell no node will take. One that did not take the
-- request ('PublishFailed') answers the 429 of a store that is too busy.
-- One that may have taken the transaction ('MaybePublished') answers the
-- 500 of a store whose node gave no answer.
withChainNotPublishing :: PublishFailure -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainNotPublishing failure = withChainStore (\store -> store {storePublish = \_ -> throwError failure}) [] 180

-- | 'withChain', with a store that publishes each transaction the first
-- time it is handed it, and not after that: it then fails the way given,
-- as 'withChainNotPublishing' does. The store is away for the sync that
-- follows the sending ('withChainAwayAfterSending'), so the payment
-- stays pending in the wallet. That is the store of a payment the
-- network took, then forgot, and takes no more: a test sends the payment,
-- takes it out of the chain, and syncs.
withChainNotPublishingAgain :: PublishFailure -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainNotPublishingAgain failure chain test = do
  handed <- newIORef []
  let once :: Store n -> Store n
      once store =
        store
          { storePublish = \tx -> do
              before <- liftIO $ atomicModifyIORef' handed (\seen -> (txHash tx : seen, txHash tx `elem` seen))
              if before then throwError failure else storePublish store tx
          }
  withStoreAwayAfterSending once chain test

-- | 'withChain', with a store that does not publish a transaction the
-- first time it is handed it, and publishes it after that: the first time
-- it fails the way given, as 'withChainNotPublishing' does. That is the
-- store of a payment the network did not take at first, and takes when it
-- is sent again: its node was away for a moment.
withChainNotPublishingAtFirst :: PublishFailure -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainNotPublishingAtFirst failure chain test = do
  handed <- newIORef []
  let later :: Store n -> Store n
      later store =
        store
          { storePublish = \tx -> do
              before <- liftIO $ atomicModifyIORef' handed (\seen -> (txHash tx : seen, txHash tx `elem` seen))
              if before then storePublish store tx else throwError failure
          }
  withChainStore later [] 180 chain test

-- | The store, reporting every address used: one transaction, and 1000
-- satoshis received and held
everyAddressUsed :: Store n -> Store n
everyAddressUsed store = store {storeBalances = \addrs -> return [Store.Balance addr (Satoshi 1000) (Satoshi 0) 1 1 (Satoshi 1000) | addr <- addrs]}

-- | Run a test with a home whose hw talks to a fake store serving the
-- chain, altered by the function, down on the given networks, with the
-- best block mined the given number of seconds before the test
withChainStore :: (forall n. (HwNetwork n) => Store n -> Store n) -> [AnyNetwork] -> Word32 -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainStore alter downs ago chain test = do
  ref <- newIORef chain
  bestTime <- subtract ago . floor <$> getPOSIXTime
  testWithApplication (return (downOn downs (storeApp (alter (chainStore ref bestTime))))) $ \port ->
    withHome $ \home -> do
      useStore home ("http://127.0.0.1:" <> show port <> "/")
      test home ref

-- | The server, down on the given networks: every question about one of
-- them gets the error page of a proxy in front of a store that does not
-- answer
downOn :: [AnyNetwork] -> Application -> Application
downOn downs app req respond
  | any (\net -> [Text.pack net.name] == take 1 (pathInfo req)) downs =
      respond $ responseLBS status502 [] "<html><body><h1>502 Bad Gateway</h1></body></html>"
  | otherwise = app req respond

-- | Run a test with a home whose hw talks to a server that answers every
-- question with the same text, as a server that is not a haskoin-store
-- would. The test gets the address of the server. config.toml has the
-- store of each network below it, under the name of the network
-- ('useStore').
withServerAnswering :: Text -> (FilePath -> String -> IO a) -> IO a
withServerAnswering text = withServerSending (BL.fromStrict (encodeUtf8 text))

-- | 'withServerAnswering' with the bytes of the answer, which the server
-- sends as it makes them: a long answer is never whole in memory
withServerSending :: BL.ByteString -> (FilePath -> String -> IO a) -> IO a
withServerSending body test =
  testWithApplication (return answering) $ \port ->
    withHome $ \home -> do
      let url = "http://127.0.0.1:" <> show port <> "/"
      useStore home url
      test home url
  where
    answering _ respond = respond $ responseLBS status200 [] body

-- | Run a test with a home whose hw talks to a server that takes every
-- question and answers none while the test runs, as a store that hangs:
-- hw waits 30 seconds for it (@answerWait@ of the store). The test
-- gets the home, and an action that waits for the first question.
withServerHolding :: (FilePath -> IO () -> IO a) -> IO a
withServerHolding test = do
  asked <- newEmptyMVar
  ended <- newEmptyMVar
  testWithApplication (return (holding asked ended)) $ \port ->
    withHome $ \home -> do
      useStore home ("http://127.0.0.1:" <> show port <> "/")
      test home (readMVar asked) `finally` putMVar ended ()
  where
    holding asked ended _ respond = do
      void (tryPutMVar asked ())
      void (readMVar ended)
      respond $ responseLBS status200 [] ""

-- | Run a test against a server that answers every question with the
-- HTTP status and the text given, as a haskoin-store answers a question it
-- refuses, or a proxy one it cannot pass on. The test gets the address of
-- the server, as config.toml has it.
withServerRefusing :: Int -> Text -> (String -> IO a) -> IO a
withServerRefusing status text test =
  testWithApplication (return refusing) $ \port -> test ("http://127.0.0.1:" <> show port <> "/")
  where
    refusing _ respond = respond $ responseLBS (toEnum status) [] (BL.fromStrict (encodeUtf8 text))

-- | Run a test against a server that answers every question with a
-- redirect of the HTTP status given to the address given, as a store that
-- moved does, or one that sends the computer of the user elsewhere. The
-- test gets the address of the server, as config.toml has it.
withServerRedirecting :: Int -> String -> (String -> IO a) -> IO a
withServerRedirecting status location test =
  testWithApplication (return redirecting) $ \port -> test ("http://127.0.0.1:" <> show port <> "/")
  where
    redirecting _ respond = respond $ responseLBS (toEnum status) [(hLocation, encodeUtf8 (Text.pack location))] ""

-- | Run a test against a server that answers every question with the
-- same text, as 'withServerAnswering' does, and that counts the
-- connections opened to it. The test gets the address of the server, as
-- config.toml has it, and the action that reads the count so far.
withServerCountingConnections :: Text -> (String -> IO Int -> IO a) -> IO a
withServerCountingConnections text test = do
  opened <- newIORef 0
  let counting = setOnOpen (\_ -> atomicModifyIORef' opened (\count -> (count + 1, True))) defaultSettings
  testWithApplicationSettings counting (return answering) $ \port ->
    test ("http://127.0.0.1:" <> show port <> "/") (readIORef opened)
  where
    answering _ respond = respond $ responseLBS status200 [] (BL.fromStrict (encodeUtf8 text))

-- | Run a test against a server that answers every request with the same
-- text, as 'withServerAnswering' does, and that closes a connection on
-- which no request came for one to two seconds, as a haskoin-store does
-- after thirty. The test gets the address of the server, as config.toml
-- has it, and the action that reads the requests so far, the first one
-- first, each as its method and its path: @POST \/transactions@.
withServerClosingIdle :: Text -> (String -> IO [Text] -> IO a) -> IO a
withServerClosingIdle text test = do
  asked <- newIORef []
  testWithApplicationSettings (setTimeout 1 defaultSettings) (return (answering asked)) $ \port ->
    test ("http://127.0.0.1:" <> show port <> "/") (readIORef asked)
  where
    answering asked req respond = do
      atomicModifyIORef' asked (\before -> (before <> [decodeUtf8 (requestMethod req <> " " <> rawPathInfo req)], ()))
      respond $ responseLBS status200 [] (BL.fromStrict (encodeUtf8 text))

-- | Run a test against a server that answers every question with the
-- same text, as 'withServerAnswering' does, and that notes each request
-- it gets: the path and the parameters, as the web client wrote them. The
-- test gets the address of the server, as config.toml has it, and the
-- action that reads the requests so far, the first one first.
withServerNotingRequests :: Text -> (String -> IO [Text] -> IO a) -> IO a
withServerNotingRequests text = withServerNotingSending (BL.fromStrict (encodeUtf8 text))

-- | 'withServerNotingRequests' with the bytes of the answer, which the
-- server sends as it makes them, as 'withServerSending' does
withServerNotingSending :: BL.ByteString -> (String -> IO [Text] -> IO a) -> IO a
withServerNotingSending body test = do
  asked <- newIORef []
  testWithApplication (return (answering asked)) $ \port ->
    test ("http://127.0.0.1:" <> show port <> "/") (readIORef asked)
  where
    answering asked req respond = do
      atomicModifyIORef' asked (\before -> (before <> [decodeUtf8 (rawPathInfo req <> rawQueryString req)], ()))
      respond $ responseLBS status200 [] body

-- | Why the fake store answers no 200: a question it does not answer, or
-- a transaction it does not publish
data Refusal
  = Unanswered String
  | Unpublished PublishFailure

-- | The web API of haskoin-store, as its web client asks it, answering
-- from a store: the paths, the parameters and the JSON of
-- Haskoin.Store.Data of haskoin-client. A transaction is posted in hex, as the store reads
-- it. A question it does not know is a 404. The web client names the network
-- first in the path: it reads the addresses of the question, and writes those
-- of the answer. The store has one chain on every
-- network, as the coins of a key from before the fork of Bitcoin Cash are
-- on both chains.
--
-- A transaction is answered as haskoin-store answers it: 202 with its
-- id when it was published, 400 with the reason when it was refused
-- ('NotPublished'), the 429 of a store too busy to take the request when
-- nothing was handed to a node ('PublishFailed'), and the 500 of a store
-- whose node gave no answer when the node may have the transaction
-- ('MaybePublished').
storeApp :: (forall n. (HwNetwork n) => Store n) -> Application
storeApp store req = withAnyNetwork named $ \net -> storeAppOn net store req
  where
    named = fromMaybe (AnyNetwork btc) (networkNamed . Text.unpack =<< listToMaybe (pathInfo req))

-- | 'storeApp', once the request named its network
storeAppOn :: forall n. (HwNetwork n) => Network n -> Store n -> Application
storeAppOn net store req respond = do
  answer <- runExceptT route
  respond $ case answer of
    Right (status, body) -> responseLBS status [(hContentType, "application/json")] body
    Left (Unanswered err) -> responseLBS status404 [] (BL.fromStrict (encodeUtf8 (Text.pack err)))
    Left (Unpublished (NotPublished why)) -> responseLBS status400 [(hContentType, "application/json")] (Json.encode (Store.UserError why))
    Left (Unpublished (PublishFailed _)) -> responseLBS status429 [(hContentType, "application/json")] (Json.encode (Json.object ["error" Json..= ("server-busy" :: Text)]))
    Left (Unpublished (MaybePublished _)) -> responseLBS status500 [(hContentType, "application/json")] (Json.encode Store.ServerError)
  where
    route :: ExceptT Refusal IO (Status, BL.ByteString)
    route = withExceptT (Unanswered . failureText) ((,) status200 <$> answered) `orPublished` published
    -- The transaction posted, when the request posts one
    published :: Maybe (ExceptT Refusal IO (Status, BL.ByteString))
    published = case (requestMethod req, drop 1 (pathInfo req)) of
      ("POST", ["transactions"]) -> Just $ do
        tx <- withExceptT Unanswered $ postedTx . BL.toStrict =<< liftIO (strictRequestBody req)
        withExceptT Unpublished (storePublish store tx)
        return (status202, Json.encode (Json.object ["txid" Json..= txHash tx]))
      _ -> Nothing
    orPublished other = fromMaybe other
    answered :: ExceptT Failure IO BL.ByteString
    answered = case (requestMethod req, drop 1 (pathInfo req)) of
      ("GET", ["health"]) -> Json.encode healthy <$ checkHealth store
      ("GET", ["block", "best"]) -> Json.encode <$> storeBestBlock store
      ("GET", ["block", "latest"]) -> Json.encode <$> storeLatestBlocks store
      ("GET", ["transactions", "block", h]) -> do
        hash <- fromPath h
        Json.encode <$> storeBlockTransactions store hash
      ("GET", ["block", "heights"]) -> do
        HeightsParam heights <- query "heights"
        Json.encode <$> storeBlocksAtHeights store (fromIntegral <$> heights)
      ("GET", ["address", "balances"]) -> Json.encode <$> (storeBalances store =<< query "addresses")
      ("GET", ["address", a, "transactions"]) -> do
        addr <- fromPath a
        limit <- maybe 0 (\(LimitParam l) -> l) <$> optionalQuery "limit"
        Json.encode <$> storeAddressTxs store addr limit
      ("GET", ["address", "unspent"]) -> Json.encode <$> (storeUnspents store =<< query "addresses")
      ("GET", ["transactions"]) -> Json.encode <$> (transactionsOf store =<< query "txids")
      ("GET", ["transactions", "raw"]) -> Json.encode . Store.RawResultList <$> (storeRawTransactions store =<< query "txids")
      (method, path) -> failWith $ "The fake store does not answer " <> show method <> " " <> show path
    -- The transaction in the body of a request, which is its hex
    postedTx :: BS.ByteString -> ExceptT String IO (Tx n)
    postedTx body =
      maybe (throwError "The body is not a transaction in hex") return $
        eitherToMaybe . decodeSerial =<< decodeHex (decodeUtf8 body)
    fromPath :: (Param n p) => Text -> ExceptT Failure IO p
    fromPath text = maybe (failWith $ "Unreadable path: " <> show (pathInfo req)) return (parseParam net [text])
    optionalQuery :: (Param n p) => BS.ByteString -> ExceptT Failure IO (Maybe p)
    optionalQuery name = case join (lookup name (queryString req)) of
      Nothing -> return Nothing
      Just value -> maybe (failWith $ "Unreadable parameter " <> show name) (return . Just) (parseParam net (Text.splitOn "," (decodeUtf8 value)))
    query :: (Param n p) => BS.ByteString -> ExceptT Failure IO p
    query name = do
      found <- optionalQuery name
      maybe (failWith $ "Missing parameter " <> show name) return found
    -- A store that is well, as a keeper of its fleet
    healthy = wellReport (Text.pack net.name)

{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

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
    withHome,
    withHomeOnStoreOf,
    hwRunsFile,
    withNewHome,
    configOf,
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
    hwWithEnv,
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
    whileHwWaitsAt,
    hwSignalledAt,
    centralEurope,
    hwJson,
    hwJsonValue,
    tabAfter,
    bashCompletion,
    bashCompletionIn,

    -- * The chain of the fake store
    Chain (..),
    mine,
    takingTx,
    inMempool,
    withChain,
    withChainDownOn,
    withChainServing,
    withChainMissing,
    useStoreOf,
    storeAddress,
    withChainFailingOn,
    withChainMinedAgo,
    withLyingChain,
    withChainReporting,
    withChainNotListing,
    withChainNotPublishing,
    withChainNotPublishingAgain,
    withChainNotPublishingAtFirst,
    withChainAwayAfterSending,
    awayOnce,
    withServerAnswering,
    misnameStore,
    withChainStore,
    withServerSending,
    withServerCountingConnections,
    withServerNotingRequests,
    withServerRefusing,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Exception (IOException, finally, onException, try)
import Control.Monad (filterM, forM_, forever, join, unless, void, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Json
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (groupBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Serialize as S
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import qualified Data.Text.IO as Text.IO
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32)
import GHC.Conc (atomically)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Store.WebCommon (HeightsParam (..), LimitParam (..), Param (..))
import Haskoin.Wallet.Cli.Response (Response)
import Haskoin.Wallet.Keys (portfolioNetworks)
import Haskoin.Wallet.Store (PublishFailure (..), Store (..), checkHealth)
import Haskoin.Wallet.TestUtils (addressScript, blockMinedAt, otherAddr, wellReport)
import Network.HTTP.Types (Status, hContentType, status200, status202, status400, status404, status500, status502)
import Network.Wai (Application, pathInfo, queryString, rawPathInfo, rawQueryString, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (defaultSettings, setOnOpen, testWithApplication, testWithApplicationSettings)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import qualified System.IO as IO
import System.Posix.IO (closeFd, dup, fdToHandle)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Signals (Signal, sigKILL, signalProcess)
import System.Posix.Terminal (TerminalMode (EnableEcho), getTerminalAttributes, openPseudoTerminal, terminalMode)
import System.Posix.Types (Fd, ProcessID)
import qualified System.Process as Process
import System.Process.Typed (Process, ProcessConfig, byteStringInput, byteStringOutput, createPipe, getStderr, getStdout, nullStream, proc, readProcess, readProcessStderr, readProcessStdout, runProcess_, setEnv, setStderr, setStdin, setStdout, setWorkingDir, unsafeProcessHandle, useHandleClose, useHandleOpen, waitExitCode, waitExitCodeSTM, withProcessTerm, withProcessWait)
import System.Timeout (timeout)
import qualified Toml
import UnliftIO.Async (wait, withAsync)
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
withHomeOnStoreOf first test = do
  hosts <- Map.filterWithKey (\key _ -> "host-" `Text.isPrefixOf` key) <$> configKeysOf first
  when (Map.null hosts) $ fail "The configuration file of the home names no store"
  withHome $ \home -> editConfig home (Map.union hosts) >> test home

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
-- have none
useStoreOf :: [Text] -> FilePath -> String -> IO ()
useStoreOf served home url = do
  createDirectoryIfMissing True (home </> ".hw")
  writeConfigKeys home $
    Map.fromList $
      [ ("default-network", "btc"),
        ("shown-networks", Toml.List (Toml.Text <$> everyNetworkName))
      ]
        <> [("host-" <> name, Toml.Text (if name `elem` served then storeAddress url name else "none")) | name <- everyNetworkName]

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
-- their names: the others are hidden
setShownNetworks :: FilePath -> [Text] -> IO ()
setShownNetworks home names = setConfigKey home "shown-networks" (Toml.List (Toml.Text <$> names))

-- | The configuration file of a home
configOf :: FilePath -> FilePath
configOf home = home </> ".hw" </> "config.toml"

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
      -- x/hw/build/hw/hw
      candidates = [builds </> "hw" </> "hw", takeDirectory (takeDirectory builds) </> "x" </> "hw" </> "build" </> "hw" </> "hw"]
  found <- filterM doesFileExist candidates
  case found of
    binary : _ -> return binary
    [] -> fail $ "The hw binary of this build is not next to the tests: " <> show candidates

-- | The hw binary of this build ('hwBinary'), for a run in a home with
-- these arguments. A home with a file 'hwRunsFile' gets the arguments as
-- one line of it, which 'read' takes back: the regtests read it to start
-- again a chain that a run of hw may have changed
-- ('Haskoin.Wallet.RegtestUtils.startAgain').
hwRunIn :: FilePath -> [String] -> IO FilePath
hwRunIn home args = do
  let runs = home </> hwRunsFile
  noted <- doesFileExist runs
  when noted $ appendFile runs (show args <> "\n")
  hwBinary

-- | The file of a home that 'hwRunIn' writes the arguments of each run of
-- hw to, when the home has it
hwRunsFile :: FilePath
hwRunsFile = "hw-runs"

-- | Run hw in a home, with the given arguments and the given lines typed
-- on its input, which then ends. Nothing but HOME is in its environment:
-- no locale, as cron jobs and containers run it. A run longer than a
-- minute fails the test.
hw :: FilePath -> [String] -> [Text] -> IO Run
hw = hwWithEnv []

-- | Run hw as 'hw' does, with these variables added to its environment:
-- TZ, for instance, to show the times on a clock the test knows
hwWithEnv :: [(String, String)] -> FilePath -> [String] -> [Text] -> IO Run
hwWithEnv extra home args typed = do
  binary <- hwRunIn home args
  let process =
        setStdin (byteStringInput (BL.fromStrict (encodeUtf8 (Text.unlines typed))))
          . setEnv (("HOME", home) : extra)
          . setWorkingDir home
          $ proc binary args
  done <- timeout 60000000 (readProcess process)
  case done of
    Nothing -> fail $ "hw " <> unwords args <> " did not finish within a minute"
    Just (code, out, err) -> return $ Run code (decodeUtf8 (BL.toStrict out)) (decodeUtf8 (BL.toStrict err))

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
  binary <- hwRunIn home args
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
  done <- timeout 60000000 $ withAsync (shownOn screen) $ \shown -> do
    (code, out) <- readProcessStdout process
    (,,) code out <$> wait shown
  case done of
    Nothing -> fail $ "hw " <> unwords args <> " did not finish within a minute"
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
-- end, or the minute runs out.
hwAtKeyboard :: [(String, String)] -> FilePath -> [String] -> [(Text, BS.ByteString)] -> IO Run
hwAtKeyboard extra home args steps = do
  binary <- hwRunIn home args
  atKeyboard Nothing extra home binary args steps

-- | Run hw as 'hwAtKeyboard' does, on a terminal of the rows given and
-- of 80 columns: hw then knows how tall the screen is
hwAtKeyboardOfRows :: Int -> [(String, String)] -> FilePath -> [String] -> [(Text, BS.ByteString)] -> IO Run
hwAtKeyboardOfRows rows extra home args steps = do
  binary <- hwRunIn home args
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
  binary <- hwRunIn home args
  atKeyboardTyping Nothing [] home binary args steps

-- | 'hwThenShell', with a paste that comes in pieces among its steps
hwThenShellTyping :: FilePath -> [String] -> [(Text, Typed)] -> IO (Run, Text)
hwThenShellTyping home args steps = do
  binary <- hwRunIn home args
  -- bash waits half a second for a line, and writes it after the answer
  let script = "\"$0\" \"$@\"; code=$?; IFS= read -r -t 0.5 line; printf '\\n" <> marker <> "%s' \"$line\"; exit $code"
      marker = "left on the terminal: "
  run <- atKeyboardTyping Nothing [] home "bash" ("-c" : script : binary : args) steps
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
          . setEnv (("HOME", home) : ("TERM", "xterm") : extra)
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
  done <- timeout 60000000 $ withAsync typing $ \_ -> withAsync (pressing BS.empty 0 steps) $ \shown -> do
    (code, out) <- readStdoutOrKill process
    (,,) code out <$> wait shown
  closeFd keyboard
  case done of
    Nothing -> fail $ program <> " " <> unwords args <> " did not finish within a minute"
    Just (code, out, shown) -> return $ Run code (decodeUtf8 (BL.toStrict out)) (decodeUtf8 shown)

-- | Run a program to its end: its exit code and what it wrote on its
-- standard output, as @readProcessStdout@ gives them. When the caller
-- gives up on it, as after a minute, the program is killed, and those
-- that it started before it: an hw that waits for a key would keep the
-- test waiting with it, for good. The library that runs the program
-- cannot do it: it first stops its own wait for the program, which did
-- not stop in a run of the tests.
readStdoutOrKill :: ProcessConfig stdin stdout stderr -> IO (ExitCode, BL.ByteString)
readStdoutOrKill process =
  withProcessWait (setStdout byteStringOutput process) $ \running ->
    atomically ((,) <$> waitExitCodeSTM running <*> getStdout running) `onException` killed running
  where
    killed running = do
      pidM <- Process.getPid (unsafeProcessHandle running)
      forM_ pidM $ \pid -> do
        -- Linux lists the children of a thread there
        listed <- try (readFile ("/proc/" <> show pid <> "/task/" <> show pid <> "/children")) :: IO (Either IOException String)
        forM_ (either (const []) (map read . words) listed <> [pid]) $ \each ->
          try (signalProcess sigKILL each) :: IO (Either IOException ())
      -- Its end is known before the library looks for it
      void (atomically (waitExitCodeSTM running))

-- | What a step types, as its terminal writes it given all that the
-- program has shown so far: a paste of a terminal that marks its pastes
-- gets the two marks when the last word of the program on them turned
-- them on
asTerminalWrites :: BS.ByteString -> Typed -> Typed
asTerminalWrites seen typed = case typed of
  MarkedPaste size pause bytes
    | marksOn -> InPieces size pause ("\ESC[200~" <> bytes <> "\ESC[201~")
    | otherwise -> InPieces size pause bytes
  _ -> typed
  where
    marksOn = lastWord False seen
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
  binary <- hwRunIn home args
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
  done <- timeout 60000000 $ withAsync (shownOn screen) $ \shown -> do
    (code, err) <- readProcessStderr process
    (,,) code err <$> wait shown
  case done of
    Nothing -> fail $ "hw " <> unwords args <> " did not finish within a minute"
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
-- stopped when the test is done. A prompt that does not show within a
-- minute fails the test.
whileHwWaitsAt :: FilePath -> [String] -> Text -> (ProcessID -> IO a) -> IO a
whileHwWaitsAt home args prompt look = do
  binary <- hwRunIn home args
  let process =
        setStdin createPipe
          . setStdout nullStream
          . setStderr createPipe
          . setEnv [("HOME", home)]
          . setWorkingDir home
          $ proc binary args
  withHwRunning process $ \running -> do
    shown <- timeout 60000000 (shownUpTo prompt (getStderr running))
    pid <- Process.getPid (unsafeProcessHandle running)
    case (shown, pid) of
      (Just seen, Just waiting) | prompt `shownIn` seen -> look waiting
      (Just seen, _) -> fail $ "hw " <> unwords args <> " ended without asking, after: " <> show seen
      (Nothing, _) -> fail $ "hw " <> unwords args <> " did not ask within a minute"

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
-- terminal echoes when it is opened. A prompt that does not show within a
-- minute fails the test.
hwSignalledAt :: Signal -> FilePath -> [String] -> Text -> IO (ExitCode, Bool, Bool)
hwSignalledAt signal home args prompt = do
  binary <- hwRunIn home args
  (screenFd, terminalFd) <- openPseudoTerminal
  screen <- fdToHandle screenFd
  terminal <- fdToHandle terminalFd
  let process =
        setStdin (useHandleOpen terminal)
          . setStdout nullStream
          . setStderr (useHandleOpen terminal)
          . setEnv [("HOME", home), ("TERM", "xterm")]
          . setWorkingDir home
          $ proc binary args
  done <- timeout 60000000 $ withHwRunning process $ \running -> do
    seen <- shownUpTo prompt screen
    unless (prompt `shownIn` seen) $ fail ("hw " <> unwords args <> " ended without asking, after: " <> show seen)
    echoedAtPrompt <- terminalMode EnableEcho <$> getTerminalAttributes terminalFd
    mapM_ (signalProcess signal) =<< Process.getPid (unsafeProcessHandle running)
    code <- waitExitCode running
    echoes <- terminalMode EnableEcho <$> getTerminalAttributes terminalFd
    return (code, echoedAtPrompt, echoes)
  IO.hClose screen
  IO.hClose terminal
  maybe (fail $ "hw " <> unwords args <> " did not ask within a minute") return done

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
  let script =
        unlines
          [ "source <(\"$1\" --bash-completion-script \"$1\")",
            "shift",
            "COMP_WORDS=(hw \"$@\")",
            "COMP_CWORD=$#",
            "_hw",
            "printf '%s\\n' \"${COMPREPLY[@]}\""
          ]
      process = setEnv [("HOME", home)] . setWorkingDir workingDir $ proc "bash" ("-c" : script : "bash" : binary : typed)
  (code, out, err) <- readProcess process
  case code of
    ExitSuccess -> return $ filter (not . Text.null) $ Text.lines (decodeUtf8 (BL.toStrict out))
    _ -> fail $ "The completion script of bash failed: " <> Text.unpack (decodeUtf8 (BL.toStrict err))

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
hwJsonAs home args typed = do
  run <- hw home (args <> ["--json"]) typed
  either (\e -> fail $ "hw " <> unwords args <> " did not answer in JSON (" <> e <> "): " <> show run) return $
    Json.eitherDecodeStrict (encodeUtf8 run.runOut)

{- The chain of the fake store -}

-- | The chain the fake store serves: the height of its best block, and its
-- transactions in the order they came, each with the height of its block,
-- or none while in the mempool
data Chain = Chain
  { chainHeight :: BlockHeight,
    chainTxs :: [(Tx, Maybe BlockHeight)]
  }

-- | The chain with a new block, which holds the transactions of its mempool
mine :: Chain -> Chain
mine (Chain height txs) = Chain (height + 1) [(tx, Just (fromMaybe (height + 1) block)) | (tx, block) <- txs]

-- | The chain without the transactions of the mempool that spend a coin the
-- transaction spends, and those that spend theirs: a node of Bitcoin Core
-- takes a replacement in their place, as long as it pays more
withoutConflicts :: Tx -> Chain -> Chain
withoutConflicts tx chain = chain {chainTxs = [entry | entry@(t, _) <- chain.chainTxs, txHash t `notElem` evicted]}
  where
    mempool = [t | (t, Nothing) <- chain.chainTxs]
    spends :: [OutPoint] -> Tx -> Bool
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
takingTx :: Tx -> Chain -> Chain
takingTx tx chain
  | any ((== txHash tx) . txHash . fst) chain.chainTxs = chain
  | otherwise = kept {chainTxs = kept.chainTxs <> [(tx, Nothing)]}
  where
    kept = withoutConflicts tx chain

-- | The transactions of the mempool: what hw sent to the network, until the
-- chain is mined
inMempool :: Chain -> [Tx]
inMempool chain = [tx | (tx, Nothing) <- chain.chainTxs]

-- | The transactions with their places: a block and a position in it, or
-- the mempool
placed :: Chain -> [(Tx, Store.BlockRef)]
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

-- | The address an output pays, if a standard one. The fake store has one
-- chain for every network, so the address is read as on Bitcoin, which
-- has every kind of address the tests pay. An output that holds tokens of
-- Bitcoin Cash pays the address of its locking script, the script after
-- the token prefix: haskoin-store 2.0.0 lists such an output at that
-- address, with the prefix still in its script field.
addressOf :: TxOut -> Maybe Address
addressOf out = either (const Nothing) Just (scriptToAddressBS btc . snd =<< splitTokenData out.script)

-- | The outputs of the chain that no transaction of it spends
unspentsOf :: Chain -> [Store.Unspent]
unspentsOf chain =
  [Store.Unspent ref outpoint out.value out.script (addressOf out) | (outpoint, out, ref) <- outputsOf chain, outpoint `Map.notMember` spenders chain]

-- | The transactions of an address, newest first: those paying it, and
-- those spending its outputs
refsOf :: Chain -> Address -> [Store.TxRef]
refsOf chain addr = reverse [Store.TxRef ref (txHash tx) | (tx, ref) <- placed chain, touches tx]
  where
    paid = Map.fromList [(outpoint, addressOf out) | (outpoint, out, _) <- outputsOf chain]
    touches :: Tx -> Bool
    touches tx =
      any ((== Just addr) . addressOf) tx.outputs
        || any (\input -> Map.lookup input.outpoint paid == Just (Just addr)) tx.inputs

-- | The balance of an address, from its coins and its transactions
balanceOf :: Chain -> Address -> Store.Balance
balanceOf chain addr =
  Store.Balance
    addr
    (sum [coin.value | coin <- coins, Store.confirmed coin.block])
    (sum [coin.value | coin <- coins, not (Store.confirmed coin.block)])
    (fromIntegral (length coins))
    (fromIntegral (length (refsOf chain addr)))
    (sum [out.value | (_, out, _) <- outputsOf chain, addressOf out == Just addr])
  where
    coins = [coin | coin <- unspentsOf chain, coin.address == Just addr]

-- | A transaction of the chain as the store describes it. Its inputs from
-- outside the chain come from another wallet, worth what makes its fee
-- 1000 satoshis, as the funding transactions of the tests are.
storeTxOf :: Chain -> (Tx, Store.BlockRef) -> Store.Transaction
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
      Store.fee = fromChain + outside - paid
    }
  where
    known = Map.fromList [(outpoint, out) | (outpoint, out, _) <- outputsOf chain]
    paid = sum ((.value) <$> tx.outputs)
    fromChain = sum [out.value | i <- tx.inputs, Just out <- [Map.lookup i.outpoint known]]
    outside = if fromChain >= paid + 1000 then 0 else paid + 1000 - fromChain
    firstOutside = length (takeWhile (\i -> i.outpoint `Map.member` known) tx.inputs)
    witnessOf :: Int -> WitnessStack
    witnessOf n = if n < length tx.witness then tx.witness !! n else []
    inputs = zipWith input [0 ..] tx.inputs
    input :: Int -> TxIn -> Store.StoreInput
    input n i = case Map.lookup i.outpoint known of
      Just out -> Store.StoreInput i.outpoint i.sequence i.script out.script out.value (witnessOf n) (addressOf out)
      Nothing ->
        Store.StoreInput i.outpoint i.sequence i.script (addressScript (otherAddr 0)) (if n == firstOutside then outside else 0) (witnessOf n) (Just (otherAddr 0))
    size = fromIntegral (BS.length (S.encode tx))

-- | The store of a chain held in a reference: each answer reads the chain
-- as it is then, and a transaction handed to the network joins its mempool.
-- The latest blocks it lists are timed from the given Unix time of its
-- best block, ten minutes apart, and hold the fees of their transactions:
-- what the fee rates are read from. The other block questions answer with
-- untimed blocks, whose hashes the sync keeps, so that time does not move
-- the chain under it.
chainStore :: IORef Chain -> Word32 -> Store
chainStore ref bestTime =
  Store
    { storeHealth = return (),
      storeBestBlock = (\chain -> blockOf chain.chainHeight) <$> now,
      storeBlocksAtHeights = \heights -> (\chain -> [blockOf height | height <- heights, height <= chain.chainHeight]) <$> now,
      storeLatestBlocks = (\chain -> timedBlock chain <$> latestHeights chain) <$> now,
      storeBlockTransactions = \hash ->
        (\chain -> [storeTxOf chain p | height <- latestHeights chain, headerHash (timedBlock chain height).header == hash, p@(_, Store.BlockRef h _) <- placed chain, h == height]) <$> now,
      storeBalances = \addrs -> (\chain -> balanceOf chain <$> addrs) <$> now,
      storeAddressTxs = \addr count -> (\chain -> (if count == 0 then id else take (fromIntegral count)) (refsOf chain addr)) <$> now,
      storeTransactions = \tids -> (\chain -> [storeTxOf chain p | tid <- tids, p@(tx, _) <- placed chain, txHash tx == tid]) <$> now,
      storeUnspents = \addrs -> (\chain -> [coin | coin <- unspentsOf chain, maybe False (`elem` addrs) coin.address]) <$> now,
      storeRawTransactions = \tids -> (\chain -> [tx | tid <- tids, (tx, _) <- chain.chainTxs, txHash tx == tid]) <$> now,
      storePublish = liftIO . modifyIORef ref . takingTx,
      storeListingPause = 0,
      storeFailed = \_ -> return ()
    }
  where
    now = liftIO (readIORef ref)
    -- A block of the main chain, its hash its own at each height. Every
    -- block has the time of the best one, which does not move with the
    -- chain: the sync keeps the hash of the best block, and a time of its
    -- own at each height would change it as the chain grows.
    blockOf height = blockMinedAt height (fromIntegral height) bestTime 0
    -- The hundred latest heights, newest first, as the store lists them
    latestHeights :: Chain -> [BlockHeight]
    latestHeights chain = [chain.chainHeight, chain.chainHeight - 1 .. max 1 (chain.chainHeight - 99)]
    timedBlock chain height =
      let fees = sum [(storeTxOf chain p).fee | p@(_, Store.BlockRef h _) <- placed chain, h == height]
       in blockMinedAt height (fromIntegral height) (bestTime - 600 * fromIntegral (chain.chainHeight - height)) fees

{- The fake store -}

-- | Run a test with a home whose hw talks to a fake store, which serves the
-- chain held in the reference it gives the test, on every network
withChain :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChain = withChainDownOn []

-- | 'withChain', with the store down on the given networks. The best block
-- was mined three minutes before the test.
withChainDownOn :: [Network] -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainDownOn downs = withChainMinedAgo downs 180

-- | 'withChainDownOn', with the best block of the chain mined the given
-- number of seconds before the test: more than eight hours, and a wallet
-- synced with it is behind the chain
withChainMinedAgo :: [Network] -> Word32 -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainMinedAgo = withChainStore id

-- | 'withChain', with a server for the given networks only, which is
-- down on those of the second list: every other network has no server
-- in the configuration, as every network of a portfolio has none until
-- the user gives it one.
withChainServing :: [Network] -> [Network] -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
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
withChainMissing :: [Network] -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainMissing missing chain test = do
  ref <- newIORef chain
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  let served = [net | net <- portfolioNetworks, net `notElem` missing]
  testWithApplication (return (servingOnly served (storeApp (chainStore ref bestTime)))) $ \port ->
    withHome $ \home -> do
      useStore home ("http://127.0.0.1:" <> show port <> "/")
      test home ref

-- | The server, with a store for the given networks only: a question
-- about another network gets a 404
servingOnly :: [Network] -> Application -> Application
servingOnly served app req respond
  | any (\net -> [Text.pack net.name] == take 1 (pathInfo req)) served = app req respond
  | otherwise = respond $ responseLBS status404 [] "Not found"

-- | 'withChain', with the store of the given networks failing once hw has
-- checked its health: the health check is answered as a store that is up
-- answers it, and every later question about those networks gets the
-- error page of a proxy in front of a store that stopped answering. hw
-- finds the network up when a command starts, and its store failing in
-- the middle of the work, which 'withChainDownOn' cannot show.
withChainFailingOn :: [Network] -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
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
failingAfterHealth :: [Network] -> Application -> Application
failingAfterHealth failing app req respond
  | any (\net -> [Text.pack net.name] == take 1 (pathInfo req)) failing && drop 1 (pathInfo req) /= ["health"] =
      respond $ responseLBS status502 [] "<html><body><h1>502 Bad Gateway</h1></body></html>"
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
withStoreAwayAfterSending :: (Store -> Store) -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withStoreAwayAfterSending alter chain test = do
  ref <- newIORef chain
  away <- newIORef False
  bestTime <- subtract 180 . floor <$> getPOSIXTime
  let noting store = store {storePublish = \tx -> storePublish store tx <* liftIO (writeIORef away True)}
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

-- | 'withChain', with a store that reports each transaction changed by
-- the function, as a store that lies does: its raw transactions stay
-- true
withChainReporting :: (Store.Transaction -> Store.Transaction) -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainReporting change = withChainStore (\store -> store {storeTransactions = fmap (map change) . storeTransactions store}) [] 180

-- | 'withChain', with a store that takes every transaction it is handed
-- and never lists it: a store whose node refused the transaction and gave
-- no reason, or held it, or one that hides it. hw cannot tell which. Each
-- sending there waits the ten seconds hw gives a store to list a
-- transaction.
withChainNotListing :: Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
withChainNotListing = withChainStore (\store -> store {storePublish = \_ -> return ()}) [] 180

-- | 'withChain', with a store that publishes no transaction it is handed,
-- and fails the way given. One that says why ('NotPublished') answers 400
-- with the reason, as haskoin-store does for a transaction it can tell no
-- node will take. Any other answers the 500 of a store that has no node
-- to hand the transaction to.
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
  let once store =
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
  let later store =
        store
          { storePublish = \tx -> do
              before <- liftIO $ atomicModifyIORef' handed (\seen -> (txHash tx : seen, txHash tx `elem` seen))
              if before then storePublish store tx else throwError failure
          }
  withChainStore later [] 180 chain test

-- | The store, reporting every address used: one transaction, and 1000
-- satoshis received and held
everyAddressUsed :: Store -> Store
everyAddressUsed store = store {storeBalances = \addrs -> return [Store.Balance addr 1000 0 1 1 1000 | addr <- addrs]}

-- | Run a test with a home whose hw talks to a fake store serving the
-- chain, altered by the function, down on the given networks, with the
-- best block mined the given number of seconds before the test
withChainStore :: (Store -> Store) -> [Network] -> Word32 -> Chain -> (FilePath -> IORef Chain -> IO a) -> IO a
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
downOn :: [Network] -> Application -> Application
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

-- | Run a test against a server that answers every question with the
-- HTTP status and the text given, as a haskoin-store answers a question it
-- refuses, or a proxy one it cannot pass on. The test gets the address of
-- the server, as config.toml has it.
withServerRefusing :: Int -> Text -> (String -> IO a) -> IO a
withServerRefusing status text test =
  testWithApplication (return refusing) $ \port -> test ("http://127.0.0.1:" <> show port <> "/")
  where
    refusing _ respond = respond $ responseLBS (toEnum status) [] (BL.fromStrict (encodeUtf8 text))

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

-- | Run a test against a server that answers every question with the
-- same text, as 'withServerAnswering' does, and that notes each request
-- it gets: the path and the parameters, as the web client wrote them. The
-- test gets the address of the server, as config.toml has it, and the
-- action that reads the requests so far, the first one first.
withServerNotingRequests :: Text -> (String -> IO [Text] -> IO a) -> IO a
withServerNotingRequests text test = do
  asked <- newIORef []
  testWithApplication (return (answering asked)) $ \port ->
    test ("http://127.0.0.1:" <> show port <> "/") (readIORef asked)
  where
    answering asked req respond = do
      atomicModifyIORef' asked (\before -> (before <> [decodeUtf8 (rawPathInfo req <> rawQueryString req)], ()))
      respond $ responseLBS status200 [] (BL.fromStrict (encodeUtf8 text))

-- | Why the fake store answers no 200: a question it does not answer, or
-- a transaction it does not publish
data Refusal
  = Unanswered String
  | Unpublished PublishFailure

-- | The web API of haskoin-store, as its web client asks it, answering
-- from a store: the paths, the parameters and the JSON of
-- Haskoin.Store.Data of haskoin-core. A transaction is posted in hex, as the store reads
-- it. A question it does not know is a 404. The store is the same on every
-- network, as the coins of a key from before the fork of Bitcoin Cash are
-- on both chains.
--
-- A transaction is answered as haskoin-store 3 answers it: 202 with its
-- id when it was published, 400 with the reason when it was refused
-- ('NotPublished'), and the 500 of a store whose node gave no answer for
-- any other failure ('PublishFailed').
storeApp :: Store -> Application
storeApp store req respond = do
  answer <- runExceptT route
  respond $ case answer of
    Right (status, body) -> responseLBS status [(hContentType, "application/json")] body
    Left (Unanswered err) -> responseLBS status404 [] (BL.fromStrict (encodeUtf8 (Text.pack err)))
    Left (Unpublished (NotPublished why)) -> responseLBS status400 [(hContentType, "application/json")] (Json.encode (Store.UserError why))
    Left (Unpublished (PublishFailed _)) -> responseLBS status500 [(hContentType, "application/json")] (Json.encode Store.ServerError)
  where
    route :: ExceptT Refusal IO (Status, BL.ByteString)
    route = withExceptT Unanswered ((,) status200 <$> answered) `orPublished` published
    -- The transaction posted, when the request posts one
    published :: Maybe (ExceptT Refusal IO (Status, BL.ByteString))
    published = case (requestMethod req, drop 1 (pathInfo req)) of
      ("POST", ["transactions"]) -> Just $ do
        tx <- withExceptT Unanswered $ postedTx . BL.toStrict =<< liftIO (strictRequestBody req)
        withExceptT Unpublished (storePublish store tx)
        return (status202, Json.encode (Json.object ["txid" Json..= txHash tx]))
      _ -> Nothing
    orPublished other = fromMaybe other
    answered :: ExceptT String IO BL.ByteString
    answered = case (requestMethod req, drop 1 (pathInfo req)) of
      ("GET", ["health"]) -> Json.encode healthy <$ checkHealth store
      ("GET", ["block", "best"]) -> onNetwork <$> storeBestBlock store
      ("GET", ["block", "latest"]) -> listOnNetwork <$> storeLatestBlocks store
      ("GET", ["transactions", "block", h]) -> do
        hash <- fromPath h
        listOnNetwork <$> storeBlockTransactions store hash
      ("GET", ["block", "heights"]) -> do
        HeightsParam heights <- query "heights"
        listOnNetwork <$> storeBlocksAtHeights store (fromIntegral <$> heights)
      ("GET", ["address", "balances"]) -> listOnNetwork <$> (storeBalances store =<< query "addresses")
      ("GET", ["address", a, "transactions"]) -> do
        addr <- fromPath a
        limit <- maybe 0 (\(LimitParam l) -> l) <$> optionalQuery "limit"
        Json.encode <$> storeAddressTxs store addr limit
      ("GET", ["address", "unspent"]) -> listOnNetwork <$> (storeUnspents store =<< query "addresses")
      ("GET", ["transactions"]) -> listOnNetwork <$> (storeTransactions store =<< query "txids")
      ("GET", ["transactions", "raw"]) -> Json.encode . Store.RawResultList <$> (storeRawTransactions store =<< query "txids")
      (method, path) -> throwError $ "The fake store does not answer " <> show method <> " " <> show path
    -- The network the web client names first in the path, which reads
    -- the addresses of the question and writes those of the answer
    net = fromMaybe btc (netByName . Text.unpack =<< listToMaybe (pathInfo req))
    -- The JSON of an answer that holds addresses, which each network
    -- writes its own way
    onNetwork :: (MarshalJSON Network a) => a -> BL.ByteString
    onNetwork = Json.encode . marshalValue net
    listOnNetwork :: (MarshalJSON Network a) => [a] -> BL.ByteString
    listOnNetwork = Json.encode . map (marshalValue net)
    -- The transaction in the body of a request, which is its hex
    postedTx :: BS.ByteString -> ExceptT String IO Tx
    postedTx body =
      maybe (throwError "The body is not a transaction in hex") return $
        eitherToMaybe . S.decode =<< decodeHex (decodeUtf8 body)
    fromPath :: (Param p) => Text -> ExceptT String IO p
    fromPath text = maybe (throwError $ "Unreadable path: " <> show (pathInfo req)) return (parseParam net [text])
    optionalQuery :: (Param p) => BS.ByteString -> ExceptT String IO (Maybe p)
    optionalQuery name = case join (lookup name (queryString req)) of
      Nothing -> return Nothing
      Just value -> maybe (throwError $ "Unreadable parameter " <> show name) (return . Just) (parseParam net (Text.splitOn "," (decodeUtf8 value)))
    query :: (Param p) => BS.ByteString -> ExceptT String IO p
    query name = do
      found <- optionalQuery name
      maybe (throwError $ "Missing parameter " <> show name) return found
    -- A store that is well, as a keeper of its fleet
    healthy = wellReport (Text.pack net.name)

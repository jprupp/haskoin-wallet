{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The service of systemd that runs the indexer of a network: whether the
-- computer has a systemd of the user to run it, and the calls of
-- @systemctl --user@ and @journalctl --user@ that start it, stop it, tell
-- its state and its last lines. The unit itself is a text of
-- "Haskoin.Wallet.Indexer.Files".
--
-- Some computers have no systemd of the user: WSL without systemd, a
-- container, a system with another init. hw finds out the way systemctl
-- does, by the socket of the manager in the runtime folder of the user
-- ('hasUserManager'), and asks nothing of systemd there. The user then
-- runs @hw runindexer@ in their own way.
--
-- A shell may also not reach a systemd of the user that runs: one of sudo
-- or su, say, which has not the runtime folder of the user. The unit is
-- there then, and hw finds no manager: the commands that change the
-- service refuse, rather than leave it as it is
-- ("Haskoin.Wallet.Commands.Indexer").
module Haskoin.Wallet.Indexer.Systemd
  ( hasUserManager,
    unitFile,
    ServiceState (..),
    serviceState,
    installService,
    stopService,
    restartService,
    resetFailed,
    removeUnit,
    lastLines,
    hwPath,
  )
where

import Control.Exception (IOException, try)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Haskoin.Wallet.FileIO (replaceTextFile)
import Haskoin.Wallet.Indexer.Files (serviceName, unitText)
import Haskoin.Wallet.Network (NetworkRecord)
import System.Directory (XdgDirectory (..), canonicalizePath, createDirectoryIfMissing, doesFileExist, doesPathExist, findExecutable, getXdgDirectory, makeAbsolute, removeFile)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (readProcessWithExitCode)

-- | Whether this computer has a systemd of the user that runs the
-- indexer: the program systemctl, and the socket of the manager in the
-- runtime folder of the user, as systemctl --user finds it. A shell
-- without that folder, as one of sudo or of a container, has no manager
-- either.
hasUserManager :: IO Bool
hasUserManager = do
  -- findExecutable reads the PATH, which a process may not have
  path <- lookupEnv "PATH"
  program <- maybe (return Nothing) (const (findExecutable "systemctl")) path
  runtime <- lookupEnv "XDG_RUNTIME_DIR"
  socket <- maybe (return False) (doesPathExist . (</> "systemd/private")) runtime
  return (isJust program && socket)

-- | The file of the unit of the indexer of a network, in the folder of the
-- units of the user: ~\/.config\/systemd\/user
unitFile :: (NetworkRecord net) => net -> IO FilePath
unitFile net = (</> serviceName net) <$> getXdgDirectory XdgConfig "systemd/user"

-- | What systemd says of the service of the indexer of a network
data ServiceState
  = -- | the unit is not there: hw runs no service of the indexer
    NoService
  | -- | it runs, or starts, or stops, or stopped, as systemctl is-active
    -- says it: active, activating, deactivating, inactive
    ServiceIs !Text
  | -- | it ended on a failure, and systemd no longer starts it
    ServiceFailed
  deriving (Eq, Show)

-- | The state of the service of the indexer of a network
serviceState :: (NetworkRecord net) => net -> IO ServiceState
serviceState net = do
  there <- doesFileExist =<< unitFile net
  if not there
    then return NoService
    else do
      -- is-active fails when the service does not run, and says why on
      -- its output all the same
      (_, said, _) <- readProcessWithExitCode "systemctl" ["--user", "is-active", serviceName net] ""
      return $ case Text.strip (Text.pack said) of
        "failed" -> ServiceFailed
        word -> ServiceIs word

-- | Write the unit of the indexer of a network for the hw given, when it
-- is not there or says something else, then start the service and have
-- it start with the systemd of the user. It runs already when it did.
--
-- The unit gives the service the PATH of the command: systemd starts it
-- with a PATH of its own, without ~\/.local\/bin for instance, and the
-- indexer looks for its node on the PATH first.
installService :: (NetworkRecord net) => FilePath -> net -> IO (Either String ())
installService hw net = do
  file <- unitFile net
  path <- lookupEnv "PATH"
  let text = unitText hw path net
  written <- try (Text.readFile file) :: IO (Either IOException Text)
  placed <-
    if written == Right text
      then return (Right ())
      else createDirectoryIfMissing True (takeDirectory file) >> replaceTextFile file text
  andThen (return placed) (andThen (systemctl ["daemon-reload"]) (systemctl ["enable", "--now", serviceName net]))

-- | The path of this hw, for a unit of systemd or a command line that the
-- user keeps: the hw of the PATH, when it is this program, through a link
-- maybe. A package manager upgrades hw behind that link, and the program
-- it leads to goes away. Else the path of this program.
hwPath :: IO FilePath
hwPath = do
  self <- getExecutablePath
  onPath <- traverse makeAbsolute =<< findExecutable "hw"
  same <- maybe (return False) (fmap (== self) . canonicalizePath) onPath
  return (if same then fromMaybe self onPath else self)

-- | Stop the service of the indexer of a network, which waits until its
-- node stopped, and keep it from starting with the systemd of the user
stopService :: (NetworkRecord net) => net -> IO (Either String ())
stopService net = systemctl ["disable", "--now", serviceName net]

-- | Start the service of the indexer of a network again, and wait until
-- it started, which waits until its node stopped: a new start reads the
-- accounts and the mark of a new sync again. Without waiting, the call
-- returns at once, and the restart goes on.
restartService :: (NetworkRecord net) => Bool -> net -> IO (Either String ())
restartService waiting net = systemctl (["--no-block" | not waiting] <> ["restart", serviceName net])

-- | Forget that the service of the indexer of a network failed: systemd
-- refuses a start, for half an hour, of a service that hit its limit of
-- starts (StartLimitBurst of 'Haskoin.Wallet.Indexer.Files.unitText'),
-- even a start that the user asks for
resetFailed :: (NetworkRecord net) => net -> IO (Either String ())
resetFailed net = systemctl ["reset-failed", serviceName net]

-- | Delete the unit of the indexer of a network, once its service is
-- stopped ('stopService'), and have systemd forget it
removeUnit :: (NetworkRecord net) => net -> IO (Either String ())
removeUnit net = do
  file <- unitFile net
  there <- doesFileExist file
  if not there
    then return (Right ())
    else removeFile file >> systemctl ["daemon-reload"]

-- | The last lines the indexer of a network wrote, as the journal of the
-- user keeps them, at most the number given: nothing when the journal
-- cannot be read
lastLines :: (NetworkRecord net) => Int -> net -> IO [Text]
lastLines count net = do
  (code, said, _) <- readProcessWithExitCode "journalctl" ["--user", "--unit", serviceName net, "--lines", show count, "--output", "cat", "--no-pager"] ""
  return (if code == ExitSuccess then filter (not . Text.null) (Text.lines (Text.pack said)) else [])

-- | Run systemctl for the user, or say what it said when it failed
systemctl :: [String] -> IO (Either String ())
systemctl arguments = do
  ran <- try (readProcessWithExitCode "systemctl" ("--user" : arguments) "") :: IO (Either IOException (ExitCode, String, String))
  return $ case ran of
    Left failure -> Left ("systemctl could not run: " <> show failure)
    Right (ExitSuccess, _, _) -> Right ()
    Right (_, _, said) -> Left ("systemctl --user " <> unwords arguments <> " failed: " <> Text.unpack (Text.strip (Text.pack said)))

-- | The second call, when the first did not fail
andThen :: IO (Either String ()) -> IO (Either String ()) -> IO (Either String ())
andThen first second =
  first >>= \case
    Left failure -> return (Left failure)
    Right () -> second

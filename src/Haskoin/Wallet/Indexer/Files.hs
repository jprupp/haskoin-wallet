{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The files of the indexer that hw runs on this computer, and the texts
-- hw writes into them: where the indexer of a network keeps its index and
-- its node, the accounts it follows, and the unit of systemd that runs it.
--
-- = One indexer for each network
--
-- The indexer is haskoin-indexer in its wallet mode, which hw runs as a
-- library ("Haskoin.Indexer.Embedded"): an index of the accounts of the
-- wallet, beside a node that it runs, prunes and stops. An index serves one
-- network, so hw keeps one for each network the user starts one on, in
-- ~\/.hw\/indexer\/NET, with the data folder of its node inside
-- ('indexerFolders'). The programs of the nodes that hw downloads are kept
-- once for every network, in ~\/.hw\/indexer\/programs. Everything is in the
-- data directory of hw, which the user moves by moving ~\/.hw, and nowhere
-- else ("Haskoin.Wallet.Config").
--
-- = The accounts
--
-- The indexer follows every account of every portfolio of the network, so
-- that a switch, or a payment from another portfolio, needs nothing of it.
-- Its process runs for days, and holds no database of hw: it reads the
-- accounts at each start from a file that hw writes, one descriptor a line
-- with the public key of the account, as portfolios --verbose shows it
-- ('accountsFileText'). A file of descriptors holds the public keys alone.
-- The file of exportwallet, which the program haskoin-indexer reads, holds
-- the labels too, which the indexer has no use for.
--
-- = A new first sync
--
-- resyncindexer asks for a new first sync, which reads the whole chain
-- again, at the next start of the indexer alone. The library keeps the
-- request in the index ('Haskoin.Indexer.Embedded.requestNewSync'), and
-- the start that begins the new first sync takes it in the same write:
-- a start that fails before keeps it, and no later start reads the chain
-- again. hw keeps no file of its own for it: a file that the start of hw
-- deleted first was lost when the start then failed.
--
-- = The service
--
-- hw runs for one command and ends, and an indexer must follow the chain
-- for days. So systemd runs it, as a service of the user: hw writes its
-- unit, @hw runindexer --network NET@ with the absolute path of hw, since
-- systemd does not search the PATH of the user ('unitText'). The unit
-- never changes when the accounts change: the file of the accounts does,
-- and a restart reads it.
module Haskoin.Wallet.Indexer.Files
  ( -- * Folders and files
    indexerRoot,
    programsFolder,
    indexerFolders,
    accountsFile,

    -- * The accounts
    accountsFileText,
    accountsOfFile,

    -- * The service
    serviceName,
    unitText,
    serviceRefusal,
    runIndexerArguments,
    newSyncAdvice,
    needsPersonExit,
  )
where

import Data.Char (isControl)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Indexer.Embedded (Folders (..))
import Haskoin.Wallet.Config (Config (..))
import Haskoin.Wallet.Network (NetworkRecord)
import System.FilePath ((</>))

{- Folders and files -}

-- | The folder of every indexer of hw: ~\/.hw\/indexer
indexerRoot :: Config -> FilePath
indexerRoot cfg = configDataDirectory cfg </> "indexer"

-- | The folder of the programs of the nodes that hw downloads, which the
-- networks share: ~\/.hw\/indexer\/programs
programsFolder :: Config -> FilePath
programsFolder cfg = indexerRoot cfg </> "programs"

-- | The folders of the indexer of a network: its index in
-- ~\/.hw\/indexer\/NET, the data folder of its node inside, and the
-- programs of the nodes, which the networks share
indexerFolders :: (NetworkRecord net) => Config -> net -> Folders
indexerFolders cfg net =
  Folders
    { index = folder,
      node = folder </> "node",
      programs = programsFolder cfg
    }
  where
    folder = indexerRoot cfg </> net.name

-- | The file of the accounts that the indexer of a network follows,
-- beside its index. Its name starts with hw, since the folder is the
-- indexer's, which keeps its own files there.
accountsFile :: (NetworkRecord net) => Config -> net -> FilePath
accountsFile cfg net = (indexerFolders cfg net).index </> "hw-accounts"

{- The accounts -}

-- | The file of the accounts of a network, given the descriptor of each:
-- a line that says what the file is, then a descriptor a line
accountsFileText :: (NetworkRecord net) => net -> [Text] -> Text
accountsFileText net descriptors =
  Text.unlines (("# The accounts that the indexer of hw follows on " <> Text.pack net.name <> ". hw writes this file.") : descriptors)

-- | The descriptors of a file of accounts: every line that is not empty
-- and is no comment, without the spaces around it
accountsOfFile :: Text -> [Text]
accountsOfFile text = [line | line <- Text.strip <$> Text.lines text, not (Text.null line), not ("#" `Text.isPrefixOf` line)]

{- The service -}

-- | The name of the service of systemd that runs the indexer of a network
serviceName :: (NetworkRecord net) => net -> String
serviceName net = "hw-indexer-" <> net.name <> ".service"

-- | What runindexer is given to run the indexer of a network, after the
-- path of hw
runIndexerArguments :: (NetworkRecord net) => net -> [String]
runIndexerArguments net = ["runindexer", "--network", net.name]

-- | The words that tell the user how to start a new first sync, which the
-- indexer puts in every sentence that names that remedy
newSyncAdvice :: (NetworkRecord net) => net -> Text
newSyncAdvice net = "run hw resyncindexer --network " <> Text.pack net.name

-- | The exit code of runindexer on a failure that comes again at each
-- start until a person acts: the indexer stopped on one
-- ('Haskoin.Indexer.Embedded.needsPerson'), or runindexer refused to
-- start it, with no index, no node or an account refused. The unit does
-- not start it again then, and its state says that it failed. Every other
-- failure is 1, as for every command, and systemd starts the indexer
-- again, five times at most in half an hour.
needsPersonExit :: Int
needsPersonExit = 2

-- | Why systemd would not run hw at its path, if it would not: systemd
-- refuses the path of a program that holds a double quote, a backslash
-- or a control character, as systemd-analyze verify shows. hw checks the
-- path before a set-up, rather than write a unit that never starts.
serviceRefusal :: FilePath -> Maybe String
serviceRefusal hw
  | any refused hw = Just ("systemd runs no program whose path holds a double quote, a backslash or a control character, as " <> hw <> " does. Move hw to another folder, then run hw startindexer again.")
  | otherwise = Nothing
  where
    refused c = c `elem` ("\"\\" :: String) || isControl c

-- | The unit of systemd that runs the indexer of a network, given the
-- absolute path of hw and the PATH of the command that installs it.
--
-- * __Environment=PATH__: systemd gives a service a PATH of its own, and
--   the indexer looks for its node on the PATH first. The service finds
--   the node that the user's commands find, in ~\/.local\/bin too.
--
-- * __KillMode=mixed__: a stop sends SIGTERM to hw alone, which then
--   stops the node in order. systemd would otherwise send it to the node
--   too, at the same moment.
-- * __TimeoutStopSec=15min__: a node may take minutes to write its data,
--   and systemd kills both after the timeout. A killed node can damage its
--   files.
-- * __Restart=on-failure__, with a limit: a crash, or a lost node, is
--   tried again, five times in half an hour at most. A failure that needs
--   a person ends with 'needsPersonExit', which is not tried again.
-- * __WantedBy=default.target__: the service starts with the systemd of
--   the user, at login, or at boot when the user has lingering on.
unitText :: (NetworkRecord net) => FilePath -> Maybe String -> net -> Text
unitText hw pathM net =
  Text.unlines $
    [ "[Unit]",
      "Description=The indexer of hw for " <> name,
      "StartLimitIntervalSec=30min",
      "StartLimitBurst=5",
      "",
      "[Service]",
      "Type=exec"
    ]
      <> ["Environment=" <> Text.pack (quoted ("PATH=" <> path)) | Just path <- [pathM]]
      <> [ "ExecStart=" <> Text.unwords (Text.pack <$> quoted hw : runIndexerArguments net),
           "KillMode=mixed",
           "TimeoutStopSec=15min",
           "Restart=on-failure",
           "RestartSec=30s",
           "RestartPreventExitStatus=" <> Text.pack (show needsPersonExit),
           "",
           "[Install]",
           "WantedBy=default.target"
         ]
  where
    name = Text.pack net.name
    -- A word in quotes, which systemd takes whole, spaces included, with
    -- its quotes and backslashes escaped. systemd reads a specifier after
    -- %, which is doubled to stand for itself. It reads no variable in the
    -- path of a program nor in Environment=, so a $ stays as it is there.
    quoted word = "\"" <> concatMap escaped word <> "\""
    escaped c
      | c `elem` ("\"\\" :: String) = ['\\', c]
      | c == '%' = "%%"
      | otherwise = [c]

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The configuration of hw: the file config.toml of the data directory,
-- which the setup writes with every setting as a comment the first time
-- hw is run, and the paths of that directory. Two of its keys say where in a portfolio a
-- command works when its options do not: the network and the type of
-- account ('configDefaultNetwork' and 'configDefaultType'). Three more say
-- how the answers look: the unit of the amounts, the view of the listings
-- and their order ('configUnit', 'configListingView' and
-- 'configListingReverse'). One says whether hw keeps a journal of the
-- transactions for ledger ('configJournal'). An option of setconfig
-- changes each of these six in the file ('setConfigKeys'), and
-- showconfig shows them. Two say whether hw
-- copies the database and its labels by itself after the commands that
-- change them ('configAutoBackupDatabase' and 'configAutoBackupLabels').
-- Two are about the requests to the servers and the scan for addresses
-- ('configParallelRequests' and 'configGap'). One more has a key for each
-- network: whether hw shows that network, and the server it asks about
-- it ('configHosts'). The module header says below why each network has
-- a key of its own. setconfig changes these keys with --host, and
-- without an option asks about all of these settings, and writes each
-- answer the file does not hold yet ("Haskoin.Wallet.Cli.SetConfig").
-- One is a table, which gives tags an account of that journal
-- ('configJournalAccounts'). The user writes it by hand.
-- How many of these copies hw keeps is no key of the file. hw keeps them
-- by their age, on a ladder that one number cannot say
-- ('Haskoin.Wallet.Database.Backup.autoBackupRetention').
--
-- A portfolio has accounts on eight networks, and most users work on two
-- of them. So hw shows the networks whose key names how hw learns about
-- their chain: a server, the indexer of hw, or offline, for a network hw
-- works on without a server ('NetworkHost'). The others are hidden: a
-- network without a key, or whose key says none. A hidden network is
-- left out of every answer, a command cannot name it ('isShown',
-- 'hiddenNetworkRefusal'), and no server is asked about it. One answer
-- still says that a portfolio is used on one, since saying that the
-- portfolio is unused would be untrue: portfolios, without its name. One
-- command reads an address there: verifymsg, which reads nothing of the
-- wallet.
--
-- The file had a list of the networks to show before, apart from their
-- servers. A user then set two things to work on a network, and a hidden
-- network with a server was still synced, which surprised more than it
-- helped. One key for each network says both, and a network without a
-- key, as one a later hw adds, stays hidden until the user names it.
--
-- The portfolio a command works in is no key of the file: it is the
-- active portfolio, which the database keeps and switch changes
-- ("Haskoin.Wallet.Database.Portfolio"). The pager of a listing or of a
-- help is no key either. The environment names it, as it does for other programs
-- ("Haskoin.Wallet.Cli.Pager").
--
-- = A file the user can write in
--
-- The file is TOML: a key, an equals sign and a value on each line, and
-- comments after a @#@. Its user edits it by hand for the settings
-- setconfig does not write, and wants to note why a setting is what it
-- is. JSON, which the file was in before, has no comments. TOML also has
-- a type for each value, a list for the networks, and a written standard,
-- which a file of loose @key=value@ lines has not. YAML has all of these
-- too, but reads a text without quotes as a number or a boolean when it
-- looks like one, and gives meaning to the indentation. Flat keys and
-- one table need none of that.
--
-- The file hw writes sets its version and what the user chose in the
-- setup: the key of each network to show, the default network, the
-- default type and whether hw keeps a journal ('newConfigFileWith'). Every setting is in it as a comment, with what
-- it is for, the values it takes and its default ('newConfigFile'). A
-- setting takes its default until the user sets it.
-- hw can then change a default in a later version, and the users who
-- never chose a value get the new one. A file with every default written
-- as a value would keep the old ones for ever, since hw could not tell a
-- value the user chose from one it wrote.
--
-- A value the user saw in a question and kept is one they chose. So the
-- setup writes each of its answers, and setconfig without an option
-- writes each answer the file does not hold yet, the ones that name a
-- default too ("Haskoin.Wallet.Cli.SetConfig"). A later default then
-- never changes what a user agreed to.
--
-- hw writes the file only in its setup, which plain hw runs when there is
-- no file ("Haskoin.Wallet.Cli.Setup"). A command run before that is
-- refused and told so ('notSetUp'). The file is where the user says which
-- networks hw shows and where the commands work, so hw does not make it
-- up without asking.
--
-- A key hw does not know is left aside, and a warning names it
-- ('readConfig'). It is most often a mistyped key, whose setting would
-- otherwise keep its default without a word. A value hw cannot take is
-- refused, with the line it is at and the values the key takes.
--
-- setconfig changes the file in place. It replaces the value of a key,
-- or adds its line, and leaves every other character of the file as it
-- is, the comments of the user too ("Haskoin.Wallet.Config.TomlEdit").
--
-- = A server for each network
--
-- hw asks a haskoin-store about the chain, and a haskoin-store serves one
-- network, at the root of its address. So each network has a key with the
-- address of its server: host-btc, host-bch and so on ('hostKey'). hw
-- asks that address as it is written, and adds nothing to it
-- ('Haskoin.Wallet.Store.storeClient'). A user who runs a haskoin-store
-- gives its address, and needs nothing in front of it.
--
-- The file had one key before, host, for every network, and hw put the
-- name of the network after it. That is how the public server lays its
-- networks out, behind a proxy. A haskoin-store of one's own could then
-- be reached only through such a proxy. Nor could two networks have
-- servers at two unrelated addresses, as two regtest chains do. One rule
-- without an exception is also easier to tell: the address in the file
-- is the address hw asks.
--
-- A network has no server until the file names one. A server sees the
-- addresses hw asks it about, so hw asks none that the user did not
-- choose. The public server has four of the eight networks
-- ('publicHost'), and it was their default once. A user who removed the
-- key of a network, to ask no server about it, then went on asking the
-- public server, and told it their addresses without knowing. So the
-- public server is no default of hw. The setup proposes it, for each
-- network the user chose to work with, and writes the answer in the file
-- ("Haskoin.Wallet.Cli.Setup"). The file proposes it too, on the
-- commented line of each of its four networks ('newConfigFile'). Nothing
-- else does: what the file does not say is not asked.
--
-- hw asks the server of a network about the addresses of that network
-- alone, but where the server learns nothing new by it: the indexer of
-- hw, or a server the user chose for the other network too
-- ('mayLearnAddressesOf'). Bitcoin and Bitcoin Cash share keys, so the
-- server of bch could otherwise learn the Bitcoin addresses of a wallet.
--
-- The word offline in place of an address shows the network without a
-- server ('offlineHostWord'). The computer that signs offline has no
-- server, and still works on its networks: it shows its portfolios,
-- gives out addresses and signs. So does a user who keeps the history
-- of a network without telling a server their addresses. sync and
-- recover leave such a network alone, and a command that needs its chain
-- is refused with the command that sets a server ('noServer'). The word
-- none says the same as no key at all, and hides the network
-- ('noHostWord'). It is what setconfig writes to hide a network, and
-- what a user writes to say so in the file.
--
-- The word local in place of an address names the indexer that hw runs
-- on this computer ('LocalIndexer', "Haskoin.Wallet.Indexer.Address").
-- It is a value of the key of the network, as none and offline are, and
-- no setting of its own: the key then says which server hw asks about
-- each network, whatever it is, and a network can move between the
-- indexer and a server with one change. The indexer does not run on the
-- two networks of testnet3, so their keys refuse the word.
--
-- A file that shows no network is refused, an empty one too
-- ('checkNetworksShown'). hw would show nothing, and refuse every
-- --network. The refusal gives a line to add, with offline: the one
-- value that tells no server the addresses of the wallet.
--
-- = One table
--
-- Every setting is a key with one value, but one. The key
-- journal-accounts is a table: a line for each tag, with the account of
-- the journal the tag stands for ("Haskoin.Wallet.Config.JournalAccounts"). A
-- user may have twenty of them, and a table reads as the list it is.
--
-- In TOML, every line below the header of a table belongs to the table,
-- down to the next header. So the table is the last setting of the file
-- hw writes ('configSettings'), and its comment says to keep it there. A
-- setting written below it by mistake would be read as a tag. hw refuses
-- it, and says to move it above the header ('journalAccountsRead').
--
-- setconfig does not write the table. The user writes its lines by
-- hand, as they write their own journal.
--
-- = The version of the file
--
-- The key version says which format the file is in. It is 1, and a file
-- without the key reads as version 1. hw refuses a file of a higher
-- version, which a later hw wrote and whose keys may not mean what this
-- hw takes them to mean.
--
-- The version is insurance, and may never change. A new key needs no new
-- version: a file without it takes its default. A key that is gone needs
-- none either: hw warns about it. Only a key that keeps its name and
-- changes its meaning would need one, and such a change is better made
-- under a new name.
--
-- = One directory for everything
--
-- hw keeps everything in one data directory, ~\/.hw: this file, the
-- database portfolios.sqlite, and the directories of its copies
-- ("Haskoin.Wallet.Database.Backup"). Every path hw works on comes from the
-- directory the configuration was read from ('configDataDirectory').
--
-- No key of the file puts the database somewhere else. Such a key would
-- split what hw keeps. The copies would go next to the database, while
-- the configuration stayed in ~\/.hw. A backup the key pointed at, to
-- restore it, would become the live database, and get copies of its own
-- beside it, in the directory of the backups.
--
-- A user who wants the wallet on another disk, an encrypted one for
-- instance, makes ~\/.hw a link to a directory there. The link moves
-- everything at once, and hw needs no option for it. hw refuses a link
-- that leads to no directory, rather than fail later on a file it cannot
-- write ('openDataDirectory'), and a link at the configuration file or
-- the database that leads nowhere ('checkDataFileLinks'). It warns while
-- other users of the computer may open the directory ~\/.hw names
-- ('directoryModeWarning'), whose mode it never changes.
module Haskoin.Wallet.Config where

import Control.Applicative ((<|>))
import Control.Monad (foldM, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Bits ((.&.))
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAsciiUpper, isControl, isSpace, toLower)
import Data.Default
import Data.List (find, intercalate, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.IO.Exception (IOErrorType (InappropriateType))
import Haskoin (Fingerprint, bch, bchTest4, btc, btcTest4)
import Haskoin.Wallet.Amounts (AmountUnit (..), UnitChoice (..), readUnit, unitName)
import Haskoin.Wallet.Config.JournalAccounts (TagAccounts, noTagAccounts, readAccountName)
import Haskoin.Wallet.Config.TomlEdit (TomlFile (..), atLine, readToml, setTomlKey, tomlLine, tomlValue)
import Haskoin.Wallet.Config.View (View (..), readView, viewName, viewNames)
import Haskoin.Wallet.Failure (Failure, Reason (InvalidConfig, NotSetUp), failBecause, failWith, failureBecause, failureText, orFail)
import Haskoin.Wallet.FileIO
import Haskoin.Wallet.Indexer.Address (indexerAddress, indexerNetworks, runsIndexer)
import Haskoin.Wallet.Keys (AccountKind (..), kindName, kindNamed, kindNames)
import Haskoin.Wallet.Network (AnyNetwork (..), NetworkRecord, networkNamed, portfolioNetworks)
import Haskoin.Wallet.Tags (Tag, readTag, tagMaxLength, tagText)
import Haskoin.Wallet.Util (withoutByteOrderMark)
import qualified Network.HTTP.Client as HTTP
import Numeric.Natural (Natural)
import qualified System.Directory as D
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorType, isDoesNotExistError, isPermissionError, tryIOError)
import System.Posix.Files (FileStatus, fileMode, getFileStatus, isDirectory, isNamedPipe, isRegularFile, isSocket)
import System.Posix.Types (FileMode)
import Text.Printf (printf)
import Toml (Position (..), Value, Value' (..), valueAnn)
import Toml.Semantics (Table' (..))

{- The data directory -}

-- | The path of the data directory of hw, ~\/.hw, whether it is there or
-- not
hwDataDirectory :: IO FilePath
hwDataDirectory = D.getAppUserDataDirectory "hw"

-- | A data directory, ready for a command, or why it cannot be used.
--
-- A directory that is missing is created, so that its owner alone can
-- enter it ('privateDirectory'). The database it holds is not for the
-- other users of the computer. A directory that is there keeps its
-- permissions.
--
-- The directory may be a link to a directory elsewhere. A link that leads
-- nowhere is refused, and so is a link to something that is not a
-- directory. hw does not create what a link names. Such a link most
-- often names a directory on a drive that is not mounted. A new
-- directory there would hold a new, empty wallet, on another disk than
-- the one the user chose. Without this refusal, hw would stop anyway, on
-- a configuration file it cannot write, with a message that does not say
-- why.
--
-- A directory the system does not let hw look at or create is a message
-- too, with the reason the system gives. That happens when the home
-- directory is missing or closed to writing. hw does not end on an
-- exception then.
--
-- Only the setup creates the directory, since it is what writes the
-- first file in it ("Haskoin.Wallet.Cli.Setup"). A command that finds no
-- configuration file is refused before it creates anything
-- ('readConfig'), after the link is checked ('checkDirectoryLink').
openDataDirectory :: FilePath -> ExceptT Failure IO FilePath
openDataDirectory dir = do
  checkDirectoryLink dir
  orFail . first (directoryNotCreated dir) =<< liftIO (systemReason (privateDirectory dir))
  return dir

-- | Refuse a file of a data directory that is a link to nothing
-- ('checkFileLink'): the configuration file, then the database. The
-- file is on a drive that is not mounted, most often: hw is set up
-- there, and the user is not told to set it up again. Nor does the
-- setup write through the link, nor SQLite make a new, empty database
-- at its target. The refusal of the configuration file has the reason
-- 'InvalidConfig', as that of any other one hw cannot read.
checkDataFileLinks :: FilePath -> ExceptT Failure IO ()
checkDataFileLinks dir = do
  configUnread $ checkFileLink "The configuration file" (configFile dir)
  checkFileLink "The database" (databaseFileIn dir)

-- | Refuse, before the first question of the setup, a data directory
-- where the configuration file could not be written, so that the user
-- does not answer the questions for nothing. Its links are checked first
-- ('checkDirectoryLink', 'checkDataFileLinks'). A configuration file
-- that may be there, and that hw cannot reach, is refused as every
-- command refuses it ('ConfigOutOfReach'): its user is set up already.
-- Then what the setup will write is tried, and removed at once: the file
-- in a directory that is there ('tryFileAt'), or else the directory
-- itself. A home that cannot be written is refused so, with the reason of
-- the system.
checkSetupCanWrite :: FilePath -> ExceptT Failure IO ()
checkSetupCanWrite dir = do
  checkDirectoryLink dir
  isThere <- liftIO $ D.doesDirectoryExist dir
  when isThere $ checkDataFileLinks dir
  presence <- liftIO $ configPresence dir
  case presence of
    ConfigOutOfReach refusal -> failBecause InvalidConfig refusal
    _ -> return ()
  if isThere
    then tryFileAt (configFile dir)
    else orFail . first (directoryNotCreated dir) =<< liftIO (systemReason (D.createDirectory dir >> D.removeDirectory dir))

-- | The refusal of a data directory that could not be created, with the
-- reason of the system
directoryNotCreated :: FilePath -> String -> String
directoryNotCreated dir reason = "The directory " <> dir <> " could not be created: " <> reason

-- | The configuration file of a data directory
configFile :: FilePath -> FilePath
configFile dir = dir </> "config.toml"

-- | The database of hw as its user knows it: portfolios.sqlite in the
-- data directory, named after what it holds, the portfolios of every
-- wallet. A message names the database by this path, and the
-- directories of its copies are next to it. The path may be a link:
-- what hw opens and locks is 'realDatabaseFile'.
databaseFile :: Config -> FilePath
databaseFile cfg = databaseFileIn (configDataDirectory cfg)

-- | The database of a data directory ('databaseFile')
databaseFileIn :: FilePath -> FilePath
databaseFileIn dir = dir </> "portfolios.sqlite"

-- | The file that hw opens as its database, and beside which the lock
-- of the commands is ("Haskoin.Wallet.Database.CommandLock"): the real
-- place of 'databaseFile', which may be a link to a file in another
-- directory, as found when the command started ('initConfig').
--
-- A command works on this one path from then on, and never follows the
-- link a second time. The lock and the database then cannot come apart
-- in the middle of a command: a link that changes meanwhile changes
-- nothing for the command that runs, and the next command finds both the
-- database and its lock at the new place. Two data directories that link
-- to one database also share one lock so.
--
-- A configuration that no command found the real file for opens the
-- database by its path in the data directory: the completion of the
-- shell, which only reads, and the tests, whose directories have no
-- link.
realDatabaseFile :: Config -> FilePath
realDatabaseFile cfg = fromMaybe (databaseFile cfg) (configRealDatabase cfg)

-- | The real file of the database by the path that a message gives for
-- it, where the message must lead to the real file and not to a link:
-- the place that a damaged database is moved away from
-- ("Haskoin.Wallet.Database.Failure"). It is 'databaseFile' when that
-- path is the file itself, and 'realDatabaseFile' when it is a link to
-- a file elsewhere.
--
-- 'realDatabaseFile' alone would do, but it has every link of its path
-- followed, those of the directories too: for a data directory that is
-- itself a link, which is how a user moves it to another drive, a
-- message would name a path that the user never typed, in place of the
-- one in ~\/.hw. Both paths lead to one file then, so the one the user
-- knows is given.
--
-- A path that the system does not let hw look at is taken for no link.
databasePlace :: Config -> IO FilePath
databasePlace cfg = do
  linked <- either (const False) id <$> systemReason (isSymbolicLink (databaseFile cfg))
  return (if linked then realDatabaseFile cfg else databaseFile cfg)

-- | The real place of the database of a data directory: its path with
-- every link followed, those of the directories too. A database that is
-- not there yet has the real place of its directory, and its own name.
-- A link to nothing does not come here: it is refused first
-- ('checkDataFileLinks'), since nothing must be created at its target.
-- A path that the system does not let hw follow is a failure with its
-- reason.
resolveDatabase :: FilePath -> ExceptT Failure IO FilePath
resolveDatabase dir = orFail . first notFound =<< liftIO (systemReason (D.canonicalizePath database))
  where
    database = databaseFileIn dir
    notFound reason = "The database " <> database <> " could not be found: " <> reason

-- | The warning about a data directory that other users of the computer
-- may open, given its path and its mode, or none when the group and the
-- others have no permission at all, as with the mode 700 hw makes it
-- with ('privateDirectory'). hw does not change the mode of a directory
-- that is there: the user chose it, or made the directory for a link. So
-- it warns, at every command, and gives the command that makes the
-- directory private, on a line of its own to copy. The mode shows its
-- permission bits alone, in octal, as chmod takes them.
openDirectoryWarning :: FilePath -> FileMode -> [String]
openDirectoryWarning dir mode =
  [ "Other users of this computer can open the directory "
      <> dir
      <> " (mode "
      <> printf "%03o" (fromIntegral (mode .&. 0o777) :: Int)
      <> "), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\n  chmod 700 "
      <> shellWord dir
  | mode .&. 0o077 /= 0
  ]

-- | The warning about a data directory that other users may open
-- ('openDirectoryWarning'), from the mode of the directory it names: that
-- of its target, for a link. No warning when the mode cannot be read.
directoryModeWarning :: FilePath -> IO [String]
directoryModeWarning dir = either (const []) (openDirectoryWarning dir . fileMode) <$> systemReason (getFileStatus dir)

-- | The journal hw keeps for ledger when the configuration asks for it
-- ('configJournal'): portfolios.ledger in the data directory, next to the
-- database it is written from and named after it.
--
-- The path is fixed, and no key of the file moves it. The user includes
-- the file in a journal of their own, by its path, and a path that never
-- changes keeps that line right. It also keeps the file where hw alone
-- writes: hw replaces this file without asking, which it never does to a
-- file the user names.
journalFile :: Config -> FilePath
journalFile cfg = configDataDirectory cfg </> "portfolios.ledger"

{- The configuration -}

-- | The portfolio that a program names for one command, with --in-wallet
-- and --in-portfolio: the fingerprint of the master key of its wallet,
-- and its index in that wallet.
--
-- A person works in the active portfolio, which the database keeps and
-- switch changes. A program that runs hw, as a desktop application does,
-- cannot rely on it: a terminal may switch while the program has a form
-- open, and its next command would work in another portfolio. So the
-- program says where each command works, and hw then reads nothing of
-- the active portfolio ('Haskoin.Wallet.Database.Portfolio.workplace').
--
-- The wallet is named by its fingerprint and not by its index: an index
-- comes back after deletewallet with another master key behind it, and a
-- database never holds two wallets of one fingerprint.
data InPortfolio = InPortfolio
  { -- | The fingerprint of the master key of its wallet (--in-wallet)
    inPortfolioWallet :: !Fingerprint,
    -- | Its index in that wallet (--in-portfolio)
    inPortfolioIndex :: !Natural
  }
  deriving (Eq, Show)

-- | The settings of hw, and the data directory they were read from. Each
-- setting has a default, which the file shows in a comment and which a
-- key missing from the file keeps.
data Config = Config
  { -- | The data directory: ~\/.hw for hw. It holds the configuration
    -- file, the database and the directories of its copies, so every path
    -- hw works on comes from it. It is no key of the file, since the file
    -- is in it. 'readConfig' sets it to the directory it read the file
    -- from. A test sets a scratch directory of its own, which keeps it
    -- away from the wallet of the user. The defaults ('def') have the
    -- empty path, which is the current directory.
    configDataDirectory :: FilePath,
    -- | The real file of the database, once hw found it for a command
    -- ('initConfig'), or Nothing before that: see 'realDatabaseFile'. It
    -- is no key of the file. It is here because every connection to the
    -- database is opened from the configuration.
    configRealDatabase :: Maybe FilePath,
    -- | Whether the command line gave --no-pager: nothing then goes
    -- through the pager, a listing or a view shown before a question
    -- ("Haskoin.Wallet.Cli.Pager"). It is no key of the file either: the
    -- environment names the pager, and the option turns it off for one
    -- command. It is here because every command that shows a view
    -- before it asks has the configuration at hand.
    configNoPager :: Bool,
    -- | The portfolio the command line names with --in-wallet and
    -- --in-portfolio, for a command that a program runs, or Nothing for
    -- a command that works in the active portfolio (the type
    -- t'InPortfolio'). It is no key of the file: it is of one command.
    -- It is here as 'configNoPager' is, because every command that
    -- works in a portfolio has the configuration at hand.
    configInPortfolio :: Maybe InPortfolio,
    -- | What the key of each network of a portfolio says, in their order:
    -- whether hw shows the network, and the server it asks about its
    -- chain ('NetworkHost'). A network without a key is hidden. hw asks
    -- the address of a store as it is written, with a slash at its end or
    -- without one ('Haskoin.Wallet.Store.storeClient').
    configHosts :: [(AnyNetwork, NetworkHost)],
    -- | The gap of BIP44: how many unused addresses hw generates past the
    -- last used one of a chain, and looks at for payments on a sync
    configGap :: Natural,
    -- | How many requests the sync sends to a store at a time. The
    -- public store at api.haskoin.com refuses a second request while one
    -- is in flight (503 Service Temporarily Unavailable), so the default
    -- is one; a store of your own may allow more. It is one number for
    -- the stores of every network.
    configParallelRequests :: Natural,
    -- | The network of a command that needs one when --network is not
    -- given: btc unless the user chose another. A sweep that pays no
    -- portfolio does not take it: it needs its --network. sync and
    -- recover do not take it either: they go over every network shown.
    -- It is always a network hw shows: a file where it is hidden is
    -- refused ('checkDefaultShown').
    configDefaultNetwork :: AnyNetwork,
    -- | The type of account a command takes when --type is not given:
    -- bip44 unless the user chose another. receive gives out an address
    -- of that type, and a payment that spends coins of both types sends
    -- its change to an address of that type. The networks of Bitcoin Cash
    -- have BIP44 accounts alone, and take bip44 whatever this says
    -- ('Haskoin.Wallet.Database.Account.defaultKindOn').
    configDefaultType :: AccountKind,
    -- | The unit of the amounts when --unit is not given, for a user who
    -- counts in satoshis or in bits. It is the default of --unit, so it
    -- sets the unit of the amounts shown and of those typed without a
    -- unit. Splitting the two would make "1000" typed mean another amount
    -- than "1000" shown. JSON answers count satoshis whatever the unit, so
    -- a script that reads them is not affected. The key is one for every
    -- network: btc and bch both stand for the whole coin, which each
    -- network shows under its own name ('Haskoin.Wallet.Amounts.unitOn').
    configUnit :: AmountUnit,
    -- | The view of a listing when no --compact, --verbose or --tabular
    -- is given, for a user who always wants the same one. The option
    -- overrides it for one listing, and --compact brings back the compact
    -- view. It sets the screen alone. --json and --csv answer the same
    -- whatever it says, so a script that reads them is not affected. The
    -- commands that answer with one element keep their own view.
    configListingView :: View,
    -- | Whether a listing lists its rows in the reverse order when no
    -- --reverse or --no-reverse is given, for a user who always reads
    -- the oldest transaction first. It is off unless the user turns it
    -- on. The option overrides it for one listing, and --no-reverse
    -- brings back the usual order. Like the view, it sets the screen
    -- alone. --json and --csv keep the usual order whatever it says,
    -- unless --reverse is given, so a script that pages through a
    -- listing gets the same rows on every computer. portfolios has one
    -- order.
    configListingReverse :: Bool,
    -- | Whether hw keeps copies of the database. After each command that
    -- adds a wallet or a portfolio, hw copies the database to
    -- the auto-backups directory next to it, and keeps the recent ones
    -- and a thinning trail of older ones ("Haskoin.Wallet.Database.Backup"). It is
    -- on unless the user turns it off. Such a command changes what the
    -- mnemonics rebuild, so a copy then keeps every portfolio as it
    -- stands.
    --
    -- The key also covers the copy hw makes before it loses something:
    -- before deletewallet and deleteportfolio delete, and before
    -- restoredatabase replaces the database. That copy goes to the
    -- auto-backups directory too, with its labels, and no copy follows
    -- such a command ("Haskoin.Wallet.Commands"). A user who turned the
    -- copies off asked hw to write no copy by itself, so none is written
    -- then either.
    configAutoBackupDatabase :: Bool,
    -- | Whether hw keeps copies of the labels. After each command that
    -- can change what exportwallet writes, hw writes the whole export to a
    -- new file in the auto-backups directory next to the database, and keeps
    -- the recent ones and a thinning trail of older ones
    -- ("Haskoin.Wallet.Database.Backup"). It is on unless the user turns it off. A
    -- database lost with its computer then still leaves every label and
    -- description the user typed, in a file importwallet reads.
    configAutoBackupLabels :: Bool,
    -- | Whether hw keeps a journal of the transactions for the ledger
    -- command line tool, next to the database ('journalFile'), and writes
    -- it again after each command that changes it
    -- ("Haskoin.Wallet.Commands"). The user includes the file in a
    -- journal of their own, and it is then always up to date, with no
    -- export to run.
    --
    -- It is off unless the user turns it on. The file tells the whole
    -- history in plain text, and most users never run ledger. The offline
    -- computer has no history to write either.
    configJournal :: Bool,
    -- | The accounts of the journal that tags stand for, as in rent for
    -- @Expenses:Housing:Rent@: the table journal-accounts. The journal
    -- posts a payment with such a tag, or to a contact with such a tag,
    -- to the account of the tag, where it would post it to an unknown
    -- account ("Haskoin.Wallet.Config.JournalAccounts"). It gives no tag an
    -- account unless the user writes the table.
    --
    -- It counts for the journal of exportjournal and for the one hw
    -- keeps alike, so the two stay the same file. A tag of the table
    -- need not be a tag of the database. The file is read without the
    -- database, and a user may write the table before the first tag.
    configJournalAccounts :: TagAccounts
  }
  deriving (Eq, Show)

{- The settings of the file -}

-- | The version of the format of the configuration file that this hw
-- reads and writes
configVersion :: Integer
configVersion = 1

-- | The name of the key that holds the version of the file
versionKey :: Text
versionKey = "version"

-- | A setting of the configuration file, as the file hw writes shows it
-- to its user: in a comment, with what it is for, the values it takes
-- and its default.
--
-- The settings are listed once, here ('configSettings'). The file hw writes,
-- the keys hw knows and the values a refusal names all come from this
-- list and from the names the readers take. So the comments of the file
-- cannot name a value that hw refuses.
data Setting = Setting
  { -- | The key, as the file writes it
    settingKey :: Text,
    -- | What the setting is for, in sentences
    settingPurpose :: Text,
    -- | The values it takes, when they can be listed or said in a few
    -- words
    settingAccepted :: Maybe Text,
    -- | Its default, and how the file shows it
    settingDefault :: SettingDefault
  }

-- | The default of a setting, as the file hw writes shows it
data SettingDefault
  = -- | A value, which the file shows on a line that sets the key to it,
    -- as in @# unit = "btc"@
    DefaultValue Value
  | -- | A table without a line, for a setting that is a table. The file
    -- shows its header alone, as in @# [journal-accounts]@, and the user
    -- writes the lines below it. The text says what an empty table
    -- means, as in "no tag".
    DefaultEmptyTable Text
  | -- | A value for each network, for a setting that has a key for each
    -- of them. The key of the setting is then the start of those keys, as
    -- host is of host-btc ('networkKey'). The file says the default in
    -- the words given, then has a line for each network that sets its key
    -- to the value the file proposes for it. That value is not always the
    -- default: the line of a network proposes its public server, which
    -- hw asks only once the line is no longer a comment.
    ProposedOfNetwork Text (AnyNetwork -> Value)

-- | The key of a network for a setting that has one for each: the key of
-- the setting, a dash and the name of the network, as in host-btc
networkKey :: (NetworkRecord net) => Text -> net -> Text
networkKey stem net = stem <> "-" <> networkName net

-- | The keys the file takes for a setting: its key, or its key for each
-- network of a portfolio
settingKeys :: Setting -> [Text]
settingKeys setting = case settingDefault setting of
  ProposedOfNetwork _ _ -> networkKey (settingKey setting) <$> portfolioNetworks
  _ -> [settingKey setting]

-- | The settings of the file, in the order the file hw writes shows
-- them, each with the default of the configuration. The one setting that
-- is a table is the last of them, as TOML asks.
configSettings :: [Setting]
configSettings =
  [ Setting
      hostStem
      "The networks hw shows, and the haskoin-store server that hw asks about the chain of each: a key for each network. hw shows a network whose line names its server, \"local\" or \"offline\". A server is its full address: hw asks that address as it is, and adds nothing to it. A server sees the addresses hw asks it about, so hw asks none that no line here names. \"local\" names the indexer that hw runs on this computer, which hw startindexer starts, on every network but btctest and bchtest3. \"offline\" shows the network without a server, as on a computer that signs offline: sync leaves it alone. \"none\", or no line, hides the network: hw leaves it out of every answer, and no command can name it. hw setconfig --host NETWORK=URL sets one."
      (Just ("an address that starts with http:// or https://, " <> Text.pack (show localHostWord) <> ", " <> Text.pack (show offlineHostWord) <> " or " <> Text.pack (show noHostWord)))
      (ProposedOfNetwork ("none for every network: hw shows no network until a line here names one. The lines below are not defaults: those of " <> Text.pack (networksText publicNetworks) <> " propose the public server, which has these networks. hw asks it about a network only once the line of that network has no # before it.") (Toml.Text . hostText . maybe HiddenNetwork (ServedBy . ServerAt) . publicHost)),
    Setting
      defaultNetworkKey
      "The network of a command given no --network. It must be a network hw shows: its key above must not be \"none\". hw setconfig --network sets it."
      (Just (quotedNames networkNames))
      (DefaultValue (Toml.Text (networkName (configDefaultNetwork def)))),
    Setting
      defaultTypeKey
      "The type of address of a command given no --type. The networks of Bitcoin Cash take bip44 whatever it says. hw setconfig --type sets it."
      (Just (quotedNames kindNames))
      (DefaultValue (Toml.Text (kindName (configDefaultType def)))),
    Setting
      unitKey
      "The unit of the amounts of a command given no --unit: of the amounts shown, and of those typed without a unit. btc and bch both stand for whole coins, which show as btc on Bitcoin and as bch on Bitcoin Cash. A bit is 100 satoshis. hw setconfig --unit sets it."
      (Just (quotedNames unitNames))
      (DefaultValue (Toml.Text (unitName (configUnit def)))),
    Setting
      listingViewKey
      "The view of a listing given no --compact, --verbose or --tabular. hw setconfig with one of these options sets it."
      (Just (quotedNames viewNames))
      (DefaultValue (Toml.Text (viewName (configListingView def)))),
    Setting
      listingReverseKey
      "Whether a listing given no --reverse or --no-reverse lists its rows in the reverse order on the screen: the oldest transaction first, for instance. --json and --csv keep the usual order. hw setconfig --reverse and --no-reverse set it."
      (Just trueOrFalse)
      (DefaultValue (Toml.Bool (configListingReverse def))),
    Setting
      gapKey
      "How many unused addresses in a row receive gives out and sync looks at, in each account."
      (Just (wholeNumberUpTo mostGap))
      (DefaultValue (Toml.Integer (toInteger (configGap def)))),
    Setting
      parallelRequestsKey
      "How many requests go to a server at once. The public server takes one at a time, so keep it at 1 unless every server is a haskoin-store of your own."
      (Just (wholeNumberUpTo mostParallelRequests))
      (DefaultValue (Toml.Integer (toInteger (configParallelRequests def)))),
    Setting
      autoBackupDatabaseKey
      "Whether hw copies the database into auto-backups after each command that adds a wallet or a portfolio. It also covers the backup hw makes there before deletewallet, deleteportfolio and restoredatabase."
      (Just trueOrFalse)
      (DefaultValue (Toml.Bool (configAutoBackupDatabase def))),
    Setting
      autoBackupLabelsKey
      "Whether hw copies the labels into auto-backups after each command that changes them."
      (Just trueOrFalse)
      (DefaultValue (Toml.Bool (configAutoBackupLabels def))),
    Setting
      journalKey
      "Whether hw keeps a journal of the transactions for ledger, the accounting tool, in portfolios.ledger next to the database, and writes it again after each command that changes it. hw setconfig --journal and --no-journal set it."
      (Just trueOrFalse)
      (DefaultValue (Toml.Bool (configJournal def))),
    -- The table comes last. Every line below its header belongs to it,
    -- so a setting shown after it would be set inside the table.
    Setting
      journalAccountsKey
      "The accounts your tags stand for in the journal for ledger. To give a tag an account, remove the # before [journal-accounts] below, and write a line for the tag under it. hw does not read a line under a header that is still a comment. A payment with the tag, or to a contact with the tag, is then posted to that account, where it would go to Expenses:Unknown or Income:Unknown. Keep this table the last setting of the file: every line below its header belongs to it."
      (Just "lines such as rent = \"Expenses:Housing:Rent\"")
      (DefaultEmptyTable "no tag")
  ]

-- | The values of a count with its largest one, as the file hw writes and
-- the refusals say them
wholeNumberUpTo :: Natural -> Text
wholeNumberUpTo most = "a whole number from 1 to " <> cs (show most)

-- | The values of a switch, as the file hw writes them
trueOrFalse :: Text
trueOrFalse = "true, false"

-- | The largest gap the file takes. A sync asks the store about this many
-- addresses of each chain of each account, every time, and receive gives
-- out as many in a row: a thousand is fifty times the gap of BIP44, and
-- as far as hw generates on its own ('Haskoin.Wallet.Database.Address.scanLimit').
-- A gap in the billions is a sync that never ends, with no word.
mostGap :: Natural
mostGap = 1000

-- | The most requests at a time the file takes. A store of one's own
-- serves a few dozen at once at best, so a hundred leaves room, and a
-- larger number can only be a mistake.
mostParallelRequests :: Natural
mostParallelRequests = 100

-- | The names the file takes for a network, in the order of the networks
-- of a portfolio
networkNames :: [Text]
networkNames = networkName <$> portfolioNetworks

-- | The name of a network, as the file writes it
networkName :: (NetworkRecord net) => net -> Text
networkName net = cs net.name

-- | The names the file writes for a unit. It reads the plurals bits and
-- sats too, as --unit does.
unitNames :: [Text]
unitNames = unitName <$> [UnitBitcoin, UnitBitcoinCash, UnitBit, UnitSatoshi]

-- | Names as the file takes them, each in quotes: "btc", "bch", "bit",
-- "sat"
quotedNames :: [Text] -> Text
quotedNames names = Text.intercalate ", " [Text.pack (show name) | name <- names]

-- | The keys of the configuration file hw knows: its version and its
-- settings
knownKeys :: [Text]
knownKeys = versionKey : concatMap settingKeys configSettings

{- The file hw writes -}

-- | The configuration file of a data directory that has none, before the
-- setup sets in it what the user chose ('newConfigFileWith').
--
-- It sets its version and nothing else. Every setting is in it as a
-- comment: what it is for, the values it takes, its default, and a line
-- that sets it to that default, ready to change. The setting that is a
-- table has the header of the table for that line. A user who opens the
-- file then sees every setting there is, and hw still takes each default
-- from its own code, not from the file. The module header says why.
--
-- The servers are the one setting whose lines are not all defaults. No
-- network has a server by default, and the line of a network that the
-- public server has proposes its address ('publicHost'). The comment
-- above those lines says so, since a user could take a proposed line
-- for what hw does already.
--
-- setconfig adds the line of a setting below the comment that shows it
-- ('Haskoin.Wallet.Config.TomlEdit.setTomlKey').
newConfigFile :: Text
newConfigFile = Text.unlines (opening <> concatMap shown configSettings)
  where
    opening =
      commentLines "The settings of hw."
        <> ["#"]
        <> commentLines "A line that starts with # is a comment. Each setting is written below as a comment, with its default. hw takes the default of a setting until you set it. To set one, remove the # before its line and change its value, or add a line of your own. hw setconfig asks about each setting but the table at the end, and writes your answers. It keeps your comments."
        <> [""]
        <> commentLines "The version of the format of this file. Leave it as it is."
        <> [tomlLine versionKey (Toml.Integer configVersion)]
    shown setting =
      [""]
        <> commentLines (settingPurpose setting)
        <> maybe [] (commentLines . ("Accepted: " <>)) (settingAccepted setting)
        <> case settingDefault setting of
          DefaultValue value ->
            commentLines ("Default: " <> tomlValue value)
              <> ["# " <> tomlLine (settingKey setting) value]
          DefaultEmptyTable meaning ->
            commentLines ("Default: " <> meaning)
              <> ["# [" <> settingKey setting <> "]"]
          ProposedOfNetwork meaning valueOn ->
            commentLines ("Default: " <> meaning)
              <> ["# " <> tomlLine (networkKey (settingKey setting) net) (valueOn net) | net <- portfolioNetworks]

-- | The lines of a comment that says a text, each within 78 columns: the
-- words of the text, as many on a line as fit
commentLines :: Text -> [Text]
commentLines text = ("# " <>) <$> filled (Text.words text)
  where
    filled [] = []
    filled (word : others) =
      let (line, left) = fill word others in line : filled left
    fill line (word : others)
      | Text.length line + 1 + Text.length word <= 76 = fill (line <> " " <> word) others
    fill line left = (line, left)

{- Reading the text of the file -}

-- | The configuration of the text of a configuration file, as hw runs on
-- it: the one 'configOfText' reads, refused when it shows no network
-- ('checkNetworksShown') or hides its default network
-- ('checkDefaultShown'). These two refusals are about several keys
-- together, and come once every key is read.
configOfFile :: Text -> Either String (Config, [Text])
configOfFile text = do
  readKeys@(cfg, _) <- configOfText text
  keys <- tomlKeys <$> readToml text
  checkNetworksShown cfg
  -- The refusal of a hidden default network is about two keys. It gives
  -- the line of the first of them the file has.
  let lineOfKey name = posLine . fst <$> Map.lookup name keys
      lineOfDefault = fromMaybe 1 (lineOfKey defaultNetworkKey <|> lineOfKey (hostKey (configDefaultNetwork cfg)))
  first (atLine lineOfDefault) (checkDefaultShown (`Map.member` keys) cfg)
  return readKeys

-- | The configuration the text of a configuration file gives, with the
-- keys of the text hw does not know. Or why the text is refused, with the
-- line it is refused at, as in "at line 12: the key ...". Each key is read
-- alone: 'configOfFile' then checks them together.
--
-- A key the text does not have takes its default. The data directory is
-- no key: 'readConfig' sets it.
--
-- The version is checked first. A file of a later version is not read
-- any further, since its keys may mean something else.
configOfText :: Text -> Either String (Config, [Text])
configOfText text = do
  keys <- tomlKeys <$> readToml text
  let key name field reader = maybe (Right (field def)) (valueOf name reader) (Map.lookup name keys)
  _ <- maybe (Right ()) (valueOf versionKey versionRead) (Map.lookup versionKey keys)
  hosts <- mapM (\net -> (,) net <$> key (hostKey net) (`hostOf` net) (hostRead net)) portfolioNetworks
  cfg <-
    Config (configDataDirectory def) (configRealDatabase def) (configNoPager def) (configInPortfolio def) hosts
      <$> key gapKey configGap (countUpTo mostGap)
      <*> key parallelRequestsKey configParallelRequests (countUpTo mostParallelRequests)
      <*> key defaultNetworkKey configDefaultNetwork networkRead
      <*> key defaultTypeKey configDefaultType (nameRead "a type of address" kindNames kindNamed)
      <*> key unitKey configUnit (nameRead "a unit" unitNames readUnit)
      <*> key listingViewKey configListingView (nameRead "a view" viewNames readView)
      <*> key listingReverseKey configListingReverse switchRead
      <*> key autoBackupDatabaseKey configAutoBackupDatabase switchRead
      <*> key autoBackupLabelsKey configAutoBackupLabels switchRead
      <*> key journalKey configJournal switchRead
      <*> maybe (Right (configJournalAccounts def)) (journalAccountsRead . snd) (Map.lookup journalAccountsKey keys)
  return (cfg, [name | name <- Map.keys keys, name `notElem` knownKeys])
  where
    -- The value of a key as its reader takes it, or the refusal of the
    -- reader, which ends a sentence that starts with the key
    valueOf name reader (_, value) =
      first (\refusal -> atLine (posLine (valueAnn value)) ("the key " <> show name <> " " <> refusal)) (reader value)

-- | What reads the value of a key, or refuses it with the end of a
-- sentence that starts with the key, as in "must be a unit: ..."
type ValueReader a = Value' Position -> Either String a

-- | The version of the file: 1, the one this hw reads. A higher one is
-- the format of a later hw.
versionRead :: ValueReader ()
versionRead value = case value of
  Integer' _ version
    | version == configVersion -> Right ()
    | version > configVersion ->
        Left ("is " <> show version <> ", the format of a later hw. This hw reads version " <> show configVersion <> ".")
  _ -> Left ("must be " <> show configVersion)

-- | The key of a network: the address of its server, or one of the words
-- for the indexer of hw, for no server and for a hidden network
-- ('hostOfText'). An address hw could send no request to is refused
-- here, with its line, rather than at the next sync, and so is the
-- indexer on a network it does not run on ('localRefusal'). An address
-- that holds a user or a password gets a reason of its own
-- ('userRefusal'): it does start with http:\/\/ or https:\/\/.
hostRead :: (NetworkRecord net) => net -> ValueReader NetworkHost
hostRead net value = case value of
  Text' _ written
    | holdsUser written -> Left userRefusal
    | Just host <- hostOfText written -> maybe (Right host) (Left . ("is " <>) . (show localHostWord <>) . (", but " <>)) (localRefusal net host)
  _ -> Left ("must be the address of a server, which starts with http:// or https://, " <> localWords <> show offlineHostWord <> " to show the network without a server, or " <> show noHostWord <> " to hide it")
  where
    localWords
      | runsIndexer net = show localHostWord <> " for the indexer of hw, "
      | otherwise = ""

-- | A count from one to the largest the key takes. It cannot be zero: a
-- gap of zero would refuse every new address, and zero requests at a time
-- would send none. Nor can it be past any use ('mostGap',
-- 'mostParallelRequests').
countUpTo :: Natural -> ValueReader Natural
countUpTo most value = case value of
  Integer' _ number | Just count <- countWithin most number -> Right count
  _ -> Left ("must be " <> cs (wholeNumberUpTo most))

-- | A whole number as a count from one to the largest given, or Nothing
-- when it is outside. The file and the questions of setconfig take the
-- same counts by it.
countWithin :: Natural -> Integer -> Maybe Natural
countWithin most number
  | number >= 1 && number <= toInteger most = Just (fromInteger number)
  | otherwise = Nothing

-- | A switch, on or off
switchRead :: ValueReader Bool
switchRead value = case value of
  Bool' _ switch -> Right switch
  _ -> Left "must be true or false"

-- | One of a few names, such as a unit. The refusal lists the names the
-- file writes, in quotes, as they are typed.
nameRead :: String -> [Text] -> (Text -> Maybe a) -> ValueReader a
nameRead what names readName value = case value of
  Text' _ name | Just known <- readName name -> Right known
  _ -> Left ("must be " <> what <> ": " <> cs (quotedNames names))

-- | The default network, by its name
networkRead :: ValueReader AnyNetwork
networkRead = nameRead "a network" networkNames (networkNamed . cs)

-- | The accounts the table journal-accounts gives to tags, or why the
-- table is refused, with the line it is refused at. It is told apart
-- from the other readers, which give the line of their key: a table has
-- many lines, and the refusal gives the one that is wrong.
--
-- A key of the table is a tag, read as a command reads one: capital
-- letters are taken as small ones ('readTag'). Two keys that are then
-- one tag are refused, at the line of the second, since the file would
-- give that tag two accounts. A word that cannot be a tag is refused,
-- rather than left aside with a warning. It would never file a payment,
-- and the user would wonder why.
--
-- A key of the table that is the name of a setting of hw is refused too
-- ('knownKeys'). In TOML, a line below the header of a table belongs to
-- the table. A user who adds @unit = "sat"@ at the end of the file,
-- below the table, would otherwise give a tag named unit the account
-- sat, and keep the unit they meant to change, without a word. The
-- price is that a tag named as a setting, such as host, cannot have an
-- account.
--
-- The value of a key is the name of an account, which must be one the
-- journal can write ('readAccountName').
--
-- TOML writes a table in three ways: under a header, inside braces, or
-- as keys with a dot. They read as the same table here.
journalAccountsRead :: Value' Position -> Either String TagAccounts
journalAccountsRead value = case value of
  Table' _ (MkTable entries) -> foldM filed Map.empty (sortOn lineOf (Map.toAscList entries))
  _ ->
    refusedAt (valueAnn value) $
      "the key " <> table <> " must be a table of tags, each with an account of the journal, as in " <> example
  where
    table = show journalAccountsKey
    example = "rent = \"Expenses:Housing:Rent\""
    refusedAt :: Position -> String -> Either String a
    refusedAt place problem = Left (atLine (posLine place) problem)
    -- A word of the file in double quotes, as the file writes it
    quoted :: Text -> String
    quoted text = "\"" <> cs text <> "\""
    -- The lines are read from the top of the file down, so that a
    -- refusal about two lines is at the second
    lineOf :: (Text, (Position, Value' Position)) -> Int
    lineOf (_, (place, _)) = posIndex place
    -- The table so far, with the account of one more line of the file
    filed :: Map Tag Text -> (Text, (Position, Value' Position)) -> Either String (Map Tag Text)
    filed accounts (word, (place, written)) = do
      when (word `elem` knownKeys) $ refusedAt place (aSetting word)
      tag <- either (const (refusedAt place (noTag word))) Right (readTag word)
      when (tag `Map.member` accounts) $
        refusedAt place ("the key " <> table <> " gives the tag " <> cs (tagText tag) <> " an account twice")
      account <- case written of
        Text' at name -> either (refusedAt at . noAccount word name) Right (readAccountName name)
        _ -> refusedAt (valueAnn written) ("the tag " <> quoted word <> " of " <> table <> " must have an account of the journal, in quotes, as in " <> example)
      return (Map.insert tag account accounts)
    noTag :: Text -> String
    noTag word =
      "the key "
        <> table
        <> " has a line for "
        <> quoted word
        <> ", which is no tag. A tag is made of the letters a to z, digits, - and _, starts with a letter or a digit, and has "
        <> show tagMaxLength
        <> " characters at most."
    aSetting :: Text -> String
    aSetting word =
      "the key "
        <> table
        <> " has a line for "
        <> quoted word
        <> ", which is a setting of hw and cannot have an account. If you meant the setting, move the line above the header ["
        <> cs journalAccountsKey
        <> "]: every line below a header belongs to its table."
    noAccount :: Text -> Text -> String -> String
    noAccount word name reason =
      "the tag " <> quoted word <> " of " <> table <> " has " <> quoted name <> ", which is no account of a journal: " <> reason

-- | Refuse a configuration that shows no network, as the one of an empty
-- file: no key names a server, the indexer of hw or offline. hw would
-- show nothing, and refuse every --network. The refusal gives a line to
-- add. It shows btc offline: the line tells no server the addresses of
-- the wallet, and a command that needs a server then says how to set
-- one ('noServer').
checkNetworksShown :: Config -> Either String ()
checkNetworksShown cfg
  | null (shownNetworks cfg) =
      Left $
        "since it shows no network: no key such as "
          <> show (hostKey btc)
          <> " names a server, "
          <> show localHostWord
          <> " or "
          <> show offlineHostWord
          <> ". Add a line for each network you work with, as in:\n  "
          <> cs (tomlLine (hostKey btc) (Toml.Text offlineHostWord))
  | otherwise = Right ()

-- | Refuse a configuration whose default network is hidden. A command
-- without --network works on the default network, so it would work on a
-- network hw shows nothing of. The refusal names both ways out. It comes
-- after 'checkNetworksShown', so some network is shown.
--
-- The first argument says which keys the file has. When it has no key
-- default-network, the default network is the default of the key, and
-- the refusal says so. The key of the network is either missing or
-- none, and the refusal says which.
checkDefaultShown :: (Text -> Bool) -> Config -> Either String ()
checkDefaultShown inFile cfg
  | isShown cfg net = Right ()
  | otherwise =
      Left $
        fault
          <> ", since "
          <> hiddenBy
          <> ". Set "
          <> show key
          <> " to "
          <> showingValues net
          <> ", or set \"default-network\" to "
          <> intercalate " or " (show . (.name) <$> shownNetworks cfg)
  where
    net = configDefaultNetwork cfg
    key = hostKey net
    fault
      | inFile defaultNetworkKey = "the key \"default-network\" names " <> net.name <> ", which is hidden"
      | otherwise = net.name <> ", the default network when the key \"default-network\" is not set, is hidden"
    hiddenBy
      | inFile key = "the key " <> show key <> " is " <> show noHostWord
      | otherwise = "the file has no key " <> show key

instance Default Config where
  def =
    Config
      { configDataDirectory = "",
        configRealDatabase = Nothing,
        configNoPager = False,
        configInPortfolio = Nothing,
        configHosts = [(net, HiddenNetwork) | net <- portfolioNetworks],
        configGap = 20,
        configParallelRequests = 1,
        configDefaultNetwork = AnyNetwork btc,
        configDefaultType = Bip44,
        configUnit = UnitBitcoin,
        configListingView = Compact,
        configListingReverse = False,
        configAutoBackupDatabase = True,
        configAutoBackupLabels = True,
        configJournal = False,
        configJournalAccounts = noTagAccounts
      }

-- | The network of a command that needs one: the one --network names, or
-- the default network of the configuration
commandNetwork :: Config -> Maybe AnyNetwork -> AnyNetwork
commandNetwork cfg = fromMaybe (configDefaultNetwork cfg)

-- | The unit of the amounts of a command: the one --unit names, or the
-- unit of the configuration. The choice keeps which of the two it is: a
-- command that reads amounts holds the first alone against its network
-- ('Haskoin.Wallet.Amounts.paymentUnit').
commandUnit :: Config -> Maybe AmountUnit -> UnitChoice
commandUnit cfg = maybe (DefaultUnit (configUnit cfg)) AskedUnit

{- The server of each network -}

-- | The server of a network, as the configuration names it: a store at
-- an address, or the indexer of hw
data Server
  = -- | The indexer that hw runs on this computer, at the address of its
    -- network ("Haskoin.Wallet.Indexer.Address"): the word local
    LocalIndexer
  | -- | A haskoin-store at the address the user gave
    ServerAt !Text
  deriving (Eq, Show)

-- | What the key of a network says: whether hw shows the network, and
-- the server it asks about its chain. One key says both, so that a user
-- sets one thing to work on a network, and a network hw asks no server
-- about can still be shown (the module header says why).
data NetworkHost
  = -- | The word none, or no key: hw hides the network, and asks no
    -- server about it
    HiddenNetwork
  | -- | The word offline: hw shows the network, and asks no server about
    -- it, as on a computer that signs offline
    OfflineNetwork
  | -- | hw shows the network, and asks this server about it
    ServedBy !Server
  deriving (Eq, Show)

-- | What the key of a network says in the configuration
hostOf :: (NetworkRecord net) => Config -> net -> NetworkHost
hostOf cfg net = maybe HiddenNetwork snd (find ((== net.name) . (.name) . fst) (configHosts cfg))

-- | The server hw asks about a network, or Nothing when the network has
-- none: a network hidden or offline
networkServer :: (NetworkRecord net) => Config -> net -> Maybe Server
networkServer cfg net = case hostOf cfg net of
  ServedBy server -> Just server
  _ -> Nothing

-- | The address hw asks about a network, or Nothing when the network has
-- no server. The indexer of hw is asked at the address of its network.
networkHost :: (NetworkRecord net) => Config -> net -> Maybe Text
networkHost cfg net = serverAddress net =<< networkServer cfg net

-- | The address of a server of a network. The indexer of hw has none on
-- a network it does not run on, which no configuration names it for
-- ('localRefusal').
serverAddress :: (NetworkRecord net) => net -> Server -> Maybe Text
serverAddress net server = case server of
  LocalIndexer -> indexerAddress net
  ServerAt address -> Just address

-- | Whether hw may ask the server of the first network about addresses of
-- the second: that server is the indexer of hw, which tells no one off
-- this computer, or the user chose it for the second network too
-- ('sameServer'), so it learns nothing that it does not learn there.
-- Any other server is no party the user chose for the second network.
-- recover asks the server of bch about the bip44 accounts of Bitcoin
-- only when this holds, or when the user asks for it
-- ('Haskoin.Wallet.Sync.recoverForeignKinds').
mayLearnAddressesOf :: (NetworkRecord asked, NetworkRecord other) => Config -> asked -> other -> Bool
mayLearnAddressesOf cfg asked other = case (networkServer cfg asked, networkServer cfg other) of
  (Just LocalIndexer, _) -> True
  (Just (ServerAt address), Just (ServerAt otherAddress)) -> sameServer address otherAddress
  _ -> False

-- | Whether two addresses are those of one server, as far as a connection
-- goes: the same scheme, the same name and the same port, as the client
-- of the store reads them (http-client's parseRequest, which warpy
-- calls). The path does not count: https:\/\/api.haskoin.com\/btc\/ and
-- https:\/\/api.haskoin.com\/bch\/ are one server. A port left out is the
-- port of the scheme, 80 or 443. The name counts without the case of its
-- ASCII letters, as DNS reads it.
--
-- Where it cannot tell, it says two servers: two names are two servers,
-- though they may lead to one computer, as localhost and 127.0.0.1 do,
-- and an address that the client cannot read is the same server as no
-- other. Two stores at one server fail the same way when it cannot be
-- reached ('Haskoin.Wallet.Store.servedNetworks'), and one server learns
-- the addresses of both ('mayLearnAddressesOf').
sameServer :: Text -> Text -> Bool
sameServer one other = maybe False (\place -> Just place == placeOf other) (placeOf one)
  where
    placeOf address = do
      request <- HTTP.parseRequest (Text.unpack address)
      return (HTTP.secure request, BS8.map asciiLower (HTTP.host request), HTTP.port request)
    asciiLower c = if isAsciiUpper c then toLower c else c

-- | The configuration, with the key of a network set
withNetworkHost :: (NetworkRecord net) => net -> NetworkHost -> Config -> Config
withNetworkHost net host cfg =
  cfg {configHosts = [(other, if other.name == net.name then host else held) | (other, held) <- configHosts cfg]}

-- | The networks the public server has. It is a private project: it may
-- drop a test network, or stop, and a later hw then changes this list.
publicNetworks :: [AnyNetwork]
publicNetworks = [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTest4, AnyNetwork bchTest4]

-- | The address of the public server of a network, or Nothing for a
-- network the public server does not have. It is no default: a network
-- has no server until the file names one. It is what the setup proposes
-- for a network the user chose, and what the commented line of the
-- network proposes in the file hw writes.
publicHost :: (NetworkRecord net) => net -> Maybe Text
publicHost net
  | net.name `elem` ((.name) <$> publicNetworks) = Just ("https://api.haskoin.com/" <> networkName net <> "/")
  | otherwise = Nothing

-- | The word that hides a network, in the file, after --host and in the
-- answers
noHostWord :: Text
noHostWord = "none"

-- | The word that shows a network without a server, in the file, after
-- --host and in the answers
offlineHostWord :: Text
offlineHostWord = "offline"

-- | The word that stands for the indexer hw runs on this computer, in the
-- file, after --host and in the answers
localHostWord :: Text
localHostWord = "local"

-- | The key of a network as the file writes it and as the answers show
-- it: the address of its server, or the word for the indexer of hw, for
-- no server or for a hidden network
hostText :: NetworkHost -> Text
hostText host = case host of
  HiddenNetwork -> noHostWord
  OfflineNetwork -> offlineHostWord
  ServedBy LocalIndexer -> localHostWord
  ServedBy (ServerAt address) -> address

-- | What a text says of a network: an address, the word for the indexer
-- of hw ('localHostWord'), the word for no server ('offlineHostWord'),
-- the word for a hidden network ('noHostWord'), each word in capitals
-- too, or Nothing when the text is none of these. An address is a web
-- address: it starts with http:\/\/ or https:\/\/ and goes on after that.
-- hw can send a request to no other address, so a name alone, as in
-- localhost:3000, is not one.
--
-- An address has no space and no control character, as no address of a
-- server has: a line break of the configuration would start a line of
-- its own in each message that names the store. Nor does it hold a user
-- or a password ('holdsUser'). The file, the option --host and the
-- questions of setconfig all read a key this way.
hostOfText :: Text -> Maybe NetworkHost
hostOfText written
  | Text.toLower written == noHostWord = Just HiddenNetwork
  | Text.toLower written == offlineHostWord = Just OfflineNetwork
  | Text.toLower written == localHostWord = Just (ServedBy LocalIndexer)
  | Text.any (\c -> isSpace c || isControl c) written || holdsUser written = Nothing
  | any (\scheme -> scheme `Text.isPrefixOf` written && written /= scheme) ["http://", "https://"] = Just (ServedBy (ServerAt written))
  | otherwise = Nothing

-- | Whether a web address holds a user or a password, as
-- http:\/\/alice:secret\@store.example\/ does: an \@ in the part between
-- the scheme and the first \/, ? or #, which RFC 3986 (3.2) calls its
-- authority, where nothing else may hold one. An \@ of the path or of the
-- parameters is no user.
--
-- hw sends no user and no password to a server: a haskoin-store asks for
-- none. So it refuses such an address ('hostOfText') rather than show a
-- password that it does not use in each message that names the store.
holdsUser :: Text -> Bool
holdsUser written = case mapMaybe (`Text.stripPrefix` written) ["http://", "https://"] of
  afterScheme : _ -> Text.any (== '@') (Text.takeWhile (`notElem` ['/', '?', '#']) afterScheme)
  [] -> False

-- | Why an address that holds a user or a password ('holdsUser') is
-- refused, after the words that name it, as in "the key host-btc".
-- The refusal does not show the address, so that it shows no password.
userRefusal :: String
userRefusal = "holds a user or a password, which hw does not send to a server"

-- | Why a value cannot be the key of a network, or Nothing when it can:
-- the indexer of hw does not run on the networks of testnet3, which no
-- node of haskoin-indexer serves. The file, --host and the questions of
-- setconfig refuse it there, so that no configuration names a server
-- that hw cannot ask. The sentence follows the word refused.
localRefusal :: (NetworkRecord net) => net -> NetworkHost -> Maybe String
localRefusal net host = case host of
  ServedBy LocalIndexer
    | not (runsIndexer net) ->
        Just ("the indexer of hw does not run on " <> net.name <> ". It runs on " <> networksText indexerNetworks <> ".")
  _ -> Nothing

-- | The values of the key of a network that show it, as a sentence of a
-- refusal names them: local where the indexer of hw runs
showingValues :: (NetworkRecord net) => net -> String
showingValues net
  | runsIndexer net = "a server, " <> show localHostWord <> " or " <> show offlineHostWord
  | otherwise = "a server or " <> show offlineHostWord

-- | The command that sets the server of a network, as a refusal gives it
-- to the user to complete and run: a line of its own, which the screen
-- keeps whole ('Haskoin.Wallet.Cli.Wrap.wrapText')
setHostCommand :: (NetworkRecord net) => net -> String
setHostCommand net = "\n  hw setconfig --host " <> net.name <> "=URL"

-- | The refusal of a command that needs the chain of a network without a
-- server, with the command that sets one
noServer :: (NetworkRecord net) => net -> String
noServer net =
  "The network " <> net.name <> " has no server to ask about its chain. To set one, give the address of a haskoin-store of " <> net.name <> ":" <> setHostCommand net

{- The networks hw shows -}

-- | Whether hw shows the network: its key names a server, the indexer of
-- hw or offline
isShown :: (NetworkRecord net) => Config -> net -> Bool
isShown cfg net = hostOf cfg net /= HiddenNetwork

-- | The networks hw shows, in the order of the networks of a portfolio
shownNetworks :: Config -> [AnyNetwork]
shownNetworks cfg = filter (isShown cfg) portfolioNetworks

-- | Those of the elements that are on a network hw shows, given the
-- network of each. Every answer goes through this, and so does every
-- search for what the user names: a hidden network then never comes up
-- as a candidate, and never has to be told apart with --network.
onShownNetworks :: (NetworkRecord net) => Config -> (a -> net) -> [a] -> [a]
onShownNetworks cfg networkOf = filter (isShown cfg . networkOf)

-- | The networks given, each once, in the order of the networks of a
-- portfolio, whatever the order they were found in. Every network hw
-- reads by its name is one of a portfolio ('networkNamed').
inPortfolioOrder :: [AnyNetwork] -> [AnyNetwork]
inPortfolioOrder networks = [net | net <- portfolioNetworks, net `elem` networks]

-- | How to show a hidden network, as a refusal says it after "To show
-- it": what to give in place of URL, then the command that sets its key,
-- on a line of its own ('setHostCommand')
showNetworkHow :: (NetworkRecord net) => net -> String
showNetworkHow net = hostValuesSentence net <> setHostCommand net

-- | What to give the command that sets the key of a network in place of
-- URL to show the network, as a refusal says it before the command
hostValuesSentence :: (NetworkRecord net) => net -> String
hostValuesSentence net =
  "run this command, with the address of its haskoin-store for URL, "
    <> localWords
    <> "or "
    <> cs offlineHostWord
    <> " to work on it without a server:"
  where
    localWords
      | runsIndexer net = cs localHostWord <> " for the indexer of hw, "
      | otherwise = ""

-- | The refusal of a --network that names a hidden network. It says which
-- networks hw shows, and how to show this one too. hw does not show the
-- network for the one command instead. A user who hid a network asked
-- not to see it, and a typo such as btctest for btc would otherwise work
-- on a network the user does not watch.
hiddenNetworkRefusal :: (NetworkRecord net) => Config -> net -> String
hiddenNetworkRefusal cfg net =
  "The network "
    <> net.name
    <> " is hidden. hw shows "
    <> networksText (shownNetworks cfg)
    <> ". To show "
    <> net.name
    <> " too, "
    <> showNetworkHow net

-- | The refusal of what the user named, an address or a transaction for
-- instance, that the wallet has on hidden networks alone. Saying that the
-- wallet does not have it would be untrue, and showing it would show a
-- hidden network. So the refusal names the networks, and says how to show
-- the first of them. The first text says what was named, as in "The
-- address tb1q...".
onHiddenNetworks :: String -> [AnyNetwork] -> String
onHiddenNetworks what networks = case inPortfolioOrder networks of
  [] -> what <> " is on a hidden network"
  [only] -> what <> " is on " <> only.name <> ", which is hidden. To show " <> only.name <> ", " <> showNetworkHow only
  several@(lowest : _) ->
    what
      <> " is on "
      <> networksText several
      <> ", which are hidden. To show one of them, such as "
      <> lowest.name
      <> ", "
      <> showNetworkHow lowest

-- | The networks of a text, as a sentence names them: "btc", "btc and
-- bch", "btc, bch and btctest"
networksText :: (NetworkRecord net) => [net] -> String
networksText networks = case reverse ((.name) <$> networks) of
  [] -> ""
  [only] -> only
  final : others -> intercalate ", " (reverse others) <> " and " <> final

{- Reading the file -}

-- | The configuration of a data directory, with the warnings to show the
-- user: the keys of the file hw does not know, which it leaves aside. The
-- configuration works on that directory ('configDataDirectory').
--
-- A directory without a configuration file is refused, with the way to
-- set hw up ('notSetUp'). hw does not write a file of defaults by itself
-- there. The setup asks the user which networks to show and where the
-- commands work, and a file written without a word would skip these
-- questions for good ("Haskoin.Wallet.Cli.Setup"). Nothing is created:
-- the directory may not even be there.
--
-- The two refusals have a reason each, since a program that runs hw does
-- two things: it sends the user to the setup when there is no file
-- ('NotSetUp'), and never when there is one that hw cannot read or
-- refuses ('InvalidConfig'), which a setup would not repair. A file that
-- hw cannot look for is of the second kind ('configPresence').
readConfig :: FilePath -> ExceptT Failure IO (Config, [String])
readConfig dir = do
  let file = configFile dir
      invalid = liftEither . first (failureBecause InvalidConfig)
  presence <- liftIO $ configPresence dir
  case presence of
    NoConfigFile -> failBecause NotSetUp (notSetUp file)
    ConfigOutOfReach refusal -> failBecause InvalidConfig refusal
    ConfigFileThere -> return ()
  text <- invalid =<< liftIO (readConfigText file)
  (cfg, unknown) <- invalid $ first (configNotRead file) (configOfFile text)
  return (cfg {configDataDirectory = dir}, unknownKeysWarning file text unknown)

-- | The text of a configuration file, without the byte order mark of
-- UTF-8 that an editor may write first. No one sees the mark, and TOML
-- takes it for a character out of place at line 1, column 1. A file
-- that setconfig changes is written back without it.
readConfigText :: FilePath -> IO (Either String Text)
readConfigText file = fmap withoutByteOrderMark <$> readTextFile file

-- | The refusal of a configuration file that does not read, with where
-- and why, as in "... could not be read, at line 12: the key ..."
configNotRead :: FilePath -> String -> String
configNotRead file problem = "The configuration file " <> file <> " could not be read, " <> problem

-- | The warnings about the keys of the file hw does not know, given the
-- text of the file and those keys. Such a key is most often mistyped,
-- and its setting would otherwise keep its default without a word. A
-- table of the file is such a key too, unless it is journal-accounts,
-- the one table hw reads.
--
-- The keys under a header [journal-accounts] that is still a comment
-- have a warning of their own ('underCommentedTable'). The file hw
-- writes shows that header as a comment, and a user who writes a line
-- for a tag below it without removing the # has written a key hw does
-- not know. "Left aside" alone does not tell them why, and they look for
-- the fault in the journal, which never saw the line. So this warning
-- says what to remove.
unknownKeysWarning :: FilePath -> Text -> [Text] -> [String]
unknownKeysWarning file text unknown =
  [ "The configuration file "
      <> file
      <> " has lines under the header ["
      <> cs journalAccountsKey
      <> "], which is still a comment, so hw left them aside: "
      <> named underHeader
      <> ". Remove the # before ["
      <> cs journalAccountsKey
      <> "] to give each tag its account."
  | not (null underHeader)
  ]
    <> ["The configuration file " <> file <> " has keys hw does not know, left aside: " <> named others | not (null others)]
  where
    underHeader = underCommentedTable text unknown
    others = filter (`notElem` underHeader) unknown
    named :: [Text] -> String
    named keys = intercalate ", " (cs <$> keys)

-- | Among the keys of the file hw does not know, those written under a
-- header [journal-accounts] that is still a comment, as in
--
-- > # [journal-accounts]
-- > rent = "Expenses:Housing:Rent"
--
-- They are in the order of the file.
--
-- The lines of the text are read as they are, not as TOML. The answer
-- only chooses the words of a warning, and the TOML that was read no
-- longer has its comments. A line counts when it is below the commented
-- header and starts with one of the keys, then an equals sign.
underCommentedTable :: Text -> [Text] -> [Text]
underCommentedTable text unknown =
  [key | line <- drop 1 belowHeader, Just key <- [keyOf line], key `elem` unknown]
  where
    belowHeader = dropWhile (not . isCommentedHeader) (Text.lines text)
    -- "# [journal-accounts]", with any spaces around the sign
    isCommentedHeader line = case Text.stripPrefix "#" (Text.strip line) of
      Just commented -> Text.strip (Text.dropWhile (== '#') commented) == "[" <> journalAccountsKey <> "]"
      Nothing -> False
    -- The key of a line that sets one, without the quotes TOML allows
    -- around it
    keyOf line = case Text.breakOn "=" line of
      (before, after) | not (Text.null after) -> Just (Text.dropAround (== '"') (Text.strip before))
      _ -> Nothing

-- | The keys the configuration file of a data directory sets, those hw
-- does not know too. A key the file shows in a comment alone is not set.
--
-- The configuration does not tell a key the file sets to its default
-- from one the file leaves out: both read as the default. setconfig asks
-- this, to write the answer of a setting the file does not hold yet
-- ("Haskoin.Wallet.Cli.SetConfig").
configFileKeys :: FilePath -> ExceptT Failure IO [Text]
configFileKeys dir = do
  let file = configFile dir
  text <- orFail =<< liftIO (readConfigText file)
  orFail $ first (configNotRead file) (keysOfText text)

-- | The keys the text of a configuration file sets, at the top of the
-- file: a table is one key, and the lines below its header are not
keysOfText :: Text -> Either String [Text]
keysOfText text = Map.keys . tomlKeys <$> readToml text

-- | Whether hw was set up in a data directory: what is where its
-- configuration file goes
data ConfigPresence
  = -- | Nothing for certain: the file or its directory does not exist, so
    -- hw was never set up there
    NoConfigFile
  | -- | A file, which hw may still fail to read, or refuse
    ConfigFileThere
  | -- | No file that hw can reach, or something else in its place, with the
    -- refusal that says why. hw may well be set up there. The system says of a directory closed to hw
    -- that no file is found in it, and a user who has a wallet was then
    -- sent to the setup.
    ConfigOutOfReach !String
  deriving (Eq, Show)

-- | Look for the configuration file of a data directory. A link is
-- followed, and one to nothing counts as no file: 'checkDirectoryLink' and
-- 'checkDataFileLinks' refuse it before.
configPresence :: FilePath -> IO ConfigPresence
configPresence dir = presenceIn dir <$> tryIOError (inPlaceOfFile <$> getFileStatus (configFile dir))

-- | What is at a path where a file goes, when it is no regular file, in the
-- words of a refusal
inPlaceOfFile :: FileStatus -> Maybe String
inPlaceOfFile status
  | isRegularFile status = Nothing
  | isDirectory status = Just "a directory"
  | isNamedPipe status = Just "a named pipe"
  | isSocket status = Just "a socket"
  | otherwise = Just "a device"

-- | What a data directory has where its configuration file goes, from
-- what the system says of the path of the file: what is there in place of
-- a file ('inPlaceOfFile'), or the failure to look at it.
--
-- Only a regular file is the configuration file, and hw opens nothing
-- else: the read of a named pipe that a program holds open for writing
-- never ends, and hw would wait without a word.
presenceIn :: FilePath -> Either IOError (Maybe String) -> ConfigPresence
presenceIn dir = \case
  Right Nothing -> ConfigFileThere
  Right (Just other) -> outOfReach ("since it is " <> other <> " and not a file")
  Left failure
    | isDoesNotExistError failure -> NoConfigFile
    | isPermissionError failure -> outOfReach ("since hw has no permission to open the directory " <> dir)
    -- What the system answers when a part of the path is no directory
    | ioeGetErrorType failure == InappropriateType -> outOfReach ("since " <> dir <> " is a file and not a directory")
    | otherwise -> ConfigOutOfReach (couldNotRead file (ioReason failure))
  where
    file = configFile dir
    outOfReach = ConfigOutOfReach . configNotRead file

-- | A step that needs the configuration file, whose failure is then that
-- hw cannot read the file ('InvalidConfig')
configUnread :: ExceptT Failure IO a -> ExceptT Failure IO a
configUnread = withExceptT (failureBecause InvalidConfig . failureText)

-- | The refusal of a command run before hw was set up: the data
-- directory has no configuration file, whose path is given. Plain hw,
-- without a command, runs the setup that writes it.
notSetUp :: FilePath -> String
notSetUp file = "hw is not set up yet: there is no configuration file at " <> file <> ". Run hw without a command to set it up."

-- | The configuration of hw, from ~\/.hw, with its warnings. A ~\/.hw that
-- is a link to nothing is refused first, and so is a configuration file
-- or a database that is one ('checkDataFileLinks'): its drive is not
-- mounted, and the user is not told to set up a wallet they already
-- have, nor given a new, empty one. The warnings are those of the file
-- ('readConfig'), then the one about a ~\/.hw that other users may open
-- ('directoryModeWarning').
--
-- The configuration holds the real file of the database, found here
-- once ('realDatabaseFile'): the command opens and locks that file.
initConfig :: IO (Either Failure (Config, [String]))
initConfig = runExceptT $ do
  dir <- liftIO hwDataDirectory
  configUnread $ checkDirectoryLink dir
  checkDataFileLinks dir
  (cfg, warnings) <- readConfig dir
  database <- resolveDatabase dir
  opened <- liftIO (directoryModeWarning dir)
  return (cfg {configRealDatabase = Just database}, warnings <> opened)

-- | The configuration that a command started with, read again from its
-- file ('initConfig'), under the lock of the commands: a command that
-- waited for another one must not act on settings that the other one
-- changed, as write a journal that setconfig --no-journal has just
-- removed. The second list is the warnings that the first reading did
-- not give, so that none is told twice.
--
-- The database must still be the file it was. A link that leads
-- elsewhere now is refused: the lock that the command holds is beside
-- the file it found first, and the command would work on a database
-- that it did not lock.
configUnderLock :: Config -> [String] -> IO (Either Failure (Config, [String]))
configUnderLock before told = runExceptT $ do
  (now, warnings) <- ExceptT initConfig
  when (realDatabaseFile now /= realDatabaseFile before) . failWith $
    "The database "
      <> databaseFile before
      <> " was the file "
      <> realDatabaseFile before
      <> " when this command started, and is the file "
      <> realDatabaseFile now
      <> " now. The command did not run"
  return (now {configNoPager = configNoPager before, configInPortfolio = configInPortfolio before}, filter (`notElem` told) warnings)

{- Writing the first file -}

-- | The text of the first configuration file of a data directory: the
-- file hw writes ('newConfigFile'), with the keys given set to what the
-- user chose in the setup. Each key gets a line below the comment that
-- shows its default, as setconfig would add it
-- ('Haskoin.Wallet.Config.TomlEdit.setTomlKey'). The settings the user was not
-- asked about stay comments, and keep taking the defaults of hw.
newConfigFileWith :: [(Text, Value)] -> Either String Text
newConfigFileWith = foldM (\text (key, value) -> setTomlKey key value text) newConfigFile

-- | Write the first configuration file of a data directory, with the
-- keys given set ('newConfigFileWith'), and give its path. The directory
-- is created when missing ('openDataDirectory'). A file that is there
-- already is not written over: the refusal of the system says so.
writeFirstConfig :: FilePath -> [(Text, Value)] -> ExceptT Failure IO FilePath
writeFirstConfig dir chosen = do
  let file = configFile dir
  text <- orFail (newConfigFileWith chosen)
  _ <- openDataDirectory dir
  orFail =<< liftIO (writeTextFile file text)
  return file

-- | The configuration of a data directory as it stands, for a reader that
-- must change nothing. It is the defaults when there is no file, and
-- Nothing when the file cannot be read or reached ('configPresence').
-- Unlike 'readConfig', it leaves out the warnings. It works on that
-- directory too.
configAsItIs :: FilePath -> IO (Maybe Config)
configAsItIs dir = do
  let file = configFile dir
  presence <- configPresence dir
  parsed <- case presence of
    ConfigFileThere -> either (const Nothing) (Just . fst) . (>>= configOfFile) <$> readConfigText file
    NoConfigFile -> return (Just def)
    ConfigOutOfReach _ -> return Nothing
  return $ (\cfg -> cfg {configDataDirectory = dir}) <$> parsed

{- Changing the file -}

-- | Set keys of the configuration file of a data directory, and leave
-- every other character of the file as it is: the other keys, those hw
-- does not know too, and the comments. Each key gets its new value where
-- the old one was, or a new line when the file does not set it
-- ('Haskoin.Wallet.Config.TomlEdit.setTomlKey'). The values must be ones the
-- keys take: the caller writes what 'configOfText' reads back.
--
-- setconfig writes the defaults the user chooses this way. The user then
-- never has to edit the file by hand for them. No change at all leaves
-- the file untouched: it is not written again.
--
-- A file hw cannot change this way is left as it is, whole: no key of
-- the command is written. The refusal says why, and gives the line to
-- write by hand.
setConfigKeys :: FilePath -> [(Text, Value)] -> ExceptT Failure IO ()
setConfigKeys _ [] = return ()
setConfigKeys dir changes = do
  let file = configFile dir
      set text (key, value) = first (notChanged file key value) (setTomlKey key value text)
  text <- orFail =<< liftIO (readConfigText file)
  changed <- orFail (foldM set text changes)
  orFail =<< liftIO (replaceTextFile file changed)

-- | The refusal of a change hw cannot make to the configuration file by
-- itself, with the line that makes it by hand
notChanged :: FilePath -> Text -> Value -> String -> String
notChanged file key value reason =
  "The configuration file " <> file <> " " <> reason <> ". hw left it as it is. Change it by hand, with this line: " <> cs (tomlLine key value)

-- | The names of the two keys that say where in a portfolio a command
-- works
defaultNetworkKey, defaultTypeKey :: Text
defaultNetworkKey = "default-network"
defaultTypeKey = "default-type"

-- | The names of the three keys that say how the answers look: the unit
-- of the amounts, the view of the listings and whether they list their
-- rows in the reverse order
unitKey, listingViewKey, listingReverseKey :: Text
unitKey = "unit"
listingViewKey = "listing-view"
listingReverseKey = "listing-reverse"

-- | The start of the keys that name the server of each network
hostStem :: Text
hostStem = "host"

-- | The name of the key that names the server of a network, as in
-- host-btc
hostKey :: (NetworkRecord net) => net -> Text
hostKey = networkKey hostStem

-- | The names of the two keys about the requests to a server and the
-- scan for addresses: how many requests go to it at once, and the gap
parallelRequestsKey, gapKey :: Text
parallelRequestsKey = "parallel-requests"
gapKey = "gap"

-- | The names of the two keys that say whether hw copies the database
-- and the labels by itself
autoBackupDatabaseKey, autoBackupLabelsKey :: Text
autoBackupDatabaseKey = "autobackup-database"
autoBackupLabelsKey = "autobackup-labels"

-- | The name of the key that says whether hw keeps a journal for ledger
journalKey :: Text
journalKey = "journal"

-- | The name of the table that gives tags an account of the journal
journalAccountsKey :: Text
journalAccountsKey = "journal-accounts"

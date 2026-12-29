{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The wallet database: the connection and its lock, the connection
-- that only reads, the kinds of failure of SQLite ('DatabaseFailure'),
-- what every table shares, and the connection that reads a copy of the
-- database beside a database, to put the copy back
-- ('runDBWithAttached').
--
-- The commands that may change the database run one at a time, under
-- the lock of the commands, which is a file beside the database and no
-- part of SQLite ("Haskoin.Wallet.Database.CommandLock"): a command
-- keeps it across its transactions. A transaction that writes ('runDB')
-- still takes the write lock of SQLite as it begins. Between two
-- commands of hw that lock never waits, since the lock of the commands
-- comes first. It keeps out a program that is not hw, which takes no
-- lock file, for the time of one transaction. A command that only
-- reads ('runDBRead') takes no lock: it answers while another command
-- holds the database, with what was last committed.
--
-- Every connection opens the real file of the database
-- ('realDatabaseFile'), which the command found once, and not the path
-- in the data directory, which may be a link.
--
-- The tables are those of
-- the latest format version, defined in
-- "Haskoin.Wallet.Database.Schema.V5" and exported again from here: a version that
-- changes the tables gets a new schema module, and this module moves to it
-- ("Haskoin.Wallet.Database.Migration"). Every module of hw takes the tables from
-- here, and never from a schema module by its version. Only the steps of
-- a migration do that, by the rules of "Haskoin.Wallet.Database.Migration".
-- Each kind of row has a module of its own: "Haskoin.Wallet.Database.Portfolio"
-- for the wallets and their portfolios, "Haskoin.Wallet.Database.Account",
-- "Haskoin.Wallet.Database.Address", "Haskoin.Wallet.Database.Coin", "Haskoin.Wallet.Database.TxInfo",
-- "Haskoin.Wallet.Database.TxLabel", "Haskoin.Wallet.Database.Tag",
-- "Haskoin.Wallet.Database.RawTx", "Haskoin.Wallet.Database.PendingTx" and
-- "Haskoin.Wallet.Database.BestBlock".
--
-- The tables store what hw learnt from outside. From the store: the
-- balances of the addresses, the transaction summaries, the coins, the raw
-- transactions, the best block, and whether a pending transaction is in
-- conflict, which only the store can tell. From the user or a signer: the
-- wallets, the portfolios and their accounts, the descriptions, the
-- labels, the tags, the pending transactions, the coins the user locked
-- and the fingerprint of a seed.
--
-- What follows from those facts by the rules of the wallet is computed
-- when it is read, and stored nowhere: the confirmations, from the best
-- block; the coins the pending transactions lock, and the change addresses
-- they hold; whether a coin can be spent, and the spendable balances. A
-- stored copy would have to be updated by every write that changes what it
-- depends on, and would show a wrong value as soon as one write forgets.
--
-- A new kind of data is placed by the same question: did hw learn it, or
-- does hw decide it? A computed value may still be stored, so that the
-- listings stay fast, when one place writes everything it depends on: the
-- confirmed and unconfirmed totals of an account are the sums of its
-- address balances, which the sync writes, right before it writes the
-- totals. The amount of a summary is a column as well as a part of its
-- blob, written with it, so that txs can add up amounts for its balances
-- without decoding the blobs. The addresses of the portfolio a
-- transaction involves are rows as well as a part of that blob, written
-- with it, so that txs can keep the transactions at tagged addresses
-- without decoding the blobs either. The spendable balances depend on writes in many places, the
-- pending transactions of every portfolio on a network and the best block
-- among them, and are computed: from the few columns they need, and for
-- the addresses shown only.
module Haskoin.Wallet.Database
  ( -- * The connection and its lock
    DB,
    runDB,
    runDBAtOnce,
    busyTimeout,
    runDBWith,
    lockingAtOnce,
    databaseInUse,

    -- * Failures of SQLite
    DatabaseFailure (..),
    databaseFailure,
    sqliteWords,
    tryDatabase,

    -- * Pools
    Pool (..),
    poolNetworkName,

    -- * Reading without changing anything
    runDBRead,
    runDBReadOnly,
    readOnlyBusyTimeout,
    inWalMode,
    fileUri,

    -- * Reading a copy beside the database
    runDBWithAttached,
    attachedSchema,
    replaceRowsFromAttached,
    tablesOf,
    quotedName,

    -- * What runs SQL of a file when it is read
    SqlOnRead (..),
    sqlOnReadOf,

    -- * Undoing
    undoneAfter,
    undoneIfRefused,

    -- * The tables
    globalMigration,
    createIndexes,
    module Haskoin.Wallet.Database.Schema.V5,
    module Haskoin.Wallet.Database.Schema.KeyBytes,

    -- * Hashes and outpoints as the keys store them
    hashBytes,
    bytesToHash,
    outpointBytes,
    bytesToOutpoint,

    -- * Query helpers
    ListingOrder (..),
    afterIn,
    notBeforeIn,
    ascendingIn,
    turned,
    inListBatch,
    askInBatches,
    flatForM,
    joinMaybe,
    flatMaybe,
  )
where

import Conduit (MonadUnliftIO, ResourceT, runResourceT)
import Control.Monad
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Logger (NoLoggingT, runNoLoggingT)
import Control.Monad.Reader (ReaderT, runReaderT)
import Control.Monad.Trans (lift)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Function ((&))
import Data.Functor.Identity (Identity (..))
import Data.List (isInfixOf, isPrefixOf)
import Data.List.Split (chunksOf)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.Esqueleto.Legacy as E
import Database.Persist.SqlBackend.Internal (SqlBackend (..))
import Database.Persist.Sqlite (SqliteConnectionInfo, extraPragmas, fkEnabled, mkSqliteConnectionInfo, walEnabled, withSqliteConnInfo)
import Database.Sqlite (Error (..), SqliteException (..))
import Haskoin
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database.Schema.KeyBytes
import Haskoin.Wallet.Database.Schema.V5
import Haskoin.Wallet.Failure (Failure, failWith)
import Haskoin.Wallet.FileIO (privateFile)
import Haskoin.Wallet.Util (quotedText, visibleText)
import Numeric.Natural (Natural)
import System.Directory (makeAbsolute)
import UnliftIO.Exception (Handler (..), catches, throwIO)

{- The connection and its lock -}

-- | An action on the database: it reads the connection of the transaction
-- it runs in, which 'runDB' and the other runners give it
type DB m = ReaderT SqlBackend (NoLoggingT (ResourceT m))

-- | Run a database action as one transaction that holds the write lock
-- of SQLite from its first statement to its last ('lockingAtOnce'), so
-- that what it reads is what it writes against.
--
-- The caller holds the lock of the commands
-- ("Haskoin.Wallet.Database.CommandLock"), which is what keeps two
-- commands of hw apart: this transaction then never waits for one. The
-- lock of SQLite is for a program that is not hw and writes the
-- database file. The transaction waits 'busyTimeout' for such a
-- program, then fails with 'DatabaseInUse'.
--
-- A command that only reads does not come here: it runs on 'runDBRead',
-- which takes no lock and waits for no command.
--
-- The connection puts the file in WAL mode as it opens it, which
-- persistent asks of SQLite, and the file stays so. 'runDBRead' counts on
-- that mode ('inWalMode').
runDB :: (MonadUnliftIO m) => Config -> DB m a -> m a
runDB = holdingDatabase busyTimeout

-- | 'runDB' for work that must not wait: when a program that is not hw
-- holds the database, it fails with 'DatabaseInUse' at once
runDBAtOnce :: (MonadUnliftIO m) => Config -> DB m a -> m a
runDBAtOnce = holdingDatabase 0

-- | Run a transaction that holds the database of hw, waiting the given
-- milliseconds for the lock of SQLite
holdingDatabase :: (MonadUnliftIO m) => Int -> Config -> DB m a -> m a
holdingDatabase timeout cfg action = do
  let dbFile = realDatabaseFile cfg
  -- A new database is made private before SQLite opens it, which would
  -- give it the mode the umask allows, readable by others as a rule
  liftIO $ privateFile dbFile
  runDBWith timeout dbFile action

-- | How long a command waits for another one to release the database, in
-- milliseconds: enough for commands run back to back to follow each other,
-- too short to look stuck when a sync holds it. It is the wait for the
-- lock of the commands, and the wait of a transaction for a program that
-- is not hw.
busyTimeout :: Int
busyTimeout = 3000

-- | 'runDB' on a database file, waiting the given milliseconds for the
-- lock of SQLite
runDBWith :: (MonadUnliftIO m) => Int -> FilePath -> DB m a -> m a
runDBWith timeout dbFile action =
  runResourceT . runNoLoggingT $
    withSqliteConnInfo connection $
      \backend -> runSqlConn action (lockingAtOnce backend)
  where
    connection =
      mkSqliteConnectionInfo (cs dbFile)
        & extraPragmas .~ ["PRAGMA busy_timeout = " <> cs (show timeout) <> ";"]

-- | Set a field of the settings of a connection, through the lens that
-- persistent-sqlite gives for it: @settings & field .~ value@. It is all
-- that hw needs of a lens library, so hw depends on none.
(.~) :: ((a -> Identity a) -> s -> Identity s) -> a -> s -> s
field .~ value = runIdentity . field (const (Identity value))

infixr 4 .~

-- | The connection with its transactions taking the write lock of
-- SQLite as they begin rather than at their first write: SQLite's BEGIN
-- IMMEDIATE. A program that is not hw and writes the database file then
-- cannot change, in the middle of a transaction, what the transaction
-- read.
lockingAtOnce :: SqlBackend -> SqlBackend
lockingAtOnce backend =
  backend
    { connBegin = \prepare _ -> do
        statement <- prepare "BEGIN IMMEDIATE"
        _ <- stmtExecute statement []
        stmtReset statement
    }

-- | What a command answers when another hw command holds the database:
-- one that did not get the lock of the commands
-- ('Haskoin.Wallet.Database.CommandLock.notHeldFailure'), and a command
-- that only reads when SQLite keeps it from the file
databaseInUse :: String
databaseInUse = "The database is in use by another hw command; try again when it has finished"

{- Failures of SQLite -}

-- | Why SQLite failed on the database, as far as hw tells one failure
-- from another: each kind has its own way out, which the answer of the
-- command gives ("Haskoin.Wallet.Database.Failure"). The words are those
-- of SQLite ('sqliteWords').
--
-- hw tells a damaged file by the failure of SQLite alone. It checks no
-- row and no page: a database SQLite reads is taken as sound.
data DatabaseFailure
  = -- | SQLite says that the file is busy or locked, past the wait:
    -- another connection holds it. Who that is, and what the command
    -- answers, depends on what the command holds itself
    -- (the type t'Haskoin.Wallet.Database.Failure.Busy').
    DatabaseInUse
  | -- | The file is not a database, or it is one cut short, as a copy
    -- that stopped halfway leaves it: SQLite reads nothing of it
    DatabaseDamaged !String
  | -- | The database lacks a table or a column this hw reads, so another
    -- build of hw made it, at the same format version. That happens
    -- between builds of an unreleased version, whose tables still change.
    DatabaseOfOtherBuild !String
  | -- | SQLite may not write the database, or the journal it keeps in
    -- the folder of the database, even for a command that only reads
    DatabaseReadOnly !String
  | -- | Any other failure, such as a full disk
    DatabaseFailed !String
  deriving (Eq, Show)

-- | The kind of a failure of SQLite. persistent names the codes of
-- SQLite its own way: code 11, "database disk image is malformed", is
-- its ErrorNotFound, and code 26, "file is not a database", its
-- ErrorNotAConnection. ErrorCorrupt is its name of code 12, and is
-- listed in case persistent puts the two right.
databaseFailure :: SqliteException -> DatabaseFailure
databaseFailure failure = case seError failure of
  ErrorBusy -> DatabaseInUse
  ErrorLocked -> DatabaseInUse
  ErrorNotFound -> DatabaseDamaged said
  ErrorCorrupt -> DatabaseDamaged said
  ErrorNotAConnection -> DatabaseDamaged said
  ErrorError | any (`isPrefixOf` said) ["no such table", "no such column"] || lacksColumn `isInfixOf` said -> DatabaseOfOtherBuild said
  ErrorReadOnly -> DatabaseReadOnly said
  _ -> DatabaseFailed said
  where
    said = sqliteWords failure
    -- What SQLite says of a column that a row to write gives and the
    -- table lacks: "table T has no column named C". Of a column that a
    -- statement reads, it says "no such column".
    lacksColumn = " has no column named "

-- | What SQLite says of a failure, without what persistent puts around
-- it: persistent writes the message of SQLite after a colon and a space.
-- When it has no message, the name of the failure stands for it.
--
-- The message may quote a name of the file, as in "malformed database
-- schema (NAME)", and a database file may come from someone else. What
-- the name hides, a line break too, is written out ('visibleText'), so
-- that it cannot start a line of the answer.
sqliteWords :: SqliteException -> String
sqliteWords refused = case Text.stripPrefix ": " (seDetails refused) of
  Just said | not (Text.null said) -> cs (visibleText said)
  _ -> show (seError refused)

-- | Run the action, answering with the kind of the failure instead of
-- failing when SQLite fails on the database. Every command runs its work
-- on the database through this, so that no failure of SQLite ends hw
-- with an exception.
--
-- A row that does not read as its table of this hw has it is a failure
-- too (@otherColumns@): persistent tells it with an exception of its own.
tryDatabase :: (MonadUnliftIO m) => m a -> m (Either DatabaseFailure a)
tryDatabase action =
  (Right <$> action) `catches` [Handler (return . Left . databaseFailure), Handler unreadRow]
  where
    unreadRow failure = maybe (throwIO failure) (return . Left) (otherColumns failure)

-- | The failure of a row that persistent could not read into the type of
-- its table, when the exception is that one: a table with other columns
-- than this hw gives it, which another build of hw made. Such a table
-- raises no failure of SQLite. persistent names a column in double
-- quotes, and SQLite reads a name in double quotes that is no column as
-- a text, the name itself. The row then comes back with that text where
-- a number is due.
otherColumns :: PersistException -> Maybe DatabaseFailure
otherColumns (PersistMarshalError said) = Just (DatabaseOfOtherBuild table)
  where
    -- persistent says: Couldn't parse field `f` from table `t`. ...
    table = case Text.splitOn "from table `" said of
      [_, after] | (name, rest) <- Text.breakOn "`" after, not (Text.null name), not (Text.null rest) -> "its table " <> cs name <> " has other columns"
      _ -> "a row of it does not read"
otherColumns _ = Nothing

{- Pools -}

-- | What a portfolio holds on one network: the coins of its accounts
-- there, which a payment spends together whatever their kind, and its
-- transactions. A portfolio has one pool for each network. The pool, not
-- the account, owns the summaries of transactions, their labels, the
-- pending transactions and the block the last sync reached: a transaction
-- that spends a BIP44 coin and pays a BIP84 address of the same portfolio
-- is one transaction of the pool, and moves nothing out of it.
--
-- A pool is the pair of its portfolio and its network. It has no row of
-- its own: the accounts of the portfolio on the network are its members,
-- and the rows it owns name the pair.
data Pool n = Pool
  { poolPortfolio :: !DBPortfolioId,
    poolNetwork :: !(Network n)
  }
  deriving (Eq, Show)

-- | The name of the network of a pool, as its rows store it
poolNetworkName :: Pool n -> Text
poolNetworkName pool = cs pool.poolNetwork.name

{- Reading without changing anything -}

-- | Run the reads of a command that changes nothing, as one transaction
-- on the database of hw ('runDBReadOnly'): a listing, tags, showconfig.
-- The transaction takes no lock of the commands, so it does not wait for a
-- command that holds the database, a sync for instance, and does not make
-- that command wait. It reads what was last committed: what a command
-- wrote and has not committed yet does not show, and every statement of
-- the transaction reads the same state.
--
-- The database must be there, with its tables, and in WAL mode
-- ('inWalMode'): hw sees to it before a command that only reads runs
-- ('Haskoin.Wallet.Database.Migration.checkDatabaseFile'). The moments
-- SQLite holds a file in that mode alone are short, a recovery or the
-- checkpoint as the last connection closes, and the read waits
-- 'busyTimeout' for them, as any command waits.
--
-- A statement that writes fails here, with a failure of the kind
-- 'DatabaseReadOnly'. So a command that changes the database cannot run
-- as one that only reads by an oversight
-- ('Haskoin.Wallet.Cli.Command.onlyReads').
runDBRead :: (MonadUnliftIO m) => Config -> DB m a -> m a
runDBRead cfg = runDBReadOnly busyTimeout (realDatabaseFile cfg)

-- | Run a read of a database file that exists, for a caller that must
-- change nothing, waiting the given milliseconds while SQLite holds the
-- file alone: a command that only reads ('runDBRead'), the completion of
-- the shell, the check of a database before hw opens it, and show of a
-- database file, which may be a backup ("Haskoin.Wallet.Database.File").
-- The connection does not create the file, refuses every write, and runs
-- no migration. It does not take the lock of the commands. A read runs
-- alongside them, since every hw database is in WAL mode: persistent sets
-- it as hw opens one to write ('runDB').
--
-- Writing nothing does not make a file of someone else safe to read. A
-- view, a virtual table or a generated column of the file runs SQL of its
-- author as soon as a statement reads it, so a reader of such a file
-- checks its schema first ('sqlOnReadOf'), as show does.
runDBReadOnly :: (MonadUnliftIO m) => Int -> FilePath -> DB m a -> m a
runDBReadOnly timeout dbFile action = do
  uri <- liftIO $ fileUri dbFile
  runResourceT . runNoLoggingT $
    withSqliteConnInfo (connection uri) (runSqlConn action)
  where
    -- mode=rw opens only a file that exists. The connection could write,
    -- but query_only refuses it. A read-only connection would leave the
    -- -wal and -shm files of SQLite behind, which this one removes as it
    -- closes. persistent is kept from setting the journal mode, which is a
    -- write, and the foreign keys, which only writes check.
    connection :: String -> SqliteConnectionInfo
    connection uri =
      mkSqliteConnectionInfo (cs (uri <> "?mode=rw"))
        & walEnabled .~ False
        & fkEnabled .~ False
        & extraPragmas .~ ["PRAGMA query_only = ON;", "PRAGMA busy_timeout = " <> cs (show timeout) <> ";"]

-- | How long a read outside a command waits while SQLite holds the file
-- alone, in milliseconds. A writer does not hold it, only a checkpoint or
-- a recovery for a moment. The wait is short, as the shell waits for the
-- answer of the completion. A command waits 'busyTimeout'.
readOnlyBusyTimeout :: Int
readOnlyBusyTimeout = 100

-- | Whether the database file is in WAL mode, the journal mode in which
-- a read runs beside a command that holds the database: the write-ahead
-- log. There a reader never waits for a writer, and never blocks its
-- commit. The pragma only reads the mode here, so a connection that
-- refuses every write runs it too.
--
-- In the rollback journal mode, a transaction that reads holds a lock
-- that the commit of a writer waits for, and that commit fails with
-- "database is locked" when the read lasts. So a command that only reads
-- must not open a file in another mode beside a sync: hw first brings
-- the file to WAL mode, under the lock of the commands
-- ('Haskoin.Wallet.Database.Migration.checkDatabaseFile'). A backup is
-- such a file, since VACUUM INTO writes its copy with a rollback
-- journal, and a user may put one in the place of the database by hand.
inWalMode :: (MonadUnliftIO m) => DB m Bool
inWalMode = (== [Single ("wal" :: Text)]) <$> rawSql "PRAGMA journal_mode" []

-- | The file as a URI for SQLite, which then reads the options of the
-- connection after a ?: file:// and the absolute path. The characters a
-- URI gives a meaning, % ? and #, are written as their codes.
fileUri :: FilePath -> IO String
fileUri file = ("file://" <>) . concatMap escape <$> makeAbsolute file
  where
    escape '%' = "%25"
    escape '?' = "%3f"
    escape '#' = "%23"
    escape c = [c]

{- Reading a copy beside the database -}

-- | Run a transaction that writes the database file given first, as
-- 'runDB' does, with the file given second attached to its connection
-- under the name 'attachedSchema'. The statements of the action then
-- read the tables of that file beside those of the database, as in
-- @restored.d_b_wallet@. restoredatabase copies the rows of a backup
-- into a database this way ('replaceRowsFromAttached'): into the
-- database of hw, or into the file that takes the place of a damaged
-- one.
--
-- SQLite attaches a file outside a transaction only, so the file is
-- attached before the transaction begins. The transaction takes the
-- write lock of SQLite as it begins, as that of every command does, on
-- each file of the connection that the connection may write.
--
-- So the attached file is opened read-only where SQLite can read it so
-- (@attachedMode@): the transaction then only reads it, as any number
-- of readers do at the same time. Two restores of one backup, into two
-- data directories, do not wait for each other. Opened to write, the
-- backup is locked for the whole transaction, a question to the user
-- included, and a second restore of it fails.
--
-- The attached file must exist, and is never created. The foreign keys
-- are not checked on this connection. The rows of the tables are
-- replaced table by table, and those of one table name rows of another
-- that are not there yet. The rows come from a database whose keys
-- held, so they hold again once all are in.
runDBWithAttached :: (MonadUnliftIO m) => FilePath -> FilePath -> DB m a -> m a
runDBWithAttached dbFile attached action = do
  liftIO $ privateFile dbFile
  uri <- liftIO $ fileUri attached
  mode <- attachedMode attached
  runResourceT . runNoLoggingT $
    withSqliteConnInfo connection $ \backend -> do
      runReaderT (rawExecute ("ATTACH DATABASE ? AS " <> attachedSchema) [PersistText (cs (uri <> mode))]) backend
      runSqlConn action (lockingAtOnce backend)
  where
    connection :: SqliteConnectionInfo
    connection =
      mkSqliteConnectionInfo (cs dbFile)
        & fkEnabled .~ False
        & extraPragmas .~ ["PRAGMA busy_timeout = " <> cs (show busyTimeout) <> ";"]

-- | How SQLite opens a database file that a connection attaches to read
-- it, as the end of its URI: read-only for a file that keeps a rollback
-- journal, and to read and write for a file in WAL mode.
--
-- Every copy that hw writes keeps a rollback journal, since VACUUM INTO
-- writes it so: the copies of backup, those hw makes by itself, and the
-- one before a migration. Read-only, SQLite writes nothing to such a
-- file, makes no file beside it, and takes a lock on it that every
-- other reader shares.
--
-- A file in WAL mode is a database that was copied by hand. SQLite has
-- no read-only way that fits it. With mode=ro it makes the -wal and
-- -shm files beside the file and leaves them there, as a connection
-- that cannot write the file cannot remove them. With immutable=1 it
-- makes no file, but it does not read a -wal file that came with the
-- copy, so what was last committed is lost without a word, and it reads
-- no lock: a file that another program changes meanwhile reads as
-- anything. So such a file is opened to read and write. Its two files
-- are there for the time of the transaction, which locks it
-- against a second writer, another restore of it too: that one fails
-- with the failure of a busy file, and changes nothing.
--
-- The mode is asked of SQLite through a connection that writes nothing
-- ('inWalMode').
attachedMode :: (MonadUnliftIO m) => FilePath -> m String
attachedMode attached = do
  wal <- runDBReadOnly busyTimeout attached inWalMode
  return (if wal then "?mode=rw" else "?mode=ro")

-- | The name the tables of the file 'runDBWithAttached' attaches are
-- read under
attachedSchema :: Text
attachedSchema = "restored"

-- | Put the rows of the attached database in place of the rows of the
-- database, table by table, in the transaction of the action
-- ('runDBWithAttached'). The database keeps its own tables and indexes,
-- the ones this hw made. Only the rows change. A failure leaves the
-- database as it was, since the transaction is undone.
--
-- The two must have the same tables, with the same columns in the same
-- order. Otherwise nothing is copied, and the answer says which table
-- differs. Both are at the format version of this hw, so they differ
-- only when one was made by another build of that version.
--
-- This is how restoredatabase puts a backup back. Putting the file of
-- the backup in place of the file of the database was turned down. A
-- write-ahead log left beside the database belongs to the old file, and
-- SQLite would apply it to the new one. Another hw could also open the
-- old file while the new one takes its place. Here the rows go in
-- through the connection and under the lock of every command, so neither
-- can happen.
replaceRowsFromAttached :: ExceptT Failure (DB IO) ()
replaceRowsFromAttached = do
  mine <- lift (tablesOf "main")
  theirs <- lift (tablesOf attachedSchema)
  -- The tables that one side lacks, or that have other columns there
  let differing = [table | (table, columns) <- mine <> theirs, lookup table mine /= Just columns || lookup table theirs /= Just columns]
  case differing of
    -- The name is of the copy, which may come from someone else
    table : _ -> failWith ("its table " <> cs (quotedText table) <> " is not the one of this hw, so it was made by another build of hw")
    [] -> lift . forM_ mine $ \(table, columns) -> do
      let listed = Text.intercalate ", " (quotedName <$> columns)
      rawExecute ("DELETE FROM main." <> quotedName table) []
      rawExecute
        ("INSERT INTO main." <> quotedName table <> " (" <> listed <> ") SELECT " <> listed <> " FROM " <> attachedSchema <> "." <> quotedName table)
        []

-- | The plain tables of a schema of the connection, each with its
-- columns in their order, the tables in the order of their names. The
-- tables SQLite keeps for itself are left out, and so are the views and
-- the virtual tables: hw makes none ('sqlOnReadOf').
--
-- They are read from @pragma_table_list@, which gives the kind of each
-- table, and not from @sqlite_master@, where a virtual table is a table
-- too. A virtual table of a copy with the columns of a table of hw would
-- then pass for that table, and its module would run as the restore
-- reads it.
tablesOf :: Text -> DB IO [(Text, [Text])]
tablesOf schema = do
  tables <- rawSql "SELECT name FROM pragma_table_list WHERE schema = ? AND type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name" [PersistText schema]
  forM tables $ \(Single table) -> do
    columns <- rawSql "SELECT name FROM pragma_table_info(?, ?) ORDER BY cid" [PersistText table, PersistText schema]
    return (table, [column | Single column <- columns])

-- | A name of a table or of a column as a statement of SQLite writes it,
-- between double quotes
quotedName :: Text -> Text
quotedName name = "\"" <> Text.replace "\"" "\"\"" name <> "\""

{- What runs SQL of a file when it is read -}

-- | What of a schema makes SQLite run SQL that the author of the file
-- wrote, as soon as a statement reads it. hw makes none of these, so a
-- database that holds one was not made by hw.
--
-- * A view runs its query. A recursive one never ends.
--
-- * A virtual table runs the code of its module, such as FTS5, on the
--   content of the file.
--
-- * A generated column computes its value from its expression as the row
--   is read: one that writes a character a billion times fills gigabytes
--   of memory.
data SqlOnRead
  = -- | A view, by its name
    ViewOnRead !Text
  | -- | A virtual table, by its name
    VirtualTableOnRead !Text
  | -- | A generated column, by the name of its table and its own name
    GeneratedColumnOnRead !Text !Text
  deriving (Eq, Show)

-- | The views, the virtual tables and the generated columns of a schema
-- of the connection, in the order of their names: the views and the
-- virtual tables first, then the generated columns. hw reads a database
-- file of someone else only when there is none ("Haskoin.Wallet.Database.File").
--
-- The views and the virtual tables are looked for first in the schema
-- table of the file, which SQLite reads as rows and runs nothing of. A
-- virtual table is a table there with no page of its own, root page 0.
-- Only a schema without them goes on to the pragmas, which give the
-- generated columns. @pragma_table_list@ runs no query of the file, but
-- it prepares each view to learn its columns, which expands the views it
-- reads. SQLite gives up on a chain of views that each read the one
-- before twice only after a while, and the pragma tries again for every
-- other table and view: half a minute for such a chain and 400 small
-- views, a file of 256 kilobytes.
--
-- The pragmas look for the views and the virtual tables again, as SQLite
-- made them from their SQL: the type a row of the schema table gives is
-- not what SQLite reads. @pragma_table_list@ gives a view even when the
-- table it reads is missing. It also gives the tables of FTS5, of the
-- kind @shadow@, which are plain tables of the virtual table it gives
-- too. @pragma_table_xinfo@ marks a generated column as hidden, 2 or 3,
-- where @pragma_table_info@ leaves it out.
sqlOnReadOf :: Text -> DB IO [SqlOnRead]
sqlOnReadOf schema = do
  stored <- rawSql ("SELECT name, type FROM " <> quotedName schema <> ".sqlite_schema WHERE type = 'view' OR (type = 'table' AND rootpage = 0) ORDER BY name") []
  if not (null stored)
    then return (objectsOnRead stored)
    else do
      objects <- rawSql "SELECT name, type FROM pragma_table_list WHERE schema = ? AND type IN ('view', 'virtual') ORDER BY name" [PersistText schema]
      generated <-
        rawSql
          "SELECT s.name, x.name FROM pragma_table_list AS s JOIN pragma_table_xinfo(s.name, s.schema) AS x \
          \WHERE s.schema = ? AND s.type = 'table' AND x.hidden <> 0 ORDER BY s.name, x.cid"
          [PersistText schema]
      return (objectsOnRead objects <> [GeneratedColumnOnRead table column | (Single table, Single column) <- generated])
  where
    -- A view by its name, and anything else a virtual table: the schema
    -- table calls it a table, and the pragma a virtual table
    objectsOnRead :: [(Single Text, Single Text)] -> [SqlOnRead]
    objectsOnRead objects = [if kind == "view" then ViewOnRead name else VirtualTableOnRead name | (Single name, Single kind) <- objects]

{- Undoing -}

-- | Run an action, then undo the writes it made, and only those. What the
-- command wrote before stays, and its transaction goes on. A savepoint of
-- SQLite marks the place to go back to. show uses this to take a file
-- of a wallet into the database as importwallet would, read what became
-- of it, and keep nothing of it ("Haskoin.Wallet.WalletFile"). The action
-- must not fail by an exception: the command fails with it then, and its
-- whole transaction is undone.
undoneAfter :: (MonadUnliftIO m) => DB m a -> DB m a
undoneAfter action = do
  rawExecute "SAVEPOINT undone" []
  result <- action
  rawExecute "ROLLBACK TO undone" []
  rawExecute "RELEASE undone" []
  return result

-- | Run an action that may refuse, and undo the writes it made when it
-- does, and only those: the database is then as the action found it. A
-- savepoint of SQLite marks the place to go back to, as for
-- 'undoneAfter'. importwallet takes a file into the database this way
-- ("Haskoin.Wallet.WalletFile"): a file that cannot be imported may be found
-- out once some of its portfolios are in, and none of them must stay.
--
-- A command undoes its whole transaction when it fails, so a refusal
-- never left anything behind for the user. This makes the refusal of the
-- action whole by itself, whoever calls it. Like 'undoneAfter', the
-- action must not fail by an exception.
--
-- sync puts the sync of each pool in one ('Haskoin.Wallet.Sync.syncEach'):
-- a pool whose store fails is undone alone, and the pools synced before it
-- stay. Savepoints nest. A savepoint inside another one of the same name
-- is rolled back and released first, as SQLite takes the latest one of a
-- name.
undoneIfRefused :: (MonadUnliftIO m) => ExceptT e (DB m) a -> ExceptT e (DB m) a
undoneIfRefused action = ExceptT $ do
  rawExecute "SAVEPOINT refused" []
  result <- runExceptT action
  when (isLeft result) $ rawExecute "ROLLBACK TO refused" []
  rawExecute "RELEASE refused" []
  return result

{- The tables -}

-- | The tables of a new database, with their indexes
globalMigration :: (MonadUnliftIO m) => DB m ()
globalMigration = do
  void $ runMigrationQuiet migrateAll
  createIndexes

-- | The indexes persistent cannot declare, after the tables
createIndexes :: (MonadUnliftIO m) => DB m ()
createIndexes = forM_ tableIndexes $ \index -> rawExecute index []

{- Hashes and outpoints as the keys store them -}

-- | A transaction hash as the keys store it: the 32 bytes of its usual
-- hexadecimal form, so that a database tool shows the id as hw prints it
hashBytes :: TxHash -> KeyBytes
hashBytes = KeyBytes . BS.reverse . encodeSerial

-- | The transaction hash of a key
bytesToHash :: KeyBytes -> Either String TxHash
bytesToHash = decodeSerial . BS.reverse . keyBytes

-- | An outpoint as the keys store it: its 36 serialized bytes, the hash in
-- its internal order then the index, so that the coins of one transaction
-- are a range of keys
outpointBytes :: OutPoint -> KeyBytes
outpointBytes = KeyBytes . encodeSerial

-- | The outpoint of a key
bytesToOutpoint :: KeyBytes -> Either String OutPoint
bytesToOutpoint = decodeSerial . keyBytes

{- Query helpers -}

-- | The order a listing reads its rows in: its own, or that order turned
-- around, which --reverse asks for. txs then starts with the oldest
-- transaction and addresses with the first address.
--
-- A listing has one order, and this is all that changes it. Sorting by
-- another column, such as the amount, was turned down. Each such order
-- needs an index of its own to stay fast in a large portfolio, and a
-- cursor of its own for --after. The balance txs shows after each
-- transaction has no meaning in an order other than that of the chain.
-- A spreadsheet sorts by any column, and --csv and exportsheet write the
-- rows for one.
--
-- The reverse order is the exact mirror of the usual one, ties included,
-- so the same index serves both: SQLite walks it from its other end. A
-- query written for one order takes the comparisons and the directions of
-- the other from 'afterIn', 'notBeforeIn' and 'ascendingIn'.
data ListingOrder = UsualOrder | ReverseOrder
  deriving (Eq, Show)

-- | Whether a column is past a value in the order: greater in the usual
-- order of a column that goes up, smaller in its reverse
afterIn :: (PersistField a) => ListingOrder -> SqlExpr (E.Value a) -> SqlExpr (E.Value a) -> SqlExpr (E.Value Bool)
afterIn UsualOrder = (>.)
afterIn ReverseOrder = (<.)

-- | Whether a column is at a value or past it in the order
-- ('afterIn')
notBeforeIn :: (PersistField a) => ListingOrder -> SqlExpr (E.Value a) -> SqlExpr (E.Value a) -> SqlExpr (E.Value Bool)
notBeforeIn UsualOrder = (>=.)
notBeforeIn ReverseOrder = (<=.)

-- | The direction of a column that goes up in the usual order: down in
-- the reverse one
ascendingIn :: (PersistField a) => ListingOrder -> SqlExpr (E.Value a) -> SqlExpr OrderBy
ascendingIn UsualOrder = asc
ascendingIn ReverseOrder = desc

-- | The other order
turned :: ListingOrder -> ListingOrder
turned UsualOrder = ReverseOrder
turned ReverseOrder = UsualOrder

-- | How many values one query puts in an IN list at most: a thousand.
-- SQLite takes at most 32766 parameters in a statement, and the first
-- sync of a large wallet asks about every address of a pool at once,
-- which can be more. A query about more values goes in several, each one
-- short.
inListBatch :: Natural
inListBatch = 1000

-- | Ask the database about values 'inListBatch' at a time, and join the
-- answers: a query with an IN list, about as many values as a listing
-- has rows. The values must be given once each. One that is given twice
-- may fall in two queries, and its rows then come twice.
--
-- A listing reads what it shows this way: one query about all of its
-- rows, not one about each row. The queries are run one after the other
-- under a flat stack ('flatForM').
askInBatches :: (Monad m) => [a] -> ([a] -> m [b]) -> m [b]
askInBatches values ask = concat <$> flatForM (chunksOf (fromIntegral inListBatch) values) ask

-- | 'forM' for an action that asks the database, over a list that can be
-- long: it gives the same answers in the same order, and keeps the stack
-- flat.
--
-- 'forM', 'mapM' and 'traverse' over a list are not tail calls in a
-- monad over 'DB'. Each item done leaves a frame on the Haskell stack
-- until the last one is done. Each call into SQLite is a safe foreign
-- call, and one row read takes dozens of them. At each one the runtime
-- of GHC walks the frames of the current chunk of the stack, 32 KiB of
-- them at most. So a query under 'forM' costs more with every item
-- before it: a listing of 25000 transactions, with 12 queries for each,
-- took 47 seconds, 35 of them in that walk. The same queries in this
-- loop took 12 seconds.
--
-- So a read path asks one query about all of its rows where it can
-- ('askInBatches'), and the query that must stay for each item of a list
-- of any length runs here. The loop keeps what is done in an argument
-- and calls itself last, so nothing stays on the stack between two
-- items.
flatForM :: (Monad m) => [a] -> (a -> m b) -> m [b]
flatForM items action = go [] items
  where
    go done [] = return (reverse done)
    go done (item : others) = do
      result <- action item
      go (result : done) others

-- | 'maybe' for a column that may be null in a row that may be missing, as
-- an outer join gives it: the default when either is missing
joinMaybe :: b -> (a -> b) -> Maybe (E.Value (Maybe a)) -> b
joinMaybe d f m =
  case m of
    Just (Value m') -> maybe d f m'
    Nothing -> d

-- | The value of a column that may be null in a row that may be missing,
-- when both are there
flatMaybe :: Maybe (E.Value (Maybe a)) -> Maybe a
flatMaybe = joinMaybe Nothing Just

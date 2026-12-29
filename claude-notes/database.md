# Database

The schema of the SQLite database and the queries on it.

## Schema

- A column added to V5 reaches no database of an earlier build: the tables
  are made in a file without any only (`createDatabase` in
  `Database/Migration.hs`). The memory `database-version` has the decisions on
  versions.
- A column that is missing raises no failure of SQLite when persistent reads
  it (`P.get`, `selectList`): SQLite takes the quoted name for a text. A
  number column then fails to read, which `otherColumns` of `Database.hs`
  answers as a database of another build. A text column reads as its own name,
  and so does a column of bytes (`raw_tx`).
- A row written with a column the table lacks fails with "table T has no
  column named C", not "no such column": `databaseFailure` takes both for a
  database of another build. Test a new column in `otherBuildSpec`.
- A new column needs no change in `restoredatabase` or the backups: the rows
  are copied by the column names of both files (`replaceRowsFromAttached`).
  What gives a row by position does: a spec that pins a raw row (`tableRows`),
  and `prepare.py` of `~/src/audits/coordination/performance`.

## The bytes of a row

- A number that hw writes itself names its byte order, `putBE` or `putLE` of
  `Data.Bytewise`: its plain `put` is little-endian. `standingBytes`
  (`Database/TxInfo.hs`) must be big-endian, since SQLite sorts by it. A value
  of haskoin-core goes through `encodeSerial`.
- Two columns hold compact JSON: the summary (`d_b_tx_info.blob`) and the
  signing data (`d_b_pending_tx.blob`). `TxInfoSpec` and `PendingTxSpec` pin
  their text, and `DatabaseSpec` the bytes of the keys and the raw rows.
- The networks share the rows of `d_b_raw_tx`, whose key is the txid alone: read
  one with `rawTxOn` (`Database/RawTx.hs`), never `decodeTx`, which on Bitcoin
  Cash refuses the witness that btctest stored for a transaction of bchtest3.
- aeson stays a dependency for `Database/Schema/KeyBytes.hs` alone: persistent
  makes aeson instances for each key of one column. "Could not deduce
  aeson:ToJSON" elsewhere: a module below still imports `Data.Aeson`.

## Queries

- A join inside an `exists` with no constant on its second table: SQLite may
  read it the other way round, the whole second table for each row. Pin the
  plan in `DatabaseSpec` (`queryPlanOf`), and nest a second `exists` in place
  of the join to settle the order, as `txKept` in `Database/Tag.hs` does.
- A query for each row of a long list, under `forM`, `mapM`, `traverse` or
  `filterM` over `DB`: each row leaves a stack frame, which GHC walks at each
  call into SQLite (47 s for 25000 transactions). Ask about all rows at once
  with `askInBatches` (values once each), or loop with `flatForM` (`Database.hs`).
- A test that a read asks no query for each row: `countingStatements`
  (`TestUtils.hs`), as the listing of forty transactions in `TxInfoSpec`.

## The lock, and a command that only reads

- The lock of the commands is a file beside the real database
  (`Database/CommandLock.hs`). `Main.hs` alone takes it, by `lockKind`
  (`Cli/Command.hs`, no wildcard): all the work of `ChangesWallet`, a moment
  for `ReadsOnly` (`readStart`), a moment for `RunsIndexer` as it starts.
- The code of a command never takes it, but the last step of `startindexer`:
  GHC refuses a second hold in one process ("file is locked", `LockUnusable`).
  Test contention between processes, with the `hw` of the build.
- A new command that only reads: run it through `readOnce` (`Cli/Listing.hs`)
  or `readDBResponse` (`Commands/Run.hs`), and name it `ReadsOnly` in
  `lockKind`. Both must agree: `Main.hs` opens the database to write for the
  other kinds.
- A failure of SQLite that becomes the failure of a command takes a `Busy`
  (`Database/Failure.hs`): `BusyUnderLock` in a wallet or indexer command (no
  reason, a program that is not hw holds the file), `BusyToRead` in a read
  (`databasebusy`). A wallet command gives `databasebusy` for the lock file only.
- Two paths: `databaseFile cfg` names the database in messages and places the
  directories of copies. `realDatabaseFile cfg`, pinned by `initConfig` and
  checked again by `configUnderLock`, is the file SQLite opens, with the lock
  file beside it. A re-read configuration must keep `configRealDatabase`.
- A function of `Database/Backup.hs` takes both: the first names the copy,
  `copyDatabase` reads the second. An in-process test has one path for both.
- A write on the connection that only reads fails with "attempt to write a
  readonly database" (`DatabaseReadOnly`). `show` of a file is `ChangesWallet`
  for that: `fileShown` imports a file of a wallet and undoes it.
- A read beside a writer is safe in WAL mode only: with a rollback journal the
  commit of the writer fails. `checkDatabaseFile` tells a file that is not
  `ReadyToRead`, and every command then opens it under the lock. A backup
  (`vacuum into`) has journal mode `delete`.
- A command on a file that is not in WAL mode, held through SQLite, answers
  after 12 seconds, not 3 (`Workflow.DatabaseLock`): persistent sets WAL mode
  with its own retries, before the busy timeout of hw applies.
- Tests (`TestUtils.hs`): `whileHeld` holds the lock file and SQLite, as a
  command of hw; `whileLockHeld` the lock file alone; `whileHeldInItsJournalMode`
  SQLite alone, as a program that is not hw; `lockFree` tries the lock.
- Tests (`HwTestUtils.hs`): `withChainAskedForBalances` and `whileSyncWaits`
  hold a real `hw sync` at its store, `withChainAskedForBalancesLater` and
  `whileHwWaits` any command, a `send` at the sync that follows its sending.
- An hw held once it read its settings: `Workflow.DatabaseLock`, "20000 keys".
- `whileHwWaits` with a store that never answers (`withChainAskedToTake`)
  takes 40 seconds to stop `hw`. Look inside the moment of `hwInterruptedOnce`.

## restoredatabase

- The copy is attached `mode=ro` when it keeps a rollback journal, `mode=rw`
  when it is in WAL mode (`attachedMode`, `Database.hs`). Seen with SQLite
  3.46: `mode=ro` leaves `-wal` and `-shm` beside a WAL file; `immutable=1`
  skips a `-wal` without a word. `begin immediate` only reads a `mode=ro` file.
- A WAL copy with its `-wal` is checkpointed by the first read of it
  (`databaseToRestore`): its bytes change and the `-wal` goes. Not avoidable.
- A busy file there is `BusyRestoring` (no reason): it may be the copy, held
  by a restore in another home. Test it with `whileHeldInItsJournalMode copy`.
- Over a damaged database (`replacingDamaged`, `Database/Failure.hs`): built in
  a file of `newFileNextTo real`, the one file removed, then renames, undone
  when one fails (`moveAllOrNone`). `broken-databases`: beside `databasePlace`.

## A database file of someone else

- A view, a virtual table or a generated column runs the SQL of the file as
  a table is read. Check `sqlOnReadOf` (`Database.hs`) before any read, as
  `databaseRead` (`Database/File.hs`) does. List tables from `pragma_table_list`
  (`tablesOf`): `sqlite_master` gives a virtual table the type `table`.
- `pragma_table_list` prepares every view, which expands it: a chain of views
  costs minutes. Look in `sqlite_schema` first (a virtual table is a `table`
  with `rootpage` 0, in the bundled SQLite too), as `sqlOnReadOf` does.
- A name or the words of SQLite in a message: `quotedText`, or `visibleText`
  (`sqliteWords`): a name of the file may hold a line break.

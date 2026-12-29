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

- A new command that only reads: run it through `readOnce` (`Cli/Listing.hs`)
  or `readDBResponse` (`Commands/Run.hs`), and name it `True` in `onlyReads`
  (`Cli/Command.hs`, no wildcard). Both must agree: `Main.hs` opens the
  database to write for every command that `onlyReads` does not name.
- A write on that connection fails with "attempt to write a readonly database"
  (`DatabaseReadOnly`). `show` of a file stays under the lock for that:
  `fileShown` imports a file of a wallet and undoes it. `onlyReads` says so.
- A read beside a writer is safe in WAL mode only: with a rollback journal the
  commit of the writer fails. `checkDatabaseFile` tells a file that is not
  `ReadyToRead`, and every command then opens it under the lock. A backup
  (`vacuum into`) has journal mode `delete`.
- A command on a held file that is not in WAL mode answers "in use" after 12
  seconds, not 3 (`Workflow.DatabaseLock`): persistent sets WAL mode with its
  own retries, before the busy timeout of hw applies.
- Tests: `whileHeld` (`TestUtils.hs`) holds a database with writes not yet
  committed. `withChainAskedForBalances` and `whileSyncWaits`
  (`HwTestUtils.hs`) hold a real `hw sync` at its store.
  `withChainAskedForBalancesLater` and `whileHwWaits` hold any command there,
  after the syncs of the setup: a `send` at the sync that follows its sending.
- A command that may change the database, on a held database, is refused at
  startup, before `journalBeforeCommand`: its warning that another command
  holds the database shows only when the database is taken between the two.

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

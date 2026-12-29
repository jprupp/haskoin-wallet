# The indexer of hw

The built-in haskoin-indexer: `host-NET = "local"`, the commands
`startindexer`, `stopindexer`, `indexerstatus`, `resyncindexer`,
`deleteindexer`, `runindexer`, the systemd unit, and their tests. The memory
`local-indexer-plan` has the decisions of the maintainer.

## Where things are

- `Indexer/Address.hs`: the networks and the ports (3100 to 3105).
  `Indexer/Files.hs`: folders, the accounts file, the unit text, pure.
  `Indexer/Systemd.hs`: `systemctl --user`. `Indexer/Accounts.hs`: the
  accounts file after a command that adds portfolios (`writeNewAccounts`, in
  `commandResponse`; `restartForNewAccounts`, in `Main.hs` after the lock).
  `Indexer/Run.hs`: `runindexer`, called from `Main.hs` before the database
  opens. `Commands/Indexer.hs`: the other five. `Main.hs` runs `startindexer`
  itself (`startIndexerWork`): it reads the accounts in the hold of the lock
  that opens the database, and hands that reading to `cmdStartIndexer`, which
  takes no lock before its question. `commandAnswer` runs neither of the two.
- The accounts file is written from a read of the database in the same hold
  of the lock (`writeDatabaseAccounts`), never from accounts read before a
  question. An index set up with fewer accounts than the file needs no
  second set-up: its first start adds them (`runWalletIndex`, `addedPast`).
- The library is `Haskoin.Indexer.Embedded` of haskoin-indexer, pinned in
  `stack.yaml`. Read its source at the pinned commit with `git show
  COMMIT:src/...` in a clone: `~/.stack` holds no copy to grep.
- What needs the locks of a run goes through the library, never a file of
  hw: `deleteWalletIndex` (deleteindexer), `indexInUse` (its check before
  the question), `requestNewSync` (resyncindexer; the index keeps it until
  the start that begins the sync). `FolderLocked _ _ HeldElsewhere` is
  another run; other `LockRefusal`s keep the library's sentence.
- `Indexer/Health.hs`: what `indexerstatus` reads in `/health`, pure:
  `syncShown` (the bar) and `refusedAddresses`. Numbers only, never the
  sentences of the indexer. The height of the index is `height` of the
  check `wallet`, in every state: null (`SyncRuns Nothing`, "not started")
  before its first block, while `first-sync` then says 0.
- The bar (`syncDoc`, `PrettyPrinter/Indexer.hs`) keeps 30 cells at any
  width: the general screen tests want the same words at every width, so on
  a narrow screen it moves under its row name, as a long value does.
- Its `describeFailure` and its log lines name no option of its program
  since 2f36982. `failureSentence` puts hw's words on some failures only.
  The set-up runs with a silent log: its lines repeat hw's question, and
  say that a sync starts, which only the runner does.

- An index to build again (`IndexDamaged`): a file that fails its checksum, or
  an index of an earlier build. Only a run finds it, and exits 2: `indexState`
  still says `WalletIndex`, so `startindexer` starts the service and
  `indexerstatus` says "set up", above the last lines of the failed service.

## systemd

- A unit there while `hasUserManager` is false (sudo, su): `reachableManager`
  (`Commands/Indexer.hs`) refuses start, stop, resync and delete before any
  question; indexerstatus shows `UnitUnreached`. A `ServiceFailed` gets
  `reset-failed` before `enable --now`: a start limit refuses even a manual start.
- runindexer's own refusals (no index, no node, accounts) exit 2
  (`needsPersonExit`), as a `needsPerson` failure: the unit does not retry.

- `systemd-analyze --user verify FILE` checks a unit offline, with no
  session change. It refuses a program path with `"`, `\` or a control
  character (`serviceRefusal`), and reads no `$` in that path: no `$$`.
- The tests run `hw` with HOME and PATH only, so they never see systemd.
  The service paths have no test: ask the maintainer before any real unit.

## Tests

- `IndexerUtils.hs`: `hwWithNode` (PATH = `HOME/bin`), and for the regtest a
  real bitcoind (`testBitcoind`: PATH, else downloaded once into the XDG
  cache), `runindexer` in the background, `nodeCall` with the cookie.
- Workflow tests use bchreg (3105) with a fake bitcoind that answers
  `--version`; the regtest uses btcreg (3104): both run at the same time.
- A command at the question of `startindexer`, while another command runs:
  `hwWithNodePiped`, with `errorLinesTo` for the last line before the question.
- A run that holds the folder without answering at its port: `holdingLock`
  on `INDEX/lock` (flock). A unit with no systemd: `placeUnit`. The lines of
  the runs of `withIndexerRun` are in `HOME/indexer.log`; a second
  runindexer run in the foreground is refused at once (`FolderLocked`).
- After mining, wait with `waitIndexed`, never for health alone: since
  5e5ee37 the indexer has no age limit on regtest (`max-age` -1), so it is
  healthy at block 0 before it hears of the new blocks.

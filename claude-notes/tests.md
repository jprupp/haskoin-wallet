# Tests

Writing, running and debugging a test: the output of `hw` in a test, a
secret on a terminal, the regtest pods, a test that fails on CI alone, `hw`
run by hand. The basics (spec helpers, `haskell-dev test WORD`, a whole run)
are in the working notes of `AGENTS.md`.

## The output of hw

- `hw` wraps at 80 columns a `sentence` of a report and every error, question
  and warning (`wrapText`, `Cli/Wrap.hs`). In a test, `printed` and `unwrapped`
  read through the breaks, which move with the paths. Each prompt ends its line.
- Not on a run of `hwOnScreen`, whose lines end with `\r\n`: compare the words
  there, `Text.unwords (Text.words (runOut run))`.
- A secret asked on a terminal, a paste, a signal, a stop: `claude-notes/terminal.md`.
- A `~/.hw` a test makes itself is 755 under the umask 022, and every
  command then warns on stderr that others may open it (`directoryModeWarning`,
  `Config.hs`). `useStoreOf` makes it 700: do the same before comparing stderr.
- `--match` reads a `/` as a step of the path of a test: a name with `~/.hw`
  matches nothing. Match a part of the name without a slash.

## A store that lies

- `withChainReporting` (`HwTestUtils.hs`) changes each transaction the fake
  store reports; the raw ones stay true (`withChainWithoutWitnesses` cuts
  their witnesses). For `Store.fee` or `Store.weight`, import
  `Haskoin.Store.Data as Store (Transaction (..))`: the plain import leaves them ambiguous.
- A check inside `webStore` (`Store.hs`), as the height of the best block:
  `toStore` skips it. Test it over HTTP, in `StoreSpec` with
  `withServerAnswering` and `uncheckedWebStores`, or with `withChain`, whose
  `hw` reads the fake store through `webStore`.

## A store that looks at the database

- To check what `sync` wrote before a question to the store, take
  `runInIO <- lift askRunInIO` (`UnliftIO`) in the test, and run a query with
  it inside the question of the fake store: the same connection sees the rows
  of the savepoint. `SyncSpec` counts the summaries this way.

## hw by hand

- `hw` by hand in a scratch `HOME` needs `.hw/config.toml` with the keys
  `useStore` of `HwTestUtils.hs` writes, and holds no coin. For the output of
  a funded wallet, as a block of the manual needs, print `hw home args` from a
  temporary test of a `Workflow` spec, and run it as the next entry says.
- The `hw` of the build: the path `haskell-dev build` prints after
  "Installing executable hw in", or the newest of `.stack-work/install/*/*/*/bin/hw`.

## Tests at once

- Every example is `parallel` (`test/Main.hs`): `--jobs=12` of the test binary runs
  twelve at once in one process, as the Nix build does. `haskell-dev` starts
  several processes instead, and runs one example at a time in each.
- So a test changes nothing of its own process: no `setEnv`, `withArgs`,
  umask, working directory, encoding or standard output. Give them to the `hw`
  it runs (`hwWithEnv`), and a handle to the printer (`printedLinesIn`).
- Each test has its own folders and ports. The port of the indexer of btcreg,
  3104, is the one thing shared: `withIndexerRun` holds it under a lock.
- A test never writes a program and then runs it: Linux may refuse it as busy.
  The programs that stand in for real ones are in `test/data/programs`
  (`linkProgram`).
- No test bounds how long something takes: the computer may be busy. A limit
  only ends a hang (`unlessHung`, five minutes). To show that a command does
  not wait, hold what it would wait for until it has ended (`whileHeld`).

## Reading a run

- `haskell-dev test` hides what a test prints. To read it, run the test binary from
  the root of the repository, with `HOME` and `TMPDIR` in the scratchpad:
  `.stack-work/dist/*/*/build/spec/spec --match "/Module/"`. For a regtest spec,
  set the four `HASKOIN_TEST_*` too: Podman keeps its images under the real `HOME`.
- A test fails on CI alone: the temporary directory has a longer name there,
  so a path may be wider than 80 columns. Run it that way with a long `TMPDIR`.
- A run of `hw` that may never end: read it through `runOrKill` (`HwTestUtils.hs`),
  as `hwWithClosed` does. A `timeout` around `readProcess` stops it with one
  SIGTERM, which a stuck `hw` can outlive (with its output closed): the test waits for good.
- "waitForProcess: does not exist (No child processes)", now and then: a process
  of `withProcessTerm` ended while its cleanup ran. End it and wait for it with
  `waitExitCode` in a `finally` of the test, as `withHwRunning` and `holdingLock` do.

## Regtests

- The nodes, Valkey and the stores are programs of testbed 0.4
  (`RegtestPrograms.hs`): processes when `HASKOIN_TEST_*` names them, else Podman.
  Which, and why a run left them pending: `regtest/README.md` › Run the tests.
- Each test starts its own programs and ends them (`onChains`): nothing passes
  from one test to the next.
- A regtest fails with "is not in step with its node", or a program ended: testbed
  prints the last lines of each program of a failed test.
- `Regtest.Indexer` serves at port 3104, always: two test programs that run it at once fail.
- The first regtest in Podman after a change of the commit in `RegtestPrograms.hs`
  compiles the store, if the cache lacks it, once for the computer.
- A store that starts answers `/health` with a check of type `preparation`
  until it follows its node: wait for it to go, as `startStoreWith` does.
- Each regtest store has its own URL, with no `/NET/` path. A test server in
  front of one gives its address a `/NET/` part: `awayOnce` drops one segment.
- `restoring` and `rebuilding` in the health of Store 4 are up to one second old
  (`newsAge`). A helper that replaces blocks or starts a store calls
  `mempoolMayFallShort`: `waitSynced` then trusts the store only once it has said
  that its mempool is short, or one second after it was first in step.
- A sync after a reorganisation, or after a node or a store started again: call
  `syncedOn`, so that a refusal fails in the store's words.
- After a node stops, the store says `zmq` false and a check owed for about a
  second, with `rpc` still true: `waitForNodeLost` waits for `rpc` false.

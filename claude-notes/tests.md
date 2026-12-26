# Tests

Writing, running and debugging a test: the output of `hw` in a test, a
secret on a terminal, the regtest pods, a test that fails on CI alone, `hw`
run by hand. The basics (spec helpers, `haskell-dev test WORD`, a whole run)
are in the working notes of `CLAUDE.md`.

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

## Reading a run

- `haskell-dev test` hides what a test prints. To read it, run the test binary from
  the root of the repository, with `HOME` and `TMPDIR` in the scratchpad:
  `.stack-work/dist/*/*/build/spec/spec --match "/Module/"`. Not for a regtest spec:
  podman keeps the pulled images under the real `HOME`. Take `haskell-dev test --match`.
- A test fails on CI alone: the temporary directory has a longer name there,
  so a path may be wider than 80 columns. Run it that way with a long `TMPDIR`.
- A run of `hw` that may never end: read it through `runOrKill` (`HwTestUtils.hs`),
  as `hwWithClosed` does. A `timeout` around `readProcess` stops it with one
  SIGTERM, which a stuck `hw` can outlive (with its output closed): the test waits for good.
- "waitForProcess: does not exist (No child processes)", now and then: a process
  of `withProcessTerm` ended while its cleanup ran. End it and wait for it with
  `waitExitCode` in a `finally` of the test, as `withHwRunning` and `holdingLock` do.

## Regtests

- The regtest containers are pods of testbed (`Testbed.Container`). What a killed
  run left: `podman pod ps --filter label=testbed.run`, then `podman pod rm`.
- Regtests all fail with "The store of btc is not in step with its node": the
  store did not start, as with an option its version dropped (`regtest/README.md`).
- A whole run slow again (11 minutes): count the `nixos/nix` containers
  with `podman events --format '{{.Status}} {{.Name}} {{.Image}}'`. Since
  testbed 972bdf5 a pinned flake is fetched once per machine (records in
  `~/.cache/testbed/flakes`); any other flake queues every process for Nix.
- Regtests slow, the processors idle: under load each podman call waits on
  Podman's locks (0.3-3 s, 0.05 alone), and that is most of a regtest. Count
  the calls with a script `podman` first on the `PATH` that logs its arguments
  and times. Do the work in the test process (Valkey through its socket).
- Regtests fail with "The regtest pod did not start, on a machine where Podman
  runs containers" (`NoChains`, `onChains`): run the named group with `--match`,
  or `Regtest --jobs 4`. Only no Podman, testbed on Docker or `HW_NO_REGTEST`
  leaves them pending.
- The same, with "pasta failed ... Address already in use": another process
  took the host port between the making of the pod and its start. testbed
  retries no such pod. Run the group again.
- `startAgain` starts again only a chain marked changed (`touch`): by `rpc`
  not in `readOnly`, a container replaced, stopped or started, an `hw` run
  naming its network (`hwRunsFile`), or a non-empty node mempool. A new helper
  that changes a chain another way must `touch` it, or the next test inherits it.
- Every regtest container runs a program of haskoin-store's flake at
  `storeCommit` (`RegtestPrograms.hs`), through testbed's `Flake`. One that the
  harness starts itself (`runContainer`) mounts the Nix volume and runs the
  program as entry point, never an `entrypoint` of the spec. Its base is
  BusyBox: a tool is called by its Nix path.
  Why a run left the regtests pending: `regtest/README.md` › Run the tests.
- The first regtest after a change of `storeCommit` takes ten minutes more when
  the cache lacks the store (a commit that is no release): Nix compiles it once,
  with its test suite, which fails in Podman for the commits `storeCommit` names.
- Regtests fail in CI alone with a `FlakeError`: the cache lacks a program of
  `storeCommit`, which the local Nix volume hides, or a timed test of the store
  failed as it compiled. Check a commit in a fresh Nix container:
  `regtest/README.md` › Change the commit.
- `regtestOf` fetches every program once, in one thread. A first `realise`
  while another thread starts a container leaks testbed's Nix lock into that
  container's `conmon` before testbed `2321f23`: every run then hung, idle
  (see `lslocks`). Keep the fetch: the first test pays none.
- A store that starts answers `/health` with a check of type `preparation`
  until it follows its node: wait for it to go, as `startStoreWith` does.
- Each regtest store has its own URL, with no `/NET/` path. A test server in
  front of one gives its address a `/NET/` part: `awayOnce` drops one segment.
- A port podman published, with nothing behind it: a request sent under 1 ms
  after the connection gets a reset, a later one a plain close. A regtest of it
  takes both sentences of `unreachableStore`.
- `restoring` and `rebuilding` in the health of Store 4 are up to one second old
  (`newsAge`). A helper that replaces blocks or starts a store calls
  `mempoolMayFallShort`: `waitSynced` then trusts the store only once it has said
  that its mempool is short, or one second after it was first in step.
- A sync after a reorganisation, or after a node or a store started again: call
  `syncedOn`, so that a refusal fails in the store's words.
- After a node stops, the store says `zmq` false and a check owed for about a
  second, with `rpc` still true: `waitForNodeLost` waits for `rpc` false.

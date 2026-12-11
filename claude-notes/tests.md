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
- A secret asked on a terminal: `Cli/HiddenInput.hs` hides the input and drops a
  paste to its end mark, so `runErr` holds `\ESC[?2004h` and `l` there. `MarkedPaste`,
  `InPieces` and `hwThenShell` (`HwTestUtils.hs`) play a paste and the shell after `hw`.

## A store that lies

- `withChainReporting` (`HwTestUtils.hs`) changes each transaction the fake
  store reports; the raw ones stay true. To set `Store.fee` or `Store.weight`,
  import `Haskoin.Store.Data as Store (Transaction (..))`: three records of
  the store have those fields, and the plain import leaves them ambiguous.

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

## Regtests

- The regtest containers are pods of podman-test (`Test.Podman`). What a killed
  run left: `podman pod ps --filter label=podman-test.run`, then `podman pod rm`.
- Regtests all fail with "The store of btc is not in step with its node": the
  store did not start, as with an option its version dropped (`regtest/README.md`).
- Regtests fail with "The regtest pod did not start, on a machine where Podman
  runs containers" (`NoChains`, `onChains`): run the named group with `--match`,
  or `Regtest --jobs 4`. Only no Podman or `HW_NO_REGTEST` leaves them pending.
- `startAgain` starts again only a chain marked changed (`touch`): by `rpc`
  not in `readOnly`, a container replaced, stopped or started, an `hw` run
  naming its network (`hwRunsFile`), or a non-empty node mempool. A new helper
  that changes a chain another way must `touch` it, or the next test inherits it.
- The images are pinned by digest in `regtest/images`, read by `RegtestImages.hs`.
  Why a run left the regtests pending: `regtest/README.md` › Run the tests.
- A store that starts answers `/health` with a check of type `preparation`
  until it follows its node: wait for it to go, as `startStoreWith` does.
- Each regtest store has its own URL, with no `/NET/` path. A test server in
  front of one gives its address a `/NET/` part: `awayOnce` drops one segment.
- A port podman published, with nothing behind it in the container: a request
  sent under 1 ms after the connection gets a reset, and a later one a plain
  close. A regtest of it takes both sentences of `unreachableStore`.
- A sync just after `forgetMempool`, `restartNode` or `startService` refused
  ("not following its node yet: it is checking"): a store image before
  haskoin-store 25100169 passed `waitSynced` a moment before its check. The
  images pinned since rehearsal-20261211c carry the fix. Such syncs still go
  through `syncedOn`, so that a refusal fails in the store's words.

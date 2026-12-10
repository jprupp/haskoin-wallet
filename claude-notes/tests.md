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
  `.stack-work/dist/*/*/build/spec/spec --match "/Module/"`. A regtest spec is then all
  pending, "not built" (podman's images are under the real `HOME`): `haskell-dev test --match`.
- A test fails on CI alone: the temporary directory has a longer name there,
  so a path may be wider than 80 columns. Run it that way with a long `TMPDIR`.

## Regtests

- The regtest containers are pods of podman-test (`Test.Podman`). What a killed
  run left: `podman pod ps --filter label=podman-test.run`, then `podman pod rm`.
- Regtests all fail with "The store of btc is not in step with its node": the
  store did not start, as with an option its version dropped (`regtest/README.md`).
- A whole run ends with code 1, no failure and 7, 8 or 110 pending: regtest
  pods did not start. Run the named group with `--match`, or `Regtest --jobs 4`.
- All 295 regtests pending: podman has no image. `regtest/build.sh services`.
- A port podman published, with nothing behind it in the container: a request
  sent under 1 ms after the connection gets a reset, and a later one a plain
  close. A regtest of it takes both sentences of `unreachableStore`.

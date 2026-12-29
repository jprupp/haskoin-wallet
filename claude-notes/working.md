# Working notes

What helps whatever the feature.

### The package

- Regtests: `haskell-dev test Regtest`. Their nodes, Valkey and
  Haskoin Store 4 are the programs that `HASKOIN_TEST_BITCOIND`,
  `HASKOIN_TEST_BCHN`, `HASKOIN_TEST_VALKEY` and `HASKOIN_TEST_STORE` name.
  Without the variables they come from the flake of jprupp/haskoin, at the
  commit that `test/Haskoin/Wallet/RegtestPrograms.hs` pins, and run in
  Podman: see `regtest/README.md`. `Regtest.Indexer` needs none of them: it
  runs the indexer of `hw` with the `bitcoind` of Bitcoin Core on the `PATH`, or one it downloads
  once into `~/.cache/haskoin-wallet-tests`.
- One spec: `haskell-dev test Database.Coin` (a word of the module name;
  `--match "/Haskoin.Wallet.Database.Coin/group/"` narrows it)
- The whole codebase is formatted with ormolu; `haskell-format --mode check` reports nothing.
- Version 0.9 is not supported: no backward compatibility and no migration. Schema changes go into the current
  database version until a release; only then is a migration considered.
- One version of the store is supported, the newest (Haskoin Store 4, through haskoin-client at the commit pinned in
  `stack.yaml`), and one of the indexer, the haskoin-indexer that `stack.yaml` pins. `hw` has no Haskell dependency
  on haskoin-store. There is no code for an older store or indexer, or for an index that an older indexer wrote.
- The regtests run the store of the jprupp/haskoin commit of `RegtestPrograms.hs`, which must write the JSON that
  that haskoin-client reads. haskoin-core, haskoin-client, bytewise, haskoin-indexer and that commit move together.
- The Stackage snapshot is that of haskoin-core.
- Searching addresses on the offline computer is not recommended where only small wallets would find them.
- A design question is settled by the official specifications, then by what other wallets and Bitcoin Core do, then
  by the safest option for the user, before it goes to the maintainer.
- The manual is `docs/*.md`; `README.md` is its short landing page. A new section goes in the contents of
  `docs/README.md`. The `console` blocks hold what `hw` prints, word for word: check them against the test that pins
  them, or a run with `HOME` set to a scratch folder. `scripts/check-docs.py` checks links, anchors and file sizes.
- `CHANGELOG.md`, under `[Unreleased]`, holds high-level features only.

### Where things are

- An answer is printed by a module of `Cli/PrettyPrinter/`: the header of
  `Cli/PrettyPrinter.hs` names each one, and `responsePrinter` calls them.
- A command lives in six files of `src/Haskoin/Wallet`: `Cli/Command.hs` (its
  `Command` constructor), `Cli/Parser.hs` (`program`; its header names the
  module of `Cli/Parser/` with each `CommandSpec`), `Commands.hs` (the same for
  `Commands/` and each `cmd…`), `Cli/Response.hs` and `Cli/PrettyPrinter.hs`.
- Its tests, under `test/Haskoin/Wallet`: `Arbitrary.hs`, `Cli/ParserSpec.hs`,
  `Cli/PrettyPrinterSpec.hs`, `CommandsSpec.hs` and a spec of `Workflow/`.
- A new module, stashed: the next build writes `haskoin-wallet.cabal` again
  and blocks `git stash pop`. Run `git checkout -- haskoin-wallet.cabal` first.
- A new record with a field named like a common variable (`coin`, `value`):
  give its module `NoFieldSelectors`, or each module that imports it warns of
  shadowing. The fields still read with a dot.
- A network by its name: `networkNamed` (`Network.hs`), never `netByName` of
  haskoin-core, which also reads `bchchip`, a network with no portfolio.
- Testnet3: `btcTest` of haskoin-core warns as deprecated. Use `btcTestnet3` of
  `Haskoin.Wallet.Testnet3`, in tests too. Bitcoin Cash's is `bchTest3`, not deprecated.
- A local function that reads a field with a dot (`row.field`), or that fails
  (`failWith`, `orFail`), needs a type signature or `FlexibleContexts`: else
  `HasField` or `MonadError Failure`, "Non type-variable argument".
- A listing reaches the screen through `printListing` of `Main.hs` and
  `chunkDoc`. The `listing` case of `responsePrinter` serves the tests only.
- The memory of a run of `hw`: `/usr/bin/time -v` (its maximum resident set).
  `+RTS -s` is a word of `hw`, linked `-rtsopts=ignoreAll` (`package.yaml`).
- What is live in a run: link a scratch copy with `-rtsopts`, then `+RTS -S`
  (the live bytes at each major collection) and `-hT -i0.05` (by kind of value).
- Database work of a command goes through `catchDatabaseFailure busy cfg`
  (`Database/Failure.hs`; `busy`: `claude-notes/database.md`): a failure of SQLite is then a sentence on stdout.
- A command fails with a `Failure` (`Failure.hs`; its header says where
  `Either String` stays): `failWith` a sentence, `orFail` an `Either String`,
  `reworded` to change the words, `liftMaybe (failureSaying …)` a built one.
  With a reason for `--json`: `failBecause`, `failureBecause`, `serverFailure`.
- haskoin-indexer has a `Failure` too: import it as `Indexer.Failure`. In a
  test, an expected failure built with `<>` is `Left (failureSaying (…))`, and
  a string literal is one without a reason: it never equals one that has one.
- `Reason` and `ServerReason` share constructor names with `DatabaseFailure`,
  `NetworkHost`, `HealthFailure` and `ChainRefusal`: import them `as Reason`.

### Test helpers

- `TestUtils.hs`: what every spec shares, the database helpers too.
  `HwTestUtils.hs`: the `hw` of the build against a fake store, in a home
  with no portfolio before `synced` or `newTestPortfolio`.
  `RegtestUtils.hs`: the live regtest chains, by testbed.
  `IndexerUtils.hs`: `hw` with a `bitcoind` on its `PATH`, and the indexer.
- `haskell-dev test WORD` matches the name hspec gives a spec, which has no
  `Spec` at its end: `Workflow.Tag` runs `Workflow/TagSpec.hs`. `Workflow.TagSpec`
  matches nothing: the run says `No spec module has` and fails. With `--match`,
  the words are left aside: only the match runs. End its path with `/` to run
  one module: `"/Haskoin.Wallet.Workflow.Sweep"` runs `SweepCommandSpec` too.
- Keep the output of `haskell-dev test` in a file: a `grep` for the totals
  loses the name of a test that fails once.
- `haskell-dev test` runs all tests in about 5.5 minutes with 12 processes
  (`test-jobs` of `haskell-dev.toml`): the longest share is a group of
  `Regtest.Pending` or `.Reorg` (60 to 100 seconds).
- A test to write or debug, a regtest that fails: `claude-notes/tests.md`.
- A time in a JSON answer goes through `jsonTime` (`Util.hs`): `.=` alone does not compile.
- A link in a Haddock comment: `'name'` when the module imports or exports the
  name, `'Module.name'` for an exported name of another module, `@name@` otherwise.
- A type named like its constructor is `t'Name'`, read after a space only: write
  `(the type t'Name')`. In another module: `t'Module.Name'`. Private: `@Name@`.
- In a Haddock comment, a slash is `\/` and a capitalized word in double quotes
  is `\"Total\"`: `/a/` is italics, and `"Total"` a link to a module.
- A word in single quotes is a link even inside `@…@` (`'x'` is out of scope in
  `haskell-dev docs`): give SQL with quoted strings in words, not as code.

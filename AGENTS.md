# haskoin-wallet

`hw` is a command-line BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash. It keeps
its accounts in SQLite and asks a haskoin-store server for the chain, or the
indexer it runs on the computer: haskoin-indexer, a library pinned in
`stack.yaml`. Signing can happen on an offline machine.

## How this file is kept

This file is loaded into every session, so each line costs tokens every time.
Everything above the feature notes is the rules: only the maintainer changes
them. If a change makes a rule out of date, say so in your report and leave
the rule alone. Claude owns the feature notes (the files of `claude-notes/`
and their index) and the working notes, and keeps them without asking:

- **Before the work**, read each file of `claude-notes/` that the index names
  for the task, before you read the code.
- **At the end of a task**, follow `claude-notes/README.md` to add, change or
  delete a note, and name each change in one line of your report.

## Build and test

- Build: `haskell-dev build`
- All tests: `haskell-dev test`
- Regtests: `haskell-dev test Regtest`. They need Podman. Their nodes,
  Valkey and Haskoin Store 4 are programs of the Nix flake of haskoin-store,
  at the commit that `test/Haskoin/Wallet/RegtestPrograms.hs` pins.
  testbed fetches them with Nix in Podman: Nix needs no install on the
  machine. Nix compiles the store once, in about ten minutes, when the
  cache of haskoin-store does not hold it. `Regtest.Indexer` needs no Podman: it runs the indexer of `hw`
  with the `bitcoind` of Bitcoin Core on the `PATH`, or one it downloads
  once into `~/.cache/haskoin-wallet-tests`.
- One spec: `haskell-dev test Database.Coin` (a word of the module name;
  `--match "/Haskoin.Wallet.Database.Coin/group/"` narrows it)
- Format: the whole codebase is formatted with ormolu. Run `haskell-format`
  (of jprupp/tools) before each commit: it formats every Haskell file that
  git tracks. `haskell-format --mode check` must report nothing.
- `haskell-dev` is a script of [jprupp/tools](https://github.com/jprupp/tools),
  shared with the other packages, and not a file of this repository. It must
  be on the `PATH`. Its settings for this package are in `haskell-dev.toml`.
  A change to the script itself is a change to jprupp/tools.
- `stack build` and `stack test` are the release build. Do not mix them
  with `haskell-dev` in one session: each switch compiles everything again.
- Build the documentation with `haskell-dev docs` and make sure it has no
  warnings about broken markup.

## Database

  - Version 0.9 is no longer supported (no backward compatibility and no migration).
  - All database schema changes happen in the current database version until an 
    official release. Only then will a migration step be considered.

## General
  - Do not recommend searching addresses on the offline computer if that only works
    for small wallets and large wallets would miss the address.
  - Keep the stackage resolver aligned with the one in haskoin-core.
  - We only support one version of the store, the newest: Haskoin Store 4,
    through haskoin-client, its API client, at the commit pinned in
    stack.yaml. We only support one version of the indexer too: the
    haskoin-indexer that stack.yaml pins. `hw` has no Haskell dependency on
    haskoin-store. The regtests run the store built from the haskoin-store
    commit of `RegtestPrograms.hs`: that commit must pin the haskoin-core of
    stack.yaml. haskoin-core, haskoin-client, bytewise, haskoin-indexer and
    that store commit move together. We don't write any code to keep
    backwards-compatibility with an older store or indexer, or to read an
    index that an older indexer wrote.
  - Before asking the user to make a decision, consider, in order:
    * Any relevant official specifications
    * How other wallets or bitcoin-core implement the feature (if it makes sense)
    * The conservative or safest option for the end-user

## Documentation

A change is not finished until the documentation it affects is updated, in
the same change. Check each of these:

- The manual, `docs/*.md`, and `README.md`, its short landing page: search
  them for every command, option and message the change touches, and update
  each page concerned. A new section also goes in the contents of
  `docs/README.md`. In the `console` blocks, each command must still run and
  each output must be what the new `hw` prints, word for word: check it
  against the test that pins it, or against a run of the new `hw` with `HOME`
  set to a scratch folder. Version numbers name the version in
  `package.yaml`, even before it is released. Then run
  `scripts/check-docs.py`: it checks links, anchors and file sizes.
- `CHANGELOG.md`, under `[Unreleased]`: meaningful high-level features only,
  not small details or housekeeping.
- Haddock: for every new declaration, and for each module header and comment
  the change made wrong.

Documentation explains the purpose of the code, not only its behaviour: what
problem a module, type or function solves, why it is designed this way, the
trade-offs and the alternatives it rejects, when to use it and when not. New
material goes on the page of the manual where a reader would look for it.

If a change needs no documentation update, say so in your report, with the
reason.

## Feature notes

Read a file before any work on what its line names.

- `claude-notes/tags.md`: tags, change tags, tag locks, `--tag` filters.
- `claude-notes/address-book.md`: contacts and their commands.
- `claude-notes/payments.md`: building a payment, pending transactions, change.
- `claude-notes/sending.md`: handing a transaction to the store, a sending that fails.
- `claude-notes/transaction-view.md`: how a transaction is shown, before signing too.
- `claude-notes/transaction-files.md`: reading, signing, sending a transaction file.
- `claude-notes/sweeps.md`: `sweep`, `preparesweep`, `signsweep`.
- `claude-notes/wallet-files.md`: `importwallet`, `exportwallet`, BIP 329 records.
- `claude-notes/networks.md`: code that holds a network, an address, a transaction; JSON.
- `claude-notes/database.md`: schema changes, the bytes of a row, new queries, the lock, a read-only command.
- `claude-notes/coins.md`: coins in `sync`, `lockcoin`, replaced payments.
- `claude-notes/listings.md`: section titles, empty listings, pager, `--after`.
- `claude-notes/address-gap.md`: the gap of `receive`, the address scan of `sync`/`recover`.
- `claude-notes/sync-chain.md`: kept blocks, a server on another chain, `--new-chain`.
- `claude-notes/balance-views.md`: `portfolios`, balances in `sync`, `balances`, `addresses`.
- `claude-notes/hidden-networks.md`: shown and hidden networks, `host-NET` none or offline.
- `claude-notes/mnemonic-sheets.md`: `mnemonicsheet`, PDF pages laid out by hand.
- `claude-notes/pdf-reports.md`: the layout of `report`, page breaks, text widths, the sync a statement, `exportjournal` or `exportsheet` goes by.
- `claude-notes/activity.md`: `activity`, the figures of a month, where they stop, the cut of a period by blocks, its cost.
- `claude-notes/amounts.md`: units, `--unit`, btc and bch.
- `claude-notes/settings-questions.md`: first-run setup, `setconfig` questions, new config keys.
- `claude-notes/servers.md`: the server of a network, `--host`, the health check.
- `claude-notes/indexer.md`: the indexer of hw, `local`, its six commands, the systemd unit.
- `claude-notes/restructuring.md`: splitting or moving modules.
- `claude-notes/command-line.md`: refusing a command line, mistyped commands.
- `claude-notes/completion.md`: Tab completion, the bash, fish and zsh scripts.
- `claude-notes/json-answers.md`: a key of `--json`, tests of whole answers, the examples for the app, the memory of a long answer, `sync --events`.
- `claude-notes/screen-width.md`: narrow terminals, line breaks, layout tests.
- `claude-notes/user-text.md`: what labels, descriptions, messages may hold; signed message files.
- `claude-notes/terminal.md`: hidden input, pasted secrets, Ctrl-C, Ctrl-Z, kill, the pager's signals.
- `claude-notes/tests.md`: writing or debugging a test, regtest pods, CI-only failures.
- `claude-notes/in-portfolio.md`: `--in-wallet`, `--in-portfolio`, a command that reads the active portfolio.

## Working notes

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
  `RegtestUtils.hs`: the live regtest chains, in Podman.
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

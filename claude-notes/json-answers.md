# The answers of --json

The specs that pin whole answers, `Workflow/Json*Spec.hs`, and the copies of
them that the desktop app reads. `docs/scripts.md`, "Reading a listing", says
what a program may rely on. The memory `json-answers` has the decisions.

## A test of a whole answer

- `jsonText` (`Workflow/TestUtils.hs`) gives the exit code and the text, with
  what no setup can fix replaced: the port of the fake store, and
  `bestblock`, which the fake store makes from the clock.
- `datedAsFixtures` fixes the times that hw writes. Call it after the last
  command that creates a row: a sync can create addresses.
- A pending transaction with a fixed hash: import a file (`importedFile`).
  `preparetx` and `bumpfee` shuffle the outputs and pick the lock time.
  Signatures are the same at each run, so the txid of a signed one is too.
- A home with every kind of coin: `fundedLedger`. One with every state of a
  pending transaction, in two portfolios: `everyPendingState`.
- A sent transaction that stays pending: `withChainAwayAfterSending`. The next
  `sync` finds it, and moves it from `pendingtxs` to `txs`.

## What an answer holds

- A view of a row, never the row: `AddressView` (`Database/Address.hs`, made by
  `addressView` in `Commands/`), as `JsonCoin` for a coin. `ResponseSpec` reads
  each answer back, so a value that the JSON leaves out cannot be in its type.
- No row number of the database (`fromSqlKey`): `wallet` and `portfolio` are the
  indexes of `PortfolioRef`, and an account is an `AccountRef`.

## When a key changes

- The files of `~/src/audits/coordination/examples/` named in `json.md` there
  are the same bytes as the literals of the specs. Write them again from a run
  of the tests (let `jsonText` write its text to a file for one run), never by
  hand. A spec runs the same arguments twice in one home: number the files, and
  find each example by its content.

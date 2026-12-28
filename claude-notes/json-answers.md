# The answers of --json

The specs that pin whole answers, `Workflow/Json*Spec.hs`, the copies of
them that the desktop app reads, and how a long answer is written without
holding it. `docs/scripts.md`, "Reading a listing", says what a program may
rely on. The memory `json-answers` has the decisions.

## A test of a whole answer

- `jsonText` (`Workflow/TestUtils.hs`) gives the exit code and the text, with
  what no setup can fix replaced: the port of the fake store, the path of the
  home (`/home/example`), `bestblock`, the block hash that an error about
  another chain names, and the hash and the times of `lastsync`.
  `jsonTextTyping` types answers to the questions.
- Do not drop the text of `jsonText` (`fst <$>`): its lazy read of `store-url`
  then keeps the file open, and the next write to it fails, "resource busy".
- `datedAsFixtures` fixes the times that hw writes. Call it after the last
  command that creates a row: a sync can create addresses.
- A pending transaction with a fixed hash: import a file (`importedFile`).
  `preparetx` and `bumpfee` shuffle the outputs and pick the lock time.
  Signatures are the same at each run, so the txid of a signed one is too.
- A home with every kind of coin: `fundedLedger`. One with every state of a
  pending transaction, in two portfolios: `everyPendingState`.
- A sent transaction that stays pending: `withChainAwayAfterSending`. The next
  `sync` finds it, and moves it from `pendingtxs` to `txs`.
- An answer that changes with the day (`activity`): `activity.md`, "Tests".

## What an answer holds

- A view of a row, never the row: `AddressView` (`Database/Address.hs`, made by
  `addressView` in `Commands/`), as `JsonCoin` for a coin. `ResponseSpec` reads
  each answer back, so a value that the JSON leaves out cannot be in its type.
- No row number of the database (`fromSqlKey`): `wallet` and `portfolio` are the
  indexes of `PortfolioRef`, and an account is an `AccountRef`.

## The reason of a failure

- The key `reason` is the `FailureKind` of a `Failure` (`Failure.hs`), written
  and read back in `Cli/Response.hs` (`reasonPairs`, `serverPairs`,
  `parseFailure`). A new word goes in `reasonWord` or `serverReasonWord`, in
  `docs/scripts.md` and in `json.md` of the coordination folder.
- A reason about a server is set in `Store.hs`, as a field of the failure types
  of the store (`callFailure`, `storeRefusal`, the health of `webStore`), and
  in `chainRefused` (`Sync.hs`). `failedHealth` and `failedCall` add the network.
- A chain that is refused is a row of `notsynced` even with `--network`: the
  health check passed. Only a failed health check gives `type: error`.
- Another chain on the fake store: a second `withChainMinedAgo [] 7200`, then
  `onStoreOf other home`. Block hashes of the fake store come from its clock.
- Specs: `JsonReasonSpec`, the rows of `JsonSyncSpec`, and `StoreSpec` for each
  failure of a call and each health answer.

## How a long answer is written

- `jsonPrinter` (`Main.hs`) writes the lazy text of `encodeJsonPrettyLazy`
  (`Util.hs`) piece by piece, and the answer goes as its rows are written. Do
  not read the `Response` after the write, and make no strict copy and no
  second pass over the text: 25000 transactions then cost 100 MiB more.
- The peak grows again with the size of an answer: something holds the start
  of a list. `prettyJson` takes the fields out of an object with `wholeList`,
  since the lazy list of bytewise holds the object, and all its rows with it.
- A list of the answer left lazy by the read is made during the write, and
  all of it then stays to the next major collection. The readers of
  `Database/TxInfo.hs` end with `wholeList` (`withBalances`, `fillTxInfos`).
- `chainTxInfosBy` lets go of each row once `decodedRow` decoded it: a caller
  that reads its `rows` afterwards holds them all (62 MiB more). A value kept
  from a row is a copy (`BS.copy`): bytes from SQLite are pinned, a block each
  few rows, and one value in use holds its block.
- The peak is about 40 MiB, plus two to three times what is live at the end
  of the read (`+RTS -S`). It moves by 20 MiB with where the major collections
  fall: compare several sizes (`--max 5000` to `25000`), never one.
- A write to stdout that fails ends hw with "Uncaught exception" and 1. A
  reader that went away (`| head`) ends it with 0 and no word: the runtime of
  GHC does that for stdout. The flush at exit ignores a failure, so
  `jsonPrinter` flushes.

## When a key changes

- The files of `~/src/audits/coordination/examples/` named in `json.md` there
  are the same bytes as the literals of the specs. Write them again from a run
  of the tests (let `jsonText` write its text to a file for one run), never by
  hand. A spec runs the same arguments twice in one home: number the files, and
  find each example by its content.

## The events of sync --events

- With `--events`, stderr holds events alone. A new sentence on stderr must go
  through `warn` (`Cli/Wrap.hs`): `warningsThrough` makes it a notice. A new
  `Step` needs its word in `syncProgress` (`Sync/Events.hs`).
- A test talks to hw through pipes with `syncByEvents` (`Workflow/TestUtils.hs`,
  over `hwPiped`): one action a question, then the input ends. The question:
  `withScanQuestion`. `withLyingChain` lies for good, and its sync never ends.
- Never compare every line of stderr: the counts of `lookingforaddresses`
  after the first are written ten a second at most (`paced`). Leave them out.
- A fake store that needs its network: `network @n` (`withChainLyingOn`).

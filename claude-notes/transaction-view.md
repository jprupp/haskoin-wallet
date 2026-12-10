# The view of a transaction

What `hw` prints for one transaction: the first line, the fields, the `From`
and `To` lines, in show, txs --verbose, pendingtxs and before signing or
sending. The memory `output-views` has the decisions of the maintainer.

## Where the view comes from

- One `TxSummary` (`Database/TxInfo.hs`) says what a transaction does to one
  portfolio. Every view is drawn from it, so a view is from the side of the
  portfolio. `--json` prints the whole summary, the plain view a part of it.
- The type: `txType paysPortfolio amount fee`, but `summarize` in
  `Tx/Signing.hs` gives `TxExternal` to a transaction with no input and no
  output of the portfolio. `typeWord` in `Database/TxInfo.hs` has each word.
- The journal names a transaction by a rule of its own (`fallbackPayee` in
  `Export/Journal.hs`), which the statements share: keep it in step.
- In `Cli/PrettyPrinter/Transaction.hs`: `verboseTxDoc` is the whole view, `headlineDoc`
  its first line (`headlineTime` for the time), `spendsField` the `Spends`
  line. `txAnswerDoc` is the view as an answer.
- `show` answers with each portfolio's view (`heldTxsDoc`). label, tag and
  untag of a transaction (`ResponseLabelledTxs` and its `TxEdit`) show one,
  the payer's first (`fullViewOf`), then "Also labelled in" (`editedTxDoc`).
- A command that showed the transaction before a secret or a question answers
  with its txid alone on the screen: `txShownOf` (`Cli/Command.hs`) decides
  from the command, and `responsePrinter` reads it. `broadcast --yes` showed
  nothing, so it answers in full. The response and its JSON are the same.
- `spentFrom` and `paidTo` of `Tx/Addresses.hs` make the address lists, for
  the screen and for the spreadsheets.
- To or Change: `changeOf` of `Tx/Change.hs` names the one change output of
  a payment or of an `Internal` transaction, and its header has the rule. Any
  other address of the portfolio is under To. A transaction that pays one
  address has no change (`changeAmong`, which bumpfee reads too).
- A summary keeps one total for an address. What each output pays an address
  that several outputs pay is in `summaryRepeatedOutputs` (`paidByAddress`).
  A view that lists outputs takes `paidOutputs` or `eachOutput` of
  `Tx/Addresses.hs`. One that names an address once takes `paidTo`.
- The listings have their own first line (`compactHeadline`, `timeCell`):
  a change of `headlineDoc` does not reach them.
- A tag in the compact view: of the transaction on the first line
  (`compactHeadline`), of an address on the lines below, with `--address-tag`
  only (`purposeCell`, `addressesBelow`, which also fills the table cell).
- A contact in the short views: `mainPayee` ranks it before a stranger, and
  `addressesBelow` gives a line to each contact the second line does not
  name, in any listing. Tests: `addressBookSpec` of `PrettyPrinterSpec.hs`.
- A contact in the sheets: `txAddresses` of `Export/Sheet.hs` ranks it first
  under its role, for the row and the tab of addresses; `contactNameColumns`
  gives its label and tags. A transaction with contacts, in a test:
  `withContact`, `batchWith` and the contacts of `TestUtils.hs`.
- "and N more" in the short views: `purposeOf` puts it after the last line
  that names an address paid, and counts the addresses paid that no line names.
- The fee rate is not a field: `summaryFeeRate` makes a `PaidRate`
  (`Tx/Size.hs`) from the fee and the size, for the screen, the sheets and
  the JSON `feebyte`. The stored summary is that JSON, so it carries
  `feebyte`, which is never read. In a test, use `feeRateText` of `TestUtils.hs`.
  `paymentSummary` and `spendSummary` pay 1000 for 226 vB: "4.4 sat/vB".
- A word or a key of `summaryPairs` renamed: the rows a database holds keep
  the old one, and fail with "does not decode" until `sync --full`, which
  writes the live summaries again and drops the dead ones it cannot read.

## A transaction that is not sent yet

- `txInPreparation` (`Database/TxInfo.hs`) is true for the status `Pending`:
  held as pending, or read from a file. `spentFrom` and `paidTo` then list
  every address with its amount. For `OnChain`, a payment received lists the
  addresses of the portfolio alone, and an input of another wallet has no
  amount.
- "from a file" in place of the time: a `Pending` status whose
  `pendingCreated` is `Nothing`. preparesweep sets the time by hand for a
  sweep the wallet does not hold.
- The contacts of the addresses shown: `shownCounterparts` and `fillContacts`
  in `Database/TxInfo.hs`.
- The `Warning` field (`warningField`) has two sources. A relative lock is
  read from the summary (`summaryVersion`, `summarySequences`, the rules in
  `Tx/LockTime.hs`), so every verbose view has it. An output that a recovery
  would not find is `txInfoPastGap`, which only `fillPastGap` fills.
- A module of `Commands/` calls `fillPastGap` (`Database/PastGap.hs`), where
  the `Config` has the gap: `txAnswer`, `storePrepared`, `showToSign`,
  `shownTxs`, the callback of `sendTxRead`.
- `Database/PendingTx.hs` cannot call `fillPastGap`: `PastGap.hs` imports it.
  A listing does not call it, so `pendingtxs` has no such line.

## What else a change here reaches

- `Export/Sheet.hs` uses `spentFrom`, `paidTo` and `typeWord`: the address
  tab of the spreadsheets of txs and pendingtxs follows them. Run
  `Export.Sheet`.
- The vectors of `test/data/tx-sweep/*.json` pin the `"type"` and the
  `"amount"` of a summary. A new type word breaks the spec `Tx.Sweep`.
- The vectors of `tx-signing` and `tx-sweep` pin `feeByte` as the JSON number
  hw writes (44.2, or 10). `tools/verify_vectors.py` computes it apart from
  hw (`paid_rate`), and does not know the type `external` of a sweep vector.
- A new constructor of `TxType` or of `Response`: also `Arbitrary.hs`, and
  `placeOf` and `txOf` in `Workflow/TestUtils.hs`.
- A new field of `TxInfo`: the tests build it by hand about 150 times, most
  as `noTxTags Map.empty []`, which one replacement over `test/` extends.
  Then `arbitraryTxInfo`, and the JSON literals named below.
- A new field of `TxSummary`: `Arbitrary.hs`, the summaries of `TestUtils.hs`,
  `stuckSummary` of `Tx/BumpFeeSpec.hs`, and, for its JSON key, the four
  literals of `Database/TxInfoSpec.hs` that hold a summary.
- `spendingTx`, `storeTx` and the summaries of `TestUtils.hs` are one family:
  version 1, final sequences. `SyncSpec` matches a transaction of the store
  with a pending one, and `TxInfoSpec` compares `storeSummary` with the
  summaries: change the three together, or none.

## Tests

- Layout tests: `verboseSpec` in `Cli/PrettyPrinterSpec.hs`, literal lines on
  the summaries of `TestUtils.hs`: `paymentSummary`, `spendSummary`,
  `splitSummary` (pays the portfolio and another wallet), `externalSummary`
  (no portfolio), `twoOutputsSummary` (two outputs to one address).
  `txHeldPending` and `txOfFile` make a `TxInfo` not sent yet.
- A command shows the transaction on stderr before a question (`beforeSending`
  in `sendTxRead`): a workflow test reads `runErr` up to the question.
- Any view before a question goes through `showBeforeQuestion (configNoPager
  cfg)` (`Cli/Pager.hs`): paged when taller than the terminal and the answer
  is typed. A test: `hwAtKeyboardOfRows`, and the pager of
  `beforeQuestionPagerSpec` in `Workflow/OutputSpec.hs`.
- The lines of one address in a view a command printed: `shownAfter` of
  `Workflow/TestUtils.hs` gives what follows the address on each, sorted. An
  address the transaction spends from too is also on its `From` line.

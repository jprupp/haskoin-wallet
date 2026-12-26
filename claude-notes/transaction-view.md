# The view of a transaction

What `hw` prints for one transaction (first line, fields, `To`, `Change`,
`From`) in show, txs --verbose, pendingtxs and before a question. The memory
`output-views` has the decisions of the maintainer.

## Where the view comes from

- One `TxSummary` (`Tx/Summary.hs`) says what a transaction does to one
  portfolio. Every view is drawn from it, so a view is from the side of the
  portfolio. `--json` prints the whole summary (`claude-notes/networks.md`).
- The type: `txType (paysPortfolio myOutputs) amount fee` (0 pays nothing),
  but `summarize` (`Tx/Signing.hs`) gives `TxExternal` with no input and no
  output of the portfolio. `typeWord` in `Tx/Summary.hs` has each word.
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
  `pendingCreated` is `Nothing`. `asHeldIn` (`Database/PendingTx.hs`) gives a
  held file its time; preparesweep sets one by hand for a sweep not held.
- The contacts of the addresses shown: `shownCounterparts` and `fillContacts`
  in `Database/TxInfo.hs`.
- The `Warning` field (`warningField`) has three sources. A relative lock is
  read from the summary (rules in `Tx/LockTime.hs`): every verbose view has
  it. `txInfoPastGap`: only `fillPastGap` fills it. `txInfoRivals`, a pending
  transaction that holds a coin of a file: only `fillRivals` (`Database/Rival.hs`),
  in `showToSign`, `shownTxFile` and `sendTxRead` (`standaloneWarnings` on stderr with `--yes`).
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
- A new field of `TxInfo`: about 150 tests end it `noTxTags Map.empty [] []`,
  which one replacement extends. Then `arbitraryTxInfo`, and the printer's patterns.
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
- A view before a question: `showBeforeQuestion` (`Cli/Pager.hs`) pages it when
  taller than a terminal typed at. Tests: `beforeQuestionPagerSpec` of
  `Workflow/OutputSpec.hs`. Taller than 24 rows needs a `From` line per address:
  `coinsAtManyAddresses` and several payees (`manyCoins` is one address).
- The lines of one address in a view a command printed: `shownAfter` of
  `Workflow/TestUtils.hs` gives what follows the address on each, sorted. An
  address the transaction spends from too is also on its `From` line.

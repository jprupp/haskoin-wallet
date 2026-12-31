# Monthly activity

`activity`: the figures of each month and the balance of each day. The rules
are in the header of `Activity.hs` (pure), the reads in `Commands/Activity.hs`,
the keys of `--json` in `docs/transactions.md`.

## The figures

- A month must equal the account statement of its first to its last day. Both
  take the amount and the fee of a transaction from `accountEntry`, and the
  day a block counts on from `firstDaysCounted` (`Report/`): change a rule
  there, never on one side. `ActivitySpec` states the agreement as a property.
- The groups are those of `txs`: a network has one when the portfolio has
  any row there, dead ones too (`poolHasTxs`), and says `not synced` when it
  has an address and never synced (`sectionSync`).

## Where the figures stop

- On the first day that the block of the last sync of the pool counts for
  (`knownThrough`, `Report/Statement.hs`): the day of `time` of
  `d_b_synced_block`, or an earlier day of a block above its `height`, among
  the transactions of every portfolio. `lastReached` reads the row.
- A month is whole exactly when its account statement is not refused for
  the last sync: `ActivitySpec` states it as a property. A change of
  `refuseBehind` or `refuseAhead` must keep `knownThrough` in step.
- `activity` reads nothing of the best block of the network (`d_b_best`).
- `monthlyActivity` fails exactly when the account statement of the portfolio
  alone is refused for a stale block: it calls `refuseStaleBlock`
  (`pdf-reports.md`). A pool with no transaction has no figure and no
  refusal, and another pool with no confirmed transaction refuses nothing.
- It is also refused, by `refuseUnread` (`pdf-reports.md`), when a live
  transaction has an address of the portfolio that its last sync did not
  count. `halfRead` (`Commands/Activity.hs`) finds them in two ways. An
  unconfirmed one: any that another pool has with an address of this one
  (`unconfirmedWith`), and the side of this pool, maybe in a block by then
  (`storedTxInfo`). A confirmed one, up to the block of the last sync: only at
  an address given out after that sync (`learntAfter`: `created` after
  `synced` of the row of the pool, with no transaction). A pool that has no
  transaction itself is refused too.
- A pool is behind the best block after each sending from another portfolio
  (`syncAfterSending` reads the touched pools alone), after a `sync` whose
  store failed partway (`syncEach`), and when a block comes between the
  syncs of two pools of one `sync`. Its figures go up to its own sync.
- A statement of `report` goes by the same row, for each pool it covers:
  `claude-notes/pdf-reports.md`, "The sync a statement goes by".

## What it costs

- Measure on the home of 25000 transactions of
  `~/src/audits/coordination/performance` (`prepare.py`), with `/usr/bin/time`:
  0.67 s and 70 MiB, where `txs --network btc --json` takes 1.46 s and 173 MiB.
- `--months` changes nothing to the cost: the balance of each day covers the
  whole history, so every confirmed transaction is read at each run.
- Without the read of the entries, a run takes 0.23 s. The rest decodes the
  summary of each transaction, which alone says the fee and whether the
  portfolio made the transaction: most of it is the parse of the JSON, not
  the addresses. To read less, these would need a column, a schema change.
- Do not read with `wholeHistory` or keep a `TxInfo`: 1.29 s and 144 MiB.
  `settledHistoryWith` streams the rows and keeps the entry of each alone.
- The blocks of the other portfolios come from an index alone
  (`confirmedBlocksOf`, its plan pinned in `DatabaseSpec`). One query over
  the table for every portfolio took 0.2 s. Their kept blocks are one row
  each, read only for one that has a confirmed block (`otherPool`).
- `halfRead` decodes the unconfirmed transactions of every portfolio at each
  run. After an address was given out, and until the next sync, it decodes
  their whole history: 1.34 s on that home, and 0.71 s otherwise.
  Do not take `d_b_tx_other_address` for it: that table leaves out the other
  outputs of a payment received (`counterpartAddresses`), as a payout to two
  portfolios at once.

## Tests

- A transfer that only one of two portfolios read: `withTransferReadByPayer`
  (`Workflow/TestUtils.hs`), which `ExportSpec` takes too.
- hw has no option that sets its clock. A test through hw states what holds
  on any day (`Workflow/ActivitySpec`). A whole answer is made in the test
  process on a clock of the test: `activityTextOn`, after `lastSyncInJanuary`
  (`Workflow/TestUtils.hs`), in `Workflow/JsonActivitySpec`.
- The fake store dates every transaction 14 Nov 2023, and its best block
  three minutes before the test: the months a run of hw asks for hold no
  transaction, and the running month has no figure in the first three
  minutes of a month. A test through hw reads the months before it.
- The day the figures stop on, through hw: `lastSyncInJanuary` first, and
  `TZ` set (`linesIn`). The sentence is 81 columns wide with "September".
- A portfolio whose last sync is older than that of another: through hw,
  `portfolio1LeftOut` then `portfolio1SyncInNovember`; in a database,
  `poolSyncedTo` (`TestUtils.hs`) for each pool, with its own height and time.
- A stale block in a database: `poolStale` after `poolSyncedTo`. A refusal
  of the command in a database: `answeredAt` (`Commands/ActivitySpec.hs`).
  `syncedHistory` of `ActivitySpec` makes the block of either portfolio
  stale in a part of its cases, so the properties cover the refusal.
- An example of the manual with months that differ: copy the `.hw` of a test
  home to a scratch home, then set `time` of `d_b_tx_info` and `time` of
  `d_b_synced_block` with `sqlite3`, and run hw there.

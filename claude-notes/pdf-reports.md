# PDF reports

The layout of `report` (`Report/Layout.hs`): page breaks, items cut across
pages, the measure of text. The module header says how blocks and items are
placed; the mnemonic sheet has its own note. Also the sync a statement goes
by.

## The sync a statement goes by

- Each pool of a history comes with its own last sync (`PoolSync`), which
  `poolHistory` of `Commands/LastSync.hs` reads from `d_b_synced_block`. The rules
  are `refuseBehind` and `reachedByAll` (`Report/Statement.hs`).
- The payment confirmation alone counts up to the best block (`getBest`). Every
  pool of its side must have read the block of the payment, also one without
  the transaction: it may be the one paid. The rules are `refuseStaleBlock`,
  `refuseNeverSynced` and `refuseAhead`, for that block. `paymentHistories`
  gives every portfolio its pool on the networks of the transaction.
- `refuseStaleBlock` is the one rule and sentence for two states of the
  chain: it names the first stale pool (`sync-chain.md`) among those its
  caller gives: `refuseTwoChains`, `monthlyActivity`, `paymentConfirmation`.
  It compares no hash. Through hw: `portfolio1Stale`; by real syncs: `SyncSpec`.
- `exportjournal` and `exportsheet` go by the same rules (`refuseExport`,
  called through `refuseBeforeSync`), never the kept journal (`journalNow`).
- `refuseUnread` (`Report/Statement.hs`) is one rule and sentence for the
  reports and the exports: a live transaction has an address that a covered
  portfolio holds and did not count as its own (given out after its last
  sync, or a sync that failed halfway). It needs `txInfoElsewhere` of every
  portfolio, plus the addresses the pool itself learnt
  (`withLearntAddresses`, `Database/TxInfo.hs`; `poolHistory` adds them). The
  exports check it on the history they read (`sharedAmong`, `refuseHalfRead`),
  and `activity` looks for them alone (`halfRead`, `activity.md`).
  Through hw: `addressGivenOutAfterSync`, `ownAddressGivenOutAfterSync`,
  `withTransferReadByPayer`.
- The hash of a block from the server goes through `blocksReadAt`
  (`Database/BestBlock.hs`): none unless the same answer still has the best
  block. Through hw: `withChainReplacing`.
- A transaction row has no block hash, only a height and a time. Do not tell
  two blocks apart by a time of a transaction against the time of a sync:
  the fake store dates every transaction 14 Nov 2023, whatever its block.
- `refuseAhead` refuses a statement whose last block counted, that of every
  portfolio of the database, is above the block a covered portfolio reached:
  each statement calls it per network, after `refuseBehind`. Through hw:
  `portfolio1LeftOut`, then `portfolio1StoppedAt800000`.
- Tests: a pool of the builders (`savings`, `spending`) never synced, which
  refuses nothing until another pool of its network has a block. `reaching`
  (`Report/TestUtils.hs`) gives one that is in the chain, and
  `reachingStale` one that is stale.
- A pool behind or never synced, through hw: `portfolio1LeftOut`,
  `portfolio1SyncInNovember`, `portfolio1WithAddress`.
- A console block of the manual with the refusal for a day: the day must be
  over when hw runs. Copy a test home and set `time` of `d_b_synced_block`,
  as the last entry of `activity.md` says.

## Checking a page break

- A text lower than 767.89 points runs into the foot of the page or off the
  paper, and is still a mark of the page: "every word is on some page" held
  before the fix of S-36. Count only `textsInRoom` and `wordsInRoom`
  (`Report/TestUtils.hs`). `labelWords` gives words no other text holds.
- Lay out many lengths with `reportPages` and look at the lowest text of each
  page: a `pdftotext` sweep missed a bug. To see a page, a temporary spec
  writes a PDF to the scratchpad; `pdftoppm -r 80 -png`, then read the PNG.
- A change that must leave every report as it is: write sample reports with
  `reportPdf` before and after, and compare the bytes (no clock, no random
  id). A temporary `it` of the Report specs writes them to a folder an
  environment variable names: run it before the first edit, no second build.

## Measuring text

- `textWidth` is a sum of integer glyph advances of the NFC form
  (`TextMeasure`, `Pdf.hs`). Measures add up exactly, so `wrapSpacedText`
  adds them: a word is measured whole, and a long one again character by
  character as it is cut, in NFC form.
- NFC sorts a run of combining marks in a time that grows with the square
  of the run (unicode-transforms): `composed` normalises in pieces of 30
  marks in a row at most, the bound of UAX #15 (Stream-Safe Text Format).
  Time a change of the measure with `e` and 16000 U+0301 in `--holder`.
- Glyph numbers and widths of a test come from a Python script over the
  tables of `fonts/*.ttf`, never from memory.

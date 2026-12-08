# Listings on the screen

What a listing prints around its rows: the title of a section, the line of
an empty listing, the lines the pager keeps, and the row `--after` names.
The memories `listing-paging` and `output-views` have the decisions of the
maintainer.

## Where a fact about the listing comes from

- A fact of the command line that the screen needs (a filter, a cursor):
  read it from the `Command` in `Main.hs`, as `namesFirstStep` and
  `keptTagsOfListing` do, and give `printListing` what it prints. Do not add
  it to `Sections` or `ChunkAt`: some 80 tests build them by position.
- `chunkDoc` serves the tests. `printListing` lays the sections out once
  (`sectionsPrinter`), for the chunk (`chunkOfSections`) and for `tableHead`.

## The title of a section

- Every section of `addresses`, `balances`, `coins`, `txs` and `contacts`
  has its title, in a listing of one section too. `portfolios` and
  `pendingtxs` are one list each, with none. The line of a network that
  never synced (`onceSynced`) stands as a row, without a title.

## An empty listing

- The plain sentence is in `sectionsPrinter`. The line below it, for an
  empty address book or a new portfolio, is `firstStepDoc`, and only
  `printListing` writes it: `responsePrinter` and `--json` do not.

## The pager

- `tableHead` gives the lines less keeps above the rows of a table of one
  section: its title and its header. `printListing` counts them on the
  layout of the screen, and `lessOptions` writes `--header=N`.
- The tests give `hw` a pager that records its options (`paged`, `kept` of
  `Workflow/OutputSpec.hs`). To see what the real less keeps, run `hw` by
  hand under `pty.fork` of Python, with `TIOCSWINSZ` for 10 rows, and type `G`.
- A test that lets the real less open never ends: the terminal of the tests
  is no controlling terminal, so less gets no key, and outlives the minute
  of the helper. Kill `less` and the `spec` binary by hand.

## The row `--after` names

- `sectionOfAddress` (`Database/Address.hs`) refuses an address that two
  sections hold. `contactsListing` reads the cursor with `payeeAddress`, so
  that a legacy address names no row of a Bitcoin Cash section.

## Tests

- A new line above or below the rows of a listing moves literal lines in
  `Cli/PrettyPrinterSpec` (the tests of `chunkDoc`), and in `OutputSpec`,
  `TagSpec`, `ContactSpec`, `PortfolioSpec` and `ShowSpec` of `Workflow/`.
  `haskell-dev test --jobs 14 Workflow Cli` runs them all in 30 seconds.
- In the manual, find the blocks with `grep -n -A4 '^\$ hw \(txs\|coins\|addresses\|contacts\|balances\)' docs/*.md`.

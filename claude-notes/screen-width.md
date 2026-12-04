# The width of the screen

How a view fits a narrow terminal: the breaks between the pieces of a line,
a sentence, a table row, the pager, and the tests at a width. The memory
`output-views` has the ruling of the maintainer.

## The rule that any change can break

- What `hw` prints off a terminal must not change. A new break goes through
  `flow`, `prose`, `spaced`, `columns`, `cellsLine` or `commaList` of
  `Cli/Layout.hs`, or `field`: they break on a screen only (`onScreenBreak`).
- `sentence` and a raw `fillSep` also wrap at 80 columns in a file. Put one
  on a line that was one hard line, and the output of a pipe changes.
- The tests on `renderedLines` do not see that: it lays out with no width
  (`renderPlain`). `linesInFile` and a test through `hw` read the layout of
  a file. Check a new `sentence` with `git diff | grep sentence`.

## How a document knows it is on a screen

- A document reads only the `PageWidth`. `layoutFor` (`Cli/Style.hs`) marks
  a screen by a ribbon fraction of 2, and `screenOf` reads the mark. A file
  is `AvailablePerLine 80 1.0`, `renderPlain` is `Unbounded`.
- A fraction under 1 as the mark takes a column from every line: the layout
  rounds the ribbon down (`remainingWidth` of prettyprinter).
- The width comes from `screenWidthOf` (`Cli/Wrap.hs`). With a pager it is
  the width of the stream the pager prints on, not of the pipe (`withPager`).
- `group` decides on the first line only, and flattens a whole piece. So a
  piece that does not fit moves whole to the next line (`onScreenBreak`).

## Tests

- A layout at a width: `linesOnScreen 40 doc`, and `linesInFile doc` for a
  pipe (`TestUtils.hs`), both pure. `screenFixtures` of `PrettyPrinterSpec`
  lists a view of every kind: a new view added there gets the general tests.
- `hw` on a terminal of a width: `hwOnScreenOf 40` (`HwTestUtils.hs`), which
  sizes the pseudo-terminal with `stty`. `hwOnScreen` gives a terminal of no
  width: `hw` then lays out as for a file.
- A menu counts the lines it drew to move the cursor back up. It counts the
  lines of the layout at the width (`laidOutLengths`, `Cli/Question/Menu.hs`).

## Where a piece moves

- A piece of `cellsLine` or `flow` that holds breaks of its own (a list, a
  styled `prose`) first moves whole to the next line, then breaks inside.
  To keep a list beside a name, join them with `<>`, as `compactPortfolioDoc`.
- The help caps its sentences at 80 columns through `sentence`. Below 60
  columns, `row` and `usageLine` of `Cli/Parser/Help.hs` put the help of an
  option below its names (`besideColumns`).

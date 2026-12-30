# Text from outside

What a label, a description or a message to sign may hold, and how hw shows
a text it did not write. The rulings are in the memories `labels` and
`signed-message-files`.

## What is refused, and where

- A label or a description typed on the command line: `checkTypedText`
  (`Util.hs`). An option reads through `labelReader` (`Cli/Parser/Options.hs`),
  so the refusal is of the parser; `label` checks in `cmdLabel`, and a
  description in `describeActive` (`Commands/Label.hs`).
- A file is read as it is: `WalletFile.hs` and the `set…Description` actions
  of `Database/Portfolio.hs` check nothing. Do not add a check there: a wallet
  file with a tab in a description then fails whole.

## Where a hidden character is written out

- A document: `visibleStream` (`Cli/Style.hs`), for all it prints.
- A message outside a document (`tell`, a question, `warn`, an error):
  `wrapOn` (`Cli/Wrap.hs`), through `visibleLines`, which keeps line breaks.
- A text between quotes hw adds: `quotedText` (`Util.hs`), never `"\""` by hand.
- Words of the store in a message: `storeWords` (`Store.hs`), quoted, line
  breaks written out, cut at 300 columns as written (`quotedStart`: an escape
  counts its columns). A list of the store goes in by its count or its first
  item (`storeError`, `unhealthyStore`).
- A cell of the CSV file or the spreadsheet: `visibleText` in `Export/`.
  Then `formulaGuard` (`Export/Csv.hs`): an apostrophe at the start and after
  each `;`, since a spreadsheet with a decimal comma cuts cells there.
- The journal: `journalSafe`, then for hledger `payeeText` (a `;` ends the
  payee) and `noteValue` (a comma ends a note's value and a tag may follow,
  so every comma is written out; a `[DATE]` anywhere dates the posting).
  ledger 3.3.2 reads neither.
  `transactionName` also names the lines of `report`: no journal escape there.
- The signed message of `signmsg`: on a terminal only, in `responsePrinter`.
  A pipe, `--output` and `--json` keep the bytes.
- The message of a signed message file that `verifymsg` checked:
  `showCheckedMessage` (`Commands/MessageSigning.hs`), on stderr. `answer` of
  `Main.hs` calls it on the screen path, since a command does not know of
  `--json`, whose answer must stay alone.

## Text that a signature does not cover

- A signed message file: `signedMessageBlocksIn` and `holdsOtherKeys`
  (`Keys/MessageSigning.hs`) tell `verifymsg` to warn. A marker form that no
  warning should follow goes in `messageForms`, `signatureForms` or `closingForms`.
- A JSON key written twice: bytewise keeps the first value without a
  word, and gives no tokens. `writtenKeys` scans the text for the keys of the
  outer object, as many times as each is written: for `verifymsg`, and for the
  reply of a program (`replyAnswer`, `Cli/Events.hs`).

## A secret that an error quotes

- Every error goes through `hidingSecrets` (`Util.hs`): `errorDoc` for the
  screen, the JSON of `ResponseError`. A new key form goes in `isSecretWord`.
  The error has already written out hidden characters: `secretPieces` reads
  each escape alone (`escapeAtStart`), so a new form of `escapeOf` goes there.
- A file the user writes by hand may start with U+FEFF: each reader drops it
  with `withoutByteOrderMark` (`Util.hs`), or `fileText` for transaction files.
  `hasSecKeyForm` keeps the exact WIF and minikey forms: the refusals that
  send a key to `--key-file` use it, and their advice is wrong for an `xprv`.

## Tests

- How a spreadsheet reads a CSV file: `soffice --headless --convert-to fods`,
  `HOME` and `-env:UserInstallation` in the scratchpad, and
  `--infilter="Text - txt - csv (StarCalc):59,34,76,1,,0,false,false,false,false,true,0,true"`:
  token 1 the separator (59 `;`), 11 trims spaces, 13 runs formulas. A control without the guard must show the formula.
- How hledger reads a journal: `hledger -f F reg -O csv` (the date of each
  posting) and `hledger -f F tags`; `hledger check --strict` passes on hw's.
- A label with a control character cannot be typed. Import it: write a line
  of BIP 329 to a file and run `importwallet`, as `Workflow/LabelSpec.hs` does
  ("reach the terminal of show").
- To pin all of stderr, name a file relative to the home, where `hw` runs:
  the path of the temporary home would move the breaks of a wrapped line.
- A command that asks for a secret, with its answer on a terminal:
  `hwOnScreenTyped` (`HwTestUtils.hs`). Its lines end with `\r\n`.

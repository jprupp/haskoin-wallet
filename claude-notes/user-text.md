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
- A cell of the CSV file or the spreadsheet: `visibleText` in `Export/`.
- The signed message of `signmsg`: on a terminal only, in `responsePrinter`.
  A pipe, `--output` and `--json` keep the bytes.
- The message of a signed message file that `verifymsg` checked:
  `showCheckedMessage` (`Commands/MessageSigning.hs`), on stderr. `answer` of
  `Main.hs` calls it on the screen path, since a command does not know of
  `--json`, whose answer must stay alone.

## A secret that an error quotes

- Every error goes through `hidingSecrets` (`Util.hs`): `errorDoc` for the
  screen, the JSON of `ResponseError`. A new key form goes in `isSecretWord`.
  `hasSecKeyForm` keeps the exact WIF and minikey forms: the refusals that
  send a key to `--key-file` use it, and their advice is wrong for an `xprv`.

## Tests

- A label with a control character cannot be typed. Import it: write a line
  of BIP 329 to a file and run `importwallet`, as `Workflow/LabelSpec.hs` does
  ("reach the terminal of show").
- To pin all of stderr, name a file relative to the home, where `hw` runs:
  the path of the temporary home would move the breaks of a wrapped line.
- A command that asks for a secret, with its answer on a terminal:
  `hwOnScreenTyped` (`HwTestUtils.hs`). Its lines end with `\r\n`.

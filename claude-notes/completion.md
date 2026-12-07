# Shell completion

What `hw` answers when the shell asks what completes a word: the words of
the request (`Cli/Parser/Completion.hs`), and the form of a word offered
(`offered` of `Cli/Parser/Run.hs`). The memory `shell-completion` has the
decisions of the maintainer.

## What bash does with a word (seen in bash 5.3)

- A word with a quote comes with its quote, `"Coffee sh`, and is not broken
  at a colon or a space between the quotes. bash replaces what follows the
  open quote with the word offered, as it is, and closes the quote itself.
  So such a word is offered through `quotedForBash`, not `escapedForBash`.
- bash closes the quote after a directory and after `ADDRESS:` too, where
  the script asks for no space. The next Tab finds `"my docs/"sav`, quotes
  closed: bash replaces that word whole, so it takes the backslash form.
- `quoteLeftOpen` tells the two cases apart. `shellWord` reads the quotes.

## zsh and fish

- Their requests have `--bash-completion-enriched`. Their words are read
  without their backslashes only, and offered as they are. What they pass
  for a word between quotes was not checked.

## Tests

- `bashCompletion` (`HwTestUtils.hs`) runs the real script and gives
  `COMPREPLY`: what `hw` offers, not what bash writes on the line.
- To see the line, run bash under `pty.fork` of Python with a scratch
  `HOME`, source the script by the full path of the `hw` of the build, and
  `bind -x '"\C-g": printf %s "$READLINE_LINE" > line.txt'`. Type the words,
  a Tab, then Ctrl-G, and kill bash. Never send Enter.

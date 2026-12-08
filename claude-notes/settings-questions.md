# Questions about the settings

The questions hw asks about the keys of `config.toml`: the setup of a first
run (four questions, then the server of each network chosen) and `setconfig`
without an option (one for each setting, and one for the server of each
shown network). The memory `setconfig-questions` has the decisions of the
maintainer.

## Where things are

- `Cli/Question.hs` asks (`askSeveral`, `askOne`, `askEntry`), with menus on a
  terminal (`Cli/Question/Menu.hs`) and typed lines elsewhere. The question of
  each setting is a value of `Cli/Question/Settings.hs`, without a number, on
  the default of hw. `Cli/Setup.hs` and `Cli/SetConfig.hs` give the numbers.
- `setconfig` without an option is `noSettings`. `setConfigAsked` of
  `Commands/Config.hs` turns it into the `SetConfig` of the answers the file
  does not hold yet (`optionsOfAnswers`), in `commandResponse`, before the
  command runs: `journalAfter` and `cmdSetConfig` then see options alone.
- An answer is written when it differs or when the file does not set its
  key (`configFileKeys`): a `Config` cannot tell a key left out from one set
  to its default.

## A new setting of the file

- To read and ask it: its `Setting` in `configSettings` and its reader in
  `configOfText` (`Config.hs`), a question in `Cli/Question/Settings.hs`, a
  line of `askSettings` and of `optionsOfAnswers` (`Cli/SetConfig.hs`).
- To write and show it: a field of `SetConfig` and of `noSettings`
  (`Cli/Command.hs`), a `pure Nothing` or an option in `Cli/Parser/Config.hs`,
  a line of `settingChanges` and of `cmdShowConfig` (`Commands/Config.hs`).
- The count of the questions depends on the networks shown, and is written
  nowhere in `hw`. `keepAll` and `answering` of `Workflow/SetConfigSpec.hs`
  type nineteen lines, for the eight networks a test home shows: a new
  setting adds one, and moves the number of each question after it.
- A setting with a key for each network, as the servers (`host-btc`): a
  `ProposedOfNetwork` in `configSettings`, a list for each network in `Config`
  (`configHosts`) and in `SetConfig` (`hosts`), and a question for each shown
  network in `askSettings`.

## Tests

- The file of a test home sets the default network, the networks shown and
  the eight servers. A first `setconfig` with `keepAll` writes the nine other
  keys. A test of one written key, or of "Nothing changed", runs that first.
- The setup reads four lines, then one for each network of the first line:
  six for the default, `hw home [] ["", "", "", "", "", ""]`. With fewer, the
  input ends before the answer and nothing is written. On a terminal, each
  server is a step that waits for "Server of NET, or none [".
- One network shown: the default network is not asked (`askOneIfSeveral`,
  `Cli/Question.hs`), in the setup and in `setconfig`. A test then types one
  line less and presses Enter on one menu less, or waits 60 seconds.
- A typed prompt longer than 80 columns is wrapped, and a test that keeps the
  lines ending with `] ` loses its start: the home of `withHome` shows eight
  networks, so call `setShownNetworks home ["btc", "bch"]` first.
- On a terminal (`hwAtKeyboard`), a menu is ready at "Enter confirms." and a
  written answer at the start of its prompt, as in "Gap, from 1 to 1000 [".
  A step that waits for a prompt hw never writes takes 60 seconds to fail:
  after a change of a prompt, run this spec alone before the whole suite.
  A failure of `setconfig` is an answer: `Error: ...` on the output, not on
  the terminal, where the failure of the setup goes.
- What a user sees on a terminal, for a block of the manual: run the `hw` of the
  build under Python `pty.fork()` with `NO_COLOR=1`, write the keys of each
  question after a short wait, and read the escape codes out of what comes.

# Hidden networks

What `hw` does with a network whose key `host-NET` is `none` or missing: the
answers, the refusals and `verifymsg`. The memory `hidden-networks` has the
decisions of the maintainer.

## The key of a network

- One key says both: `NetworkHost` (`Config.hs`) is `HiddenNetwork`,
  `OfflineNetwork` or `ServedBy`. `hostOf`, `isShown`, `shownNetworks`;
  `networkServer` gives a server for `ServedBy` alone. `def` hides every
  network: a test that needs btc and bch shown takes `newConfig`.
- `configOfText` reads the keys one by one. `configOfFile` adds the checks of
  several keys: no network shown, a hidden default network. `readConfig` and
  the reader of completion call `configOfFile`; a test of one key, the other.

## Where a hidden network is left out

- A new view, answer or lookup filters with `onShownNetworks` (`Config.hs`).
  What the user names that is on hidden networks alone goes through
  `shownAmong` (`Commands/Scope.hs`), which refuses with `onHiddenNetworks`.
- A new command with `--network` gets a line in `networkNamedBy`
  (`Cli/Command.hs`), which has no wildcard. `refusedNetwork` refuses a hidden
  network there before the command runs. `setconfig` and `verifymsg` answer
  `Nothing` on purpose.
- An address typed that no wallet has: `readingNetworks` (`Keys.hs`) gives it
  on each network that reads it. `notGeneratedOrKept` and `signerAddress`
  branch on it. A new contact goes by `contactChoice` (`Commands/Contact.hs`).
- `sync` and `recover` start from `shownNetworks cfg`: a hidden network is
  never asked about, and is not named.

## Where a hidden network is told

- `portfolios`: `viewOfPortfolio` (`Commands/Answer.hs`) drops the hidden
  networks of `portfolioView` and sets `viewUsedOnHidden`. `compactPortfolioDoc`
  writes "nothing on the shown networks" from it. `portfolioView` alone leaves
  it false.

## Tests

- `Workflow/HiddenNetworksSpec.hs`. The home of a workflow test shows every
  network: `setShownNetworks home [...]` writes `none` for the others. A
  network shown again gets the store of the home back (`storeUrlFile`). A
  unit test takes `showingEveryNetwork` or `showingNetworks` (`TestUtils.hs`).
- A field added to `ResponseRecover` is positional in some 25 places:
  `Cli/Response.hs`, `Cli/PrettyPrinter.hs` and its `NextSteps.hs`,
  `Commands/Portfolio.hs`, `Commands/Backup.hs`, `Arbitrary.hs`,
  `Cli/ResponseSpec`, `Cli/PrettyPrinterSpec` and `Workflow/TestUtils.hs`.

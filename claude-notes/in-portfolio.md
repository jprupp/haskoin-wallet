# The portfolio a program names

What covers `--in-wallet` and `--in-portfolio`: the two options with which a
program that runs `hw --json` names the portfolio of one command, in place
of the active portfolio. The contract is `hw-requests.md`, request 06, in the
coordination folder of the desktop app.

## A command that works in a portfolio

- It calls `workplaceOf cfg` (`Commands/Scope.hs`) first in its transaction,
  and hands the `Workplace` (`Database/Portfolio.hs`) to what it calls:
  `requireWorkPortfolio`, `workRef` for the answer, `namedPortfolio`. It never
  calls `activePortfolio…`: a `grep` of `src` for it lists the few that may.
- A new command: `worksInOnePortfolio` (`Cli/Command.hs`) has a case for each
  command and no default, so the build stops until it is named. `True` there
  is a promise that the command reads nothing of the active portfolio. An
  option can decide, as `--contact` of `label`, `tag` and `untag` does.
- The options are of the program, not of a command (`GlobalOptions`,
  `Cli/Parser.hs`). `Main.hs` puts them in `configInPortfolio`.
- A sentence that advises a command for a command line with the options: add
  `inSamePortfolio` (`Commands/Label.hs`), whose `--json` the two need, and do
  not call the portfolio "active" (`workPortfolioWords`). Every hint of `label`
  does so (`describeCommand`). `tag` with one word never has the options.

## A refusal with notinportfolio

- Something the user named: `heldAt work what portfolioOf found` keeps what
  the portfolio named has and refuses with where the rest is; `notInNamed`
  builds the sentence alone.
- A lookup that refuses a name of nothing in its own words: wrap it in
  `unknownAs` (`Commands/ShortId.hs`), which gives that sentence the reason.
  It matches the text of the sentence: pass the same string to both.
- A transaction of a file: `transactionPool cfg work part`
  (`Database/PendingTx.hs`), with `Payer` for a command that acts and
  `PayerOrPayee` for one that shows, and for a sweep. A pending one by its
  hash: `pendingTxNamed cfg work`, which calls `refusePendingElsewhere`.
- A coin of `lockcoin`, `unlockcoin`, `show`: `walletCoinRowAt`
  (`Commands/ShortId.hs`) only. `walletCoin` takes the `Workplace` and
  chooses the network among the rows of the portfolio named: a wallet file
  can give two portfolios the same public key, and then the same outpoint.
- A signed sweep spends no coin of a portfolio: without its pending copy,
  `broadcast --input` and `importtx` refuse it as `Payer`.

## Tests

- `Workflow/InPortfolioSpec.hs`, on two portfolios of one wallet (`bothPaid`,
  `inPortfolio0`, `inPortfolio1`). `failureOf` (`Workflow/TestUtils.hs`) gives
  the reason and the sentence of a refusal. `namedOnLine` (`TestUtils.hs`)
  gives what a command line names, for `Cli/ParserSpec.hs`.
- "The other portfolio is as before": compare its `addresses`, `coins` and
  `pendingtxs` with its own options. `pendingtxs` without them lists every
  portfolio, and `txs` shows the label of an address of the other portfolio
  in a transaction that both hold.
- A `switch` while a command with the options waits for its server is
  refused with `databasebusy`: the command holds the lock of the commands for
  all its work (`database.md`). The test pins that refusal, and that the
  command ends in its portfolio. The `Workplace` is still read once.

# Notes on haskoin-wallet

Read a file before any work on what its line names. The `notes` skill of jprupp/haskoin says how
the notes are kept.

- `working.md`: at the start of any task.
- `tags.md`: tags, change tags, tag locks, `--tag` filters.
- `address-book.md`: contacts and their commands.
- `payments.md`: building a payment, pending transactions, change.
- `sending.md`: handing a transaction to the store, a sending that fails.
- `transaction-view.md`: how a transaction is shown, before signing too.
- `transaction-files.md`: reading, signing, sending a transaction file.
- `sweeps.md`: `sweep`, `preparesweep`, `signsweep`.
- `wallet-files.md`: `importwallet`, `exportwallet`, BIP 329 records.
- `networks.md`: code that holds a network, an address, a transaction; JSON.
- `database.md`: schema changes, the bytes of a row, new queries, the lock, a read-only command.
- `coins.md`: coins in `sync`, `lockcoin`, replaced payments.
- `listings.md`: section titles, empty listings, pager, `--after`.
- `address-gap.md`: the gap of `receive`, the address scan of `sync`/`recover`.
- `sync-chain.md`: kept blocks, a server on another chain, `--new-chain`.
- `balance-views.md`: `portfolios`, balances in `sync`, `balances`, `addresses`.
- `hidden-networks.md`: shown and hidden networks, `host-NET` none or offline.
- `mnemonic-sheets.md`: `mnemonicsheet`, PDF pages laid out by hand.
- `pdf-reports.md`: the layout of `report`, page breaks, text widths, the sync a statement, `exportjournal` or `exportsheet` goes by.
- `activity.md`: `activity`, the figures of a month, where they stop, the cut of a period by blocks, its cost.
- `amounts.md`: units, `--unit`, btc and bch.
- `settings-questions.md`: first-run setup, `setconfig` questions, new config keys.
- `servers.md`: the server of a network, `--host`, the health check.
- `indexer.md`: the indexer of hw, `local`, its six commands, the systemd unit.
- `restructuring.md`: splitting or moving modules.
- `command-line.md`: refusing a command line, mistyped commands.
- `completion.md`: Tab completion, the bash, fish and zsh scripts.
- `json-answers.md`: a key of `--json`, tests of whole answers, the examples for the app, the memory of a long answer, `sync --events`.
- `screen-width.md`: narrow terminals, line breaks, layout tests.
- `user-text.md`: what labels, descriptions, messages may hold; signed message files.
- `terminal.md`: hidden input, pasted secrets, Ctrl-C, Ctrl-Z, kill, the pager's signals.
- `tests.md`: writing or debugging a test, regtest pods, CI-only failures.
- `in-portfolio.md`: `--in-wallet`, `--in-portfolio`, a command that reads the active portfolio.

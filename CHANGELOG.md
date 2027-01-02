# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](http://keepachangelog.com/en/1.0.0/)
and this project adheres to [Semantic Versioning](http://semver.org/spec/v2.0.0.html).

## [0.10.0] - 2026-12-31

These changes will be released as version 0.10.0. Most of `hw` was rewritten
for this version. It replaces single accounts with wallets and portfolios, and
the commands work in one active portfolio, which `switch` changes. It adds
native SegWit addresses, backups in shares, PSBT files, coin control and fee
bumping. It does not read the database of an earlier version, and many
commands and options have new names, so read
[Before you upgrade](#before-you-upgrade) first.

### Before you upgrade

- **`hw` 0.10 does not read the database of 0.9.** It keeps a new database,
  `~/.hw/portfolios.sqlite`, and leaves `~/.hw/accounts.sqlite` as it is.
  Create the wallet again from its mnemonic. `recover` finds the portfolios
  that were paid. The manual names the commands, for a mnemonic kept offline
  too, under
  [Upgrading from an earlier version](docs/upgrading.md).
- **Labels, account names and pending transactions are not carried over.**
  `hw` 0.9 can still show them from the old file.
- **Accounts become portfolios.** A portfolio holds every account of a
  mnemonic at one account index, on every network and with both types of
  address. No command takes `--account` any more. A script that worked on one
  account runs `hw switch N` before its commands.
- **The files of 0.9 are not read.** Transaction files are now PSBTs, so
  prepare a pending transaction again. Account files are now wallet files, so
  write them again with `exportwallet`.
- **Scripts that call `hw` need checking.** Many commands and options were
  renamed, and many answers changed. See [Renamed](#renamed) and
  [Removed](#removed).
- **The settings are in a new file.** `hw` reads `~/.hw/config.toml` and no
  longer reads `~/.hw/config.json`. Run `hw` alone first, which sets the new
  file up. Then set again what you had changed. The manual shows the new file
  under [The configuration file](docs/configuration.md#the-configuration-file).
- **The server is set for each network.** The key `host` is gone. A server of
  your own is now named with `hw setconfig --host btc=URL`, with the full
  address of the haskoin-store of that network: `hw` no longer adds the name
  of the network to it.
- **`hw` asks no server that the configuration file does not name.** The
  public server is no longer a default. The setup proposes the indexer of
  `hw`, or the public server for the networks you choose. A network without a key is hidden, and `sync` and
  `recover` leave it alone.
- **A server of your own must be Haskoin Store 4.** `hw` 0.10 works with no
  older haskoin-store. Haskoin Store 4 reads the chain from a node of your
  own, over its RPC, so a server that only connected to the peers of the
  network must be set up again.
- **The test networks are hidden.** Show one before you use it: give it a
  server, as in `hw setconfig --host btctest4=URL`.
- **A passphrase with accents is now normalized**, as BIP39 asks. A wallet
  that an earlier version made from such a passphrase has other keys. Move
  its funds with `hw` 0.9.
- **A mnemonic split into parts with `--split` is no longer read.** Move its
  funds with `hw` 0.9.
- **An old `~/.hw` keeps its permissions.** Earlier versions often left it
  readable by other users. Make it private with `chmod 700 ~/.hw` and
  `chmod 600 ~/.hw/accounts.sqlite`.
- **The license is now MIT**, the license of haskoin-core. Released versions
  stay under the Unlicense.

### Added

Wallets and portfolios:

- **Wallets and portfolios.** `hw` keeps a wallet for each mnemonic, and
  portfolios in each wallet. A portfolio holds every account of the mnemonic
  at one account index. It covers Bitcoin, Bitcoin Cash and their test
  networks, with legacy and native SegWit addresses. With one mnemonic, you
  work in `portfolio0` of `wallet0` and never create an account. `portfolios`
  lists each wallet with its fingerprint, and its portfolios under it.
- **The active portfolio.** The commands work in one portfolio, which the
  database keeps. `switch` changes it, as in `hw switch 1 --wallet 0`.
  `--network` and `--type` pick an account in it. A command given a
  transaction, a coin or an address finds its portfolio by itself. A payment
  between two portfolios names the address of the other one by its path, as
  in `bip84/0/5 of portfolio1`.
- **Shown and hidden networks.** The key of each network in the
  configuration file says whether `hw` shows it, and which server it asks: an
  address, `local` for the indexer, `offline` for no server, or `none` to
  hide the network. The setup shows `btc` and `bch` unless you choose others,
  and leaves the six test networks out of every answer.
- **Native SegWit addresses**, as BIP84 derives them, with
  `receive --type bip84`. Their payments pay about 40% less in fees. Bitcoin
  Cash keeps `bip44` addresses only.
- **Backups in shares**, in the SLIP39 format, with
  `newportfolio --shares N --threshold T`. Any T of the N shares rebuild the
  seed. Every command that asks for a mnemonic takes shares too.
- **A sheet to write a mnemonic on.** `mnemonicsheet` writes a PDF file to
  print, with a numbered line for each word of a mnemonic, or a page for each
  share of a backup. `newportfolio` writes one for each new wallet into
  `~/.hw/mnemonic-sheets`. A sheet is blank: it never holds a word.
- **A master private key in place of the mnemonic.** Every command that asks
  for a mnemonic takes the master private key of the wallet too, as BIP32
  writes it, with no passphrase after it. A signer can then sign from a file
  that holds this key alone, as in `hw signtx NOSIGHASH < FILE`.
  `newportfolio --show-master-key` prints this key for a new mnemonic, and
  `checkmnemonic --show-master-key` for a wallet you have already.
- **`recover`** finds the portfolios of a mnemonic that were paid, on every
  network, then creates and syncs them. It also tells of funds at paths `hw`
  cannot spend from, such as wrapped SegWit and Taproot accounts.
- **Output descriptors** (BIP380). `portfolios --verbose` shows each account
  as a descriptor, and with its zpub or xpub.
- **Wallet files in the BIP329 format.** `exportwallet` writes the wallets with
  their labels and locked coins. `importwallet` reads them back, and also
  takes the labels of a BIP329 file of another wallet. A file never changes a
  label you set and never unlocks a coin: `importwallet` lists what it left
  aside for you to review.
- **Automatic backups.** `hw` copies the database into `~/.hw/auto-backups`
  after each command that adds a wallet or a portfolio. It copies the labels
  after each command that changes them. It copies both before
  `deletewallet`, `deleteportfolio` and `restoredatabase`. It keeps the
  copies by their age, for up to a year. `showbackups` tells how many there
  are and how old the newest is.
- **A damaged database.** When SQLite cannot read the database, every command
  names the newest backup and the command that restores it. `restoredatabase`
  puts the backup in place of the damaged file, which it moves into
  `~/.hw/broken-databases`. A restore that fails leaves the damaged database
  where it was.
- **`deletewallet`** deletes a wallet with all of its portfolios.
  `deletewallet` and `deleteportfolio` back up the database before they
  delete.
- **`label` describes a portfolio or a wallet, and labels transactions.** The
  prepare commands take `--label`.
- **A setup on the first run.** Plain `hw` asks which networks to show, the
  default network, the default type of address, whether to keep a journal
  for ledger, and where `hw` learns about the chain: from its own indexer,
  or from a server for each network chosen. It writes the
  configuration file from the answers. A command run before it is refused.
- **The configuration file is now TOML**, so that it can hold comments. It
  lists every setting as a comment, with its values and its default.
  `setconfig` changes a value in place and keeps the rest of the file.
  Without an option, it asks a question for each setting, starting on the
  value `hw` has now, and writes every answer. `showconfig` shows the
  settings and the active portfolio.
- **An indexer that `hw` runs on your computer.** `hw startindexer` sets up
  an index of the accounts of your wallets and a node of the network, which
  `hw` downloads when it is not installed. No server then sees your
  addresses. The indexer runs in the background as a service of systemd.
  `host-btc = "local"` has `hw` ask it. `indexerstatus` shows its state, with
  a bar of how far its sync is. `stopindexer`, `resyncindexer`,
  `deleteindexer` and `runindexer` look after it.

Addresses:

- **`show`** shows one thing of the wallet. It takes the path of an address,
  an address, a transaction, a coin or a file. The file can be a transaction
  file, a wallet file or a copy of the database. On the offline computer,
  `show bip84/0/3` checks the address the online computer gave out.
- **QR codes.** `receive` and `show` show an address of the wallet as a QR
  code on the terminal, with the address again under the code.
- **`balances`** lists the addresses that hold coins, with a total for each
  network.
- **Coins that hold tokens are kept safe.** A coin of Bitcoin Cash that holds
  tokens (CashTokens) is listed and counted, and `hw` never spends it, in a
  payment or in a sweep: its tokens would be destroyed. Move it with a wallet
  that handles tokens, with the same mnemonic.
- **Tags.** `tag` puts one-word tags on addresses and transactions, such as
  `kyc` or `rent`, and `--color` gives a tag a colour. The listings show them,
  and keep the rows of a tag with `--tag` and `--address-tag`. `--untagged`
  keeps the rows without a tag, so `txs --untagged` lists what is left to
  sort. `untag`, `tags`, `renametag` and `deletetag` manage them.
  `exportwallet` and `importwallet` carry them.
  `--tag` on `send`, `sendall`, `preparetx` and `preparesendall` tags a
  payment as it is made.
  The statements of `report`, `exportjournal` and `exportsheet` take `--tag`
  and `--untagged` too, for a statement, a journal or a spreadsheet of one tag.
  `tag --with-change` also tags the change down the chain of the payments of
  an address, and `untag --with-change` takes the tags off it.
  `tag TAG --lock-coins` makes a tag lock its coins, those that arrive later
  too: only a payment with `--spend-from-tag TAG` spends them, so everyday
  payments never take from savings. `tag TAG --unlock-coins` frees them.
  A payment that would spend coins of different tags together, such as `kyc`
  and `p2p`, names the groups and asks first. `--yes` answers for a script.
- **An address book.** `newcontact` keeps an address of somebody else with a
  label and tags, and `contacts` lists them, each address in one piece and in
  groups of four characters. A transaction shows such an address underlined,
  with its label, and the Tab key writes it where a payment takes a recipient.
  `label`, `tag`, `untag` and `show` take a contact by its address, and
  `txs --address-tag` lists the transactions at the contacts of a tag.
  `exportwallet`, `importwallet` and `exportsheet` carry the address book.
  The CSV files of transactions and the spreadsheet name the contact of an
  address beside it.

Payments:

- **`send` and `sendall`** prepare, sign and send a payment in one command.
  They need the mnemonic on the online computer. `preparetx`, `signtx` and
  `broadcast` stay the way to pay from cold storage.
- **`sweep`** prepares, signs and sends a sweep in one command. It reads the
  private keys on the online computer. `preparesweep`, `signsweep` and
  `broadcast` stay the way to sweep with the keys kept offline.
- **A payment sent is in the wallet at once.** `send`, `sendall`, `sweep` and
  `broadcast` sync the portfolios of the transaction once it is sent. Its
  change is there for the next payment, with no `sync` in between.
- **`sync` sends again a payment that the server stopped listing.** A node
  may drop an unconfirmed payment. `sync` then keeps the payment pending, with
  its coins held, and sends it again.
- **`preparesendall`** pays all the coins of a portfolio on a network. It asks
  about the coins worth less than their fee.
- **Coin control.** `--coin` and `--spend-from` choose the coins to spend, and
  `--spend-from-tag` the coins at every address that has a tag.
  `--min-conf` and `--coin-type` narrow them down. `lockcoin` and
  `unlockcoin` keep a coin from being spent. `signtx` and `broadcast` refuse
  a transaction that spends a locked coin, of `lockcoin` or of a tag.
- **Coin selection strategies**, with `--strategy`. The default,
  `least-waste`, keeps the coins that waste the least fee.
- **Fee rates of the network.** `fees` shows the rates of recent blocks, and
  `--fee-rate low`, `median` or `high` takes one of them. Without
  `--fee-rate`, the prepare commands ask. There is no default rate any more.
- **Fee bumping.** `bumpfee` replaces a stuck Bitcoin payment with one that
  pays a higher fee. The Bitcoin transactions `hw` builds are now marked
  replaceable (BIP125). `txs` and `show` name the transaction that replaced a
  dead one. A pending replacement locks the coins of the payment it replaces.
- **Where the change goes.** `--change-back ADDRESS` sends it to an address of
  the portfolio, and `--change-back largest` or `smallest` to the address of
  the largest or the smallest coin spent. `--change-type` sets the type of a
  new change address. `--tag-change` gives a new change address the tags that
  every coin spent has, so the change of a tagged group stays in it.
- **PSBT files** (BIP174). A hardware wallet or another wallet can sign them in
  place of the offline computer. `hw` reads, signs and sends the PSBTs of
  other wallets too. `exporttx --raw` writes a signed transaction alone, in
  hexadecimal, for Bitcoin Cash Node and other programs that do not read them.
- **Signed messages.** `signmsg` signs a message in the Bitcoin Signed Message
  format, and `verifymsg` checks it. The offline computer signs by path, such
  as `bip84/0/3`. The message can be the text of a file.

Using `hw`:

- **Listings in three views.** The compact view gives two lines for each
  transaction or coin, `--verbose` every detail, and `--tabular` a table. On a
  terminal they go through a pager. `addresses`, `balances`, `coins` and `txs`
  list a whole portfolio, in a section for each network. `txs` shows the
  balance after each transaction. `--reverse` lists the rows in the reverse
  order. The keys `listing-view` and `listing-reverse` set the defaults.
- **Views that fit the terminal.** `hw` lays out what it prints for the width
  of the terminal, down to 40 columns: a line breaks between two of its
  parts, and an amount, an address or a label stays whole. A table keeps its
  rows whole and scrolls sideways. In a pipe or a file, the lines are the
  same whatever the terminal.
- **A transaction shown before a question.** A transaction taller than the
  terminal goes through the pager before `hw` asks for a mnemonic or a yes.
  Every view of a transaction lists its recipients and its change before the
  coins it spends, so the first screen of the pager shows them.
- **Addresses of the wallet are named by their path**, such as `bip84/0/3`.
  Transactions show them and their labels in blue.
- **Spreadsheet exports.** `--csv FILE` writes a listing to a CSV file.
  `exportsheet FILE` writes the listings of every portfolio to an OpenDocument
  spreadsheet, a tab each.
- **A journal for ledger.** `exportjournal FILE` writes the transactions of
  every portfolio to a journal of double-entry accounting, in the format of
  the ledger command line tool. A portfolio is an account, a fee is an
  expense, and a payment between two portfolios is one entry. With
  `setconfig --journal`, `hw` keeps that journal in `~/.hw/portfolios.ledger`
  and writes it again after each command that changes it. A tag can stand for
  an account: the table `journal-accounts` of the configuration file files
  the payments with a tag, and those to or from a contact with it, under an
  account such as `Expenses:Housing:Rent`.
- **PDF reports.** `report FILE --balances` writes a balance statement to a
  PDF file, for a tax office or an accountant: the balance of each asset, of
  each portfolio and of each address that holds coins. `--date YYYY-MM-DD`
  gives the balances at the end of a day in the past, such as the last day of
  a year. `report FILE --transactions` writes an account statement, as a bank
  sends one: the transactions of each portfolio over the month that is
  running, or from `--from` to `--to`, with the balance after each, between an
  opening and a closing balance. `report FILE --payment TXID` writes a payment
  confirmation, for the person you paid or for your books: what one
  transaction paid, to which addresses and on which day, with its block.
  A payment you received gets a receipt. `--wallet` and `--portfolio` narrow a
  report down to one wallet or to one portfolio. `--holder` names the holder,
  and `--price` with `--currency` adds values at prices you give. The file
  carries its fonts.
- **Monthly activity.** `activity` shows what the active portfolio received,
  sent and held in each of the last months, with the figures of an account
  statement. With `--json`, it also gives the balance of each day, for a
  program that draws it.
- **Short ids.** The first 8 digits of a hash name a transaction or a coin, as
  in `a1075db5:1`, wherever the whole hash does.
- **Tab completion** in bash, zsh and fish. It completes commands, options,
  wallets, portfolios, coins, addresses, tags and pending transactions.
- **Units of amounts.** `--unit btc|bch|bit|sat` sets the unit, and the key
  `unit` its default. An amount can carry its own unit, as in `1000sat`.
- **Bitcoin Cash amounts are in `bch`.** `hw` no longer shows them as `btc`.
  A payment refuses an amount or a `--unit` in the coin of the other chain, as
  in `ADDRESS:0.5bch` on Bitcoin.
- **`sync` and `recover` tell more.** A status line shows what they are doing.
  They say what is wrong with a server that is not healthy. `sync` names each
  transaction the server did not publish again, and gives the `deletetx` that
  frees its coins.
- **A new help**, with a colour for each kind of thing to type. A command that
  asks for a mnemonic or private keys has a colour of its own: magenta when it
  can run on an offline computer, yellow when it needs the server. A help
  longer than the screen goes through a pager.
- **A command line that `hw` cannot read gets its reason**: the option given
  twice, the two options that cannot go together, or the closest commands and
  options to a mistyped one.
- **A reason for a program.** With `--json`, a failure that a program can
  act on has one word under `reason`, such as `databasebusy` or `serverdown`,
  beside its sentence. A program no longer reads the sentence to choose what
  to do.
- **A logo.** The name `hw` as its bits, a row of eight squares for each
  letter. The help of `hw` starts with it, and each PDF report has it at the
  top right of its first page.
- **The progress of a sync for a program.** `sync --json --events` writes
  what it is doing on stderr, one JSON object a line, and puts its question
  there. The program answers with one line on stdin.
- **The portfolio a program names.** With `--json`, `--in-wallet` and
  `--in-portfolio` name the portfolio that one command works in, in place of
  the active one. So a `switch` in a terminal does not change where a program
  works.
- **The time of the last sync.** `portfolios --verbose` says when each
  portfolio last synced on each network, and which block it reached. So does
  `portfolios --json`, for a program that shows the wallet before a sync.
- **An `hw` for another computer.** `scripts/static-build.sh` builds an `hw`
  with the secp256k1, zlib and GMP libraries inside. One file is then enough
  on a computer that lacks them, such as the offline one.

### Changed

- **`newportfolio` replaces `mnemonic` and `createacc`.** It makes the
  mnemonic and a whole portfolio in one step. `newportfolio --existing` asks
  for the mnemonic and the passphrase twice, so a typo cannot create a
  portfolio of another seed. It warns when the mnemonic is of no wallet of a
  database that has one, and with `--match` it refuses such a mnemonic.
- **`sync` replaces `syncacc` and `discoveracc`.** It syncs every portfolio on
  every network, and the first sync of a portfolio finds its used addresses.
  It looks 20 addresses past the last used one, as a restored wallet does, so
  two computers with the same mnemonic find the same payments. When the server
  of one network is down, `sync` still syncs the others, then exits with an
  error.
- **Each network has a server of its own.** The keys `host-btc`, `host-bch`
  and so on replace `host`. Each holds the full address of the haskoin-store
  of its network, which `hw` asks as it is, so a haskoin-store needs no proxy
  in front of it. `setconfig --host NETWORK=URL` sets one, and `none` leaves
  a network without a server. A network has no server until the file names
  one, so no server sees an address that you did not choose to ask it about.
  `sync` refuses a store of another network than the one it asks about. An
  address with a user and a password is refused: `hw` sends neither.
- **`hw` needs Haskoin Store 4.** It supports no older server. It asks the
  server through haskoin-client, the client library of Haskoin Store, in
  JSON, so `hw` 0.9 does not work with such a server. It reads the health
  report of Haskoin Store 4 as a list of checks, and says in its own words
  what a server that is not healthy reports as wrong. It takes the answer of
  the store to a transaction it hands on: 202 when its node took it, and 400
  with the reason of the node when the node refused it. It follows no
  redirect: it asks the address that the configuration names, and no other.
- **`hw` explains what the server answered.** It shows the errors of the
  server, and why `broadcast` could not publish a transaction. It said only
  the name of the error before.
- **A transaction is shown as its portfolio sees it**, as `Incoming`,
  `Outgoing` or `Internal`.
- **`txs` and `coins` list in the order of the chain**, the newest first. The
  unconfirmed transactions or coins come first.
- **Transactions are built as most wallets build them.** They are version 2,
  with a lock time near or below the current block height. Fees and sizes are in
  virtual bytes (sat/vB), and a fee rate that is not a whole number shows one
  decimal. Each output takes the dust limit of its kind of address.
- **`--min-conf` defaults to 0.** An unconfirmed coin can be spent when the
  wallet made its transaction. A payment from someone else waits for a
  confirmation.
- **The commands that delete ask first.** `deleteportfolio`, `deletewallet`,
  `deletetx`, `deletetag` and `deletecontact` say what is about to go, and
  delete only after a yes. `--yes` answers in advance, for a script.
- **`hw` asks before it takes a fee rate above 100 sat/vB.** `--yes` takes
  such a rate as a number only: it refuses one that `low`, `median` or `high`
  got from the server. `hw` refuses a transaction without a fee.
- **A payment refuses an address given twice.** It is most often an address
  pasted twice, which would be paid twice. `--repeat-address` on `send`,
  `sendall`, `sweep` and the commands that prepare them pays the address in
  several outputs, each a coin of its own. A transaction that pays an address
  in several outputs is shown with a line for each output.
- **`preparesweep` asks about the coins worth less than their fee**, as
  `preparesendall` does. It swept them without a word, and each one lowered
  what the sweep paid.
- **`signtx` and `signsweep` show the transaction before they ask for the
  secret**, in full: every address it spends from and every address it pays,
  each with its amount.
- **The private keys of a sweep take several lines.** `signsweep` and
  `preparesweep --key-file -` read a list of keys pasted on a terminal, and a
  key file on a pipe. They read one line before.
- **`backup` copies the whole database**, labels and pending transactions
  included. Without a file, it writes the copy into `~/.hw/user-backups`,
  where `hw` removes nothing.
- **`restoredatabase FILE` replaces `restore`.** It puts a copy of the
  database back, whole, once you confirm. It backs up the database it
  replaces first, so a restore can be undone.
- **Only one command changes the wallet at a time**, for its whole run. A
  second one waits three seconds, then stops without having done anything: a
  script that reads the reason `databasebusy` can run it again. The listings,
  `tags`, `showconfig` and `show` do not wait: they answer while a `sync`
  runs, with the wallet as it was before it.
- **`hw` never overwrites a file**, and a crash leaves no half-written file.
- **New mnemonics take their entropy from `/dev/random`** where the system has
  one. `hw` refuses entropy with a visible pattern.
- **The tests on regtest chains run the programs of haskoin's Nix
  flake.** Bitcoin Core, Bitcoin Cash Node, Valkey and Haskoin Store 4 come
  from one pinned commit of jprupp/haskoin and run in Podman, so the computer
  needs no Nix. A variable for each names a program to run without Podman.
- **On Bitcoin Cash, `hw` pays a CashAddr address only.** A legacy address is
  valid on Bitcoin too, and does not say which chain the payee uses. `hw`
  refuses it as a recipient of a payment, as a destination of a sweep and as
  a new contact, and gives its CashAddr form to copy.

### Renamed

| 0.9 | 0.10 |
|---|---|
| `mnemonic`, `createacc` | `newportfolio`, and `newportfolio --existing` for a mnemonic you have |
| `accounts` | `portfolios` |
| `renameacc` | `label portfolio DESCRIPTION` |
| `deleteacc` | `deleteportfolio`, and `deletewallet` for a whole wallet |
| `exportacc`, `importacc` | `exportwallet`, `importwallet` |
| `--account NAME` | The active portfolio, which `switch N` changes, with `--wallet N` for another mnemonic. `--network` and `--type` pick an account in it. |
| `syncacc` | `sync` |
| `discoveracc` | `recover`, which now finds every paid portfolio |
| `testacc` | `checkmnemonic` |
| `sendtx` | `broadcast` |
| `reviewtx FILE` | `show FILE` |
| `addrs`, `addrs --internal` | `addresses`, `addresses --change` |
| `version` | `hw --version` |
| `--satoshi`, `--bit` | `--unit sat`, `--unit bit` |
| `--fee` | `--fee-rate` |
| `--minconf` | `--min-conf` |
| `--recipientpay` | `--recipients-pay` |
| `--offset`, `--limit` | `--after ROW`, `--max N` |
| `--sweepfrom`, `--sweepto` | `--sweep-from`, `--sweep-to` |
| `--prvkeys` | `--key-file` |
| `--addrfile` | `--address-file` |
| The network `bchtest`, the testnet3 of Bitcoin Cash | `bchtest3`, as haskoin-core and haskoin-store name it |

`label` now takes the address, or its path such as `bip44/0/3`, instead of its
index.

### Deprecated

- **The testnet3 of Bitcoin, `btctest`.** It still works. Bitcoin Core has
  deprecated testnet3, and haskoin-core will remove the network. `hw` will
  remove it then. Test on `btctest4` instead.

### Removed

- `restore`, and the backup files that `backup` 0.9 wrote. A backup is now a
  copy of the database, and `restoredatabase` puts it back.
- `rolldice`. Roll real dice and type them in with `newportfolio --dice`.
- `--split`. Use backups in shares instead.
- `--dust`. Each output takes the dust limit of its kind.
- `createacc --network` and `createacc --derivation`. A portfolio has an
  account on every network.
- The import of a single account, such as an extended public key or an output
  descriptor. `importwallet` reads whole wallets, as `exportwallet` writes
  them.
- The key `database-file` of the configuration. The database is always in
  `~/.hw`. To keep it on another disk, make `~/.hw` a link to a directory
  there.
- The key `recovery-gap` of the configuration. Raise `gap` for one sync
  instead.

### Fixed

- **The address of a server without a slash at the end now works.** Every
  call to a server such as `http://localhost:3000` failed before.
- **`sync` sees a replacement that pays the same amount to the same address.**
  It showed the replaced transaction as dead, and kept its coin.
- **A sweep of a coin of an uncompressed key pays the fee rate asked.** Its
  fee came out too low, and a node could refuse the sweep.

### Security

An independent review of 0.9.4 and a security review of 0.10.0 led to these
changes:

- **`hw` checks the server's answers.** It refuses data about addresses and
  transactions it did not ask about, and a raw transaction other than the one
  it asked for. It checks each coin against the transaction it comes from. It
  refuses a block height that no chain reaches, which would make a payment
  wait for a date, and a time that no block can have. It reads no answer of
  more than 64 MiB, and `sync` stores the transactions a hundred at a time,
  so a long history no longer fills the memory.
- **The server of `bch` does not learn your Bitcoin addresses.** `recover`
  searches the `bip44` accounts of Bitcoin on Bitcoin Cash only when `bch`
  has the server of `btc`, or the indexer of `hw`. `--bitcoin-accounts`
  searches them with any server.
- **Every command checks the health of the server first.** No command reads
  a fee rate, a block or a transaction from a server that fails the check,
  such as the server of another network. Before `sync` marks a
  transaction as dead, it reads it again between two more checks, a second
  apart from each, and refuses a server that lost transactions meanwhile. A
  Store must be of a version that says so in its health report.
- **`hw` asks before it follows a server that may lie.** `sync` and `recover`
  ask after a thousand used addresses in a row. `recover` asks after every 20
  paid portfolios.
- **`sync` refuses a server on another chain.** It keeps the block a hundred
  below the one it reached, and refuses a server that does not have it: a
  server far behind the wallet, or another one than before. Its answers would
  show every payment as dropped. `sync --new-chain` follows it, as after a
  test network was reset, or after a sync with a server that was wrong.
- **A wallet file cannot give one key to two portfolios.** `importwallet`
  refuses a key the database holds for another account. It cannot prove that
  the keys of a file are those of your mnemonic, so import only a file you
  trust.
- **An index of 2^31 or more is refused.** Such an index wrapped around to a
  smaller one, and named another portfolio.
- **`hw` checks where a transaction file pays the wallet.** It refuses a key
  of an account at any path but `/0/n` and `/1/n`, and an output past the
  index 1000000 of a chain. A computer that syncs the portfolio warns, before
  it signs or sends, of an output that a wallet restored from the mnemonic
  would not find. An offline computer cannot tell, and does not warn.
- **A transaction file cannot claim to replace a payment.** `importtx`
  refuses a file that names a transaction it replaces and spends none of its
  coins. Such a file locked the coins of that payment, and deleted the
  payment once the file was sent.
- **`hw` says when a transaction file takes the coin of a pending payment.**
  Before `signtx --input` signs such a file or `broadcast --input` sends it,
  a warning names the coin and the pending payment, which can then no longer
  be sent.
- **`hw` says when the network takes a transaction file.** Before it signs or
  sends, it warns of a relative lock, which `hw` never writes, and says when
  a lock time has no effect. It shows a lock time that is a time as a date.
- **`signtx` checks what the other signers of a file signed.** It refuses a
  signature that signs only a part of the transaction, a Taproot signature
  too. `signtx` and `signsweep` refuse all they can before they ask for the
  secret: a transaction with no fee, or one in conflict.
- **Text from a file or a server cannot rewrite the screen.** Labels and
  other text are shown with their control characters written out, and the
  answers of `--json` write them as escapes. A label wider than the screen
  breaks under its own start, never at the left edge. The words of a server,
  and of a node that refuses a transaction, are quoted, with their line
  breaks written out.
- **Secrets are never printed.** An error that quotes a private key or a
  mnemonic given by mistake shows neither. `hw` writes no core file. On
  Linux, once `hw` has started, no other program of the user can read its
  memory.
- **A secret pasted with a line too many does not reach the shell.** `hw`
  discards what was typed ahead of a secret and not read, to the end of a
  paste on a terminal that marks its pastes. The shell showed such a line,
  ran it as a command and kept it in its history.
- **New wallets are private.** A new `~/.hw` is readable by its owner alone,
  and so is every file `hw` writes. `hw` warns while an existing `~/.hw` is
  open to other users, with the command that fixes it.
- **Every word of the command line is for `hw`.** The runtime of the Haskell
  compiler no longer takes options after `+RTS`, or from the variable
  `GHCRTS`: one of them wrote a file that a word of a script named. `hw` also
  binds its calls into the C libraries when it starts, and their table is
  read-only from then on.

# Haskoin Wallet

[![Hackage](https://img.shields.io/hackage/v/haskoin-wallet.svg)](https://hackage.haskell.org/package/haskoin-wallet)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://github.com/jprupp/haskoin-wallet/blob/master/LICENSE)

Haskoin Wallet (`hw`) is a command-line wallet for Bitcoin and Bitcoin Cash,
made for cold storage. The mnemonic can stay on an offline computer, while an
online computer watches the funds and prepares the payments. The online
computer prepares a payment without any key. The offline computer signs it,
and the online computer sends it. The two computers exchange files: the
public keys of the wallet, and the transactions to sign.

`hw` keeps its wallets in a SQLite database, and learns about the chain from
an [indexer](docs/indexer.md#the-indexer) that it runs on your computer, or
from a [haskoin-store] server. The database holds public keys only. `hw` never writes your
mnemonic to disk. `hw` suits small wallets managed by hand.

`hw` keeps a wallet for each mnemonic, and portfolios in each wallet. A
portfolio holds all the accounts of the mnemonic that have the same account
index, on every network and for both types of address, legacy and native
SegWit. The commands work in one portfolio, the active portfolio. With one
mnemonic, that is `portfolio0`, and you never create or pick an account. You
only say which network and which type of address you want.
[Where a command works](docs/wallets-and-portfolios.md#where-a-command-works) explains this model.

What `hw` does:

- [Mnemonics](docs/wallets-and-portfolios.md#hw-newportfolio) as [BIP39] describes, or backups in shares as
  [SLIP39] describes.
- [Portfolios](docs/wallets-and-portfolios.md#where-a-command-works) that hold the accounts of a mnemonic.
  The accounts with legacy addresses follow [BIP44]. The accounts with native
  SegWit addresses, which pay lower fees, follow [BIP84]. A payment can spend
  the coins of both together.
- [QR codes of addresses](docs/addresses.md#hw-receive) on the terminal, for a payer to scan.
- [Signing on an offline computer](docs/quick-start.md#signing-on-an-offline-computer), or with a
  hardware wallet, through [transaction files](docs/transaction-files.md#transaction-files).
- [Payments in one command](docs/payments.md#hw-send), for a wallet whose mnemonic you type
  on the online computer.
- [Coin control](docs/payments.md#hw-preparetx), and [fee rates](docs/payments.md#hw-fees) read from recent
  blocks.
- [Fee bumping](docs/payments.md#hw-bumpfee) on Bitcoin ([BIP125]).
- [Sweeps](docs/sweeps.md#sweeps) of coins whose private keys you hold, in
  [one command](docs/sweeps.md#hw-sweep) or with the keys kept offline.
- [Message signing](docs/messages.md#messages) in the Bitcoin Signed Message format.
- [An indexer](docs/indexer.md#the-indexer) that `hw` runs on your computer, with a node of
  the network, so that no server sees your addresses. It is part of `hw`, and
  runs in the background as a service of systemd.
- [Tags](docs/tags.md) that group addresses and
  transactions. A listing can show only the rows that have a tag, and a
  payment can spend only the coins at the addresses that have a tag.
  `send --tag rent` tags a payment as you make it, and `txs --untagged` lists
  the transactions that have no tag yet. A statement, a journal or a
  spreadsheet can cover one tag only, to give to an accountant for example.
- [An address book](docs/address-book.md) of the addresses of other people, each
  with a label. The view of a transaction underlines these addresses. The Tab
  key completes them where you type the recipient of a payment.
- [Labels](docs/wallets-and-portfolios.md#hw-exportwallet) in the format of [BIP 329], which other wallets
  read and write, and an [output descriptor](docs/wallets-and-portfolios.md#hw-portfolios) of each account,
  to watch it in another wallet.
- [JSON answers](docs/command-line.md#options-of-every-command) from every command, for scripts.
- [CSV files](docs/listings.md#listings) of every listing, and a
  [spreadsheet](docs/the-wallet.md#hw-exportsheet) of the whole wallet.
- [A journal](docs/the-wallet.md#hw-exportjournal) of the transactions for [ledger], the
  command-line tool for double-entry accounting. `hw` keeps it up to date
  when you ask it to. A tag can stand for an account of the journal, so that
  a payment tagged `rent` is recorded as rent.
- [PDF reports](docs/the-wallet.md#hw-report) to print or to hand to a tax office. A balance
  statement lists every portfolio and address, for today or for a day in the
  past, such as the last day of a year. An account statement lists the
  transactions of a month or of any period, with the balance after each. A
  payment confirmation states what one transaction paid, for the person you
  paid or for your books.

## Contents

- [Install](#install)
- [Quick start](#quick-start)
  - [Set up `hw`](#set-up-hw)
  - [Create a wallet](#create-a-wallet)
  - [Receive a payment](#receive-a-payment)
  - [A first payment](#a-first-payment)
  - [Signing on an offline computer](#signing-on-an-offline-computer)
- [Keep your funds safe](#keep-your-funds-safe)
- [The manual](#the-manual)

## Install

`hw` is built from its source, with [Stack]. These commands are for Debian
and Ubuntu. [Install](docs/install.md) in the manual says what each package
is for, and has the other ways to get Stack.

1. Install what the build needs:

   ```console
   sudo apt install git g++ gcc libc6-dev libffi-dev libgmp-dev make xz-utils \
     gnupg netbase zlib1g-dev pkg-config libsecp256k1-dev
   ```

2. Install Stack with [GHCup], the main installer of the Haskell tools. Run
   the second command as yourself, without `sudo`, and keep the answer that
   its installer proposes for each question. Then open a new terminal.

   ```console
   sudo apt install build-essential curl libncurses-dev
   curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
   ```

3. Build `hw`, and install it in `~/.local/bin`. The first build compiles
   every package that `hw` uses, so it takes much longer than the next ones.

   ```console
   git clone https://github.com/jprupp/haskoin-wallet.git
   cd haskoin-wallet
   stack build
   stack install
   ```

4. Open a new terminal, and ask `hw` for its version:

   ```console
   $ hw --version
   Software version: 0.10.0
   Database version: 5
   ```

   A shell that does not find `hw` has no `~/.local/bin` on its `PATH`. On
   Debian and Ubuntu, log out and log in again. If `hw` is still not found,
   add the directory, then open a new terminal. In bash:

   ```console
   echo 'export PATH="$HOME/.local/bin:$PATH"' >> ~/.bashrc
   ```

   [Put `hw` on your `PATH`](docs/install.md#put-hw-on-your-path) has the
   line for zsh and for fish.

The manual also says [what `hw` uses when it runs](docs/install.md#what-hw-uses-when-it-runs),
and how to build [an `hw` for another computer](docs/install.md#an-hw-for-another-computer):
one file to copy, for an offline computer for example.

## Quick start

Read [Keep your funds safe](#keep-your-funds-safe) before you put real funds
in the wallet. The examples write `ADDRESS`, `NOSIGHASH` and `TXID` where you
put your own values.

### Set up `hw`

The first time, run `hw` alone, without a command:

```console
hw
```

It asks a few questions, and explains each one before it asks: the networks
you work with, the default network, the type of address, whether to keep a
journal for [ledger], and where `hw` learns about the chain: from an indexer
that it runs on your computer, or from servers that you name. Press Enter to
keep the answer that `hw` proposes, the indexer. Nothing here is final:
`hw setconfig` asks the same questions again later.
[Set up `hw`](docs/quick-start.md#set-up-hw) in the manual shows the
questions.

### Create a wallet

```console
hw newportfolio                             # write the words down
```

`newportfolio` first asks for a passphrase for the new wallet. Press Enter for
a wallet without one. It then makes a mnemonic, shows it once, and creates
`wallet0` with its `portfolio0`. Write the words down: the mnemonic is the
only key to the funds, and `hw` never stores it. `newportfolio` also names a
PDF file it wrote: a sheet to print, with a numbered line for each word, to
write the mnemonic on.

For a mnemonic you have already:

```console
hw newportfolio --existing
```

The portfolio has an account for every network and for both types of
address from the start, so there is no account to create.
[`newportfolio`](docs/wallets-and-portfolios.md#hw-newportfolio) says more,
about the passphrase and about a backup in shares.

### Start the indexer

If you took the indexer at the setup, start it once you have a wallet:

```console
hw startindexer                             # asks first, then runs in the background
hw indexerstatus                            # how far its first sync is
```

Its node first downloads the whole chain, which takes hours, or days. `hw
sync` works once that first sync ends. [The indexer](docs/indexer.md) in the
manual says what it needs: room on the drive, and the systemd of your user.

### Receive a payment

```console
hw receive --label "first deposit"          # give this address to the payer
hw sync                                     # once the payment is sent
hw txs                                      # the transactions of the portfolio
```

If you only pressed Enter at each question of the setup, `receive` gives a
legacy address on Bitcoin. Two options ask for another kind of address:

```console
hw receive --type bip84                     # a native SegWit address, for lower fees
hw receive --network bch                    # an address on Bitcoin Cash
```

[Where a command works](docs/wallets-and-portfolios.md#where-a-command-works) explains
wallets, portfolios and these options.

### A first payment

```console
hw send ADDRESS:0.0005 --fee-rate median    # check the payment, type the mnemonic
```

[`send`](docs/payments.md#hw-send) shows the transaction, asks for the
mnemonic, and sends the payment. It asks for the mnemonic on the online
computer, so it is not for funds whose mnemonic you keep offline.

The same payment in three steps:

```console
hw preparetx ADDRESS:0.0005 --fee-rate median
hw signtx NOSIGHASH                         # type the mnemonic
hw broadcast TXID                           # the txid signtx shows; answer y
```

`preparetx` prints the nosigHash of the new transaction, and the commands to
run next. A nosigHash is a hash of the transaction without its signatures. It
names the transaction until it is signed. `signtx` then prints its txid, the
id the network knows it by.

### Signing on an offline computer

The three steps can run on two computers, so that the mnemonic never touches
the online one.

1. On the offline computer, create the wallet and export its public keys. In
   its setup, answer `servers`, then `offline` for the server of each network:
   the offline computer asks no server.

   ```console
   hw newportfolio --dice
   hw exportwallet wallet.jsonl
   ```

2. On the online computer, import the wallet and prepare a payment to a file:

   ```console
   hw importwallet wallet.jsonl
   hw sync
   hw preparetx ADDRESS:0.01 --fee-rate median --output unsigned.psbt
   ```

3. Back on the offline computer, check the transaction and sign it:

   ```console
   hw show unsigned.psbt
   hw signtx --input unsigned.psbt --output signed.psbt
   ```

4. On the online computer, send it:

   ```console
   hw broadcast --input signed.psbt
   ```

The file of `exportwallet` holds public keys and no private key. The online
computer can then give out addresses, watch the funds and prepare payments,
and it never sees the mnemonic. A hardware wallet, or another wallet with the
keys, can sign the file in place of the offline computer.

[Signing on an offline computer](docs/quick-start.md#signing-on-an-offline-computer)
in the manual says more, and how to
[check an address](docs/quick-start.md#check-an-address-before-you-give-it-out)
on the offline computer before you give it out.

## Keep your funds safe

- **The mnemonic is the only key to the funds.** `hw` never stores it. With
  the mnemonic and without the database,
  [`recover`](docs/wallets-and-portfolios.md#hw-recover) finds the portfolios
  again. Without the mnemonic, the funds are lost.
- **Type a mnemonic on an offline computer if you can.** A computer that was
  tampered with can steal a mnemonic typed on it. `send` and `sendall` ask
  for the mnemonic on the online computer. For funds in cold storage,
  [sign on the offline computer](#signing-on-an-offline-computer).
- **The mnemonic does not bring back your labels.** It brings back the funds,
  but not the descriptions and labels you typed. `hw` copies them, and the
  database, to `~/.hw/auto-backups` after each change. Keep a copy of that
  directory on another disk too.
- **The database is private.** It holds no private key. But the public keys
  in it reveal every address and balance of your portfolios.
- **An online computer can show a wrong address.** A computer that was
  tampered with can show an address of the attacker.
  [Check an address](docs/quick-start.md#check-an-address-before-you-give-it-out)
  on the offline computer before you give it out.
- **`hw` trusts what the server says about the chain.** It cannot detect a
  payment that the server hides. To trust no one else, use the
  [indexer](docs/indexer.md#the-indexer) of `hw`, or run your own
  [haskoin-store].

[Keep your funds safe](docs/keep-your-funds-safe.md) in the manual has the
whole list, with what `hw` does about each point.

## The manual

The [manual](docs/README.md) has everything else, a page for each subject:

| Page | What it covers |
|---|---|
| [Install](docs/install.md) | Each package and what it is for, three ways to get Stack, the tests, what `hw` uses when it runs, an `hw` in one file for another computer |
| [Quick start](docs/quick-start.md) | The questions of the first run, a first payment, signing on an offline computer, checking an address |
| [Keep your funds safe](docs/keep-your-funds-safe.md) | What can go wrong, and what `hw` does about it |
| [The command line](docs/command-line.md) | What every command shares: the help, the options of every command, amounts, short ids, the files `hw` writes |
| [Listings](docs/listings.md) | The views, the pager, the order of the rows, pages for scripts, CSV files |
| [Commands](docs/commands.md) | The table of every command, and a page for each subject, with its explanation and its commands: [wallets and portfolios](docs/wallets-and-portfolios.md), [addresses](docs/addresses.md), [coins](docs/coins.md), [payments](docs/payments.md), [transactions](docs/transactions.md), [tags](docs/tags.md), [address book](docs/address-book.md), [sweeps](docs/sweeps.md), [messages](docs/messages.md), [the wallet](docs/the-wallet.md), with the backups, the exports and the reports, [the indexer](docs/indexer.md) that `hw` runs |
| [Transaction files](docs/transaction-files.md) | What a file holds, files of other wallets and of hardware wallets |
| [Scripts](docs/scripts.md) | JSON answers, exit codes, secrets on the input, an option for each question |
| [Configuration](docs/configuration.md) | The setup, the configuration file, a server for each network, `~/.hw` on another disk |
| [Shell completion](docs/shell-completion.md) | The Tab key in bash, zsh and fish |
| [Upgrading from an earlier version](docs/upgrading.md) | How to create in `hw` 0.10 the wallet of an earlier version |

[CHANGELOG.md](CHANGELOG.md) lists what changed in each version.

[BIP39]: https://github.com/bitcoin/bips/blob/master/bip-0039.mediawiki
[SLIP39]: https://github.com/satoshilabs/slips/blob/master/slip-0039.md
[BIP44]: https://github.com/bitcoin/bips/blob/master/bip-0044.mediawiki
[BIP84]: https://github.com/bitcoin/bips/blob/master/bip-0084.mediawiki
[BIP125]: https://github.com/bitcoin/bips/blob/master/bip-0125.mediawiki
[BIP 329]: https://github.com/bitcoin/bips/blob/master/bip-0329.mediawiki
[haskoin-store]: https://github.com/jprupp/haskoin-store
[ledger]: https://ledger-cli.org/
[Stack]: https://docs.haskellstack.org
[GHCup]: https://www.haskell.org/ghcup/

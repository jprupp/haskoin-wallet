# Addresses

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

## `hw receive`

Gives a new address to hand to a payer: the next receiving address of one
account of the [active portfolio](wallets-and-portfolios.md#the-active-portfolio). `--network` and
`--type` pick the account. Without them, it is a `bip44` address on `btc`, or
what [the defaults](wallets-and-portfolios.md#the-two-options) say. On a terminal, `receive` prints
the QR code of the address under it, for the payer to scan, then the address
again.

```console
hw receive --label "invoice 42"
hw receive --label "invoice 42" --tag kyc   # a label, and a tag
hw receive --type bip84                     # a native SegWit address
hw receive --network bch                    # an address on Bitcoin Cash
hw switch 1                                 # then an address of portfolio1
hw receive --type bip84
```

The answer ends with the account of the address: its portfolio, its network
and its type. When the address is in the [address book](address-book.md),
one more field follows, `Address book`: you added an address of the wallet as
a contact before this computer generated it, and the field says to delete the
contact.

```console
$ hw receive --label "Wages"
bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"
  Transactions: 0
  Received    : 0.00000000 btc
  Total       : 0.00000000 btc
  Spendable   : 0.00000000 btc
  Unspendable : 0.00000000 btc
  Confirmed   : 0.00000000 btc
  Unconfirmed : 0.00000000 btc
  Coins       : 0
  Created     : 10 Nov 2026 15:08:37 CET
  Account     : portfolio0  btc  bip44
```

These amounts are what the last [`sync`](wallets-and-portfolios.md#hw-sync) found. Before the first
sync of the portfolio on the network, as right after `newportfolio`, `hw` has
not asked the server about the address. One line then stands in place of the
amounts. It does not say that the address is empty: see
[`addresses`](#hw-addresses).

```console
$ hw receive --label "Wages"
bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"
  Balance     : not synced
  Created     : 10 Nov 2026 15:08:37 CET
  Account     : portfolio0  btc  bip44
```

You never create an account first. A portfolio already has one for every
network and type. The path `bip44/0/0` gives the type of the account, then
the path inside it. The full path of this address is `m/44'/0'/0'/0/0`, where
the third step is the index of the portfolio.

`--label` gives the new address a label, to recognize the payment later.
`--tag` puts a [tag](tags.md) on it: a word that
puts the address in a group, such as `kyc`. Repeat `--tag` for several tags.
[`label`](#hw-label) and [`tag`](tags.md#hw-tag) do the same later, on an address
you gave out before. The answer shows the tags at the end of its first line,
each between brackets. When you tag an address as you give it out, the coins
it receives are in the group from the start:

```console
$ hw receive --label "invoice 42" --tag kyc --tag rent
bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  "invoice 42"  [kyc] [rent]
  Transactions: 0
  ...
  Account     : portfolio0  btc  bip44
```

> **Good to know**
>
> - **`receive` stops after 20 unused addresses in a row** in an account. A
>   wallet restored from the mnemonic stops looking after that many unused
>   addresses, so it would miss a payment to a later one. `receive` then says
>   `The 20 receiving addresses bip44/0/0 to bip44/0/19 of btc await a
>   payment`. Give out one of them again with [`hw show PATH`](#hw-show), or
>   raise `gap` in the [configuration file](configuration.md#configuration). The paths are of
>   one account: an account of the other type still gives addresses. On
>   another network than the default one, the command that `receive` names
>   has `--network`, as `hw show PATH --network bch`: without it, `show` would
>   show the address at the same path on the default network.
> - **The addresses that `receive` names are the 20 after the last used one.**
>   They are the last ones of the account, unless a
>   [wallet file](wallets-and-portfolios.md#hw-importwallet) or the server made `hw` generate
>   further. A label of a file does so for an address far along the chain,
>   and so does a server that reports unused addresses as used. Do not give
>   out an address past the ones that `receive` names: a restored wallet
>   would not find its payment.
> - **Bitcoin Cash has `bip44` addresses only.** `receive --network bch` gives
>   one whatever `default-type` says, and `--type bip84` is refused there.
> - **The QR code holds a payment URI** as [BIP 321] describes, with the
>   address and nothing else. The label and the tags stay in the wallet.
> - **The QR code takes 37 columns and 19 lines.** A narrower terminal would
>   wrap its lines, and no phone reads that. So `receive` prints no code
>   there, and a line that says why.
> - **The address is again under the QR code**, alone on its line. The answer
>   is taller than a screen of 24 rows, so its first line scrolls off. The
>   code and the address under it stay on the screen together: compare that
>   address with the one the phone read.
> - **The QR code is black on white, whatever the theme of the terminal.** With
>   `NO_COLOR` set, it takes the colours of the terminal. On a dark theme it is
>   then light on dark, which some scanners cannot read.
> - **Scripts get the text alone.** When the answer is piped into another
>   program, or with `--json`, `receive` prints no QR code.

## `hw show`

`hw show [WORD]` shows one thing and changes nothing: an address, a
transaction or a coin of the wallet, or a file. The file can be a transaction
file, a file of a wallet or a database file. `show` tells what the word is by
its shape:

| Word | What `show` shows |
|---|---|
| none | The newest receiving address of the account of the active portfolio, which is the first one that `addresses` lists |
| `bip84/0/i` or `bip84/1/i` | The receiving address number `i`, or the change address number `i`, of the account of that type. `show` derives it from the public key, and hides its middle when the wallet does not hold the address. A path without the type, such as `/0/i`, is in the account that `--type` picks |
| An address | That address of the wallet, a change address too, or that contact of the [address book](address-book.md) |
| A txid or a nosigHash | That transaction, pending or in the history |
| `TXID:INDEX` | That coin, with every detail, as `coins --verbose` shows it, then the account that holds it |
| Any other word | That file: a [transaction file](transaction-files.md#transaction-files), as its portfolio sees it, a file of a wallet, as [`importwallet`](wallets-and-portfolios.md#hw-importwallet) would take it, or a database file, with its wallets and portfolios |

Give a hash in full or by its [short id](command-line.md#short-ids), its first 8 digits.

```console
hw show                                     # the newest receiving address
hw show bip84/0/7                           # the address at a path of the bip84 account
hw show /0/7                                # the same path, of the account --type picks
hw show bip44/1/2                           # a change address
hw show ADDRESS
hw show a1075db5                            # a transaction by its short id
hw show a1075db5:1                          # a coin
hw show unsigned.psbt                       # a transaction file
hw show wallet.jsonl                        # a file of a wallet
hw show copy.sqlite                         # a copy of the database
```

**An address.** `show` prints an address of the wallet the way `receive`
prints a new one, with its QR code on a terminal. Its
[tags](tags.md) come at the end of its first
line, each between brackets. Use it to give an address out again: `show`
gives out no new address. The address can be in any portfolio. Its `Account`
field says so when it is not in the active one.

When the address is also in the [address book](address-book.md), the answer
ends with the field `Address book`, which names its contact and says to delete
it: a wallet came to hold the address of a contact.

When no wallet of the database holds the address, `show` looks for it in the
[address book](address-book.md). It prints the contact as
[`newcontact`](address-book.md#hw-newcontact) does: the address in one piece, then in groups
of four characters, with its label, its tags and its network. `show` refuses
an address that is in neither, and names the command that adds it to the
address book.

An address of the wallet can be in neither. A computer holds the addresses
that it generated itself: those that `receive` gave out there, and those that
a `sync` found paid. The same wallet on another computer, such as the offline
computer, has not generated them. `show` cannot tell such an address from an
address of somebody else, so its refusal says what this computer knows, and
how to check the address by its path:

```console
$ hw show 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ
Error: The wallet has not generated the address
1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ on this computer, and it is not in the
address book. To check an address that another computer of the wallet gave out,
give its path, as receive printed it: hw show PATH. To add an address of
somebody else to the address book, run: hw newcontact
1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ LABEL
```

A path is on the default network, unless `--network` names another. So the
refusal adds `--network` to `hw show PATH` when the address is on another
network, such as an address of Bitcoin Cash while the default network is `btc`.
The test networks share the form of their addresses. When several networks that
you show can have the address, and the default network cannot, `hw` does not
know which one it is on. The command then ends with `--network NETWORK`: put
the name of the network in place of `NETWORK`.

The command that adds the address to the address book follows the rules of
[`newcontact`](address-book.md#hw-newcontact). It names the network of the
contact when that is not the default network, and ends with
`--network NETWORK` when `newcontact` would ask for the network. The two
commands can be about two networks. A legacy address, which starts with `1` or
`3`, is valid on Bitcoin and on Bitcoin Cash, but a new contact with such an
address is on Bitcoin. Here the default network is `bch`, and `btc` is shown
too:

```console
$ hw show 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu
Error: The wallet has not generated the address
1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu on this computer, and it is not in the
address book. To check an address that another computer of the wallet gave out,
give its path, as receive printed it: hw show PATH. To add an address of
somebody else to the address book, run: hw newcontact
1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu LABEL --network btc
```

When you show no network of Bitcoin that can have the legacy address, the
command gives the address in its CashAddr form instead, which `newcontact`
takes on Bitcoin Cash. `label`, `tag` and `untag` give the same command for an
address that they do not find.

An address that is not of the network you type is refused as such, and the
refusal names no command. `label`, `tag` and `untag` refuse it the same way:

```console
$ hw show 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ --network btctest4
Error: 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ is not an address of btctest4
```

`show` does not search the addresses that the accounts would derive next. A
search has an end, so it would find the address in a small wallet and refuse
it again in a large one. A path works whatever the size of the wallet.

**A path.** A path names an address by its place in an account, such as
`bip84/0/7`. It starts with the type of its account, the way the views write
a path. A path without the type, such as `/0/7`, is in the account that
`--type` picks, and `show` refuses `--type` with a path that names its type.
`--network` picks the network. The path is always in the active portfolio.
`show` derives the address from the public key of the account. That needs no
mnemonic and no server, so it works on the offline computer too. Use it there
to check an address that the online computer gave out: see
[Check an address](quick-start.md#check-an-address-before-you-give-it-out).

When the wallet holds the address at the path, in its database, `show` prints
it as any other address. When it does not, `show` prints the address cut: its
two ends, with a dot for each character of its middle, and no QR code. This
is the case on the offline computer, which gave no address out. A note under
the cut address says how to check it:

```console
$ hw show bip44/0/308
bip44/0/308  169h8ryuSwhG..........Cpzv9Q8PGum5
  Account  : portfolio0  btc  bip44

Compare both ends with the address that receive gave out at bip44/0/308 on the
online computer. If they match, that address is of this account, and you can
give it out. If they differ, the online computer may have been tampered with,
and you should not give the address out. Nobody can make another address with
the same ends as long as these. This screen is for checking only, so the middle
of the address is hidden. Give out the address as receive showed it.
```

The two ends are enough for the check. They carry at least 128 bits. To make
an address with the same ends, an attacker would have to try about 2^128
keys, which no computer can do. `show` hides the middle so that nobody pays
the address from this screen: over a million addresses fit a cut address.
That matters because the wallet never gave the address out. The address may
lie past the gap, the 20 unused addresses in a row that a restored wallet
looks at, and no `sync` would find a payment there.

**A transaction.** `show` prints a transaction in full, as each portfolio
that holds it sees it, whichever portfolio is active. It prints a payment
between two portfolios of the wallet twice, once for each: outgoing in one
and incoming in the other. Each of the two views names the address of the
other portfolio with its path and that portfolio, as in
`bip84/0/5 of portfolio1`. When a view is that of a portfolio that is not the
active one, its `Portfolio` field says so, and every path in it names its
portfolio. See [Paths of another portfolio](wallets-and-portfolios.md#paths-of-another-portfolio). In
a payment between two wallets, both views name the wallet of every portfolio,
as in `bip84/0/5 of portfolio1 of wallet0`. See
[How the views name a portfolio](wallets-and-portfolios.md#how-the-views-name-a-portfolio). The tags
of the transaction are in a `Tags` field. The tags of its addresses are on
the line below each address, as [`txs --verbose`](transactions.md#hw-txs) shows them.

**A transaction file.** Run `show` on a
[transaction file](transaction-files.md#transaction-files) on the offline computer before you
sign, and on the online computer before you send. `show` changes nothing in
the wallet. It finds the portfolio of the transaction by itself, as
`importtx` does, and prints the transaction as that portfolio sees it, with
the name of the portfolio. It prints a transaction between two portfolios as
the portfolio that pays sees it, with its paths and labels, whichever
portfolio is active. When the portfolio that pays is not the active one, the
`Portfolio` field says so, and every path names its portfolio. No file names
the address that the transaction pays in the other portfolio. `show` names
that address with its path and its portfolio when the database knows it.

The labels that `show` prints are those that the file carries, so an offline
computer sees the labels of the online wallet. A file carries no tag, so a
transaction shown from a file shows none. A file of another wallet that
involves no portfolio of the wallet needs `--network`: see
[Files of other wallets](transaction-files.md#files-of-other-wallets).

**A transaction that is not sent yet.** `show` prints a pending transaction
and a transaction file in full: every address that the transaction spends
from, with its amount, and every address that it pays. You may be about to
sign it or to send it, so `hw` leaves nothing out. `signtx`, `signsweep`,
`sweep` and `broadcast` show the same before they ask. Here is a sweep that pays an
address of the wallet and an address of another wallet:

```console
$ hw show 31676431
19 Nov 2026 02:22  Incoming     +0.00010000 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  NoSigHash: 3167643163f54a3211e9f783a63f2c65111d3773ae16a919e3a089f080d4f239
  Short id : 31676431
  Created  : 19 Nov 2026 02:22:20 CET
  Spends   : 0.00030000 btc of coins that are not this portfolio's
  Fee      : 0.00002260 btc, 10 sat/vB
  Lock time: block 800002
  To       : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00010000 btc  bip44/0/0
             1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00017740 btc
  From     : 1LoVGDgRs9hTfTNJNuXKSpywcbdvwRXpmK  0.00030000 btc
```

- **The first line** gives what the portfolio gains or loses, as for every
  transaction. Here the portfolio gains 0.0001 btc of the 0.0003 btc that
  the sweep spends.
- **`Spends`** gives the total of the coins that the transaction spends and
  that are not the portfolio's. A payment of the portfolio has no such
  field. Check this total against the `To` lines and the fee: `hw` cannot
  tell a sweep of your own coins from the payment of somebody else, and a
  sweep file could pay a part of your coins to an address you do not know.
- **`External`** is the type of a transaction that involves no portfolio of
  the wallet, such as a sweep between two addresses outside it. Its first
  line gives the total that it spends, fee included, without a sign: the
  portfolio neither gains nor loses.
- **`from a file`** takes the place of the time when the wallet does not
  hold the transaction as pending. A file keeps no time.

Once a `sync` has seen the transaction on the network, it is history.
[`txs`](transactions.md#hw-txs) and `show` then print it as the portfolio sees it, and a
payment received lists the addresses of the portfolio alone.

**A file of a wallet.** Run `show` on a file of a wallet before
`importwallet`, to see what the file holds. A file of a wallet is the file
that `exportwallet` writes, or a [BIP 329] file of another wallet. `show`
reads as a file of a wallet any file that is not a database, a PSBT or the
hexadecimal of a transaction. It prints what `importwallet` would do with the
file, and changes nothing. First comes each wallet of the file with its
portfolios. The line of a portfolio says whether `importwallet` creates it,
with its twelve accounts, or finds it in the database already, with nothing
to add. Then comes each account, with the labels and the tags of its
addresses and transactions, the coins it locks, and those it would leave
locked. The title of
a section reads `Address labels and tags`, or `Transaction labels and tags`,
when one of its records has tags:

```console
$ hw show wallet.jsonl
BIP 329 file  wallet.jsonl
  A file of a wallet, shown as importwallet would take it

wallet0  fingerprint bc560f95  not in the database, and importwallet creates it  "Family"
  portfolio0  importwallet creates it, 12 accounts to add  "Savings"
  portfolio1  importwallet creates it, 12 accounts to add  "Spending"

portfolio0  btc  bip44
  Address labels
    bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"

portfolio0  btc  bip84
  Address labels
    bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc  "Savings plan"

Labels set: 1 wallet, 2 portfolios, 2 addresses
```

The line of a wallet or a portfolio ends with the description that the file
gives it, when it gives one.

The view ends with the lines that [`importwallet`](wallets-and-portfolios.md#hw-importwallet) would
end its answer with, in the same words: the labels it would set, what the
wallet does not have yet, and what it would leave aside. Nothing is set:
`show` says what the import would do.

`show` also says what the import would change in a database that has the
wallet. A label you set is kept: a wallet or a portfolio keeps its
description, and an address, a transaction or a contact keeps its label.
`show` then prints the label of the file with `left aside`, and the label
that stays:

```console
$ hw show wallet.jsonl
BIP 329 file  wallet.jsonl
  A file of a wallet, shown as importwallet would take it

wallet0  fingerprint bc560f95  in the database  "Family"
  portfolio0  nothing to add  "Savings"  left aside: it keeps "offline copy"
  portfolio1  nothing to add  "Spending"

portfolio0  btc  bip44
  Address labels
    bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"  left aside: it keeps "Wages, renamed offline"

portfolio0  btc  bip84
  Address labels
    bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc  "Savings plan"

Labels set: 1 wallet, 1 portfolio, 1 address
Left aside: 1 label of a portfolio that keeps its own, 1 label of an address that keeps its own
```

A coin that you locked with [`lockcoin`](coins.md#hw-lockcoin), and that the
file says is spendable, stays locked: its line ends with
`left aside: you locked it, and a file does not unlock a coin`. `--json`
gives the labels that stay under `keeps`, on each record, and `"status":
"kept"` on a record of which the import would set nothing. It gives the
description of the file as `label` on each wallet and each portfolio, with
`keptdescription` when the one of the database stays.

**A file of labels of another wallet.** A [BIP 329] file of another wallet
holds labels, and no key that `hw` imports. Its labels are of use when they
name addresses and transactions of your wallet, as when the other wallet has
the same mnemonic. `show` says which ones do. A line ends with
`not in the wallet yet` when the wallet does not have the address, the
transaction or the coin of the record:

```console
$ hw show labels.jsonl
BIP 329 file  labels.jsonl
  A file of a wallet, shown as importwallet would take it

Labels without an account in the file
  Address labels
    1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"
    1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  "Landlord"  not in the wallet yet

Labels set: 1 address
Not in the wallet yet: 1 address
```

Here the first address is one of the wallet, and `importwallet` would label
it. The second is not, or not yet: a [`sync`](wallets-and-portfolios.md#hw-sync) may still find it.
When every line ends this way and `Labels set` reads `none`, the file does
not concern this wallet.

A line ends with `left aside: the wallet does not have its account` when the
origin of its record names an account of another wallet. The line of a
contact ends with `left aside: an address of the wallet` when its address is
your own, which the address book does not take. `--json` gives what
`importwallet` would make of each record under `status`: `set`,
`notinwallet`, `otheraccount` or `ownaddress`. It gives the counts under the
keys of the answer of `importwallet --json`, such as `addresslabels` and
`addressesmissing`.

The first line says that the file is a BIP 329 file, and names it, so that
you do not take it for a copy of the database, which holds wallets and
portfolios too.

The line of an account names its portfolio alone when the file holds one
wallet, as above. When the file holds several wallets, it names the wallet
too, as in `portfolio0 of wallet1  btc  bip44`. The lines under the heading
name each wallet of the file either way, with its fingerprint.
`hw show wallet.jsonl --wallet bc560f95` shows only that wallet of the file,
and `--portfolio` only one portfolio, as `importwallet` would read them with
the same options.

The labels that belong to no account of the file come after the accounts.
Then come the tags of the file that nothing has, which a
[file of the whole database](wallets-and-portfolios.md#hw-exportwallet) holds. They come under
`Tags not used`, each with its colour and with whether it locks its coins,
as [`tags`](tags.md#hw-tags) lists it after the import:

```console
Tags not used
  by-hand
  savings  blue  locks its coins
```

`--json` gives them as `unusedtags`, each with its `name`, its `color` and
`lockscoins`. The tags that an address, a transaction or a contact has are on
its line. Last come the counts of `importwallet`, with the records that `hw`
keeps no label for and the lines that are not records. `show` does not list
those records: the label of an input, of a coin or of a change address.
`show` prints a key that `importwallet` would leave aside, with the reason.
It refuses a file that `importwallet` would refuse, with the same words. One
such file gives a part of a portfolio that the database does not have.
Another holds a bare key on a line, which is not a record of [BIP 329].

**A database file.** Run `show` on a copy of the database before you restore
it with [`restoredatabase`](the-wallet.md#hw-restoredatabase), to see which wallets and
portfolios come back. The copy is one that [`backup`](the-wallet.md#hw-backup) wrote, or
one of the [automatic backups](the-wallet.md#automatic-backups). `show` recognizes a
database of `hw` by its first bytes, which every SQLite database starts with.
It lists the wallets of the file and the portfolios of each:

```console
$ hw show ~/.hw/user-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-2-portfolios-3.sqlite
SQLite database  /home/you/.hw/user-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-2-portfolios-3.sqlite
  A database of hw at format version 5, with 2 wallets and 3 portfolios

wallet0  fingerprint bc560f95  "Family"
  * portfolio0  created 01 Nov 2026  "Savings"
    portfolio1  created 03 Nov 2026  "Spending"

wallet1  fingerprint 4435aa1c
    portfolio0  created 10 Nov 2026
```

The first line says that the file is an SQLite database, and names it. The
second gives its format version and counts what it holds. Each wallet then
comes with the fingerprint of its seed and its description, and each of its
portfolios with the day it was created and its description. A `*` marks the
active portfolio of that database: the one that the commands would work in
once the copy is restored.

`show` prints nothing else of a database, on purpose. The name of a copy
already counts its wallets and portfolios, and `show` says which ones they
are. The history, the coins and the balances of a copy are as old as its last
`sync`, and a `sync` brings them up to date once the copy is restored. The
labels are in the file of labels beside the copy, which `show` reads as a
BIP 329 file.

`show` opens the file to read only. It writes nothing to it and migrates
nothing. The file is byte for byte the same afterwards, and the database of
`hw` keeps nothing of it. `--json` gives the same wallets and portfolios, in
an answer of the type `databasefile`. `show` reads the file without the
database of `hw`, so it also runs when that database is
[damaged](the-wallet.md#a-damaged-database), to see what a backup holds before
you restore it.

> **Good to know**
>
> - **`show` tells the kind of a file from what it holds, not from its
>   name.** A database starts with the 16 bytes that every SQLite database
>   starts with. A transaction file is a PSBT or hexadecimal. `show` reads any
>   other file as a BIP 329 file of a wallet. So it tells the two files of a
>   [`backup`](the-wallet.md#hw-backup) apart even when each has the name of the other. The
>   first line of the answer says which one you are looking at:
>   `SQLite database` or `BIP 329 file`.
> - **A database file takes no option.** `show` lists every wallet and every
>   portfolio of it, and refuses `--network`, `--type`, `--wallet` and
>   `--portfolio` with it. The refusal says that the file is an SQLite
>   database, since `--wallet` and `--portfolio` go with a BIP 329 file.
> - **Only a database of this format version is shown.** A database of
>   another version is refused, with its version, as "The SQLite database
>   old.sqlite cannot be shown: it is a database of hw at format version 2,
>   made by an earlier hw, and show reads version 5 only". An SQLite database
>   of another program is refused too.
> - **A database that holds a view, a virtual table or a generated column is
>   refused.** No database of `hw` holds one. SQLite runs the SQL that the
>   author of the file wrote for it as soon as a command reads it, and that
>   SQL can run for ever or fill the memory of the computer. `show` and
>   `restoredatabase` refuse such a file before they read any of its tables,
>   as `The SQLite database copy.sqlite cannot be shown: its "d_b_wallet" is
>   a view, which no database of hw holds, so it is not a database of hw`.
>   A name of the file is between double quotes, with its line breaks
>   written out, since the author of the file chose it.
> - **The pending transactions of a copy are not shown.** They come back with
>   the copy. They are the one thing a copy holds that neither a `sync` nor
>   the file of labels brings back.
> - **A database copied by hand gets two files beside it while it is read.**
>   `hw` keeps its database in the write-ahead log mode of SQLite, and a
>   plain copy of `portfolios.sqlite` keeps that mode. SQLite then makes
>   `-wal` and `-shm` files beside it to read it, and removes them when
>   `show` is done. A copy that `hw` made needs none.
> - **`show` refuses an address that the wallet has not generated on this
>   computer and that is not in the address book**, so that its QR code never
>   pays somebody else. The address can still be an address of the wallet, as
>   on the offline computer: `show` it by its path there.
> - **`show` cuts the address at a path that the wallet does not hold, and
>   prints no QR code**, even within the gap. `--json` gives it cut too, under
>   the key `cutaddress`, so that no script pays it.
> - **Look at the path as well as the ends.** A tampered online computer picks
>   the path it shows, so it can match an address of its own against any
>   address of the account. A path far past the addresses you gave out is a
>   sign of tampering. `show` takes any path, so that you can check a large
>   account too.
> - **Give `show` the path as `receive` wrote it.** A portfolio has an address
>   at `/0/7` in each of its accounts. `receive` writes the path with the type
>   of its account, such as `bip84/0/7`, and `show bip84/0/7` derives the
>   address of that account. `show /0/7` derives the one of the default type.
>   Give `show` the `--network` of `receive` too. The row `Account` says which
>   account each command used.
> - **Without a word, the address may have been paid already.** `show` prints
>   the newest address again, whether a payment has reached it or not. Run
>   `receive` for a new one.
> - **`--wallet` and `--portfolio` go with a file of a wallet only.** They
>   show only one wallet or one portfolio of the file, as they make
>   [`importwallet`](wallets-and-portfolios.md#hw-importwallet) read only one. `--wallet` takes the
>   fingerprint of the wallet, such as `bc560f95`, since a file holds no
>   index. In a file of several wallets, `--portfolio` needs `--wallet` with
>   it. One line counts the records of the portfolios left out. `show`
>   refuses a `--wallet` or a `--portfolio` that the file has no record of, as
>   `importwallet` does. With any other word, `show` refuses the two options:
>   "show takes --wallet and --portfolio only with a file of a wallet, where
>   they name one wallet and one portfolio of the file. The rest is shown in
>   the active portfolio, or where it is". A path, or no word, is in the
>   active portfolio. For a transaction, an address or a coin, `show` finds
>   the portfolio by itself.
> - **`--type` goes with a path, or no word.** It names the account, with
>   `--network`. `show` refuses it with anything else.
> - **`--network` goes with most words.** With a path or no word, it names the
>   account. With a transaction file that names no network, it gives the
>   network. With an address or a coin, it says which one to show when the
>   wallet has it on several test networks. `show` refuses it with a file of
>   a wallet, since each record of such a file names its network.
> - **A file that involves several portfolios may need a `switch`.** `show`
>   prints a transaction between two portfolios as the portfolio that pays
>   sees it, whichever portfolio is active. When several portfolios pay, or
>   when none pays and the transaction pays several portfolios, `show` takes
>   the active portfolio among them. When the active portfolio is not one of
>   them, `show` names them. Switch to one of them, and run `show` again.
> - **A file named like a hash, an address or a path is taken for one.** Type
>   its directory before it, as in `hw show ./a1075db5`. Tab offers such a file
>   once you type `./`. When the wallet has no transaction, coin or address of
>   that name, the refusal names the file and that command.
> - **A word that is none of these and names no file is refused**, with the
>   forms `show` takes. A short id with a digit missing gets this answer, for
>   instance.
> - **`show` sorts a file of a wallet by the origins of its records.** It
>   puts a record under the account that the origin and the network of the
>   record name. `importwallet` places a label by what the wallet holds
>   instead, so it may place a label that `show` prints apart from the
>   accounts.

## `hw addresses`

Lists the receiving addresses of the active portfolio, or its change addresses
with `--change`. The addresses come in sections, one for each network and
type: the `bip44` addresses on `btc`, then the `bip84` ones, then those on
`bch`, and so on. A title line above each section names the portfolio, the
network and the type. A section in which the portfolio has no address is left
out. `--network` and `--type` show one network or one type only.

A new portfolio has no address yet, and `hw addresses` then says how to get
the first one:

```console
$ hw addresses
There are no addresses to display
To get the first address of the portfolio, run: hw receive
```

The second line is for the plain `hw addresses` alone. With `--network`,
`--type`, `--change`, `--tag`, `--untagged` or `--after`, a listing that shows
no address prints the first line only.

In each section, the newest address comes first. `--reverse` lists each
section from its first address instead. Each address takes two lines. The
first line gives its path, such as `bip44/0/0`, which starts with the type of
its account. Then come the address, its label and its
[tags](tags.md), each between brackets, as in
`[kyc]`. The second line gives the total of the address, what it received,
and how many transactions it has: those that paid it and those that spent
from it. An address that no transaction has paid yet is `unused`.

```console
$ hw addresses --network btc
portfolio0  btc  bip44

bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"
  unused

portfolio0  btc  bip84

bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc  "Savings plan"
  unused
```

**Before the first sync.** `hw` learns what an address received from the
server, when you run [`sync`](wallets-and-portfolios.md#hw-sync). Until a portfolio has synced on a
network, `hw` knows nothing about its addresses there. Their second line then
reads `not synced`, and not `unused`:

```console
$ hw addresses --network btc --type bip44
portfolio0  btc  bip44

bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
  not synced
```

`not synced` does not mean that nobody paid the address. A computer that
signs offline never syncs, so every address stays `not synced` there. Read
what an address holds on the online computer. The other views say the same
thing in their own way. `--verbose` shows one line, `Balance: not synced`, in
place of the amounts and the counts. `--tabular` and `--csv` leave them
empty, the number of transactions too. With `--json`, each address has the
key `synced`, which is then `false`: its balances are all zero, and say
nothing of what the address holds. [`receive`](#hw-receive),
[`show`](#hw-show), [`label`](#hw-label) and [`tag`](tags.md#hw-tag) show an address
the same way. [`portfolios`](wallets-and-portfolios.md#hw-portfolios), [`balances`](#hw-balances),
[`coins`](coins.md#hw-coins) and [`txs`](transactions.md#hw-txs) say `not synced` for the whole
network.

**The amounts.** The total of an address is the value of its coins. When the
address cannot spend all of it now, the second line names the unspendable
amount after the total. That amount counts the coins that are locked or that
wait for a confirmation, as [`balances`](#hw-balances) counts them. The
address can spend the rest. So an address with a locked coin does not read as
an address that a payment emptied, whose total is zero. Here
[`lockcoin`](coins.md#hw-lockcoin) locked the coin of the second address:

```console
$ hw addresses --network btc --type bip44
portfolio0  btc  bip44

bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg
  total 0.00030000 btc, unspendable 0.00030000 btc, received 0.00030000 btc, 1 transaction

bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
  total 0.00050000 btc, received 0.00050000 btc, 1 transaction
```

`--verbose` gives the total of each address, what it can spend of it and what
it cannot, then its confirmed and unconfirmed balances. These two pairs split
the same total in two ways, as in [`portfolios --verbose`](wallets-and-portfolios.md#hw-portfolios).
It also gives the coins of the address and when it was created.

`--tabular` shows each address on one row of a table. The columns are the
type and the path, the address, its total, what it can spend of it, what it
received, how many transactions it has, its tags, and its label. Each section
has its title and its own table. Each amount has its unit after it. An unused
address leaves its amounts empty.
The table of change addresses has no label column, since change addresses
take no label. Its last column is `Tags`. Here the two addresses have two
tags each:

```console
$ hw addresses --network btc --tabular
portfolio0  btc  bip44
Path      │ Address                            │              Total │          Spendable │           Received │   Txs │ Tags         │ Label
──────────┼────────────────────────────────────┼────────────────────┼────────────────────┼────────────────────┼───────┼──────────────┼──────
bip44/0/0 │ 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj │                    │                    │                    │     0 │ cold kyc     │ "Wages"

portfolio0  btc  bip84
Path      │ Address                                    │              Total │          Spendable │           Received │   Txs │ Tags         │ Label
──────────┼────────────────────────────────────────────┼────────────────────┼────────────────────┼────────────────────┼───────┼──────────────┼──────
bip84/0/0 │ bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc │                    │                    │                    │     0 │ cold savings │ "Savings plan"
```

`--tag TAG` lists only the addresses that have the tag, which
[`tag`](tags.md#hw-tag) puts on them. Repeat it for several tags: the listing then
shows the addresses that have any one of them, and its first line names those
tags. Each address still shows all of its tags. `addresses` refuses a word
that is not a tag:

```console
$ hw addresses --tag kyc --tag savings
Addresses tagged kyc or savings

portfolio0  btc  bip44

bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"  [cold] [kyc]
  unused

portfolio0  btc  bip84

bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc  "Savings plan"  [cold] [savings]
  unused
$ hw addresses --tag nope
Error: There is no tag nope. hw tags lists the tags.
```

`--untagged` lists only the addresses that have no tag: those you have put in
no group yet. The first line of the listing is then `Addresses without a tag`.
With `--tag` as well, the listing shows both.

`--csv FILE` writes the addresses to a [CSV file](listings.md#listings): the wallet, the
portfolio, the network and the type of each, the address, its path, its chain,
its label and its tags, its total, what it can spend of it, its confirmed and
unconfirmed balances, what it received, its coins and transactions, and when
it was created. The column `Chain` says `receiving` or `change`. The tags
share one cell, with a space between them.

```console
hw addresses
hw addresses --network btc --type bip84     # one account
hw addresses --change
hw addresses --verbose
hw addresses --tabular
hw addresses --change --tabular
hw addresses --tag kyc                      # the addresses that have the tag
hw addresses --tag kyc --tag savings        # those that have either tag
hw addresses --change --tag kyc             # the change addresses that have it
hw addresses --untagged                     # the addresses that have no tag
hw addresses --csv addresses.csv
hw addresses --max 10 --after ADDRESS
hw addresses --reverse                      # from the first address of each section
```

> **Good to know**
>
> - **A path names its account by its type.** Each account has its own
>   `/0/0`, so a path starts with the type of its account, such as
>   `bip84/0/0`. The title of the section gives the portfolio and the network.
> - **`--after ADDRESS` starts after that address, in its section.** The
>   listing then goes on with the sections that follow. `--after` takes the
>   address, not its path: it is the cursor of a script, which reads the
>   address of the last row of a page.

## `hw balances`

Lists the addresses of the active portfolio that hold coins, receiving and
change addresses together, grouped by network. The title line of each network
gives three amounts: the total, which is the value of every coin of the
portfolio there, what the portfolio can spend now, and the rest. On `btc`,
the `bip44` and the `bip84` addresses are listed together, since a payment
spends both. `--network` and `--type` show one network or one type only.

```console
$ hw balances
portfolio0  btc  total 0.00170000 btc, spendable 0.00150000 btc, unspendable 0.00020000 btc

bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"
  total 0.00120000 btc, spendable 0.00120000 btc, unspendable 0.00000000 btc

bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc  "Savings plan"
  total 0.00050000 btc, spendable 0.00030000 btc, unspendable 0.00020000 btc
```

On each network, the address with the largest total comes first, or the one
with the smallest with `--reverse`. Each address takes two lines. The first
line gives its path, which starts with the type of its account, then the
address and its label, or `change address`, and its
[tags](tags.md), each between brackets. The type
tells apart the two addresses at `/0/0`, one in each account. The second line
gives the three amounts of the address. The unspendable amount counts the
coins that a pending transaction, `lockcoin` or a [tag](tags.md#hw-tag) locks, the
coins that [hold tokens](coins.md#coins-that-hold-tokens), the unconfirmed payments
from other wallets, and the coinbase coins with fewer than 100 confirmations.

The totals repeat those of [`portfolios`](wallets-and-portfolios.md#hw-portfolios), on purpose. They
are the same figures, beside the addresses that add up to them. Each total is
for one network, since `hw` never adds the coins of two networks.

**Before the first sync.** Until the portfolio has synced on a network, `hw`
knows nothing about what its addresses hold there, and has no coin to list.
When the portfolio has addresses on such a network, the title line of the
network reads `not synced` in place of the amounts, with no address under it:

```console
$ hw balances
portfolio0  btc  not synced
```

`not synced` does not mean that the addresses hold nothing. A computer that
signs offline never syncs: read what the addresses hold on the online
computer. `--tabular` shows the same line. With `--json`, the group of such
a network has the key `synced`, which is then `false`, a total of zeros and
no address. A `--csv` file has a row for each address that holds coins, so
it has none for such a network. A network where the portfolio has no address
has no line, as in `portfolios`.

`--verbose` gives the total and the number of coins of each address, what it
can spend now, and what it cannot spend, in four parts. The parts are what
pending transactions lock, what you locked with `lockcoin`, what a tag of the
address locks, and what is not spendable yet. That last part counts the
unconfirmed payments from other wallets, which wait for a confirmation, and
the coinbase coins, which wait for 100 of them.
An address with a coin that [holds tokens](coins.md#coins-that-hold-tokens) has a
fifth part, `Locked by tokens`.

`--tabular` shows each address on one row of a table: its type and its path,
the address, the value of its coins, what it can spend now and the rest, each
with its unit, its tags, and its label, or `change address`.

`--tag TAG` lists only the addresses that have the tag. Repeat it for several
tags: the listing then shows the addresses that have any one of them, and its
first line names those tags. The total of each network then adds up those
addresses alone. So `hw balances --tag savings` tells what the savings hold,
and what a payment with `--spend-from-tag savings` can spend. For a tag that
[locks its coins](tags.md#hw-tag), the listing counts that amount as unspendable,
since no other payment spends it:

```console
$ hw balances --tag savings
Addresses tagged savings

portfolio0  btc  total 0.00050000 btc, spendable 0.00030000 btc, unspendable 0.00020000 btc

bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc  "Savings plan"  [savings]
  total 0.00050000 btc, spendable 0.00030000 btc, unspendable 0.00020000 btc
```

`--untagged` lists only the addresses that have no tag. The total of each
network then tells what is in no group. With `--tag` as well, the listing
shows both.

`--csv FILE` writes the addresses to a [CSV file](listings.md#listings): the wallet, the
portfolio, the network and the type of each, the address, its path, its chain,
its label and its tags, its total, what it can spend, and the parts it
cannot spend: the four above, then what its coins that hold tokens are worth.
Then come the columns that the file of
[`addresses`](#hw-addresses) ends with: its confirmed and unconfirmed
balances, what it received, its coins and transactions, and when it was
created. The two files split the same coins two ways: by what you can spend,
and by what is confirmed. This one also says why the rest cannot be spent.

```console
hw balances
hw balances --network bch
hw balances --type bip44                    # what the legacy addresses still hold
hw balances --verbose
hw balances --tabular
hw balances --tag savings                   # what the addresses of a tag hold
hw balances --untagged                      # what is in no group
hw balances --csv balances.csv
hw balances --reverse                       # the smallest total first
```

## `hw label`

`hw label ADDRESS|TXID|PATH|portfolio|wallet LABEL` sets the label of a
receiving address, of a transaction, or of a contact of the
[address book](address-book.md). After the word `portfolio` or the word
`wallet`, it sets the description of the active portfolio or of its wallet.
The new label or description replaces the old one. An empty label, `""`,
removes it.

| Words | What `label` labels |
|---|---|
| `ADDRESS LABEL` | That receiving address of the wallet, or that contact of the address book |
| `--contact ADDRESS LABEL` | That contact of the address book, and never an address of the wallet |
| `bip84/0/i LABEL` | The receiving address number `i` of the account of that type, in the active portfolio. A path without the type, such as `/0/i`, is in the account that `--type` picks |
| `TXID LABEL` | That transaction, by its txid, or by its nosigHash while it is pending |
| `portfolio DESCRIPTION` | The active portfolio |
| `wallet DESCRIPTION` | The wallet of the active portfolio |

```console
hw label ADDRESS "rent from Bob"
hw label --contact ADDRESS "Mr Smith"       # a contact, also when a wallet holds its address
hw label bip84/0/3 "rent from Bob"          # the address at a path
hw label /0/3 "rent from Bob" --type bip84  # the same path, of the account --type picks
hw label NOSIGHASH "rent of October"
hw label TXID "salary"
hw label TXID ""                            # removes the label
hw label portfolio "daily spending"         # describes the active portfolio
hw label wallet "paper backup in the safe"  # describes its wallet
hw switch 1                                 # then describe portfolio1
hw label portfolio savings
```

A label and a description do the same job. They say what a thing is for, in
your own words. So one command sets them all, and the words you type tell
`label` which thing to label. To put several addresses or transactions in a
group that the other commands work on, give them a
[tag](tags.md) instead.

A label or a description is one line of text, as the screen shows it. `label`
refuses one that starts or ends with a space, which a slip with the quotes
leaves. It also refuses one that holds a line break, a tab or another
character that a screen does not show as text. Such a character is often
pasted unseen, so the refusal names the first one, written as the views write
it:

```console
$ hw label bip84/0/3 "rent "
Error: The label must not start or end with a space
$ hw label bip84/0/3 $'rent\tof May'
Error: The label must not contain a line break or a control character: it holds
\t
```

The label of [`receive`](#hw-receive), of [`newcontact`](address-book.md#hw-newcontact) and
of a payment follows the same rule, and is refused before the command does
anything. The rule is for what you type. A label that
[`importwallet`](wallets-and-portfolios.md#hw-importwallet) reads from a file is taken as it is.

The views show a label or a description between double quotes. A double quote
of the label itself shows as `\"`, and a backslash as `\\`, so that the last
quote is where the label ends.

**An address.** `label` finds the portfolio and the account of an address by
itself. So it takes no `--type` with an address, and it labels the address
whichever portfolio is active. Change addresses take no label. They take
tags, with [`tag`](tags.md#hw-tag).

**A contact.** When no wallet of the database holds the address, `label`
looks for it in the address book, and labels its contact. The label says
whose address it is. `label` answers with the contact, as
[`newcontact`](address-book.md#hw-newcontact) does. `label` refuses an address that is in
neither, and names the command that adds it. An address of the wallet that
this computer has not generated is in neither, so the refusal does not say
whose address it is:

```console
$ hw label 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ Zoe
Error: The wallet has not generated the address
1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ on this computer, and it is not in the
address book. To add an address of somebody else to the address book, run: hw
newcontact 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ LABEL
```

A wallet of the database may
[come to hold the address of a contact](address-book.md#address-book).
`label` then labels the address of the wallet. To label the contact, add
`--contact`. `label` looks for the address in the address book only, and
changes the label of the contact and nothing else. It refuses an address that
is not in the address book, also when a wallet holds it:

```console
$ hw label --contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj Savings
Error: The address book has no contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj. hw
contacts lists them.
```

`--contact` goes only with an address. A script that changes the label of a
contact gives it each time: without it, the same command could one day label
an address of the wallet.

**A path.** A path names an address of the active portfolio, the way the views
write it, such as `bip84/0/3`. It must be a path of the receiving chain,
`/0/i`, since change addresses take no label. The portfolio must have given
the address out: `addresses` lists those it gave out. A path without the
type, such as `/0/3`, is in the account that `--type` picks, or in the
account of the default type. `label` refuses `--type` with a path that names
its type.

**A transaction.** Name a pending transaction by the hash that `pendingtxs`
shows, and a transaction of the history by its txid. Give either hash in full
or by its [short id](command-line.md#short-ids). A pending transaction keeps its label in
its file while an offline computer signs it, and in the history once the
network has the transaction. A label that you set while the file is away
stays when the signed file comes back.

`send`, `sendall`, `preparetx`, `preparesendall`, `sweep` and `preparesweep`
take a `--label`, and `bumpfee` gives a replacement the labels of the transactions
it replaces. A transaction between two portfolios of the wallet gets the
label in both.

`label` answers with the transaction in full once, as the portfolio that pays
it sees it. When no portfolio of the wallet pays it, the view is that of the
active portfolio, if it holds the transaction. A line below names the other
portfolios that hold the transaction, which got the label too. After
`hw label TXID ""`, which removes the label in each of them, that line starts
with "Also unlabelled in". [`show`](#hw-show) prints the view of each
portfolio:

```console
$ hw label b249337e "Savings"
14 Nov 2023 23:13  Outgoing     -0.00022260 btc  1 confirmation
  Portfolio: portfolio0, not the active portfolio1
  ...
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0 of portfolio0

Also labelled in portfolio1 of wallet0.
```

**A portfolio or a wallet.** After the word `portfolio`, the label is the
description of the active portfolio. After the word `wallet`, it is the
description of the wallet of the active portfolio. `portfolios` shows the
description of a portfolio after its name, and that of a wallet at the end of
the line of the wallet. The file of [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) carries
both. `label` answers with the portfolio, as `portfolios` shows it:

```console
$ hw label wallet "paper backup in the safe"
wallet0  fingerprint bc560f95  "paper backup in the safe"
  * portfolio0  "daily spending"
      created 11 Nov 2026
      btc  total 0.00000000 btc, spendable 0.00000000 btc, no coins, 1 address
```

Wallets and portfolios have fixed names, such as `wallet0` and `portfolio0`,
which follow their indexes and cannot be changed. To describe another
portfolio, switch to it first. To describe another wallet, switch to one of
its portfolios. `label` takes the words `portfolio` and `wallet` alone, not
a name with its index, such as `portfolio1`.

> **Good to know**
>
> - **`--network` is needed only when several addresses match.** The test
>   networks share their keys, so the wallet may have the same address on
>   several of them. A portfolio also has an address at the same path on each
>   network where it gave one out. `--network` then says which address to
>   label. Without it, `label` takes the only one, or else the one on the
>   default network.
> - **`label` always takes two words.** The first says what to label, and
>   the second is the label. `label` refuses a label alone, and gives the
>   command to type. So a mistyped address whose label you left out is
>   never taken for a description:
>
>   ```console
>   $ hw label "daily spending"
>   Error: label needs what to label, then the label: hw label ADDRESS|TXID|PATH
>   LABEL. To describe the active portfolio, run: hw label portfolio 'daily
>   spending'. To describe its wallet, run: hw label wallet 'daily spending'
>   ```
> - **A description is free text on one line, and it is not a name.** No
>   command takes a description in place of an index, so two portfolios may
>   have the same description.

[BIP 321]: https://github.com/bitcoin/bips/blob/master/bip-0321.mediawiki
[BIP 329]: https://github.com/bitcoin/bips/blob/master/bip-0329.mediawiki

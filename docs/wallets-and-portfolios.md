# Wallets and portfolios

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

## Where a command works

`hw` never asks you to create an account or to name one. It keeps a wallet for
each mnemonic, and portfolios in each wallet. A portfolio holds all the
accounts of the wallet that have the same account index, on every network and
for both types of address. The commands work in one portfolio, the active
portfolio. The database records which one it is. With one mnemonic, the
active portfolio is `portfolio0` of `wallet0`, and you never name it. You only
say the network and the type of address you want, and each has a default.

| Term | What it is |
|---|---|
| Wallet | The master key of one mnemonic. A mnemonic with a passphrase gives another master key, so it is another wallet. |
| Portfolio | All the accounts of a wallet that have the same account index. `portfolio0` holds the accounts at index 0. |
| Active portfolio | The portfolio the commands work in. The first portfolio created becomes active, and only [`switch`](#hw-switch) changes it. |
| Account | One derivation path, `m/purpose'/coin type'/index'`, on one network. |
| Type | The type of address of an account: `bip44` or `bip84`. |

**Why portfolios.** A mnemonic gives one account for each purpose, each coin
and each index. A wallet built on single accounts makes you create each one
and name it. You must then tell every command which account you mean. Most
people only ever use the first index. So `hw` groups the accounts by their
index, and creates all the accounts of an index at once. A new portfolio is
ready for Bitcoin and Bitcoin Cash, with legacy and native SegWit addresses,
and there is nothing to set up. A second portfolio is for funds you keep apart,
such as savings. A payment spends the coins of one portfolio only, so it never
mixes the two.

The design gives up two things. An account has no name of its own, since the
network and the type already tell it apart in its portfolio. You also cannot
import a single key, such as an extended public key from another wallet. Such
a key is one account, and it does not say which portfolio it belongs to.

### What a portfolio holds

`hw` creates a portfolio with all its accounts at once. A portfolio has twelve
accounts, which come from five keys. In these paths, `i` is the index of the
portfolio:

| Path | Type | Networks |
|---|---|---|
| `m/44'/0'/i'` | `bip44` | `btc` |
| `m/84'/0'/i'` | `bip84` | `btc` |
| `m/44'/145'/i'` | `bip44` | `bch` |
| `m/44'/1'/i'` | `bip44` | Every test network: `btctest`, `btctest4`, `btcreg`, `bchtest3`, `bchtest4` and `bchreg` |
| `m/84'/1'/i'` | `bip84` | The test networks of Bitcoin: `btctest`, `btctest4` and `btcreg` |

The type says which addresses an account has:

| Type | Addresses | On Bitcoin, they start with |
|---|---|---|
| `bip44`, the default | Legacy P2PKH | `1` |
| `bip84` | Native SegWit P2WPKH | `bc1q` |

A payment that spends `bip84` coins pays about 40% less in fees. Other wallets
make `bip84` accounts by default. `hw` can pay any kind of address from either
type.

**The test networks share their keys.** Every test network uses the coin type
`1'`. So `btctest` and `btctest4`, for example, derive the same keys and the
same addresses. This causes no mix-up. `hw` keeps the addresses, the coins and
the transactions of each network apart, and knows which addresses it gave out
on each.

**Names and descriptions.** Wallets and portfolios have fixed names that
follow their index: `wallet0`, `wallet1`, `portfolio0`, `portfolio1` and so on.
You cannot rename them. The name of a portfolio comes from its account index,
so it is the same on every computer that holds the wallet. With a name of
your choice, you would have to keep the name the same on the offline and the
online computer. A description says what a wallet or a portfolio is for, in
your own words. [`label`](addresses.md#hw-label) sets it, after the word `portfolio` or
the word `wallet`, and `portfolios` shows it.

A new wallet takes the lowest free index. When you delete a wallet, the other
wallets keep their names. After you delete `wallet0`, `wallet1` is still
`wallet1`, and the next new wallet becomes `wallet0`. So a name does not
identify a wallet for ever. The fingerprint of its master key does, and
[`portfolios`](#hw-portfolios) shows it after the name of the wallet.

### The active portfolio

The database keeps one portfolio as the active one. Most commands work in it.
`receive` gives out its addresses, `txs` lists its transactions, and
`send` and `preparetx` pay from it. You do not name a portfolio when you type
them. A program that runs `hw` does, with `--in-wallet` and `--in-portfolio`,
so that a `switch` in a terminal does not change where it works: see
[The portfolio a program names](scripts.md#the-portfolio-a-program-names).

The first portfolio created in a database becomes the active one, whether
`newportfolio`, `recover` or `importwallet` creates it. A command that creates
several makes the first one active: `portfolio0` of a new wallet, or else the
lowest index it creates. A portfolio that you create later does not become
active. The answer of the command then says which portfolio is still active,
and gives the `switch` command that makes the new one active. After the first
portfolio, only [`switch`](#hw-switch) changes the active portfolio:

```console
hw switch 1                                 # portfolio1 of the same wallet
hw switch --wallet 1                        # portfolio0 of wallet1, another mnemonic
```

The portfolio stays active for every command until the next `switch`.
[`portfolios`](#hw-portfolios) marks it with a `*`:

```console
$ hw portfolios
wallet0  fingerprint bc560f95
  * portfolio0  "daily spending"
      created 11 Nov 2026
      btc  total 0.00000000 btc, spendable 0.00000000 btc, no coins, 1 address

    portfolio1  "savings"
      created 11 Nov 2026
      btc  total 0.00000000 btc, spendable 0.00000000 btc, no coins, 1 address
```

[`showconfig --portfolio`](#hw-showconfig) names it alone:

```console
$ hw showconfig --portfolio
The active portfolio is portfolio0 of wallet0.
```

**Why one active portfolio.** You always know where `hw` works, and you never
type it. An option on every command would make you name the portfolio each
time. A slip of the finger would then give out an address of the wrong
portfolio, or pay from it. A default in the configuration file would be hard
to keep right. That file is separate from the database, so the default could
name a portfolio that was deleted, or a portfolio of another database. `hw`
keeps the active portfolio in the database itself, beside the portfolios. So
it always names a portfolio that exists. `switch` refuses a portfolio that the
database does not have. `deleteportfolio` refuses the active portfolio.
`deletewallet` refuses the wallet of the active portfolio while the database
has another wallet to switch to.

The cost is that the command line does not show which portfolio is active.
`portfolios` and `showconfig` show it, and so do the answers of the commands
that create a portfolio. A script that needs a given portfolio and reads JSON
[names it](scripts.md#the-portfolio-a-program-names) in each command. Another
script runs `switch` before its commands, and that portfolio stays active
after the script ends.

`switch` takes a wallet and a portfolio by their index, `0` for `wallet0`, or
by their name, as in `hw switch portfolio1`. An index must be below
2147483648, which is 2^31. The index of a portfolio is the last step of the
paths of its accounts, and [BIP32] allows that many hardened steps. `hw`
refuses a larger index.

### The two options

Two options say which account of the active portfolio a command works on:
`--network` and `--type`. Each has a default, and a key of the
[configuration](configuration.md#configuration) changes that default.

| Option | What it picks | Default | Configuration key |
|---|---|---|---|
| `--network NET`, or `-n` | `btc` or `bch`, or another [network you show](#shown-and-hidden-networks) | `btc` | `default-network` |
| `--type TYPE`, or `-t` | `bip44` or `bip84` | `bip44` | `default-type` |

```console
hw receive                                  # the active portfolio, on btc, bip44
hw receive --type bip84                     # the same portfolio, a native SegWit address
hw receive --network bch                    # the same portfolio, on Bitcoin Cash
```

The name of a network may be typed in capitals: `--network BTC` is
`--network btc`.

[`setconfig`](#hw-setconfig) writes the defaults to the configuration file,
so that you do not have to edit it:

```console
hw setconfig --type bip84                  # native SegWit addresses from now on
hw setconfig --network bch                 # work on Bitcoin Cash
```

[`showconfig`](#hw-showconfig) shows them, as in
`hw showconfig --network --type`.

The table gives the defaults that apply when the configuration file does not
set these keys. The [setup](quick-start.md#set-up-hw) asks you for both, and writes your
answers to the file. The default type is `bip44` because it is the one type
that every network has.

The defaults of the network and the type are in the configuration file, while
the active portfolio is in the database. The network and the type are a
preference, the same for every portfolio, and they never name something that
a command can delete. The active portfolio names a part of the wallet, so the
database keeps it.

**Bitcoin Cash has `bip44` only.** The networks of Bitcoin Cash, `bch`,
`bchtest3`, `bchtest4` and `bchreg`, have no SegWit. They use `bip44` whatever
`default-type` says, and they refuse `--type bip84`. So a default of `bip84`
is safe if you use both chains: `hw receive --network bch` still gives an
address of Bitcoin Cash.

**On Bitcoin Cash, give the address of somebody else in its CashAddr form.**
Bitcoin Cash writes one address in two forms. The CashAddr form, such as
`bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a`, is valid on Bitcoin
Cash only. The legacy form, such as `1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu`, is
the form of Bitcoin, and the same text is a valid address on both chains. It
does not say which chain the payee uses, and coins sent on the wrong chain are
hard to get back, or lost. So `hw` refuses a legacy address on a network of
Bitcoin Cash wherever you name somebody to pay or to keep: a recipient of
[`send`](payments.md#hw-send), [`preparetx`](payments.md#hw-preparetx), [`sendall`](payments.md#hw-sendall) and
[`preparesendall`](payments.md#hw-preparesendall), a `--sweep-to` address of
[`sweep`](sweeps.md#hw-sweep) and [`preparesweep`](sweeps.md#hw-preparesweep), and the address
of [`newcontact`](address-book.md#hw-newcontact). The refusal gives the CashAddr form of the
address:

```console
$ hw preparetx 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu:0.0002 --network bch --fee-rate 10
Error: 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu is a legacy address, which is valid on
btc too. To pay it on btc, give --network btc. To pay it on bch, give its
CashAddr form: bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a
```

Ask the payee which chain the address is for before you copy that form. A
payment to several legacy addresses gets one refusal, with the CashAddr form
of each address on a line of its own. With the refusal, `hw` always shows the
address you typed, on the computer that signs too, so you can compare it with
the one the payee gave.

The prefix is optional. `qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a` is the
same address, and it is valid on `bch` only, since the checksum of a CashAddr
address covers its prefix.

`hw` still reads a legacy address of Bitcoin Cash where the address names
something it has already, and nothing is paid: an address of your wallet or a
contact for `show`, `label`, `tag` and `untag`, a `--spend-from` address, a
`--sweep-from` address, and the address of `signmsg` and `verifymsg`. A paper
wallet from before Bitcoin Cash has a legacy address, and `--sweep-from` takes
it.

### Shown and hidden networks

A portfolio has accounts on eight networks, and most people work on two of
them. So `hw` shows some networks and hides the others. The
[setup](quick-start.md#set-up-hw) asks which ones. Unless you check others there, `hw`
shows `btc` and `bch`, and hides the six test networks. The answers of the
commands then have no line about a test network that you never use.

One of the test networks is deprecated: `btctest`, the testnet3 of Bitcoin.
It still works, and the setup marks it. Bitcoin Core has deprecated testnet3
for testnet4, and haskoin-core, the library that `hw` is built on, has
deprecated the network and will remove it. `hw` will remove it then. Test on
`btctest4` instead. The testnet3 of Bitcoin Cash, `bchtest3`, is not
deprecated: Bitcoin Cash Node still runs it.

The key of each network in the
[configuration file](configuration.md#a-server-for-each-network) says whether
`hw` shows it, so one setting says both what you see and which server `hw`
asks:

| The key of the network | `hw` shows it | `hw` asks about it |
|---|---|---|
| The address of a haskoin-store, as `host-btc = "https://api.haskoin.com/btc/"` | Yes | That server |
| `"local"` | Yes | The [indexer](indexer.md#the-indexer) of `hw` |
| `"offline"` | Yes | No server |
| `"none"`, or no key | No | No server |

`offline` is for a network that you work with and that has no server, as on
the computer that [signs offline](quick-start.md#signing-on-an-offline-computer): it shows its
networks, and asks nothing. `hw` asks no server about a hidden network.
[`sync`](#hw-sync) and [`recover`](#hw-recover) leave it alone, so `recover`
does not find a portfolio that was paid on a hidden network only. Show the
network first.

Everything leaves the hidden networks out. A listing has no section for them,
`portfolios` has no line for them, and `--network` cannot name them. The JSON
answers, the CSV files, the spreadsheet of `exportsheet`, the journal of
`exportjournal`, the reports of `report` and
[tab completion](shell-completion.md#shell-completion) leave them out too.

`hw` still does not say that a portfolio is unused when it is used on a
hidden network. [`portfolios`](#hw-portfolios) writes
`nothing on the shown networks` for a portfolio that has addresses or coins
on hidden networks only, and `no addresses yet` for a portfolio that has none
at all.

[`setconfig --host`](#hw-setconfig) shows and hides networks, so that you do
not have to edit the configuration file:

```console
hw setconfig --host btctest4=offline       # show a hidden network, with no server
hw setconfig --host btctest4=local         # show it, with the indexer of hw
hw setconfig --host bch=none               # hide a network
```

`hw` refuses a command that names a hidden network. The error says which
networks `hw` shows, and gives the command that shows the hidden one too:

```console
$ hw receive --network btctest4
Error: The network btctest4 is hidden. hw shows btc and bch. To show btctest4
too, run this command, with the address of its haskoin-store for URL, local for
the indexer of hw, or offline to work on it without a server:
  hw setconfig --host btctest4=URL
```

A command that is given an address, a coin or a transaction looks for it on
the shown networks. When the wallet has it on hidden networks only, `hw`
refuses the command the same way. Answering that the wallet does not have it
would be untrue. `hw` also refuses this way an address that the wallet does
not have and that is valid on hidden networks only: every command that could
take it, such as [`newcontact`](address-book.md#hw-newcontact), needs the network shown
first. [`verifymsg`](messages.md#hw-verifymsg) is the exception. It takes anyone's
address, reads nothing of the wallet, and checks a signature the same way on
every network. So it reads an address of a hidden network too.

```console
$ hw show mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih
Error: The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest and
btctest4, which are hidden. To show one of them, such as btctest, run this
command, with the address of its haskoin-store for URL, or offline to work on it
without a server:
  hw setconfig --host btctest=URL
```

**The default network is always shown.** A command works on the default
network when you give no `--network`, so `hw` must show it. `setconfig`
refuses to hide it, and refuses a hidden network as the default. One command
can make both changes:

```console
hw setconfig --host btctest4=offline --network btctest4    # show it, and make it the default
hw setconfig --host btc=none --network bch                 # hide the default, and name another
```

**Show one test network, not all of them.** The test networks
[share their keys](#what-a-portfolio-holds), so an address of `btctest4` is
also one of `btctest`. With both shown, a command given such an address may
ask for `--network`. With `btctest4` shown alone, it never asks.

**Why one key says both.** A network that `hw` shows and a server it asks are
two settings that must agree: a shown network with no word about its server,
or a server for a network that you do not see, would only confuse. So the key
of the network says both, and `offline` covers the shown network with no
server. A network that a later version of `hw` adds has no key in your file,
so it stays hidden until you give it one.

Hiding a network deletes nothing. Its addresses, coins, transactions and
labels stay in the database, and [`exportwallet`](#hw-exportwallet) and
[`backup`](the-wallet.md#hw-backup) still write them. A hidden network still counts for
[`deleteportfolio`](#hw-deleteportfolio), which refuses to delete a portfolio
that was used on any network.

### What each command takes

Not every command works in the active portfolio. A command about the whole
wallet, such as `sync`, covers every portfolio. A command that is given a
transaction, a coin or an address finds the portfolio that it belongs to, so
it needs no `switch`. The table is about the commands as you type them. A
program can keep a command to one portfolio: see
[The portfolio a program names](scripts.md#the-portfolio-a-program-names).

| Commands | Where they work |
|---|---|
| `receive`, and `show` with a path or with no argument | On one account of the active portfolio. `--network` and `--type` pick it, each with its default. |
| `send`, `sendall`, `preparetx`, `preparesendall` | They spend the coins of the active portfolio on one network, of both types together. `--coin-type` narrows them down to one type. The coins and addresses that `--coin` and `--spend-from` name must be in the active portfolio. `--spend-from-tag` spends the coins at the addresses of the active portfolio that have the [tag](tags.md). |
| `addresses`, `balances`, `coins`, `txs` | They list the whole active portfolio, in a section for each [shown network](#shown-and-hidden-networks). `--network` and `--type` show one network or one type only. `txs` takes no `--type`. `--tag` lists only the rows that have a [tag](tags.md), and `--untagged` only the rows that have none. |
| `activity` | It sums up the whole active portfolio, in a section for each [shown network](#shown-and-hidden-networks). `--network` shows one network only. It takes no `--type` and no `--tag`. |
| `checkmnemonic`, `label portfolio`, and `label`, `tag`, `untag` and `signmsg` with a path | On the active portfolio. `label wallet DESCRIPTION` describes its wallet. |
| `portfolios`, `pendingtxs`, `sync`, `exportsheet`, `exportjournal`, `report` | They cover every portfolio of every wallet. `--network` narrows `pendingtxs` and `sync` down to one network. `--wallet` and `--portfolio` narrow `report` down to one wallet or to one portfolio, as they narrow `exportwallet`. `sync` works on the hidden networks too, and the five others leave them out. |
| `tags`, `renametag`, `deletetag`, and `tag` with a tag alone | They work on the whole database. A [tag](tags.md) is the same in every portfolio of every wallet, with one colour. |
| `newcontact`, `contacts`, `deletecontact`, and `label`, `tag`, `untag` and `show` with the address of a contact | They work on the [address book](address-book.md), which belongs to the whole database and not to a portfolio. `--network` picks the network of a contact whose address is valid on several networks. |
| `exportwallet` | It writes every portfolio of every wallet, on the hidden networks too. `--wallet` writes one wallet only. `--portfolio` writes one portfolio only, of the wallet `--wallet` names, or else of the wallet of the active portfolio. |
| `signtx`, `signsweep`, `importtx`, `bumpfee`, `sweep`, `preparesweep`, and `show` with a transaction or a transaction file | They find the portfolio from the transaction, or from the destinations of a sweep. When several portfolios match, the active portfolio decides, as the paragraph below this table explains. |
| `lockcoin`, `unlockcoin`, `signmsg` and `show` with an address or a coin, and `label`, `tag` and `untag` with an address or a transaction | They find the portfolio from the address or the coin. A transaction gets its label and its tags in every portfolio that holds it. You need `--network` only when the wallet has the address or the coin on several shown test networks. |
| `importwallet`, and `show` with a file of a wallet | They find each wallet from the file. `--wallet` names one wallet of the file, by its fingerprint, and `--portfolio` one portfolio. The command then reads only that wallet or that portfolio. |
| `show` with a database file | It lists every wallet and every portfolio of the file, whichever portfolio is active, and takes no option. |
| `switch` | Its argument names the portfolio to make active, or `--portfolio` does, and `--wallet` names its wallet. Without `--wallet`, it is the wallet of the active portfolio. Without a portfolio, it is `portfolio0` of the wallet `--wallet` names. |
| `deleteportfolio`, `deletewallet` | The active portfolio never decides what they delete. Each takes what to delete as its argument. `deleteportfolio` takes a portfolio of the wallet of the active portfolio, and refuses the active one. `deletewallet` takes a wallet, and refuses the wallet of the active portfolio while another wallet exists. |

A transaction can involve several portfolios. A transfer between two portfolios
belongs to the one that pays it, since that one locks the coins and signs. When
several portfolios pay, or when none pays and the transaction pays several,
`hw` uses the active portfolio if it is one of them. Otherwise it names them,
and stops:

```console
$ hw importtx signed.psbt
Error: The transaction spends from several portfolios, portfolio0 of wallet0 on
btc and portfolio0 of wallet1 on btc: switch to the one to use first
```

Run `switch` to make the right one active, and run the command again. The
destinations of a sweep follow the same rule. The active portfolio decides in
these cases only. A transfer stays with the portfolio that pays it, whichever
portfolio is active.

A command that finds the portfolio by itself may answer about another
portfolio than the active one. The paths and labels it shows are then those of
that portfolio. The field that names the portfolio says so, in yellow on a
terminal. For a transaction it reads
`Portfolio: portfolio0, not the active portfolio1`. For an address or a coin,
the `Account` field reads `portfolio0, not the active portfolio1  btc  bip84`.
`hw` shows a transfer as the paying portfolio sees it, even when the receiving
portfolio is active. The paying portfolio signs the transfer, so what `signtx`
shows before it asks for the mnemonic matches what the mnemonic signs.

### Paths of another portfolio

A path alone, such as `bip84/0/3`, always means an address of the active
portfolio. `show`, `label`, `tag`, `untag`, `signmsg`, `--spend-from` and
`--change-back` read a path that way. When `hw` shows a path of another
portfolio, it names that portfolio after the path, as in
`bip84/0/3 of portfolio1`. So you never mistake it for a path that you can
type. When the database has several wallets, `hw` names the wallet too, as in
`bip84/0/3 of portfolio1 of wallet0`. See
[How the views name a portfolio](#how-the-views-name-a-portfolio).

You see such paths in two cases. The first is a payment between two
portfolios. `hw` knows the address that the payment pays in the other
portfolio, and shows it as an address of the wallet, not as a stranger's:

```console
$ hw show a1075db5
14 Nov 2023 23:13  Outgoing     -0.00041000 btc  2 confirmations
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  Txid     : a1075db5c0ffee00000000000000000000000000000000000000000000000001
  Short id : a1075db5
  Time     : 14 Nov 2023 23:13:20 CET
  Fee      : 0.00001000 btc, 4.4 sat/vB
  Lock time: block 800002
  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00040000 btc  bip44/0/0 of portfolio1
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00009000 btc  bip44/1/0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0

14 Nov 2023 23:13  Incoming     +0.00040000 btc  2 confirmations
  Portfolio: portfolio1, not the active portfolio0
  ...
  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00040000 btc  bip44/0/0 of portfolio1
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0
```

`show` gives the view of each portfolio that the payment concerns, the view of
the portfolio that pays first. The second view above is the second case: a
view of another portfolio than the active one. Every path in such a view names
its portfolio, even a path of the active portfolio. Such a view holds paths of
two portfolios, so a path alone could mean either. Here `portfolio1` is
active, and the view of `portfolio0` still comes first:

```console
$ hw show a1075db5
14 Nov 2023 23:13  Outgoing     -0.00041000 btc  2 confirmations
  Portfolio: portfolio0, not the active portfolio1
  ...
  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00040000 btc  bip44/0/0 of portfolio1
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00009000 btc  bip44/1/0 of portfolio0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0

14 Nov 2023 23:13  Incoming     +0.00040000 btc  2 confirmations
  Portfolio: portfolio1
  ...
  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00040000 btc  bip44/0/0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0
```

An address of another portfolio is blue on a terminal, like every address of
the wallet. Blue means that the address is yours, which is the first thing to
check about an address you pay. The name of its field, `To` here, says that
the payment goes there. The amount is not green, since it leaves the portfolio
of the view. The label of the address, if it has one in its portfolio, is on
the line below.

The short views name such an address by its path and its portfolio, in place
of the address: `to bip44/0/0 of portfolio1`. The label of the payment comes
after it. For an address of another wallet, the short views show the label of
the payment in place of the address. For an address of another portfolio, they
keep the path, because it tells you that the payment went to you.

The answers about one address, one coin or one transaction follow this rule,
and so does `pendingtxs`, which lists every portfolio. `addresses`,
`balances`, `coins` and `txs` list the active portfolio, so their own paths
name no portfolio. In `--json`, a transaction gives these addresses under
`otherportfolios`, each with its `wallet`, `portfolio`, `type`, `path` and
`label`. They stay under `otheroutputs` and `otherinputs` as well, with their
values.

> **Good to know**
>
> - **`hw` knows an address of a portfolio once that portfolio gave it out.**
>   An address further along its chain, which no `receive` gave out and no
>   `sync` found, is shown as an address of another wallet. An offline
>   computer that never ran `receive` knows no address, so it shows every
>   address of another portfolio that way.
> - **The other portfolio must be in the same database.** To this database, a
>   portfolio kept on another computer is another wallet.
> - **The row of a transaction in a spreadsheet does not name the other
>   portfolio.** In that row, `exportsheet` and `--csv` give an address of
>   another portfolio without a path, like an address of another wallet. In
>   the file of [`exportsheet`](the-wallet.md#hw-exportsheet), the tab that lists the
>   addresses of the transactions names the portfolio that holds the address,
>   with its path.

### How the views name a portfolio

A listing and the details of an address, a coin or a transaction name the
portfolio they are about. With one wallet in the database, they name the
portfolio alone, as in `portfolio1`. So with one mnemonic you never see a
wallet name there. With several wallets, they name the wallet of every
portfolio,
`wallet0` too, as in `portfolio1 of wallet0`.

The rule is the same wherever a view names a portfolio. That covers the
`Portfolio` and `Account` fields, the note about the active portfolio, the
titles of the listings and the portfolio after a path. It also covers the
answer of `sync` and `recover`, and their status line.

With several wallets, a portfolio named alone could be misread. Here
`portfolio0` of `wallet0` pays `portfolio0` of `wallet1`, which is active.
`show` gives the view of each. In the second view, `portfolio0` alone after
the first path would read as the portfolio of that view:

```console
$ hw show c3e5a7b9
14 Nov 2023 23:13  Outgoing     -0.00041000 btc  2 confirmations
  Portfolio: portfolio0 of wallet0, not the active portfolio0 of wallet1
  ...
  To       : 1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2  0.00040000 btc  bip44/0/0 of portfolio0 of wallet1
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00009000 btc  bip44/1/0 of portfolio0 of wallet0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0 of wallet0

14 Nov 2023 23:13  Incoming     +0.00040000 btc  2 confirmations
  Portfolio: portfolio0 of wallet1
  ...
  To       : 1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2  0.00040000 btc  bip44/0/0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0 of wallet0
```

These cases do not follow the count of the wallets in the database:

- `portfolios` always names the wallet of each portfolio. It is where you
  tell the wallets apart.
- A message that is a sentence names the portfolio and its wallet, as in
  `Created portfolio0 of wallet0`. So do the errors, and a suggested `switch`
  to another portfolio.
- [`show FILE`](addresses.md#hw-show) of a file of a wallet counts the wallets of the
  file, not of the database. It names the wallet of each account when the
  file holds several.
- [`show FILE`](addresses.md#hw-show) of a database file names each wallet of the file on
  a line of its own, with its portfolios under it.

The next steps a command suggests work in the active portfolio, so they name
no portfolio. A step about another portfolio starts with the `switch` to it.
This happens after a command creates a portfolio that does not become active.
It also happens after a `sync` that finds a pending transaction in conflict in
another portfolio, or new transactions in other portfolios only.

### What the accounts of a portfolio share

On a network, the accounts of a portfolio work as one:

- **A payment spends both types together.** `preparetx` and `send` select
  among every coin of the portfolio on the network, `bip44` and `bip84`
  alike. You can move to native SegWit addresses and still spend your legacy
  coins, with no transfer between accounts first.
- **A transaction is shown as the portfolio sees it.** It is `Incoming` when
  funds enter the portfolio, and `Outgoing` when they leave it. It is
  `Internal` when funds move inside the portfolio, from a `bip44` address to a
  `bip84` one for example. A payment from `portfolio0` to `portfolio1` is
  outgoing in `portfolio0` and incoming in `portfolio1`.
- **A balance is for one network.** On `btc`, it adds up the `bip44` and
  the `bip84` account. `hw` never adds the balances of two networks, since
  they are different coins.

> **Good to know**
>
> - **The listings do not use the default network or type.** Without
>   `--network` and `--type`, `addresses`, `balances`, `coins` and `txs` show
>   the whole portfolio, whatever `default-network` and `default-type` say.
>   The two keys set the account from which `receive` gives an address. They
>   also set the network a payment spends on, and the type of its change when
>   it spends coins of both types.
> - **Some commands find the portfolio themselves.** `signtx`, `importtx`,
>   `bumpfee`, `sweep` and `preparesweep` use the portfolio of the
>   transaction, whichever portfolio is active. A transaction between two portfolios
>   belongs to the one that pays. `show` shows a transaction file as that
>   portfolio sees it, and a transaction of the wallet as each portfolio that
>   holds it sees it. A view of another portfolio than the active one says
>   so.
> - **Coin control works in the active portfolio.** `--coin` and `--spend-from`
>   take the coins and addresses of the active portfolio only. `hw` refuses a
>   coin or an address of another portfolio. The error names the portfolio
>   that holds it and gives the `switch` to that portfolio. A
>   [tag](tags.md) may be on addresses of several
>   portfolios. `--spend-from-tag` spends the coins at those of the active
>   portfolio, and leaves the others alone.
> - **A sweep that pays no portfolio needs `--network`.** The default network
>   does not apply to it. See [`preparesweep`](sweeps.md#hw-preparesweep).

## `hw newportfolio`

Makes a new mnemonic and its wallet, or adds a portfolio to the wallet of a
mnemonic you have already. Either way, the result is a whole portfolio that is
ready to receive, so one command does both. `hw` never writes the mnemonic to
disk. It stores only the public keys of the portfolio.

```console
hw newportfolio                             # a new mnemonic, its wallet and portfolio0
hw newportfolio --entropy 32 --dice         # 24 words, with rolls of a die mixed in
hw newportfolio --shares 3 --threshold 2    # a backup in shares instead of a mnemonic
hw newportfolio --shares 1
hw newportfolio --one-line                  # the words on one line, to copy them
hw newportfolio --show-master-key           # the master private key too, for a script
hw newportfolio --existing                  # one more portfolio in a wallet you have
hw newportfolio --existing --match          # the same, and never a new wallet
```

| Option | What it does |
|---|---|
| `--existing` | Asks for a mnemonic you have already, and adds a portfolio to its wallet, instead of making a new mnemonic. |
| `--match` | With `--existing`, refuses a mnemonic that is of no wallet of the database, instead of creating a new wallet. |
| `--entropy BYTES` | Sets how many bytes of entropy the mnemonic has: 16, 20, 24, 28 or 32, for 12, 15, 18, 21 or 24 words. The default is 16. A backup in shares takes 16 or 32. |
| `--dice` | Mixes rolls of a six-sided die, which you type, into the entropy of the operating system. The mnemonic then says that it comes `from /dev/random and rolls of a die`. |
| `--shares N` | Prints the N shares of a backup instead of a mnemonic, in the [SLIP39] format. |
| `--threshold T` | Sets how many of the shares are needed to rebuild the seed. |
| `--one-line` | Prints the words on one line, without numbers, to copy them. Each share of a backup gets a line of its own. |
| `--show-master-key` | Also prints the master private key of the new wallet, which a script gives in place of the mnemonic and the passphrase. |

**A new mnemonic.** Without `--existing`, `newportfolio` makes a mnemonic from
the entropy of the operating system. It says so first, since the system may
take a moment to gather that entropy. It then asks for a passphrase, and asks
twice to catch a typo. Leave it empty if you want none. It then shows the
mnemonic, once, and creates the wallet with its `portfolio0`. A new mnemonic
is a new wallet, which takes the lowest free index. In a new database, that is
`wallet0`.

```console
$ hw newportfolio
Reading the entropy of the system, which can take a moment while the system
gathers it
Passphrase for the new wallet, or nothing for none:
Mnemonic of 12 words, from /dev/random
   1. ...        2. ...        3. ...        4. ...
   5. ...        6. ...        7. ...        8. ...
   9. ...       10. ...       11. ...       12. ...

A sheet to print, to write the mnemonic on:
/home/you/.hw/mnemonic-sheets/wallet0-bc560f95-mnemonic-sheet.pdf

Created portfolio0 of wallet0
  Fingerprint: bc560f95
  Accounts   : 3, on btc (bip44 and bip84) and bch (bip44)
portfolio0 of wallet0 is the active portfolio: the commands work in it.
```

Write the mnemonic down and keep copies in safe places, away from computers and
phones. `hw` stores the public keys of the portfolio only, never the mnemonic.
The fingerprint is a short code that identifies the mnemonic from then on, and
reveals nothing about it. Transaction files and output descriptors write these
four bytes before a key of the mnemonic. [`portfolios`](#hw-portfolios) shows
the fingerprint of each wallet at any time.

**A sheet to write the words on.** `newportfolio` writes a PDF file for the
new wallet, and names it under the words. Print it, and write the words on it
by hand. The sheet has a numbered line for each word of this mnemonic, and
notes on how to keep it safe. It has the fingerprint of the wallet and the
date printed on it, so that you know later which wallet the sheet is of. It
holds no word of the mnemonic: `hw` never writes a mnemonic to disk. With
`--shares`, the file has a page for each share.

The file is in `~/.hw/mnemonic-sheets`, and its name starts with the wallet
and its fingerprint, so each wallet has its own. The mnemonic is shown once:
if no printer is at hand, write the words on paper first, and copy them to
the sheet later. [`mnemonicsheet`](#hw-mnemonicsheet) writes the same sheet
without a wallet, to print it before you run `newportfolio`. With
`--existing`, `newportfolio` writes no sheet: you have the backup of a
mnemonic that you type. With `--json`, the answer has the file under
`mnemonicsheet`.

When `hw` cannot write the sheet, it says why in a warning and creates the
wallet all the same.

**Words to copy.** `newportfolio` numbers the words and prints four on a line,
because writing them down is the safe way to keep them. A terminal too narrow
for four words gets three, two or one on a line. With `--one-line`, it
prints them on one line instead, with a space between them and no numbers, so
that you can copy them into another program. The line has no indent. When you
select the whole line, you copy the words and nothing else. A share of a
backup gets a line of its own, under its number.

```console
$ hw newportfolio --one-line
Reading the entropy of the system, which can take a moment while the system
gathers it
Passphrase for the new wallet, or nothing for none:
Mnemonic of 12 words, from /dev/random
... ... ... ... ... ... ... ... ... ... ... ...

A sheet to print, to write the mnemonic on:
/home/you/.hw/mnemonic-sheets/wallet0-bc560f95-mnemonic-sheet.pdf

Created portfolio0 of wallet0
...
```

A line of 24 words is wider than most terminals. The terminal wraps it on the
screen, and still copies it as one line.

**The master private key.** With `--show-master-key`, `newportfolio` also
prints the master private key of the new wallet, under the words. It is the
key that [BIP32] derives from the mnemonic and the passphrase, and it starts
with `xprv`. The commands that ask for the mnemonic take it in place of the
mnemonic and the passphrase, so a signer can sign from a file that holds it:
see [Scripts](scripts.md#scripts). `hw` shows it here, where the mnemonic is made, so
that no other tool has to see the mnemonic. For a wallet made without this
option, [`checkmnemonic --show-master-key`](#hw-checkmnemonic) prints the
same key.

```console
$ hw newportfolio --show-master-key
Reading the entropy of the system, which can take a moment while the system
gathers it
Passphrase for the new wallet, or nothing for none:
Mnemonic of 12 words, from /dev/random
   1. ...        2. ...        3. ...        4. ...
   5. ...        6. ...        7. ...        8. ...
   9. ...       10. ...       11. ...       12. ...

A sheet to print, to write the mnemonic on:
/home/you/.hw/mnemonic-sheets/wallet0-bc560f95-mnemonic-sheet.pdf

Master private key
xprv...

Created portfolio0 of wallet0
...
```

The key is alone on its line, which has no indent. It has 111 characters, so
the terminal wraps it on the screen, and still copies it as one line. With
`--json`, the answer has it under `masterkey`, inside `secret`, where the
mnemonic is too. A backup in shares has a master private key too, and
`--shares` shows it the same way.

Whoever has this key can spend the funds of the wallet. It is not a backup:
it does not give the mnemonic back. Write the mnemonic down all the same.

**A mnemonic you have.** With `--existing`, `newportfolio` asks for the
mnemonic and its passphrase, each twice, or for the shares of a backup. It adds
a portfolio to the wallet of that mnemonic, at the lowest free index. That is
`portfolio1` when the wallet has `portfolio0`. It is `portfolio1` too when the
wallet has `portfolio0` and `portfolio2`. `hw` finds the wallet of the mnemonic
by the fingerprint of its master key. When the database has no wallet for the
mnemonic yet, `newportfolio` creates the wallet with its `portfolio0`.

**A mnemonic of no wallet here.** A mnemonic with another passphrase is
another wallet. So `hw` cannot tell a mnemonic that you bring to this database
from the mnemonic of a wallet it has, typed with a mistake in the passphrase.
Both give a master key that the database does not know, and `--existing`
creates a wallet for both. A passphrase typed twice with the same mistake, for
example with Caps Lock on, makes such a wallet. Funds sent to it can be spent
only with the passphrase as it was mistyped. For this reason, when
`--existing` creates a wallet in a database that has one already,
`newportfolio` says so, and gives the command that deletes the new wallet:

```console
$ hw newportfolio --existing
...
Created portfolio0 of wallet1
  Fingerprint: 4435aa1c
  Accounts   : 3, on btc (bip44 and bip84) and bch (bip44)
The active portfolio is still portfolio0 of wallet0.

This mnemonic and passphrase are those of no wallet here: a new wallet1 was
created. If you meant wallet0, the mnemonic or the passphrase was not the same:
delete wallet1 with hw deletewallet 1

To work in portfolio0 of wallet1, make it the active one:
  hw switch 0 --wallet 1
```

When you meant to create this wallet, there is nothing to do. With `--json`,
the answer has the sentence under `warning`.

**Only a wallet you have.** When you mean to add a portfolio to a wallet of
the database, give `--match` too. `newportfolio` then refuses a mnemonic and
passphrase that are those of no wallet there, and creates nothing:

```console
$ hw newportfolio --existing --match
...
Error: This mnemonic and passphrase are those of no wallet here: nothing was
created. Without --match, newportfolio --existing creates a new wallet
```

A script that adds a portfolio should give `--match`: a wrong passphrase then
stops it with an error. In a database without a wallet no mnemonic can match,
so `--match` is refused there before the mnemonic is asked.

**The active portfolio.** The first portfolio of a database becomes the
[active one](#the-active-portfolio), where the commands work. A portfolio
added later does not. `newportfolio` then says which portfolio is still
active, and prints the `switch` command that makes the new one active:

```console
$ hw newportfolio --existing
...
Created portfolio1 of wallet0
  Fingerprint: bc560f95
  Accounts   : 3, on btc (bip44 and bip84) and bch (bip44)
The active portfolio is still portfolio0 of wallet0.

To work in portfolio1 of wallet0, make it the active one:
  hw switch 1 --wallet 0
```

A new portfolio does not become active by itself. The commands you type next
keep working in the same portfolio as before, until you switch.

**A portfolio is created whole.** It gets an account for every network, the
test networks included, and for both types of address.
[What a portfolio holds](#what-a-portfolio-holds) lists these twelve accounts.
You never create an account afterwards. The options `--network` and `--type`
of a command, such as `receive`, choose the account.

The answer counts only the accounts on the
[networks `hw` shows](#shown-and-hidden-networks), and names the types of each
network. With `btc` and `bch` shown, that is
`3, on btc (bip44 and bip84) and bch (bip44)`. Bitcoin Cash has `bip44`
accounts only. The portfolio also has the accounts of the hidden test
networks. They appear once you show their network.

**Backups in shares.** With `--shares`, `newportfolio` prints a backup in
several shares instead of a mnemonic. Any `--threshold` of the shares rebuild
the seed, and fewer reveal nothing about it. With `--shares 3 --threshold 2`,
any two shares rebuild the seed. You can lose one share, and a person who
finds one share learns nothing. A share is a list of 20 words, or of 33 with
`--entropy 32`. `--shares 1` makes a single share, which is the whole backup.

The commands that ask for a mnemonic take the shares in its place. Type one
share, and `hw` asks for the next one until it has enough.

The sheet that `newportfolio` writes then has a page for each share, since
you keep the shares in different places. Each page has the number of its
share.

> **Good to know**
>
> - **The mnemonic is shown once.** `newportfolio` does not ask you to type
>   the new mnemonic again, so it cannot catch a mistake in what you wrote
>   down. Test what you wrote down with [`checkmnemonic`](#hw-checkmnemonic)
>   before you rely on it.
> - **A passphrase makes another wallet.** A mnemonic with a passphrase gives
>   a different master key from the mnemonic alone. The passphrase is part of
>   the secret, and you must keep it too.
> - **To keep the keys offline, run `newportfolio` on the offline computer.**
>   Then copy the wallet to the online computer with
>   [`exportwallet`](#hw-exportwallet) and [`importwallet`](#hw-importwallet).
> - **`--entropy`, `--dice`, `--shares`, `--threshold`, `--one-line` and
>   `--show-master-key` are for a new mnemonic.** They are refused with
>   `--existing`. `--match` is for a mnemonic you have, and is refused
>   without `--existing`. For the master private key of a mnemonic you have,
>   run [`checkmnemonic --show-master-key`](#hw-checkmnemonic).
> - **A copied mnemonic passes through the clipboard.** Other programs can read
>   it there, and a clipboard manager may keep it in its history. Prefer
>   writing the words down to copying them.
> - **A backup in shares is not a mnemonic.** A wallet that reads [SLIP39]
>   shares restores it. One that reads only BIP39 mnemonics cannot.
> - **The passphrase of a backup in shares** has printable ASCII characters
>   only.
> - **A passphrase with accents is normalized as BIP39 asks.** It gives the
>   same wallet whatever form its accents were typed in, and the wallet that
>   other wallets derive from it.
> - **A passphrase is refused when it holds a code point that Unicode does
>   not assign yet.** A later version of Unicode may give it another normal
>   form, and the passphrase would then give another wallet. A passphrase
>   with more than 30 combining characters in a row, such as accents, is
>   refused too: no real text has so many. `hw` says why, and asks for
>   another passphrase.

## `hw recover`

Finds the portfolios of a mnemonic, or of a backup in shares, that were paid.
It creates them and syncs them. `recover` needs the mnemonic and the server at
the same time, so you type the mnemonic on an online computer. `hw` does not
store it. The first point of Good to know, below, says how to keep the
mnemonic offline instead.

```console
hw recover
hw recover --portfolio-gap 20
hw recover --bitcoin-accounts
```

`recover` checks the portfolios in order from `portfolio0`. For each one, it
asks the servers about the receiving addresses of every account: on every
network that `hw` shows with [a server](configuration.md#a-server-for-each-network), and of both
types of address. When any
account of a portfolio was ever paid, it creates the whole portfolio, with
every account, and syncs it. It finds whole portfolios rather than single
accounts, so the wallet it brings back is ready on every network, like a new
wallet.

The search covers every shown network that has a server, whatever
`default-network` says. A mnemonic often has funds on both chains: every
mnemonic that held Bitcoin before the fork of 2017 does. A search of one
network would miss the other.

`recover` asks nothing about a network without a server, so it cannot find
funds there. Nor does it ask about a
[hidden network](#shown-and-hidden-networks). A network has a server only
when you gave it one: in the setup, for the networks you chose, or with
[`setconfig --host`](#hw-setconfig), which shows the network too. So before
you run `recover`, give a server to each network that the mnemonic may have
been used on. [`showconfig --host`](#hw-showconfig) shows the networks that
`hw` shows, with their servers. `recover` names the shown networks without a
server.

`recover` adds the portfolios to the wallet of the mnemonic. It finds that
wallet by the fingerprint of its master key, or creates it when the database
does not have it. A new wallet gets its `portfolio0` whether that portfolio
was paid or not, since a wallet always has `portfolio0`. `recover` skips the
portfolios the wallet has already. A fingerprint is four bytes, so two
mnemonics may share one. When the database has a wallet with the fingerprint
of the mnemonic but with other keys, `recover` refuses, and nothing changes.

In a database without any portfolio, the first portfolio `recover` creates
becomes the [active one](#the-active-portfolio). That is `portfolio0` of the
new wallet, even when only a later portfolio was paid. `recover` then prints,
as the next step, the `switch` command to the first portfolio it found paid.
In a database that has an active portfolio, that portfolio stays active.
`recover` says so, and prints the same next step. Below that, `recover` shows
the syncs of the portfolios of the wallet as [`sync`](#hw-sync) shows them,
under the line of the wallet.

The search stops after 10 portfolios in a row where nothing was found.
`--portfolio-gap` sets another number. [BIP44] says to stop at the first
unused account. `hw` looks further, because you may have created a portfolio
on an offline computer and never paid it, and then paid a later one. When used
addresses reach a thousand addresses along a chain of an account, `recover`
asks whether to keep looking, as [`sync`](#hw-sync) does. On a terminal, a status line says which portfolio
`recover` is searching. Before `recover` asks for the mnemonic, the line names
the network whose server it is checking.

After every 20 portfolios the server reports paid, `recover` asks whether to
keep looking. A server that lies can keep reporting paid portfolios without
end. Answer yes if the mnemonic has that many portfolios: with a server that
tells the truth, the search always ends. A no is for a report you do not
believe. The search then stops and nothing is added, not even the portfolios
found before the question. `recover` says so before it asks.

`recover` also looks at the paths where other wallets keep their accounts, and
reports funds there that `hw` cannot spend:

- The `bip49` accounts of wrapped SegWit on Bitcoin.
- The `bip86` accounts of Taproot on Bitcoin.
- The `bip44` accounts of Bitcoin on Bitcoin Cash, where a wallet that held
  Bitcoin at the fork of 2017 has its Bitcoin Cash.

`recover` adds no such account. To use these funds, send them to an address
of `hw` with a wallet that holds such accounts.

The addresses of the `bip44` accounts of Bitcoin are your Bitcoin addresses:
Bitcoin Cash writes the same keys in its own way. To search them on Bitcoin
Cash, `recover` asks the server of `bch` about them, and that server learns
them. So `recover` searches them only when the server of `bch` is the server
of `btc` too, or the [indexer](indexer.md#how-hw-uses-it) of `hw`. The same
server has the same `http://` or `https://`, the same name and the same port:
`https://api.haskoin.com/btc/` and `https://api.haskoin.com/bch/` are one
server. Otherwise `recover` does not search them, and says so:

```text
The bip44 accounts of Bitcoin were not searched on bch: its server is not the
server of btc, and would learn the Bitcoin addresses of the seed. To search
them:
  hw recover --bitcoin-accounts
```

`--bitcoin-accounts` searches them all the same. Give it when you trust the
server of `bch` with your Bitcoin addresses, for example when the mnemonic
held Bitcoin Cash in a wallet that used the accounts of Bitcoin.

> **Good to know**
>
> - **`recover` takes the mnemonic on an online computer.** It needs the server
>   at the same time, so it cannot run on an offline one. A computer that was
>   tampered with can steal a mnemonic typed on it. To keep the mnemonic
>   offline, create the portfolios on the offline computer with
>   [`newportfolio --existing`](#hw-newportfolio) instead. Copy them to the
>   online computer with [`exportwallet`](#hw-exportwallet) and
>   [`importwallet`](#hw-importwallet), and run [`sync`](#hw-sync) there.
> - **An empty answer often means a mistyped passphrase.** A mnemonic with
>   another passphrase, or with none, is another wallet, which was never paid.
>   `recover` then says that no portfolio was paid, and to check the
>   passphrase. Nothing is created, so run `recover` again.
> - **A network without a server is named, and is no error.** Each network
>   has [a server of its own](configuration.md#a-server-for-each-network), and has none until
>   you give it one. `recover` names the shown networks without a server in
>   one line, with the command that gives a network its server, and searches
>   the others. It does not search a network without a server, nor a hidden
>   network, and finds no funds there.
> - **A network whose server is down is an error.** `recover` says so,
>   searches the other networks, then exits with an error. It cannot find a
>   portfolio that was paid on that network only. Run `recover` again once the
>   server answers. The second run skips the portfolios found the first time.
> - **The indexer of `hw` cannot search.** It knows only the portfolios that
>   it follows. When every network has the [indexer](indexer.md#how-hw-uses-it)
>   of `hw` for its server, and none answers, `recover` refuses before it asks
>   for the mnemonic, and names what works instead:
>   [`newportfolio --existing`](#hw-newportfolio) for each portfolio that you
>   used, then `startindexer`.
> - **A server `hw` cannot reach counts as down for every network it has.**
>   When the connection fails or times out, or the TLS handshake fails,
>   `recover` checks no other network whose address names the same server:
>   the same `http://` or `https://`, the same name and the same port. The
>   other networks there would fail the same way, and each timeout takes 30
>   seconds. `recover` names them as not searched, with that error. A network
>   at another server is still checked. A server that takes the connection
>   and then does not answer in time fails its own network only, and
>   `recover` goes on with the others: a proxy may send each network to a
>   server of its own. When no network is left, `recover` stops before it
>   asks for the mnemonic. For example, an address that starts with
>   `https://` for a server that speaks plain HTTP fails this way.
> - **A server can also fail during the search.** `recover` then stops
>   searching that network, syncs nothing there, and goes on with the others.
>   It keeps the portfolios it found, names the network with the error as not
>   searched, and exits with an error. The same holds when the server fails
>   while `recover` syncs the portfolios found, or looks for the funds at the
>   paths of other wallets. Only the networks searched in full are named as
>   searched. Any other error, such as a no to one of its questions, stops
>   `recover`, and nothing is added.

## `hw checkmnemonic`

Checks that a mnemonic and passphrase give the public key of every account of
the active portfolio. Use it to test a mnemonic you wrote down, or the shares
of a backup, before you rely on it. `checkmnemonic` signs nothing, changes
nothing in the wallet and does not store what you type.

```console
hw checkmnemonic                            # against the active portfolio
hw switch 0 --wallet 1                      # to check the mnemonic of wallet1
hw checkmnemonic
hw checkmnemonic --show-master-key          # the master private key too, for a script
```

| Option | What it does |
|---|---|
| `--show-master-key` | Also prints the master private key of the wallet, when the mnemonic and the passphrase match. A script gives this key in place of the mnemonic and the passphrase. |

To check another portfolio, switch to it first.

It answers that the mnemonic and passphrase matched the portfolio, or that
they did not. When they did not, `hw` exits with 1. It also exits with 1 when
it could not check, as when the input of a script ended:
[Scripts](scripts.md#scripts) says how a script tells the two apart. When the mnemonic
and passphrase are those of another wallet of the database, the answer names
that wallet, so you need not switch to each wallet in turn:

```console
$ hw checkmnemonic
Mnemonic, or a share of a backup:
Passphrase, or nothing if the seed has none:
The mnemonic and passphrase did not match portfolio0 of wallet0: they match wallet1
```

**The master private key.** With `--show-master-key`, `checkmnemonic` also
prints the master private key of the wallet, under its answer. It is the key
that [`newportfolio --show-master-key`](#hw-newportfolio) prints for a new
mnemonic. Use it for a wallet that you made without that option. The commands
that ask for the mnemonic take this key in place of the mnemonic and the
passphrase: see [Scripts](scripts.md#scripts).

```console
$ hw checkmnemonic --show-master-key
Mnemonic, or a share of a backup:
Passphrase, or nothing if the seed has none:
The mnemonic and passphrase matched portfolio0 of wallet0

Master private key
xprv...
```

`hw` prints the key only when the mnemonic and the passphrase match the active
portfolio. A passphrase typed with a mistake gives the key of another wallet,
which signs nothing for this one. The key is alone on its line, which has no
indent. With `--json`, the answer has it under `masterkey`, inside `secret`,
as the answer of `newportfolio` does. The shares of a backup give their key
the same way.

Whoever has this key can spend the funds of the wallet. It is not a backup:
it does not give the mnemonic back.

## `hw mnemonicsheet`

`hw mnemonicsheet FILE` writes a sheet to a new PDF file. Print it, and write
the mnemonic of a wallet on it by hand. A mnemonic is kept on paper, and a
sheet made for it keeps it better than a loose page does. Each word has a
numbered line, so no word is left out and the order is kept. The sheet says
what it is, and how to keep it safe, to you and to whoever finds it years
later.

```console
$ hw mnemonicsheet sheet.pdf
Written to sheet.pdf
$ hw mnemonicsheet sheet-24-words.pdf --entropy 32
Written to sheet-24-words.pdf
$ hw mnemonicsheet shares.pdf --shares 3 --threshold 2
Written to shares.pdf
```

| Option | What it does |
|---|---|
| `--entropy BYTES` | Sets the size of the secret the sheet is for: 16, 20, 24, 28 or 32, for a mnemonic of 12, 15, 18, 21 or 24 words. The default is 16. A backup in shares takes 16 or 32. |
| `--shares N` | Writes a sheet for the N shares of a backup, with a page for each share, instead of the sheet of a mnemonic. |
| `--threshold T` | Says how many of the shares rebuild the seed, which each page states. |

The options are those of [`newportfolio`](#hw-newportfolio), with the same
defaults. Give `mnemonicsheet` the options you give `newportfolio`, and the
sheet has the lines of the secret that `newportfolio` then makes:

| Options | The sheet |
|---|---|
| none | One page with 12 lines, for a [BIP39] mnemonic of 12 words |
| `--entropy 32` | One page with 24 lines, for a mnemonic of 24 words |
| `--shares 3 --threshold 2` | Three pages with 20 lines each, for three [SLIP39] shares of 20 words |
| `--shares 5 --threshold 3 --entropy 32` | Five pages with 33 lines each |
| `--shares 1` | One page with 20 lines, for a single share |

A page has, from its top:

- **What the sheet is**: a BIP39 mnemonic or a SLIP39 share, and its number
  of words. A person who restores the wallet needs to know which.
- **Four fields**: the name you give the wallet, the date, the fingerprint
  that `newportfolio` and [`portfolios`](#hw-portfolios) show, and two boxes
  to tick, for a wallet without a passphrase and for one whose passphrase is
  kept elsewhere. The fingerprint reveals nothing about the mnemonic, and
  tells you later which wallet the sheet is of.
- **A numbered line for each word**, in two columns. The words go down the
  first column, then down the second.
- **Notes** on how to keep the sheet safe, and on how to check it with
  [`checkmnemonic`](#hw-checkmnemonic) before you rely on it.

**The sheet is blank.** `hw` never writes the words of a mnemonic to a file,
and a sheet is no exception. It has lines and no words. So the file holds no
secret, and you can print it on any printer and keep it on any disk. Only
what you then write on the paper is secret.

**A page for each share.** You keep the shares of a backup in different
places, so each share has its own page. The page has the number of its share,
such as `Backup Share 2 of 3`, and says how many of the shares restore the
wallet and how many you can lose. A share has 20 words, or 33 with
`--entropy 32`, and the lines of a page fit that number.

**Before or after `newportfolio`.** `newportfolio` shows a mnemonic once. Run
`mnemonicsheet` first, and print the sheet, to have it at hand when the words
are on the screen. `newportfolio` also writes a sheet by itself for the wallet
it creates, in `~/.hw/mnemonic-sheets`, and names the file under the words.
That one has the fingerprint of the wallet and the date printed on it. On the
sheet of `mnemonicsheet`, which is of no wallet, you write them by hand.

> **Good to know**
>
> - **`mnemonicsheet` reads no wallet.** It works before you create the first
>   one, and it takes no `--wallet`.
> - **It refuses the options that `newportfolio` refuses**, with the same
>   words: `--threshold` without `--shares`, more than one share without
>   `--threshold`, a backup in shares with an `--entropy` other than 16 or 32.
> - **The file must not exist yet.** `mnemonicsheet` never replaces a file.
> - **The sheet fits a mnemonic of another program too.** The lines depend
>   only on the number of words.
> - **Never fill the sheet in on a computer.** Write on the paper, with a
>   pen. A mnemonic typed into a PDF file is a mnemonic on a disk.

## `hw exportwallet`

`hw exportwallet FILE` writes every portfolio of every wallet to a file, with
its labels and its [tags](tags.md), then the
[address book](address-book.md).
[`importwallet`](#hw-importwallet) adds the file to another database. The file
holds public keys and no private key. Its public keys still reveal every
address and balance, so keep the file private. `--wallet` and `--portfolio`
write only a part of the database:

```console
hw exportwallet wallet.jsonl                # every wallet, on the offline computer
hw exportwallet family.jsonl --wallet 1     # every portfolio of wallet1
hw exportwallet savings.jsonl --portfolio 1 # portfolio1 of the wallet of the active portfolio
hw exportwallet savings.jsonl --wallet 1 --portfolio 2    # portfolio2 of wallet1
```

| Options | What the file holds |
|---|---|
| none | Every portfolio of every wallet, and the address book |
| `--wallet M` | Every portfolio of `walletM`, without the address book |
| `--portfolio N` | `portfolioN` of the wallet of the [active portfolio](#the-active-portfolio), without the address book |
| `--wallet M --portfolio N` | `portfolioN` of `walletM`, without the address book |

`--portfolio` alone names a portfolio of the wallet of the active portfolio,
as it does for [`switch`](#hw-switch). So with one mnemonic you never name a
wallet. Without `--portfolio`, the active portfolio plays no part: the same
command writes the same file whichever portfolio is active.

**Why every wallet by default.** One file then holds the whole database. It
moves every wallet to another computer in one step. It also saves every label,
in case you delete a wallet or lose the computer. If each file held one
wallet, you would need a `switch` and an export for each mnemonic, and nothing
would tell you about a wallet you forgot. `--wallet` is for a file that must
not show the other wallets.

**Several wallets in one file.** [BIP 329] allows this. Each record has an
`origin`, which names its wallet by the fingerprint of the mnemonic. The BIP
says to use it to tell apart the labels of different wallets in the same
export. `hw` writes it on every record. The file does not carry the index of a
wallet, so it does not say which one is `wallet0`.
[`importwallet`](#hw-importwallet) finds each wallet by its fingerprint,
whatever index the wallet has in the database that reads the file.

The file does not carry the active portfolio either. Each database keeps its
own, and [`importwallet`](#hw-importwallet) says which one it is after the
import.

The file is in the format of [BIP 329], which other wallets read and write. It
holds no private key. For each account, it holds:

- The public key of the account, with its path, its network, its type and the
  fingerprint of the mnemonic.
- The labels of its receiving addresses and of its transactions.
- The tags of its addresses and of its transactions. Each tag comes with its
  colour and with whether it locks its coins.
- The coins locked with `lockcoin`.

The file also holds the descriptions of the wallets and of their portfolios.

**Tags in the file.** [BIP 329] defines no tags. `hw` writes them under three
keys of its own, on the record of the address or of the transaction. The key
`tags` lists the tags of that address or transaction. `tagcolors` gives the
colour of each tag that has one. `taglocks` lists the tags that
[lock their coins](tags.md#hw-tag):

```json
{"type":"addr","ref":"1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj","label":"Wages","origin":"pkh([bc560f95/44'/0'/0'])","network":"btc","keypath":"/0/0","tags":["cold","kyc"],"tagcolors":{"kyc":"red"},"taglocks":["cold"]}
```

A tag that nothing has is in a file of the whole database too. No record of
an address or of a transaction names it, so the first key record of the file
does, under the same three keys. Here, `hw tag savings --lock-coins` made the
tag `savings`, and no address has it yet:

```json
{"type":"xpub","ref":"xpub6CHK45s4QJWpodaMQQBtCt5KUhCdBBb7Xj4pGtZG8x6HFeCp7W9ZtZdZaxA34YtFAhuebiKqLqHLYoB8HDadGutW8kEH4HeMdeS1KJz8Uah","origin":"pkh([bc560f95/44'/0'/0'])","network":"btc","purpose":44,"tags":["savings"],"taglocks":["savings"]}
```

So a wallet made again from its file, or from a copy of its labels, has
every tag that [`tags`](tags.md#hw-tags) listed, and has the lock before the first
address takes the tag.

**The address book.** A file of the whole database ends with a record for
each contact. It is an `addr` record without an origin, since a contact
belongs to no wallet. It has the label of the contact, its tags, its network,
and two more keys of `hw`, `contact` and `added`:

```json
{"type":"addr","ref":"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU","label":"Landlord","network":"btc","contact":true,"added":"2026-11-14T09:05:33.482913604Z"}
```

The BIP lets an `addr` record label any address, so another wallet reads it as
the label of that address. The key `contact` tells `importwallet` to put the
address in the address book. Without it, `hw` could not tell the record from
the label of an address of the wallet that it has not derived yet. The key
`added` is the date you added the contact, in UTC, so that a wallet made
again from the file shows each contact with the date it had. A file
narrowed with `--wallet` or `--portfolio` leaves the address book out, since
such a file is made to show less than the whole database.

`exportwallet` needs no wallet. In a database that holds contacts and no
wallet, the file is the address book alone, and `importwallet` reads it into
any database. So you can copy an address book to another computer before
either computer has a wallet. A database with no wallet and no contact has
nothing to write, and `exportwallet` is refused there: `There is no wallet
yet: newportfolio makes one, and recover or importwallet bring one back`.

Another wallet ignores the keys that `hw` adds, and still reads the label.
This is why `hw` does not write the tags into the label itself, after a sign:
that would change the label the other wallet shows. `hw` writes the colour on
each record that has the tag, and not once on a line of its own. So every line
of the file stays a record that the BIP defines, with the keys of `hw` added.
An address or a transaction that has tags and no label gets a record too,
without a label. A change address gets a record when it has tags.

`hw` also writes this file by itself to `~/.hw/auto-backups`, after each
command that changes the labels. It keeps the recent copies and fewer of the
older ones ([Automatic backups](the-wallet.md#automatic-backups)). [`backup`](the-wallet.md#hw-backup)
writes the file to `~/.hw/user-backups`, beside its copy of the database.

The file carries every account of each portfolio. So the computer that has the
mnemonic derives the accounts once. The computer that watches the chain then
needs nothing more from it, whichever network or type of address you use
later.

> **Good to know**
>
> - **The file shows every address of every wallet.** It holds no private
>   key, but its public keys reveal every address and balance of the
>   portfolios. `hw` makes it readable by you alone.
> - **A file of several wallets links them.** Whoever reads it learns that one
>   person holds them all. Before you hand a file to someone else, write the
>   one wallet they need with `--wallet`.
> - **A tag that nothing has is written in a file of the whole database
>   only.** Such a file holds every tag that [`tags`](tags.md#hw-tags) lists, also
>   one shown as `not used`. A file of one wallet or of one portfolio holds
>   the tags that its addresses and its transactions have, and no other. Nor
>   does the file of an address book alone, from a database without a wallet:
>   it has no key record to name such a tag. A lock of that tag protects no
>   coin there, and you set it again with [`tag`](tags.md#hw-tag).
> - **The tags of a pending transaction are written once it is signed,** as
>   its label is.

## `hw importwallet`

`hw importwallet FILE` adds the portfolios, the labels and the
[tags](tags.md) of a file to the database. The file
is the one [`exportwallet`](#hw-exportwallet) writes. It holds public keys
only, so `importwallet` asks for no mnemonic. Without the mnemonic, it cannot
prove that the keys are yours, so import only a file you trust. The first
point of Good to know, below, explains.

```console
hw importwallet wallet.jsonl                # on the online computer
hw importwallet wallet.jsonl --wallet bc560f95               # one wallet of the file
hw importwallet wallet.jsonl --wallet bc560f95 --portfolio 1 # one portfolio of that wallet
hw importwallet wallet.jsonl --portfolio 1  # one portfolio, in a file of one wallet
hw importwallet labels.jsonl                # the labels of another wallet
```

[`show FILE`](addresses.md#hw-show) shows what `importwallet` would do with a file, and
changes nothing. Run it first to see the portfolios and labels the file
holds. It ends with the lines that `importwallet` would end its answer with,
such as `Labels set` below.

```console
$ hw importwallet wallet.jsonl
wallet0  fingerprint bc560f95  created
  portfolio0  created, 12 accounts added
  portfolio1  created, 12 accounts added

portfolio0 of wallet0 is the active portfolio: the commands work in it.

Labels set: 1 wallet, 2 portfolios, 2 addresses
```

**The active portfolio.** In a database without any portfolio, the first
portfolio `importwallet` creates becomes the
[active one](#the-active-portfolio). That is `portfolio0` of the file, as
above. In a database that has an active portfolio, that portfolio stays
active. `importwallet` then says so, and prints, as the next step, the
`switch` command to the first portfolio it created.

**Wallets and portfolios.** `importwallet` finds each wallet by the fingerprint
the file gives, and each portfolio by its index. When the database does not
have a portfolio of the file, `importwallet` creates it whole, with the twelve
accounts of the file. The database can then watch the portfolio and prepare
its payments without the mnemonic. This is how an online computer works with
an offline signer.

**Several wallets.** A file holds every wallet of the database that wrote it,
unless `exportwallet --wallet` wrote one alone. `importwallet` handles each
wallet of the file separately. When the database does not have a wallet,
`importwallet` creates it at the lowest free index, in the order of the file.
So an empty database gets the wallets in the order they had.

The index of a wallet is not in the file. A wallet may be `wallet0` on the
computer that wrote the file and `wallet1` on this one. That happens when you
run [`recover`](#hw-recover) or `newportfolio --existing` with the mnemonics
in another order. `importwallet` still finds the wallet by its fingerprint,
and gives it its labels and its description. Here the file names the wallet of
`bc560f95` first, which was `wallet0` where the file was written:

```console
$ hw importwallet wallet.jsonl
wallet1  fingerprint bc560f95  already in the database
  portfolio0  nothing to add

wallet0  fingerprint 4435aa1c  already in the database
  portfolio0  nothing to add

Labels set: 2 wallets, 2 addresses
```

**A portfolio the database has already** stays as it is, and the answer says
`nothing to add`. `importwallet` never makes a second portfolio with the same
index. Such a portfolio would hold the same keys, since the mnemonic and the
index decide them. A portfolio has every account from the start, so
`importwallet` adds no account to one either. The keys of the file must be the
ones the portfolio holds. Otherwise `importwallet` refuses and changes nothing,
since the file and the database then come from different mnemonics.

`importwallet` also refuses five other files, and changes nothing:

- **A portfolio without all of its accounts.** A portfolio the database does
  not have is created whole, or not at all. A file that gives only some of its
  twelve accounts is refused, with the advice to write the file again on the
  computer that has the whole portfolio.
- **A damaged file.** When a line of a refused file was not read, the error
  starts with that line and the reason. A file of twelve lines with one
  damaged key gives eleven accounts, and the error says which line to look
  at: `Line 1 of the file was not read. The key does not read: its checksum
  is wrong, as when a character of the key was changed, added or lost`. A
  file that was cut has a last line that is no record: `Line 7 of the file
  was not read. It is not a record: the line may be cut or damaged`. When
  several lines were not read, the error gives the first, and counts the
  others. Take a good copy of the file.
- **A file from which no key is imported.** When `importwallet` cannot read
  any key of the file, it brings no wallet, and the error says so: `None of
  the keys of the file was imported`, then the first line that was not read,
  with the reason. This protects a script that restores a wallet: such a file
  is an error, not an import that did nothing. A key record of another
  wallet, which names no network, is not concerned, as the next paragraph
  explains.
- **A key the database holds, at another index.** The text of a key names its
  index, and a file can write any index there. The same key at another index
  would give a second portfolio the addresses of the first. `importwallet`
  compares the keys themselves, and refuses a key that another account of the
  network holds.
- **A key that a wallet of another fingerprint holds.** A key comes from one
  mnemonic, so two wallets with different fingerprints cannot both hold it:
  one of the two fingerprints is wrong. The error names both, as in
  `portfolio0 of wallet0 already has this key on btc, and the fingerprint of
  wallet0 is deadbeef, not bc560f95`. `importwallet` gives a wallet the
  fingerprint that its file names. So this happens after you import a file
  that names a wrong fingerprint. Delete that wallet with
  [`deletewallet`](#hw-deletewallet), then import the right file.
- **Two keys for one path.** The test networks share the coin type `1'`, so
  the bip44 accounts of a portfolio on the six of them have one path,
  `m/44'/1'/0'`, and one key. So do the bip84 accounts of the three test
  networks of Bitcoin. A file that gives them different keys is refused, and
  the error names the path and the networks. With different keys, `receive`
  would give different addresses on networks that must give the same ones.

**A key alone is not imported.** `importwallet` imports whole wallets. An
extended public key or an output descriptor from another wallet is one account.
It does not say which portfolio it belongs to, and `hw` keeps no account
outside a portfolio. A [BIP 329] file of another wallet may hold such a key as
a record. `importwallet` leaves the record aside and says why, and still sets
the labels of the file. A file that holds a key or a descriptor alone, and no
record, is refused.

**One wallet or one portfolio of the file.** With `--wallet` and
`--portfolio`, `importwallet` reads only a part of the file: the keys and the
labels of that part.

| Options | What is read |
|---|---|
| none | Every wallet of the file, with every portfolio |
| `--wallet FINGERPRINT` | That wallet, with every portfolio the file has of it |
| `--portfolio N` | `portfolioN`, in a file of one wallet |
| `--wallet FINGERPRINT --portfolio N` | `portfolioN` of that wallet |

The records of the rest of the file are not read. The answer counts them on
one line, and `--json` gives the count as `otherportfolios`. Here the file
holds one wallet, and the database had its `portfolio0` already:

```console
$ hw importwallet wallet.jsonl --portfolio 1
wallet0  fingerprint bc560f95  already in the database
  portfolio1  created, 12 accounts added

The active portfolio is still portfolio0 of wallet0.

Labels set: 1 wallet, 1 portfolio, 1 address
Left aside: 1 record of the portfolios --wallet or --portfolio leaves out

To work in portfolio1 of wallet0, make it the active one:
  hw switch 1 --wallet 0
```

Here `--portfolio` names a portfolio of the file, not the portfolio a command
works in.

**A wallet of a file is named by its fingerprint.** `--wallet` takes the
fingerprint here, such as `bc560f95`. The `--wallet` of the other commands
takes an index. A file holds no index, and `wallet0` on the computer that
wrote it may be `wallet1` on this one. An index would then name the wrong
wallet, and nothing would tell you. The fingerprint is the same on every
computer.
[`show FILE`](addresses.md#hw-show) lists the wallets of a file with their fingerprints.

**In a file of several wallets, `--portfolio` needs `--wallet`.** The index
alone would name a portfolio of each wallet, and those have nothing in common
but their index. `importwallet` refuses, and gives the fingerprints to choose
from:

```console
$ hw importwallet wallet.jsonl --portfolio 1
Error: The file holds the wallets bc560f95 and 4435aa1c, and --portfolio alone
does not say which of them portfolio1 is of. Name the wallet by its fingerprint
too, as in --wallet bc560f95 --portfolio 1. Nothing was changed
$ hw importwallet wallet.jsonl --wallet bc560f95 --portfolio 1
wallet0  fingerprint bc560f95  already in the database
  portfolio1  created, 12 accounts added

The active portfolio is still portfolio0 of wallet0.

Labels set: 1 address
Left aside: 1 record of the portfolios --wallet or --portfolio leaves out

To work in portfolio1 of wallet0, make it the active one:
  hw switch 1 --wallet 0
```

A wallet always has `portfolio0`. So `importwallet` creates a wallet only from
a file that holds its `portfolio0`. In a database that does not have the
wallet yet, `--portfolio 1` is refused, and so is a file that
`exportwallet --portfolio 1` wrote. Import the whole wallet instead.

When the file has nothing of the wallet or of the portfolio you name,
`importwallet` refuses, and says what the file has: `The file has no wallet
12345678: it has the wallets bc560f95 and 4435aa1c`, or `The file has no
portfolio2: it has portfolio0 and portfolio1`. A value that matches nothing is
more likely a typo than a wish to import nothing. A [BIP 329] file of another
wallet holds no key. There, a wallet or a portfolio is in the file when the
origin of a record names it.

**Labels and locks.** `importwallet` sets the labels and locks of the file on
the addresses, transactions and coins the wallet has. It can also label two
things that the wallet does not have yet:

- **An address the wallet has not derived yet.** `importwallet` derives it
  from the path the file gives, up to a thousand addresses past the last used
  address of its chain.
- **A transaction that `sync` has not fetched yet.** `importwallet` labels it
  at once when the origin of its record says which portfolio it belongs to. A
  record without an origin names a network only, and a network does not
  identify a portfolio. Such a record labels the transaction in the portfolios
  that have it already, on that network.

`importwallet` counts the records it cannot apply. Run `sync`, then
`importwallet` again. It leaves aside the labels of inputs, coins and change
addresses, since `hw` keeps none. A [BIP 329] file of another wallet sets its
labels the same way.

`importwallet` takes a label or a description as the file writes it, also one
that [`label`](addresses.md#hw-label) would refuse when you type it, such as one with a
tab or with a space at its end. Another wallet may have written the file, and
its labels are yours to keep. The views show such a label with what it hides
written out, such as `\t` for a tab.

**Tags.** `importwallet` puts the tags of the file on their addresses at
once, also on an address that the wallet has not generated yet. Such a tag
waits for its address. When a `sync` finds the address, the coins there are
under the tag from the start, and locked when the tag
[locks its coins](tags.md#hw-tag). So the savings of a wallet made again from its
file are locked as they were, change addresses included, and the tags need no
second import.

The `Labels set` line counts the wallets, portfolios, addresses and
transactions that got a label from the file. The label of a wallet or a
portfolio is its description. Each wallet and each portfolio counts once,
though the file writes its description with each of its keys. One that has
that description already counts too, as when you import the same file again.
`--json` gives the counts as `walletlabels`, `portfoliolabels`,
`addresslabels` and `txlabels`.

**A label you set is kept.** The file gives a label only to what has none.
An address, a transaction or a contact that has another label keeps it, as a
wallet or a portfolio keeps its description. A file may come from somebody
else, and a file that could rename a contact could give the name of a friend
to the address of its author: your next payment to that name would go there.
An empty label of the file removes no label. `importwallet` counts each label
it did not take under `Left aside`, and ends its answer with each of them,
beside the label that stays, for you to review:

```console
$ hw importwallet wallet.jsonl
...
Labels set: 1 transaction
Address book: 1 contact
Left aside: 1 label of an address that keeps its own, 1 label of a contact that keeps its own

Kept in place of the file
  Address labels
    /0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"  left aside: it keeps "Wages, renamed offline"
  Address book
    btc  1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  "Landlord"  left aside: it keeps "Mr Smith"
```

When the label of the file is the one you want, set it with
[`label`](addresses.md#hw-label). So a copy of the labels does not put back a
label that you changed after the copy was made: it puts back the labels that
are gone. [`restoredatabase`](the-wallet.md#hw-restoredatabase) puts back a whole
database as it was. [`show`](addresses.md#hw-show) names each label that would stay,
before the import. `--json` gives the counts as `addresslabelskept`,
`txlabelskept` and `contactlabelskept`, and the records under `keptrecords`,
each with the labels that stay under `keeps`.

**Coins that you locked.** The file locks a coin that it says is not
spendable, as [`lockcoin`](coins.md#hw-lockcoin) does, and a `Coins locked` line counts
them. It never unlocks a coin, as it never unlocks a tag: a coin that you
locked, and that the file says is spendable, stays locked. The answer counts
it under `Left aside`, as `1 coin you locked, which a file does not unlock`,
and names it at its end. [`unlockcoin`](coins.md#hw-unlockcoin) frees it. `--json`
gives the counts as `coinslocked` and `coinskeptlocked`.

**Tags.** `importwallet` adds the tags of the file to the tags that its
addresses and its transactions have already. It removes no tag, so importing a
file twice, or an older file, removes nothing. A tag that has no colour takes
the colour the file gives it. A tag that has a colour keeps it. When the file
says that a tag [locks its coins](tags.md#hw-tag), the tag locks them after the
import. The file never unlocks a tag: an older file, written before you gave
`--lock-coins`, leaves the lock on. When a lock of the file falls on a coin
that a pending transaction spends, `importwallet` locks the coin and
[says so](tags.md#hw-tag): `signtx` and `broadcast` then refuse that transaction.
`importwallet` skips a word of the file
that is not a valid tag by the
[rules of `hw`](tags.md). When the file tagged
something, a `Tags set` line follows the `Labels set` line. It counts the
addresses and the transactions that got tags from the file:

```console
$ hw importwallet wallet.jsonl
...
Labels set: 2 addresses
Tags set: 2 addresses
```

`--json` gives the two counts as `addresstags` and `txtags`. A transaction
counts once for each portfolio that takes its tags.

**The address book.** `importwallet` puts the contacts of the file in the
[address book](address-book.md), each on its network. It adds a contact that
the address book does not have. A contact that the address book has keeps its
label, takes the label of the file only when it has none, and gets the tags of
the file besides its own. So you can bring a deleted contact back: import the
copy of the labels that `hw` made before the [`deletecontact`](address-book.md#hw-deletecontact).
A contact that `importwallet` adds has the date the file gives it, the day
you added it on the computer that wrote the file. A contact that the address
book has keeps its date. A file without dates, as another wallet or an
earlier `hw` wrote it, gives the date of the import.
Contacts belong to no portfolio, so `importwallet` reads them whatever
`--wallet` and `--portfolio` say. An `Address book` line then counts them:

```console
$ hw importwallet wallet.jsonl
...
Labels set: none
Address book: 1 contact
```

A contact of the file that is an address of a wallet of the database is not
added, and is counted under `Left aside`. `--json` gives the two counts as
`contacts` and `contactsown`.

> **Good to know**
>
> - **Import only a file you trust.** Without the mnemonic, `importwallet`
>   cannot prove that the keys of a file are those of your mnemonic. A file
>   that names the fingerprint of your wallet may still carry the keys of
>   someone else. `importwallet` would then add a portfolio with their keys,
>   and `receive` would give out their addresses.
>   Import only a file you wrote with `exportwallet` on your own signer, or
>   one that reached you over a channel you trust. Before you give out an
>   address of a new account, check one of its addresses on the signer, as
>   [Check an address before you give it out](quick-start.md#check-an-address-before-you-give-it-out)
>   explains. On the signer, run `hw show TYPE/0/0 --network NETWORK`, with a
>   path such as `bip84/0/0`. It must show the same two ends as the first
>   address that `receive` gives here on that network and type.
> - **A description you set is kept.** A wallet or a portfolio that has a
>   description keeps it. One that has none, or that `importwallet` creates,
>   takes the description of the file. When the file gives a different
>   description for one that keeps its own, the answer says so under
>   `Left aside`, as
>   `1 label of a portfolio that keeps its own`, and names it at the end of
>   its answer, beside the description that stays. `--json` counts them as
>   `walletlabelskept` and `portfoliolabelskept`. To take the description of
>   the file, set it with [`label`](addresses.md#hw-label).
> - **A tag is on its address before the wallet has the address.**
>   `importwallet` derives a receiving address from the path the file gives.
>   It does not derive a change address just because a file names it, nor an
>   address more than a thousand past the last used one. It keeps the tags of
>   such an address all the same, and counts the address under `Tags set`.
>   [`tags`](tags.md#hw-tags) counts it too, and [`addresses`](addresses.md#hw-addresses) lists
>   it once a `sync` found it used. `importwallet` first checks that the
>   address is the one the account has at the path of the record.
> - **`importwallet` derives no address more than a thousand past the last
>   used one of its chain.** A file can name any path, and a wrong one would
>   have `hw` derive addresses for days. Such an address is counted as not in
>   the wallet yet, and the answer says why.
> - **An address that `importwallet` derives counts as given out,** and so
>   does every address before it: the computer that wrote the file gave them
>   out, and `receive` must not give them to another payer. When that leaves
>   more than the [`gap`](configuration.md#configuration) of unused addresses, `receive`
>   refuses, and names the addresses to
>   [give out again](addresses.md#hw-receive).
> - **A file without any record is refused.** A key alone and a descriptor on
>   a line are such files. `importwallet` stops with an error and changes
>   nothing. In a file that does hold records, a line that is not one is
>   counted, and the import goes on.

## `hw portfolios`

Shows every wallet, and under each wallet its portfolios with their balances.
A wallet is the master key of one mnemonic, and a portfolio holds the accounts
of a wallet that have the same account index
([Where a command works](#where-a-command-works)).

```console
$ hw portfolios
wallet0  fingerprint bc560f95  "paper backup in the safe"
  * portfolio0  "daily spending"
      created 10 Nov 2026
      btc  total 0.00170000 btc, spendable 0.00150000 btc, unspendable 0.00020000 btc, 4 coins, 5 addresses
      bch  total 0.00000000 bch, spendable 0.00000000 bch, no coins, 1 address

    portfolio1  "savings"
      created 10 Nov 2026
      btc  total 0.25000000 btc, spendable 0.25000000 btc, 1 coin, 1 address

wallet1  fingerprint 4435aa1c
    portfolio0
      created 12 Nov 2026
      no addresses yet
```

**The line of a wallet.** Each wallet starts with a line that has its name,
its fingerprint and its description, when it has one. The fingerprint is a
short code of 8 hexadecimal digits that identifies the mnemonic of the wallet,
and reveals nothing about it. It is the same on every computer that holds the
wallet, and the name of the wallet is not. The sheet that
[`newportfolio`](#hw-newportfolio) writes for the mnemonic has the fingerprint
printed on it, so the fingerprint tells which sheet a wallet goes with.
[`importwallet`](#hw-importwallet) names a wallet of a file by its
fingerprint, and output descriptors and transaction files write it before a
key of the mnemonic.

**The portfolios of a wallet.** They come under the line of the wallet. Each
portfolio starts with a `*` when it is the
[active one](#the-active-portfolio), or a space, then its name and its
description. Then come the date it was created, and one line for each network
where it has addresses or coins. The line shows the total that the portfolio
holds there, what it can spend of it now, and how many coins and addresses it
has.

The `*` is green on a terminal. It takes a column of its own, so that the names
line up whichever portfolio is active.

**The amounts.** The total is the value of every coin of the portfolio on the
network, confirmed or not. The spendable amount is the part of it that a
payment can spend now. It leaves out locked coins, coinbase coins that are not
yet mature, and unconfirmed payments from other wallets. It counts the
unconfirmed coins of your own transactions, such as the change of a payment.
When the portfolio cannot spend all that it holds, the line adds the
unspendable amount, which is the rest: the total is always the spendable
amount plus the unspendable amount. [`balances`](addresses.md#hw-balances) gives the same
three amounts, and `balances --verbose` says why the rest cannot be spent.
[`sync`](#hw-sync) and the commands that send a transaction show the same
amounts for each portfolio.

**Before the first sync.** `hw` learns what a portfolio holds from the
server, when you run [`sync`](#hw-sync). Until a portfolio has synced on a
network, `hw` knows nothing about what it holds there. The line of the
network then reads `not synced` in place of the amounts and the coins, and
still counts the addresses:

```console
$ hw portfolios
wallet0  fingerprint bc560f95
  * portfolio0
      created 23 Nov 2026
      btc  not synced, 1 address
```

`not synced` does not mean that the portfolio holds nothing. A computer that
signs offline never syncs, so its portfolios stay `not synced`. A network
without a server stays `not synced` too. The other views say
the same thing in their own way. `--verbose` shows one row,
`Balance: not synced`, in place of the last sync, the amounts and the coins.
`--tabular` writes `not synced` under the total, and leaves the other amounts
and the coins empty. `--csv` leaves them all empty. With `--json`, each network
has the key `synced`, which is then `false`: its balances are all zero, and say
nothing of what the portfolio holds. Its key `lastsync` is then `null`.
[`switch`](#hw-switch) and [`label`](addresses.md#hw-label) show a portfolio
the same way.

On `btc`, each figure adds up the `bip44` account and the `bip84` account,
since a payment spends both. A network that the portfolio never used has no
line, so a portfolio with twelve accounts still takes a few lines. A
portfolio that has no line of a network has one line in their place. It reads
`no addresses yet` for a portfolio that was never used. It reads
`nothing on the shown networks` for a portfolio that has addresses or coins on
[hidden networks](#shown-and-hidden-networks) only. With `--json`, each
portfolio has the key `usedonhidden`, which is `true` when the portfolio has
addresses or coins on a hidden network. It names no network.

`portfolios` lists every portfolio of every wallet, whichever one is active.

`--verbose` keeps the line of each wallet, and shows every detail of each
portfolio under it. It gives the time the portfolio was created. It lists
every [shown network](#shown-and-hidden-networks) of the portfolio, each with
its last sync, its total, its spendable and unspendable amounts, its confirmed
and unconfirmed balances, its coins and its addresses. The confirmed and the
unconfirmed balances are those that the server gave at the last sync.
They also add up to the total: they split it by what a block has confirmed,
and not by what the portfolio can spend. Under each network come its accounts,
each with its type, its derivation path, its output descriptor and its key in
the form of SLIP-132. An output descriptor is a line of text in the format of
[BIP 380]. It describes an account without its private key, for another wallet
to read. Paste the descriptor into a wallet that takes one, to watch the
account there.

`--tabular` shows a table, with one row for each network where a portfolio has
addresses or coins. A portfolio that has no such network still has one row,
without a network and without amounts, so that the table lists every
portfolio. The first column has no heading, and holds the `*` of the
active portfolio. Then come the wallet, its fingerprint, the portfolio, the
network, the total that the portfolio holds there, what it can spend, what it
cannot spend, its coins, its addresses, and its description. Each of the first
columns is as wide as its longest cell, so no cell is cut. Each amount has its
unit after it: `btc` on a row of Bitcoin, `bch` on a row of Bitcoin Cash.

```console
$ hw portfolios --tabular
  │ Wallet  │ Fingerprint │ Portfolio  │ Network │              Total │          Spendable │        Unspendable │ Coins │ Addresses │ Description
──┼─────────┼─────────────┼────────────┼─────────┼────────────────────┼────────────────────┼────────────────────┼───────┼───────────┼────────────
* │ wallet0 │ bc560f95    │ portfolio0 │ btc     │     0.00000000 btc │     0.00000000 btc │     0.00000000 btc │     0 │         1 │ "daily spending"
  │ wallet0 │ bc560f95    │ portfolio1 │ btc     │     0.00000000 btc │     0.00000000 btc │     0.00000000 btc │     0 │         1 │ "savings"
```

`--csv FILE` writes one row for each shown network of each portfolio to a
[CSV file](listings.md#listings). Its columns are the wallet, the portfolio, the network
and the types of the accounts of the portfolio there, `Active`, the
description of the portfolio and that of its wallet, the paths of its accounts,
the total it holds, what it can spend, its confirmed and unconfirmed balances,
its coins and addresses, and when the portfolio was created. `Active` says
`yes` for the active portfolio, and `no` for the others. The file holds no key
and no descriptor. With them, anyone who gets the file could see every address
and every payment of the portfolio. `--json` says whether each portfolio is the
active one, as `"active": true` or `false`. It gives the amounts of each
network under `"balance"`, in satoshis: `total`, `spendable`, `confirmed` and
`unconfirmed`. It gives the last sync of each network under `"lastsync"`.

```console
hw portfolios
hw portfolios --verbose                     # the descriptors, for another wallet
hw portfolios --tabular
hw portfolios --csv portfolios.csv
hw portfolios --unit sat
```

**The last sync.** What `hw` shows of a network is what the last sync found
there. `--verbose` says how old that is, in two rows under each network that
has synced:

- `Last sync` is the time when the last sync of the portfolio on that network
  ended, by the clock of the computer.
- `Block` is the height of the block that this sync reached, and the date of
  that block.

The two times answer two questions. The first says when `hw` last asked the
server. The second says how far `hw` knows the chain. They differ when the
network found no block for a while, or when the server was behind the chain:
`hw` then asked a moment ago, and what it knows is older.

A `sync` that fails for a portfolio on a network changes neither row of that
portfolio there, so they still describe what `hw` shows. Each portfolio has its
own last sync on each network, and two portfolios can differ on one network.
The sync after a payment reads the portfolios of that payment only. And when a
server fails in the middle of a [`sync`](#hw-sync), the portfolios that `sync`
read before the failure have a new last sync on that network, and the others
keep theirs.

`--json` gives both as the key `lastsync` of each network:

| Key | What it holds |
|---|---|
| `time` | When the last sync ended, by the clock of the computer, in UTC |
| `block` | The hash of the block that it reached |
| `height` | The height of that block |
| `blocktime` | The date of that block, in UTC |

`lastsync` is `null` for a network where the portfolio never synced.

The key `stale`, beside `lastsync`, says whether the chain may have replaced
that block since. It is `true` when a later sync of another portfolio of the
network did not find the block in the chain: the amounts of this portfolio may
then be out of date, whatever the age of its last sync, until its next `sync`.
It is `false` otherwise, and for a network where the portfolio never synced.

**The descriptor.** A `bip44` account gives
`pkh([bc560f95/44h/0h/0h]xpub.../<0;1>/*)#vq597j87`. The descriptor carries the
public key of the account, the fingerprint of the mnemonic, the derivation
path, the two chains of addresses, receiving and change, and a checksum. It
holds no private key. A hardware wallet matches the account to its mnemonic by
the fingerprint and the path. A descriptor does not say which network it is
for: Bitcoin and Bitcoin Cash both write their keys as `xpub`, and every test
network writes them as `tpub`.

A `bip84` account gives `wpkh([bc560f95/84h/0h/0h]xpub.../<0;1>/*)#5nktextl`.
The function at the start, `pkh` or `wpkh`, names the type of address.

**The key in the form of SLIP-132.** Each account also has a row `SLIP-132`. It
shows the same public key with the prefix that SLIP-132 gives its type of
address: a `zpub` for a `bip84` account, or a `vpub` on a test network. Some
wallets take only that form for a native SegWit account, and make a legacy
wallet when you give them an `xpub`. Only the prefix differs: the key is the
same. For a `bip44` account the row shows the `xpub`, or the `tpub` on a test
network, since SLIP-132 gives `bip44` accounts the prefixes of BIP32. So every
account has a key to paste into a wallet that asks for that form.

`--json` gives the descriptor of each account as `descriptor`, and its key in
the form of SLIP-132 as `slip132`. `hw` writes descriptors and reads none:
[`importwallet`](#hw-importwallet) takes whole wallets, and no descriptor.

> **Good to know**
>
> - **A descriptor wraps on a terminal.** It is wider than most screens. So
>   it goes on the line below the name of its field, and the pager wraps it
>   and does not cut it at the edge of the screen. You can then copy a
>   descriptor whole.
> - **[`balances`](addresses.md#hw-balances) repeats these totals.** It gives the same
>   figures for a network, beside the addresses they add up.

## `hw switch`

`hw switch [PORTFOLIO] [--wallet N]` makes another portfolio the
[active one](#the-active-portfolio). The commands work in that portfolio from
then on, until the next `switch`, since the database keeps the choice.

```console
hw switch 1                                 # portfolio1 of the same wallet
hw switch portfolio1                        # the same, by its name
hw switch 0 --wallet 1                      # portfolio0 of wallet1
hw switch --wallet 1                        # the same
```

`PORTFOLIO` names the portfolio to make active, by its index or by its name.
`--wallet` names its wallet. Without `--wallet`, `switch` looks in the wallet
of the active portfolio. So after `hw switch 0 --wallet 1`, the command
`hw switch 2` goes to `portfolio2` of `wallet1`. With `--wallet` and no
`PORTFOLIO`, `switch` goes to `portfolio0` of that wallet. With neither,
`switch` refuses to run.

**Why `--wallet` alone means `portfolio0`.** Every wallet has a `portfolio0`,
and most wallets have only that one. So you can move to another mnemonic
without remembering which portfolios it has. `switch` does not go back to the
portfolio of that wallet that was active last. The database does not keep that
portfolio, and the same command would go to different places at different
times. With neither value, `switch` has no sure place to go, and it says so.

**Why the portfolio needs no option.** The portfolio is the value `switch`
needs most, and you type `switch` often. So you give it without an option, as
you give `show` the thing to show. The wallet stays an option: most databases
have one wallet, and `hw switch 0 1` would leave you to remember which number
is which. `--portfolio N` also names the portfolio, for a script that names
each value by its option. `hw switch --portfolio 1` does the same as
`hw switch 1`. Give the portfolio once: `switch` refuses a command that gives
both `PORTFOLIO` and `--portfolio`.

The answer shows the portfolio as `portfolios` shows it, under the line of its
wallet, with its `*`:

```console
$ hw switch 1
The active portfolio is now portfolio1 of wallet0.
wallet0  fingerprint bc560f95
  * portfolio1  "savings"
      created 11 Nov 2026
      btc  total 0.00000000 btc, spendable 0.00000000 btc, no coins, 1 address
```

`switch` refuses a wallet or a portfolio that the database does not have, and
the active portfolio stays as it was:

```console
$ hw switch 5
Error: wallet0 has no portfolio5: portfolios lists the portfolios
$ hw switch 0 --wallet 2
Error: There is no wallet2: portfolios lists the wallets
$ hw switch
Error: Name the portfolio to make active, such as switch 1, or its wallet, such
as switch --wallet 1 for portfolio0 of wallet1
```

`switch` needs no server, so it works on an offline computer too.

Some commands find their portfolio from what you give them, and need no
`switch` first. They are `importtx`, `signtx`, `bumpfee`, `sweep`,
`preparesweep`, `signsweep`, `label`, `lockcoin`, `unlockcoin`, `signmsg`, and
`show` when
it shows a transaction, a coin or an address. When such a command cannot tell
which of several portfolios to use, it uses the active one if it is among them.
Otherwise it names them, and you switch to the one to use. See
[What each command takes](#what-each-command-takes).

> **Good to know**
>
> - **A database without any portfolio has no active portfolio.** `switch`
>   is refused there, with `There is no wallet yet: newportfolio makes one, and
>   recover or importwallet bring one back`. The first portfolio created
>   becomes active by itself.
> - **The switch stays.** It is written to the database, not to the
>   configuration file. After `hw switch 1` for one payment,
>   `receive` gives out addresses of `portfolio1` too. Switch back when you are
>   done. A script that switches leaves the next commands you type in the
>   portfolio it switched to.
> - **Each computer has its own active portfolio.** The offline computer and
>   the online computer each keep theirs, and the file of `exportwallet` does
>   not carry it. To check an address of another portfolio with
>   [`show`](addresses.md#hw-show), switch to that portfolio on both.

## `hw setconfig`

Writes settings to the [configuration file](configuration.md#configuration), so that you do not
have to edit it. It works in two ways:

- **Without an option, it asks.** `hw setconfig` asks one question for each
  setting of `hw`, and one for the server of each network that `hw` shows, as
  the [setup](quick-start.md#set-up-hw) asks its own. Use it to see what `hw` can be told,
  and to change several settings at once.
- **With options, it writes what they say.** Use them in a script, or to
  change one setting that you know. Four settings have no option: the two
  automatic backups, the requests at once and the gap.

**The questions.** Each question explains its setting before it asks. It
starts on the value that `hw` has now, so Enter keeps that value:

```console
$ hw setconfig
The settings of hw.
The questions go through them, one for each setting, and one for the server of
each network hw shows. Each one starts on the value hw has now, and Enter keeps
it. hw writes your answers after the last question.

1. Which networks do you work with?

   A wallet of hw has accounts on eight networks: Bitcoin, Bitcoin Cash, and
   three test networks of each. hw shows the networks you check here, and hides
   the others. A hidden network is left out of every answer, no command can name
   it, and hw asks no server about it. It is not lost: you can show it later.

  > [x] btc       Bitcoin
    [x] bch       Bitcoin Cash
    [ ] btctest   Bitcoin, test network 3 (deprecated)
    [ ] btctest4  Bitcoin, test network 4
    [ ] btcreg    Bitcoin, a test chain of your own
    [ ] bchtest3  Bitcoin Cash, test network 3
    [ ] bchtest4  Bitcoin Cash, test network 4
    [ ] bchreg    Bitcoin Cash, a test chain of your own

   Up and Down move. Space checks or unchecks. Enter confirms. Escape cancels.
```

The first nine questions are menus, with the keys of the
[setup](configuration.md#the-setup). The `>` of a list starts on the row that `hw` has now.
The other questions take a value that you type. The value in brackets is
the one `hw` has now, and Enter alone keeps it.

After the menus, `hw` asks for the
[server of each network](configuration.md#a-server-for-each-network) that it shows, one
question for each network, in the order of the first question. The networks
are those you have just checked there. With `btc` and `bch` shown, the tenth
question is about `btc` and the eleventh about `bch`:

```console
10. Which server does hw ask about btc?

   hw asks a haskoin-store server which transactions paid your addresses on btc,
   and sends your transactions through it. The server sees the addresses hw asks
   about. Type the full address of the haskoin-store of btc: hw asks that
   address as it is, and adds nothing to it. The public server of btc is
   https://api.haskoin.com/btc/. Type local for the indexer that hw runs on this
   computer, which hw startindexer starts: no other server then sees your
   addresses. Type offline for no server, as on a computer that signs offline:
   hw shows btc, and sync leaves it alone.

Server of btc, local or offline [https://api.haskoin.com/btc/] 
```

The brackets hold the server that `hw` has now, and Enter keeps it. For a
network without a server, they hold `offline`, also when the public server
has that network: a network that you have just checked in the first question
has no server yet. The question gives the address of the public server, for
you to type if you want it. `setconfig` never takes it by itself, since Enter
must change no setting. Enter then writes `offline` for that network: `hw`
shows it, and asks no server about it. The word `none` is refused there: to
hide a network, uncheck it in the first question, and `hw` writes `none` for
it.

The last two questions follow the servers, so their numbers depend on how
many networks `hw` shows:

| | Question | Key it sets | Option that sets it too |
|---|---|---|---|
| 1 | Which networks do you work with? | `none` for the key of each network that you uncheck | `--host` |
| 2 | Which network is the default? | `default-network` | `--network` |
| 3 | Which type of address is the default? | `default-type` | `--type` |
| 4 | Which unit do you count in? | `unit` | `--unit` |
| 5 | How do the listings show their elements? | `listing-view` | `--compact`, `--verbose`, `--tabular` |
| 6 | Do the listings list their rows in the reverse order? | `listing-reverse` | `--reverse`, `--no-reverse` |
| 7 | Should `hw` keep a journal for ledger, the accounting program? | `journal` | `--journal`, `--no-journal` |
| 8 | Should `hw` keep copies of the database? | `autobackup-database` | None |
| 9 | Should `hw` keep copies of your labels? | `autobackup-labels` | None |
| 10 and after | Which server does `hw` ask about `btc`? Then the same for each other network that `hw` shows. | `host-btc`, and the key of each network | `--host` |
| Next | How many requests does `hw` send to a server at once? | `parallel-requests` | None |
| Last | How many unused addresses in a row does `hw` look at? | `gap` | None |

With one network shown, `hw` does not ask question 2: that network is the only
default there can be. `hw` says so under the number 2, as the
[setup](quick-start.md#set-up-hw) does, and the other questions keep their numbers. If you
just hid the default network and left one network, that network becomes the
default, and `hw` writes it.

After the last question, `hw` writes your answers, and answers with the keys
that it wrote. Here the file was the one of the [setup](quick-start.md#set-up-hw). The
answers changed the default type, the unit, the server of `bch` and the gap,
and kept every other value:

```console
default-type       : bip84
unit               : sat
listing-view       : compact
listing-reverse    : false
autobackup-database: true
autobackup-labels  : true
host-bch           : http://localhost:3000/
parallel-requests  : 1
gap                : 50
Written to /home/you/.hw/config.toml
```

**`hw` writes a value that you kept too**, when the file does not set it yet.
Here they are the view, the order, the two automatic backups and the requests
at once. You saw the value in its question and pressed Enter, so it is your
choice, as an answer of the setup is. If `hw` left it out of the file, a later
version of `hw` with another default would change it without telling you: the
unit of the amounts that you type, for instance, or the gap of your addresses.
Once written, the value stays until you change it.

A key that the file already sets to your answer is left as it is. So the
second time that you keep every value, `hw` leaves the file as it is and says
so:

```console
Nothing changed in /home/you/.hw/config.toml
```

Escape, or Ctrl-D, leaves the questions, and `hw` writes nothing, whatever
you answered before. The questions do not cover the table
`journal-accounts`: you write its lines in
[the configuration file](configuration.md#the-configuration-file).

**The options.** Give `setconfig` each option with the value you want as the
default, as you would give the option to a command:

| Option | The default it sets | Key |
|---|---|---|
| `--network NET` | The network | `default-network` |
| `--type TYPE` | The type of address | `default-type` |
| `--unit UNIT` | The unit of the amounts | `unit` |
| `--compact`, `--verbose` or `--tabular` | The [view of the listings](listings.md#listings) | `listing-view` |
| `--reverse` or `--no-reverse` | Whether the [listings](listings.md#listings) list their rows in the reverse order on the screen | `listing-reverse` |
| `--journal` or `--no-journal` | Whether `hw` keeps a [journal for ledger](the-wallet.md#a-journal-kept-up-to-date) up to date | `journal` |
| `--host NETWORK=URL` | Whether `hw` [shows a network](#shown-and-hidden-networks), and its [server](configuration.md#a-server-for-each-network): the full address of its haskoin-store, `local` for the [indexer](indexer.md#the-indexer) of `hw`, `offline` to show it without a server, or `none` to hide it | `host-btc`, and the key of each network |

```console
hw setconfig --type bip84                  # give out native SegWit addresses
hw setconfig --network bch                 # work on Bitcoin Cash
hw setconfig --unit sat                    # show and read amounts in satoshis
hw setconfig --tabular                     # show the listings as tables
hw setconfig --reverse                     # list the oldest transaction first
hw setconfig --network bch --type bip84    # two defaults at once
hw setconfig --journal                     # keep a journal for ledger up to date
hw setconfig --no-journal                  # keep no journal, and remove its file
hw setconfig --host btcreg=http://localhost:3000/    # a server of your own
hw setconfig --host btc=local              # the indexer that hw runs on this computer
hw setconfig --host btctest4=offline       # show a hidden network, with no server
hw setconfig --host bch=none               # hide a network
```

It answers with the keys it wrote:

```console
$ hw setconfig --network bch --type bip84
default-network: bch
default-type   : bip84
Written to /home/you/.hw/config.toml
```

`--host` shows a hidden network, and hides one with `none`. A network that
you show with `offline` has no server, so `sync` leaves it alone. Give it the
address of its server, or `local`, to sync it:

```console
$ hw setconfig --host btctest4=https://api.haskoin.com/btctest4/
host-btctest4: https://api.haskoin.com/btctest4/
Written to /home/you/.hw/config.toml
```

`--journal` makes `hw` keep a journal of your transactions for [ledger], the
command-line accounting program. `hw` writes the journal again after each
command that changes it. `--no-journal` turns the journal off, and `hw` removes
the file. [A journal kept up to date](the-wallet.md#a-journal-kept-up-to-date) tells the
rest. The answer of `--journal` says where the journal is, so that you can
include it in a journal of your own:

```console
$ hw setconfig --journal
journal: true
Written to /home/you/.hw/config.toml
hw now keeps a journal for ledger at /home/you/.hw/portfolios.ledger
```

`--host` takes the name of a network, an equals sign, and the address where
the haskoin-store of that network answers. `hw` asks that address as it is.
The word `offline` in place of the address leaves the network without a
server, and the word `none` hides it. You can give the option several times,
once for each network. The answer gives each key it wrote:

```console
$ hw setconfig --host btcreg=http://localhost:3000/ --host bchreg=offline
host-btcreg: http://localhost:3000/
host-bchreg: offline
Written to /home/you/.hw/config.toml
```

`setconfig` leaves the rest of the file as it is, your comments too:
[The configuration file](configuration.md#the-configuration-file) says how.
[`showconfig`](#hw-showconfig) shows the settings as they are now. Other
sections say what each setting does:

- [The two options](#the-two-options): the network and the type.
- [Shown and hidden networks](#shown-and-hidden-networks): what hiding a
  network does.
- [Amounts](command-line.md#amounts) and [Listings](listings.md#listings): the unit and the view.
- [Automatic backups](the-wallet.md#automatic-backups): the copies of the database and of
  the labels.
- [A server for each network](configuration.md#a-server-for-each-network): the servers.
- [Configuration](configuration.md#configuration): the requests at once and the gap.

> **Good to know**
>
> - **The portfolio is no setting.** The commands work in the active
>   portfolio, which the database keeps. [`switch`](#hw-switch) changes it.
> - **The default network is always shown.** `setconfig` refuses a hidden
>   network as the default, and refuses to hide the default network. Give
>   both options in one command: `hw setconfig --host btctest4=offline
>   --network btctest4`.
> - **`setconfig` does not set `hw` up.** It changes a configuration file that
>   exists already. The [setup](quick-start.md#set-up-hw) writes the first file: run `hw`
>   alone, without a command.
> - **The configuration file may be a link.** You can keep it in another
>   folder, under version control for instance, and leave a link to it at
>   `~/.hw/config.toml`. `setconfig` writes into the file that the link leads
>   to, and the link stays. A file that you made read-only stays as it is:
>   `setconfig` refuses to change it, with `The file
>   /home/you/.hw/config.toml could not be written: permission denied`.
> - **Four settings have a question and no option.** They are the two
>   automatic backups, the requests at once and the gap. No command takes
>   them as an option for one run. A script sets them in
>   [the configuration file](configuration.md#the-configuration-file).
> - **Without a terminal, the questions are lines to type.** `hw` then reads
>   its answers from its input, one on each line, as the
>   [setup](configuration.md#the-setup) reads its own. An empty line keeps the value in
>   brackets. `y` and `n` answer a question of yes and no. After three answers
>   to one question that it cannot accept, `hw` stops and writes nothing.
>   The number of lines depends on the networks shown, so a script sets the
>   settings with the options instead.
> - **A network has no server until you set one.** `hw` asks a server about
>   a network only when the configuration file names it. Enter on a question
>   keeps `offline`, and `setconfig` never chooses the public server for you.
> - **The questions ask about the servers of the shown networks only.** A
>   hidden network has no server. Check it in the first question, or give it
>   a server with `--host`, to show it.
> - **A server must be a web address.** `--host`, the questions and the
>   configuration file refuse an address that does not start with `http://`
>   or `https://`, since `hw` can send a request to no other. They take the
>   word `offline`, for no server, and the word `local`, for the indexer of
>   `hw`, on every network but `btctest` and `bchtest3`. `--host` and the file
>   also take `none`, which hides the network. The questions refuse it: there,
>   you hide a network in the first question.
> - **`--host` takes one address for each network.** `setconfig` refuses the
>   same network given twice.
> - **`setconfig` does not ask the server.** It writes the address as you
>   gave it. [`sync`](#hw-sync) checks that a haskoin-store of that network
>   answers there.
> - **A journal that a question turns on is written at once**, as with
>   `--journal`. One that a question turns off is removed.
> - **The help names every network under `--host` only.** The help of
>   `--network` names `btc` and `bch`, the two networks that are checked when
>   the setup starts.
> - **A default of `bip84` leaves Bitcoin Cash on `bip44`.** The networks of
>   Bitcoin Cash have `bip44` addresses only, whatever `default-type` says.
> - **An option still wins for one command.** `hw txs --verbose` or
>   `hw txs --unit btc` shows that one listing its own way, whatever the
>   defaults say.
> - **`hw setconfig --help` does not list `--unit`.** It is one of the
>   [options of every command](command-line.md#options-of-every-command), which `hw --help`
>   lists. It goes before or after `setconfig`, as with any command.
> - **Each computer has its own settings.** They are in the
>   configuration file, not in the database. The file of `exportwallet` does
>   not carry them.

## `hw showconfig`

Shows the settings that [`setconfig`](#hw-setconfig) writes, and the
[active portfolio](#the-active-portfolio). It shows the settings as `hw` reads
them from the [configuration file](configuration.md#configuration). Together they say where a
command works when you give it no option, and how it answers. Without options,
`showconfig` shows every setting, with the server of each network that `hw`
shows, and the active portfolio:

```console
$ hw showconfig
default-network    : btc
default-type       : bip84
unit               : sat
listing-view       : compact
listing-reverse    : false
journal            : false
autobackup-database: true
autobackup-labels  : true
host-btc           : https://api.haskoin.com/btc/
host-bch           : https://api.haskoin.com/bch/
parallel-requests  : 1
gap                : 20
Read from /home/you/.hw/config.toml

The active portfolio is portfolio1 of wallet0.
```

Each option shows one of them. The options of the settings are those of
`setconfig`, without a value. The view and the reverse order have one option
each here, where `setconfig` has several. So have the servers: `--host` shows
the key of each network that `hw` shows. The two
automatic backups, the requests at once and the gap have no option of
`setconfig`, and none here: `showconfig` without an option shows them.

| Option | What it shows | Key |
|---|---|---|
| `--network` | The default network | `default-network` |
| `--type` | The default type of address | `default-type` |
| `--unit` | The unit of the amounts | `unit` |
| `--view` | The [view of the listings](listings.md#listings) | `listing-view` |
| `--reverse` | Whether the [listings](listings.md#listings) are reversed | `listing-reverse` |
| `--journal` | Whether `hw` keeps a [journal for ledger](the-wallet.md#a-journal-kept-up-to-date) | `journal` |
| `--host` | The [networks `hw` shows](#shown-and-hidden-networks), each with its [server](configuration.md#a-server-for-each-network), `local` or `offline` | `host-btc`, and the key of each network |
| `--portfolio` | The active portfolio, with its wallet | |
| `--wallet` | The wallet of the active portfolio | |

```console
$ hw showconfig --network --type
default-network: btc
default-type   : bip84
Read from /home/you/.hw/config.toml

$ hw showconfig --wallet
The active wallet is wallet0.
```

`showconfig` shows the keys in the order above, whatever the order of
the options. With both `--portfolio` and `--wallet`, it shows the portfolio,
which names its wallet too.

With `--json`, the answer gives the settings in the list `settings`, with the
path of the file. Each setting is an object with its `key` and its `value`. A
value has the type its key has in `config.toml`: `listing-reverse` is `true`
or `false`, `host-btc` is a text, and `gap` is a number. `setconfig --json` gives the keys it wrote the same way. The key
`activeportfolio` gives the active portfolio as two indexes: that of its
wallet, and its own. The key `activewallet` gives the index of its wallet.
Each of these two keys is there only when you ask for it, and is `null` in a
database without a wallet:

```console
$ hw showconfig --portfolio --json
{
  "activeportfolio": {
    "portfolio": 1,
    "wallet": 0
  },
  "file": "/home/you/.hw/config.toml",
  "settings": [],
  "type": "showconfig"
}
```

> **Good to know**
>
> - **`--unit` takes no value after `showconfig`.** `hw showconfig --unit`
>   shows the unit, and `hw showconfig --unit sat` is refused, since
>   `showconfig` shows no amount. Before the command, `--unit UNIT` is the
>   [option of every command](command-line.md#options-of-every-command), and changes
>   nothing here.
> - **A key that the file does not have shows its default.** `showconfig`
>   shows the value that `hw` works with: the value of the key, or else the
>   default that the [configuration table](configuration.md#configuration) gives.
> - **`--host` shows the shown networks only.** A hidden network has the key
>   `none` in [the configuration file](configuration.md#the-configuration-file), or no key,
>   and no server.
> - **A database without a wallet has no active portfolio.** `showconfig`
>   says so, and how to make one, and does not fail: `There is no wallet yet:
>   newportfolio makes one, and recover or importwallet bring one back.`
> - **The wallet is always named.** The answer names the wallet of the active
>   portfolio even in a database of one wallet, where the listings leave it
>   out.

## `hw deleteportfolio`

`hw deleteportfolio PORTFOLIO` deletes a portfolio that was never used. Such a
portfolio has no address, coin or transaction, so nothing is lost with it. Name
the portfolio by its index, or by the name `portfolios` shows.
`deleteportfolio` looks for it in the wallet of the
[active portfolio](#the-active-portfolio). It deletes a portfolio only when all
of these are true:

- It is not `portfolio0`.
- It is not the active portfolio.
- It has the highest index in its wallet. `portfolio1` cannot be deleted while
  `portfolio2` exists.
- It has never had any activity, and gave out no address.

Otherwise it refuses, and says which rule stopped it.

```console
hw deleteportfolio 2                        # portfolio2
hw deleteportfolio portfolio2               # the same, by the name portfolios shows
hw switch 0 --wallet 1                      # to delete a portfolio of wallet1
hw deleteportfolio 1
```

`deleteportfolio` asks before it deletes, and names the portfolio that it is
about to delete. Any answer but `y` or `yes` deletes nothing, and `hw` exits
with an error:

```console
$ hw deleteportfolio 1
portfolio1 of wallet0 will be deleted from the database.
It was never used, so no address, coin or transaction goes with it.
hw copies the database and its labels into auto-backups first.
Delete portfolio1 of wallet0? [y/N] y
portfolio1 of wallet0 has been deleted
...
```

`--yes` answers the question in advance, for [scripts](scripts.md#scripts).

Each rule has its reason. A wallet always keeps `portfolio0`: a new
`portfolio0` would be the same portfolio, with the same keys, so deleting it
would be pointless. The active portfolio is where the commands work, so the
database must keep it. Switch to another portfolio before you delete it:

```console
$ hw deleteportfolio 1
Error: portfolio1 of wallet0 is the active portfolio: switch to another
portfolio first
```

Only the highest index can go, so that the indexes of a wallet keep no gap. A
portfolio that was paid stays, since `recover` would only find it again.

Activity is a coin, a transaction or a pending transaction. An address counts
too, whether it was paid or not. A new portfolio has no address, since `hw`
generates one only when [`receive`](addresses.md#hw-receive) gives it out, when a payment
uses one for its change, or when a file or a `sync` names it. Once you have
given out an address, someone may pay it next month. A deleted portfolio would
not see that payment until `recover` finds the portfolio again, and its labels
would be lost. So `hw` keeps a portfolio that has an address.

> **Good to know**
>
> - **You must give the portfolio.** A command that deletes never takes the
>   active portfolio by default. So you never delete a portfolio by accident.
> - **It looks in the wallet of the active portfolio.** To delete a portfolio
>   of another wallet, switch to a portfolio of that wallet first. `hw` refuses
>   a portfolio that the wallet does not have, as in `wallet0 has no
>   portfolio3: portfolios lists the portfolios`.
> - **`hw` backs up the database first.** Before it deletes, `hw` copies the
>   database and its labels into `~/.hw/auto-backups`, with its other
>   [automatic backups](the-wallet.md#automatic-backups). Its answer names the two files.
>   It makes no copy after the deletion. With `autobackup-database` set to
>   `false` in the [configuration](configuration.md#configuration), `hw` makes no backup.
> - **To stop using a mnemonic, delete its whole wallet** with
>   [`deletewallet`](#hw-deletewallet).

## `hw deletewallet`

`hw deletewallet WALLET` removes a wallet from the database, with all of its
portfolios and their addresses, labels, transactions, coins and pending
transactions. It is for a mnemonic you no longer use. Unlike
`deleteportfolio`, it deletes a wallet that has had activity. The funds stay on
the chain, and the mnemonic can still spend them.

```console
hw deletewallet 1                           # wallet1
hw deletewallet wallet1                     # the same, by the name portfolios shows
```

You must give the wallet, by its index or by its name. `deletewallet` never
takes the wallet of the active portfolio by default, so you never delete a
wallet by accident.

`deletewallet` asks before it deletes. It names the wallet that it is about to
delete, with its description, its fingerprint and how many portfolios it has.
An index is easy to mistype, so check there that it is the wallet you mean. Any
answer but `y` or `yes` deletes nothing, and `hw` exits with an error. `--yes`
answers the question in advance, for [scripts](scripts.md#scripts).

Before it deletes, `hw` copies the database and its labels into
`~/.hw/auto-backups`, with its other [automatic backups](the-wallet.md#automatic-backups),
and names the two files under its answer:

```console
$ hw deletewallet 1
wallet1 will be deleted from the database, with its portfolio.
Its description is "Business", and its fingerprint is 4435aa1c.
Every address, label, transaction, coin and pending transaction of the wallet
goes with it.
The funds stay on the chain, and the mnemonic can still spend them.
hw copies the database and its labels into auto-backups first.
Delete wallet1? [y/N] y
wallet1 has been deleted, with all of its portfolios
Before that, the database was copied to /home/you/.hw/auto-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-2-portfolios-3.sqlite
Its labels are in /home/you/.hw/auto-backups/portfolios-labels-2026-11-14T10-05-33.123Z-wallets-2-portfolios-3.jsonl
```

The name of each file counts the wallets and the portfolios that the database
held before the deletion. The copy of the database keeps what nothing else
brings back: the labels of the wallet and its pending transactions.
[`restoredatabase`](the-wallet.md#hw-restoredatabase) with that copy brings the whole
database back as it was. [`importwallet`](#hw-importwallet) with the file of
labels brings back only the wallet and its labels, into the database as it is
now.

When the newest copy of the labels in `~/.hw/auto-backups` holds the same
labels already, `hw` writes no second one, and the answer names that copy. Its
name then has an earlier time than the copy of the database.

`hw` makes no copy after the deletion, so these two files stay the newest
copies until the next change. They are automatic backups, so `hw` keeps them
by [the rules for those](the-wallet.md#automatic-backups): newer copies push them out with
time. To keep the wallet for good, run [`backup`](the-wallet.md#hw-backup) before you
delete it.

The other wallets keep their names. When `wallet0` is deleted, `wallet1` is
still `wallet1`, and the next new wallet becomes `wallet0` again.

`deletewallet` also removes the blank sheet that
[`newportfolio`](#hw-newportfolio) wrote for the wallet in
`~/.hw/mnemonic-sheets`. A sheet you printed is yours to keep.

`deletewallet` refuses the wallet of the
[active portfolio](#the-active-portfolio) while the database has another
wallet. The commands would otherwise be left with no portfolio to work in.
Switch to a portfolio of another wallet first:

```console
$ hw deletewallet 0
Error: wallet0 holds the active portfolio, portfolio0 of wallet0: switch to a
portfolio of another wallet first
```

You can delete the last wallet, with the active portfolio in it. The database
then has no active portfolio, and the first portfolio created after that
becomes the active one:

```console
$ hw deletewallet 0
...
Delete wallet0? [y/N] y
wallet0 has been deleted, with all of its portfolios. The database has no wallet left: the first portfolio created next becomes the active one.
Before that, the database was copied to /home/you/.hw/auto-backups/portfolios-version-5-2026-11-14T10-06-02.481Z-wallets-1-portfolios-2.sqlite
Its labels are in /home/you/.hw/auto-backups/portfolios-labels-2026-11-14T10-06-02.481Z-wallets-1-portfolios-2.jsonl
```

> **Good to know**
>
> - **The wallet stays in the backups for a time.** A deleted wallet is still
>   in the two files that the answer names, with every address it had. The
>   other [automatic backups](the-wallet.md#automatic-backups) made before the deletion
>   hold it too. Newer copies replace them with time. To erase the wallet from
>   this computer now, remove the copies that hold it.
> - **Without the backup, the labels are lost.** With `autobackup-database` set
>   to `false` in the [configuration](configuration.md#configuration), `hw` makes no backup
>   first. Before you delete, write the labels to a file with
>   [`backup`](the-wallet.md#hw-backup) or [`exportwallet`](#hw-exportwallet).
> - **A backup that cannot be made stops the deletion.** When `hw` cannot make
>   the backup, as when the disk is full, it deletes nothing and says why.
> - **`recover` brings the wallet back.** The mnemonic still finds every
>   portfolio that was paid, but not the labels, the locks or the pending
>   transactions. The backup brings those back.

## `hw sync`

Updates the portfolios from the server: balances, transactions, coins and
pending transactions. It also finds addresses that another wallet of the same
mnemonic used. Run it before you prepare a payment and after you send one.

```console
hw sync
hw sync --network btc                       # one network only
hw sync --full
hw sync --network btctest4 --new-chain      # after the test network was reset
hw sync --json --events                     # for a program: what sync is doing, on stderr
```

`sync` covers every portfolio of every wallet, on every network, the test
networks included, whichever portfolio is active. A portfolio has an account on
each network, and a payment may arrive on any of them. So `sync` also sees a
payment to a portfolio that you are not working in. `--network` syncs one
network only.

`sync` leaves the [hidden networks](#shown-and-hidden-networks) alone: it asks
no server about them, and says nothing of them. A network that you show again
is synced by the next `sync`.

`sync` also looks for used addresses that an account does not have yet.
Another wallet of the same mnemonic may have used them, or someone who derives
addresses from the public key of the account. In each account, `sync` looks 20
addresses past the last used one: the `gap` of the
[configuration file](configuration.md#configuration). Each used address that it finds moves
the search 20 addresses further. `sync` stops at 20 unused addresses in a row,
as a wallet restored from the mnemonic does, and misses a used address that
comes after them. The count starts at the last used address, not at the last
address `receive` gave out. So two computers with the same mnemonic and the
same `gap` find the same payments. To look further, raise `gap` for one sync.

The answer is laid out as the one of [`portfolios`](#hw-portfolios): each
wallet on its line, with its fingerprint and its description, and under it
each of its portfolios, with the `*` of the active one and its description.
Under a portfolio, each network that holds something, or where something
changed, gets a few lines of its own: the total that the portfolio holds there
and what it can spend of it, as `portfolios` gives them, the block it is
synced to, and what changed. These lines start under the amounts, so that the
networks of a portfolio line up. The networks where the portfolio holds
nothing and nothing changed share one line under it. The networks without
[a server](configuration.md#a-server-for-each-network) share one line too, after the wallets. In
this example, the database has one wallet, and `hw` shows `btc`, `bch`,
`btctest4` and `btcreg`:

```console
$ hw sync
wallet0  fingerprint bc560f95  "paper backup in the safe"
  * portfolio0  "daily spending"
      btc  total 0.00150000 btc, spendable 0.00150000 btc, 3 coins
           synced at block 975304
           1 transaction and 1 coin updated
      nothing on bch and btctest4

    portfolio1  "savings"
      nothing on btc, bch and btctest4

No server set for: btcreg. To set one:
  hw setconfig --host NETWORK=URL
```

A transaction counts as updated when `sync` finds it new or in another block.
It also counts when the network replaced or dropped it. `txs` then shows it
as dead, unless it is a payment of the wallet that `sync` makes pending
again.

Before `sync` takes a transaction for replaced or dropped, it asks the server
for its health a second time, at least one second after the last answer it
read from the server: a server that has just followed a reorganization may
lack transactions for a moment, and say so late. A server that lacks some is
skipped, and the wallet stays as it was. See [A server for each network](configuration.md#a-server-for-each-network).

When the sender of a payment replaced it, its coin is gone and the coin of the
replacement takes its place. If you had locked the first coin with
[`lockcoin`](coins.md#hw-lockcoin), `sync` moves the lock to the second, and says so
in a line that names both coins.

When a new coin of Bitcoin Cash holds tokens, `sync` says so, with the amount
of the coin: `hw` counts such a coin and never spends it. See
[Coins that hold tokens](coins.md#coins-that-hold-tokens).

`sync` also checks each [pending transaction](transactions.md#hw-pendingtxs):

- When the network lists the transaction, it is no longer pending, and `sync`
  removes it from the pending transactions.
- When you sent the transaction and the server does not list it, `sync` sends
  it again.
- When another transaction spent one of its coins, `sync` marks it in conflict.
  It does the same when one of its coins is gone, as after a reorganization
  that removed the payment the coin came from.

A payment of the wallet can also become pending again. `sync` takes a payment
off the pending transactions once the server lists it. The node of the server
may then drop the payment before a block holds it: its mempool is full, the
payment is too old, or the node stopped without saving its mempool. The
server then stops listing the payment, and other nodes may still hold it. So
when no other transaction spent its coins, `sync` makes the payment pending
again, marked as sent, and sends it again in the same run. The payment holds
its coins until it is confirmed, replaced or deleted.
[`pendingtxs`](transactions.md#hw-pendingtxs) lists it, and `txs` does not until the server
lists it again. `sync` does the same for a payment that another computer with
the same mnemonic made. A payment that another transaction replaced stays
dead, and so does a payment that you received.

The server may answer that it did not publish a transaction that `sync` sent
again. `sync` then goes on, and names the transaction with what the server
said:

```console
$ hw sync
wallet0  fingerprint bc560f95  "paper backup in the safe"
  * portfolio0  "daily spending"
      btc  total 0.00100000 btc, spendable 0.00100000 btc, 1 coin
           synced at block 975310
           3f2a9c1e not sent again: The store at https://api.haskoin.com/ refused the transaction: "The transaction spends an output that a confirmed transaction has spent: 3b273748d0c04a80d77cc5530af411b3b907480b5d25f1146ae684dd9ef753ab:0 by 747fbb653f5e226ed66c8b59d2d60c90c342dd6b641bd64f4a02b553c8303964"

Next, delete the pending transaction that was not sent again, to free its coins:
  hw deletetx 3f2a9c1e
```

That holds only for a server that says that it did not publish the
transaction. A server that fails in another way may have taken it, as one that
gives no answer, or that failed while it handed the transaction to its node.
`sync` then fails for that network, as when the server fails on any other
question, and names no transaction to delete. The transaction stays pending as
sent, and the next `sync` looks for it.

The server may also take the transaction and then not list it. The server
may be late: the network may have the transaction. So `sync` waits up to ten
seconds for the server to list what it sent again, and counts as sent again
only what the server lists. It names each transaction that is still missing
as sent again and not listed, and does not say that it was not sent:

```console
$ hw sync
wallet0  fingerprint bc560f95  "paper backup in the safe"
  * portfolio0  "daily spending"
      btc  total 0.00050000 btc, spendable 0.00000000 btc, unspendable 0.00050000 btc, 1 coin
           synced at block 800002
           3f2a9c1e sent again, not listed: The transaction was handed to the network but the store has not seen it after 10 seconds

To give up the pending transaction that the server does not list:
  hw deletetx 3f2a9c1e
```

The transaction stays pending, and holds its coins, until the server lists it
or you delete it. Only you know whether to give it up: the same transaction
may be worth sending again later, when the fees of the network are lower for
example. [`deletetx`](transactions.md#hw-deletetx) asks first, and says that the transaction may
still be confirmed.

`--full` downloads the data of the portfolios again and writes it anew. Use it
if the wallet shows something wrong. It keeps labels, locked coins and pending
transactions. A reorganization of the chain does not need it: `sync` sees one
by itself.

The chain can also be reorganized while `sync` reads it. What `sync` read
before and after could then add up to a balance that the wallet never had. So,
once it has read a portfolio, `sync` asks the server whether the block that it
began with is still in the chain. When it is not, `sync` leaves the portfolio
as it was before, and names the network as not synced. Run `hw sync` again.
New blocks on top of the chain are no problem: the next `sync` reads them. A
payment in a block that arrives while `sync` works shows as unconfirmed until
then.

An unconfirmed payment can change while `sync` reads too: its sender replaces
it, or the network drops it. Another copy of the wallet can also make a payment,
or raise the fee of one, at that moment. `sync` asks the server several
questions about a portfolio, one after the other. The balances and the
transactions of the first answers and the coins of the last ones could then be
of two different payments. `sync` compares the answers. When they do not agree,
it leaves the portfolio as it was before, and names the network as not synced:

```console
btc  not synced: The unconfirmed transactions of btc changed during the sync:
the store at http://localhost:3000/ no longer has the transaction
73d619a7cd7c03ce17c9e22a6a7d2e5790a773f588c68e0f82290d8aa46e2480 that it listed.
What hw read could mix two states of these transactions, so hw did not keep it.
Run hw sync
```

Run `hw sync` again: it reads the transactions as they are now.

`sync` refuses a server whose chain is not the one of the last sync. From one
sync to the next, it keeps two blocks of each network: the block it reached,
and the block a hundred blocks below it. A reorganization replaces the last
blocks of a chain, and never reaches a hundred blocks down. So a server that
does not have the deeper block is far behind the wallet, or on another chain.
It may be a new server that still reads the chain, or the configuration may
name another server than before. Following it would show the payments of the
wallet as
dropped from the network, although nothing happened to them. `sync` leaves
that network as it was, and says why:

```console
$ hw sync
wallet0  fingerprint bc560f95  "paper backup in the safe"
  * portfolio0  "daily spending"
      nothing on bch

btc  not synced: The store at http://localhost:3000/ has reached block 412230 of
btc only, and the wallet synced as far as block 975304. A store that is new or
still reads the chain is that far behind, and so is another server than the one
of the last sync. hw did not sync btc with it. If the chain of this store is the
right one, as after a test network was reset or when the server of the last sync
was wrong, follow it with:
  hw sync --network btc --new-chain
```

Wait for the server to catch up, or correct its address with
[`setconfig --host`](#hw-setconfig), and run `sync` again.
`--new-chain` is for the day the chain of the server is the right one, which
happens on a test network that was reset, on a regtest chain that you started
again, and after a sync with a server that was wrong: one that reported a
chain far ahead of the real one, for instance. It follows the server on the
network that `--network` names, and downloads everything again as `--full`
does. The transactions that the new chain does not have are then shown as dead.

On a terminal, a status line says what `sync` is doing while it works, with a
bar for the steps whose size it knows. The line starts with the network whose
server `sync` is checking. With several wallets in the
database, it names the wallet of each portfolio too. The line goes to stderr
and is gone when `sync` ends, so scripts never see it.

A program that runs `sync` shows no status line, and cannot answer the
question that `sync` asks when the server reports used addresses far past those
of the wallet. With `--json --events`, `sync` writes what it is doing on stderr while it works,
one JSON object a line, and puts its question there. The program answers
with one line on stdin. `--events` goes only with `--json`, and no other
command takes it. See [The events of a sync](scripts.md#the-events-of-a-sync).

> **Good to know**
>
> - **A network without a server is no error.** Each network has
>   [a server of its own](configuration.md#a-server-for-each-network), and has none until you
>   give it one. `sync` names the shown networks without a server in one
>   line, with the command that gives a network its server, and syncs the
>   others.
> - **An address with no haskoin-store behind it is an error.** When the
>   server of a network answers `404 Not Found`, `sync` leaves out that
>   network and says so, with the key to check. That is what a mistyped
>   address looks like, and what the public server answers for a network that
>   it no longer has. To stop asking about that network:
>   `hw setconfig --host NETWORK=offline`.
> - **A store of another network is an error.** A haskoin-store says which
>   network it has. When that is not the network `hw` asks about, `sync`
>   leaves out that network and names both. The addresses of two test
>   networks of a coin look the same, so `hw` would otherwise show the
>   payments of one network as those of the other.
> - **A network whose server is down is an error.** `sync` leaves out that
>   network and says why. It still syncs the other networks, then exits with
>   an error, so that a script can tell.
> - **`sync --network` refuses a hidden network.** Show the network first.
> - **A server that `hw` cannot reach is down for every network it has.** When
>   the connection fails or times out, or its TLS handshake fails, `sync`
>   checks no other network whose address names the same server: the same
>   `http://` or `https://`, the same name and the same port. The other
>   networks there would fail the same way, and a timeout takes 30 seconds
>   each time. `sync` names them as not synced, with that error. A network at
>   another server is still checked. A server that takes the connection and
>   then does not answer in time fails its own network only, and `sync` goes
>   on with the others: a proxy may send each network to a server of its own.
>   When no network is left, `sync` stops with that error.
> - **A server can also fail in the middle of a sync.** `sync` then leaves the
>   portfolio it was working on as it was before, and does not sync the other
>   portfolios of that network. The portfolios synced before stay synced, and
>   so do the other networks. `sync` names the network with the error, as not
>   synced, and exits with an error. Any other error, such as a no to one of
>   its questions, stops `sync`, and nothing is kept.
> - **No server at all is an error too.** When none of the networks has a
>   server, `sync` stops and gives the command that sets one.
> - **A server on another chain is an error.** `sync` leaves out a network
>   whose server does not have the block a hundred below the one the last sync
>   reached. It says so, syncs the other networks, and exits with an error.
>   A server that is behind the wallet by fewer blocks is followed, as a
>   reorganization is.
> - **`--new-chain` needs `--network`.** A new chain is taken on one network
>   at a time. The first sync of a portfolio on a network takes the chain of
>   the server as it is: it has no block to compare with.
> - **The check is against a server that is wrong, not against one that
>   lies.** A server that lies can still say that it has the block. See
>   [Keep your funds safe](keep-your-funds-safe.md#keep-your-funds-safe).
> - **`sync` asks when used addresses reach a thousand addresses past those of
>   the wallet** whether to keep looking, since a server that lies reports them
>   without end. The count is of one chain of an account, and the unused
>   addresses between the used ones count too. Answer yes if
>   the wallet was used that much. A no is for a report you do not believe:
>   `sync` stops, and keeps nothing of what it found. A `sync` that cannot ask
>   stops there.
> - **`sync` sends again what you sent.** When the server does not list a
>   transaction that you sent, `sync` sends it again, since nodes forget
>   unconfirmed transactions. See [`broadcast`](payments.md#hw-broadcast).
> - **A transaction the server does not publish again does not stop `sync`.**
>   The server answered, so what `sync` read from it stands. `sync` names the
>   transaction on every run until you delete it. A server that gives no
>   answer at all is down, and the sync of its network fails, as it does for
>   any other request.
> - **`sync` checks that what it sent again is on the network.** It counts a
>   transaction as sent again only once the server lists it, and waits up to
>   ten seconds for that. A `sync` with a transaction that the network
>   refuses in silence takes that much longer.
> - **`sync` names the contacts that are your own addresses.** When a wallet
>   of the database holds the address of a contact of the
>   [address book](address-book.md), `sync` ends with that contact and the
>   path of its address, each time, until you delete the contact. Its tags
>   still count in `tags` and in the tag filters of `txs` until then.
>   `sync --network` names those of that network only.
> - **`sync` shows no next step when it found nothing new.** The steps after
>   a `sync` are there for what it found: new transactions, a conflict, or a
>   transaction that was not sent again.
> - **A pending transaction in conflict may be in another portfolio.** `sync`
>   and [`pendingtxs`](transactions.md#hw-pendingtxs) both cover every portfolio. So the next
>   steps of `sync` are `pendingtxs`, which shows the transaction wherever it
>   is, and `deletetx`, which frees its coins, with no `switch`.
> - **New transactions may be in another portfolio.** `txs` lists the
>   transactions of the active portfolio only. When `sync` finds new
>   transactions only in other portfolios, its next steps start with the
>   `switch` to them, before `txs`.

[BIP 329]: https://github.com/bitcoin/bips/blob/master/bip-0329.mediawiki
[ledger]: https://ledger-cli.org/
[BIP32]: https://github.com/bitcoin/bips/blob/master/bip-0032.mediawiki
[BIP39]: https://github.com/bitcoin/bips/blob/master/bip-0039.mediawiki
[SLIP39]: https://github.com/satoshilabs/slips/blob/master/slip-0039.md
[BIP44]: https://github.com/bitcoin/bips/blob/master/bip-0044.mediawiki
[BIP 380]: https://github.com/bitcoin/bips/blob/master/bip-0380.mediawiki

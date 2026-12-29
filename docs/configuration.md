# Configuration

This page is part of the [manual of `hw`](README.md).

`hw` keeps everything in the directory `~/.hw`, which the
[setup](#the-setup) creates: the database `portfolios.sqlite`, its
[lock file](command-line.md#one-command-at-a-time) `portfolios.sqlite.lock`, the
settings in `config.toml`, the [backups](the-wallet.md#automatic-backups), the blank
[sheets to print](wallets-and-portfolios.md#hw-mnemonicsheet) of `mnemonic-sheets`, and the
[journal for ledger](the-wallet.md#a-journal-kept-up-to-date) `portfolios.ledger` when you
ask for one. To keep this directory on an encrypted disk or a removable
drive, see [Keep `~/.hw` on another disk](#keep-hw-on-another-disk).

The settings of `config.toml` are:

| Key | Default | What it sets |
|---|---|---|
| `host-btc`, `host-bch` and one such key for each network | `"none"`: hidden | Whether `hw` shows the network, and the [server it asks about it](#a-server-for-each-network): the full address of the haskoin-store of that network, `"local"` for the [indexer](indexer.md#the-indexer) of `hw`, `"offline"` to show the network without a server, or `"none"` to [hide it](wallets-and-portfolios.md#shown-and-hidden-networks). `hw` asks a server only when its key names it. The setup writes the key of each network you choose. |
| `default-network` | `btc` | The network that a command uses when you give no `--network`. It must be a network that `hw` shows: its key `host-` must not be `"none"`. |
| `default-type` | `bip44` | The type of address that a command uses when you give no `--type`: `bip44` or `bip84`. The networks of Bitcoin Cash use `bip44` whatever this key says. |
| `unit` | `btc` | The unit of the amounts when you give no `--unit`: `btc`, `bch`, `bit` or `sat`. `btc` and `bch` both stand for [whole coins](command-line.md#amounts), on every network. |
| `listing-view` | `compact` | The [view of a listing](listings.md#listings) when you give no `--compact`, `--verbose` or `--tabular`: `compact`, `verbose` or `tabular` |
| `listing-reverse` | `false` | Whether a [listing](listings.md#listings) shows its rows in the reverse order on the screen when you give no `--reverse` or `--no-reverse`: `true` or `false`. The reverse order shows the oldest transaction first, for instance. `--json` and `--csv` keep the usual order. |
| `gap` | `20` | How many unused addresses in a row `receive` gives out, and how far past the last used address of each account `sync` looks: a whole number from 1 to 1000. It is also how many pending payments of an account can hold a new change address at once. `sync` asks the server about this many addresses of each account every time, so a larger gap makes every `sync` slower. |
| `parallel-requests` | `1` | How many requests go to a server at once: a whole number from 1 to 100. The public server takes one at a time, so keep it at 1 unless every server is a haskoin-store of your own. |
| `autobackup-database` | `true` | Whether `hw` [copies the database](the-wallet.md#automatic-backups) into `~/.hw/auto-backups` after each command that adds a wallet or a portfolio. The same key covers the backup that `hw` makes there before `deletewallet`, `deleteportfolio` and `restoredatabase`. |
| `autobackup-labels` | `true` | Whether `hw` [copies the labels and the tags](the-wallet.md#automatic-backups) into `~/.hw/auto-backups` after each command that changes them |
| `journal` | `false` | Whether `hw` keeps a [journal of the transactions for ledger](the-wallet.md#a-journal-kept-up-to-date) in `~/.hw/portfolios.ledger`, and writes it again after each command that changes it |
| `journal-accounts` | no tag | A table that gives each tag an [account of the journal for ledger](the-wallet.md#hw-exportjournal), with one line for each tag, as in `rent = "Expenses:Housing:Rent"`. The journal posts a payment that has the tag, or that pays a contact with the tag, to that account instead of `Expenses:Unknown` or `Income:Unknown`. |

[`setconfig`](wallets-and-portfolios.md#hw-setconfig) writes these keys, so that you do not have to
edit the file. Without an option, it asks a question for each key above the
table `journal-accounts`, with the server of each network that `hw` shows,
and writes each answer that the file does not hold yet. Some of the keys also
have an option of
`setconfig`:

- `default-network` and `default-type` say which account of the portfolio a
  command uses when no option says it.
- `unit`, `listing-view` and `listing-reverse` say how the answers look.
- `journal` says whether `hw` keeps a journal for ledger.
- The keys that start with `host-` say which networks `hw` shows, and which
  server it asks about each of them.

`setconfig` is the only command that changes the file.
[`showconfig`](wallets-and-portfolios.md#hw-showconfig) shows these keys, with the server of each
network that `hw` shows. For a key that the file does not set, it shows the
value that `hw` uses. You write the table
`journal-accounts` by hand, as
[The configuration file](#the-configuration-file) explains.

The file does not say which portfolio a command works in. That is the
[active portfolio](wallets-and-portfolios.md#the-active-portfolio): the database keeps it, and
[`switch`](wallets-and-portfolios.md#hw-switch) changes it.

The default network and the default type do not apply everywhere. `sync` and
`recover` cover every network that `hw` shows. The listings `addresses`,
`balances`, `coins` and `txs` show the whole portfolio on the shown networks,
and `pendingtxs` shows every portfolio. A sweep that pays no portfolio has no
default network: give it `--network`.

The networks are `btc`, `bch`, `btctest`, `btctest4`, `btcreg`, `bchtest3`,
`bchtest4` and `bchreg`. `hw` shows those whose key `host-` is set, and not to
`"none"`, in the order above. It runs no command with a file that shows no
network, as an empty file does, or that hides the default network. It says
which line to add, or which key to change:

```console
$ hw portfolios
The configuration file /home/you/.hw/config.toml could not be read, since it
shows no network: no key such as "host-btc" names a server, "local" or
"offline". Add a line for each network you work with, as in:
  host-btc = "offline"
```

```console
$ hw portfolios
The configuration file /home/you/.hw/config.toml could not be read, at line 4:
the key "default-network" names btctest4, which is hidden, since the file has no
key "host-btctest4". Set "host-btctest4" to a server, "local" or "offline", or
set "default-network" to "btc" or "bch"
```

## The setup

The setup is a few questions that create the configuration file: five, and
one more for each network that takes a server. Run `hw`
alone, without a command. It runs the setup when `~/.hw/config.toml` does not
exist. [Set up `hw`](quick-start.md#set-up-hw) shows the first question on the screen.

`hw` needs the configuration file before it runs a command. The file says
which networks `hw` shows, which network and type of address a command
uses when no option says it, and which server `hw` asks about each network.
These are your choices, so `hw` asks for them.
It does not write a file of defaults without telling you.

| Question | Key it sets | What you choose |
|---|---|---|
| Which networks do you work with? | The key `host-` of each network you choose | One network or more, among the eight. `btc` and `bch` start checked. The networks you leave out are hidden: the setup writes no key for them. |
| Which network is the default? | `default-network` | One of the networks you just chose. The default is the first of them. Not asked when you chose one network: that network is the default, and the setup says so. |
| Which type of address is the default? | `default-type` | `bip44` or `bip84`. The default is `bip44`. |
| Should `hw` keep a journal for ledger, the accounting program? | `journal` | `no` or `yes`. The default is `no`. |
| Where does `hw` learn about the chain? | `host-btc`, and the key of each network you chose | `indexer` or `servers`. The default is `indexer`, which writes `local` for each network that the [indexer](indexer.md#the-indexer) runs on. Not asked when the indexer runs on none of the networks you chose. |
| Which server does `hw` ask about `btc`? Then the same for each other network you chose, in their order. Asked after `servers`, and after `indexer` for `btctest` and `bchtest3`. | The key of that network | The address of a haskoin-store, `local`, or `offline` for no server. The default is the public server for `btc`, `bch`, `btctest4` and `bchtest4`, and `offline` for the other networks. `none` is refused here: to hide a network, leave it out of the first question. |

**The fifth question is asked because a server sees your addresses.** `hw`
asks which transactions paid your addresses. So who learns them is your
choice, and `hw` makes none for you: it asks a server about a network only
when the configuration file names that server. The setup proposes first the
indexer that `hw` runs on your computer, which no other server sees. Its
node downloads the whole chain first, which takes hours or days, and needs
room on the drive: the question says how much for the default network. The
setup writes the configuration only, and starts no indexer: an indexer
follows the accounts of your wallets, which you create next. With
`servers`, the setup proposes the public server for each network you chose.
Press Enter to take it, type the address of your own haskoin-store, or type
`offline` for no server, as on a computer that signs offline. The networks
you did not choose are hidden, so `hw` asks nothing about them.
[A server for each network](#a-server-for-each-network) tells the rest.

**On a terminal, each of the first five questions is a menu.** The `>` starts
on the first row, which is the default. These keys work in the menu:

| Key | What it does |
|---|---|
| Up and Down, or `k` and `j` | Move the `>` to another row |
| Space | Check or uncheck the network under the `>`, in the first question |
| Enter | Confirm the networks checked, or pick the row under the `>` |
| Escape, or Ctrl-D | Leave the setup. Nothing is written. |

The first question needs at least one network checked. Once you confirm,
`hw` replaces the menu with your answer, so the screen keeps the five
questions and what you chose. The server of a network is a line to type, on
a terminal too: the address in brackets is the one `hw` proposes, and Enter
alone takes it. Ctrl-D leaves the setup there, as it does in a menu.

**Elsewhere, each question is a line to type.** When the input or the error
output of `hw` is not a terminal, `hw` cannot read single keys. It then asks
for each answer on a line, with the default in brackets:

```console
Networks to show, separated by spaces [btc bch] 
Default network: btc or bch [btc] 
Default type of address: bip44 or bip84 [bip44] 
Keep a journal for ledger: no or yes [no] 
The chain from: indexer or servers [indexer] 
```

With `servers`, a line follows for each network you chose:

```console
Server of btc, local or offline [https://api.haskoin.com/btc/] 
Server of bch, local or offline [https://api.haskoin.com/bch/] 
```

An empty line takes the default. When you chose one network, the line of the
default network is not asked. An answer can be in capitals or in small
letters, and `y` and `n` answer the fourth question too. When `hw` cannot
accept an answer, it asks the question again, three times at most. After the
third answer it cannot accept, the setup stops and says that nothing was
written. [Scripts](scripts.md#scripts) shows how a script answers.

**What the setup writes.** The setup writes `~/.hw/config.toml` with three
keys set, the key of each network you chose, with its server, `local` for the
indexer or `offline`, and every other setting as a comment, as
[The configuration file](#the-configuration-file) explains. It creates
`~/.hw` when needed, and it writes nothing else. If you asked for a journal,
your next command writes it, whatever the command. If you leave the setup, if
its input ends before the last answer, or if it stops after three answers it
cannot accept, it writes nothing and `hw` exits with 1. Before its first
question, the setup checks that it can create `~/.hw` and write the file
there. When it cannot, it says why and asks nothing, as for a home on a disk
mounted read-only:

```console
$ hw
The directory /home/you/.hw could not be created: permission denied
```

**When `hw` cannot reach the file, it does not set itself up again.** The
setup is for a file that does not exist. When `hw` has no permission to open
`~/.hw`, the file may well be there, and so may your wallet. `hw` alone then
asks nothing, and gives the refusal that every command gives:

```console
$ hw
The configuration file /home/you/.hw/config.toml could not be read, since hw has
no permission to open the directory /home/you/.hw
```

`hw` also refuses what has the name of the file and is no file, such as a
directory or a named pipe, and a file that has the name of the directory.

**What the setup says at the end.** The setup prints the path of the file it
wrote and the keys it set, on the standard output. If you asked for a
journal, it says where the journal will be, so that you can include it in a
journal of your own:

```console
journal        : true
host-btc       : local
host-bch       : local
Your next command writes the journal for ledger to /home/you/.hw/portfolios.ledger
```

It then names the commands to run next. They are
[`newportfolio`](wallets-and-portfolios.md#hw-newportfolio), which creates a wallet with a new
mnemonic, and `newportfolio --existing`, which creates the wallet of a
mnemonic you already have. The setup creates no wallet itself. A mnemonic is
a secret to write down with care, and that is a step of its own. For each
network of the indexer, a command follows that starts it, once the wallet
is there:

```console
Then start the indexer of btc, which downloads its chain:
  hw startindexer --network btc
```

When a network you chose ends the setup without a server, the setup gives
one more command to run, which names
[a server for that network](#a-server-for-each-network). That happens when
you answer `offline`, or press Enter for a network that the public server
does not have:

```console
btcreg has no server. To sync it, name its haskoin-store:
  hw setconfig --host btcreg=URL
```

> **Good to know**
>
> - **The setup runs once.** Once the configuration file exists, plain `hw`
>   shows its help. Change an answer with [`setconfig`](wallets-and-portfolios.md#hw-setconfig), or
>   in the file. `hw setconfig` alone asks these questions again, with
>   those of the other settings.
> - **Only plain `hw` starts it.** `hw` refuses a command that you run before
>   the setup, and tells you to run `hw`. The questions never appear in the
>   middle of a command, where they would block a script.
> - **`hw --help` and `hw --version` need no setup.** Neither does the Tab
>   key.
> - **A file you write yourself sets `hw` up too.** `hw` only checks that
>   `~/.hw/config.toml` exists, not that the setup ran. The file must show a
>   network: `hw` refuses an empty file, and says which line to add. The
>   smallest file it takes is the line `host-btc = "offline"`.
> - **A network you did not choose is hidden.** `hw` asks no server about
>   it, and [`recover`](wallets-and-portfolios.md#hw-recover) does not look for funds there. To show it
>   later, give it a server, `local` or `offline` with
>   [`setconfig --host`](wallets-and-portfolios.md#hw-setconfig).
> - **The answers stay on this computer.** They are settings of the
>   configuration file. An offline and an online computer each run their own
>   setup.

## The configuration file

`~/.hw/config.toml` is a [TOML](https://toml.io/) file. Each setting is a line
with a key, an equals sign and a value. A text goes in quotes. A number, `true`
and `false` do not. What follows a `#` is a
comment, which `hw` does not read, so you can note why a setting is what it is:

```toml
# My own server of Bitcoin, on the computer under the desk
host-btc = "http://localhost:3000/"
parallel-requests = 4

gap = 50  # the old wallet gave out many addresses in a row
host-btctest4 = "offline"
```

**The file `hw` writes sets only what you chose.** The [setup](#the-setup)
writes the file with your answers set. The file also describes every
setting in a comment: what the setting is for, the values it takes, its
default, and a line that sets it to that default:

```toml
# The unit of the amounts of a command given no --unit: of the amounts shown,
# and of those typed without a unit. btc and bch both stand for whole coins,
# which show as btc on Bitcoin and as bch on Bitcoin Cash. A bit is 100
# satoshis. hw setconfig --unit sets it.
# Accepted: "btc", "bch", "bit", "sat"
# Default: "btc"
# unit = "btc"
```

Each of your answers is a line below the comment of its key, where
`setconfig` would add it too. To set another key, remove the `#` before the
last line of its comment and change the value. You can also write a line of
your own anywhere above the table at the end of the file.

A setting that the file does not set takes its default. This is why the file
sets only what you chose. When a later version of `hw` changes a default, you
get the new default, unless you chose a value yourself. A file with every
default written as a value would keep the old defaults for ever.

A value that you keep in a question of [`hw setconfig`](wallets-and-portfolios.md#hw-setconfig) is one
that you chose: you saw it and pressed Enter. `setconfig` writes it in the
file, and a later default does not replace it. To follow the defaults of `hw`
for a key again, remove its line.

**The servers are the one setting whose lines are not all defaults.** No
network is shown by default, and none has a server: `hw` asks a server only
when the file names it. The comment of the servers has a line for each
network, and the lines of four networks propose the public server. A proposed
line is a comment, so `hw` does not ask that server. Here the setup wrote the
server of `btc`, and `btctest4` is hidden:

```toml
# Default: none for every network: hw shows no network until a line here names
# one. The lines below are not defaults: those of btc, bch, btctest4 and
# bchtest4 propose the public server, which has these networks. hw asks it
# about a network only once the line of that network has no # before it.
# host-btc = "https://api.haskoin.com/btc/"
host-btc = "https://api.haskoin.com/btc/"
# host-btctest = "none"
# host-btctest4 = "https://api.haskoin.com/btctest4/"
```

To hide a network, put the `#` back before its line, remove the line, or set
the key to `"none"`. The three do the same. To show it and ask no server about
it, set the key to `"offline"`.

**`setconfig` keeps your comments.** It changes the value of a key where it
is, and leaves every other character of the file as it is. For a key that the
file does not set, it adds a line below the comment that describes the key:

```console
$ hw setconfig --unit sat
unit: sat
Written to /home/you/.hw/config.toml
```

```toml
# Accepted: "btc", "bch", "bit", "sat"
# Default: "btc"
# unit = "btc"
unit = "sat"
```

When the file has no such comment, the new line goes at the end of the file.
In a file with a table, it goes above the table, below the last setting
there: a line at the end would belong to the table.

**One setting is a table.** `journal-accounts` gives each of your tags an
account of the [journal for ledger](the-wallet.md#hw-exportjournal). You may have many
tags, so this setting is a table: a header, and a line for each tag. The file
that `hw` writes shows the table last, with its header as a comment. To use
the table, remove the `#` before the header, and write your lines below it:

```toml
[journal-accounts]
rent = "Expenses:Housing:Rent"
salary = "Income:Salary"
```

`hw` reads a line for a tag only under the header. While the header is still
a comment, `hw` ignores the line, and each command tells you what to remove:

```console
$ hw portfolios
The configuration file /home/you/.hw/config.toml has lines under the header
[journal-accounts], which is still a comment, so hw left them aside: rent.
Remove the # before [journal-accounts] to give each tag its account.
...
```

In TOML, every line below a header belongs to its table. So keep the table at
the end of the file. `hw` runs no command when a setting is written below the
header, since it would otherwise read the setting as a tag:

```console
$ hw portfolios
The configuration file /home/you/.hw/config.toml could not be read, at line 9:
the key "journal-accounts" has a line for "unit", which is a setting of hw and
cannot have an account. If you meant the setting, move the line above the header
[journal-accounts]: every line below a header belongs to its table.
```

**The version.** The first setting of the file is `version = 1`. It says which
format the file is in, and `hw` writes it. Leave it as it is. `hw` reads a
file without it as version 1. `hw` runs no command with a file of a higher
version. Such a file is in the format of a later `hw`, and its keys may mean
something else.

**A file `hw` cannot read stops it**, before the command runs. The message
names the file, the line and the values that the key takes:

```console
$ hw portfolios
The configuration file /home/you/.hw/config.toml could not be read, at line 12:
the key "unit" must be a unit: "btc", "bch", "bit", "sat"
```

The message also names the three mistakes most often made in a TOML file: a
text without its quotes, `True` or `False` with a capital, and a text without
its closing quote. `hw` reads a file that an editor started with a byte order
mark, an invisible character that some editors of Windows write first.

A key that `hw` does not know does not stop it. `hw` ignores the key and
warns about it on each command. Such a key is most often mistyped. Without
the warning, the setting you meant would keep its default and you would not
know:

```console
$ hw portfolios
The configuration file /home/you/.hw/config.toml has keys hw does not know, left
aside: gaps
```

> **Good to know**
>
> - **A text needs its quotes.** `unit = sat` is not TOML, and `hw` says so,
>   with the line and the column. Write `unit = "sat"`.
> - **No other setting is in a table.** A line such as `[backups]` starts a
>   table in TOML, and every key below it belongs to the table. `hw` reads the
>   table `journal-accounts` and no other. It warns about another table as it
>   does about a key it does not know. `setconfig` still works in a file
>   with a table: it adds a new key above the first table, never below it.
> - **A tag with the name of a setting cannot have an account.** `hw` refuses
>   a line `gap = ...` in the table `journal-accounts`. Such a line is most
>   often the setting, written below the header by mistake.
> - **The pager is not a setting.** `HW_PAGER` or `PAGER` name it in the
>   environment, for a listing and for a help, as [Listings](listings.md#listings)
>   explains.

## A server for each network

`hw` asks a haskoin-store server about the chain: which transactions paid
your addresses, and which fee rates the recent blocks paid. It also sends
your transactions through that server. A haskoin-store has the chain of one
network. So each network has a key of its own in the configuration file, with
the address of the haskoin-store of that network: `host-btc`, `host-bch`,
`host-btctest`, `host-btctest4`, `host-btcreg`, `host-bchtest3`,
`host-bchtest4` and `host-bchreg`. The same key says whether `hw`
[shows the network](wallets-and-portfolios.md#shown-and-hidden-networks), so
one setting covers both.

**A network has no server until you give it one.** A server sees the
addresses that `hw` asks it about. So `hw` asks a server about a network only
when the key of that network names it. A network whose key is not in the
file is hidden, and `hw` asks nothing about it. `hw` falls back on no server
of its own choice. To stop asking a server about a network, set its key to
`offline`, which keeps the network shown, or to `none`, which hides it.

The public server has four of the eight networks, at these addresses:

| Network | Key | Address of the public server |
|---|---|---|
| `btc` | `host-btc` | `https://api.haskoin.com/btc/` |
| `bch` | `host-bch` | `https://api.haskoin.com/bch/` |
| `btctest4` | `host-btctest4` | `https://api.haskoin.com/btctest4/` |
| `bchtest4` | `host-bchtest4` | `https://api.haskoin.com/bchtest4/` |

It does not have `btctest` and `bchtest3`, and it has no regtest chain, which
is a chain of your own. `hw` proposes the public server in two places, and
uses it in neither without your word:

- The [setup](#the-setup) asks for the server of each network that you
  choose. Enter takes the public server, and the setup writes its address in
  the file.
- [The configuration file](#the-configuration-file) that `hw` writes has a
  line for each of these four keys, as a comment. `hw` asks the public
  server about a network once you remove the `#` before its line.

The public server is a private project. Nothing guarantees that it stays up,
or that it keeps a test network. To depend on no one, run a haskoin-store of
your own and give `hw` its address.

`hw` asks the address as it is, and adds nothing to it. So the address is the
one where the haskoin-store answers. A haskoin-store that runs on the same
computer answers at an address such as `http://localhost:3000/`. The public
server has each of its stores under the name of the network, so that name is
part of the address there. A slash at the end changes nothing.

An address holds no user and no password, as in
`http://alice:secret@localhost:3000/`: a haskoin-store asks for none, and
`hw` sends none. `hw` refuses such an address, so that no message shows a
password that it does not use. It also refuses an address with a space, a
tab or a line break, which no address of a server has. The refusal comes at
once: at the line of the file, after `--host`, or in the setup.

[`setconfig --host`](wallets-and-portfolios.md#hw-setconfig) sets the server of a network, by the name
of the network, an equals sign and the address. A hidden network is then
shown. Without options, `setconfig` asks for the server of each network that
`hw` shows.
[`showconfig --host`](wallets-and-portfolios.md#hw-showconfig) shows them:

```console
$ hw setconfig --host btcreg=http://localhost:3000/
host-btcreg: http://localhost:3000/
Written to /home/you/.hw/config.toml
```

**The indexer of `hw`.** The word `local` in place of the address names the
[indexer](indexer.md#the-indexer) that `hw` runs on this computer. `hw` asks
it at `http://127.0.0.1:3100/` for `btc`, at a port of its own for each
network. The indexer does not run on `btctest` and `bchtest3`, so `hw`
refuses `local` for these two:

```console
$ hw setconfig --host btc=local
host-btc: local
Written to /home/you/.hw/config.toml
```

**A network without a server.** The word `offline` in place of the address
shows a network and asks no server about it: `hw setconfig --host
bch=offline`. That is the setting of a computer that signs offline: it shows
its networks, and asks nothing. [`sync`](wallets-and-portfolios.md#hw-sync) and
[`recover`](wallets-and-portfolios.md#hw-recover) leave a network without a server alone. They name
it in one line, with no error, and work on the others. A command that needs
the chain of that one network is refused, and says how to give the network a
server:

```console
$ hw fees --network btcreg
Error: The network btcreg has no server to ask about its chain. To set one, give
the address of a haskoin-store of btcreg:
  hw setconfig --host btcreg=URL
```

**An address checked before `hw` trusts it.** A command that needs a server
first asks it whether it is healthy, once, before any other question. Only
`sync` may ask again, which this section explains further down. So no
command reads a balance, a fee rate or a block from a server that fails the
check. A haskoin-store names its network in that answer, and `hw` refuses one
that has another network. The addresses of
`btctest` and `btctest4` look the same, so a store of the wrong one would
show the payments of one network as those of the other:

```console
$ hw sync
btctest  not synced: The store at http://localhost:3000/ serves "btctest4", not
btctest. Check the key host-btctest of the configuration file
```

An address with no haskoin-store behind it answers `404 Not Found`. That is
what a mistyped address looks like, and what the public server answers for a
network that it no longer has:

```console
$ hw sync
btctest4  not synced: There is no haskoin-store at
https://api.haskoin.com/btctest4/: the server answered its health check with 404
Not Found. Check the key host-btctest4 of the configuration file. To leave
btctest4 without a server:
  hw setconfig --host btctest4=offline
```

Both are failures of that network alone: `sync` still syncs the others, and
exits with an error. A command on that one network, such as `fees` or a
payment that reads a fee rate, stops with the same sentence. A
[hidden network](wallets-and-portfolios.md#shown-and-hidden-networks) has no such failure: `hw` asks
no server about it.

**What a server answers.** `hw` talks to a server in JSON. It needs
Haskoin Store 4, and supports no older server.

When the server answers with an error, `hw` shows the error and names the
server. `hw` shows an error that it does not know with its name and its
message. A newer haskoin-store may answer with such an error. So does the
public server, for a network whose server is down:

```console
The store at https://api.haskoin.com/btc/ answered with an error: StringError
"Bad Gateway"
```

The words of an error are those of the server, or of a node of the network
that refused a transaction, which the server passes on. `hw` shows them
between double quotes, with their control characters and line breaks written
out, such as `\n`, and shows at most 300 columns of them as written, with the
count of the characters left out. So the server cannot write a line that reads
as a line of `hw`, such as `Sent, txid`, and a long answer cannot push the
error off the screen. The same holds for each word of a server that `hw`
repeats: the network that it says it serves, the address it sends `hw` to, and
its words about its health.

`sync` and `recover` skip a network whose server says it is not healthy, and
any other command that needs that server stops. `hw` then says what the
server reports
as wrong, so that you can tell a server that is catching up from one that
lost its node:

```console
The store at http://localhost:3000/ says it is not healthy: its node does not
answer, and its index is 6 blocks behind the chain it knows
```

A server that was just installed says `it is building its database`, or `its
node is still downloading the chain`: that takes hours. One that has just
started says `it is starting`, or `it is checking its chain against its
node, as after each start`: that takes a moment. A newer server may fail a
check that `hw` does not know. `hw` then gives the words of the server,
after `In its words:`. A server may report several checks of one kind: `hw`
gives the reasons of the first one that fails.

A server also says it is not healthy when its last block is older than the
age it allows. A test network can stay quiet for hours. The message then
gives both ages, as in `its last block is 5 hours old, and it allows 4
hours`. To allow more, the operator of the server raises its
`--block-timeout`. What a server says of its unconfirmed transactions does
not make it unhealthy: a server that has every block answers rightly.

`hw` still waits for one state of a healthy server. A server that has just
started, may have missed transactions of its node, or has followed a
reorganisation of the chain, reads them again from its node. Until it has
them all, it may show fewer than its node has, and a payment of the wallet
that is not confirmed yet would look gone. `sync` and `recover` skip its
network then, as for a server that is not healthy, and any other command
that needs the server stops. Each says why:

```console
The store at http://localhost:3000/ is still loading its unconfirmed
transactions. Try again in a few minutes
```

This lasts some seconds most of the time. `hw` does not wait for a server
that could not take in one of the transactions of its node: such a server
says that its unconfirmed transactions are not synced until the next block,
but it has every other one.

A server may say that it is still loading up to one second late. In the
second after a reorganisation or a start, it can report that it has every
unconfirmed transaction while some are missing. `sync` would take a missing
transaction for one that left the network. It would show a payment as dead,
and the coins that the payment spends as unspent again, until the next
`sync`.

So `sync` reads such a transaction again before it marks it as dead, or makes a
payment of the wallet pending again. It asks the server for its health before
and after that reading, and leaves a little over one second on each side of
it, so that each report covers what `sync` read. In its health report, the
server also gives a word that changes whenever it may have lost unconfirmed
transactions. `sync` skips the network, with a message that says why, when:

- one of the two reports says that the server is still loading its
  unconfirmed transactions, or that it is not healthy;
- the word is not the same in the two reports;
- the server has the transaction at the second reading;
- the server gives no word, as one of an older version, or a new one that has
  not had an unconfirmed transaction yet. `hw` then cannot tell whether a
  transaction is gone.

It keeps nothing of what it read there for that portfolio, which stays as it
was: run `sync` again later. The sync that follows a payment and the syncs of
`recover` do the same. The indexer that `hw` can use is a single server and has
no such word: `sync` asks it for the two reports alone.

This takes a little over two seconds more for each portfolio that has a
transaction gone. A `sync` that finds none gone asks once, and does not wait.
Every other command asks once too. A transaction that such a command does not
see is one that the wallet does not have yet, and the next `sync` brings it.

`hw` reads this state from the health report of the server. A server of
another version may report it in a way that this `hw` cannot read. `hw`
cannot tell then whether the server has every unconfirmed transaction, so it
refuses the server:

```console
hw cannot read what the store at http://localhost:3000/ (Haskoin Store "3.0.0")
says of its unconfirmed transactions. This hw and that store do not go together:
one of them needs an upgrade
```

A healthy server may still not have the chain that the wallet synced with:
after you change the server of a network, for example, or when a server
starts again with an empty index. [`sync`](wallets-and-portfolios.md#hw-sync) refuses such a server,
and says how to follow it when its chain is the right one.

`hw` asks the address that the configuration names, and no other. A server
that moved may answer with a redirect, to an address in `https://` for
example. `hw` does not follow it, and names the address:

```console
The store at http://store.example/ sent hw to "https://store.example/" (HTTP
301). hw follows no redirect: if the store is there, give that address in the
configuration
```

Some answers are not an error of haskoin-store at all, such as the error page
of a proxy. `hw` shows such an answer with its HTTP status only:

```console
The store at http://localhost:3000/ answered with an error hw could not read:
HTTP 502. The server behind this address is down or too busy: try again later.
```

A proxy answers `502`, `503` or `504` when the server behind it is down, too
busy or too slow, and `429` when it limits the requests. For these four, `hw`
adds that you can only wait and try again. `hw` does not show the page that
came with the status, which is written for a browser. An answer that is not
HTTP at all, from another kind of server at that address, gets `gave an
answer hw could not read: it does not follow HTTP`, with the name of the
failure and no word of the answer.

When `hw` cannot reach a server at all, it says why: the connection failed
or timed out, or the server closed it. An address that starts with `https://`
for a server that takes plain HTTP fails in its TLS handshake, and the message
says so:

```console
The store at https://localhost:3000/ could not be reached: its TLS handshake
failed (record exceeding maximum size). A server that takes plain HTTP fails
this way when its address starts with https://
```

## Keep `~/.hw` on another disk

To keep the wallet on an encrypted disk or a removable drive, put the
directory `~/.hw` there, and leave a link to it in its place. `hw` works
through the link, so the database, the settings and the backups all go to that
disk.

Move the directory while no `hw` command runs:

```console
mv ~/.hw /media/you/vault/hw
ln -s /media/you/vault/hw ~/.hw
```

Before the [setup](#the-setup), create the directory yourself instead, then
run `hw`:

```console
mkdir -m 700 /media/you/vault/hw
ln -s /media/you/vault/hw ~/.hw
```

`hw` has no option for another directory, and no key of the configuration names
another database. Everything stays in one directory, so the backups are always
next to the database. A link moves it all at once.

> **Good to know**
>
> - **Make the directory yours alone to enter.** `hw` makes `~/.hw` private
>   when it creates it. It does not change the permissions of a directory
>   that exists already, and that includes a directory that a link leads to.
>   `mkdir -m 700` creates a private directory, and `chmod 700` makes private
>   a directory you made before. While other users of the computer can open
>   the directory, `hw` warns before every command, with the command that
>   makes it private:
>
>   ```console
>   Other users of this computer can open the directory /home/you/.hw (mode 755),
>   where hw keeps every address and balance of your portfolios. Make it yours alone
>   with this command:
>     chmod 700 /home/you/.hw
>   ```
> - **Link the whole directory rather than the database alone.** `hw` also
>   works with a link at `~/.hw/portfolios.sqlite`. The files that belong to
>   the database are then next to the file that the link leads to: its
>   [lock file](command-line.md#one-command-at-a-time), and the directory
>   [`broken-databases`](the-wallet.md#a-damaged-database). Everything
>   else, such as the settings and the backups, stays in `~/.hw`, on the disk
>   of the computer.
> - **Link to a directory on the disk, not to the disk itself.** A disk that
>   is not mounted often leaves an empty directory where it mounts. With a
>   link to that directory, `hw` would find no configuration file, and say
>   that it is not set up. A setup run at that moment would start a new,
>   empty wallet on the disk of the computer. A directory on the disk does
>   not exist until the disk is mounted. Every command then stops, the setup
>   too:
>
>   ```console
>   $ hw portfolios
>   The directory /home/you/.hw links to /media/you/vault/hw, which does not exist. If it is on a drive, mount the drive and try again.
>   ```
>
>   A link at `~/.hw/config.toml` alone is refused the same way, with
>   `The configuration file /home/you/.hw/config.toml links to ...`.
>   So is a link at the database, `~/.hw/portfolios.sqlite`, with
>   `The database /home/you/.hw/portfolios.sqlite links to ...`. `hw` does
>   not create the file the link names: it would start a new, empty wallet
>   there. When a link leads to a second link, the refusal names the path
>   at the end of the chain. When `hw` cannot follow a link for another
>   reason, as when it leads into a directory that you may not enter, or to
>   itself, the refusal ends with `which could not be read:` and the reason
>   of the system.

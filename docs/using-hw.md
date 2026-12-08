# Using `hw`

This page is part of the [manual of `hw`](README.md).

## Getting help

`hw --help` lists the commands, and `hw COMMAND --help` explains one. Once
`hw` is [set up](quick-start.md#set-up-hw), `hw` alone lists the commands too, as
`hw --help` does. `hw --version` shows the version of `hw` and of its
database format. It goes alone: with a command, before it or after it, `hw`
refuses it, and says so. A word that names no command is refused with `--help`
too, as without it.

**A command line that `hw` cannot read.** `hw` then says why, shows the usage
line of the command, and exits with 1. It says which word is not a command or
not an option, which option was given twice, and which two options cannot go
together. For a mistyped command or option, it offers the closest ones: first
those that the word shortens, then those that differ by a letter or two.

```console
$ hw delcontact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
Error: "delcontact" is not a command of hw

Did you mean one of these?
    deletecontact
    newcontact

Usage: hw COMMAND [-u|--unit UNIT] [-j|--json] [--no-pager]
       hw COMMAND --help
       hw --version

Type hw --help for the list of commands.
$ hw sync --ful
Error: --ful is not an option of hw sync

Did you mean this?
    --full

Usage: hw sync [-n|--network NETWORK] [--full] [--new-chain]

Type hw sync --help for the help of sync.
$ hw txs --verbose --tabular
Error: --verbose and --tabular cannot go together

Usage: hw txs [-n|--network NETWORK] [--tag TAG]... [--address-tag TAG]...
              [--untagged]
              [--compact | (-v|--verbose) | --tabular | --csv FILENAME]
              [--after TXID] [--max INT] [--reverse | --no-reverse]

Type hw txs --help for the help of txs.
```

An option of a command goes after the command: `hw sync --full`, not
`hw --full sync`. A value of several words goes between quotes, or `hw` reads
each word as an argument.

Two colours in the list name the commands that ask for a mnemonic or private
keys:

- The commands in magenta need no server. Run them on an offline computer if
  you can.
- The commands in yellow need the server, so they run on an online computer,
  and the secret is typed there: [`recover`](wallets-and-portfolios.md#hw-recover), [`send`](payments.md#hw-send),
  [`sendall`](payments.md#hw-sendall) and [`sweep`](sweeps.md#hw-sweep). Their sections say how to
  keep the secret offline.

When the help is not shown on a terminal, or with `NO_COLOR` set, the first
are marked `!` and the second `!!` instead. The help of each of these
commands says the same under its first line.
[`preparesweep`](sweeps.md#hw-preparesweep) has no mark, since it asks for private keys
only with `--key-file`. It then reads them on an online computer, and its
section says how to keep them offline.

The help of `hw` starts with its logo. It is the name `hw` as a computer stores
it: the byte of `h` is `0x68` and the byte of `w` is `0x77`. Each letter is a
row of eight squares, a square for each bit. On a terminal the squares are
cyan, strong for a set bit and faint for a clear one. When the help is not
shown on a terminal, or with `NO_COLOR` set, a clear bit is a low line instead:

```console
$ NO_COLOR=1 hw --help

▁ ▄ ▄ ▁ ▄ ▁ ▁ ▁
▁ ▄ ▄ ▄ ▁ ▄ ▄ ▄  hw

hw is a BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash. It stores public
keys only. The commands marked ! ask for a mnemonic or private keys. Run them on
an offline computer if you can. The commands marked !! ask for them too, and
need the server, so they run on an online computer. Their help says how to keep
the secret offline.
...
```

The help of a command has no logo. It starts with what the command does.

On a terminal, a help goes through `less`, as a [listing](#listings) does. A
long help, such as that of `preparetx`, then starts at its first line. The
arrow keys scroll it, `/` searches it and `q` quits it. `less` shows a help
that fits on the screen as it is. The same applies to the help that `hw` shows
when you type a command without its arguments. `--no-pager` prints a help as it
is. The environment variable `HW_PAGER` or `PAGER` names another pager, for a
help and for a listing. The sentences of a help wrap at the width of the
terminal, and at 80 columns on a wider one. On a terminal narrower than 60
columns, the help of an option is below the option, and not beside it. A help
that is piped or written to a file goes through no pager.

## Options of every command

These options work with every command, before or after it:

| Option | What it does |
|---|---|
| `--unit UNIT` | Sets the unit of the amounts shown, and of the amounts typed without a unit: `btc`, `bch`, `bit` or `sat`. `btc` and `bch` both stand for whole coins, which show as `btc` on Bitcoin and as `bch` on Bitcoin Cash. A command that reads amounts refuses the one of the other chain. See [Amounts](#amounts). A bit is 100 satoshis. Without it, the unit is the one that the key `unit` of the [configuration](configuration.md#configuration) names, or `btc`. [`setconfig --unit`](wallets-and-portfolios.md#hw-setconfig) sets that key. In [`hw showconfig --unit`](wallets-and-portfolios.md#hw-showconfig), the option takes no value and shows that key. |
| `--json` | Prints the answer as JSON. Questions and warnings go to stderr. |
| `--no-pager` | Prints a listing, a help, or a transaction shown before a question, as it is, through no pager. |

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
| Active portfolio | The portfolio the commands work in. The first portfolio created becomes active, and only [`switch`](wallets-and-portfolios.md#hw-switch) changes it. |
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
[`portfolios`](wallets-and-portfolios.md#hw-portfolios) shows it after the name of the wallet.

### The active portfolio

The database keeps one portfolio as the active one. Most commands work in it.
`receive` gives out its addresses, `txs` lists its transactions, and
`send` and `preparetx` pay from it. None of them takes an option to name
another portfolio.

The first portfolio created in a database becomes the active one, whether
`newportfolio`, `recover` or `importwallet` creates it. A command that creates
several makes the first one active: `portfolio0` of a new wallet, or else the
lowest index it creates. A portfolio that you create later does not become
active. The answer of the command then says which portfolio is still active,
and gives the `switch` command that makes the new one active. After the first
portfolio, only [`switch`](wallets-and-portfolios.md#hw-switch) changes the active portfolio:

```console
hw switch 1                                 # portfolio1 of the same wallet
hw switch --wallet 1                        # portfolio0 of wallet1, another mnemonic
```

The portfolio stays active for every command until the next `switch`.
[`portfolios`](wallets-and-portfolios.md#hw-portfolios) marks it with a `*`:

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

[`showconfig --portfolio`](wallets-and-portfolios.md#hw-showconfig) names it alone:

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
that create a portfolio. A script that needs a given portfolio runs `switch`
before its commands, and that portfolio stays active after the script ends.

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

[`setconfig`](wallets-and-portfolios.md#hw-setconfig) writes the defaults to the configuration file,
so that you do not have to edit it:

```console
hw setconfig --type bip84                  # native SegWit addresses from now on
hw setconfig --network bch                 # work on Bitcoin Cash
```

[`showconfig`](wallets-and-portfolios.md#hw-showconfig) shows them, as in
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

A hidden network is not disabled. `hw` still keeps it up to date when it has
a [server](configuration.md#a-server-for-each-network):

| What `hw` does | On a shown network | On a hidden network |
|---|---|---|
| `sync` and `recover` work on it, when it has a server | Yes | Yes |
| The status line of `sync` and `recover` names it | Yes | Yes |
| The answers of the commands show it | Yes | No |
| `--network` can name it | Yes | No |

`sync` updates a hidden network that has a server with the others, and
`recover` still finds a portfolio that was paid on it. So that network is
ready the day you show it, with nothing to catch up on. A network has a
server only when you gave it one. The setup asks for the servers of the
networks you choose there, so a network that was hidden from the start has
none: `hw` asks no server about it, and does not look for funds on it. A
network that you hide later keeps its server. The status line names every
network that `hw` works on,
since it tells what you are waiting for. Everything else leaves the hidden
networks out. A listing has no section for them, `portfolios` has no line for
them, and `sync` and `recover` do not say what they synced or found there,
not even that their server is down. The JSON answers, the CSV files, the
spreadsheet of `exportsheet`, the journal of `exportjournal`, the reports of
`report` and [tab completion](shell-completion.md#shell-completion) leave them out too.

`hw` still does not say that a portfolio is unused when it is used on a
hidden network. [`portfolios`](wallets-and-portfolios.md#hw-portfolios) writes
`nothing on the shown networks` for a portfolio that has addresses or coins
on hidden networks only, and `no addresses yet` for a portfolio that has none
at all. [`recover`](wallets-and-portfolios.md#hw-recover) runs once, and its answer is where you learn
what a mnemonic holds. So it names the hidden networks that each portfolio is
used on, and gives the command that shows them. It can name only a hidden
network that has a server.

[`setconfig`](wallets-and-portfolios.md#hw-setconfig) shows and hides networks, so that you do not
have to edit the configuration file:

```console
hw setconfig --show-network btctest4       # show a hidden network
hw setconfig --hide-network bch            # hide a network
```

`hw` refuses a command that names a hidden network. The error says which
networks `hw` shows, and gives the command that shows the hidden one too:

```console
$ hw receive --network btctest4
Error: The network btctest4 is hidden. hw shows btc and bch. To show btctest4
too, run: hw setconfig --show-network btctest4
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
btctest4, which are hidden. To show one of them, run for instance: hw setconfig
--show-network btctest
```

**The default network is always shown.** A command works on the default
network when you give no `--network`, so `hw` must show it. `setconfig`
refuses to hide it, and refuses a hidden network as the default. One command
can make both changes:

```console
hw setconfig --show-network btctest4 --network btctest4    # show it, and make it the default
hw setconfig --hide-network btc --network bch              # hide the default, and name another
```

**Show one test network, not all of them.** The test networks
[share their keys](#what-a-portfolio-holds), so an address of `btctest4` is
also one of `btctest`. With both shown, a command given such an address may
ask for `--network`. With `btctest4` shown alone, it never asks.

**Why the file lists the networks to show.** It could list the networks to
hide instead. A list of shown networks says what you see, in one place. With
such a list, a network that a later version of `hw` adds also stays hidden
until you ask for it.

Hiding a network deletes nothing. Its addresses, coins, transactions and
labels stay in the database, and [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) and
[`backup`](the-wallet.md#hw-backup) still write them. A hidden network still counts for
[`deleteportfolio`](wallets-and-portfolios.md#hw-deleteportfolio), which refuses to delete a portfolio
that was used on any network.

### What each command takes

Not every command works in the active portfolio. A command about the whole
wallet, such as `sync`, covers every portfolio. A command that is given a
transaction, a coin or an address finds the portfolio that it belongs to, so
it needs no `switch`.

| Commands | Where they work |
|---|---|
| `receive`, and `show` with a path or with no argument | On one account of the active portfolio. `--network` and `--type` pick it, each with its default. |
| `send`, `sendall`, `preparetx`, `preparesendall` | They spend the coins of the active portfolio on one network, of both types together. `--coin-type` narrows them down to one type. The coins and addresses that `--coin` and `--spend-from` name must be in the active portfolio. `--spend-from-tag` spends the coins at the addresses of the active portfolio that have the [tag](#tags-on-addresses-and-transactions). |
| `addresses`, `balances`, `coins`, `txs` | They list the whole active portfolio, in a section for each [shown network](#shown-and-hidden-networks). `--network` and `--type` show one network or one type only. `txs` takes no `--type`. `--tag` lists only the rows that have a [tag](#tags-on-addresses-and-transactions), and `--untagged` only the rows that have none. |
| `checkmnemonic`, `label portfolio`, and `label`, `tag`, `untag` and `signmsg` with a path | On the active portfolio. `label wallet DESCRIPTION` describes its wallet. |
| `portfolios`, `pendingtxs`, `sync`, `exportsheet`, `exportjournal`, `report` | They cover every portfolio of every wallet. `--network` narrows `pendingtxs` and `sync` down to one network. `--wallet` and `--portfolio` narrow `report` down to one wallet or to one portfolio, as they narrow `exportwallet`. `sync` works on the hidden networks too, and the five others leave them out. |
| `tags`, `renametag`, `deletetag`, and `tag` with a tag alone | They work on the whole database. A [tag](#tags-on-addresses-and-transactions) is the same in every portfolio of every wallet, with one colour. |
| `newcontact`, `contacts`, `deletecontact`, and `label`, `tag`, `untag` and `show` with the address of a contact | They work on the [address book](#the-address-book), which belongs to the whole database and not to a portfolio. `--network` picks the network of a contact whose address is valid on several networks. |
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
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0
  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00040000 btc  bip44/0/0 of portfolio1
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00009000 btc  bip44/1/0

14 Nov 2023 23:13  Incoming     +0.00040000 btc  2 confirmations
  Portfolio: portfolio1, not the active portfolio0
  ...
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0
  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00040000 btc  bip44/0/0 of portfolio1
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
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0
  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00040000 btc  bip44/0/0 of portfolio1
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00009000 btc  bip44/1/0 of portfolio0

14 Nov 2023 23:13  Incoming     +0.00040000 btc  2 confirmations
  Portfolio: portfolio1
  ...
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0
  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00040000 btc  bip44/0/0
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
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0 of wallet0
  To       : 1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2  0.00040000 btc  bip44/0/0 of portfolio0 of wallet1
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00009000 btc  bip44/1/0 of portfolio0 of wallet0

14 Nov 2023 23:13  Incoming     +0.00040000 btc  2 confirmations
  Portfolio: portfolio0 of wallet1
  ...
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0 of wallet0
  To       : 1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2  0.00040000 btc  bip44/0/0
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
>   [tag](#tags-on-addresses-and-transactions) may be on addresses of several
>   portfolios. `--spend-from-tag` spends the coins at those of the active
>   portfolio, and leaves the others alone.
> - **A sweep that pays no portfolio needs `--network`.** The default network
>   does not apply to it. See [`preparesweep`](sweeps.md#hw-preparesweep).

## Amounts

**An amount without a unit is in whole coins**, unless `--unit` or the
configuration names another unit. `ADDRESS:1000` asks for 1000 BTC, not 1000
satoshis. Write the unit, as in `ADDRESS:1000sat`, or give `--unit sat`. When
the coins do not cover a payment, the refusal says what the payment sends, as
in `the payment sends 1000.00000000 btc`.

**The whole coin has the name of its chain.** It is `btc` on Bitcoin and `bch`
on Bitcoin Cash, on their test networks too. `hw` shows an amount of Bitcoin
Cash in `bch`, never in `btc`. Bits and satoshis have the same names on both
chains.

An amount can end with `btc` or `bch`, `bit`, `bits`, `sat` or `sats`. Whole
coins take up to 8 decimals, bits up to 2, and satoshis none.
`ADDRESS:0.00001`, `ADDRESS:10bits` and `ADDRESS:1000sat` pay the same.

**`hw` refuses an amount in the coin of the other chain.** A legacy address is
valid on Bitcoin and on Bitcoin Cash, so the address does not always tell which
coin you mean to pay. The unit does:

```console
$ hw preparetx 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0002bch --fee-rate 10
Error: The amount 0.0002bch is in bch, the unit of Bitcoin Cash, and the network
is btc: give it in btc, bit or sat
```

The commands that read amounts refuse `--unit` the same way: `preparetx`,
`send`, `preparesendall`, `sendall`, `preparesweep` and `sweep`. With
`--unit bch`, they work on a network of Bitcoin Cash only, and with
`--unit btc` on a network of Bitcoin only:

```console
$ hw preparetx 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0002 --fee-rate 10 --unit bch
Error: The unit bch, given with --unit, is the unit of Bitcoin Cash, and the
network is btc: give --unit btc, bit or sat
```

The other commands only show amounts. They take `--unit btc` and `--unit bch`
alike, for whole coins, and each network shows its own name. So
`hw portfolios --unit btc` still shows what a portfolio holds on Bitcoin Cash
in `bch`.

If you count in satoshis or in bits, make it your unit with
[`setconfig`](wallets-and-portfolios.md#hw-setconfig), as in `hw setconfig --unit sat`. It writes the
key `unit` of the [configuration](configuration.md#configuration). Amounts are then shown in
that unit. An amount typed without a unit is read in it too. The key is one
for every network. `btc` and `bch` both stand for whole coins there, so a
wallet with both chains pays on each with the same file, and the key is never
refused for the network of a payment. A script should
give `--unit`, or write the unit after each amount, so that the configuration
cannot change what it pays. JSON answers give every amount in satoshis,
whatever the unit.
The PDF files of [`report`](the-wallet.md#hw-report) give every amount in coins with
eight decimals, since they go to people who count in no other unit.

## Listings

Six commands list what the wallet holds: `portfolios`, `addresses`, `balances`,
`coins`, `txs` and `pendingtxs`. [`contacts`](address-book.md#hw-contacts) lists the
[address book](#the-address-book) the same way, with the same views and
options. This section explains what the listings share: their views, their
sections, the pager, the paths of addresses, the tags, the order of the rows,
the pages for scripts and the CSV files. The section of each command says what
its views show.

**Views.** A listing has three views. By default, it shows each element in a
few lines. This is the compact view. `--verbose` shows every detail of each
element. `--tabular` shows each element on one row of a table.

If you always want the same view, make it the default with
[`setconfig`](wallets-and-portfolios.md#hw-setconfig), as in `hw setconfig --tabular`. It writes the
key `listing-view` of the [configuration](configuration.md#configuration). `--compact` then
brings back the compact view for one listing, and `hw setconfig --compact`
brings it back for good. The key changes only what the screen shows. `--json`
and `--csv` write the same thing with or without it. A command that shows one
element only, such as `lockcoin`, keeps its own view.

**Sections.** `addresses`, `balances`, `coins` and `txs` list the whole active
portfolio, so their rows come in sections. There is a section for each
[shown network](#shown-and-hidden-networks), and `addresses` also has one for
each type of address on a network. A title line above each section names the
portfolio, the network and the type of its rows:

```console
$ hw addresses
portfolio0  btc  bip44

bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"
  unused

portfolio0  btc  bip84

bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc  "Savings plan"
  unused

portfolio0  bch  bip44

bip44/0/0  bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u
  unused
```

`hw` leaves out a section that has no rows. `--network` and `--type` limit a
listing to one network or to one type. A section always has its title, in a
listing of one section too: the title names the portfolio, which the command
line never does. The title of `balances` also gives the total of the network.

**The pager.** On a terminal, `hw` shows a listing such as `hw txs` through the
pager `less`. The arrow keys scroll the listing, `/` searches it and `q` quits
it. `less` prints a listing that fits on the screen as it is, and ends by
itself. To use another pager, name it in the environment variable `HW_PAGER` or
`PAGER`. `hw` starts that pager for every listing, a short one too, and what
the pager does with a short listing is up to it. `hw` reads `HW_PAGER` first,
so that variable names a pager for `hw` alone. An empty value, or `cat`, turns
the pager off, as `--no-pager` does for one command. The
[configuration file](configuration.md#the-configuration-file) has no setting for the pager.

The pager wraps the lines of the compact and the verbose views, as the
terminal does without a pager. `hw` lays these views out for the width of the
screen, as the next paragraph says, so the only line that wraps holds one long
part, such as a transaction id on a narrow screen. A table is different. The
pager does not wrap its rows, so that its columns stay lined up. It cuts a row
wider than the screen at the edge of the screen, and marks the cut with a `>`.
The right and left arrow keys scroll to the rest of the row. `less` then stays
open even for a short table, so that you can scroll.

**A transaction before a question.** `send`, `sendall`, `signtx`, `broadcast`,
`sweep` and `signsweep` show the transaction before they ask for the mnemonic,
for private keys or for a yes. A payment that spends many coins is taller than
the terminal. Its first lines, with the amount and the fee, would be gone from
the screen when the question comes. So, when you answer at the keyboard, a
transaction that is taller than the terminal goes through the pager too. It
opens at its first line, and the question comes once you quit the pager with
`q`. A transaction that fits on the terminal is printed as it is, and no pager
starts. `--no-pager` prints every transaction as it is, and so does a command
whose answers come from a pipe or a file. `hw` runs `less` in its secure mode
here (`LESSSECURE`). A key pressed too early, as when you paste a mnemonic
while the pager is still open, then cannot run a command, open an editor or
write a file. The same rule applies to everything else that a command shows
before a question, such as the coins that `bumpfee` offers to add.

**The width of the screen.** On a terminal, `hw` lays out what it prints for
the width of the terminal, which it reads when the command starts. A view
that fits is as the examples of this document show it. On a narrower
terminal, a line breaks between two of its parts, and the part that does not
fit goes to the next line. A part is never broken: an amount with its unit, a
time, a path, an address, a label. When the value of a field does not fit
beside the name of the field, it goes below the name. `hw` is made for
terminals of 40 columns and more. This is a transaction on 80 columns, then
on 40:

```console
$ hw txs --network btc
portfolio0  btc

a16ab47f  14 Nov 2023 23:13     +0.00050000 btc  3 confirmations
  balance 0.00050000 btc, at bip44/0/0
```

```console
$ hw txs --network btc
portfolio0  btc

a16ab47f  14 Nov 2023 23:13
  +0.00050000 btc  3 confirmations
  balance 0.00050000 btc, at bip44/0/0
```

A part wider than the terminal, such as a transaction id on 40 columns, is
alone on its line, and the terminal wraps it. The rows of a table
(`--tabular`) are never broken, at any width. The sentences of an error, of a
question or of a help wrap at the width of the terminal, and at 80 columns on
a wider one. `hw` does not lay out again what is on the screen when you resize
the window: run the command again.

Off a terminal, the width of the screen plays no part. In a pipe or in a
file, the lines of a view are whole, and a sentence wraps at 80 columns. So a
script reads the same lines whatever the terminal it runs in.

With `less` 608 or later, a table taller than the screen keeps its title and
its header at the top while its rows scroll. Two kinds of table do not. A
listing of several sections, such as `hw txs` without `--network`, has a title
and a header in each section. A table that `--tag` or `--untagged` filters
starts with the line that says which rows it shows.

`hw` sets the options of `less` in the environment variable `LESS`: `FRX`
for every view, `S` for a table, and `--header` for a tall table. When you
set `LESS` yourself, `hw` writes its options in front of yours. So your
options still apply, and the colours show even when your `LESS` has no `R`.
`less` reads `LESS` from left to right, so an option that you turn off wins
over the same option of `hw`: with `-+S` in your `LESS`, a long row wraps.

**Paths.** Every view writes the path of an address with the type of its
account in front, such as `bip84/0/0`. The path inside the account, `/0/0`, is
not enough. Each account of a network has an address at `/0/0`, and `balances`
and `coins` list both accounts of `btc` together. The type takes five columns.
In return, you do not have to tell the two accounts apart by the form of the
address. The path does not name the network: the title of the section does.

You can type a path where a command takes an address of the wallet. `show`,
`label`, `tag`, `untag`, `signmsg`, `--spend-from` and `--change-back` take
`bip84/0/0` as well as the address. A path names an address of the active
portfolio, on the network the command works on. When the portfolio has an
address at the path on several networks, `--network` says which one you mean.
`show` and `signmsg` derive the address from the public key of the account, so
they take any path, on the offline computer too. The other commands take only
the path of an address that the portfolio holds.

**Tags.** A [tag](#tags-on-addresses-and-transactions) is a word you put on
addresses and transactions to group them. Every listing except `portfolios`
shows the tags of its rows. The compact and the verbose views write each tag
between brackets after the label of an address, as in `[kyc]`. The compact
view of a transaction writes its tags at the end of its first line, and the
verbose view in a field, `Tags`. A table has a `Tags` column.
It is the last column but one, before the label or the description. It is as
wide as the widest set of tags in the database: that of an address in the
tables of addresses, balances and coins, that of a transaction in those of
`txs` and `pendingtxs`, and that of a contact in the table of `contacts`. So
the labels after it stay lined up, whatever the tags of a row. A table never
cuts text.

`--tag TAG` shows only the rows that have the tag. Repeat it for several tags:
the listing then shows the rows that have any one of them. The first line of
the listing names the tags, so that you know that rows are left out:

```console
$ hw addresses --tag kyc
Addresses tagged kyc

portfolio0  btc  bip44

bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"  [cold] [kyc]
  unused
```

| Listing | What `--tag TAG` shows | What `--untagged` shows |
|---|---|---|
| `addresses`, `balances` | The addresses that have the tag | The addresses that have no tag |
| `coins` | The coins at an address that has the tag. A coin has no tag of its own. | The coins at an address that has no tag |
| `contacts` | The contacts that have the tag | The contacts that have no tag |
| `txs`, `pendingtxs` | The transactions that have the tag. `--address-tag TAG` shows the transactions that spend from or pay an address of their portfolio that has the tag. It also shows those that pay a contact of the [address book](#the-address-book) that has the tag, or that such a contact paid. You can combine the two options: the listing shows a transaction that matches any one of them. | The transactions left to sort: those that have no tag, and that neither pay a contact that has a tag nor were paid by one |

`--untagged` shows only the rows that have no tag: what you have not put in a
group yet. The first line says so, as in `Addresses without a tag`. With both
`--tag` and `--untagged`, the listing shows the rows of both. Each of these
options adds rows, and none of them removes a row that another one shows.

A filter only leaves rows out. A row that the listing shows is the same as in
the whole listing, with all of its tags. `hw` refuses a word that is not a tag
of the database, because an empty listing would not tell you that you mistyped
the tag. `--after` and `--max` page through the rows that the filter shows.
`--json` and `--csv` give those rows only too, without the line that names the
tags.

**Order.** A listing has one order. `txs` and `coins` follow the chain, the
newest first. `addresses` puts the newest address first, `balances` the
largest total, and `pendingtxs` the newest transaction. `--reverse` reverses
that order. So `hw txs --reverse` starts with the oldest transaction and ends
with the newest, as a bank statement does. It reverses the rows of each
section, and the sections keep their order: `btc` still comes before `bch`. It
applies to the screen, to `--json` and to `--csv`. `portfolios` takes no
`--reverse`: it lists the wallets and their portfolios by their numbers.

```console
hw txs --reverse
hw addresses --reverse
```

If you always want the reverse order, make it the default with
`hw setconfig --reverse`. It turns on the key `listing-reverse` of the
[configuration](configuration.md#configuration), which is off unless you set it.
`--no-reverse` then brings back the usual order for one listing, and
`hw setconfig --no-reverse` brings it back for good. Like `listing-view`, the
key changes only what the screen shows. `--json` and `--csv` keep the usual
order unless you give `--reverse`. A script that pages through a listing then
reads the same rows whatever the configuration file says.

`--reverse` is the only option that changes the order of a listing. `hw` does
not sort by another column, such as the amount or the label. The balance that
`txs` shows after each transaction only makes sense in the order of the chain.
Every other order would also need an index of its own to stay fast in a large
wallet. To sort or filter by any column, write the listing with `--csv` or
with [`exportsheet`](the-wallet.md#hw-exportsheet), and open it in a spreadsheet.

**Pages.** A script can read a listing one page at a time. `--max` says how
many rows a page has at most. `--after` names the last row of the page before,
and the next page starts after that row. With `--reverse`, the rows after a
row are those that follow it in the reverse order, so a script pages through
either order the same way. `--max` counts the rows of all the sections
together. `--after` continues in the section that holds the row, then in the
sections that follow.

```console
hw txs --max 20 --json
hw txs --max 20 --after TXID --json
```

The test networks share their keys, so one address can be in the sections of
several test networks. `addresses --after`, `balances --after` and
`contacts --after` refuse such an address. They name the networks that have
it, and ask for `--network`. If the listing continued in the first of those
sections, the script would get the same rows again and again. Page through one
test network at a time with `--network`.

**CSV files.** `--csv FILE` writes a listing to a new file for a spreadsheet,
instead of showing it. Each element takes one row. The columns hold everything
`hw` knows about the element, such as the txid, the coin and the fee, each in
a column of its own. A hash takes two columns: the hash in full, then its
[short id](#short-ids). Amounts are whole numbers of satoshis, whatever
`--unit` says. The fee rate of a transaction is the one number with a decimal,
written with a point, as in `8.6`. `--after` and `--max` choose the rows, and
`--reverse` their order, as they do on the screen.

```console
hw txs --csv txs.csv
hw coins --csv coins.csv
```

The file of a listing has the same columns as the tab of that listing in the
spreadsheet of [`exportsheet`](the-wallet.md#hw-exportsheet): in the same order, filled the
same way. Rows copied from one fit under the headings of the other. The
columns follow five rules in every listing. When you know one file, you know
where to look in the others.

- **The account comes first.** Every row starts with `Wallet`, `Portfolio`,
  `Network` and `Type`, even though a listing covers one portfolio. A row that
  covers several accounts names each type, as in `bip44, bip84`. The file of
  `contacts` starts with `Network` alone, since a contact belongs to no
  portfolio.
- **Then comes what the listing is about.** The file of `coins` continues with
  the coin, and the file of `txs` with the txid.
- **A heading means one thing.** The columns that two listings share have the
  same headings, in the same order. The label of an address is `Address label`
  everywhere, the label of a transaction is `Transaction label`, and the label
  of a contact of the [address book](#the-address-book) is `Contact label`.
  The [tags](#tags-on-addresses-and-transactions) come right after the label,
  as `Address tags`, `Transaction tags` and `Contact tags`. The tags of a row
  share one cell, in alphabetical order, with a space between them. A tag
  contains no space, so a filter of the spreadsheet that looks for a word finds
  the rows that have the tag. `Type` is always the type of the account. So the
  column that says `Incoming`, `Outgoing` or `Internal` is `Direction`,
  although the screen calls it the type of a transaction.
- **A path is written as on the screen.** Every column of a path, `Path`,
  `From path`, `To path` and `Change path`, holds the path with the type of
  its account in front, such as `bip84/0/2`. The row of a transaction between
  the two accounts of a portfolio has the type `bip44, bip84`, so only the
  path says which account holds each address. You can paste a path of any
  file into [`show`](addresses.md#hw-show) or [`label`](addresses.md#hw-label). Filter on `Type` to
  keep one account.
- **The date when `hw` created the element comes last.** A portfolio, an
  address and a pending transaction have such a date. The time of a
  transaction is different: a history is sorted by it, so it comes right after
  the txid.

Each time takes three columns. `Time (UTC)` gives it in UTC, as
`2023-11-14T22:13:20`, whatever the time zone of the computer. `Time (local)`
gives it in the time zone of the computer, in the same form. It is the time
the screen shows. `Time (offset)` says how far the local time was from UTC at
that time, as in `UTC+01:00`. A time in summer has the offset of summer time.

> **Good to know**
>
> - **A spreadsheet guesses what each cell of a CSV file holds.** A label made
>   of digits alone, such as `007`, becomes the number 7. The fingerprint of a
>   mnemonic is often made of digits alone, so the file of `portfolios` leaves
>   it out. `portfolios` gives it on the screen. About one short txid in 43 is
>   made of digits alone too, such as `01234567`, and becomes a number without
>   its leading zero. The full hash in the column before it stays text. The
>   short id of a coin stays text, since it has a colon. `exportsheet` keeps
>   every short id as text.
> - **A label that starts with `=`, `+`, `-` or `@` gets an apostrophe in
>   front.** Without it, a spreadsheet would run the label as a formula. A
>   label can come from a file of another wallet, and a formula could send
>   your rows to a web server. The apostrophe shows in the cell.
> - **A label is written with its control characters written out.** A label
>   of a file of another wallet can hold an escape or a line break. The CSV
>   file and the file of [`exportsheet`](the-wallet.md#hw-exportsheet) write them as the
>   screen does, such as `\x1b` and `\n`. So the file is as safe to print on
>   a terminal as a view of `hw`, and each row stays on one line.
> - **A spreadsheet set to a decimal comma may expect semicolons.** Excel may
>   then show each row in one cell. Import the file with the comma as the
>   separator instead of opening it. LibreOffice asks which separator to use.
>   Such a spreadsheet may also take a fee rate, written `8.6`, for text. The
>   file of [`exportsheet`](the-wallet.md#hw-exportsheet) holds the number itself.
> - **A cell that names several things holds a comma.** A comma and a space
>   separate the two types of a row, the paths of two accounts and the txids
>   of two replacements. The CSV file puts such a cell in quotes, as the
>   format asks. A script that splits each line at its commas must handle the
>   quotes, or read `--json` instead. Tags are the exception: a space
>   separates them, since no tag contains a space.
> - **The offset of a local time starts with `UTC`.** A spreadsheet would read
>   `+01:00` alone as a time of day, or as a formula.
> - **The file starts with the byte order mark of UTF-8, and its lines end
>   with CR LF.** These are three bytes, `EF BB BF`, before the first heading.
>   Excel needs them to read the file as UTF-8, or a label in another script
>   comes out garbled. CR LF ends each line, as the format asks. A script
>   that reads the file must skip the mark, or the name of its first column
>   starts with the mark: the script then finds no column `Wallet`, or
>   `Network` in the file of `contacts`. In Python, open the file with
>   `encoding="utf-8-sig"`. A script can also read `--json` instead.
> - **The file reveals your history.** Its addresses, amounts and labels tell
>   whoever reads it what you hold and whom you paid. `hw` makes the file
>   readable by you alone.

## Short ids

A txid has 64 digits, too many for a table and for typing. The listings and the
compact views name a transaction by its short id instead: the first 8 digits of
its txid, such as `a1075db5`. A pending transaction has no txid until it is
signed. Until then, it has the short id of its nosigHash, the hash of the
transaction without its signatures. A coin has the short id of its
transaction, a colon and its index, such as `a1075db5:1`. `--verbose` gives
the hash in full, then its short id.

Every command that takes a hash or a coin takes its short id too:

```console
hw signtx a1075db5
hw lockcoin a1075db5:1
hw label a1075db5 "rent of October"
hw tag a1075db5 rent
hw txs --after a1075db5
```

The [Tab key](shell-completion.md#shell-completion) completes a hash or a coin to its short id.

A short id is the start of the hash itself, not a number the wallet hands out.
It means the same on every computer, the offline one included, and in a block
explorer, where the txid starts with it. A typo in it almost never matches
another transaction, so `hw` refuses it rather than act on the wrong one.

Two hashes share their first 8 digits about once in 4 billion pairs. When a
short id matches two or more hashes that a command can take, `hw` names each in
full and asks for the full hash. It never picks one. `hw` refuses a part of a
hash longer than 8 digits: give the short id or all 64 digits.

> **Good to know**
>
> - **`preparesweep --coin` takes the txid in full.** The wallet does not hold
>   the coins it sweeps, and the server looks up a whole txid only.
> - **Files and scripts get whole hashes.** The transaction files, the files of
>   labels and the answers in JSON give each hash in full. Another wallet, or a
>   script, needs the exact hash. `--csv` and `exportsheet` give both forms.

## Tags on addresses and transactions

A tag is a word you put on addresses and transactions to group them, such as
`kyc`, `savings` or `rent`. The other commands then work on the whole group. A
listing can show only the rows that have a tag, and a payment can spend only
the coins at the addresses that have a tag.

```console
hw tag ADDRESS kyc                          # put an address in the group kyc
hw receive --tag kyc                        # a new address, tagged from the start
hw addresses --tag kyc                      # the receiving addresses of the group
hw balances --tag kyc                       # what the group holds
hw send ADDRESS:0.01 --spend-from-tag kyc --tag-change --fee-rate low   # pay from the group, and keep the change in it
hw tag ADDRESS kyc --with-change            # the address, and the change of the payments made from it
hw tag savings --lock-coins                 # keep the coins of a group out of everyday payments
hw send ADDRESS:0.01 --tag rent --fee-rate low   # a payment, tagged as you make it
hw txs --untagged                           # the transactions left to sort
hw report business.pdf --transactions --tag business   # a statement of one tag
hw tags                                     # every tag, with what has it
```

**A tag is not a label.** A [label](addresses.md#hw-label) says what one thing is for, in
your own words, and no command acts on it. A tag names a group that many
things belong to, and the commands take it as an option. An address or a
transaction has one label, and any number of tags. A change address takes
tags, although it takes no label. It needs no label, since the label of its
payment already says what the change is for. It needs tags, since the change
of a payment belongs to a group as much as the coins you received.

**The change stays in its group when you ask.** A coin of a group does not
stay at the address you tagged. A payment spends it, and what is left goes to
a change address, which has no tag. `hw` does not tag that address by itself.
A tag may describe the address alone, such as what it receives, so only you
know whether the change still belongs to the group. Two options tag the
change.

- **`--tag-change`, as you pay.** On [`send`](payments.md#hw-send) and
  [`preparetx`](payments.md#hw-preparetx), the new change address takes the tags that
  every coin spent has. A payment with `--spend-from-tag kyc --tag-change`
  spends coins that all have `kyc`, so its change is tagged `kyc`.
  `balances --tag kyc` still counts it, and the next `--spend-from-tag kyc`
  spends it.
- **`tag --with-change`, afterwards.** [`tag`](tags.md#hw-tag) tags the address, then
  the change of every payment that spent from it, then the change of the
  payments that spent that change, and so on down to the coins you hold now.
  Use it to make a group out of an address that has a history.
  [`untag --with-change`](tags.md#hw-untag) takes a tag off the same way.

Both follow one rule. A change address takes a tag only when every coin that
the payment spent has the tag. A payment that spends a `kyc` coin and a coin
without the tag mixes the two, and its change belongs to neither group. A tag
passes from the coins a payment spends to its change, and never the other
way. A tag on a change address says nothing about the addresses its coins
came from.

**When to use them.** Coins are not all alike to their owner. Some came from
an exchange that knows your name, and others from a sale between two people.
A payment that spends both tells whoever reads the chain that one person
holds them. Tag the addresses of each kind, and `--spend-from-tag` pays from
one kind alone. Before a payment spends coins of different tags together,
`hw` [asks first](payments.md#hw-preparetx). So it never joins two kinds unless you
agree. Tags sort a history too. Tag the payments of a kind, such as `rent`,
and `txs --tag rent` lists them.

**Tag a payment as you make it.** You know what a payment is for at the
moment you make it. `--tag` on [`send`](payments.md#hw-send), [`sendall`](payments.md#hw-sendall),
[`preparetx`](payments.md#hw-preparetx) and [`preparesendall`](payments.md#hw-preparesendall) tags
the new transaction at that moment. `hw tag TXID rent` does the same
afterwards. The tag stays on the transaction through signing and sending, and
in the history afterwards. If you gave the tag an
[account of the journal](the-wallet.md#hw-exportjournal), the journal files the payment
under that account without another step.

**What is left to sort.** `hw txs --untagged` lists the transactions that no
tag sorts yet. Tag those you recognize, and list again. The listing gets
shorter until it is empty, and the month is sorted. A transaction counts as
sorted when it has a tag of its own, or when a contact that it pays, or that
paid it, has a tag. So tag your landlord once, and the rent payments no
longer show in this listing. The tags of your own addresses do not count.
`kyc` on an address says which group its coins are in, not what a payment to
it was for. The other listings take `--untagged` too: `coins --untagged`
lists the coins in no group, and `balances --untagged` adds them up.

**One tag for your accountant.** The commands that write files for others
take the same options. So you can hand over one group, and not your whole
wallet:

- `hw report business.pdf --transactions --tag business` writes a
  [statement](the-wallet.md#hw-report) of the transactions tagged `business`.
- `hw exportjournal business.ledger --tag business` writes a
  [journal](the-wallet.md#hw-exportjournal) of them.
- `hw exportsheet business.ods --tag business` writes a
  [spreadsheet](the-wallet.md#hw-exportsheet) of everything that has the tag.
- `hw report kyc.pdf --balances --tag kyc --date 2025-12-31` states what the
  addresses tagged `kyc` held on that day. `hw balances --tag kyc` lists what
  they hold now.

Each file holds what the listings show with the same options, so look at
`hw txs --tag business` first.

**A tag can lock its coins.** A tag alone protects no coin. A payment without
`--spend-from-tag` selects among every coin of the portfolio, tagged or not,
so a payment for groceries may spend your savings.
`hw tag savings --lock-coins` stops that. From then on, no payment spends a
coin at an address tagged `savings`, unless the payment names the tag with
`--spend-from-tag`:

```console
hw tag savings --lock-coins                 # the tag locks its coins
hw send ADDRESS:0.01 --fee-rate low         # spends other coins, never those of savings
hw send ADDRESS:0.5 --spend-from-tag savings --fee-rate low   # spends them, this once
hw tag savings --unlock-coins               # the tag no longer locks its coins
```

The lock is on the tag, not on each coin. A coin that arrives tomorrow at an
address that has the tag is locked at once. [`lockcoin`](coins.md#hw-lockcoin) cannot
do that, since it locks only the coins you name, one by one.
[`tags`](tags.md#hw-tags) says which tags lock their coins, [`coins`](coins.md#hw-coins)
shows each of their coins as `locked by tag`, and [`balances`](addresses.md#hw-balances)
counts them as unspendable. [`tag`](tags.md#hw-tag) gives the rules of the lock.

For funds that must never mix, a second
[portfolio](#where-a-command-works) is safer still, since a payment spends
from one portfolio only.

**The word.** A tag is one word, made of the letters `a` to `z`, digits, `-`
and `_`. It starts with a letter or a digit, and has 32 characters at most.
Capital letters are taken as small ones, so `Kyc` and `kyc` are one tag.
Spaces, accented letters and other signs are refused.

These rules keep a tag easy to type. Such a word needs no quotes in any shell,
and several fit on a command line and in one cell of a spreadsheet. It is
never taken for a path, which has slashes, or for a coin, which has a colon.
Accented letters are refused because one can be written as one character or
as two that look the same. Two tags that look alike would then be two groups.

A tag exists from the first time you use it. No command creates one first. It
belongs to the whole database, not to a portfolio. Addresses tagged `kyc` in
two portfolios are in one group, under one colour. [`tags`](tags.md#hw-tags) lists
every tag, [`renametag`](tags.md#hw-renametag) gives one a new name, and
[`deletetag`](tags.md#hw-deletetag) deletes one everywhere.

**Colours.** A tag can have a colour: `red`, `green`, `yellow`, `blue`,
`magenta` or `cyan`. The screen then shows the tag in that colour.
`hw tag kyc --color red` sets it, and `--color none` removes it. A colour is
only a help to the eye. No command behaves differently for it. A tag without
one is shown in the colour of the text.

**How they are shown.** The compact and the verbose views write each tag of an
address between brackets after its label, as in `"Wages"  [cold] [kyc]`. The
brackets set a tag apart from the words around it, even on a screen without
colours. The compact view of a transaction writes the tags of the transaction
at the end of its first line, as in `3 confirmations  [salary]`. The lines
below are about the addresses of the transaction, so the line of a tag says
what the tag is on. The verbose view gives them a field, `Tags`, without
brackets: the field holds the tags alone, with no other words to set them
apart from. A table has a `Tags` column, and a [CSV file](#listings) the
columns `Address tags` and `Transaction tags`. With `--json`, an address and a
transaction give their tags under `tags`, each with its `name` and its
`color`. A coin gives the tags of its address under `addresstags`.

**What takes a tag.**

| Command or option | What it does |
|---|---|
| [`tag`](tags.md#hw-tag), [`untag`](tags.md#hw-untag) | Put tags on an address, a transaction or a contact of the [address book](#the-address-book), and take them off |
| `--tag TAG` on [`contacts`](address-book.md#hw-contacts), and on [`newcontact`](address-book.md#hw-newcontact) | On `contacts`, lists only the contacts that have the tag. On `newcontact`, tags the new contact |
| [`receive --tag TAG`](addresses.md#hw-receive) | Tags the new address |
| `--tag TAG` on [`addresses`](addresses.md#hw-addresses), [`balances`](addresses.md#hw-balances) and [`coins`](coins.md#hw-coins) | Lists only the rows of the addresses that have the tag |
| `--tag TAG` on [`txs`](transactions.md#hw-txs) and [`pendingtxs`](transactions.md#hw-pendingtxs) | Lists only the transactions that have the tag |
| `--address-tag TAG` on `txs` and `pendingtxs` | Lists only the transactions that spend from or pay an address that has the tag, and those that pay or were paid from a contact that has it |
| `--untagged` on `addresses`, `balances`, `coins` and `contacts` | Lists only the rows that have no tag. For a coin, its address has no tag |
| `--untagged` on `txs` and `pendingtxs` | Lists only the transactions left to sort: those that have no tag, and that neither pay nor were paid from a contact that has one |
| `--tag TAG`, `--address-tag TAG` and `--untagged` on [`report --transactions`](the-wallet.md#hw-report) and [`exportjournal`](the-wallet.md#hw-exportjournal) | Write to the statement or the journal only the transactions that `txs` lists with the same options |
| `--tag TAG` and `--untagged` on [`report --balances`](the-wallet.md#hw-report) | Write to the balance statement only the addresses that `balances` lists with the same options |
| `--tag TAG` and `--untagged` on [`exportsheet`](the-wallet.md#hw-exportsheet) | Write to each tab only the rows that its listing shows with the same option |
| `--tag TAG` on [`send`](payments.md#hw-send), [`preparetx`](payments.md#hw-preparetx), [`sendall`](payments.md#hw-sendall) and [`preparesendall`](payments.md#hw-preparesendall) | Tags the payment as it is made. It chooses no coin |
| `--spend-from-tag TAG` on `send`, `preparetx`, `sendall` and `preparesendall` | Spends the coins at the addresses that have the tag. `--coin-type` narrows them down to one type |
| `--lock-coins` and `--unlock-coins` on [`tag`](tags.md#hw-tag), with a tag alone | Make the tag lock its coins, or stop it from locking them. A payment does not spend the coins that a tag locks, unless `--spend-from-tag` names the tag |
| `--tag-change` on `send` and `preparetx` | Tags the new change address with the tags that every coin spent has |
| `send`, `preparetx`, `sendall`, `preparesendall` and [`bumpfee`](payments.md#hw-bumpfee) | Ask before they spend together coins that do not all have the same tags. `--yes` answers in advance |
| `--with-change` on [`tag`](tags.md#hw-tag) and [`untag`](tags.md#hw-untag) | Also tags the change of the payments that spent from the address, then the change of the payments that spent that change, and so on. On `untag`, takes the tags off them |
| [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet), [`importwallet`](wallets-and-portfolios.md#hw-importwallet) | Write the tags to a file with the labels, and read them back |
| `--csv`, [`exportsheet`](the-wallet.md#hw-exportsheet) | Give the tags of each row in a column |
| [`exportjournal`](the-wallet.md#hw-exportjournal) | Writes the tags of a transaction on its entry, as tags of ledger. Files a payment under the account you gave its tag, as in `Expenses:Housing:Rent` for `rent` |

The tags are in the database. `hw` copies them with the labels after each
command that changes them, as [Automatic backups](#automatic-backups) says.

> **Good to know**
>
> - **The change of a payment has no tag unless you ask.** `--tag-change`
>   tags it as you pay, and `tag --with-change` tags it afterwards. The change
>   of a payment that mixes groups takes only the tags that every coin spent
>   has, so neither option puts it in one of the groups. To put it in a group
>   all the same, tag the change address itself, by the path that the answer
>   of the payment shows, as in `hw tag bip84/1/0 kyc`. `untag` takes off a
>   tag you do not want on it.
> - **On a payment, `--tag` and `--spend-from-tag` do different things.**
>   `--tag rent` says what the payment is for, and puts the tag on the
>   transaction. `--spend-from-tag kyc` says which coins pay it, and puts no
>   tag on the transaction. A payment can take both.
> - **A new receiving address has no tag.** `receive --tag` gives it one. An
>   address that `sync` finds used has none either.
> - **`--untagged` looks at the tags, not at the journal.** A transaction
>   with a tag counts as sorted, so `txs --untagged` leaves it out, whether or
>   not the tag has an [account of the journal](the-wallet.md#hw-exportjournal). When the
>   tag has no account, the journal still posts the transaction to
>   `Expenses:Unknown` or `Income:Unknown`.
>   `ledger -f hw.ledger register Unknown` lists those.
> - **A tag stays when nothing has it any more.** It keeps its colour, for the
>   day you use it again, and `tags` shows it as `not used`. `deletetag`
>   deletes it.
> - **A transaction file carries no tag.** The tags of a pending transaction
>   stay in the database where you set them, with `tag` or with
>   `preparetx --tag`. They are still there when the signed file comes back
>   from the offline computer. [`show FILE`](addresses.md#hw-show) on the offline computer
>   shows none.

## The address book

The address book keeps the addresses of others: the people and the services
you pay, or that pay you. Each entry is a contact. A contact is one address,
with a label that says whose it is, and
[tags](#tags-on-addresses-and-transactions).

```console
hw newcontact ADDRESS Landlord              # keep an address, with its label
hw newcontact ADDRESS Alice --tag friends   # keep it with a tag
hw contacts                                 # list the address book
hw label ADDRESS "Mr Smith"                 # change the label of a contact
hw tag ADDRESS rent                         # tag a contact
hw show ADDRESS                             # show one contact
hw deletecontact ADDRESS                    # delete it
```

**What it is for.** `hw` knows the addresses of its own wallets, and shows
them apart in a transaction. Every other address looks like a stranger's, even
the one you pay every month. A contact gives such an address a name. The
history then says whom each payment went to, and a payment is easier to check
before you sign it.

**In a transaction.** `txs`, `pendingtxs` and `show` underline an address of
the address book, and write the label of its contact after it:

```console
$ hw pendingtxs
...
  portfolio0 btc, to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord"
```

The listings name every contact of a transaction. A payment that pays a
contact and a stranger names the contact, whichever of the two gets more, as
in `to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord" and 1 more`. Any other
contact takes a line of its own below. A contact that paid you follows the
word `from`, and one more contact that a payment pays follows the word `to`:

```console
$ hw txs --network btc
...
  balance 0.00050000 btc, at bip44/0/0
  from 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord"
```

The second line says that the payment was received at `bip44/0/0`. The
contact that paid it comes on the line below, since an address in full with
its label would make the second line too long.

When lines below name contacts that a payment pays, the words `and 1 more` end
the last of these lines, and count only the addresses that no line names. This
payment pays two contacts and a stranger:

```console
$ hw pendingtxs
...
  portfolio0 btc, to bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4 "Alice"
  to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord" and 1 more
```

`--verbose` puts the label on the line below the address, with the tags of the
contact, as it does for an address of the wallet:

```console
$ hw txs --network btc --verbose
...
  From     : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU
             "Landlord"  [rent]
...
```

The answers of `send`, `preparetx` and `signtx` show a transaction the same
way. So you see the name of the contact you pay before you type the mnemonic.

**The history of a contact.** Tag a contact, and `txs --address-tag TAG` lists
the transactions of the active portfolio that pay it or that it paid. When
several contacts have the tag, the listing shows the transactions of all of
them, such as every payment to your `suppliers`. The tag that put a
transaction in the listing follows the label of its contact:

```console
$ hw txs --network btc --address-tag rent
Transactions at addresses tagged rent

...
  balance 0.00050000 btc, at bip44/0/0
  from 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord" [rent]
```

The tag follows the contact wherever the listing names it: on a line of its
own, as here, or on the second line, for the contact that a payment pays. A
contact that does not have the tag is named without a tag. A tag of the
payment itself is not on these lines: it ends the first line of the
transaction.

You may add or tag the contact long after the transaction. `hw` keeps the
addresses that each transaction pays and was paid from, so the listing finds
the past transactions of a new contact at once.

The underline tells a contact from a stranger at a glance. On a screen without
styles, the label after the address does. The words `address book` follow a
contact that has no label. A payment that has a label of its own shows that
label after the address, in place of the label of the contact, since it says
what the payment is for.

**The address, twice.** Every view of the address book gives the address of a
contact in one piece, and again in groups of four characters. The views of a
transaction give it in one piece, followed by the label of its contact:

```console
$ hw contacts --network btc
btc

bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4  "Alice, savings"  [friends]
  bc1q w508 d6qe jxtd g4y5 r3za rvar y0c5 xw7k v8f3 t4

1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  "Landlord"  [rent]
  1JCq 8Aa9 d9rg 4T4X V93R V3DM xd5u 7GkS SU
```

The first form is for copying. A double click selects it whole. The second is
for comparing. Read it against the address the payee gave you, one group at a
time. People compare an address in one piece by its first and last characters
only, and a look-alike address is made to pass exactly that check. A Bitcoin
Cash address keeps its prefix in one piece before the groups, as in
`bitcoincash: qpm2 qszn hks2`.

**Paying a contact.** A payment takes the address of a contact, as it takes
any address. The Tab key writes it for you, once
[shell completion](shell-completion.md#shell-completion) is set up. Type the start of the address
and press Tab. In bash, you can type the start of the label instead:

```console
hw send Land<Tab>                 # becomes: hw send 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\:
```

The Tab key writes the address and the colon, and you type the amount after
it. bash writes that colon as `\:`, and removes the backslash when the command
runs. For `sendall` and `preparesendall`, the Tab key writes the address
alone, since their recipient has no amount: it takes what remains.

**What a contact is.**

- **One address on one network.** Somebody with two addresses is two contacts,
  which may share a label or a tag. Most addresses are valid on one network
  only. An address of a test network is valid on the other test networks, and
  [`newcontact`](address-book.md#hw-newcontact) then takes the default network, unless
  `--network` names another. A legacy address, which starts with `1` or `3`,
  is a contact on Bitcoin: on Bitcoin Cash, a contact is added in the
  [CashAddr form](#the-two-options).
- **An address of somebody else.** An address of a wallet of the database is
  refused. It has a path, a label and tags already.
- **Of the whole database.** The address book does not belong to a portfolio.
  The same contacts show whichever portfolio is active, and they stay when a
  portfolio or a wallet is deleted.

**What works on a contact.**

| Command or option | What it does |
|---|---|
| [`newcontact`](address-book.md#hw-newcontact), [`deletecontact`](address-book.md#hw-deletecontact) | Add an address to the address book, and delete one |
| [`contacts`](address-book.md#hw-contacts) | Lists the address book. `--tag` lists only the contacts that have a tag, and `--untagged` only those that have none |
| [`label ADDRESS LABEL`](addresses.md#hw-label) | Changes the label of a contact |
| [`tag`](tags.md#hw-tag), [`untag`](tags.md#hw-untag) | Put tags on a contact, and take them off |
| [`show ADDRESS`](addresses.md#hw-show) | Shows one contact |
| [`txs`](transactions.md#hw-txs), [`pendingtxs`](transactions.md#hw-pendingtxs), `show`, and the answers of the payment commands | Underline the address of a contact, and give its label |
| `--address-tag TAG` on `txs` and `pendingtxs` | Lists only the transactions that pay a contact that has the tag, or that such a contact paid |
| The Tab key | Writes the address of a contact where a payment takes a recipient |
| [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet), [`importwallet`](wallets-and-portfolios.md#hw-importwallet) | Write the address book to a file with the labels, and read it back |
| `contacts --csv`, [`exportsheet`](the-wallet.md#hw-exportsheet) | Write the address book to a spreadsheet |
| `--csv` on `txs` and `pendingtxs`, the tabs of transactions of `exportsheet` | Give the label and the tags of the contact beside its address |
| [`exportjournal`](the-wallet.md#hw-exportjournal) | Names the entry of a payment after the contact it pays, and the entry of a payment received after the contact it came from. Writes the address and the label of the contact below the amount it was paid, or below the amount that came from it. Files a payment under the account you gave a tag of the contact it pays, and a payment received under the account of a tag of the contact it came from |

**A contact that becomes your own address.** A wallet of the database may come
to hold the address of a contact. [`importwallet`](wallets-and-portfolios.md#hw-importwallet) or
[`recover`](wallets-and-portfolios.md#hw-recover) may add the wallet that owns it. Or you added an
address of your own wallet that this computer had not generated yet, and
`receive` or `sync` reached it later. From then on, the address is the
wallet's. The views show it by its path, in blue, and `label`, `tag`, `untag`
and `show` work on the address of the wallet. The contact stays in the address
book: its label and its tags are yours, so `hw` does not delete it. `hw` tells
you instead, in three places. [`contacts`](address-book.md#hw-contacts) marks the contact with
the path that holds its address:

```console
$ hw contacts --network btc
btc

1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Savings"  [friends]
  1KEn 7jEX a7KC LeZy 59dk a5qR JBLn PMmr Lj
  now bip44/0/0 of portfolio0: delete the contact
```

[`sync`](wallets-and-portfolios.md#hw-sync) ends with such contacts, each time, until you delete them:

```console
$ hw sync
...
The wallet now holds the address of a contact of the address book:
  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Savings"  [friends]
    now bip44/0/0 of portfolio0: delete the contact
Its tags still count in tags, and in txs --address-tag and txs --untagged, until
you delete the contact.
```

And the answer of `receive`, `show`, `label` and `tag` for that address ends
with a field that names the contact:

```console
$ hw show 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
  ...
  Account     : portfolio0  btc  bip44
  Address book: also a contact, "Savings" [friends]: delete the contact
```

Delete the contact with [`deletecontact`](address-book.md#hw-deletecontact), the one command
that still takes its address for the contact. Until then its tags still
count: [`tags`](tags.md#hw-tags) counts the contact, and `txs --address-tag` and
`txs --untagged` look at its tags, although no view of a transaction names it.
To keep its label or its tags, put them on the address of the wallet first,
with `label` and `tag`.

The address book is in the database. `hw` copies it with the labels after each
command that changes it, as [Automatic backups](#automatic-backups) says.

> **Good to know**
>
> - **`hw` cannot tell whose an address is.** A contact says only what you
>   typed. When you add it, compare the address in fours with the address the
>   payee gave you, over a channel you trust. After that, the label vouches
>   for the address each time you pay it.
> - **A payment takes an address, never a label.** `hw send Landlord:0.001` is
>   refused: `hw` answers that `Landlord` is the label of a contact, and that
>   `hw contacts` lists its address. Two contacts may share a label, and a
>   command line must say exactly where the funds go. The Tab key writes the
>   address for you.
> - **Each computer has its own address book.** A transaction file carries no
>   contact. On an offline computer, [`show FILE`](addresses.md#hw-show) and `signtx`
>   underline the addresses of the address book of that computer. Copy the
>   address book there with `exportwallet` and `importwallet`, or check the
>   address itself.
> - **`--address-tag` looks at the addresses a transaction shows.** A
>   payment received shows the addresses it was paid from, and not what its
>   payer paid to others in the same transaction. So a payout that pays you
>   and one of your contacts is not listed for that contact.

## Files

**`hw` never overwrites a file.** `--output`, `--csv`, `exportwallet`,
`exporttx`, `backup`, `exportsheet`, `exportjournal`, `report` and
`mnemonicsheet` refuse a
file that exists, even one that appeared while the command ran. `signtx` and
`signsweep` replace their `--input` file only when you agree, by your answer
or with `--yes`. The only files `hw` removes are the older ones of its own
[automatic backups](#automatic-backups).

```console
$ hw backup copy.sqlite
Error: The file copy.sqlite exists already, and hw never overwrites a file: give
another name, or delete it first
```

A link takes its name as a file does, even a link to nothing. A folder is
refused as a folder: give the name of a new file in it.

The exceptions are two files of `hw`'s own, which you do not name. The first
is the [journal it keeps](#a-journal-kept-up-to-date) for ledger in `~/.hw`,
when you turn it on. `hw` replaces it after each command that changes it, and
removes it when you turn it off. The second is the blank
[sheet to print](wallets-and-portfolios.md#hw-mnemonicsheet) that `newportfolio` writes for a new
wallet in `~/.hw/mnemonic-sheets`. `deletewallet` removes it with its wallet.

`hw` writes a file in full before it gives the file its name, so a crash or a
power loss leaves no half-written file under that name. What can stay is the
file that `hw` was filling, next to it: the same name, followed by a number
and `.tmp`. Delete such a file when you find one. The file is readable by its
owner alone.

`hw` checks that it can write the file before it starts the work of the
command, and before it asks for a mnemonic or a key. A folder that does not
exist, or that you cannot write to, stops the command there, so you do not
type a secret for a file that cannot be written.

**`hw` writes files only, never the standard output.** Many programs read `-`
as the standard output. `hw` refuses `-` as the name of a file to write: the
answer of a command already goes to the standard output, and a stream is not
readable by its owner alone. For a file that is really named `-`, give its
path, `./-`.

## Automatic backups

`hw` backs up your wallets by itself. After each command that changes your
wallets, your labels, your [tags](#tags-on-addresses-and-transactions) or
your [address book](#the-address-book), it writes a copy into
`~/.hw/auto-backups`. It keeps the recent copies, and fewer and fewer of the
older ones. There are two kinds of copy:

- **The database**, after each command that adds a wallet or a portfolio:
  `newportfolio`, `recover` and `importwallet`. `recover` and `importwallet`
  make a copy only when they create a portfolio.
- **The labels**, after each command that changes the labels, the tags or
  the address book. A copy of the labels is the file that
  [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) writes without options. It holds every
  portfolio of every wallet, with their descriptions, the labels and the
  tags of their addresses and transactions, the coins locked with
  [`lockcoin`](coins.md#hw-lockcoin), and the address book. A database that holds
  contacts and no wallet gets these copies too: each is the address book
  alone.

```console
$ ls ~/.hw/auto-backups
portfolios-labels-2026-11-14T09-12-05.317Z-wallets-1-portfolios-2.jsonl
portfolios-labels-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2.jsonl
portfolios-labels-2026-11-14T10-20-48.902Z-wallets-1-portfolios-3.jsonl
portfolios-version-5-2026-11-14T09-11-40.250Z-wallets-1-portfolios-1.sqlite
portfolios-version-5-2026-11-14T09-12-05.104Z-wallets-1-portfolios-2.sqlite
portfolios-version-5-2026-11-14T10-20-48.689Z-wallets-1-portfolios-3.sqlite
```

Each name gives the time of the copy and how many wallets and portfolios it
holds. The name of a copy of the database also gives its format version. The
time is in UTC, to the millisecond. So the names sort in the order in which
`hw` made the copies, whatever your time zone, and two commands in the same
second make two files.

`hw` makes a copy after the change, so the newest copy holds the wallet as
the last command left it. When you create your third portfolio, the copy
holds three portfolios. `hw` writes the new copy first, and then removes the
copies it no longer keeps.

Three commands remove data: `deleteportfolio`, `deletewallet` and
`restoredatabase`. `hw` makes a copy of the database and of the labels before
each of them. That copy is the last one that holds what the command removed,
and the answer of the command names its two files. It is in
`~/.hw/auto-backups` with the other copies, and `hw` keeps it by the same
rules.

These three commands make no copy after they are done. Each command makes
one backup, of what is worth the most, and here that is the data the command
removes. What the database holds afterwards is in another file already. After
a deletion, the copy made before holds everything that is left. After a
restore, the file you restored from holds everything that the database holds.
A copy made after would also take the place of the copy made before as the
last copy of its hour, which is one of the copies that `hw` keeps longest.

**Which copies are kept.** For each kind, `hw` keeps a copy when at least one
row of this table keeps it:

| Kept | Which copies |
|---|---|
| The 10 newest | Whatever their times |
| 24 by the hour | The last copy of each hour |
| 7 by the day | The last copy of each day |
| 4 by the week | The last copy of each week, which starts on Monday |
| 12 by the month | The last copy of each month |

Each row reaches back over one unit of the next row: the hourly copies cover
a day, the daily copies a week, the weekly copies a month and the monthly
copies a year. One copy often counts for several rows. So the directory holds
at most 57 copies of each kind, and usually far fewer.

The ten newest copies let you step back through your last ten changes. The
other rows keep older copies, which a plain count of ten would lose. Each
label you set makes a copy. So a script that sets twenty labels makes twenty
copies in a few seconds. If `hw` kept the ten newest copies only, that script
would push out every copy made before it ran. With the other rows, the last
copy of the hour before the script stays, and so do the copies of the days
and months before. Backup programs call this scheme grandfather-father-son.

`hw` counts the hours, days, weeks and months in which it made a copy, in
UTC, as the names give them. It does not count back from today. So a wallet
left alone for two years loses no copy, since only a newer copy pushes an
older one out. The numbers of the table are fixed, and no key of the
configuration changes them.

These commands make a copy of the labels: `newportfolio`, `recover`,
`importwallet`, `label`, `tag`, `untag`, `renametag`, `deletetag`,
`newcontact`, `deletecontact`, `receive` with `--label` or `--tag`,
`lockcoin`, `unlockcoin`, `preparetx` with `--tag-change`, `signtx`,
`signsweep`, `send`, `sendall`, `sweep`, `broadcast`, `importtx` and
`deletetx`. `hw` does not write a copy of the labels that is equal to the
newest one. So a
command that changes nothing pushes out no older copy. Nor does `hw` write a
copy that would be empty, of a database with no wallet and no contact.

A command that fails makes no copy. `hw` prints nothing when it makes a copy.
When it cannot make one, it warns on stderr, and the command itself is still
done:

```console
$ hw label portfolio "Savings"
The labels were not backed up. Another hw command took the database before the
copy was made. The command itself is done. To make a copy now, run: hw backup
```

[`showbackups`](the-wallet.md#hw-showbackups) tells how many copies there are of each kind,
and how long ago the newest was made. Run it to check that the copies are
being made.

Before you restore a copy, give it to [`show`](addresses.md#hw-show) to see what it
holds. For a copy of the database, `show` lists the wallets and their
portfolios. For a copy of the labels, it shows what `importwallet` would do
with the file.

To restore a copy of the database, run
[`restoredatabase`](the-wallet.md#hw-restoredatabase) with it. To restore a copy of the
labels, run [`importwallet`](wallets-and-portfolios.md#hw-importwallet) with it in a new database.
`importwallet` brings back the portfolios, their labels and their tags, and
a `sync` then brings back their history.

The copies are on by default. To turn them off, set `autobackup-database` or
`autobackup-labels` to `false` in the [configuration](configuration.md#configuration).

**Files of your own in `auto-backups`.** `hw` removes the older copies it made
there, and nothing else. It treats a file as one of its copies only when all
of these are true:

- Its whole name has the form `hw` writes. That is `portfolios-version-`,
  the version, the time and the two counts, ending in `.sqlite`. Or it is
  `portfolios-labels-`, the time and the two counts, ending in `.jsonl`.
  Every part is written as `hw` writes it, with nothing added.
- It is a regular file, not a directory or a link.
- It is not empty. A crash or a power loss can leave an empty file under
  such a name, in place of a copy that was not finished. `hw` does not count
  it among the copies it keeps, and removes it when it makes the next copy.

A copy that was not finished can also leave the file that `hw` was filling:
the name of the copy, followed by a number and `.tmp`, at times with a second
file that ends in `.tmp-journal`. Neither is a copy. `hw` removes them when it
makes the next copy of that kind.

A file under any other name stays where it is, and `hw` does not count it
among the copies it keeps. So a file you name yourself is safe there, such
as `before-the-move.sqlite`. A copy that `hw` made is safe too, once you add
a word to its name, as in
`portfolios-labels-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2-keep.jsonl`.
Still, the better place for a file you want to keep is outside this directory.
[`backup`](the-wallet.md#hw-backup) writes the same two files to `~/.hw/user-backups`,
where `hw` removes nothing.

> **Good to know**
>
> - **`preparetx` makes no copy of the labels, unless it has
>   `--tag-change`.** Nor do `preparesendall`, `preparesweep` and `bumpfee`.
>   The file of the labels holds only the transactions that are signed. So
>   the label and the tags of a pending transaction go into a copy once
>   `signtx`, `signsweep`, `send`, `sendall` or `sweep` signs the
>   transaction.
>   `preparetx --tag-change` makes a copy because it tags a change address,
>   and the file holds every tagged address.
> - **`sync` makes no copy.** In the file of the labels, a sync changes only
>   what the chain tells: the height, the fee and the value of a transaction,
>   and the locked coins that were spent. A sync after `importwallet` brings
>   all of that back.
> - **A `send` or a `sendall` that could not send its transaction makes no
>   copy.** The transaction stays signed and pending, with its label. The
>   [`broadcast`](payments.md#hw-broadcast) or [`deletetx`](transactions.md#hw-deletetx) that you run
>   next makes the copy.
> - **A wallet you delete disappears from the copies with time.** The copy
>   made right before `deletewallet` is the last one that holds it. The
>   copies made after later changes do not hold it, and they push out the
>   older ones with time, by the table above. To keep a wallet for good, run
>   [`backup`](the-wallet.md#hw-backup) before you delete it: `hw` never removes a file in
>   `~/.hw/user-backups`.
> - **After a deletion, the newest copy still holds what was deleted.** That
>   stays so until the next command that makes a copy. To bring back the
>   database as it is now from that copy, restore it and delete again.
> - **After a restore, the newest copy holds the database that was
>   replaced.** `hw` makes no copy of the restored database: the file you
>   restored from is that copy, so keep it. To have a copy of the restored
>   database in `~/.hw` too, run [`backup`](the-wallet.md#hw-backup).
> - **`hw` treats a file moved in from `user-backups` as one of its copies.**
>   A copy of the database or of the labels has the same form of name in both
>   directories. Once you move it into `auto-backups`, `hw` removes it when
>   no row of the table above keeps it.
> - **The copies stay with the database.** `auto-backups` is in `~/.hw`, next
>   to the database. When `~/.hw` is a
>   [link to another disk](configuration.md#keep-hw-on-another-disk), an encrypted one for
>   instance, the copies are on that disk too.
> - **The copies show every address of every wallet**, as a file of
>   `exportwallet` does. When `hw` creates `auto-backups`, it lets only you
>   enter the directory. It makes each copy readable by you alone.

## A damaged database

A copy of `~/.hw/portfolios.sqlite` that stopped halfway, a full disk or a
file put there by mistake can leave a file that SQLite cannot read. `hw`
then tells you so, and how to get your wallet back. Every command stops with
the same answer, and changes nothing:

```console
$ hw portfolios
The database /home/you/.hw/portfolios.sqlite is damaged: SQLite cannot read it
(database disk image is malformed). To put the newest backup in its place, run:

  hw restoredatabase /home/you/.hw/auto-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2.sqlite

restoredatabase first moves the damaged database into the directory
/home/you/.hw/broken-databases. hw showbackups shows the other backups.
```

The words between the parentheses are those of SQLite. The backup that `hw`
names is the newest copy of the database in `~/.hw/auto-backups` and
`~/.hw/user-backups`, by the time in its name. Two commands still run on a
damaged database: [`showbackups`](the-wallet.md#hw-showbackups), to see the other backups,
and [`restoredatabase`](the-wallet.md#hw-restoredatabase), to put one in place:

```console
$ hw restoredatabase ~/.hw/auto-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2.sqlite
The database was restored from /home/you/.hw/auto-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2.sqlite

wallet0  fingerprint bc560f95
  * portfolio0  created 21 Oct 2026  "Savings"
    portfolio1  created 28 Oct 2026

The damaged database it replaced was moved to /home/you/.hw/broken-databases/portfolios-2026-11-16T08-12-45.310Z.sqlite

Next, sync the wallet, to bring the history of the copy up to date:
  hw sync
```

`restoredatabase` asks nothing here, and makes no backup first: `hw` cannot
read what the damaged database holds. It moves the file instead, and deletes
nothing. Three steps bring the wallet back as it was:

```console
hw restoredatabase FILE     # the newest copy of the database
hw sync                     # its history, up to date
hw importwallet FILE        # the newest copy of the labels in ~/.hw/auto-backups
```

The last step matters when you changed a label, a tag or a contact after the
copy of the database was made. `hw` copies the database when a command adds a
wallet or a portfolio, and the labels after each change to them. So the
newest copy of the labels is often the newer one.

**The directory `broken-databases`.** The damaged database goes to
`~/.hw/broken-databases`, under the name of the database and the time of the
move, as in `portfolios-2026-11-16T08-12-45.310Z.sqlite`. The files that
SQLite keeps beside a database, `portfolios.sqlite-wal` and
`portfolios.sqlite-shm`, go with it under the same name. `hw` never reads the
directory again and never removes a file there. Delete the files once your
wallet is back.

**Why `hw` does not move the file at once.** `hw` could move a damaged
database aside as soon as it sees one, and start a new database. The next
command would then show a wallet without a portfolio, with no word of why. So
`hw` changes nothing until you run `restoredatabase`, and repeats its answer
until then. `restoredatabase` is also safer than a move by hand: a
`portfolios.sqlite-wal` left behind holds changes of the old database, and
SQLite would apply them to the new one.

**Without a backup of the database.** When `hw` has no copy of the database
in its two directories, its answer says so. It takes a backup you keep
elsewhere with `restoredatabase FILE`. Without one, it gives the commands that
move the database aside and create the wallet again, in two ways:

```console
$ hw portfolios
The database /home/you/.hw/portfolios.sqlite is damaged: SQLite cannot read it
(file is not a database). hw has no backup of it in the directories
/home/you/.hw/auto-backups and /home/you/.hw/user-backups.

With a backup kept elsewhere, run hw restoredatabase FILE, which first moves the
damaged database into the directory /home/you/.hw/broken-databases.

Without one, move the damaged database aside and create the wallet again:

  mv /home/you/.hw/portfolios.sqlite /home/you/.hw/portfolios-old.sqlite

Then, from the newest copy of its labels, which brings back the portfolios,
their labels and their tags:

  hw importwallet /home/you/.hw/auto-backups/portfolios-labels-2026-11-15T17-40-02.551Z-wallets-1-portfolios-2.jsonl
  hw sync
  hw importwallet /home/you/.hw/auto-backups/portfolios-labels-2026-11-15T17-40-02.551Z-wallets-1-portfolios-2.jsonl

The second importwallet sets the labels of what the sync found. Or, from the
mnemonic, which brings back the portfolios that were paid, without their labels:

  hw recover
```

The first way needs no mnemonic. [`importwallet`](wallets-and-portfolios.md#hw-importwallet) runs
twice because a label of a transaction or of an address that the new database
does not have yet waits for the [`sync`](wallets-and-portfolios.md#hw-sync) to find it. The second way
is [`recover`](wallets-and-portfolios.md#hw-recover). When `hw` has no copy of the labels either, it
gives the second way only. A database that another build of `hw` made, with
other tables, gets the same two ways: no backup of the database helps there,
since that build made the backups too.

> **Good to know**
>
> - **`hw` tells a damaged database by what SQLite says, and checks nothing
>   more.** A file that SQLite reads is taken as sound.
> - **Other failures of the database get a sentence too.** A full disk stops
>   the command with the words of SQLite, as in `SQLite could not use the
>   database /home/you/.hw/portfolios.sqlite (database or disk is full)`.
>   Nothing is moved then.
> - **`hw` must be able to write `~/.hw`, even for a command that only
>   reads.** SQLite keeps the journal of the database there, beside it. A
>   directory you may not write, such as one on a disk mounted read-only,
>   stops every command with `The folder /home/you/.hw cannot be written`.
>   A database file you may not write stops it with `The database
>   /home/you/.hw/portfolios.sqlite cannot be written`. Each sentence says
>   what to give the right to write to.

## A journal kept up to date

A journal is a text file that lists your transactions as accounting entries.
[ledger], the command-line accounting program, reads it and makes reports
from it. [`exportjournal`](the-wallet.md#hw-exportjournal) writes such a journal once, and
the file is out of date after the next sync. `hw` can keep a journal up to
date for you instead. The last question of the [setup](quick-start.md#set-up-hw) asks
whether you want it. `setconfig --journal` turns it on later:

```console
$ hw setconfig --journal
journal: true
Written to /home/you/.hw/config.toml
hw now keeps a journal for ledger at /home/you/.hw/portfolios.ledger
```

`hw` writes the journal to `~/.hw/portfolios.ledger` at once, next to the
database. It then writes the journal again after each command that changes
what it holds. The file is the one `exportjournal` writes, byte for byte.
Include it once in a journal of your own, and your reports are up to date
after every sync:

```
include ~/.hw/portfolios.ledger
```

| Command | What it changes in the journal |
|---|---|
| [`sync`](wallets-and-portfolios.md#hw-sync), [`recover`](wallets-and-portfolios.md#hw-recover) | The transactions of the chain: new ones, confirmations, and the ones replaced or dropped |
| [`label`](addresses.md#hw-label) | The name of an entry |
| [`tag`](tags.md#hw-tag), [`untag`](tags.md#hw-untag), [`renametag`](tags.md#hw-renametag), [`deletetag`](tags.md#hw-deletetag) | The tags of an entry, and the account a tag files a payment under |
| [`newcontact`](address-book.md#hw-newcontact), [`deletecontact`](address-book.md#hw-deletecontact) | The contact that an entry names. The tags of a contact can also file a payment under an account |
| [`importwallet`](wallets-and-portfolios.md#hw-importwallet) | Labels, tags and contacts of a file |
| [`deletewallet`](wallets-and-portfolios.md#hw-deletewallet), [`deleteportfolio`](wallets-and-portfolios.md#hw-deleteportfolio), [`restoredatabase`](the-wallet.md#hw-restoredatabase) | The portfolios the journal covers |
| [`setconfig`](wallets-and-portfolios.md#hw-setconfig) `--show-network`, `--hide-network` | The networks the journal covers |

No other command changes the journal. A payment you prepare, sign or send is
not in it yet. It enters the journal with the sync that finds it on the chain.

**The next command writes a journal that is missing.** Before each command,
`hw` looks for the file, and writes it when it is not there. So `hw` writes
the journal at your first command after the setup, after you set
`journal = true` in the configuration file by hand, and after the file was
deleted. Any command does this, even a listing. `hw` does not wait for a
sync, because ledger refuses a journal that includes a missing file.

**The next command also writes the journal again when its accounts changed.**
The table `journal-accounts` of the configuration file
[gives tags an account](the-wallet.md#hw-exportjournal), and you write it by hand. The
journal names these tags and their accounts in its first comment. Before each
command, `hw` compares that comment with the configuration file, and writes
the journal again when they differ. So a line you add to the table shows in
ledger after your next command, whatever the command.

`hw` does not write a journal that did not change, so the file keeps the time
of its last real change. `hw` puts the new file in place of the old one in
one step, so ledger never reads half a journal. `--journal` sets the key
`journal` of the [configuration file](configuration.md#configuration).

`hw setconfig --no-journal` turns the journal off, and `hw` removes the
file. If the file stayed, your own journal would still include it, and it
would fall further behind your wallet with each sync.

> **Good to know**
>
> - **The file belongs to `hw`, not to you.** `hw` replaces it without
>   asking. It never does that to a file you name. Do not edit the file, and
>   keep your own entries in your own journal.
> - **`hw` keeps no journal unless you ask.** The file tells your whole
>   history in plain text, so `hw` makes it readable by you alone.
> - **A journal that cannot be written does not stop a command.** The
>   command is still done, and `hw` warns on stderr that the journal is out
>   of date. `hw setconfig --journal` writes it again.
> - **Most commands leave a journal that is in place alone.** Any command
>   writes a journal that is missing, or one whose accounts differ from the
>   configuration file. Otherwise, only the commands of the table write the
>   journal again. A listing then reads no transaction for it.
> - **A journal turned off by hand stays where it is.** Only
>   `setconfig --no-journal` removes the file. Delete it yourself after you
>   set `journal = false` in the configuration file.
> - **The dates follow the time zone of the computer.** When the time zone
>   changes, the journal keeps the dates of the old zone. `hw` writes the
>   dates of the new zone at the next command that changes the journal.
> - **`hw` reads and writes the whole journal each time.** This takes longer
>   as the history grows. With many thousands of transactions, each command
>   of the table may take a second or so longer.
> - **The offline computer needs no journal.** It has no history to write.

## One command at a time

Only one `hw` command works on a database at a time. A second command on the
same database waits three seconds, then stops with the error "The database is
in use by another hw command".

## Scripts

`hw` runs in a script as it runs on a terminal. Give `--json` for an answer
that a program can read. The questions, the warnings and the status line go to
stderr, so stdout holds the answer alone. A listing or a help goes through no
pager when stdout is not a terminal. A transaction shown before a question
goes through none when the answer comes from a pipe or a file.

```console
hw preparetx ADDRESS:0.001 --fee-rate median --yes --json
hw bumpfee TXID --fee-rate high --yes --json
printf '%s\n%s\n' "$MNEMONIC" "$PASSPHRASE" | hw signtx NOSIGHASH --json
```

**An error is an answer too.** With `--json`, an error comes on stdout as a
JSON object, whose `"type"` is `"error"` and whose `"error"` holds the reason.
That holds for every error once `hw` has read the command line: those of the
command, and those before it runs, such as a database that cannot be opened
or that another `hw` command is using. A command line that `hw` cannot read
gets no JSON: stdout stays empty, and the error and the usage of the command
go to stderr.

**One form for each kind of value.** A script needs one parser for each:

- A time is text in UTC, to the second, such as `"2026-11-17T23:04:10Z"`. It
  is `null` when there is none: a transaction that is in no block has no
  time.
- An amount is a number of satoshis, whatever the unit of the screen.
- The `"type"` of a transaction is `"incoming"`, `"outgoing"`, `"internal"`
  or `"external"`: the words of the screen and of the spreadsheet, in lower
  case.
- Every key is in lower case, without a separator. A secret is under
  `"secret"` and nowhere else: the mnemonic or the shares that `newportfolio`
  made, and the master private key that `--show-master-key` asked for.

**The exit code.** `hw` exits with 0 when the command did what it was asked,
and with 1 when it did not. These are failures:

- an error, such as a command line `hw` cannot read;
- a command typed without the arguments it needs: `hw` shows the help of the
  command on stderr;
- a no to a question, or an input that ended before the answer;
- a signature that [`verifymsg`](messages.md#hw-verifymsg) finds not valid;
- a mnemonic that [`checkmnemonic`](wallets-and-portfolios.md#hw-checkmnemonic) finds does not match;
- a `sync` or a `recover` that left out a network because its server is down,
  or on another chain than at the last sync.

A help that you ask for is an answer: `hw --help`, `hw COMMAND --help` and
`hw` alone print it on stdout and exit with 0.

**The exit code does not give the reason.** `hw` has one code for every
failure. So a 1 from `verifymsg` or `checkmnemonic` means that the check did
not pass: its answer is no, or `hw` could not make the check, as with a file
it cannot read. A script that must tell the two apart gives `--json` and reads
stdout:

| stdout | What happened |
|---|---|
| `"type": "verifymsg"` and `"valid": false` | `hw` checked the signature, and it is not valid |
| `"type": "checked"` and `"result": false` | `hw` checked the mnemonic, and it does not match the portfolio |
| `"type": "error"` | `hw` could not make the check. `"error"` holds the reason |
| nothing | `hw` could not read the command line. The error is on stderr |

**Secrets come on the input.** No option takes a mnemonic, a passphrase or a
private key. An option would show them to the other users of the computer in
the list of processes, and keep them in the history of the shell. A script
writes them to the standard input of `hw` instead, one on each line. An empty
line means no passphrase. `printf` is built into the shell, so it shows them
in no list of processes either.

| Command | What it reads, one on each line |
|---|---|
| `newportfolio` | The passphrase, twice when it is not empty |
| `newportfolio --existing` | The mnemonic twice, then the passphrase, twice when it is not empty |
| `recover`, `checkmnemonic`, `signtx`, `send`, `sendall`, `signmsg` | The mnemonic, then the passphrase |
| `sweep`, `signsweep`, `preparesweep --key-file -` | The private keys, one or more on each line, to the end of the input |

The shares of a backup take the place of the mnemonic: one share on each
line, as many as the backup needs. `hw` reads them once, even for
`newportfolio --existing`. When `hw` cannot read a mnemonic, for example
because a word is mistyped, it asks for the mnemonic again. It also asks again
when a mnemonic or a passphrase does not match the portfolio of `signtx`,
`send`, `sendall` or `signmsg`. In a script the input has ended by then, so
the command stops with an error.

**The private keys of a sweep are the last thing a command reads.** A pipe
has an end, so `sweep`, `signsweep` and `preparesweep --key-file -` read the
keys from every line up to it, as they read a key file. The same file works
both ways:

```console
hw signsweep NOSIGHASH --key-file keys.txt
hw signsweep NOSIGHASH < keys.txt
```

No answer to a question can follow the keys on the input. `preparesweep` and
`sweep` ask about the dust coins after they have read them, so give
`--spend-dust` or `--leave-dust`. `sweep` then asks whether to sign and send,
so give it `--yes` too:

```console
hw sweep --sweep-to MYADDRESS --fee-rate median --leave-dust --yes --json < keys.txt
```

**A master private key takes the place of the mnemonic and the passphrase.**
It is one line: the key as [BIP32] writes it, which starts with `xprv`. `hw`
asks for no passphrase after it, because the passphrase is already part of
the key. `hw` reads it once, even for `newportfolio --existing`. A signer
that must sign without anyone typing can keep this key in a file:

```console
hw signtx NOSIGHASH < master-key.txt        # the file holds the key, on one line
```

- The master private key signs for one wallet, as the mnemonic and the
  passphrase of that wallet do. It does not give the mnemonic back, so it is
  not a backup of it. It gives nothing of the wallets that the same mnemonic
  makes with another passphrase.
- `hw` stores no key, so the file is yours to keep. Make it readable by you
  alone, on an encrypted disk.
- [`newportfolio --show-master-key`](wallets-and-portfolios.md#hw-newportfolio) prints the key of a
  new mnemonic, when it makes the mnemonic. For a wallet you have already,
  [`checkmnemonic --show-master-key`](wallets-and-portfolios.md#hw-checkmnemonic) asks for the
  mnemonic and the passphrase, and prints the key when they match. No other
  tool has to see the mnemonic.
- A key that starts with `tprv` is the same master key, as a tool set to a
  test network writes it. `hw` reads it for every network.
- `hw` refuses the private key of an account, which is derived from the
  master key and is not one.

A script or a file that holds a mnemonic or a master private key holds the
key to the funds. Keep it on the offline computer if you can, as
[Keep your funds safe](keep-your-funds-safe.md#keep-your-funds-safe) says.

**An error shows no private key.** An error quotes what was typed, and the
log of a script keeps it. When a private key is given by mistake where an
address, a hash or another word goes, `hw` writes `(a private key, not
shown)` in its place, on the screen and in `--json`. `hw` knows a key in WIF
and a minikey by their form, even with a typo. It cannot tell a key in 64
hexadecimal digits from the id of a transaction, so it shows that one.

**Options answer the questions.** Each question below has an option that
answers it in advance. Give every option that applies. A question that no
option answers reads the next line of the input. That may be the line of the
mnemonic, and the command then stops with an error. When the input has ended,
the question cancels the command, and the error names the option, as in `In a
script, --yes answers this question.`

| Question | Commands | Option |
|---|---|---|
| Which fee rate | `send`, `sendall`, `preparetx`, `preparesendall`, `bumpfee`, `sweep`, `preparesweep` | `--fee-rate` |
| A fee rate above 100 sat/vB | The same | `--yes` |
| The wallet is behind the chain | `send`, `sendall`, `preparetx`, `preparesendall`, `bumpfee` | `--yes` |
| Spend coins that do not all have the same tags | `send`, `sendall`, `preparetx`, `preparesendall`, `bumpfee` | `--yes` |
| Spend the coins worth less than their fee | `sendall`, `preparesendall`, `sweep`, `preparesweep` | `--spend-dust` or `--leave-dust` |
| Sign the sweep and send it | `sweep` | `--yes` |
| Add coins, replace the payments that spend the change, reduce what a lone recipient receives, or have several pay in equal shares | `bumpfee` | `--yes` |
| Send the transaction | `broadcast` | `--yes` |
| Replace the database with a copy | `restoredatabase` | `--yes` |
| Delete from the database | `deleteportfolio`, `deletewallet`, `deletetx`, `deletetag`, `deletecontact` | `--yes` |
| Replace the `--input` file | `signtx`, `signsweep` | `--yes`, or `--output` to write the signed file elsewhere |

**The setup reads its answers on the input.** When the input is not a
terminal, the [setup](configuration.md#the-setup) reads the answers to its questions from
it, one on each line: four lines, then the server of each network that the
first line chose. So a script that installs `hw` with two networks writes six
lines. An empty line takes the default of its question, which is the public
server for a network it has. When the first line names one network, the
setup does not ask for the default network, which is that network. The
script then writes no line for it: four lines in all.

```console
printf '%s\n' 'btc bch' btc bip84 yes '' none | hw   # the networks, the default network, the default type, a journal for ledger, the public server for btc, no server for bch
printf '\n\n\n\n\n\n' | hw                          # btc and bch, btc, bip44, no journal, the public server for both
printf '%s\n' btcreg '' '' http://localhost:3000/ | hw   # one network, which is the default: the default type, no journal, a server of your own
```

A setup whose input ends before the last answer writes nothing.

A script can also write `~/.hw/config.toml` itself, with the keys it wants.
`hw` is set up as soon as that file is there.

[`setconfig`](wallets-and-portfolios.md#hw-setconfig) without an option reads its answers on the
input in the same way. Their number depends on the networks that `hw` shows.
A script gives it options instead, which ask nothing:
`hw setconfig --unit sat`.

**Two questions have no option, on purpose.** In a script the input has ended,
so either one stops the command. The error says that no option answers the
question, and that it needs a person at a terminal.

- After a thousand used addresses in a row, `sync` and `recover` ask whether to
  keep looking. `recover` asks the same after every 20 portfolios it finds
  paid. A server that lies can report used addresses without end, so `--yes`
  does not answer this question. Run the command on a terminal then, to see
  what the server reports. Answer yes if the report is right for your wallet.
  A no keeps nothing of what the command found.
- `bumpfee` asks which recipient pays alone when equal shares would leave one
  below the dust limit. `--yes` picks no recipient. Run it on a terminal then,
  to choose who pays.

[BIP32]: https://github.com/bitcoin/bips/blob/master/bip-0032.mediawiki
[ledger]: https://ledger-cli.org/

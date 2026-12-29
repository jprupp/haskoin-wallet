# The command line

This page is part of the [manual of `hw`](README.md).

This page says what every command of `hw` shares: the help, the options that
every command takes, how you type an amount, how you name a transaction or a
coin, and how `hw` treats the files it writes.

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
          [--in-wallet FINGERPRINT] [--in-portfolio INT]
       hw COMMAND --help
       hw --version

Type hw --help for the list of commands.
$ hw sync --ful
Error: --ful is not an option of hw sync

Did you mean this?
    --full

Usage: hw sync [-n|--network NETWORK] [--full] [--new-chain] [--events]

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

On a terminal, a help goes through `less`, as a [listing](listings.md#listings) does. A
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

`--in-wallet` and `--in-portfolio` go before or after the command too, but not
with every command. They are for a program that runs `hw`, and you do not type
them. They name the portfolio that one command works in, in place of the
[active portfolio](wallets-and-portfolios.md#the-active-portfolio): see
[The portfolio a program names](scripts.md#the-portfolio-a-program-names).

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

## Files

**`hw` never overwrites a file.** `--output`, `--csv`, `exportwallet`,
`exporttx`, `backup`, `exportsheet`, `exportjournal`, `report` and
`mnemonicsheet` refuse a
file that exists, even one that appeared while the command ran. `signtx` and
`signsweep` replace their `--input` file only when you agree, by your answer
or with `--yes`. The only files `hw` removes are the older ones of its own
[automatic backups](the-wallet.md#automatic-backups).

```console
$ hw backup copy.sqlite
Error: The file copy.sqlite exists already, and hw never overwrites a file: give
another name, or delete it first
```

A link takes its name as a file does, even a link to nothing. A folder is
refused as a folder: give the name of a new file in it.

The exceptions are two files of `hw`'s own, which you do not name. The first
is the [journal it keeps](the-wallet.md#a-journal-kept-up-to-date) for ledger in `~/.hw`,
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

## One command at a time

Only one `hw` command changes the wallet at a time. A command that may change
the wallet takes a lock before it does anything, and keeps it until its last
write. So nothing of another command can come between two steps of a command.
A `send` for instance signs a payment, saves it, hands it to the server and
syncs, and no `switch` or `sync` runs in between.

**A second command waits three seconds.** It runs as soon as the first one
ends. When the first one still runs after three seconds, the second one stops:

```console
$ hw label portfolio "Savings"
The database is in use by another hw command; try again when it has finished
```

A command that stops with this error did nothing, so you can run it again.
While a command waits, Ctrl-C or a kill ends it at once, and it did nothing
then either. [Scripts](scripts.md#a-busy-wallet) says what a script does with
this error.

A command that waits at a question keeps the lock. When a command stops with
this error and you do not know why, look for another terminal where `hw` asks
for a mnemonic or for a yes.

**The lock is a file, `portfolios.sqlite.lock`, beside the database.** The file
is empty, and only you can read it. `hw` creates it and never deletes it. That
the file is there does not mean that a command runs: the system frees the lock
when the command ends, also when it is killed or crashes. So there is never a
lock to clean up. Do not delete the file: while commands run, two of them
could then change the wallet at the same time. A backup does not need it.

**The commands that only read the wallet do not wait.** These eleven answer
while another command runs, a long `sync` for instance:
[`portfolios`](wallets-and-portfolios.md#hw-portfolios),
[`showconfig`](wallets-and-portfolios.md#hw-showconfig),
[`addresses`](addresses.md#hw-addresses),
[`balances`](addresses.md#hw-balances), [`coins`](coins.md#hw-coins),
[`txs`](transactions.md#hw-txs),
[`activity`](transactions.md#hw-activity),
[`pendingtxs`](transactions.md#hw-pendingtxs), [`tags`](tags.md#hw-tags),
[`contacts`](address-book.md#hw-contacts) and
[`show`](addresses.md#hw-show) of a path, an address, a coin or a
transaction. They answer the same way on the screen, with `--json` and with
`--csv`, and say nothing of the other command.

**They show what the other command has stored.** A `sync` stores all that it
found as it ends. Until then, a listing shows the wallet as it was before the
sync. Run the listing again once the sync is done.

> **Good to know**
>
> - **Every other command waits, also one that changes nothing.**
>   `show` of a file, [`report`](the-wallet.md#hw-report),
>   [`backup`](the-wallet.md#hw-backup), [`fees`](payments.md#hw-fees) and the
>   exports wait as `label` does.
> - **The commands of the [indexer](indexer.md#the-indexer) do not keep the
>   lock.** `startindexer` may download for minutes, so it takes the lock only
>   for the moments when it reads the wallet. It waits for it then as `label`
>   does. `runindexer` takes no lock.
> - **The first command of a new database waits too.** `hw` creates the
>   database then, and that changes it.
> - **When the database is a link, the lock is beside the file that the link
>   leads to.** Two directories that link to one database then share one lock.
>   When the link changes while a command waits, the command stops with `The
>   database /home/you/.hw/portfolios.sqlite was the file ... when this command
>   started, and is the file ... now. The command did not run`.
> - **`hw` never changes the wallet without the lock.** When it cannot open
>   the file, the command stops with `The lock file
>   /home/you/.hw/portfolios.sqlite.lock could not be opened:` and the reason
>   of the system. The command did nothing. The one exception is
>   `startindexer` after its question: it may have set up the index by then,
>   and says so, with `the accounts that the indexer follows were not written.
>   What startindexer did before that stays done`. Run it again once the file
>   can be opened.
> - **A program that is not `hw` does not know this lock.** When such a program
>   holds the database, as a tool that opens SQLite files can, a command that
>   may change the wallet stops with `A program that is not an hw command holds
>   the database /home/you/.hw/portfolios.sqlite, so this command stopped: what
>   it saved before that, if anything, stays saved`. Close that program. After
>   a command that sends, look at [`pendingtxs`](transactions.md#hw-pendingtxs)
>   and [`txs`](transactions.md#hw-txs) before you send again.

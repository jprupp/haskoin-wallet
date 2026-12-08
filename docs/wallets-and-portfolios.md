# Wallets and portfolios

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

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
see [Scripts](using-hw.md#scripts). `hw` shows it here, where the mnemonic is made, so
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
[active one](using-hw.md#the-active-portfolio), where the commands work. A portfolio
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
[What a portfolio holds](using-hw.md#what-a-portfolio-holds) lists these twelve accounts.
You never create an account afterwards. The options `--network` and `--type`
of a command, such as `receive`, choose the account.

The answer counts only the accounts on the
[networks `hw` shows](using-hw.md#shown-and-hidden-networks), and names the types of each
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
```

`recover` checks the portfolios in order from `portfolio0`. For each one, it
asks the servers about the receiving addresses of every account: on every
network that has [a server](configuration.md#a-server-for-each-network), and of both types of
address. When any
account of a portfolio was ever paid, it creates the whole portfolio, with
every account, and syncs it. It finds whole portfolios rather than single
accounts, so the wallet it brings back is ready on every network, like a new
wallet.

The search covers every network that has a server, whatever
`default-network` says. A mnemonic often has funds on both chains: every
mnemonic that held Bitcoin before the fork of 2017 does. A search of one
network would miss the other.

`recover` asks nothing about a network without a server, so it cannot find
funds there. A network has a server only when you gave it one: in the setup,
for the networks you chose, or with
[`setconfig --host`](#hw-setconfig). So before you run `recover`, give a
server to each network that the mnemonic may have been used on.
[`showconfig --host`](#hw-showconfig) shows the servers of the networks that
`hw` shows. `recover` names the shown networks without a server. It says
nothing of a hidden network without a server.

The search covers the [hidden networks](using-hw.md#shown-and-hidden-networks) that
have a server too.
`recover` still finds, creates and syncs a portfolio that was paid on a hidden
network only. The answer does not name the hidden networks as searched. It
reports no sync and no funds on them. It does not say when the server of one
is down or missing. It does name the hidden networks that a portfolio of the
wallet is used on, under the syncs, and then gives the command that shows
them. Without these lines, a portfolio that was paid on a hidden network only
would be recovered with nothing to show for it. Here `hw` shows `btc` only,
and the mnemonic was paid on `bch`:

```console
$ hw recover
Recovered portfolio0 of wallet0
portfolio0 of wallet0 is the active portfolio: the commands work in it.

portfolio0  nothing on btc

portfolio0  used on bch, which is hidden

To show bch:
  hw setconfig --show-network bch
```

A portfolio is used on a network when it has addresses or coins there. The
line gives no amount: show the network to see what the portfolio holds. With
`--json`, the key `usedonhidden` lists these portfolios, each with the names
of its hidden networks under `networks`.

`recover` adds the portfolios to the wallet of the mnemonic. It finds that
wallet by the fingerprint of its master key, or creates it when the database
does not have it. A new wallet gets its `portfolio0` whether that portfolio
was paid or not, since a wallet always has `portfolio0`. `recover` skips the
portfolios the wallet has already. A fingerprint is four bytes, so two
mnemonics may share one. When the database has a wallet with the fingerprint
of the mnemonic but with other keys, `recover` refuses, and nothing changes.

In a database without any portfolio, the first portfolio `recover` creates
becomes the [active one](using-hw.md#the-active-portfolio). That is `portfolio0` of the
new wallet, even when only a later portfolio was paid. `recover` then prints,
as the next step, the `switch` command to the first portfolio it found paid.
In a database that has an active portfolio, that portfolio stays active.
`recover` says so, and prints the same next step.

The search stops after 10 portfolios in a row where nothing was found.
`--portfolio-gap` sets another number. [BIP44] says to stop at the first
unused account. `hw` looks further, because you may have created a portfolio
on an offline computer and never paid it, and then paid a later one. After a
thousand used addresses in a row, `recover` asks whether to keep looking, as
[`sync`](#hw-sync) does. On a terminal, a status line says which portfolio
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
>   the others. It does not search a network without a server, shown or
>   hidden, and finds no funds there.
> - **A network whose server is down is an error.** `recover` says so,
>   searches the other networks, then exits with an error. It cannot find a
>   portfolio that was paid on that network only. Run `recover` again once the
>   server answers. The second run skips the portfolios found the first time.
> - **A hidden network whose server is down is no error.** `recover` says
>   nothing about it. It cannot find a portfolio that was paid on that network
>   only. Show the network and run `recover` again if you expect funds there.
> - **A portfolio found on a hidden network has no amounts to show.**
>   `recover` creates it and says which hidden network it is used on.
>   `portfolios` shows it without a line for that network, and writes
>   `nothing on the shown networks` when it has no other.
>   [`setconfig --show-network`](#hw-setconfig) shows what it holds there.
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
[Scripts](using-hw.md#scripts) says how a script tells the two apart. When the mnemonic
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
passphrase: see [Scripts](using-hw.md#scripts).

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
its labels and its [tags](using-hw.md#tags-on-addresses-and-transactions), then the
[address book](using-hw.md#the-address-book).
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
| `--portfolio N` | `portfolioN` of the wallet of the [active portfolio](using-hw.md#the-active-portfolio), without the address book |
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
older ones ([Automatic backups](using-hw.md#automatic-backups)). [`backup`](the-wallet.md#hw-backup)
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
[tags](using-hw.md#tags-on-addresses-and-transactions) of a file to the database. The file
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
[active one](using-hw.md#the-active-portfolio). That is `portfolio0` of the file, as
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

**Labels that the file replaces.** A label of the file replaces the label
that an address, a transaction or a contact has in the database. So a copy of
the labels puts back a label that you changed since. When the import replaces
a label, a `Labels replaced` line counts them:

```console
$ hw importwallet wallet.jsonl
...
Labels set: 1 address, 1 transaction
Labels replaced: 1 address
```

To see which labels would go, run [`show`](addresses.md#hw-show) on the file first: it
names each label that the import would replace. A record that has the label
of the database already replaces nothing, and a record without a label leaves
the label as it is. A wallet or a portfolio follows the opposite rule: it
keeps the description it has, as Good to know, below, explains. `--json`
gives the counts as `addresslabelsreplaced`, `txlabelsreplaced` and
`contactlabelsreplaced`.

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
[rules of `hw`](using-hw.md#tags-on-addresses-and-transactions). When the file tagged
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
[address book](using-hw.md#the-address-book), each on its network. It adds a contact that
the address book does not have. A contact that the address book has takes the
label of the file, when the file gives one, and gets the tags of the file
besides its own. So you can bring a deleted contact back: import the copy of
the labels that `hw` made before the [`deletecontact`](address-book.md#hw-deletecontact).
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
>   `1 label of a portfolio that keeps its own`. `--json` counts them as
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
> - **A file without any record is refused.** A key alone and a descriptor on
>   a line are such files. `importwallet` stops with an error and changes
>   nothing. In a file that does hold records, a line that is not one is
>   counted, and the import goes on.

## `hw portfolios`

Shows every wallet, and under each wallet its portfolios with their balances.
A wallet is the master key of one mnemonic, and a portfolio holds the accounts
of a wallet that have the same account index
([Where a command works](using-hw.md#where-a-command-works)).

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
[active one](using-hw.md#the-active-portfolio), or a space, then its name and its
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
`Balance: not synced`, in place of the amounts and the coins. `--tabular`
writes `not synced` under the total, and leaves the other amounts and the
coins empty. `--csv` leaves them all empty. With `--json`, each network has
the key `synced`, which is then `false`: its balances are all zero, and say
nothing of what the portfolio holds. [`switch`](#hw-switch) and
[`label`](addresses.md#hw-label) show a portfolio the same way.

On `btc`, each figure adds up the `bip44` account and the `bip84` account,
since a payment spends both. A network that the portfolio never used has no
line, so a portfolio with twelve accounts still takes a few lines. A
portfolio that has no line of a network has one line in their place. It reads
`no addresses yet` for a portfolio that was never used. It reads
`nothing on the shown networks` for a portfolio that has addresses or coins on
[hidden networks](using-hw.md#shown-and-hidden-networks) only. With `--json`, each
portfolio has the key `usedonhidden`, which is `true` when the portfolio has
addresses or coins on a hidden network. It names no network.

`portfolios` lists every portfolio of every wallet, whichever one is active.

`--verbose` keeps the line of each wallet, and shows every detail of each
portfolio under it. It gives the time the portfolio was created. It lists
every [shown network](using-hw.md#shown-and-hidden-networks) of the portfolio, each with
its total, its spendable and unspendable amounts, its confirmed and
unconfirmed balances, its coins and its addresses. The confirmed
and the unconfirmed balances are those that the server gave at the last sync.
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
[CSV file](using-hw.md#listings). Its columns are the wallet, the portfolio, the network
and the types of the accounts of the portfolio there, `Active`, the
description of the portfolio and that of its wallet, the paths of its accounts,
the total it holds, what it can spend, its confirmed and unconfirmed balances,
its coins and addresses, and when the portfolio was created. `Active` says
`yes` for the active portfolio, and `no` for the others. The file holds no key
and no descriptor. With them, anyone who gets the file could see every address
and every payment of the portfolio. `--json` says whether each portfolio is the
active one, as `"active": true` or `false`. It gives the amounts of each
network under `"balance"`, in satoshis: `total`, `spendable`, `confirmed` and
`unconfirmed`.

```console
hw portfolios
hw portfolios --verbose                     # the descriptors, for another wallet
hw portfolios --tabular
hw portfolios --csv portfolios.csv
hw portfolios --unit sat
```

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
[active one](using-hw.md#the-active-portfolio). The commands work in that portfolio from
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
[What each command takes](using-hw.md#what-each-command-takes).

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
   the others. A hidden network is left out of every answer, and no command can
   name it. It is not lost. hw keeps it up to date when it has a server, and you
   can show it later.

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
   https://api.haskoin.com/btc/. Type none for no server: sync then leaves btc
   alone.

Server of btc, or none [https://api.haskoin.com/btc/] 
```

The brackets hold the server that `hw` has now, and Enter keeps it. For a
network without a server, they hold `none`, also when the public server has
that network: a network that you have just checked in the first question
has no server yet. The question gives the address of the public server, for
you to type if you want it. `setconfig` never takes it by itself, since Enter
must change no setting. Enter then writes `none` for that network, which says
the same as no line in the file.

The last two questions follow the servers, so their numbers depend on how
many networks `hw` shows:

| | Question | Key it sets | Option that sets it too |
|---|---|---|---|
| 1 | Which networks do you work with? | `shown-networks` | `--show-network`, `--hide-network` |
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
| `--compact`, `--verbose` or `--tabular` | The [view of the listings](using-hw.md#listings) | `listing-view` |
| `--reverse` or `--no-reverse` | Whether the [listings](using-hw.md#listings) list their rows in the reverse order on the screen | `listing-reverse` |
| `--show-network NET`, `--hide-network NET` | The [networks `hw` shows](using-hw.md#shown-and-hidden-networks) | `shown-networks` |
| `--journal` or `--no-journal` | Whether `hw` keeps a [journal for ledger](using-hw.md#a-journal-kept-up-to-date) up to date | `journal` |
| `--host NETWORK=URL` | The [server of a network](configuration.md#a-server-for-each-network): the full address of its haskoin-store, or `none` for no server | `host-btc`, and the key of each network |

```console
hw setconfig --type bip84                  # give out native SegWit addresses
hw setconfig --network bch                 # work on Bitcoin Cash
hw setconfig --unit sat                    # show and read amounts in satoshis
hw setconfig --tabular                     # show the listings as tables
hw setconfig --reverse                     # list the oldest transaction first
hw setconfig --network bch --type bip84    # two defaults at once
hw setconfig --show-network btctest4       # show a hidden network
hw setconfig --hide-network bch            # hide a network
hw setconfig --journal                     # keep a journal for ledger up to date
hw setconfig --no-journal                  # keep no journal, and remove its file
hw setconfig --host btcreg=http://localhost:3000/    # a server of your own
hw setconfig --host bch=none               # no server for Bitcoin Cash
```

It answers with the keys it wrote:

```console
$ hw setconfig --network bch --type bip84
default-network: bch
default-type   : bip84
Written to /home/you/.hw/config.toml
```

`--show-network` and `--hide-network` change the list of the networks that `hw`
shows. You can give each one several times, and both in one command. The answer
gives the whole list, as the file now has it:

```console
$ hw setconfig --show-network btctest4
shown-networks: btc, bch, btctest4
Written to /home/you/.hw/config.toml
```

A network that you show has no server until you give it one, so `sync` does
not look at it yet. Give it its server with `--host`, in the same command if
you like:

```console
$ hw setconfig --show-network btctest4 --host btctest4=https://api.haskoin.com/btctest4/
shown-networks: btc, bch, btctest4
host-btctest4 : https://api.haskoin.com/btctest4/
Written to /home/you/.hw/config.toml
```

`--journal` makes `hw` keep a journal of your transactions for [ledger], the
command-line accounting program. `hw` writes the journal again after each
command that changes it. `--no-journal` turns the journal off, and `hw` removes
the file. [A journal kept up to date](using-hw.md#a-journal-kept-up-to-date) tells the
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
The word `none` in place of the address leaves the network without a server.
You can give the option several times, once for each network, and also for a
hidden network, since `sync` works on a hidden network that has a server. The
answer gives each key it wrote:

```console
$ hw setconfig --host btcreg=http://localhost:3000/ --host bchreg=none
host-btcreg: http://localhost:3000/
host-bchreg: none
Written to /home/you/.hw/config.toml
```

`setconfig` leaves the rest of the file as it is, your comments too:
[The configuration file](configuration.md#the-configuration-file) says how.
[`showconfig`](#hw-showconfig) shows the settings as they are now. Other
sections say what each setting does:

- [The two options](using-hw.md#the-two-options): the network and the type.
- [Shown and hidden networks](using-hw.md#shown-and-hidden-networks): what hiding a
  network does.
- [Amounts](using-hw.md#amounts) and [Listings](using-hw.md#listings): the unit and the view.
- [Automatic backups](using-hw.md#automatic-backups): the copies of the database and of
  the labels.
- [A server for each network](configuration.md#a-server-for-each-network): the servers.
- [Configuration](configuration.md#configuration): the requests at once and the gap.

> **Good to know**
>
> - **The portfolio is no setting.** The commands work in the active
>   portfolio, which the database keeps. [`switch`](#hw-switch) changes it.
> - **The default network is always shown.** `setconfig` refuses a hidden
>   network as the default, and refuses to hide the default network. Give
>   both options in one command: `hw setconfig --show-network btctest4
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
>   keeps `none`, and `setconfig` never chooses the public server for you.
> - **The questions ask about the servers of the shown networks only.** A
>   hidden network keeps its server. `--host` changes it.
> - **A server must be a web address.** `--host`, the questions and the
>   configuration file refuse an address that does not start with `http://`
>   or `https://`, since `hw` can send a request to no other. They take the
>   word `none`, for no server.
> - **`--host` takes one address for each network.** `setconfig` refuses the
>   same network given twice.
> - **`setconfig` does not ask the server.** It writes the address as you
>   gave it. [`sync`](#hw-sync) checks that a haskoin-store of that network
>   answers there.
> - **A journal that a question turns on is written at once**, as with
>   `--journal`. One that a question turns off is removed.
> - **Showing a shown network changes nothing.** Neither does hiding a hidden
>   one. `setconfig` writes the list and shows it, without an error. It
>   refuses the same network given to both options.
> - **The help names every network under `--show-network` only.** The help of
>   `--network` names `btc` and `bch`, the two networks that are checked when
>   the setup starts.
> - **A default of `bip84` leaves Bitcoin Cash on `bip44`.** The networks of
>   Bitcoin Cash have `bip44` addresses only, whatever `default-type` says.
> - **An option still wins for one command.** `hw txs --verbose` or
>   `hw txs --unit btc` shows that one listing its own way, whatever the
>   defaults say.
> - **`hw setconfig --help` does not list `--unit`.** It is one of the
>   [options of every command](using-hw.md#options-of-every-command), which `hw --help`
>   lists. It goes before or after `setconfig`, as with any command.
> - **Each computer has its own settings.** They are in the
>   configuration file, not in the database. The file of `exportwallet` does
>   not carry them.

## `hw showconfig`

Shows the settings that [`setconfig`](#hw-setconfig) writes, and the
[active portfolio](using-hw.md#the-active-portfolio). It shows the settings as `hw` reads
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
shown-networks     : btc, bch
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
`setconfig`, without a value. The view, the reverse order and the networks
have one option each here, where `setconfig` has several. So have the
servers: `--host` shows the server of each network that `hw` shows. The two
automatic backups, the requests at once and the gap have no option of
`setconfig`, and none here: `showconfig` without an option shows them.

| Option | What it shows | Key |
|---|---|---|
| `--network` | The default network | `default-network` |
| `--type` | The default type of address | `default-type` |
| `--unit` | The unit of the amounts | `unit` |
| `--view` | The [view of the listings](using-hw.md#listings) | `listing-view` |
| `--reverse` | Whether the [listings](using-hw.md#listings) are reversed | `listing-reverse` |
| `--shown-networks` | The [networks `hw` shows](using-hw.md#shown-and-hidden-networks) | `shown-networks` |
| `--journal` | Whether `hw` keeps a [journal for ledger](using-hw.md#a-journal-kept-up-to-date) | `journal` |
| `--host` | The [server of each network](configuration.md#a-server-for-each-network) that `hw` shows | `host-btc`, and the key of each network |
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
or `false`, `shown-networks` is a list such as `["btc", "bch"]`, and `gap` is
a number. `setconfig --json` gives the keys it wrote the same way. The key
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
>   [option of every command](using-hw.md#options-of-every-command), and changes
>   nothing here.
> - **A key that the file does not have shows its default.** `showconfig`
>   shows the value that `hw` works with: the value of the key, or else the
>   default that the [configuration table](configuration.md#configuration) gives.
> - **`--host` shows the servers of the shown networks only.** A hidden
>   network may have a server too, and `sync` then asks it. Its key is in
>   [the configuration file](configuration.md#the-configuration-file). A network whose key
>   is not in the file has no server.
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
[active portfolio](using-hw.md#the-active-portfolio). It deletes a portfolio only when all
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

`--yes` answers the question in advance, for [scripts](using-hw.md#scripts).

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
>   [automatic backups](using-hw.md#automatic-backups). Its answer names the two files.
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
answers the question in advance, for [scripts](using-hw.md#scripts).

Before it deletes, `hw` copies the database and its labels into
`~/.hw/auto-backups`, with its other [automatic backups](using-hw.md#automatic-backups),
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
by [the rules for those](using-hw.md#automatic-backups): newer copies push them out with
time. To keep the wallet for good, run [`backup`](the-wallet.md#hw-backup) before you
delete it.

The other wallets keep their names. When `wallet0` is deleted, `wallet1` is
still `wallet1`, and the next new wallet becomes `wallet0` again.

`deletewallet` also removes the blank sheet that
[`newportfolio`](#hw-newportfolio) wrote for the wallet in
`~/.hw/mnemonic-sheets`. A sheet you printed is yours to keep.

`deletewallet` refuses the wallet of the
[active portfolio](using-hw.md#the-active-portfolio) while the database has another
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
>   other [automatic backups](using-hw.md#automatic-backups) made before the deletion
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
```

`sync` covers every portfolio of every wallet, on every network, the test
networks included, whichever portfolio is active. A portfolio has an account on
each network, and a payment may arrive on any of them. So `sync` also sees a
payment to a portfolio that you are not working in. `--network` syncs one
network only.

`sync` also works on a [hidden network](using-hw.md#shown-and-hidden-networks) that has
a server, so that the network is up to date the day you show it. Its answer
leaves the hidden networks out: it shows nothing for a hidden network, and
does not say that the server of one is down or missing.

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

Each portfolio and network that holds something, or where something changed,
gets a few lines of its own: the total that the portfolio holds there and what
it can spend of it, as [`portfolios`](#hw-portfolios) gives them, the block it
is synced to, and what changed. The networks where a portfolio holds nothing
and nothing changed share one line. So do the networks without
[a server](configuration.md#a-server-for-each-network). With several wallets in the database,
each line names the wallet of its portfolio, as in `portfolio0 of wallet0
btc`. In this example, the database has one wallet, and `hw` shows `btc`,
`bch`, `btctest4` and `btcreg`:

```console
$ hw sync
portfolio0  btc
  total 0.00150000 btc, spendable 0.00150000 btc, 3 coins
  synced at block 975304
  1 transaction and 1 coin updated

portfolio0  nothing on bch and btctest4
portfolio1  nothing on btc, bch and btctest4

No server set for: btcreg. To set one: hw setconfig --host NETWORK=URL
```

A transaction counts as updated when `sync` finds it new or in another block.
It also counts when the network replaced or dropped it, and `txs` then shows it
as dead.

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
- When you sent the transaction and the server no longer knows it, `sync` sends
  it again.
- When another transaction spent one of its coins, `sync` marks it in conflict.
  It does the same when one of its coins is gone, as after a reorganization
  that removed the payment the coin came from.

The server may answer that it did not publish a transaction that `sync` sent
again. `sync` then goes on, and names the transaction with what the server
said:

```console
$ hw sync
portfolio0  btc
  total 0.00100000 btc, spendable 0.00100000 btc, 1 coin
  synced at block 975310
  3f2a9c1e not sent again: The store at https://api.haskoin.com/ refused the transaction: The transaction spends an output that a confirmed transaction has spent: 3b273748d0c04a80d77cc5530af411b3b907480b5d25f1146ae684dd9ef753ab:0 by 747fbb653f5e226ed66c8b59d2d60c90c342dd6b641bd64f4a02b553c8303964

Next, delete the pending transaction that was not sent again, to free its coins:
  hw deletetx 3f2a9c1e
```

The server may also take the transaction and then not list it: its node
refused the transaction and gave the server no reason. So `sync` waits up to
ten seconds for the server to list what it sent again, and counts as sent
again only what the server lists. It names each transaction that is still
missing in the same way, on one line:

```console
  3f2a9c1e not sent again: The transaction was handed to the network but the store has not seen it after 10 seconds. A node says nothing of a transaction it refuses, so its fee may be too low for the network
```

The transaction stays pending, and holds its coins, until you delete it. Only
you know whether to give it up: the same transaction may be worth sending
again later, when the fees of the network are lower for example.

`--full` downloads the data of the portfolios again and writes it anew. Use it
if the wallet shows something wrong. It keeps labels, locked coins and pending
transactions. A reorganization of the chain does not need it: `sync` sees one
by itself.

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
portfolio0  nothing on bch

btc  not synced: The store at http://localhost:3000/ has reached block 412230 of
btc only, and the wallet synced as far as block 975304. A store that is new or
still reads the chain is that far behind, and so is another server than the one
of the last sync. hw did not sync btc with it. If the chain of this store is the
right one, as after a test network was reset, follow it with:
  hw sync --network btc --new-chain
```

Wait for the server to catch up, or correct its address with
[`setconfig --host`](#hw-setconfig), and run `sync` again.
`--new-chain` is for the day the chain of the server is the right one, which
happens on a test network that was reset, and on a regtest chain that you
started again. It follows the server on the network that `--network` names,
and downloads everything again as `--full` does. The transactions that the new
chain does not have are then shown as dead.

On a terminal, a status line says what `sync` is doing while it works, with a
bar for the steps whose size it knows. The line starts with the network whose
server `sync` is checking. It also names the hidden networks as `sync` works on
them, since it says what you are waiting for. With several wallets in the
database, it names the wallet of each portfolio too. The line goes to stderr
and is gone when `sync` ends, so scripts never see it.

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
>   `hw setconfig --host NETWORK=none`.
> - **A store of another network is an error.** A haskoin-store says which
>   network it has. When that is not the network `hw` asks about, `sync`
>   leaves out that network and names both. The addresses of two test
>   networks of a coin look the same, so `hw` would otherwise show the
>   payments of one network as those of the other.
> - **A network whose server is down is an error.** `sync` leaves out that
>   network and says why. It still syncs the other networks, then exits with
>   an error, so that a script can tell.
> - **A hidden network whose server is down is no error.** `sync` says nothing
>   about it, and exits as a success when the shown networks are synced. You
>   asked not to hear about that network. `sync` updates it the next time its
>   server answers.
> - **`sync --network` refuses a hidden network.** Show the network first.
>   `sync` without the option already syncs it, when it has a server.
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
> - **`sync` asks after a thousand used addresses in a row** whether to keep
>   looking, since a server that lies reports them without end. Answer yes if
>   the wallet was used that much. A no is for a report you do not believe:
>   `sync` stops, and keeps nothing of what it found. A `sync` that cannot ask
>   stops there.
> - **`sync` sends again what you sent.** When the server no longer knows a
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
>   [address book](using-hw.md#the-address-book), `sync` ends with that contact and the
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

[BIP32]: https://github.com/bitcoin/bips/blob/master/bip-0032.mediawiki
[BIP39]: https://github.com/bitcoin/bips/blob/master/bip-0039.mediawiki
[SLIP39]: https://github.com/satoshilabs/slips/blob/master/slip-0039.md
[BIP44]: https://github.com/bitcoin/bips/blob/master/bip-0044.mediawiki
[BIP 329]: https://github.com/bitcoin/bips/blob/master/bip-0329.mediawiki
[BIP 380]: https://github.com/bitcoin/bips/blob/master/bip-0380.mediawiki
[ledger]: https://ledger-cli.org/

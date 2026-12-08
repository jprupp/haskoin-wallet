# Listings

This page is part of the [manual of `hw`](README.md).

Six commands list what the wallet holds: `portfolios`, `addresses`, `balances`,
`coins`, `txs` and `pendingtxs`. [`contacts`](address-book.md#hw-contacts) lists the
[address book](address-book.md) the same way, with the same views and
options. This page explains what the listings share: their views, their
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
[shown network](wallets-and-portfolios.md#shown-and-hidden-networks), and `addresses` also has one for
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

**Tags.** A [tag](tags.md) is a word you put on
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
| `txs`, `pendingtxs` | The transactions that have the tag. `--address-tag TAG` shows the transactions that spend from or pay an address of their portfolio that has the tag. It also shows those that pay a contact of the [address book](address-book.md) that has the tag, or that such a contact paid. You can combine the two options: the listing shows a transaction that matches any one of them. | The transactions left to sort: those that have no tag, and that neither pay a contact that has a tag nor were paid by one |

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
[short id](command-line.md#short-ids). Amounts are whole numbers of satoshis, whatever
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
  of a contact of the [address book](address-book.md) is `Contact label`.
  The [tags](tags.md) come right after the label,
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

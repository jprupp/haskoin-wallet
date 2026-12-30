# Transactions

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

## `hw txs`

Lists the transactions of the active portfolio, grouped by network, as of the
last sync. `--network` shows one network only. On each network, the
transactions are listed in the order of the chain, the newest first. The
unconfirmed ones come first, each above the ones it spends from. The confirmed
ones follow, by their block and their place in it. A block of Bitcoin keeps a
transaction after the ones it spends from. A block of Bitcoin Cash is sorted by
txid, so there a transaction may come before one it spends from: `txs` then
lists it above that one, and leaves the others in their place. With `--json`,
`position` under `block` gives the place in the block, so on Bitcoin Cash it
does not always give the order of the rows. The balance of the portfolio
changed in the order of `txs`. So the balance beside each transaction is a
balance that the portfolio really held. `--reverse` lists the same rows from
the last to the first: the oldest transaction comes first and the unconfirmed
ones last, each with the same balance. [`show TXID`](addresses.md#hw-show) shows one
transaction in full.

**Before the first sync.** Until the portfolio has synced on a network, `hw`
knows nothing about its addresses there, and has no transaction to list. When
the portfolio has addresses on such a network, the listing shows one line for
it, in every view, and no transaction:

```console
$ hw txs
portfolio0  btc  not synced
```

`not synced` does not mean that nobody paid the addresses
([`addresses`](addresses.md#hw-addresses) says more). With `--json`, the group of such a
network has the key `synced`, which is then `false`, and no transaction. A
`--csv` file has no row for it. A network where the portfolio has no address
has no line.

`txs` shows a transaction as the portfolio sees it, whichever accounts of the
portfolio it touches. A transaction that spends `bip44` and `bip84` coins
together is one transaction, with one amount. In the compact view, each
transaction takes two lines:

1. Its [short id](command-line.md#short-ids), the first 8 digits of its txid, then its time,
   in the time zone of the computer, its amount and its status, then its
   [tags](tags.md).
2. The balance of the portfolio on the network after the transaction, then what
   the transaction is for.

The second line says what the transaction is for in the words below. The last
column of the table uses the same words.

- A payment received names the address that was paid, by its type and its
  path. Then comes the label of the payment, or else the label of the address,
  as in `at bip84/0/3 "Salary"`. A change address has no label, and says
  `change address` instead.
- A payment you made gives its label, or else the address it pays, as in
  `to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU`.
- A payment to a contact of the [address book](address-book.md) always gives
  the address, underlined on a terminal. Then comes the label of the payment,
  or else the label of the contact, as in
  `to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord"`. When the contact has no
  label either, the line says `address book` there. A payment that also pays
  other addresses names the contact first, whichever gets more, so that a name
  you know is never among the `and 1 more`. Between two contacts, the line
  names the one that the payment pays the most.
- A payment to another portfolio of the wallet names the address it pays by
  its path and its portfolio, then gives its label, as in
  `to bip84/0/5 of portfolio1 "Savings"`. See
  [Paths of another portfolio](wallets-and-portfolios.md#paths-of-another-portfolio).
- When the transaction pays other addresses too, the line says how many, as in
  `and 2 more`. In a payment received, it counts the other addresses of the
  portfolio only, as the verbose view lists them. When lines below the second
  one name some of these addresses, the count ends the last of those lines,
  and counts only the addresses that no line names.

Each contact of the address book that the second line does not name takes a
line of its own below it, with its address, underlined, and its label. A
contact that the transaction pays follows the word `to`, the one paid the
most first. A contact that paid the transaction follows the word `from`, as in
`from 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord"` below a payment received.
So the listing names every contact you paid, or that paid you. The line gives
the label of the contact even when the transaction has a label. An address in
full with its label would make the second line too long. A row of the table
is one line: these contacts follow in its last cell, each after a comma.

As in every view, the type comes before the path, because each account of the
portfolio on a network has an address at `/0/3`. `txs` cuts nothing in the
line, not even a long label or address. On a terminal, the addresses of the
wallet and their labels are blue, which sets them apart from the addresses of
others.

The tags of the transaction end the first line, each between brackets, as in
`3 confirmations  [salary]`. The first line is about the transaction, and the
lines below are about its addresses. So a tag on the first line is always a
tag of the transaction. A tag on a line below is a tag of the address beside
it, which only a listing with `--address-tag` shows. The line of a tagged
transaction can be wider than 80 columns. On a terminal, the tags that do not
fit go to the next line, as [the width of the screen](listings.md#listings) says.

The amount has a plus sign when funds come in. The status counts the
confirmations up to `999+ confirmations`. An unconfirmed transaction shows its
fee rate too: its fee over its size, in satoshis per virtual byte. A rate that
is not a whole number shows one decimal, as in `8.6 sat/vB`. The decimal is
cut, not rounded up, so a rate just below 1 never reads as 1, which is the
lowest rate many nodes take.

The balance beside the newest transaction is what the portfolio holds on the
network now, confirmed or not. A dead transaction is one that was replaced, or
dropped from the network. It shows no balance, and the balances do not count
it.

When another transaction replaced a dead transaction, the second line of the
dead one starts with the short id of its replacement. Here
[`bumpfee`](payments.md#hw-bumpfee) replaced a payment with one that pays a higher fee,
and the replacement waits for a block:

```console
2b69e4f4  14 Nov 2026 23:13     -0.00024520 btc  unconfirmed, 20 sat/vB
  balance 0.00025480 btc, to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU
89c70fb2  14 Nov 2026 23:02     -0.00022260 btc  dead
  replaced by 2b69e4f4, to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU
```

The note `replaced by` tells you whether a dead payment went out in another
transaction or never went out. `hw` does not store the note. It reads it from
the coins each time it shows the transaction: the replacement is the live
transaction that spends a coin the dead one spent. A dead payment of the
portfolio that names no replacement was dropped. See Good to know below for
what the note cannot tell.

`--verbose` starts each transaction with its time, then its type:

| Type | Meaning |
|---|---|
| `Incoming` | Funds enter the portfolio. |
| `Outgoing` | Funds leave the portfolio. |
| `Internal` | Funds move inside the portfolio, from a `bip44` address to a `bip84` address for example. |

The type is relative to the portfolio, not to an account. A move between the
two accounts of a portfolio does not change what the portfolio holds, so it is
internal. A payment from `portfolio0` to `portfolio1` is outgoing in
`portfolio0`, and incoming in `portfolio1`. A transaction that spends coins
of the portfolio and pays no address of it is outgoing, also when all that it
spends goes to the miners as its fee. An output of 0 to an address of the
portfolio pays nothing, and does not make such a transaction internal. A transaction file that involves
no portfolio of the wallet has a type of its own, `External`: see
[`show`](addresses.md#hw-show).

The verbose view then shows:

- the network, and the types of the addresses of the portfolio that the
  transaction involves;
- the label and the tags of the transaction, as fields;
- the txid in full, then its short id;
- the addresses that it spends from and those that it pays, in full, each
  with its amount, and with its path when it is an address of the wallet;
- the fee, the balance, and the full count of the confirmations;
- the lock time, when the transaction has one, and whether it has an effect:
  see [A lock in a file](transaction-files.md#a-lock-in-a-file).

A payment received lists under `To` the addresses of the portfolio that it
pays, and no other. The other addresses that its payer paid, the payer's
change among them, do not concern the portfolio. A batch payment of an
exchange can pay hundreds of them. An address of another wallet under `From`
has no amount, because its coins are the payer's. `--json` gives every address
that the transaction pays: those of the portfolio under `myoutputs`, and the
others under `otheroutputs`. A transaction that is not sent yet shows every
address that it pays: see [`show`](addresses.md#hw-show).

A payment that the portfolio makes lists its change under `Change`, and every
other address that it pays under `To`. An address of the portfolio can be
among them, with its path, when you named it as a recipient: see
[`preparetx`](payments.md#hw-preparetx).

An `Internal` transaction follows the same rule. When you move funds from
your `bip44` account to a `bip84` address, the address that you paid is under
`To`. What goes to a change address, or back to an address that the
transaction spends from, is under `Change`, even when it is the larger
amount. The short views name the address that you paid, and do not count the
change as one more address. A transaction that moves everything to one
address has no change: that address is under `To`, also when it is a change
address.

**With `--json`,** each address under `myoutputs` has a `change` field, which
says what the screen says. It is `true` for the address that the screen lists
under `Change`, and `false` for every other address of the portfolio. One
address at most is `true`. A payment received has `false` for each of its
addresses, a change address too, because its change is the payer's. A program
that reads the JSON needs no rule of its own to find the change.

The field is the view of the portfolio that the answer is for. In a payment
from `portfolio0` to `portfolio1`, the change is `true` in the view of
`portfolio0`. In the view of `portfolio1`, that address is of another
portfolio: it is under `otheroutputs`, which has no such field. Every answer
that holds a transaction has the field: `txs`, `pendingtxs`, `show`, and the
answers of the commands that prepare, sign, import, label or send a
transaction.

Two other fields have a similar name and say another thing:

- `changeinfee`, of a transaction, is an amount and names no address: the
  change that was too small for an output, and that the fee took in. It is
  `null` when `hw` does not know the fee rate that the transaction was built
  for, as for a transaction of the history.
- `change`, of a coin in the answer of [`coins`](coins.md#hw-coins), says that
  the address of the coin is a change address, whatever the transaction that
  paid it.

The line below an address of the wallet gives the label and the tags of that
address. For a change address, it says `change address` instead. An address of
the [address book](address-book.md) is underlined, and the line below it
gives the label and the tags of its contact. Below an address that the
transaction spends from, the line adds the labels of the coins spent, as
`coins` shows them, after the word `from`. Before you sign, these labels tell
you which coins a payment spends, and so which earlier payments it links. A
long label breaks before the edge of the screen, and each of its next lines
starts under the start of the label.

A dead transaction has a `Status` field in the verbose view, which says what
became of it:

| Status | Meaning |
|---|---|
| `replaced by` | Another transaction took its place. The txid of each replacement follows in full, on the lines below. |
| `dropped from the network` | A payment of the portfolio that nothing replaced, and that `sync` could not make pending again. A reorganization removed it from the chain, or the coins it spent no longer exist. |
| `replaced, or dropped from the network` | Any other dead transaction, such as a payment received. The portfolio cannot tell which. |

`--tabular` shows each transaction on one row of a table, as a spreadsheet
does. The columns are the short id, the time, the type, the amount, the balance
after it and the confirmations. The confirmations are a number alone, up to
`999+`. An unconfirmed transaction has 0, and a dead one says `dead`. The
`Tags` column gives the tags of the transaction. The last
column, Description, says what the transaction is for, in the words of the
compact view. The description of a dead transaction that was replaced starts
with its replacement, as in `replaced by 2b69e4f4, to 1JCq…`. Each amount has
its unit after it, as in `-0.00041000 btc`. The table leaves out
the fee rate. `txs` without `--tabular` shows it.

**Tags.** A transaction has tags of its own, which [`tag TXID`](tags.md#hw-tag) puts
on it, and its addresses have theirs. The two say different things. The tag of
a transaction says what the payment was, such as `rent`. The tag of an address
says which group its coins are in, such as `kyc`. The compact view and the
table show only the tags of the transaction, because a transaction of five
addresses would otherwise fill its line with their tags. `--verbose` shows
both.

Three options filter the listing:

- `--tag TAG` shows only the transactions that have the tag.
- `--address-tag TAG` shows only the transactions that spend from or pay an
  address of the portfolio that has the tag. It also shows those that pay a
  contact of the [address book](address-book.md) that has the tag, or that
  such a contact paid.
- `--untagged` shows only the transactions left to sort: those that have no
  tag, and that neither pay a contact that has a tag nor were paid by one.

You can repeat the first two, and combine the three. The listing then shows
the transactions that match any one of them. Its first line names the tags, as
in `Transactions tagged salary, or at addresses tagged kyc`. With
`--address-tag`, the compact view and the table also name each address that
has one of the tags you asked for, so that you see why the transaction is in
the listing. They name an address of the portfolio by its path, with that tag
beside it. They name a contact in every listing, by its address, underlined,
with its label: here, that tag follows the label.

When the second line of the compact view already names the address, the tag
follows it there, as in `balance 0.00050000 btc, at bip44/0/0 [kyc]`. Any
other address that has the tag takes a line of its own below, so that the
second line stays short. The line starts with a word that says what the transaction does with
the address: `from` for an address that it spends from, or that paid it, and
`at` or `to` for an address that it pays, as on the second line. An address
that the transaction both spends from and pays reads `from`.

```console
$ hw txs --network btc --address-tag rent
Transactions at addresses tagged rent

...
  balance 0.00050000 btc, at bip44/0/0
  from 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord" [rent]
```

A transaction and one of its addresses can have the same tag. The tag is then
shown twice, once for each: on the first line for the transaction, and beside
the address:

```console
$ hw txs --network btc --address-tag kyc
Transactions at addresses tagged kyc

portfolio0  btc

3b273748  14 Nov 2023 23:13     +0.00050000 btc  3 confirmations  [kyc]
  balance 0.00050000 btc, at bip44/0/0 [kyc]
```

A row of the table is one line, so these addresses go in its Description
cell, after a comma, as in
`at bip44/0/0, from 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU "Landlord" [rent]`.

`--untagged` is for a regular review, at the end of the month for example. It
lists the transactions that no tag sorts yet, and its first line says which
transactions those are:

```console
$ hw txs --network btc --untagged
Transactions without a tag or a tagged contact

...
  balance 0.00080000 btc, at bip44/0/1
```

Tag what you recognize, with [`tag`](tags.md#hw-tag) on the transaction or on its
contact, and list again. The listing gets shorter until it is empty. The tag
of a contact counts, because it says what the payments of the contact are for:
tag your landlord `rent` once, and no rent is left to sort. The tag of an
address of the portfolio does not count. It says which group the coins are in,
not what a payment is for, so a payment from a `kyc` address is still to sort.

A filter leaves transactions out, and does not change the ones it shows. Each
still shows the balance of the portfolio after it, as in the whole listing.
`--json` gives the tags of a transaction under `tags`, and those of its
addresses under `addresstags`, by address.

`--csv FILE` writes the transactions to a [CSV file](listings.md#listings). Each row
starts with the wallet, the portfolio and the network of the transaction, and
the types of address it involves. Then come its txid, in full and by its short
id, its time, its direction, amount, fee, fee rate and size, the balance after
it, its status, confirmations and block, its label and its tags. `Replaced by`
gives the txid of the transaction that replaced a dead one, in full.

A transaction can spend from any number of addresses and pay any number, but a
file has a fixed number of columns. So the file names three addresses of each
transaction: the one it spends the most from, the one it pays the most, and
its change. `--verbose` lists them under To, Change and From. Each has its
value, and its path, label and tags when it is an address of the portfolio.
When it is an address of the [address book](address-book.md), the label and
the tags of its contact are in columns of their own: `From contact label`,
`From contact tags`, `To contact label` and `To contact tags`. A contact comes
before the other addresses, whatever each is paid, as on the screen. So a
payment of 0.01 to your landlord and of 0.05 to a stranger says `Landlord` in
the file, and counts the stranger.
`Other addresses` counts the addresses that `--verbose` lists and that have no
column of their own. So for a payment received, it does not count the
addresses of others that the payer paid. The lock time comes last. The
spreadsheet of [`exportsheet`](the-wallet.md#hw-exportsheet) has a row for each address
that `--verbose` lists, in a tab of its own.

```console
hw txs
hw txs --network bch
hw txs --verbose
hw txs --tabular
hw txs --tag rent                           # the transactions tagged rent
hw txs --address-tag kyc                    # those at an address tagged kyc
hw txs --tag rent --address-tag kyc         # those that match either
hw txs --untagged                           # those left to sort
hw txs --csv txs.csv
hw txs --max 20 --after TXID
hw txs --reverse                            # the oldest transaction first
```

> **Good to know**
>
> - **A row of the table is wide.** It takes 91 columns before its last
>   cell, and more when a transaction has tags, since the `Tags` column is as
>   wide as the widest tags of a transaction. The last cell takes what its
>   label or address needs. `less` keeps the row
>   on one line, and the right arrow key scrolls to its end. The columns keep
>   the same widths from the first row to the last, so that a long listing
>   lines up. A rare cell that does not fit, such as an amount of 10 000
>   bitcoins or more, pushes the rest of its row to the right.
> - **The balance is that of one network.** It adds up the accounts of the
>   portfolio on that network. Each section of the listing has its own
>   running balance.
> - **The balances of a filtered listing do not follow from its rows.** With
>   `--tag`, `--address-tag` or `--untagged`, each balance still counts every
>   transaction of the portfolio, those left out too. To add up the
>   transactions of a tag, write them with `--csv` and sum the
>   `Amount (sats)` column.
> - **The list follows the chain, not the times.** A confirmed transaction
>   has the time of its block, which its miner set. An unconfirmed one has
>   the time the server first saw it. Now and then, a block is dated before
>   the block it follows, by a minute or two on Bitcoin. Miners of test
>   networks often date blocks ahead, by up to two hours, so a time can be in
>   the future. The times then run out of order down the list, and the
>   confirmations never do. Listed by time, a payment could come under the
>   one it spends from, with a balance the portfolio never held beside it.
> - **The balance beside a confirmed transaction is final.** It changes only
>   if the chain is reorganised, or when a sync finds an older transaction of
>   the portfolio at an address generated since.
> - **A dead transaction stays where it was** when the wallet last saw it
>   alive. One that was confirmed keeps the place of its block. One that was
>   unconfirmed stays above the blocks the wallet knew then, and below the
>   ones that came later. So it goes down the list as blocks come, and a
>   block that confirmed another transaction in its place comes above it.
> - **`replaced by` follows the network, not `bumpfee`.** The network keeps
>   only one of a payment and its replacement, and a miner may still confirm
>   the stuck payment. The replacement is then the dead one. It says
>   `replaced by`, with the id of the payment that confirmed. `hw` never
>   stores the note, so it is always as of the last sync. It also names a
>   replacement made on another computer that holds the same keys.
> - **A replacement need not pay the same recipients.** It is the transaction
>   that took the coins. One made by `bumpfee` pays the recipients of the
>   payment. Any other may pay somebody else, so look at it with
>   [`show`](addresses.md#hw-show) before you count a dead payment as made.
> - **A payment that spent the change of a replaced payment names the same
>   replacement.** It died with that payment. `bumpfee` replaces both with one
>   transaction that pays the recipients of both.
> - **A dead payment you received names no replacement.** `hw` finds a
>   replacement from the coins of the portfolio, and the payer spent coins of
>   their own. When the payer bumps the fee, the replacement is in the list
>   too, paid at the same address.
> - **A payment of the portfolio that the server stops listing is not dead
>   at once.** A node may drop an unconfirmed payment, and other nodes may
>   still hold it. When no other transaction spent its coins,
>   [`sync`](wallets-and-portfolios.md#hw-sync) takes the payment out of this list, makes it
>   pending again, and sends it again. [`pendingtxs`](#hw-pendingtxs) lists
>   it until the server lists it again. `txs` then shows it as before, with
>   its label and its tags. A payment that another transaction replaced
>   stays in this list, dead.
> - **A payment that no sync saw leaves no dead transaction.** That is a
>   payment whose sending could not sync the wallet. When you bump it before
>   any sync has seen it, the history never holds it. `txs` then shows the
>   replacement alone. The same goes for a payment that `sync` made pending
>   again: when you replace it or delete it, `txs` no longer shows it.
> - **The CSV file and the spreadsheet name the replacement by its txid in
>   full.** Their Status column says `dead`, and `Replaced by` gives the txid.
>   Several replacements share the cell, with a comma and a space between
>   them. `txs --json` gives them under `replacedby`.
> - **The CSV file leaves the value of a payer's address empty.** In a payment
>   you received, the addresses under `From` belong to another wallet. The
>   coins of that wallet do not concern yours, so `hw` shows none of their
>   values, as on the screen.
> - **A transaction between your own addresses has its change in the `Change`
>   columns,** as a payment to another wallet has, and as the screen lists
>   it. The `To` columns name the address that you paid, even when the
>   change is larger. A transaction that moves everything to one address
>   fills the `To` columns and no `Change` column.
> - **A block of Bitcoin Cash is sorted by transaction id.** It can put a
>   payment before the one it spends from. `txs` lists such a payment right
>   above the one it spends from, and moves no other, so the balance stays
>   right. `coins` keeps the order of the block.

## `hw activity`

Shows what the active portfolio received, sent and held in each of the last
calendar months, on each network: a summary of the history that
[`txs`](#hw-txs) lists. The months run up to the month of today on the clock
of this computer, the oldest first. `--months N` sets how many, from 1 to
1200: six without it. `--network` shows one network only.

```console
$ hw activity --months 4
portfolio0  btc
Sep 2026    1 transaction     +0.00050000 btc      0.00000000 btc  fees 0.00000000 btc  balance 0.00050000 btc
Oct 2026   2 transactions     +0.00030000 btc     -0.00041000 btc  fees 0.00001000 btc  balance 0.00039000 btc
Nov 2026   2 transactions     +0.00040000 btc      0.00000000 btc  fees 0.00000000 btc  balance 0.00079000 btc
Dec 2026  no transactions      0.00000000 btc      0.00000000 btc  fees 0.00000000 btc  balance 0.00079000 btc
The figures stop at the last sync, on 28 December 2026.
1 unconfirmed transaction is left out, which would change the balance by
+0.00020000 btc.
```

Each line gives a month, then:

- the number of transactions of the portfolio in that month;
- what the portfolio received, with a plus;
- what it sent, with a minus. This amount includes the fees;
- the fees of the transactions that the portfolio made;
- the balance of the portfolio at the end of the month.

On a screen too narrow for the line, the figures that do not fit go to the
next line. A month before the first transaction of the portfolio has zeros.

**The figures are those of an account statement.** A month counts the
transactions that the account statement of
[`report --transactions`](the-wallet.md#hw-report) lists for the same
portfolio, from the first day of that month to its last day, and its balance
is the closing balance of that statement. So `activity` counts confirmed
transactions only, and cuts a month as a statement cuts its period: by
blocks, as the note on the dates of blocks under `report` explains. A payment
to another portfolio of yours counts as sent in this portfolio, with its fee,
and as received in the other one. Below the months, `activity` says how many
unconfirmed transactions it left out, and what they would change.

**The figures stop at the last sync of the portfolio.** `activity` asks no
server. It works from the transactions that the last
[`sync`](wallets-and-portfolios.md#hw-sync) of the active portfolio stored,
and says the day on which the last block of that sync is dated. The month of
that day has the figures up to that sync. `hw` knows nothing of a later
month, so such a month has no figure:

```console
$ hw activity --months 3
portfolio0  btc
Oct 2026  2 transactions     +0.00030000 btc     -0.00041000 btc  fees 0.00001000 btc  balance 0.00039000 btc
Nov 2026  2 transactions     +0.00040000 btc      0.00000000 btc  fees 0.00000000 btc  balance 0.00079000 btc
Dec 2026  after the last sync
The figures stop at the last sync, on 25 November 2026.
```

Run `sync`, then `activity` again.

**The networks are those of `txs`.** A network where the portfolio has a
transaction has its months, even when no transaction there is confirmed: an
unconfirmed one is left out, and one that `txs` lists as dead counts for
nothing. A network where the portfolio has addresses and never synced has one
line, `portfolio0  btc  not synced`, as in `txs`. A network where the
portfolio has no transaction has no line. When no network has one, `activity`
answers `There is no activity to display`.

**Each portfolio has its own last sync.** A `sync` reads every portfolio. The
sync that follows a payment reads only the portfolios of that payment, and a
`sync` whose server fails partway keeps the portfolios that it had read. The
figures of a portfolio stop at its own last sync, whatever the other
portfolios read since.

The day on which the figures stop is the day of the last block of that sync,
with one exception. Another portfolio may have read further, and have a
transaction in a higher block that is dated on an earlier day: the dates of
blocks do not always follow their order. That block counts for the earlier
day, and this portfolio has not read it. The figures then stop on that
earlier day. So a month has all its figures exactly when the last sync of
this portfolio went far enough for [`report`](the-wallet.md#hw-report) to
make the account statement of that month.

**The portfolios must be on one state of the chain.** The chain sometimes
replaces its last blocks with others. `activity` cuts the months by the
blocks of every portfolio on the network, as a statement does. When a sync
of one portfolio no longer finds in the chain the block that the last sync
of another portfolio reached, that other portfolio still holds the
transactions of the blocks that were replaced, and a block of the other
state could move a transaction to another month. So `activity` is refused,
exactly when `report` refuses the account statement of this portfolio for
that reason:

```console
$ hw activity
Error: The block that the last sync of portfolio1 on btc reached, at height
800001, was not in the chain at a later sync of another portfolio: the figures
would count blocks that the chain may have replaced. Run hw sync first
```

Run `sync`, then `activity` again. The refusal is that of the whole command,
and no figure is shown: `--network` still shows another network. The two
kinds of portfolio do not count alike. The portfolio shown is refused
whenever the block of its own last sync left the chain, even when it has no
confirmed transaction: its history may hold what the chain dropped. Another
portfolio counts only when it has a confirmed transaction on the network:
without one, it has no block that cuts a month, and it refuses nothing.
**The last sync**, under [`report`](the-wallet.md#hw-report), says how `hw`
knows that a block was replaced, and when the refusal ends.

**The portfolio must have read every payment to its addresses.** The last sync
asked about the addresses that the portfolio had then. When you give out an
address later, with [`receive`](addresses.md#hw-receive), that address may have
been paid before, as when another copy of the wallet gave it out first. `hw`
then finds the payment in the history of one of your portfolios, and the
portfolio of the address did not count it as its own. A payment from the
portfolio to itself would show as money that left it. So `activity` is
refused, as `report` refuses the account statement of this portfolio:

```console
$ hw activity
Error: The transaction 9fd654b3 on btc has an address of portfolio0, which the
last sync of portfolio0 did not count as its own: the figures would count it as
an address of somebody else. Run hw sync first
```

`activity` is refused with the same sentence when another of your portfolios
made or received an unconfirmed payment that also pays this portfolio, and the
last sync of this portfolio did not find it. This happens when the payment
arrives while `sync` works, after it read this portfolio and before it read the
other one. The figures would then leave out a payment that the other portfolio
shows.

Run `sync`, then `activity` again. An address given out that nobody paid
refuses nothing.

**With `--json`**, each network is a group, as in `txs`:

| Key | What it holds |
|---|---|
| `wallet`, `portfolio`, `network` | Where the figures are from |
| `synced` | `false` for a network where the portfolio never synced. The group then has no month and no balance, and `through` and `unconfirmed` are `null`. |
| `through` | The day on which the figures stop, as `2026-12-28`: the day on which the last block of the last sync of this portfolio is dated, or an earlier day on which a higher block, with a transaction of another portfolio, is dated |
| `unconfirmed` | The unconfirmed transactions left out: their `count`, and the `amount` they would add to the balance, which is negative when they take from it |
| `months` | The months, the oldest first. Each has its `year`, its `month` from 1 to 12, and its `coverage`. |
| `balances` | The balance at the end of each day on which it changed, the oldest first: a `day` and a `balance` |

`coverage` says what `hw` knows of a month: `whole` for a month that ended
before the day of `through`, `partial` for the month of that day, and `none`
for a later month. A month has the keys `transactions`, `incoming`,
`outgoing`, `fees` and `closing`, unless its `coverage` is `none`. `outgoing`
includes `fees`, and `closing` is the balance at the end of the month. Every
amount is in satoshis.

`balances` covers the whole history of the portfolio, whatever `--months`
says, so a program can draw the balance over time from one answer. A day is
a day on the clock of this computer. The balance of a day is the one that
[`report --balances --date`](the-wallet.md#hw-report) gives for that day, and
it stays the balance of the days that follow, up to the next day of the
list. The days stop at `through` too. The view on the screen leaves the
balances of the days out.

```console
$ hw activity --months 1 --json
{
  "groups": [
    {
      "balances": [
        {
          "balance": 50000,
          "day": "2026-09-18"
        },
        {
          "balance": 39000,
          "day": "2026-10-05"
        },
        {
          "balance": 79000,
          "day": "2026-11-21"
        }
      ],
      "months": [
        {
          "closing": 79000,
          "coverage": "partial",
          "fees": 0,
          "incoming": 0,
          "month": 12,
          "outgoing": 0,
          "transactions": 0,
          "year": 2026
        }
      ],
      "network": "btc",
      "portfolio": 0,
      "synced": true,
      "through": "2026-12-28",
      "unconfirmed": {
        "amount": 20000,
        "count": 1
      },
      "wallet": 0
    }
  ],
  "type": "activity"
}
```

> **Good to know**
>
> - **The figures of the running month change with the next sync.** They
>   are those of the last sync, and its `coverage` is `partial`. A block may
>   be dated up to two hours ahead of the clock: in the last hours of a
>   month, the last block of a sync may be dated in the next month, and the
>   running month is then `whole`.
> - **On the first day of a month, the running month may have no figure.**
>   The last block that the sync reached may be dated the day before. The
>   next block dated today changes that.
> - **A day whose transactions cancel out is not in `balances`.** The list
>   has a day only when the balance at its end differs from the one before.
> - **`activity` answers while a `sync` runs**, with the figures of the sync
>   before it: see [One command at a time](command-line.md#one-command-at-a-time).

## `hw pendingtxs`

Lists the pending transactions of every portfolio of every wallet. A pending
transaction is one that you prepared, signed, or sent, and that no sync has
seen on the network yet. The command that sends a transaction syncs the
wallet right away, so a sent transaction stays in this list only when that
sync failed, or when the server took the transaction, or may have taken it,
and does not list it.
A payment of the wallet is in this list again, marked as sent, when the
server stopped listing it before a block held it:
[`sync`](wallets-and-portfolios.md#hw-sync) keeps it pending and sends it again.
Unlike the other listings, `pendingtxs` is not
limited to the [active portfolio](wallets-and-portfolios.md#the-active-portfolio). Each pending
transaction waits for you to sign, send or delete it, and one that you forgot
in another portfolio keeps its coins locked. The commands that take a pending
transaction find its portfolio by themselves, so none needs a `switch`. They
refuse a hash that names no pending transaction by that hash. A transaction
that a sync has seen on the network is no longer pending: they say so, and
[`txs`](#hw-txs) shows where it stands.
`--network` shows one network only. `pendingtxs` does not list a transaction
that is pending on a [hidden network](wallets-and-portfolios.md#shown-and-hidden-networks): it locks
coins of that network alone.

In the compact view, each pending transaction takes two lines, as in `txs`:

1. Its [short id](command-line.md#short-ids). Until the transaction is signed, this is the
   short id of its nosigHash, the hash of the transaction without its
   signatures. Then it is the short id of its txid. The line then gives the
   time the transaction was created, its amount and its status, with its fee
   rate. The [tags](tags.md) of the transaction
   end the line.
2. Where the transaction is: its portfolio and its network, and its wallet too
   when the database has more than one, as in `portfolio0 of wallet1 btc`. A
   replacement then names the transactions it replaces, in yellow on a
   terminal. Then comes what the transaction is for, as in `txs`, with the
   label of a contact of the [address book](address-book.md) after the
   address it pays. Each other contact of the transaction takes a line of its
   own below, as in `txs`.

`--verbose` names the replaced transactions in full, in yellow too. A
transaction with the status `conflicted` cannot be sent: a coin it
spends was spent by another transaction, or is gone because the transaction
it comes from left the network. `signtx`, `signsweep` and
`broadcast` refuse it at once, and name the [`deletetx`](#hw-deletetx) that
deletes it. A `sync` takes the status away in the rare case where the
conflict ends, as when a reorganisation drops the other transaction, or
when the transaction of the coin is back.
[`show HASH`](addresses.md#hw-show) shows one pending transaction in full.

When a transaction belongs to another portfolio than the active one, its paths
name that portfolio, as in `bip44/1/0 of portfolio1`. See
[Paths of another portfolio](wallets-and-portfolios.md#paths-of-another-portfolio).

`pendingtxs` shows one list, not a list in sections, since each transaction
names its portfolio and its network. The list is sorted by wallet and
portfolio, then by network, in the order `portfolios` shows the networks. On
each network, the newest transaction comes first, or the oldest with
`--reverse`. The tab of pending transactions of
[`exportsheet`](the-wallet.md#hw-exportsheet) holds them too.

Three options filter the listing, as they do for [`txs`](#hw-txs). `--tag TAG`
shows only the pending transactions that have the tag. `--address-tag TAG`
shows only those that spend from or pay an address of their portfolio that has
the tag, and those that pay or were paid from a contact of the address book
that has it. `--untagged` shows only those left to sort: those that have no
tag, and that neither pay a contact that has a tag nor were paid by one.
[`tag`](tags.md#hw-tag) puts tags on a pending transaction, by either of its hashes.
The transaction keeps them when it is signed, and once the network has it.

`--tabular` shows each transaction on one row of a table: its short id, its
wallet when the database has more than one, its portfolio and its network, the
time it was created, its type, its amount, its status, its fee rate in sat/vB,
its tags, and what it is for, as `txs --tabular` says it. The description of a
replacement starts with the transactions it replaces, in yellow, as in
`replaces a1075db5, to bc1q…`. The wallet, portfolio and network columns are
as wide as their longest cell. Each amount has the unit of its network after
it, since the table lists transactions of Bitcoin and of Bitcoin Cash.

`--csv FILE` writes the pending transactions to a [CSV file](listings.md#listings). The
file has the columns of [`txs --csv`](#hw-txs) that apply to a pending
transaction, in the same order. The nosigHash comes before the txid, each in
full and by its short id, and the txid is empty until the transaction is
signed. `Change in fee` gives the change that was too small for an output, and
that the fee took in. `Replaces` gives the txids of the transactions that a
replacement made by `bumpfee` replaces. The file has no time on the chain, no
balance, no confirmations and no block. The time the transaction was created
comes last.

```console
hw pendingtxs
hw pendingtxs --verbose
hw pendingtxs --tabular
hw pendingtxs --tag rent                    # the pending transactions tagged rent
hw pendingtxs --untagged                    # those left to sort
hw pendingtxs --csv pending.csv
hw pendingtxs --network bch
hw pendingtxs --reverse                     # the oldest first on each network
```

> **Good to know**
>
> - **A pending transaction locks its coins.** They stay locked until `sync`
>   sees the transaction on the network, or until `deletetx` deletes it. Delete
>   the transactions you abandon. A [replacement](payments.md#hw-bumpfee) also locks the
>   coins of the payment it replaces.
> - **A replacement is yellow until the network takes one transaction.** The
>   network keeps only one of a replacement and the transactions it replaces.
>   Until a block holds one of them, any of them may still make the payment,
>   and the replaced one is still in `txs`. Once `sync` has seen the
>   replacement on the network, the replacement leaves this list.
>   [`txs`](#hw-txs) then shows the replaced transaction dead, with the words
>   `replaced by` and the short id of the replacement.
> - **The wallet is named only when there are several.** In a database of one
>   wallet, the views leave the name of the wallet out, since there is no
>   other wallet to tell it from. With two wallets or more, every view names
>   the wallet of each transaction, `wallet0` too. Every view of `hw` follows
>   this rule: see
>   [How the views name a portfolio](wallets-and-portfolios.md#how-the-views-name-a-portfolio).

## `hw exporttx`

`hw exporttx HASH FILE` writes a pending transaction to a
[file](transaction-files.md#transaction-files), signed or not, to carry it to another computer.
Name the transaction by its nosigHash, or by its txid once it is signed, in
full or by its [short id](command-line.md#short-ids).

```console
hw exporttx NOSIGHASH unsigned.psbt
```

The option `--raw` writes the signed transaction alone, in hexadecimal on one
line, on Bitcoin and on Bitcoin Cash. Use it to give the transaction to a node
or to a program that does not read the PSBTs of `hw`.
[Bitcoin Cash Node](transaction-files.md#files-and-bitcoin-cash-node) is one.

```console
hw exporttx TXID signed.hex --raw
```

`--raw` refuses a transaction that is not fully signed, and writes nothing. To
carry a transaction to another signer, leave `--raw` out. Whoever has the raw
transaction can send it.

## `hw importtx`

`hw importtx FILE` adds a [transaction file](transaction-files.md#transaction-files) to the pending
transactions of a portfolio. When the wallet already holds the transaction,
the file takes its place, as when an offline computer returns it signed. The
wallet keeps its own labels.

Below the transaction, `importtx` gives the next step: `hw signtx ID` for a
payment not signed, `hw signsweep ID` for a sweep not signed, and
`hw broadcast ID` for a signed transaction. A transaction sent already, or in
conflict, has no next step.

A file that brings nothing new changes nothing, and is no error: the file of
the version that the wallet holds, or the unsigned file of a transaction that
the wallet holds signed. `importtx` then says so before it shows the
transaction, with how far along the transaction is: not signed, signed and
not sent, or sent.

```console
The wallet holds this transaction already, signed and not sent: nothing was
changed.
```

```console
hw importtx signed.psbt
```

`hw` finds the portfolio by itself, from the addresses the transaction spends
from and pays. A transaction that moves funds between two portfolios goes to
the portfolio that pays, since that one must lock the coins and sign. That
holds whichever portfolio is active.

**A file from another computer of the wallet.** `importtx` takes a file that
`preparetx` wrote on another computer that holds the portfolio, once this one
is synced and has the coins the transaction spends. The payment has a new
change address, which this computer has not generated yet. `importtx`
generates it from the path the file gives, and holds it for the transaction:
the next payment made here takes the next change address.

`importtx` refuses a file that spends a coin the wallet does not hold. The
error names the coin, and says why the wallet does not hold it and what to do:

| The wallet | What `importtx` says |
|---|---|
| has never seen the coin | `The transaction spends the coin a16ab47f...080e:0, which the wallet does not have`, in full. Run [`sync`](wallets-and-portfolios.md#hw-sync), then import the file again. An offline computer never has the coins: there, [`signtx --input`](payments.md#hw-signtx) signs the file without importing it. |
| has the transaction in its history | `The network has this transaction already: it is in the history of portfolio0 of wallet0 on btc, and there is nothing to import`. This is the file of a payment that was sent since. |
| saw another transaction spend the coin | `The transaction spends the coin a16ab47f:0, which the transaction 9e87df76 spent already`. [`show 9e87df76`](addresses.md#hw-show) shows that transaction. It may be this very payment: the unsigned file of a legacy payment has another id than the signed payment. |
| saw the network drop the transaction that made the coin | `The transaction spends the coin a16ab47f:0, but the network dropped the transaction that made this coin, so the coin does not exist`. This happens when the sender replaced that transaction. |

`importtx` refuses the file of a transaction that the history holds, whether
it spends coins of the wallet or pays the wallet from outside: `The network
has this transaction already: it is in the history of portfolio0 of wallet0 on
btc, and there is nothing to import`. This is the signed file of a payment to
you that the payer sent, imported after a sync saw the payment.

`importtx` also refuses a file that spends a coin that another pending
transaction spends already. The error names the coin and that transaction,
with its portfolio when it is not the active one:
`The transaction spends the coin a16ab47f:0, which the pending transaction
885c608d spends already. hw deletetx 885c608d deletes that transaction and
frees the coin`.

`importtx` also refuses a file that names a transaction it does not replace.
The file of a replacement names the transactions that it replaces, and anyone
who handles the file can change these names. A replacement spends a coin of
each transaction it replaces, or that transaction spends an output of another
one it replaces, as when [`bumpfee`](payments.md#hw-bumpfee) replaces a stuck
payment and the payment that spends its change. For any other transaction
that the file names, `importtx` says: `The transaction says that it replaces
89c70fb2, but it spends none of the coins that 89c70fb2 spends`. Held as a
replacement of your payment, such a file would lock the coins of that
payment. On Bitcoin Cash, where no transaction replaces another, `importtx`
refuses every file that names one.

`importtx` also refuses a file that pays an address of the portfolio more
than a thousand past the last used address of its chain, further than a
payment of `hw` goes. A file can name any path, and `hw` does not generate
that far on its word.

In two cases `hw` cannot tell which portfolio the transaction belongs to: when
several portfolios pay, and when none pays and the transaction pays several.
It then takes the active portfolio if it is one of them. Otherwise it names
them, and imports nothing. Make the one to use active with
[`switch`](wallets-and-portfolios.md#hw-switch), and import the file again.

## `hw deletetx`

`hw deletetx HASH` deletes a pending transaction and frees its coins. Name it
by its nosigHash, or by its txid once it is signed, in full or by its
[short id](command-line.md#short-ids). A transaction you sent can be deleted only while the
server does not list it. The [tags](tags.md) of
the transaction are deleted with it.

```console
hw deletetx HASH
```

`deletetx` asks before it deletes. It names the transaction by its short id,
and says what state it is in: not signed, signed and not sent, sent and not
listed by the server, or in conflict with another transaction. Any answer but
`y` or `yes` deletes nothing, and `hw` exits with an error:

```console
$ hw deletetx 3f2a9c1e
The pending transaction 3f2a9c1e will be deleted from the wallet, with its label
and its tags.
It is signed, and was not sent.
The coins it spends can be spent again, and its change address is free again.
Delete the pending transaction? [y/N] y
...
```

A transaction that you sent may still be confirmed, even when the server
does not list it. The server may be late, a node may hold the transaction,
and whoever has it can send it again. That is also the state of a payment
that [`sync`](wallets-and-portfolios.md#hw-sync) made pending again when the server stopped
listing it. A new payment that spends none of its coins would then pay a
second time, and the question says so:

```console
$ hw deletetx 3f2a9c1e
The pending transaction 3f2a9c1e will be deleted from the wallet, with its label
and its tags.
It was sent, and the server does not list it. It may still be confirmed: a new
payment that spends none of its coins would then pay twice.
The coins it spends can be spent again, and its change address is free again.
Delete the pending transaction? [y/N]
```

A payment that spends one of the same coins is safe, since only one of the
two can be confirmed. On Bitcoin, [`bumpfee`](payments.md#hw-bumpfee) makes such a
payment: it replaces a sent transaction at a higher fee, from the same coins.

For a transaction in conflict, the question says that only the coins that no
other transaction spent can be spent again: the other transaction holds the
rest.

`--yes` answers the question in advance, for [scripts](scripts.md#scripts). `hw` refuses
a transaction that the server still knows, without asking.

The change address of the deleted transaction is free again, and loses its
[tags](tags.md). The next payment takes that
address for its own change. With `--tag-change`, that payment gives the
address the tags of its own coins.

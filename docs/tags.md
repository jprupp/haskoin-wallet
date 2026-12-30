# Tags

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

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
- **`tag --with-change`, afterwards.** [`tag`](#hw-tag) tags the address, then
  the change of every payment that spent from it, then the change of the
  payments that spent that change, and so on down to the coins you hold now.
  Use it to make a group out of an address that has a history.
  [`untag --with-change`](#hw-untag) takes a tag off the same way.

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
[`tags`](#hw-tags) says which tags lock their coins, [`coins`](coins.md#hw-coins)
shows each of their coins as `locked by tag`, and [`balances`](addresses.md#hw-balances)
counts them as unspendable. [`tag`](#hw-tag) gives the rules of the lock.

For funds that must never mix, a second
[portfolio](wallets-and-portfolios.md#where-a-command-works) is safer still, since a payment spends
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
two portfolios are in one group, under one colour. [`tags`](#hw-tags) lists
every tag, [`renametag`](#hw-renametag) gives one a new name, and
[`deletetag`](#hw-deletetag) deletes one everywhere.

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
apart from. A table has a `Tags` column, and a [CSV file](listings.md#listings) the
columns `Address tags` and `Transaction tags`. With `--json`, an address and a
transaction give their tags under `tags`, each with its `name` and its
`color`. A coin gives the tags of its address under `addresstags`.

**What takes a tag.**

| Command or option | What it does |
|---|---|
| [`tag`](#hw-tag), [`untag`](#hw-untag) | Put tags on an address, a transaction or a contact of the [address book](address-book.md), and take them off |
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
| `--lock-coins` and `--unlock-coins` on [`tag`](#hw-tag), with a tag alone | Make the tag lock its coins, or stop it from locking them. A payment does not spend the coins that a tag locks, unless `--spend-from-tag` names the tag |
| `--tag-change` on `send` and `preparetx` | Tags the new change address with the tags that every coin spent has |
| `send`, `preparetx`, `sendall`, `preparesendall` and [`bumpfee`](payments.md#hw-bumpfee) | Ask before they spend together coins that do not all have the same tags. `--yes` answers in advance |
| `--with-change` on [`tag`](#hw-tag) and [`untag`](#hw-untag) | Also tags the change of the payments that spent from the address, then the change of the payments that spent that change, and so on. On `untag`, takes the tags off them |
| [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet), [`importwallet`](wallets-and-portfolios.md#hw-importwallet) | Write the tags to a file with the labels, and read them back |
| `--csv`, [`exportsheet`](the-wallet.md#hw-exportsheet) | Give the tags of each row in a column |
| [`exportjournal`](the-wallet.md#hw-exportjournal) | Writes the tags of a transaction on its entry, as tags of ledger. Files a payment under the account you gave its tag, as in `Expenses:Housing:Rent` for `rent` |

The tags are in the database. `hw` copies them with the labels after each
command that changes them, as [Automatic backups](the-wallet.md#automatic-backups) says.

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

## `hw tag`

`hw tag ADDRESS|TXID|PATH TAG...` puts tags on an address, on a transaction or
on a contact of the [address book](address-book.md). The tags that are
there already stay. With one word and an option, `tag` changes a tag itself
instead: `--color` gives the tag a colour, and `--lock-coins` makes it lock
its coins.

| Words | What `tag` does |
|---|---|
| `ADDRESS TAG...` | Tags that address of the wallet, a receiving or a change address, or that contact of the address book |
| `--contact ADDRESS TAG...` | Tags that contact of the address book, and never an address of the wallet |
| `bip84/0/i TAG...` | Tags the receiving address `i` of the account of that type, in the active portfolio, or the change address `i` with `bip84/1/i`. Without the type, as in `/0/i`, the account is the one `--type` picks |
| `TXID TAG...` | Tags that transaction, by its txid, or by its nosigHash while it is pending |
| `TAG --color COLOR` | Gives the tag a colour, and tags nothing |
| `TAG --lock-coins` | Makes the tag lock its coins, and tags nothing |
| `TAG --unlock-coins` | Stops the tag from locking its coins |

```console
hw tag ADDRESS kyc cold                     # two tags on an address
hw tag bip84/0/3 kyc                        # the address at a path
hw tag /0/3 kyc --type bip84                # the same path, of the account --type picks
hw tag bip84/1/0 kyc                        # a change address
hw tag ADDRESS kyc --with-change            # the address, and its change down the chain
hw tag TXID rent                            # a transaction
hw tag a1075db5 rent                        # the same, by its short id
hw tag ADDRESS friends                      # a contact of the address book, by its address
hw tag --contact ADDRESS friends            # a contact, also when a wallet holds its address
hw tag ADDRESS kyc --color red              # tag the address, and colour the tag
hw tag kyc --color red                      # colour the tag kyc
hw tag kyc --color none                     # remove its colour
hw tag savings --lock-coins                 # the tag savings locks its coins
hw tag savings --unlock-coins               # it no longer locks them
```

`tag` answers with the address, as [`show`](addresses.md#hw-show) shows it, or with the
transaction, as [`label`](addresses.md#hw-label) does: in full once, then a line that
names the other portfolios that hold it and got the tags too. The tags come in
alphabetical order. A tag that is there already stays, so tagging twice does
no harm. When `tag` only changes a tag, it answers with the line that
[`tags`](#hw-tags) shows for that tag:

```console
$ hw tag bip44/0/0 kyc cold
bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  "Wages"  [cold] [kyc]
  Transactions: 0
  ...
  Account     : portfolio0  btc  bip44
$ hw tag kyc --color red
kyc  red  1 address
$ hw tag savings --lock-coins
savings  green  1 address, locks its coins
```

**The word.** A tag is one word, made of the letters `a` to `z`, digits, `-`
and `_`. It starts with a letter or a digit, and has 32 characters at most.
Capital letters are taken as small ones, so `Kyc` and `kyc` are one tag.
Spaces, accents and other signs are refused. An address or a transaction can
have several tags. A tag exists from the first time you use it. You do not
create it first.

**What to tag.** The first word names it, and [`label`](addresses.md#hw-label) takes the
same first word. `tag` tells what a word is by its place, not by its shape.
With several words, the first is what to tag, and the others are the tags.
With one word and `--color`, `--lock-coins` or `--unlock-coins`, the word is
a tag. `tag` refuses a tag typed first, and says the order to follow:

```console
$ hw tag kyc 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
Error: 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj reads as an address, not as a tag.
What to tag comes first, then the tags: ADDRESS|TXID|PATH TAG
...
```

**An address.** `tag` finds the portfolio and the account of an address from
the address itself. So it takes no `--type`, and it tags the address
whichever portfolio is active. A change address takes tags too, although it
takes no label: a tag says which group its coins belong to.
[`addresses --change`](addresses.md#hw-addresses) lists the change addresses.

**A contact, with `--contact`.** When no wallet of the database holds the
address, `tag` looks for it in the address book, and tags its contact. A
wallet may
[come to hold the address of a contact](address-book.md#address-book).
`tag` then tags the address of the wallet, and a tag that locks its coins
locks the coins there. To tag the contact, add `--contact`. `tag` looks for
the address in the address book only, and changes the tags of the contact and
nothing else. It refuses an address that is not in the address book, also when
a wallet holds it:

```console
$ hw tag --contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj family
Error: The address book has no contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj. hw
contacts lists them.
```

`--contact` goes with an address and its tags. It never sets up a tag alone,
and it does not go with `--with-change`. A script that tags a contact gives it
each time: without it, the same command could one day tag an address of the
wallet.

**The change down the chain, with `--with-change`.** A coin does not stay at
the address that received it. A payment spends it, and what is left goes to a
change address. The next payment moves it to another change address. So when
you tag an address that has a history, the group may hold no coin: the coins
are at change addresses that have no tag. `--with-change` tags those too. It
tags the address, then the change of every payment that spent from it, then
the change of the payments that spent that change, and so on down to the
coins you hold now. The answer lists the change addresses it tagged, each
with its total, so you see where the coins of the group are:

```console
$ hw tag 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj kyc --with-change
bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  [kyc]
  Transactions: 2
  ...
  Account     : portfolio0  btc  bip44

Tagged with it, down the chain of its payments: 2 change addresses
bip44/1/0  17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  [kyc]
  total 0.00000000 btc, received 0.00027740 btc, 2 transactions
bip44/1/1  1NqNFsuS7K3dfF8RnAVr9YYCMvJuF9GCn6  [kyc]
  total 0.00015480 btc, received 0.00015480 btc, 1 transaction
```

- **Down the chain, never up.** A tag passes from the coins a payment spends
  to its change: what is left of a `kyc` coin is `kyc`. It does not pass the
  other way. `hw tag bip44/1/0 cold --with-change` tags that change address
  and the change down the chain from it. It tags none of the addresses its
  coins came from.
- **Every coin must have the tag.** A change address takes a tag only when
  every coin that the payment spent has the tag.
  [`--tag-change`](payments.md#hw-preparetx) follows the same rule. The change of a
  payment that also spent a coin from outside the group takes no tag. Tag the
  address of that coin too, with `--with-change`, and the change of that
  payment then takes the tag.
- **Where the chain stops.** The answer also lists each change address that
  such a payment kept the tag from, with the payment and the address of the
  coin from outside the group. Without that list, a balance of the group
  smaller than expected would have no explanation. It names the first
  address that could not take the tag, and none of those below it:

  ```console
  $ hw tag 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj kyc --with-change
  ...
  No change address down the chain of its payments was tagged with it

  Not tagged, where the chain stops: 1 change address
  bip44/1/0  17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn
    total 0.00016260 btc, received 0.00016260 btc, 1 transaction
    The payment aa87c9a3 also spends a coin at bip44/0/1, without the tag kyc
  ```
- **The whole chain, every time.** `tag --with-change` looks at every change
  address down the chain from the address, whatever tags they have.
  Afterwards, each of them that the rule allows has the tag. So it completes
  a chain tagged in part, as when some of its payments had `--tag-change` and
  others not. It also puts back a tag you took off one of them by hand.
- **Change sent back with `--change-back`.** When a payment sent its change
  back to a change address, even the one it spent from, `tag` follows it as
  any change. When a payment sent its change back to a receiving address,
  `tag` does not follow it: a receiving address has the tags you give it and
  no others. Tag that address as well, with `--with-change`, to continue down
  the chain from it.
- **Pending payments count.** The chain goes through a payment that waits to
  be signed or sent, as it goes through a payment of the history. A payment
  that the network dropped, or that another one replaced, moved no coin, so
  `tag` leaves it out.
- **Only when you ask.** Without `--with-change`, `tag` tags the address alone.
  The option is refused with a transaction, with a contact and with a tag
  alone, which have no chain of change.
- **With `--json`**, the answer lists those change addresses under
  `changetagged`, each as [`addresses`](addresses.md#hw-addresses) gives an address, and
  `untag` lists them under `changeuntagged`. `tag` lists the change addresses
  where a tag stopped under `changenottagged`: each has its `address`, the
  `tags` it did not take, the `txid` of the payment, and under `spentfrom`
  the address of the coin from outside the group, or `null` for a coin that
  is not of the portfolio.

**A path.** A path names an address of the active portfolio, as the views
write it, such as `bip84/0/3`, or `bip84/1/0` for a change address. The
portfolio must hold the address. A path without a type, such as `/0/3`, is
in the account that `--type` picks, or in the account of the default type.
`--type` is refused with a path that names its type.

**A transaction.** Name a pending transaction by the hash that `pendingtxs`
shows, and a transaction of the history by its txid. Give either in full or
by its [short id](command-line.md#short-ids). `tag` tags a transaction in every portfolio
that holds it. A pending transaction keeps its tags through signing, and in
the history once the network has it. `--tag` on [`send`](payments.md#hw-send) and on
[`preparetx`](payments.md#hw-preparetx) tags a payment as you make it, so no `tag` has
to follow. A payment to another portfolio of the database has those tags
there too, and its label, once `sync` has found it.
[`bumpfee`](payments.md#hw-bumpfee) gives a replacement the tags of the payment it
replaces. [`deletetx`](transactions.md#hw-deletetx) deletes the tags of a pending
transaction with it.

**A colour.** `--color` gives a colour to each tag of the command: `red`,
`green`, `yellow`, `blue`, `magenta` or `cyan`. The screen then shows the tag
in that colour. `none` removes the colour. A tag has one colour in the whole
database, on everything that has the tag. So a new colour shows on every
address and transaction that has the tag. You can colour a tag before
anything has it. A colour is only a help to the eye. No command behaves
differently for it.

**A lock on its coins.** `--lock-coins` makes a tag lock its coins. No payment
then spends a coin at an address that has the tag, unless the payment names
the tag with [`--spend-from-tag`](payments.md#hw-preparetx). Use it for savings, and for
any coins that an everyday payment must not take by accident.
`--unlock-coins` takes the lock off, and every payment may spend the coins
again. Giving either option twice changes nothing.

```console
$ hw tag bip44/0/1 savings
...
$ hw tag savings --lock-coins
savings  green  1 address, locks its coins
$ hw coins
portfolio0  btc

3b273748:0  14 Nov 2023 23:13      0.00050000 btc  spendable, 3 confirmations
  at 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  bip44/0/0  [kyc]

3b273748:1  14 Nov 2023 23:13      0.00030000 btc  locked by tag, 3 confirmations
  at 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  bip44/0/1  [savings]
```

`hw` has three locks, and a different action takes each one off. A pending
transaction locks the coins it spends, until it confirms or you delete it.
`lockcoin` locks a coin you name, until you run `unlockcoin`. A tag locks the
coins at the addresses that have it, until `--unlock-coins`. A payment that
names the tag still spends them.

- **The lock is on the tag, and nothing is written on a coin.** `hw` reads the
  tags of the address each time it selects coins. So a coin that arrives
  later at an address that has the tag is locked at once, and so are the
  coins of an address you tag afterwards. Take the tag off an address with
  [`untag`](#hw-untag), and its coins are free. This is the difference from
  [`lockcoin`](coins.md#hw-lockcoin), which locks the coins you name and no others.
- **Only the tags of addresses lock coins.** A coin is at an address, so a tag
  locks the coins at the addresses that have it. The same tag on a
  transaction or on a contact locks nothing: neither the coins the
  transaction paid you, nor its change.
- **Only `--spend-from-tag` opens the lock.** Naming the coin with `--coin`,
  or its address with `--spend-from`, does not spend it. The payment leaves
  the coin and says why, with the tag that locks it. When the payment chose
  no other coin, `hw` refuses it, and gives the `--spend-from-tag` that opens
  the lock. When two tags of an address lock, the payment must name both.
  [`sendall`](payments.md#hw-sendall) leaves the coin too, and lists it among the
  coins that stay. [`importtx`](transactions.md#hw-importtx), [`signtx`](payments.md#hw-signtx) and
  [`broadcast`](payments.md#hw-broadcast) refuse a transaction that spends it, and
  [`bumpfee`](payments.md#hw-bumpfee) adds no such coin to a replacement. In short,
  only a payment that names the tag spends the coins that the tag locks.
- **The lock wins over a payment prepared before it.** A pending transaction
  may spend a coin that comes under the lock afterwards. The command that
  brings the lock says so, on the error output, and `signtx` and `broadcast`
  then refuse that transaction:

  ```console
  $ hw tag savings --lock-coins
  The pending transaction 885c608d spends the coin 3b273748:1, which is locked now. It can no longer be signed or sent: deletetx 885c608d deletes it
  savings  green  1 address, locks its coins
  $ hw signtx 885c608d
  Error: The transaction spends the coin 3b273748:1, which the tag savings locks. A payment made with --spend-from-tag savings spends it, and hw tag savings --unlock-coins unlocks it
  ```

  Delete the transaction with [`deletetx`](transactions.md#hw-deletetx), or unlock the tag
  for the time it takes to sign and send it. The same line is printed when
  you put a tag that locks on an address, when
  [`renametag --merge`](#hw-renametag) merges a tag into one that locks, and
  when [`importwallet`](wallets-and-portfolios.md#hw-importwallet) brings a lock. A transaction that
  was sent already is on the network, and no lock stops it: the line then
  ends with "It was sent already, and the lock does not stop it". A payment
  that named the tag with `--spend-from-tag` is not stopped. `hw` keeps the
  tags that a pending payment named, and the payment stays valid when the tag
  is renamed.
- **A tag can lock its coins before any address has it.** The tag need not
  exist yet: `hw tag savings --lock-coins` makes it. Tag the addresses
  afterwards, with `tag` or with [`receive --tag`](addresses.md#hw-receive), and what
  they receive is locked from the start.
- **Two tags that lock need both names.** When an address has two tags that
  lock their coins, a payment spends from it only with `--spend-from-tag` for
  each of the two tags. Naming one tag leaves the lock of the other in place.
- **The change is not locked unless you ask.** The change of a payment made
  with `--spend-from-tag savings` goes to a new change address, which has no
  tag, so any payment may spend it. Add `--tag-change`, and the change takes
  the tag, and stays under its lock.
- **`lockcoin` and a tag are two locks.** When both lock a coin, a payment
  that names the tag still leaves the coin, until `unlockcoin` frees it.
  [`unlockcoin`](coins.md#hw-unlockcoin) does not take off the lock of a tag.
- **The lock holds in the whole database.** A tag is the same tag in every
  portfolio of every wallet, and so is its lock.
  [`renametag`](#hw-renametag) keeps the lock. [`deletetag`](#hw-deletetag)
  says, before it asks, that the coins will be free. The
  [file of a wallet](wallets-and-portfolios.md#hw-exportwallet) carries the lock.

> **Good to know**
>
> - **`--lock-coins` goes with a tag alone.** `hw tag ADDRESS savings
>   --lock-coins` is refused. It would look as if it locked the coins of that
>   address only, but the lock is on every address that has the tag. Tag the
>   address first, then run `hw tag savings --lock-coins`. `--lock-coins` and
>   `--unlock-coins` together are refused, and so is `--unlock-coins` with a
>   word that is no tag.
> - **A word alone needs an option.** `hw tag kyc` has nothing to tag and
>   nothing to change. `hw` refuses it, and says how to give the tags and how
>   to colour the tag. `hw tag ADDRESS` is refused too, since its tags were
>   left out.
> - **What to tag comes first.** `hw tag kyc cold` is refused, since `kyc` is
>   not an address, a path or the id of a transaction. With the words the
>   other way round, as in `hw tag kyc ADDRESS`, the refusal says that the
>   address reads as an address, not as a tag, and that what to tag comes
>   first. A path or a txid in full among the tags is refused the same way,
>   by `tag` and by `untag`.
> - **A new tag that looks like a transaction id is not coloured.** A word of
>   8 hexadecimal digits, such as `deadbeef` or `20261115`, has the shape of a
>   [short id](command-line.md#short-ids). With `hw tag 20261115 --color red`, you most
>   likely left out the tags of a transaction. So `hw` refuses it while no
>   such tag exists. Put the tag on something first, and you can then colour
>   it as any other.
> - **`--network` picks one of several.** The test networks share their keys,
>   so the wallet may have the same address on several of them. `--network`
>   then says which one to tag, as for [`label`](addresses.md#hw-label). It is refused
>   with a transaction and with a tag alone.
> - **`tag` gives no new address.** The portfolio must hold the address
>   already. `addresses` and `addresses --change` list the addresses it holds.
>   To tag a new address, use [`receive --tag`](addresses.md#hw-receive).

## `hw untag`

`hw untag ADDRESS|TXID|PATH TAG...` takes tags off an address, a transaction
or a contact of the [address book](address-book.md), and leaves its other
tags. The first word names what to take the tags off: an address of the
wallet or of the address book, a path of the active portfolio, or a
transaction. [`tag`](#hw-tag) takes the same first word.

```console
hw untag ADDRESS kyc                        # the address is no longer in the group kyc
hw untag bip84/0/3 kyc                      # the address at a path
hw untag ADDRESS kyc --with-change          # the address, and its change down the chain
hw untag TXID rent tax                      # take two tags off a transaction
hw untag --contact ADDRESS friends          # a contact, also when a wallet holds its address
```

`untag` answers with the address or the transaction as it is now, as `tag`
does. `untag` refuses a tag that the address or the transaction does not
have, and changes nothing. You most likely mistyped the tag, or named the
wrong address. When it refuses one of several tags, it takes none of them off:

```console
$ hw untag bip84/0/0 cold
bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc  "Savings plan"  [savings]
  Transactions: 0
  ...
  Account     : portfolio0  btc  bip84
$ hw untag bip84/0/0 cold
Error: The address bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc does not have the
tag cold
```

A transaction that several portfolios hold loses the tags in each.

**`--contact`** takes the tags off a contact of the address book, and never
off an address of the wallet, as for [`tag --contact`](#hw-tag). You need it
when the wallet
[came to hold the address of the contact](address-book.md#address-book).
Without it, `untag` works on the address of the wallet. When that address
lacks the tag and the contact has it, the refusal gives the command to type:

```console
$ hw untag 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj friends
Error: The address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj does not have the tag
friends. The contact of the address book at this address has the tag friends,
but the wallet holds the address now, and untag works on the address of the
wallet. To take it off the contact, run: hw untag --contact
1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj friends. To delete the contact, run: hw
deletecontact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
```

**`--with-change`** also takes the tags off the change of every payment that
spent from the address, then off the change of the payments that spent that
change, and so on. [`tag --with-change`](#hw-tag) puts tags on the same
change addresses. Use it to take a tag put by mistake off a whole chain at
once. It looks at every change address down the chain from the address, so
none of them has the tag afterwards. The answer lists those that lost it.
Without the option, `untag` takes the tags off the address alone. When you
forgot the option the first time, give the same command again with it: the
address has lost the tag, and `hw` takes it off the change addresses, and
says so. It refuses only when no address of the chain has the tag.

The tag itself stays, with its colour, even when nothing has it any more.
[`tags`](#hw-tags) then shows it as `not used`. `hw` keeps it because a tag
deleted with its last use would lose its colour, and you would find it
without one the day you used it again. [`deletetag`](#hw-deletetag) deletes a
tag everywhere.

## `hw tags`

`hw tags` lists every tag of the database, in alphabetical order. Each
line gives the tag in its colour, the name of that colour, and how many
addresses, transactions and contacts of the
[address book](address-book.md) have it. A tag that
[locks its coins](#hw-tag) says so at the end of its line:

```console
$ hw tags
cold             2 addresses
kyc      red     1 address
rent     yellow  not used
savings  green   1 address, locks its coins
```

A tag that addresses, transactions and contacts have reads
`12 addresses, 3 transactions, 1 contact`. The name of the colour is there
for a screen without colours, and so that you can give another tag the same
colour.

The counts cover every portfolio of every wallet, since a tag belongs to the
whole database. A transaction that two portfolios hold counts once: a payment
from one of your portfolios to another is one transaction with the tag, though
each of the two lists it. [`renametag`](#hw-renametag) and
[`deletetag`](#hw-deletetag) count the same way. A tag that nothing has reads
`not used`. It stays until [`deletetag`](#hw-deletetag) deletes it.

To see what has a tag, list it in the active portfolio:

```console
hw addresses --tag kyc
hw addresses --change --tag kyc
hw coins --tag kyc
hw txs --tag rent
hw contacts --tag friends                   # the contacts of a tag, whichever portfolio is active
```

Two commands change a tag itself, on everything that has it. `tag` sets its
colour and its lock, and `renametag` its name:

```console
hw tag kyc --color blue                     # give it a colour, or another one
hw tag kyc --color none                     # remove its colour
hw tag savings --lock-coins                 # make it lock its coins
hw tag savings --unlock-coins               # or stop it
hw renametag kyc verified                   # give it a new name
```

When the database has no tag, `tags` says how to make one:

```console
$ hw tags
There are no tags.
To put one on an address or a transaction, run: hw tag ADDRESS|TXID|PATH TAG
```

> **Good to know**
>
> - **`tags` takes none of the options of a listing.** It has one view, and no
>   `--tabular`, `--csv` or `--max`. `--json` gives each tag with its `name`,
>   its `color`, the counts `addresses`, `txs` and `contacts`, and
>   `lockscoins`, which is true for a tag that locks its coins.
> - **A tag stays when its portfolio is deleted.**
>   [`deleteportfolio`](wallets-and-portfolios.md#hw-deleteportfolio) and
>   [`deletewallet`](wallets-and-portfolios.md#hw-deletewallet) delete the addresses and the
>   transactions of a portfolio, and the tags come off them. The tag itself
>   stays, with its colour and its lock, and may then read `not used`.

## `hw renametag`

`hw renametag TAG NEW-NAME` gives a tag a new name in the whole database: on
every address and every transaction that has it, in every portfolio of every
wallet, and on every contact of the [address book](address-book.md). The tag
keeps its colour, and its lock when it [locks its coins](#hw-tag). The answer
says how many addresses, transactions and contacts have it:

```console
$ hw renametag kyc verified
Renamed the tag kyc to verified
  It is on 2 addresses, 1 transaction
```

The new name follows [the rules of a tag](#tags):
one word, made of the letters `a` to `z`, digits, `-` and `_`. It starts with a
letter or a digit, and has 32 characters at most. Capital letters are taken as
small ones.

**Merging two tags.** `renametag` refuses a name that another tag has
already, and names the option that merges the two:

```console
$ hw renametag saving savings
Error: There is a tag savings already. To merge saving into it, add --merge: hw
renametag saving savings --merge
```

`--merge` makes one tag of the two. Everything that had the first tag then
has the second one, and the first tag is gone. Use it for a tag that you
typed two ways, such as `saving` and `savings`:

```console
$ hw renametag saving savings --merge
Merged the tag saving into savings
  It is on 3 addresses
```

The counts are those of the two tags together. An address that had both has
`savings` once. The second tag keeps its colour, or takes the colour of the
first when it has none. It locks its coins when either tag did, and the
answer then ends with `and it locks its coins`. A merge never takes a lock
off, since that would free coins you had put away. When the merge puts a
lock on a coin that a pending transaction spends, `renametag` says so, as
[`tag`](#hw-tag) does.

`renametag` cannot split a merged tag again, since nothing records any more
which of the two tags each address or transaction had. So `renametag` merges
only with `--merge`, and a mistyped new name cannot fold one group into
another. With `--merge`, the second word must be a tag that exists.
`renametag` refuses any other word, since you most likely mistyped it:

```console
$ hw renametag saving savngs --merge
Error: There is no tag savngs to merge saving into. hw tags lists the tags. To
rename saving, leave out --merge.
```

`renametag` asks no question, since it changes no funds, no key and no label.
`hw` keeps a copy of the labels and the tags after each command that changes
them, in `~/.hw/auto-backups`, unless the configuration turns the copies off
([Automatic backups](the-wallet.md#automatic-backups)). The copy made before a merge has
the two tags as they were.

> **Good to know**
>
> - **Only the name changes.** To change the colour of a tag, use
>   [`hw tag TAG --color COLOR`](#hw-tag).
> - **To undo a merge, restore the tags of an earlier copy.** Delete the
>   merged tag with [`deletetag`](#hw-deletetag). Then run
>   [`importwallet`](wallets-and-portfolios.md#hw-importwallet) with the copy made before the merge,
>   which puts the two tags back on what had them. That copy is not the
>   newest, since the merge made one too. Check it first with
>   [`show FILE`](addresses.md#hw-show). `importwallet` also gives the labels of that
>   copy to what has no label, and lists those it did not take.
> - **A name of two words is refused.** A tag is one word. Join the words with
>   `-` or `_`, as in `hw renametag kyc know-your-customer`.
> - **The same name in capital letters is refused.** `hw renametag kyc KYC`
>   changes nothing, since `KYC` and `kyc` are one tag.
> - **Scripts and saved commands keep the old name.** Once the tag is
>   `verified`, `hw` refuses `hw send --spend-from-tag kyc` in a script, as it
>   refuses any word that is no tag. Change the name there too.
> - **The configuration file keeps the old name.** A line of the table
>   `journal-accounts` that gives the old name
>   [an account of the journal](the-wallet.md#hw-exportjournal) no longer files anything.
>   Change the name on that line yourself.
> - **`--json` tells a merge from a rename.** The answer has the type
>   `tagrenamed` or `tagmerged`. Both give the old name under `from`, and the
>   tag as it is now under `tag`, as [`tags`](#hw-tags) gives it.

## `hw deletetag`

`hw deletetag TAG` deletes a tag from the whole database, with its colour. It
takes the tag off every address and every transaction that has it, in every
portfolio of every wallet, and off every contact of the
[address book](address-book.md). The answer says how many had it.

`deletetag` asks before it deletes. It says how many addresses, transactions
and contacts lose the tag, and names the command that takes a tag off one of
them only:

```console
$ hw deletetag cold
The tag cold will be deleted from the whole database.
It comes off 1 address, and no label or other tag changes.
To take a tag off one address, transaction or contact and keep the tag, use
untag instead.
Delete the tag cold? [y/N] y
Deleted the tag cold
  It was on 1 address
```

Any answer but `y` or `yes` deletes nothing, and `hw` exits with an error.
`--yes` answers the question in advance, for [scripts](scripts.md#scripts). With
`--json`, the answer has the type `tagdeleted`, and gives the tag as it was
under `tag`, as [`tags`](#hw-tags) gives it: its colour, how many had it, and
whether it locked its coins.

`deletetag` also deletes the lock of a tag that
[locks its coins](#hw-tag). Before it asks, it then adds the line
`It locks its coins. Once it is deleted, any payment may spend the coins at its addresses.`

[`untag`](#hw-untag) takes a tag off one address or one transaction, and
keeps the tag. `deletetag` is for a tag you no longer want at all. For a tag
you mistyped, [`renametag`](#hw-renametag) gives it its right name. A word
that is no tag is refused, since there is nothing to delete:

```console
$ hw deletetag cold
Error: There is no tag cold. hw tags lists the tags.
```

Nothing else is deleted. The addresses, the transactions and their labels stay
as they are. `hw` keeps a copy of the labels and the tags after each command
that changes them, in `~/.hw/auto-backups`, unless the configuration turns
the copies off ([Automatic backups](the-wallet.md#automatic-backups)).
[`importwallet`](wallets-and-portfolios.md#hw-importwallet) with the copy made before the deletion
brings the tag back, on what had it.

> **Good to know**
>
> - **The copy to restore from is not the newest.** `deletetag` makes a copy
>   too, without the tag. Take the one before it, and check it first with
>   [`show FILE`](addresses.md#hw-show), which shows the tags of each address.
>   `importwallet` also gives the labels of that copy to what has no label,
>   and lists those it did not take.

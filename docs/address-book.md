# Address book

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

The address book keeps the addresses of others: the people and the services
you pay, or that pay you. Each entry is a contact. A contact is one address,
with a label that says whose it is, and
[tags](tags.md).

```console
hw newcontact ADDRESS Landlord              # keep an address, with its label
hw newcontact ADDRESS Alice --tag friends   # keep it with a tag
hw contacts                                 # list the address book
hw label ADDRESS "Mr Smith"                 # change the label of a contact
hw label --contact ADDRESS "Mr Smith"       # the same, also when a wallet holds the address
hw tag ADDRESS rent                         # tag a contact
hw tag --contact ADDRESS rent               # the same, also when a wallet holds the address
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
alone, since their recipient has no amount: it takes what remains. When your
word starts the address of one contact and the label of another, the Tab key
completes nothing: type more of the word.

**What a contact is.**

- **One address on one network.** Somebody with two addresses is two contacts,
  which may share a label or a tag. Most addresses are valid on one network
  only. An address of a test network is valid on the other test networks, and
  [`newcontact`](#hw-newcontact) then takes the default network, unless
  `--network` names another. A legacy address, which starts with `1` or `3`,
  is a contact on Bitcoin: on Bitcoin Cash, a contact is added in the
  [CashAddr form](wallets-and-portfolios.md#the-two-options).
- **An address of somebody else.** An address of a wallet of the database is
  refused. It has a path, a label and tags already.
- **Of the whole database.** The address book does not belong to a portfolio.
  The same contacts show whichever portfolio is active, and they stay when a
  portfolio or a wallet is deleted.

**What works on a contact.**

| Command or option | What it does |
|---|---|
| [`newcontact`](#hw-newcontact), [`deletecontact`](#hw-deletecontact) | Add an address to the address book, and delete one |
| [`contacts`](#hw-contacts) | Lists the address book. `--tag` lists only the contacts that have a tag, and `--untagged` only those that have none |
| [`label ADDRESS LABEL`](addresses.md#hw-label) | Changes the label of a contact. With `--contact`, it does so also when a wallet of the database holds the address |
| [`tag`](tags.md#hw-tag), [`untag`](tags.md#hw-untag) | Put tags on a contact, and take them off. With `--contact`, they do so also when a wallet of the database holds the address |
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
you instead, in three places. [`contacts`](#hw-contacts) marks the contact with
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

These commands still take the address for the contact.
[`label --contact`](addresses.md#hw-label) changes its label.
[`tag --contact`](tags.md#hw-tag) puts tags on it, and
[`untag --contact`](tags.md#hw-untag) takes them off.
[`deletecontact`](#hw-deletecontact) deletes it. None of them changes the
address of the wallet.

Delete the contact when you do not need it any more. Until then its tags still
count: [`tags`](tags.md#hw-tags) counts the contact, and `txs --address-tag` and
`txs --untagged` look at its tags, although no view of a transaction names it.
To keep its label or its tags, put them on the address of the wallet first,
with `label` and `tag`.

The address book is in the database. `hw` copies it with the labels after each
command that changes it, as [Automatic backups](the-wallet.md#automatic-backups) says.

> **Good to know**
>
> - **`hw` cannot tell whose an address is.** A contact says only what you
>   typed, or what a file you imported gave it. When you add it, compare the
>   address in fours with the address the payee gave you, over a channel you
>   trust. After that, the label vouches for the address each time you pay
>   it. [`importwallet`](wallets-and-portfolios.md#hw-importwallet) never changes the label of a
>   contact that has one. A file may still add a new contact with the label
>   of one you have: `contacts` then lists the label twice, and the Tab key
>   completes neither.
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

## `hw newcontact`

`hw newcontact ADDRESS [LABEL]` adds an address of somebody else to the address
book, with a label that says whose it is. `--tag` gives the new contact tags,
as [`receive --tag`](addresses.md#hw-receive) does for a new address.

```console
hw newcontact ADDRESS Landlord              # an address with its label
hw newcontact ADDRESS "Alice, savings"      # quote a label that has spaces
hw newcontact ADDRESS Alice --tag friends   # with a tag
hw newcontact ADDRESS                       # without a label
hw newcontact ADDRESS Bob --network btcreg  # an address of a test network, on btcreg
```

The answer shows the contact with every detail. Its first line gives the
address in one piece, to copy, then the label and the tags. `In fours` gives
the address in groups of four characters:

```console
$ hw newcontact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU Landlord --tag rent
1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  "Landlord"  [rent]
  In fours: 1JCq 8Aa9 d9rg 4T4X V93R V3DM xd5u 7GkS SU
  Network : btc
  Added   : 15 Nov 2026 14:38:05 CET
```

Compare the groups with the address the payee gave you, one group at a time,
before you trust the contact. `hw` cannot tell whose an address is. It only
keeps what you typed.

**The network.** A contact is on one network. Most addresses are valid on one
network only, and `newcontact` takes that one, whatever the default network.
An address of a test network is valid on the other test networks.
`newcontact` then takes the default network, when the address is valid there,
unless `--network` names another.

A legacy address, which starts with `1` or `3`, is a contact on `btc`, also
when the default network is `bch`. On Bitcoin Cash, `newcontact` takes the
CashAddr form only, and refuses the legacy form with the CashAddr form to give
instead. [The two options](wallets-and-portfolios.md#the-two-options) says why. `hw` keeps the address
with its prefix, typed or not:

```console
$ hw newcontact bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a Bob --tag friends
bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a  "Bob"  [friends]
  In fours: bitcoincash: qpm2 qszn hks2 3z76 29mm s6s4 cwef 74vc wvy2 2gdx 6a
  Network : bch
  Added   : 15 Nov 2026 14:38:05 CET
```

**What is refused.** `newcontact` refuses an address that is in the address
book already, and shows the label it has. It also refuses an address of a
wallet of the database, and shows where the address is: the address book is
for the addresses of others.

```console
$ hw newcontact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU Somebody
Error: 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is in the address book already, as
"Landlord". To change its label, run: hw label --contact
1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU LABEL
$ hw newcontact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj Me
Error: 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is an address of the wallet: bip44/0/0
of portfolio0 of wallet0. The address book is for the addresses of others. To
label it, run: hw label 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj LABEL
```

**Changing a contact.** [`label`](addresses.md#hw-label) changes its label, and
[`tag`](tags.md#hw-tag) and [`untag`](tags.md#hw-untag) its tags, each by the address of the
contact. [`show`](addresses.md#hw-show) shows it, and
[`deletecontact`](#hw-deletecontact) deletes it:

```console
hw label ADDRESS "Mr Smith"
hw label ADDRESS ""                         # removes the label
hw label --contact ADDRESS "Mr Smith"       # when a wallet holds the address too
hw tag ADDRESS rent kyc
hw untag ADDRESS kyc
hw tag --contact ADDRESS rent               # when a wallet holds the address too
hw untag --contact ADDRESS rent
hw show ADDRESS
```

> **Good to know**
>
> - **The label is optional, and worth giving.** A contact without one is
>   shown with the words `address book` after its address in a transaction.
>   [`contacts`](#hw-contacts) lists it after the contacts that have a label.
> - **`newcontact` needs no portfolio.** It works in a database without a
>   wallet, and whichever portfolio is active. `hw` copies the address book
>   of such a database after each change, and
>   [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) writes it, as for any other.
> - **An address the wallet has not given out yet is not known as its own.**
>   `hw` knows an address of a portfolio once `receive` gave it out or a
>   `sync` found it used. So `newcontact` accepts an address that the
>   portfolio would give out later, as if it were an address of somebody else.
>   Once the portfolio gives the address out, the views show it as the
>   wallet's, and `hw` tells you to delete the contact: `receive` says so when
>   it gives the address out, and so do `contacts` and `sync`. See
>   **A contact that becomes your own address**, at the
>   [start of this page](#address-book).

## `hw contacts`

`hw contacts` lists the address book. The contacts come in sections, one for
each [shown network](wallets-and-portfolios.md#shown-and-hidden-networks) that has some, under a line
that names the network. In each section, the contacts are sorted by label,
without regard to capital letters. The contacts without a label come last,
sorted by address. `--reverse` reverses the order in each section.

Each contact takes two lines: its address in one piece, with its label and its
[tags](tags.md), then its address in groups of
four characters. A contact whose address a wallet of the database came to hold
has a third line, such as `now bip44/0/0 of portfolio0: delete the contact`:
see **A contact that becomes your own address**, at the
[start of this page](#address-book). `--verbose` gives it as the field `Now`, and the
table after the label.

```console
$ hw contacts
btc

bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4  "Alice, savings"  [friends]
  bc1q w508 d6qe jxtd g4y5 r3za rvar y0c5 xw7k v8f3 t4

1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  "Landlord"  [rent]
  1JCq 8Aa9 d9rg 4T4X V93R V3DM xd5u 7GkS SU

bch

bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a  "Bob"  [friends]
  bitcoincash: qpm2 qszn hks2 3z76 29mm s6s4 cwef 74vc wvy2 2gdx 6a
```

`--network` lists only the contacts on one network. `--verbose` also shows
when each contact was added:

```console
$ hw contacts --verbose --network btc
btc

bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4  "Alice, savings"  [friends]
  In fours: bc1q w508 d6qe jxtd g4y5 r3za rvar y0c5 xw7k v8f3 t4
  Added   : 15 Nov 2026 14:38:05 CET

1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  "Landlord"  [rent]
  In fours: 1JCq 8Aa9 d9rg 4T4X V93R V3DM xd5u 7GkS SU
  Added   : 15 Nov 2026 14:38:05 CET
```

`--tabular` shows each contact on one row of a table: its address, the address
in fours, its tags and its label. The two address columns are as wide as the
longest address of the section:

```console
$ hw contacts --tabular
btc
Address                                    │ In fours                                             │ Tags    │ Label
───────────────────────────────────────────┼──────────────────────────────────────────────────────┼─────────┼──────
bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4 │ bc1q w508 d6qe jxtd g4y5 r3za rvar y0c5 xw7k v8f3 t4 │ friends │ "Alice, savings"
1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU         │ 1JCq 8Aa9 d9rg 4T4X V93R V3DM xd5u 7GkS SU           │ rent    │ "Landlord"

bch
Address                                                │ In fours                                                          │ Tags    │ Label
───────────────────────────────────────────────────────┼───────────────────────────────────────────────────────────────────┼─────────┼──────
bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a │ bitcoincash: qpm2 qszn hks2 3z76 29mm s6s4 cwef 74vc wvy2 2gdx 6a │ friends │ "Bob"
```

`--tag TAG` lists only the contacts that have the tag. Repeat it for several
tags, and the listing shows the contacts that have any one of them. Its first
line then names those tags. A word that is no tag is refused:

```console
$ hw contacts --tag friends
Contacts tagged friends

btc

bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4  "Alice, savings"  [friends]
  bc1q w508 d6qe jxtd g4y5 r3za rvar y0c5 xw7k v8f3 t4

bch

bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a  "Bob"  [friends]
  bitcoincash: qpm2 qszn hks2 3z76 29mm s6s4 cwef 74vc wvy2 2gdx 6a
```

`--untagged` lists only the contacts that have no tag, under the line
`Contacts without a tag`. With `--tag`, the listing shows those as well.

`--csv FILE` writes the contacts to a [CSV file](listings.md#listings): the network of
each, its address, the address in fours, its label and its tags, then when it
was added. The label and the tags are under `Contact label` and
`Contact tags`, since `Address label` is the label of an address of the
wallet. The tags share one cell, with a space between them.

```console
hw contacts
hw contacts --network btc                   # one network
hw contacts --verbose
hw contacts --tabular
hw contacts --tag friends                   # the contacts of a tag
hw contacts --tag friends --tag rent        # those that have either tag
hw contacts --untagged                      # the contacts that have no tag
hw contacts --csv contacts.csv
hw contacts --max 10 --after ADDRESS
hw contacts --reverse                       # from the last label of each section
```

An empty address book says how to add a contact:

```console
$ hw contacts
There are no contacts to display
To add an address of somebody else to the address book, run: hw newcontact ADDRESS LABEL
```

The second line is for the plain `hw contacts` alone. With `--network`,
`--tag`, `--untagged` or `--after`, a listing that shows no contact prints the
first line only: the address book may hold contacts that the options leave
out.

> **Good to know**
>
> - **The listing is the same whichever portfolio is active.** The address
>   book belongs to the whole database.
> - **`--after ADDRESS` takes the address as the listing writes it.** It is
>   the cursor of a script, which reads the address of the last row of a page.
>   A contact on a Bitcoin Cash network is listed in the CashAddr form, so its
>   legacy form names no row there. The same key may be a contact on `btc` in
>   the legacy form and on `bch` in the CashAddr form: each form names its own
>   row. An address that is a contact on two test networks is in two sections,
>   and is refused without `--network`, as [the pages](listings.md#listings) explain.
> - **`--json` gives the contacts in groups, one for each network.** Each
>   contact has its `address`, its `label`, its `tags`, each with its `name`
>   and its `color`, and `created`, when it was added. The address in fours is
>   not in the JSON, since a script compares the address itself. A contact
>   whose address a wallet of the database holds also has `ownaddress`: the
>   `wallet` and the `portfolio` that hold it, and its `type` and its `path`
>   there.
> - **A transaction gives its contacts in JSON too.** With `--json`, a
>   transaction lists the addresses that are contacts under `contacts`, by
>   address, each with its label and its tags. They stay among `otheroutputs`
>   and `otherinputs` as well, which hold their values.

## `hw deletecontact`

`hw deletecontact ADDRESS` deletes one contact from the address book, with its
label, and takes its tags off it. It asks first, and shows the contact with
its label. The answer shows the contact as it was:

```console
$ hw deletecontact bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a
The contact bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a "Bob" will be
deleted from the address book.
Its tags come off it, and the tags themselves stay.
The transactions that paid the address stay in the history, and show it as the
address of a stranger.
Delete the contact? [y/N] y
Deleted from the address book
  bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a  "Bob"  [friends]
```

Nothing else changes. The transactions that paid the address stay in the
history. From then on, they show the address alone, as they show the address
of a stranger. The tags themselves stay, on everything else that has them.

For a contact whose address a wallet of the database came to hold, the
question says where, as in `The wallet holds its address, at bip44/0/0 of
portfolio0 of wallet0: the transactions show it by that path already.`
Deleting such a contact changes no view of a transaction. See
**A contact that becomes your own address**, at the
[start of this page](#address-book).

`deletecontact` refuses an address that the address book does not have:

```console
$ hw deletecontact bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a
Error: The address book has no contact
bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a. hw contacts lists them.
```

Any answer but `y` or `yes` to the question deletes nothing, and `hw` exits
with an error. `--yes` answers it in advance, for [scripts](scripts.md#scripts).

`hw` keeps a copy of the labels and of the address book after each command
that changes them, in `~/.hw/auto-backups`, unless the configuration turns the
copies off ([Automatic backups](the-wallet.md#automatic-backups)).
[`importwallet`](wallets-and-portfolios.md#hw-importwallet) with the copy made before the deletion
brings the contact back.

> **Good to know**
>
> - **`--network` picks the contact when the address is a contact on several
>   networks.** An address of a test network may be a contact on several of
>   them.
>   Without `--network`, `deletecontact` takes the only one, or else the one
>   on the default network.
> - **The copy to restore from is not the newest.** `deletecontact` makes a
>   copy too, without the contact. Take the one before it, and check it first
>   with [`show FILE`](addresses.md#hw-show), which lists the address book of the file.
>   One case differs. After you delete the last contact of a database without
>   a wallet, `hw` makes no copy, since its file would be empty. The newest
>   copy is then the one that holds the contact.

# Address book

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

The address book keeps the addresses of others, each with a label and tags.
[The address book](using-hw.md#the-address-book) says what it is for, how a transaction
shows a contact, and how to pay one.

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
instead. [The two options](using-hw.md#the-two-options) says why. `hw` keeps the address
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
"Landlord". To change its label, run: hw label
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
hw tag ADDRESS rent kyc
hw untag ADDRESS kyc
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
>   [The address book](using-hw.md#the-address-book).

## `hw contacts`

`hw contacts` lists the address book. The contacts come in sections, one for
each [shown network](using-hw.md#shown-and-hidden-networks) that has some, under a line
that names the network. In each section, the contacts are sorted by label,
without regard to capital letters. The contacts without a label come last,
sorted by address. `--reverse` reverses the order in each section.

Each contact takes two lines: its address in one piece, with its label and its
[tags](using-hw.md#tags-on-addresses-and-transactions), then its address in groups of
four characters. A contact whose address a wallet of the database came to hold
has a third line, such as `now bip44/0/0 of portfolio0: delete the contact`:
see [The address book](using-hw.md#the-address-book). `--verbose` gives it as the field
`Now`, and the table after the label.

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

`--csv FILE` writes the contacts to a [CSV file](using-hw.md#listings): the network of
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
>   and is refused without `--network`, as [the pages](using-hw.md#listings) explain.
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
[The address book](using-hw.md#the-address-book).

`deletecontact` refuses an address that the address book does not have:

```console
$ hw deletecontact bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a
Error: The address book has no contact
bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a. hw contacts lists them.
```

Any answer but `y` or `yes` to the question deletes nothing, and `hw` exits
with an error. `--yes` answers it in advance, for [scripts](using-hw.md#scripts).

`hw` keeps a copy of the labels and of the address book after each command
that changes them, in `~/.hw/auto-backups`, unless the configuration turns the
copies off ([Automatic backups](using-hw.md#automatic-backups)).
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

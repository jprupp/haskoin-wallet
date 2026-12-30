# Payments

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

## `hw fees`

Shows the low, median and high fee rates of the latest six blocks, in satoshis
per virtual byte. That is the unit in which the network charges fees, and the
unit every wallet shows. In it, a byte of a signature in a witness counts as
a quarter of a byte. The sizes that `hw` shows are in virtual bytes as well.

The commands that take `--fee-rate` show the same rates and ask for one when
you give none. Answer with a level, `low`, `median` or `high`, or with a
whole number of satoshis per virtual byte. A rate has no decimal: `hw`
refuses `1.5`, and the lowest rate is 1.

```console
hw fees
hw fees --network bch
```

> **Good to know**
>
> - **Choosing a fee rate needs the server.** Without `--fee-rate`, `hw` reads
>   the rates of recent blocks. It stops if it cannot reach the server, or
>   if the server [fails its health check](configuration.md#a-server-for-each-network).
> - **A chain where no recent block paid a fee has no rates.** A test chain
>   of your own is often so. On a real network, it means a server that is
>   behind. `fees` says so, and a payment still takes `--fee-rate`.
> - **`hw` asks you to confirm a rate above 100 satoshis per virtual byte,**
>   since such a rate is more often a typo than a choice.
> - **`--yes` takes a rate above 100 as a number only.** The rate of `low`,
>   `median` or `high` is what the server says that recent blocks paid. `hw`
>   cannot check it, and with `--yes` nobody reads it before the payment is
>   signed and sent. So with `--yes`, a level whose rate is above 100 stops
>   the command, which gives the number to pay it all the same:
>   `--fee-rate 118`.

## `hw send`

`hw send ADDRESS:AMOUNT...` makes a payment in one command. It prepares the
transaction as [`preparetx`](#hw-preparetx) does, shows it, asks for the
mnemonic, signs the transaction as [`signtx`](#hw-signtx) does, and sends it as
[`broadcast`](#hw-broadcast) does. The result is the same as when you run the
three commands one after the other with the same options.

```console
hw send ADDRESS:0.0005 --fee-rate median --label "rent of October"
hw send ADDRESS:0.0005 --fee-rate median --tag rent   # tag the payment as you make it
hw send ADDRESS1:10000sat ADDRESS2:250bits --fee-rate 5
hw send ADDRESS:0.01 --network bch --fee-rate low
hw send ADDRESS:0.01 --spend-from MYADDRESS --change-back MYADDRESS --fee-rate low
hw send ADDRESS:0.01 --spend-from-tag kyc --tag-change --fee-rate low   # pay from a tag, and keep the change in it
hw send ADDRESS:0.01 --spend-from-tag kyc --coin-type bip84 --fee-rate low   # pay from the SegWit coins of a tag
```

`send` needs the mnemonic and the server at the same time, so it runs on an
online computer. Use it for a wallet whose mnemonic you are willing to type
there. For funds in cold storage, pay in three steps and
[sign on the offline computer](quick-start.md#signing-on-an-offline-computer): `send` cannot
keep the mnemonic offline.

**The options** are those of [`preparetx`](#hw-preparetx), all but `--output`,
since `send` writes no file. They mean the same, and they build the same
transaction. The section of `preparetx` explains the coins, coin control, the
change, the lock time and the fee. Without `--fee-rate`, `send` shows the
rates and asks.

**What you see.** `send` shows the transaction once, in the form of the
answer of `preparetx`. Below it, `send` lists the chosen coins that it could
not spend. It then warns that typing the mnemonic signs the transaction and
sends it, and asks for the mnemonic:

```console
$ hw send 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0002 --fee-rate 10 --label "rent of October" --tag rent
13 Nov 2026 17:45  Outgoing     -0.00022260 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  Label    : "rent of October"
  Tags     : rent
  NoSigHash: f0ce68dc4e82845905a7c9ee8ae5d6c51d1451e21908a7e596689e8960e5e0b5
  Short id : f0ce68dc
  Created  : 13 Nov 2026 17:45:20 CET
  Fee      : 0.00002260 btc, 10 sat/vB
  Lock time: block 799947
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0

Typing the mnemonic signs this transaction and sends it to the network. This
cannot be undone.
Mnemonic, or a share of a backup:
Passphrase, or nothing if the seed has none:
Sent, txid 8d9d52e56cbaafc4f2705852018b2211faae911f125be96282a693c663215a1a

portfolio0  btc
  total 0.00027740 btc, spendable 0.00027740 btc, 1 coin
```

Check the transaction at that point: the addresses, the amounts and the fee.
The label and the tags are those of `--label` and `--tag`. Typing the
mnemonic is the confirmation. `send` asks nothing more before it sends, and
sending cannot be undone. To stop, press Ctrl-C when `send` asks for the
mnemonic. The answer is the txid, since the transaction did not change after
you read it, then the portfolio that paid, with what it holds and can spend
now. With `--json`, the answer is the transaction as sent, as with
`broadcast --json`. It has two more keys: `synced`, with the sync of each
portfolio as `sync --json` gives one, and `syncerror`, which says why the sync
failed, or is null.

**The sync after the payment.** `hw` learns its coins from the server alone.
So `send` syncs the wallet once the payment is sent: the portfolio that paid,
and any other portfolio of the wallet that the payment pays, on the network of
the payment. The payment is then in [`txs`](transactions.md#hw-txs) and no longer pending,
and its change is a coin of the wallet. The next payment can spend the change
at once, before it has a block: the wallet made that payment itself. The
lines below the txid give each of these portfolios with what it holds and what
it can spend, as [`portfolios`](wallets-and-portfolios.md#hw-portfolios) does.
[`sendall`](#hw-sendall), [`sweep`](sweeps.md#hw-sweep) and
[`broadcast`](#hw-broadcast) do the same. [`sync`](wallets-and-portfolios.md#hw-sync) covers the other
portfolios and the other networks.

When that sync fails, because the server stopped answering for instance, the
payment is still sent. `send` says so, names `sync` as the next step, and
exits as a success:

```console
Sent, txid 8d9d52e56cbaafc4f2705852018b2211faae911f125be96282a693c663215a1a

The transaction is sent, and the wallet could not sync after it: The store at
https://api.haskoin.com/ answered with an error hw could not read: HTTP 502. The
server behind this address is down or too busy: try again later.

Next, sync the wallet to follow the transaction:
  hw sync
```

`send` syncs the portfolio that paid first. When the server fails only after
that, in the sync of another portfolio that the payment pays, the payment is in
`txs` of the portfolio that paid and no longer pending, and that portfolio has
its change. The other portfolio does not have the payment until the next `sync`.

When the sync of the portfolio that paid fails, the payment stays
[pending](transactions.md#hw-pendingtxs) and marked as sent until the next `sync`.
The same holds when the sync stops for a reason that is not a failure of the
server, in any portfolio, as with a no to the question of a scan: that sync
is undone whole, for the portfolio that paid too.
The wallet still lists the coins that the payment spent, which
[`coins`](coins.md#hw-coins) shows as `locked by tx`, and it does not have the change
yet. A payment made in between can find too few coins. `hw` then refuses it,
says what the payment sent took, and names the command that brings the
change:

```console
$ hw send 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ:0.0001 --fee-rate 10
Error: The coins do not cover the amount and the fee: the payment sends
0.00010000 btc, and it may spend no coin. A transaction sent from this wallet
took 0.00050000 btc of the portfolio on btc, in 1 coin: run hw sync to get its
change
```

**When the payment does not go through.** What `send` leaves in the wallet
depends on whether the transaction was signed.

- **Not signed: nothing is kept.** When `send` refuses the payment, when you
  answer no to a question, and when you stop at the mnemonic, the wallet is
  as it was. It has no new pending transaction, no coin is locked, and `hw`
  does not create a new tag that `--tag` named. When the mnemonic does not
  match the portfolio, `send` asks for it again, three times in all.
- **Signed and not sent: the transaction stays pending.** `send` keeps the
  signed transaction in the wallet before anything leaves the computer. When
  the sending fails, `send` says why, as `broadcast` does, and names the
  transaction by the [short id](command-line.md#short-ids) of its txid. The transaction is
  then signed and pending, as it is after `signtx`. `broadcast` sends it
  again, and [`deletetx`](transactions.md#hw-deletetx) deletes it and frees its coins.
- **Handed to the server and not listed: the transaction stays pending as
  sent.** The server took the payment and does not list it within ten
  seconds. Or the request went, and no answer that `hw` can read came back.
  The network may have it, so `send` fails and says that the payment
  may still be confirmed. Do not pay again: a second payment spends other
  coins, and the recipient may be paid twice. [`sync`](wallets-and-portfolios.md#hw-sync)
  looks for the payment and sends it again. See [`broadcast`](#hw-broadcast).

```console
$ hw send ADDRESS:0.0002 --fee-rate 10
...
Error: The store at https://api.haskoin.com/ refused the transaction: "The
transaction spends an output that a confirmed transaction has spent:
3b273748d0c04a80d77cc5530af411b3b907480b5d25f1146ae684dd9ef753ab:0 by
747fbb653f5e226ed66c8b59d2d60c90c342dd6b641bd64f4a02b553c8303964". The
transaction is signed and stays pending: broadcast 8d9d52e5 sends it again, and
deletetx 8d9d52e5 deletes it and frees its coins
```

> **Good to know**
>
> - **`send` checks the server before it asks for the mnemonic.** A server
>   that does not answer stops it there, so you do not type the mnemonic for
>   nothing.
> - **`--yes` does not replace the mnemonic.** It answers yes to the three
>   questions that `preparetx` may ask: about a high fee rate, about a wallet
>   behind the chain, and about coins of different tags. `send` still asks
>   for the mnemonic. A script writes the mnemonic and the passphrase to the
>   standard input of `send`, one line each, as [Scripts](scripts.md#scripts) shows.
> - **The transaction shown is not signed yet.** It reads `not signed` and has
>   a nosigHash, as the answer of `preparetx` does. The answer of `send`
>   gives its txid, once it is sent.
> - **If you interrupt `send` after the mnemonic, the transaction stays
>   pending.** Once you have typed the mnemonic, `send` signs the transaction
>   and keeps it. If you stop `send` while it waits for the server,
>   [`pendingtxs`](transactions.md#hw-pendingtxs) shows the transaction as signed, or as
>   sent once the server took it. When the network took it, the next `sync`
>   finds it and removes it from the pending transactions. Otherwise send it
>   with `broadcast`, or delete it with `deletetx`.
> - **`send` syncs the portfolios of the payment alone.** It does not look
>   at the other networks or at the portfolios that the payment does not
>   touch, so it stays fast. On a terminal, the status line of
>   [`sync`](wallets-and-portfolios.md#hw-sync) shows while it works.
> - **`send` makes the payments that `preparetx` prepares, and no others.**
>   To send every coin in one command, use [`sendall`](#hw-sendall), which
>   does for `preparesendall` what `send` does for `preparetx`. A fee bump
>   still takes three steps: `bumpfee`, then `signtx` and `broadcast`.

## `hw sendall`

`hw sendall ADDRESS[:AMOUNT]...` sends every coin the portfolio can spend on
the network, in one command. It prepares the transaction as
[`preparesendall`](#hw-preparesendall) does, shows it, asks for the mnemonic,
signs the transaction as [`signtx`](#hw-signtx) does, and sends it as
[`broadcast`](#hw-broadcast) does. The result is the same as when you run the
three commands one after the other with the same options.

```console
hw sendall ADDRESS --fee-rate low
hw sendall ADDRESS1:0.1 ADDRESS2 --fee-rate median --leave-dust
hw sendall ADDRESS --network bch --fee-rate low --label "closing the account"
hw sendall MYCOLDADDRESS --fee-rate low --tag cold   # tag the transaction as you make it
hw sendall MYSEGWITADDRESS --coin-type bip44 --fee-rate low
hw sendall ADDRESS --spend-from-tag kyc --fee-rate low   # empty the addresses of a tag
hw sendall ADDRESS --spend-from-tag kyc --coin-type bip44 --fee-rate low   # its legacy coins only
```

`sendall` does for `preparesendall` what [`send`](#hw-send) does for
`preparetx`. `send` and `sendall` differ only in the transaction they
prepare. After that, `sendall` does everything the way `send` does. Like
`send`, it needs the mnemonic and the server at the same time, so it runs on
an online computer. For funds in cold storage, use `preparesendall --output`
and [sign on the offline computer](quick-start.md#signing-on-an-offline-computer).

**The options** are those of [`preparesendall`](#hw-preparesendall), all but
`--output`, since `sendall` writes no file. They mean the same, and they build
the same transaction. An address with an amount gets that amount. The
addresses without one share the rest and pay the fee. Coin control, with its
choosers and its filters, `--spend-dust`, `--leave-dust` and
`--repeat-address` work as for `preparesendall`.

**What you see.** `sendall` asks the questions of `preparesendall`: the fee
rate when you give no `--fee-rate`, and whether to spend the dust coins,
which are worth no more than the fee to spend them. It then shows the
transaction once, in the form of the answer of `preparesendall`. Below it,
`sendall` lists the coins that it leaves in the portfolio, and counts those
that you chose to leave: see [`preparesendall`](#hw-preparesendall). It then warns
that typing the mnemonic signs the transaction and sends it, and asks for the
mnemonic:

```console
$ hw sendall 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU --fee-rate 10 --label "closing the account"
14 Nov 2026 23:21  Outgoing     -0.00050000 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  Label    : "closing the account"
  NoSigHash: 241f0958481c6758715bb1dae1c488199af406b239cb3839c5767a94f0fef691
  Short id : 241f0958
  Created  : 14 Nov 2026 23:21:57 CET
  Fee      : 0.00001920 btc, 10 sat/vB
  Lock time: block 800002
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00048080 btc
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0

1 coin stays in the portfolio:

3b273748:1  14 Nov 2026 23:13      0.00030000 btc  locked by you, 3 confirmations
  at 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  bip44/0/1
  you locked it

Typing the mnemonic signs this transaction and sends it to the network. This
cannot be undone.
Mnemonic, or a share of a backup:
Passphrase, or nothing if the seed has none:
Sent, txid 747fbb653f5e226ed66c8b59d2d60c90c342dd6b641bd64f4a02b553c8303964

portfolio0  btc
  total 0.00030000 btc, spendable 0.00000000 btc, unspendable 0.00030000 btc, 1 coin
```

Check the transaction at that point: the addresses, the amounts, the fee, and
the coins that stay. Typing the mnemonic is the confirmation. `sendall` asks
nothing more before it sends, and sending cannot be undone. To stop, press
Ctrl-C when `sendall` asks for the mnemonic. The answer is the txid, then the
portfolio and what it holds now: here, the coin that you locked. `sendall`
syncs the wallet for that, as [`send`](#hw-send) does after a payment. With
`--json`, the answer is the transaction as sent.

**When the payment does not go through,** `sendall` leaves what `send`
leaves. A payment that was not signed leaves nothing. The wallet has no new
pending transaction, and no coin is locked. A transaction that was signed and
could not be sent stays signed and pending, as it is after `signtx`. The
error names it by the [short id](command-line.md#short-ids) of its txid, so that you can
send it again with `broadcast` or delete it with [`deletetx`](transactions.md#hw-deletetx).
A transaction that the server took and does not list stays pending as sent,
and may still be confirmed: do not pay again. The section of
[`send`](#hw-send) says more about these cases.

> **Good to know**
>
> - **If you answer no to the question about the dust coins, `sendall` does
>   not stop.** It leaves those coins in the portfolio and sends the others,
>   as `preparesendall` does. The transaction shown next lists them among the
>   coins that stay. To stop at that point, press Ctrl-C when `sendall` asks
>   for the mnemonic.
> - **`--yes` does not answer the question about the dust coins, and does not
>   replace the mnemonic.** It answers yes to the questions about a high fee
>   rate, about a wallet behind the chain, and about coins of different tags.
>   `--spend-dust` or `--leave-dust` answers the question about the dust
>   coins. A script writes the mnemonic and the passphrase to the standard
>   input of `sendall`, one line each, as [Scripts](scripts.md#scripts) shows.
> - **`sendall` sends what the portfolio can spend now.** A coin that is not
>   spendable yet and a locked coin stay, and so do the coins of the other
>   portfolios. Run [`sync`](wallets-and-portfolios.md#hw-sync) first, and read the list of the coins
>   that stay before you type the mnemonic.
> - **`sendall` checks the server before it asks for the mnemonic,** as `send`
>   does. If you interrupt it after the mnemonic, the transaction stays signed
>   and pending.

## `hw preparetx`

`hw preparetx ADDRESS:AMOUNT...` prepares a payment without signing it, and
keeps it as a pending transaction. It needs no mnemonic. It spends the coins
of the [active portfolio](wallets-and-portfolios.md#the-active-portfolio) on one network, the one
`--network` names or the default one. To pay from another portfolio, switch to
it first. [`send`](#hw-send) takes the same options, and goes on to sign the
transaction and send it.

A recipient may be a contact of the [address book](address-book.md). The Tab
key completes its address. The answer underlines that address and names the
contact after it, so that you see whom the payment goes to before you sign.

```console
hw preparetx ADDRESS:0.0005 --fee-rate median --label "rent of October"
hw preparetx ADDRESS:0.0005 --fee-rate median --tag rent --tag flat-2   # tag the payment as you make it
hw preparetx ADDRESS1:10000sat ADDRESS2:250bits --fee-rate 5
hw preparetx MYADDRESS:0.01 MYADDRESS:0.01 MYADDRESS:0.01 --repeat-address --fee-rate 5   # three coins at one address
hw preparetx ADDRESS:0.01 --network bch --fee-rate low
hw preparetx ADDRESS:0.01 --coin-type bip44 --fee-rate low
hw preparetx ADDRESS:0.01 --spend-from MYADDRESS --change-back MYADDRESS --fee-rate low
hw preparetx ADDRESS:0.01 --change-back largest --fee-rate low   # back to the largest coin spent
hw preparetx ADDRESS:0.01 --change-back smallest --fee-rate low  # back to the smallest coin spent
hw preparetx ADDRESS:0.01 --spend-from MYADDRESS --select --fee-rate low
hw preparetx ADDRESS:0.01 --spend-from bip44/1/0 --fee-rate low   # an address by its path
hw preparetx ADDRESS:0.01 --spend-from-tag kyc --fee-rate low     # the coins at the addresses of a tag
hw preparetx ADDRESS:0.01 --spend-from-tag kyc --tag-change --fee-rate low   # and the change stays in the tag
hw preparetx ADDRESS:0.01 --spend-from-tag bank --change-back largest --fee-rate low   # and the change back to one of its addresses
hw preparetx ADDRESS:0.01 --recipients-pay --fee-rate high --output unsigned.psbt
```

The table marks the options of coin control as choosers or filters. A chooser
names coins to spend, and a filter narrows the coins that may be spent. Coin
control, below, explains both.

| Option | What it does |
|---|---|
| `--network NET` | Names the network of the payment. Without it, the network is that of the coins chosen with `--coin`, `--spend-from` or `--spend-from-tag`, or else the default network. With those options, you need it only to tell apart the test networks, which share their keys. |
| `--fee-rate RATE` | Sets the fee rate: a whole number of satoshis per virtual byte, or `low`, `median` or `high`. Without it, `hw` shows [the rates](#hw-fees) and asks. |
| `--recipients-pay` | Makes the recipients pay the fee. `hw` takes it out of the amounts paid, in equal shares. A recipient whose share is more than its amount is refused, by that amount. |
| `--repeat-address` | Pays an address in several outputs, each a coin of its own: an address given more than once, or one that also takes the change. Without it, `hw` refuses such a payment. |
| `--min-conf N` | Filter: spends only the coins that have at least N confirmations, among every coin or among the chosen coins. The default is 0. |
| `--coin-type TYPE` | Filter: spends only the coins of one type, `bip44` or `bip84`, among every coin or among the chosen coins. Without it, the payment spends coins of both types. |
| `--strategy STRATEGY` | Sets how the coins are selected: `least-waste`, the default, `random-draw`, `largest-first` or `smallest-first`. The paragraph below the table says what each one does. |
| `--coin TXID:INDEX` | Chooser: adds a coin to the chosen coins. Give its txid in full or by its [short id](command-line.md#short-ids). Repeat it for several coins. |
| `--spend-from ADDRESS` | Chooser: adds the coins at an address to the chosen coins. Give the address or its path, such as `bip44/1/0`. Repeat it for several addresses. |
| `--spend-from-tag TAG` | Chooser: adds to the chosen coins the coins at every address of the portfolio that has the [tag](tags.md). Repeat it for several tags. It is the only way to spend the coins of a tag that [locks its coins](tags.md#hw-tag). |
| `--select` | Spends only the coins the payment needs among the chosen coins, as `--strategy` selects them. Without it, the payment spends every chosen coin. |
| `--change-back ADDRESS` | Sends the change to this address of the active portfolio instead of a new change address. Give the address or its path. |
| `--change-back largest` | Sends the change back to the address of the largest coin the payment spends. Only the coins that have the type of the change count. |
| `--change-back smallest` | Sends the change back to the address of the smallest coin the payment spends. Only the coins that have the type of the change count. |
| `--tag-change` | Tags the new change address with the [tags](tags.md) that all the coins the payment spends share. Without it, the change address gets no tag. `hw` refuses it with `--change-back`. |
| `--change-type TYPE` | Sets the type of address the change goes to, `bip44` or `bip84`. It is the type of the new change address, or of the coin that `--change-back largest` or `smallest` picks. |
| `--output FILE` | Also writes the transaction to a [file](transaction-files.md#transaction-files). |
| `--label LABEL` | Gives the transaction a label. The `--output` file carries the label, and the label stays on the transaction once the network has it. |
| `--tag TAG` | Puts a [tag](tags.md) on the transaction, as [`tag`](tags.md#hw-tag) does afterwards. Repeat it for several tags. It does not choose the coins to spend: `--spend-from-tag` does. |
| `--yes` | Answers yes to the questions about a high fee rate, about a wallet behind the chain, and about coins of different tags. |

**How `hw` selects the coins.** Each coin pays the fee of its own
input. `--strategy` decides which coins a payment spends, among the coins it
may spend:

- `least-waste`, the default, tries the three others, and a set of coins that
  pays the amount exactly, with no change. It keeps the set that wastes the
  least fee. The waste of a set is the fee that its inputs pay above what they
  would pay at a long-term rate of 10 sat/vB, plus what its change costs: the
  change output now, and its input when you spend it. A set without change
  counts instead what it pays above the fee. So at a low fee rate the payment
  spends more coins, which joins small coins while it is cheap, and at a high
  fee rate it spends few.
- `random-draw` spends coins in random order.
- `largest-first` spends the fewest coins, for the lowest fee now.
- `smallest-first` spends the smallest coins first, to join them.

**What the payment is for.** `--label` and `--tag` record it, at the moment
you make the payment. A label is a text of your own, such as
`"rent of October"`. A [tag](tags.md) is one word
that puts the payment in a group, such as `rent`.
[`txs --tag rent`](transactions.md#hw-txs) then lists the payments of the group, and the
[journal](the-wallet.md#hw-exportjournal) can file them under an account. `--tag` does
what [`tag`](tags.md#hw-tag) does afterwards with the hash of the transaction. `hw`
creates a tag that does not exist yet, and reads capital letters as small
ones. Repeat the option for several tags:

```console
$ hw preparetx ADDRESS:0.0005 --fee-rate median --tag "my rent"
Error: option --tag: "my rent" has a space: a tag is one word. Repeat --tag for
several tags, as in --tag my --tag rent.
...
```

The label and the tags stay with the transaction once it is signed, sent and
found by a `sync`. The `--output` file carries the label, and not the tags.
The tags stay in the wallet that prepared the transaction, and they are still
there when the signed file comes back.

**The coins.** `preparetx` selects the coins to spend among all the coins of
the portfolio on the network. So one transaction can spend `bip44` and `bip84`
coins together. You can move to native SegWit addresses and keep spending your
legacy coins, with no transfer between accounts first. A SegWit coin costs
less to spend, and the selection counts each coin at its own cost.

**Coin control.** Coin control lets you decide which coins the payment spends.
Its options are of two kinds, choosers and filters.

- **A chooser names coins to spend, and the choosers add up.** The choosers
  are `--coin`, `--spend-from` and `--spend-from-tag`. The chosen coins are
  those of every `--coin`, of every `--spend-from` and of every
  `--spend-from-tag`. The payment spends every chosen coin that can be spent,
  and no other coin, whatever `--strategy` says. With `--select`, the strategy
  selects among the chosen coins instead. When the chosen coins that can be
  spent do not cover the payment, the refusal names the others, each with
  why it cannot be spent now.
- **A filter narrows the coins that may be spent, and never adds a coin.** The
  filters are `--min-conf` and `--coin-type`. Without a chooser, a filter
  applies to every coin of the portfolio, and the strategy selects among the
  coins that pass it. With a chooser, a filter applies to the chosen coins
  only.

So `--coin-type bip44 --spend-from MYADDRESS` spends the coins at that address
only, not every `bip44` coin. `--coin-type bip44 --spend-from-tag kyc` spends
the `bip44` coins of the tag only, and leaves its `bip84` ones. To spend the
coins at two addresses, give `--spend-from` twice.

The two filters treat a chosen coin that they leave out differently. `hw`
refuses a coin of the other type than `--coin-type` when `--coin` names it,
or when it is at an address that `--spend-from` names, since the two options
disagree about it. `hw` does not refuse a tag for that reason. A tag names a
group, and the filter narrows the group as it narrows the coins of the
portfolio. When the filter leaves out every coin of the tags, the refusal
says so, as in `The tag kyc has no bip84 coin: --coin-type bip84 left out 1
bip44 coin of the tag`. A chosen coin that has too few confirmations for
`--min-conf` is not refused either. The payment does not spend it, and the
answer lists it below the transaction as [`coins`](coins.md#hw-coins) shows it, with
the reason:

```console
1 of the coins chosen is not spent:

3b273748:1  14 Nov 2026 23:13      0.00030000 btc  spendable, 1 confirmation
  at 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  bip44/0/1
  fewer confirmations than --min-conf asks for
```

`coins` shows that coin as spendable, since the limit is that of this payment
alone. When `--min-conf` leaves out every chosen coin, or leaves too few
coins for the amount, the refusal names the option, as in `The portfolio
holds 0.00050000 btc more on btc, in 1 coin with fewer confirmations than
--min-conf asks for`.

**`--spend-from-tag TAG`** chooses the coins at every address of the portfolio
that has the [tag](tags.md). You put a tag on an
address with [`tag`](tags.md#hw-tag). The option works as `--spend-from` does, for a
whole group of addresses at once. Use it to pay with one kind of coins only,
such as the coins that an exchange knows to be yours. Repeat it for several
tags, and the coins of all of them are chosen.
[`coins --tag TAG`](coins.md#hw-coins) lists the coins of a tag, and
[`balances --tag TAG`](addresses.md#hw-balances) adds them up. As with every chooser, the
payment spends every coin of the tag that can be spent. Add `--select` to
spend only the coins the payment needs, and `--coin-type` to spend only the
coins of one type.

`hw` refuses a word that is not a tag. It also refuses a tag that no address
of the portfolio has on the network of the payment. You asked to spend
certain coins, and a payment built from other coins would not be the one you
asked for:

```console
$ hw preparetx ADDRESS:0.01 --spend-from-tag kyx --fee-rate low
Error: There is no tag kyx. hw tags lists the tags.
$ hw preparetx ADDRESS:0.01 --spend-from-tag rent --fee-rate low
Error: No address of portfolio0 of wallet0 has the tag rent: hw addresses --tag
rent lists those of the active portfolio
```

A tag can [lock its coins](tags.md#hw-tag), with `hw tag TAG --lock-coins`. A payment
then spends the coins at the addresses that have that tag only when
`--spend-from-tag` names the tag. Without it, the strategy selects among the
other coins, and `hw` refuses a payment that needs the locked coins. `--coin`
and `--spend-from` do not open the lock either. When they choose a coin that
a tag locks, the payment does not spend it, and the answer lists it with the
reason, which names the tag: `the tag savings locks it`. When no other coin
was chosen, `hw` refuses the payment, and gives the option that opens the
lock. An address can have two tags that lock. Both must then be named, and
the reason names each tag that the payment did not name:

```console
$ hw preparetx ADDRESS:0.0006 --fee-rate 10
Error: The coins do not cover the amount and the fee: the payment sends
0.00060000 btc, and the coins it may spend hold 0.00050000 btc. The portfolio
holds 0.00030000 btc more on btc, in 1 coin it cannot spend now: hw coins says
why
$ hw preparetx ADDRESS:0.0002 --coin 3b273748:1 --fee-rate 10
Error: None of the coins chosen can be spent now:
3b273748d0c04a80d77cc5530af411b3b907480b5d25f1146ae684dd9ef753ab:1, the tag
savings locks it. Only a payment that names the tag spends its coins:
--spend-from-tag savings
```

A tag has an option of its own, `--spend-from-tag`. It is not one more kind
of word that `--spend-from` takes. Otherwise `hw` would look for a mistyped
address as a tag, and the error would be about a tag you never meant.

**Coins of different tags.** `preparetx` asks before a payment spends coins
that do not all have the same tags. A
[tag](tags.md) names a group of coins, such as
`kyc` for the coins bought at an exchange that knows your name, and `p2p` for
the coins bought from a person. The selection picks coins by their value,
whatever their tags, so a payment may spend coins of both groups. A
transaction shows that its coins have one owner, so it joins the two groups
for good: whoever knows that one coin is yours knows that the others are
yours too. `preparetx` names each group, with its coins and what they are
worth, and asks before it prepares anything. Here the payment needs both
coins of the portfolio:

```console
$ hw preparetx 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0006 --fee-rate 10
The transaction spends coins that do not all have the same tags:
  [kyc]  1 coin  0.00050000 btc
  [p2p]  1 coin  0.00030000 btc
A transaction shows that its coins have one owner, so it joins these groups.
Prepare the transaction anyway? [y/N] y
17 Nov 2026 12:42  Outgoing     -0.00063740 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  NoSigHash: e0a970a1ad60c17f3df6a588e3fc7ebd41505b57fe79b0b7e620474c568f4451
  Short id : e0a970a1
  Created  : 17 Nov 2026 12:42:03 CET
  Fee      : 0.00003740 btc, 10 sat/vB
  Lock time: block 800002
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00060000 btc
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00016260 btc  bip44/1/0
  From     : 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  0.00030000 btc  bip44/0/1
             [p2p]
             1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0
             [kyc]

Next, sign it:
  hw signtx e0a970a1
Or export it, to sign it on an offline computer:
  hw exporttx e0a970a1 FILE
```

- **The tags must be the same.** The coins without a tag are a group too.
  When only your exchange coins are tagged `kyc`, `preparetx` asks about a
  payment that spends one of them with another coin, and shows the other
  coin under `no tag`. Coins tagged `kyc cold` and coins tagged `kyc` are two
  groups as well, since `hw` cannot know which tag says where a coin came
  from. `preparetx` asks nothing when the coins all have the same tags, or no
  tag at all.
- **`--spend-from-tag` answers for the tags it names.** With
  `--spend-from-tag kyc`, you chose the group yourself. `preparetx` then asks
  only when a coin that the payment spends does not have `kyc`, as when
  `--coin` adds one. It asks nothing about the other tags of the `kyc`
  coins, such as `cold` on one of them. With two tags, as in
  `--spend-from-tag kyc --spend-from-tag p2p`, the payment spends the coins
  of either tag, so `preparetx` asks unless every coin has both.
- **If you answer no, `preparetx` prepares nothing.** `hw` exits with an
  error, and the wallet is as it was. Then choose the coins yourself:
  `--spend-from-tag kyc` pays from one group alone, and `--coin` and
  `--spend-from` name the coins or their addresses.
- **`--yes` answers the question in advance**, for [scripts](scripts.md#scripts). The
  transaction prepared still shows the tags under each address it spends
  from.
- **Every command that builds a payment asks this question.**
  [`send`](#hw-send), [`sendall`](#hw-sendall) and
  [`preparesendall`](#hw-preparesendall) ask as `preparetx` does.
  [`bumpfee`](#hw-bumpfee) asks when the coins it adds do not have the tags
  of the coins the payment spends already.

**The change.** The change goes to a new change address of the portfolio. Its
type is the first of these that applies:

1. The type `--change-type` asks for.
2. The type of the coins the payment spends, when they are all of one type. A
   payment then stays within one type of address.
3. The `default-type` of the configuration, or `bip44`, when the coins are of
   both types.

On a network of Bitcoin Cash, every coin is `bip44`, so the change is too.
`hw` refuses an option that asks for `bip84` there.

**The tags of the change.** The new change address has no
[tag](tags.md), whatever tags the coins spent
have. With `--tag-change`, it gets the tags that all the coins the payment
spends share. A coin has the tags of its address. The change of a payment
that spends the coins of one group then stays in that group. This is an
option, and not what every payment does, because only you know what a tag
means. `kyc` says where the coins came from, and that is as true of their
change. `donations` on a receiving address says what the address is for, and
the change of a donation you spend is not a donation. In this example, the
only coin of the portfolio is at an address tagged `kyc`:

```console
$ hw preparetx 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0002 --tag-change --fee-rate 10
16 Nov 2026 21:52  Outgoing     -0.00022260 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  NoSigHash: cb585cb95038fcbc1323b1133f2f4a934c601de030eaa98987172bb402794b1c
  Short id : cb585cb9
  Created  : 16 Nov 2026 21:52:25 CET
  Fee      : 0.00002260 btc, 10 sat/vB
  Lock time: block 800002
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0
             [kyc]
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0
             [kyc]

Next, sign it:
  hw signtx cb585cb9
Or export it, to sign it on an offline computer:
  hw exporttx cb585cb9 FILE
```

- **Every coin must have the tag.** With coins tagged `kyc cold` and `kyc`,
  the change is tagged `kyc`. With a coin tagged `kyc` and a coin without a
  tag, the change gets no tag. The payment mixes the group with other coins,
  so `hw` cannot say that its change belongs to the group. It then says
  `--tag-change put no tag on the change address: the coins the payment spends share no tag`.
- **With or without coin control.** `--spend-from-tag kyc` spends coins that
  all have the tag, so the change gets it. In a payment that selects among
  every coin, the change gets the tags that the selected coins happen to
  share.
- **A new change address only.** The address that `--change-back` names keeps
  the tags it has, so `hw` refuses `--tag-change` with `--change-back`.
- **The payments made before.** [`tag --with-change`](tags.md#hw-tag) tags the change
  of the payments that already spent from an address, by the same rule.
- **You can change the tags afterwards.** [`untag`](tags.md#hw-untag) takes a tag off
  the change address, and [`tag`](tags.md#hw-tag) puts another on it.
- **Deleting the payment takes the tags off.** [`deletetx`](transactions.md#hw-deletetx)
  frees the change address for the next payment, and takes its tags off.

**`--change-back ADDRESS`** sends the change to that address instead of a new
change address. Use it to keep the funds at an address you chose: some banks
accept payments only from addresses they have checked. The address must be an
address of the active portfolio on the network of the payment. It can be a
receiving address or a change address, of either type. It may have been used
already, or be the change address of another pending transaction, since you
chose it. A new change address that `hw` takes by itself is always a free
one. `hw` refuses any other address, since change sent elsewhere would be a
payment. The address has a type of its own, so `--change-back ADDRESS` and
`--change-type` do not go together. When the address is a receiving address
that the payment does not spend from, the views list the change under `To`,
as a payment to that address: see "A recipient in your own portfolio" below.

Every form of `--change-back` sends the change to an address you already
have. That address keeps its tags, and gets no new tag.

**`--change-back largest`** sends the change back to the address of the
largest coin the payment spends. You do not know in advance which coins the
strategy will select, so you cannot name such an address yourself. Use it to
keep the change at an address that the payment already reveals, instead of
revealing a new one.

- **The coin has the type of the change.** The type of the change follows the
  rule above, and the change goes to the address of the largest coin of that
  type. `hw` counts the fee for an output of that type, so the change cannot
  go to an address of the other type. In a payment that spends coins of one
  type, and on Bitcoin Cash, the coin is the largest coin spent. In a payment
  that spends both types, it is the largest coin of the `default-type`, even
  when a coin of the other type is larger.
- **`--change-type` sets the type.** `--change-back largest --change-type
  bip84` sends the change to the largest `bip84` coin spent. When the payment
  spends no `bip84` coin, `preparetx` refuses it and prepares nothing. Add
  `--coin-type bip84` to spend only `bip84` coins, or leave out
  `--change-type`.
- **Coins of equal value.** `hw` takes the coin at the lower path: a
  receiving address before a change address, then the lower index.
- **A payment without change** sends nothing back, and `hw` never refuses it
  for that.
- **With `--spend-from-tag`, the change goes back to an address that has the
  tag.** Every coin spent is at an address that has the tag, so the largest
  coin is too. `--spend-from-tag bank --change-back largest` pays from the
  addresses a bank has checked, and keeps the change at one of them.

**`--change-back smallest`** works the same way with the smallest coin. It
sends the change back to the address of the smallest coin the payment spends,
by the same rules. `largest` keeps the funds at the address that held the
most. `smallest` adds to the address that held the least.

**A recipient in your own portfolio.** A payment can pay an address of the
portfolio that pays, in the same transaction as a payment to somebody else.
You can move a part of a coin to an address with another label that way. `hw`
lists that address under `To`, after the addresses of others. Its path says
that the address is yours. Check it as you check any recipient. The first line
counts only what leaves the portfolio, here 0.0002 btc and the fee:

```console
$ hw preparetx 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0002 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg:0.0001 --fee-rate 10
28 Nov 2026 01:27  Outgoing     -0.00022600 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  NoSigHash: 60026705acb71177fae2252986cdbfad564942e2373c4944f20759a1df54f9d7
  Short id : 60026705
  Created  : 28 Nov 2026 01:27:41 CET
  Fee      : 0.00002600 btc, 10 sat/vB
  Lock time: block 800002
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc
             1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  0.00010000 btc  bip44/0/1
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00017400 btc  bip44/1/0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0

Next, sign it:
  hw signtx 60026705
Or export it, to sign it on an offline computer:
  hw exporttx 60026705 FILE
```

- **`Change` lists one output.** It is the output at a change address of the
  portfolio. When the payment pays no change address, it is the output back
  to an address that the payment spends from, as with `--change-back
  largest`. Every other address of the portfolio that the payment pays is
  under `To`.
- **Every view agrees.** `hw` reads the change from the transaction itself.
  So `signtx` on the offline computer, [`show`](addresses.md#hw-show) with a file, and
  `txs --verbose` once the payment is sent list the same addresses under the
  same names. [`bumpfee`](#hw-bumpfee) takes the extra fee from the output
  that the views list under `Change`.
- **`hw` does not keep what you typed.** Change that `--change-back ADDRESS`
  sends to a receiving address that the payment does not spend from is under
  `To`. A change address of the portfolio that you name as a recipient is
  under `Change`. So is a recipient that the payment also spends from, when
  the payment pays no change address. Each line still gives the address, its
  path and its amount.
- **The short views name the address of the other wallet.** `pendingtxs` and
  `txs` say `to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU and 1 more` for this
  payment, whichever of the two addresses gets more.

**An address given twice.** `hw` refuses a payment that names an address more
than once. It is most often an address pasted twice, and the recipient would
be paid twice:

```console
$ hw preparetx 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0002 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0001 --fee-rate 10
Error: The address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is given more than once.
To pay it in several outputs, each a coin of its own, add --repeat-address.
Otherwise, give it once.
```

`--repeat-address` is for the payment that means it. The address then gets an
output for each amount, and each output is a coin of its own. Use it to make
several coins at one address, as when you split a large coin into parts that
you will spend one at a time. Every view of the transaction has a line for
each output: the answer of `preparetx`, what `signtx` and `broadcast` show
before they sign or send, [`show`](addresses.md#hw-show) with the transaction or its
file, and `txs --verbose` once the transaction is sent.

```console
$ hw preparetx 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0002 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0001 --repeat-address --fee-rate 10
26 Nov 2026 19:59  Outgoing     -0.00032600 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  NoSigHash: 0c5868e956b65769013d8ba96d35e6ecc6f100111fc8ef74956eb730d262d659
  Short id : 0c5868e9
  Created  : 26 Nov 2026 19:59:47 CET
  Fee      : 0.00002600 btc, 10 sat/vB
  Lock time: block 800002
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc
             1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00010000 btc
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00017400 btc  bip44/1/0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0

Next, sign it:
  hw signtx 0c5868e9
Or export it, to sign it on an offline computer:
  hw exporttx 0c5868e9 FILE
```

- **The change counts too.** `hw` also refuses a payment whose change goes to
  an address it pays, as with `--change-back ADDRESS` when that address is a
  recipient. `--repeat-address` takes it: the payment and the change are two
  outputs to the address. A payment that has no change is never refused for
  its `--change-back`.
- **A view lists what the transaction holds, whoever made it.** A transaction
  file of another wallet that pays an address in several outputs is shown
  with a line for each, before `signtx` signs it. The short views name the
  address once, as do the reports and the journal, which count what an
  address received in all.
- **With `--json`,** `myoutputs` and `otheroutputs` give one amount for an
  address, its total. `repeatedoutputs` gives what each output pays, for an
  address that several outputs pay, in the order of the transaction. Such an
  address of the portfolio is never the change: its
  [`change` field](transactions.md#hw-txs) is `false`.

**An address by its path.** `--spend-from` and `--change-back` take the path
of an address of the active portfolio in place of the address. Write the path
as the views show it, such as `bip44/1/0`. The path needs its type, since a
payment spends both types and `preparetx` has no `--type`. The portfolio must
have the address already: `addresses` and `addresses --change` list its
addresses. Like an address, a path tells `preparetx` the network of the
payment: the networks where the portfolio has an address at that path.

> **Good to know**
>
> - **An amount without a unit is in whole coins**, or in the unit of the
>   configuration. See [Amounts](command-line.md#amounts).
> - **An amount in `bch` is refused on Bitcoin, and one in `btc` on Bitcoin
>   Cash.** So is `--unit` with the coin of the other chain. See
>   [Amounts](command-line.md#amounts).
> - **Nodes do not relay an output that is too small.** The limit is 546
>   satoshis for a legacy output, and 294 for a native SegWit one. `hw`
>   refuses a payment below the limit, and says what the recipient would get
>   and the limit for its kind of address. Change below the limit goes to
>   the fee.
> - **An account holds as many unsent payments as the `gap`, 20 unless you
>   changed it.** Each pending payment that has change holds a change address
>   of its own. `hw` generates no more unused change addresses than the
>   `gap`, so that a restored wallet finds every change. After that,
>   `preparetx` says
>   `The last 20 change addresses of btc bip44 are held by pending
>   transactions: send or delete some of them, or raise gap in the
>   configuration file`. To prepare a larger batch, for one trip to the
>   offline computer for instance, raise
>   [`gap`](configuration.md#configuration).
> - **A transaction takes at most 100,000 virtual bytes**, the largest that
>   nodes relay. That is about 675 legacy coins, or 1,470 native SegWit ones.
>   `hw` refuses to prepare a larger one. Send the coins in several
>   transactions, choosing them with `--coin`, `--spend-from` or
>   `--spend-from-tag`.
> - **`hw` asks before it prepares a payment when the wallet is behind the
>   chain.** The transaction gets the lock time of the best block the wallet
>   knows, as the transactions of most wallets do. One time in ten, the lock
>   time is up to 99 blocks lower, so that it does not show how long the
>   signing took: a lock time below the best block is no sign that the wallet
>   is behind. When the best block is more than eight hours old, `preparetx`,
>   `send`, `preparesendall`, `sendall` and `bumpfee` ask whether to go on
>   with a lock time of 0, or to sync first.
>   Running `sync` first is the better choice: it also finds the coins spent
>   or received since. `--yes` goes on without asking.
>
>   They ask the same question when the chain may have replaced the block where
>   the last sync of the portfolio that pays stopped. A later sync of another
>   portfolio, such as the one that follows a payment, then no longer found that
>   block in the chain. The coins of the portfolio may no longer exist:
>
>   ```console
>   The portfolio may be behind the chain.
>   The chain may have replaced block 800001, where its last sync stopped.
>   A sync may find coins spent or received since.
>   Prepare the transaction anyway, with a lock time of 0? [y/N]
>   ```
>
>   `sync` ends it. A portfolio beside it that is not behind pays without the
>   question.
> - **`--coin` and `--spend-from` take the coins of the active portfolio.**
>   `hw` refuses a coin or an address of another portfolio. The error names
>   the portfolio that holds it and the `switch` command that makes it
>   active, as in `The coin a1075db5:1 is in portfolio1 of wallet0, not in the
>   active portfolio: run switch 1 --wallet 0 first`. Every payment spends
>   from one portfolio, and coin control stays in the active one. A tag
>   exists in the whole database, so `--spend-from-tag` takes the addresses
>   of the active portfolio that have the tag, and leaves those of the other
>   portfolios.
> - **`--coin` and `--spend-from` set the network of the payment.** The chosen
>   coins and addresses are on one network, and `preparetx` pays on that
>   network. A path counts for each network where the portfolio has an
>   address at that path, and a tag for each network where the portfolio has
>   an address with that tag. When you give `--network`, it must agree with
>   them. You need `--network` when the coins are on several test networks
>   and none of them is the default network. When the coins set a network
>   other than the default one, the refusal of a recipient also names the
>   network of the payment.
> - **The type of the change and the coins depend on each other.** The fee
>   depends on the type of the change output, and the type of the change
>   depends on the coins selected. When there are coins of both types to
>   select from, `hw` first selects for change of the default type. When the
>   coins it selected are all of the other type, it selects again among the
>   coins of that type.
> - **Anyone can recognize change that goes back to an address the payment
>   spends from.** `--change-back largest` and `smallest` always send it
>   there, and so does `--change-back` with such an address. The address is
>   on both sides of the transaction, so anyone who reads the transaction
>   knows which output is your change. With a new change address, nobody can
>   be sure which output is the change. `--tag-change` still keeps that new
>   address in the group of its coins, by its tags.
> - **`--tag` does not choose the coins to spend.** It says what the payment
>   is for. `--spend-from-tag` chooses the coins at the addresses that have a
>   tag, and puts no tag on the transaction. A payment tagged `rent` still
>   selects among every coin of the portfolio.
> - **A refused payment creates no tag.** When `preparetx` prepares nothing,
>   `hw` does not create a new tag that `--tag` named, and
>   [`tags`](tags.md#hw-tags) does not list it.
> - **The change of a payment that mixes groups leaves the groups.** With
>   `--tag-change`, the change gets only the tags that all the coins spent
>   share, and a coin from outside a group does not have the tag of the
>   group. This is the kind of payment that `preparetx` asks about before it
>   prepares it. To keep a payment and its change within one group, use
>   `--spend-from-tag` with `--tag-change`.

## `hw preparesendall`

`hw preparesendall ADDRESS[:AMOUNT]...` prepares a payment of every coin the
portfolio can spend on the network, of both types of address, with no change.
That is the spendable balance `portfolios` shows for that network. An address
with an amount gets that amount. The addresses without one share the rest and
pay the fee. [`sendall`](#hw-sendall) takes the same options, and goes on to
sign the transaction and send it.

```console
hw preparesendall ADDRESS --fee-rate low
hw preparesendall ADDRESS1:0.1 ADDRESS2 --fee-rate median --leave-dust
hw preparesendall ADDRESS --network bch --fee-rate low
hw preparesendall ADDRESS --spend-from-tag kyc --fee-rate low   # empty the addresses of a tag
hw preparesendall MYSEGWITADDRESS --coin-type bip44 --fee-rate low
hw preparesendall MYADDRESS MYADDRESS MYADDRESS --repeat-address --fee-rate low   # three coins of the same value
```

`hw` refuses an address given more than once, which is most often an address
pasted twice. With `--repeat-address`, the address gets an output each time
it is given, each a coin of its own, as for [`preparetx`](#hw-preparetx). So
an address given three times without an amount gets three coins of the same
value.

A dust coin is a coin worth no more than the fee to spend it. `hw` asks
whether to spend the dust coins, unless `--spend-dust` or `--leave-dust`
answers in advance. It shows each dust coin as [`coins`](coins.md#hw-coins) does,
then the fee rates at which the coin is worth spending.

Every coin sent goes into one transaction. When the coins do not all have the
same [tags](tags.md), `hw` names each group and
asks before it prepares anything, as [`preparetx`](#hw-preparetx) does, unless
`--yes` answers in advance. `--spend-from-tag` sends the coins of one tag.

`--network`, `--fee-rate`, `--output`, `--label`, `--tag` and `--yes` work as
for [`preparetx`](#hw-preparetx). So does coin control, which limits the coins
sent. Its options are of two kinds:

- **A chooser names coins to send.** The choosers are `--coin`,
  `--spend-from` and `--spend-from-tag`, and they add up. With a chooser,
  `preparesendall` sends only the chosen coins: every one that can be spent,
  dust coins included. The coins of `--coin` and `--spend-from` must be in
  the active portfolio. They set the network of the payment, and `--network`
  must agree with them.
- **A filter narrows the coins sent, and never adds a coin.** The filters are
  `--min-conf` and `--coin-type`.

The filter `--coin-type` sends the coins of one type only. The last example
moves every legacy coin of a portfolio to a native SegWit address of the same
portfolio, one that `receive --type bip84` gave. The chooser
`--spend-from-tag` sends only the coins at the addresses that have a
[tag](tags.md), which empties a group of
addresses. With both, as in `--spend-from-tag kyc --coin-type bip44`,
`preparesendall` sends the `bip44` coins of the tag and leaves its `bip84`
ones.

The answer lists every coin that the transaction leaves in the portfolio for
a reason that you did not choose, as `coins` shows it, then the reason: dust,
locked by you, by a tag or by a pending transaction, not spendable yet, or
mined with fewer than 100 confirmations. A coin with fewer confirmations than
`--min-conf` asks for is listed too.

The coins that you chose to leave are counted, not listed. A `sendall` that
empties one address of a large wallet leaves every other coin, and their list
would hide the coin that a lock holds. One line gives their count and what
they hold, for the coins not chosen with `--coin`, `--spend-from` or
`--spend-from-tag`, and another for the coins not of the type `--coin-type`
sends:

```console
$ hw preparesendall 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU --coin ad862988:0 --coin ad862988:1 --fee-rate 10
14 Nov 2026 23:21  Outgoing     -0.00050000 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  NoSigHash: 5b391f3d9c1e49b31279c48b9cff2c4185f3ed5cc5455557693025d2846cf4af
  Short id : 5b391f3d
  Created  : 14 Nov 2026 23:21:57 CET
  Fee      : 0.00001920 btc, 10 sat/vB
  Lock time: block 800002
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00048080 btc
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0

4 coins stay in the portfolio:

3 coins, 0.00002646 btc in all: not chosen with --coin, --spend-from or
--spend-from-tag

ad862988:1  14 Nov 2026 23:13      0.00030000 btc  locked by you, 3 confirmations
  at 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  bip44/0/0
  you locked it

Next, sign it:
  hw signtx 5b391f3d
Or export it, to sign it on an offline computer:
  hw exporttx 5b391f3d FILE
```

Here `--coin` names two coins, and one of them is locked: it is listed. The
three other coins of the portfolio are counted.
[`coins`](coins.md#hw-coins) lists them. With `--json`, the answer has every coin
left, counted or listed: each has the keys of a coin of `coins --json`, and
`reason` beside them. `lockingtags` lists the tags that lock the coin against
this payment, and is empty for every other reason.

## `hw signtx`

Signs a pending transaction, or a transaction file. Name a pending transaction
by its nosigHash, in full or by its [short id](command-line.md#short-ids). `signtx` first
shows the transaction, as [`show`](addresses.md#hw-show) does. It then asks for the
mnemonic and the passphrase of the wallet, or for the shares of its backup.
Check what it shows before you type the mnemonic, and stop it with Ctrl-C if
it is not the payment you mean. On a computer that syncs the portfolio, a
`Warning` line names
[an output that a recovery would not find](transaction-files.md#an-output-that-a-recovery-would-not-find).
Once the transaction is signed, `signtx` prints the txid and the file it
wrote. `signsweep` shows the transaction in the same way before it asks for
the keys. A script can give the master private
key of the wallet in place of the mnemonic and the passphrase: see
[Scripts](scripts.md#scripts).

```console
hw signtx NOSIGHASH
hw signtx --input unsigned.psbt --output signed.psbt
hw signtx --input payment.psbt --yes        # sign the file in place, without the question
```

Without `--output`, `signtx` offers to replace the `--input` file with the
signed transaction, since the unsigned file is of no use once it is signed.
It asks this before it asks for the mnemonic. `--yes` answers the question in
advance, for [scripts](scripts.md#scripts): `signtx` then signs the file in place. A
script gives `--yes` or `--output`. Otherwise the question takes the line of
the mnemonic as its answer, reads it as a no, and `signtx` stops. With
`--output`, the `--input` file stays as it is, even with `--yes`. A file that
you cannot write, made read-only for instance, is refused before the question:
`The file payment.psbt could not be written: permission denied`. Through a
link, the signed transaction goes into the file that the link leads to.

One mnemonic signs a transaction that spends `bip44` and `bip84` coins
together, since it gives the keys of both accounts.

`signtx` signs the coins of the wallet, and asks for the mnemonic only when
it has something to sign. It refuses a [sweep](sweeps.md#hw-preparesweep), which
spends no coin of the wallet, and names the command that signs it:
`hw signsweep` with the same hash or the same file. It also refuses a
transaction that spends a coin from outside the wallet beside coins of the
wallet, while that coin is not signed: the other signer signs first, and
`signtx` last.

`signtx` checks all it can before it asks for the mnemonic, so that you never
type it for nothing. It refuses these too, before the mnemonic:

- A transaction that pays no fee: `The transaction pays no fee`.
- A file in which the input of another signer has a signature that does not
  sign its coin in this transaction, or that has another sighash than ALL.
  The refusal names the input, its address and the sighash. A signature with
  another sighash signs only a part of the transaction. With NONE, anyone
  could change where the coins go once the transaction is out. With
  ANYONECANPAY, anyone could take the signature into another transaction.
  A Taproot signature is checked in the same way. Its default sighash signs
  the whole transaction, as ALL does, so `signtx` takes it.
- A pending transaction that was sent already, or that is in
  [conflict](transactions.md#hw-pendingtxs), named by its hash or by its
  file. No signature is of use to it. For a transaction in conflict, the
  refusal names the `deletetx` that deletes it, as `broadcast` does.

`signsweep` refuses the same before it asks for the keys.

`signtx` refuses a transaction that spends a locked coin, before it asks for
the mnemonic: a coin you locked with [`lockcoin`](coins.md#hw-lockcoin), or a coin
that a [tag locks](tags.md#hw-tag), unless the payment named the tag with
`--spend-from-tag`. This holds for a pending transaction and for a file. The
refusal names the coin, the lock, and the command that unlocks the coin.

`signtx` finds the portfolio from the transaction, whichever portfolio is
active. When a transaction moves funds between two portfolios, the portfolio
that pays signs it. `signtx` then shows the transaction as that portfolio
sees it, and says so when that portfolio is not the active one. When
`signtx` cannot tell between several portfolios, it takes the active one if
it is among them. Otherwise it names them, and you switch to the one to use.
[What each command takes](wallets-and-portfolios.md#what-each-command-takes) gives the rule.

On an offline computer, `signtx` refuses a file of a portfolio that the
database does not have: "The transaction does not involve this wallet". That
happens on a computer where you made `portfolio0` alone, when you give it a
file of `portfolio1`. There, `newportfolio --existing` adds the next
portfolio of the mnemonic, and `importwallet` adds the portfolios of a file
of the whole wallet.

## `hw broadcast`

Sends a signed transaction to the network. Sending cannot be undone, so
`broadcast` first shows the transaction and asks. After it sends, it waits up
to ten seconds for the server to list the transaction. `--yes` sends without
asking first, for scripts.

```console
hw broadcast TXID
hw broadcast --input signed.psbt
```

A file may hold a transaction that the wallet does not hold as pending, such
as a payment that another computer with the same wallet prepared.
`broadcast --input` finds its portfolio as [`show`](addresses.md#hw-show) does, shows the
transaction as that portfolio sees it, and sends it on the network of that
portfolio. When the file spends a coin that a pending transaction of the wallet
spends too, a `Warning` line names both before the question: see
[a coin that a pending transaction holds](transaction-files.md#a-coin-that-a-pending-transaction-holds).

Once the server lists the transaction, `broadcast` syncs the wallet, as
[`send`](#hw-send) does: the portfolio that paid, and any other portfolio of
the wallet that the transaction pays, on the network of the transaction. The
payment is then in [`txs`](transactions.md#hw-txs) and no longer pending, and its change is
there for the next payment. The answer is the txid, since the transaction did
not change after you read it, then these portfolios, and what each holds and
can spend:

```console
$ hw broadcast 89c70fb2
22 Nov 2026 23:15  Outgoing     -0.00022260 btc  signed, not sent, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  Txid     : 89c70fb28c9c6d302c3c623e1050e0e1e357686c4101d905f65772d2f274db14
  Short id : 89c70fb2
  Created  : 22 Nov 2026 23:15:34 CET
  Fee      : 0.00002260 btc, 10 sat/vB
  Lock time: block 800002
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0
Send this transaction to the network? This cannot be undone. [y/N] y
Sent, txid 89c70fb28c9c6d302c3c623e1050e0e1e357686c4101d905f65772d2f274db14

portfolio0  btc
  total 0.00027740 btc, spendable 0.00027740 btc, 1 coin
```

With `--yes`, nothing shows the transaction before it is sent. The answer
then starts with the transaction in full, marked as `sent`, in place of the
line of the txid. Either way, `broadcast` shows the transaction once.

When that sync fails, the transaction is still sent. `broadcast` says so,
names [`sync`](wallets-and-portfolios.md#hw-sync) as the next step, and exits as a success. The
portfolio that paid syncs first. When its sync failed, the transaction
stays pending and marked as sent until a sync finds it. When the server
failed only after it, in the sync of another portfolio that the payment
pays, the transaction is already in `txs` of the portfolio that paid. A sync
that stops for another reason, as with a no to the question of a scan, is
undone whole: the transaction then stays pending and marked as sent, whichever
portfolio the sync stopped in.

The server hands the transaction to a node. When the server can tell that
no node will accept the transaction, it says why, as for a coin that is spent
already. `broadcast` then fails with what the server said. The transaction
stays signed and not sent, and the failure ends with the two commands that
take it from there:

```console
$ hw broadcast 3f2a9c1e --yes
Error: The store at https://api.haskoin.com/ refused the transaction: "The
transaction spends an output that a confirmed transaction has spent:
3b273748d0c04a80d77cc5530af411b3b907480b5d25f1146ae684dd9ef753ab:0 by
747fbb653f5e226ed66c8b59d2d60c90c342dd6b641bd64f4a02b553c8303964". The
transaction is signed and stays pending: broadcast 3f2a9c1e sends it again, and
deletetx 3f2a9c1e deletes it and frees its coins
```

Every sending that cannot have left the computer ends that way, after you
agreed to it: a server that cannot be reached, a server that is too busy to
take the request, a node that refuses. Nothing is lost, and the same
`broadcast` works once the server is back:

```console
$ hw broadcast 3f2a9c1e --yes
Error: The store at https://api.haskoin.com/ could not be reached: the
connection failed. The transaction is signed and stays pending: broadcast
3f2a9c1e sends it again, and deletetx 3f2a9c1e deletes it and frees its coins
```

That holds for `broadcast --input` too. The wallet may hold the unsigned
version of the transaction of the file, as after `preparetx` when another
computer signs. Once you agreed to the sending, with a yes or with `--yes`,
the wallet keeps the signed version of the file, whatever comes of the
sending, and `broadcast TXID` sends it again without the file. When you
answer no, or when `broadcast` refuses the transaction before it asks, the
wallet keeps what it held. A file of a transaction that the wallet does not
hold changes nothing in the wallet: the failure then says that the file is
not changed, and that `broadcast --input` sends it again. The one exception
is a transaction that the server took, or may have taken, and does not list,
below.

When a node refuses the transaction and says why, the server passes the
reason on, as for a fee under what the network relays:

```console
$ hw broadcast 3f2a9c1e --yes
Error: The store at https://api.haskoin.com/ refused the transaction: "A node
refused the transaction: min relay fee not met, 2260 < 4520". The transaction is
signed and stays pending: broadcast 3f2a9c1e sends it again, and deletetx
3f2a9c1e deletes it and frees its coins
```

The server lists a transaction a moment after its node took it. `broadcast`
waits up to ten seconds for that, and fails when the server does not list the
transaction:

```console
$ hw broadcast 3f2a9c1e --yes
Error: The transaction was handed to the network but the store has not seen it
after 10 seconds. It may still be confirmed, so do not pay again. The
transaction stays pending as sent: sync looks for it and sends it again, and
deletetx 3f2a9c1e gives it up
```

`hw` cannot tell then whether the network has the transaction. The node of
the server took it, so the server may only be late, and the payment may
still be confirmed. So the transaction stays pending, marked as sent, and
`hw` does not call it "not sent".

The same goes when the request went and `hw` got no answer that says what
came of the transaction: the server did not answer in time, the connection
closed, the answer cannot be read, or the server failed while it handed the
transaction to its node. The server may have taken the transaction. So `hw`
marks it as sent, and waits for the server to list it, as above. When the
server lists it, the transaction is sent, and `broadcast` answers as for any
other. When it does not, `broadcast` fails with what it got in place of an
answer:

```console
$ hw broadcast 3f2a9c1e --yes
Error: The store at https://api.haskoin.com/ could not be reached: it did not
answer in time. The transaction may have been handed to the network all the
same. It may still be confirmed, so do not pay again. The transaction stays
pending as sent: sync looks for it and sends it again, and deletetx 3f2a9c1e
gives it up
```

After either failure:

- **Do not pay again.** The pending transaction holds its coins, so a new
  payment spends other coins. If both are confirmed, the recipient is paid
  twice.
- [`sync`](wallets-and-portfolios.md#hw-sync) looks for the transaction. It removes it from the
  pending transactions once the server lists it, and sends it again while
  the server does not.
- On Bitcoin, [`bumpfee`](#hw-bumpfee) replaces it at a higher fee. The
  replacement spends the same coins, so only one of the two can be confirmed.
- [`deletetx`](transactions.md#hw-deletetx) gives the transaction up. It asks first, and says
  what a new payment then risks.

With `--input`, a file of a transaction that the wallet did not hold changes
the wallet once the server took the transaction, or may have taken it. A
transaction of one of your portfolios becomes a pending transaction, marked
as sent, so that it holds its coins until a sync finds it on the network. It
replaces the pending transactions that its file says it replaces, as a
[`bumpfee`](#hw-bumpfee) replacement does when it is sent. `hw` keeps nothing
of a transaction of no portfolio, or of one that cannot become pending, as
when another pending transaction holds one of its coins. The failure then
says that the wallet does not hold the transaction.

> **Good to know**
>
> - **`broadcast` refuses a transaction that spends a locked coin.** That is
>   a coin you locked with [`lockcoin`](coins.md#hw-lockcoin), or a coin that a
>   [tag locks](tags.md#hw-tag), unless the payment named the tag with
>   `--spend-from-tag`. It holds for a pending transaction and for a file,
>   with `--yes` too, and `broadcast` refuses before it asks. A lock that
>   comes after a transaction was signed still stops it here.
> - **`sync` sends again a transaction you sent, when the server does not
>   list it.** That is a transaction that is still pending: the sync after
>   its sending failed, or the server took it and did not list it. When the
>   server does not list the transaction after that,
>   [`sync`](wallets-and-portfolios.md#hw-sync) says so on every run, with what the server said or
>   with the fact that the server does not list it, until you delete the
>   transaction with [`deletetx`](transactions.md#hw-deletetx). That happens to a
>   transaction that the network refuses for good, for example because its
>   fee is too low to relay.
> - **A payment that `sync` has seen is no longer pending.** `broadcast` has
>   nothing to send for it, and says so. [`txs`](transactions.md#hw-txs) shows its state. On
>   Bitcoin, [`bumpfee`](#hw-bumpfee) replaces a payment that stays
>   unconfirmed. It is pending again when the server stops listing it.
> - **`sync` sends again a payment that the server stopped listing.** A node
>   drops an unconfirmed transaction when its mempool is full, when the
>   transaction is too old, or when the node stops without saving its
>   mempool. The server then stops listing it. When no other transaction
>   spends its coins, the next `sync` makes the payment pending again,
>   marked as sent, and sends it again. It holds its coins until it is
>   confirmed, replaced or deleted. [`pendingtxs`](transactions.md#hw-pendingtxs)
>   lists it, and `txs` does not until the server lists it again. Other
>   nodes may still hold it, so do not pay again from other coins. On
>   Bitcoin, `bumpfee` replaces it at a higher fee.
>   [`deletetx`](transactions.md#hw-deletetx) gives it up. A payment that you
>   received stays dead: `hw` holds no coin for it.

## `hw bumpfee`

`hw bumpfee TXID` prepares a replacement for an unconfirmed payment. The
replacement pays a higher fee. Use it when a payment is stuck because its fee
is too low. It works on Bitcoin only, since Bitcoin Cash does not replace
transactions. Sign and send the replacement like any payment.

```console
hw bumpfee TXID --fee-rate high
hw signtx NOSIGHASH
hw broadcast TXID                           # the txid of the replacement
hw bumpfee TXID --fee-rate high --yes       # asks nothing, in most cases
hw bumpfee TXID --fee-rate high --recipients-pay   # the recipients pay it
```

The extra fee comes out of the change. When the change cannot pay it, `hw`
offers to add confirmed coins of the portfolio, of either type. It shows the
coins it offers to add as [`coins`](coins.md#hw-coins) does. When no coin can be
added, or when you decline them, `hw` offers to take what is missing from
what the recipients receive, and asks which of them pays. `bumpfee` adds no
coin that a payment could not spend, such as a coin that you or a tag locked.
When it has no coin to offer and the portfolio holds such coins, it says how
much they are worth, so that you can unlock one of them instead of making a
recipient pay.

`--yes` takes the first of these that can pay:

1. the change;
2. confirmed coins of the portfolio, added;
3. a lone recipient, who receives less;
4. all the recipients, in equal shares, the first one also paying the
   remainder.

When equal shares would leave a recipient below the dust limit, `hw` still
asks which one pays alone. `--yes` picks no recipient.

With `--recipients-pay`, the recipients pay the extra fee, in equal shares,
as they pay the whole fee with
[`preparetx --recipients-pay`](#hw-preparetx). The change keeps its amount,
and `hw` adds no coin, even with `--yes`. `hw` does not ask who pays.

`bumpfee` finds the portfolio from the transaction, whichever portfolio is
active, as `signtx` does. It is the portfolio that holds the transaction.
When several portfolios hold it, it is the one that pays it. When `bumpfee`
cannot tell, it takes the active portfolio if it is one of them. Otherwise it
names them, and you switch to the one that pays.

`--output FILENAME` also writes the replacement to a new file, a PSBT, as
`preparetx --output` does. `--yes` also answers the other questions: about a
high fee rate, about a wallet behind the chain, about the payments that spend
the change, and about coins of different tags.

While the replacement is pending, it locks the coins of the stuck payment:
its change, and what it paid another portfolio of the wallet. The network
keeps only one of the two transactions. Once the replacement is sent, the
stuck payment is gone, and its coins with it. A payment that spent one of
them would be removed too, and its recipient would never be paid. So `hw`
spends none of them: [`coins`](coins.md#hw-coins) shows them `locked by tx`, and a
payment that names one with `--coin` is refused, with the replacement:

```console
$ hw preparetx ADDRESS:0.0004 --fee-rate 10 --coin e9be205d:1
Error: None of the coins chosen can be spent now:
e9be205d737e395af2f7ad06e5a9a2485bf394ffa490ebff9602fe25cda2df36:1, the pending
transaction 0c5868e9 replaces the payment it comes from
```

[`deletetx`](transactions.md#hw-deletetx) deletes the replacement and frees those coins.
They are also free again when a block confirms the stuck payment before you
send the replacement: nothing replaces a confirmed payment, so delete the
replacement.

Once the replacement is sent, [`txs`](transactions.md#hw-txs) shows the stuck payment as
dead, and names the replacement on it: `replaced by 2b69e4f4`. To raise the fee again, give `bumpfee` the txid of the
replacement. `bumpfee` refuses the txid of the dead payment, and names the
replacement to bump instead.

The replacement takes the [tags](tags.md) of the
payment it replaces, as it takes its label. It is the same payment, so you find
it under the same tag whichever of the two the network keeps.

The change keeps its address, and that address keeps its tags: `bumpfee` puts
no tag on an address and takes none off. When `bumpfee` adds a coin from
outside the group of the change, you can take the tag off the change address
with [`untag`](tags.md#hw-untag). When the payment had no change and the
replacement has some, the change goes to a new change address, which has no
tag.

A coin that `bumpfee` adds may not have the same tags as the coins the
payment spends already. It is then of another group, and the replacement
joins the two groups, as a [payment that spends both](#hw-preparetx) does.
`bumpfee` names the groups and asks once more, after the question about the
coin, before it replaces anything. It does not ask again about the groups
that the payment joined when you prepared it.

> **Good to know**
>
> - **Change sent back with `--change-back` may count as a payment.** Change
>   sent back to an address the payment spends from is still change, and pays
>   the extra fee. `--change-back largest` and `smallest` always send it to
>   such an address. `hw` cannot tell change sent to another receiving
>   address from a payment to yourself. The replacement keeps it, and does
>   not take the extra fee out of it. The views list it under `To` for the
>   same reason: the extra fee comes from what they list under `Change`.
> - **A payment has one change output.** When a payment pays an address it
>   spends from and sends its change to a new change address, that payment
>   to yourself is kept, and the change pays the extra fee.
> - **The outputs of `--repeat-address` are payments.** When the payment paid
>   an address in several outputs, the replacement keeps each of them with
>   its amount, even at an address the payment spends from. None of them
>   counts as change, so none pays the extra fee.
> - **A transaction with one output has no change.** When a `sendall` moved
>   coins to one address of the portfolio, that address is what the
>   transaction pays, even when it is a change address or an address the
>   transaction spends from. `bumpfee` treats it as any recipient: it offers
>   to add a coin, or to take the extra fee from what the address receives.

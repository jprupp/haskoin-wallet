# Coins

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

## `hw coins`

Lists the coins of the active portfolio, grouped by network. A coin is an
unspent output of a transaction, written `TXID:INDEX`. On `btc`, the `bip44`
and the `bip84` coins are listed together, since a payment spends both.
`--network` and `--type` show one network or one type only.

On each network, the coins are listed in the order of the chain, the newest
first, as [`txs`](transactions.md#hw-txs) lists the transactions. The unconfirmed coins come
first, then the others by their block and their position in it. `--reverse`
lists the oldest coins first, and the unconfirmed ones last. The times shown
follow that order only nearly, since the time of a block can be earlier than
the time of the block before it. Each coin takes two lines:

1. The [short id](command-line.md#short-ids) of the coin, such as `a1075db5:1`, which
   `lockcoin` and `--coin` take. Then the time of the transaction that paid it,
   its value, its state, which says whether a payment can spend it now, and
   its confirmations, up to `999+ confirmations`. A coin that a payment can
   spend is `spendable`. A coin that a pending transaction spends is
   `locked by tx`. So is a coin of a payment that a pending
   [replacement](payments.md#hw-bumpfee) replaces, since the coin goes away once the
   replacement is sent. `--verbose` and [`show`](addresses.md#hw-show) name that pending
   transaction. A coin that you locked with `lockcoin` is `locked by you`.
   A coin at an address that has a [tag that locks its coins](tags.md#hw-tag) is
   `locked by tag`. A coin of Bitcoin Cash that
   [holds tokens](#coins-that-hold-tokens) is `locked by tokens`.
   Two kinds of coins that nothing locks wait. An unconfirmed payment from
   another wallet is `not spendable yet`, until it confirms. A coinbase coin
   is a coin that the first transaction of a block pays, as the reward of
   the miner of that block. The network lets nobody spend it before it has
   100 confirmations. Until then, the line says that the coin is mined and
   counts its confirmations, as in `mined, 99 of 100 confirmations`. On
   Bitcoin Cash, the wait is 60,000 seconds of block time, which is 100
   blocks while they are ten minutes apart and 1,000 blocks when they are
   one minute apart, as they are from May 2027 (see
   [one-minute blocks](#bitcoin-cash-and-its-one-minute-blocks)). A coin
   mined just before then waits for a number of confirmations between the
   two, and the line says which.
2. The address that holds it, in full, with its type and its derivation path,
   such as `bip44/0/0`, then the label of the address, or `change address` when
   it is one, and the [tags](tags.md) of the
   address, each between brackets.

`coins` is the only listing whose compact view gives an address of the wallet
in full. The address that holds a coin tells the coin apart better than its
path does. The address also tells the type of the coin, as the path does: a
legacy address holds a `bip44` coin, and a native SegWit address a `bip84`
coin. `coins` is also the only view that keeps the whole label of an address
on the line of the address, so that each coin takes two lines. In the other
views, the label goes on the line below an address shown in full, and it
stays on the same line where the view gives only the path.

`--verbose` starts each coin with the time of its transaction, and gives the
full count of the confirmations on the first line. It says in full what locks
a coin: `locked by a pending transaction` for a coin that a pending
transaction spends, and `locked by a pending replacement` for a coin of a
payment that a pending transaction replaces. Its fields follow: the
label of the transaction that paid the coin, the coin in full and its short
id, the block that holds it, the time of the transaction to the second, and
the address in full with its path. The label and the tags of the address are
on the line below the address. An unconfirmed coin is in no block yet, and
shows none.

A coin that a pending transaction locks has one more field, `Locked by`. It
names that transaction by the hash [`pendingtxs`](transactions.md#hw-pendingtxs) shows for
it: its nosigHash, or its txid once it is signed. To get the coin back, sign
and send that transaction, or delete it with [`deletetx`](transactions.md#hw-deletetx),
which takes the hash. `--json` gives the same hash under `lockedby`, and the
spreadsheets in the column `Locked by`.

```console
$ hw show da6b05b2:0
14 Nov 2023 23:13      0.00050000 btc  locked by a pending transaction, 3 confirmations
  Coin     : da6b05b2ecdd822700a84064fbb0e7f64fb071c068a21b3ed6d8b2fc170c0c39:0
  Short id : da6b05b2:0
  Locked by: 356fc7775112bc59cf6a97928b939b1398bfa20aa9a32dad305812f731a73e37
  Block    : 800000
  Time     : 14 Nov 2023 23:13:20 CET
  Address  : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  bip44/0/0
  Account  : portfolio0  btc  bip44
```

A coin has no label and no tag of its own: it is in the groups of
its address. The change of a payment you made shows no label of its
transaction, since that label says what the payment was for, not what its
change is.

`--tabular` shows each coin on one row of a table: the short id of the coin,
the time of its transaction, its value with its unit, its state, its
confirmations up to `999+`, the address that holds it with its path, the tags
of the address, and its label. The state of a coinbase coin that has not
matured is `mined, needs 100` there (or the number it needs), beside the
confirmations that it has.

`--tag TAG` lists only the coins at the addresses that have the tag. Repeat
it for several tags: the listing then shows the coins at the addresses that
have any one of them. These are the coins that
[`--spend-from-tag`](payments.md#hw-preparetx) chooses, so list them before you pay from
a tag. The first line of the listing names the tags, as in
`Coins at addresses tagged kyc or cold`.

`--untagged` lists only the coins at the addresses that have no tag: the
coins that no `--spend-from-tag` chooses. The first line is then
`Coins at addresses without a tag`. With `--tag` as well, the listing shows
both.

`--csv FILE` writes the coins to a [CSV file](listings.md#listings): the wallet, the
portfolio, the network and the type of each, the coin as `TXID:INDEX`, in full
and by its short id, its txid in full and by its short id, the index of its
output, the time of its transaction, its value, state, confirmations and
block, the address that holds it with its path and chain, the label and the
tags of the address, and the label of the transaction. The txid has columns of
its own, so that you can match a coin with its transaction in the file of
[`txs`](transactions.md#hw-txs). The state is worded as `--verbose` words it, but for a
coinbase coin that has not matured, which is `mined, needs 100` (or the
number it needs) as in the table.

[`show TXID:INDEX`](addresses.md#hw-show) shows one coin, with every detail, and the
account that holds it.

**A coin that is gone.** A coin copied from a listing of before may be gone
since. `show`, `lockcoin`, `unlockcoin`, `--coin` and `coins --after` then
say what became of it, and name the transaction to look at:

```console
$ hw lockcoin a16ab47f:0
Error: The coin a16ab47f:0 was spent by the transaction a94ab55b. hw show
a94ab55b shows it
```

When the network dropped the transaction that made the coin, as when its
sender replaced it, they say `The coin a16ab47f:0 does not exist: the network
dropped the transaction that made it`. A coin that the wallet never had, or an
index that the transaction does not have, is `The wallet has no coin
a16ab47f:7`.

**Before the first sync.** Until the portfolio has synced on a network, `hw`
knows nothing about what its addresses hold there, and has no coin to list.
When the portfolio has addresses on such a network, the listing shows one
line for it, in every view, and no coin:

```console
$ hw coins
portfolio0  btc  not synced
```

`not synced` does not mean that the addresses hold no coin
([`addresses`](addresses.md#hw-addresses) says more). With `--json`, the group of such a
network has the key `synced`, which is then `false`, and no coin. A `--csv`
file has no row for it. A network where the portfolio has no address has no
line.

```console
hw coins
hw coins --network btc --type bip44         # the legacy coins on Bitcoin
hw coins --verbose
hw coins --tabular
hw coins --csv coins.csv
hw coins --locked                           # the coins a transaction, lockcoin or a tag locks
hw coins --tag kyc                          # the coins --spend-from-tag kyc chooses
hw coins --untagged                         # the coins at untagged addresses
hw coins --reverse                          # the oldest coins first
```

> **Good to know**
>
> - **Unconfirmed payments from others cannot be spent.** The sender can still
>   replace them until they confirm. The unconfirmed coins of your own
>   transactions can be spent: their change, and what one of your portfolios
>   pays another.
> - **A mined coin waits for 100 confirmations.** A block can still be
>   replaced by another one, and its reward then no longer exists. The
>   network therefore refuses every payment that spends a coinbase coin with
>   fewer confirmations than that, and so does `hw`. On Bitcoin Cash it
>   waits for more than 100 once its blocks are one minute apart
>   ([below](#bitcoin-cash-and-its-one-minute-blocks)). Until then, the value of
>   the coin is in the unspendable amount of [`balances`](addresses.md#hw-balances), and
>   `--json` gives the coin `"immature": true`, and its `"maturity"` is the
>   confirmations it needs. A payment that names it with
>   `--coin` is refused with `a mined coin has not matured: coins shows the confirmations it needs`.

## `hw lockcoin`

Keeps a coin from being spent, until [`unlockcoin`](#hw-unlockcoin) frees it. A
wallet file that [`importwallet`](wallets-and-portfolios.md#hw-importwallet) reads may lock a
coin too, and never unlocks one.
Name the coin by its [short id](command-line.md#short-ids), as `coins` shows it, or in full.
`lockcoin` answers with the coin in every detail, as `coins --verbose` shows
it, then the account that holds it. That field says so when the account is
not in the active portfolio.

```console
hw lockcoin TXHASH:1
hw lockcoin a1075db5:1                      # the short id coins shows
```

`lockcoin` finds the coin by itself, so it locks the coin whichever portfolio
is active. The test networks share their keys, so the wallet may have the
same coin on several of them. `--network` then says which coin to lock.

`lockcoin` locks the coin you name, and no coin that arrives after it. To
keep a whole group of addresses out of your payments, such as savings, make
the tag of the group lock its coins with
[`hw tag TAG --lock-coins`](tags.md#hw-tag). The two locks are separate. You can
lock with `lockcoin` a coin that a tag locks. The coin then stays locked even
for a payment that names the tag with `--spend-from-tag`.

The lock stays while the coin confirms. Until a block holds a payment, its
sender can replace it, to raise its fee. The same money then arrives as
another coin, with another id, at the same address. [`sync`](wallets-and-portfolios.md#hw-sync) moves
the lock to that coin, and names both coins:

```console
$ hw sync
portfolio0  btc
  total 0.03000000 btc, spendable 0.00000000 btc, unspendable 0.03000000 btc, 1 coin
  synced at block 975304
  2 transactions and 2 coins updated
  lock moved from 527a7424:1 to eb711dff:0, the coin that replaced it
```

`unlockcoin` then takes the new id. The lock goes away with the coin in the
other cases: when a transaction made elsewhere spends the coin, when the
network drops its payment, and when the replacement no longer pays the
address.

The lock holds against every transaction, and not only against the payments
you prepare. [`importtx`](transactions.md#hw-importtx), [`signtx`](payments.md#hw-signtx) and
[`broadcast`](payments.md#hw-broadcast) refuse a transaction that spends the coin. So a
file that was prepared before the lock, or on another computer, does not
spend it:

```console
$ hw signtx --input old.psbt --output signed.psbt
Error: The transaction spends the coin 3b273748:1, which is locked by you:
unlockcoin 3b273748:1 unlocks it
```

> **Good to know**
>
> - **`lockcoin` refuses a coin that a pending transaction spends.** The lock
>   would say that nothing spends the coin, while a payment that does waits
>   to be signed or sent. `lockcoin` names that transaction. Delete it with
>   [`deletetx`](transactions.md#hw-deletetx), then lock the coin:
>
>   ```console
>   $ hw lockcoin 3b273748:1
>   Error: The pending transaction 885c608d spends the coin already: deletetx
>   885c608d frees it
>   ```
>
>   `lockcoin` also refuses a coin of a payment that a pending
>   [replacement](payments.md#hw-bumpfee) replaces, and names the replacement. The coin
>   goes away once the replacement is sent.
> - **The locks are those of this computer.** An offline computer that never
>   ran `sync` holds no coin, so it has no lock to check, and signs. The
>   computer that sends the transaction checks its own locks.

## `hw unlockcoin`

Frees a coin that [`lockcoin`](#hw-lockcoin) locked. It answers with the coin
in every detail, and takes `--network`, as `lockcoin` does.

```console
hw unlockcoin TXHASH:1
```

`unlockcoin` removes only the lock of `lockcoin`. To free a coin that a
pending transaction locks, delete that transaction with
[`deletetx`](transactions.md#hw-deletetx). `unlockcoin` names it:

```console
$ hw unlockcoin 3b273748:1
Error: The coin is locked by the pending transaction 885c608d, which spends it,
not by lockcoin: deletetx 885c608d frees it
```

`unlockcoin` also refuses a coin that a [tag locks](tags.md#hw-tag), and says what
unlocks it:

```console
$ hw unlockcoin 3b273748:1
Error: The coin is locked by a tag of its address, not by lockcoin. hw tags
shows the tags that lock their coins: hw tag TAG --unlock-coins unlocks them,
and --spend-from-tag TAG spends them
```

## Coins that hold tokens

On Bitcoin Cash, a coin can hold tokens (CashTokens) beside its satoshis. The
tokens are written in the output of the coin, and whoever spends the coin
decides where they go. `hw` does not handle tokens. A payment of `hw` has no
output that carries them, so a payment that spent such a coin would destroy
its tokens. `hw` therefore never spends a coin that holds tokens.

Such a coin is still a coin of the wallet, at one of its addresses, so `hw`
shows it and counts it:

- [`sync`](wallets-and-portfolios.md#hw-sync) tells when one arrives, in the lines of its portfolio,
  with what the new coins hold:

  ```console
  $ hw sync
  portfolio0  bch
    total 0.00080000 bch, spendable 0.00050000 bch, unspendable 0.00030000 bch, 2 coins
    synced at block 800002
    1 transaction and 2 coins updated
    1 new coin holds tokens (CashTokens): 0.00030000 bch, which hw never spends
      a wallet that handles tokens moves it, with the same mnemonic
  ```

- [`coins`](#hw-coins) lists it as `locked by tokens`.
- [`balances`](addresses.md#hw-balances) counts it in the total and in the unspendable
  amount, and `balances --verbose` gives it as `Locked by tokens`.
  [`portfolios`](wallets-and-portfolios.md#hw-portfolios) and `sync` count it in the same two amounts.
  The totals of `addresses` and `txs` count it too, so every view agrees with
  the chain.

Nothing opens this lock. The payment commands leave the coin where it is, and
a `sendall` names it among the coins that stay. [`unlockcoin`](#hw-unlockcoin)
refuses it, and so does `--coin`. [`preparesweep`](sweeps.md#hw-preparesweep) and
`sweep` leave such a coin at the address of its key, sweep the other coins,
and name the coin below the sweep. `signtx` and `signsweep` refuse a
transaction made elsewhere that spends one.

To move the coin and its tokens, use a wallet that handles the tokens of
Bitcoin Cash, with the same mnemonic and passphrase: the coin is at an
address of the `bip44` account of Bitcoin Cash, `m/44'/145'/N'` for portfolio
`N`. Once that wallet has spent the coin, the next `sync` removes it from
`hw`.

> **Good to know**
>
> - **The satoshis of the coin stay with its tokens.** A coin that holds
>   tokens usually holds few satoshis. `hw` cannot spend them without the
>   tokens.
> - **`hw` gives no token-aware address.** A wallet that handles tokens writes
>   its address in a form that starts with `z`, to tell a sender that it can
>   take tokens. `hw` shows the plain form alone, which starts with `q`. Both
>   forms name the same script, so tokens sent to an address of `hw` arrive
>   all the same.

## Bitcoin Cash and its one-minute blocks

Bitcoin Cash changes the time between its blocks from ten minutes to one
minute, as of the first block whose median time past is 12:00 UTC on 15 May
2027 or later ([CHIP-2025-03](https://gitlab.com/0353F40E/ebaa/-/blob/main/CHIP-2025-03.md)). From then on the chain counts what
it counted in blocks in _ticks_, the seconds of block time between blocks:
600 for each block of ten minutes, and 60 for each block of one minute.
`hw` follows the rules:

- A mined coin waits 60,000 ticks, which is 100 blocks of ten minutes and
  1,000 blocks of one minute. `coins` tells how many confirmations each
  coin needs, so a coin mined in the last blocks before the change shows a
  number in between.
- The lock time of a transaction that `hw` prepares counts blocks of ten
  minutes still: it is the ticks of the best block over 600, which is the
  height of the best block before the change.
- `fees` reads an hour of blocks that paid fees, counted in ticks: six
  blocks, then sixty, and a mix of the two right after the change.
- A relative lock of a transaction in a file is shown in time, as in
  `has been confirmed for about 7 days`: it is 600 ticks to the block,
  before and after the change.

Bitcoin and the other chains are not changed. `hw` learns where the chain changed when it syncs, and keeps it with the best
block, so that a computer that is offline counts the same.

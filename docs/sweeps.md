# Sweeps

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

## `hw sweep`

`hw sweep --sweep-to ADDRESS` moves coins whose private keys you hold, from
an old wallet for example, to new addresses, in one command. It prepares the
sweep as [`preparesweep`](#hw-preparesweep) does, shows it, signs it with the
private keys as [`signsweep`](#hw-signsweep) does, and sends it as
[`broadcast`](payments.md#hw-broadcast) does. The result is the same as when you run the
three commands one after the other with the same options.

```console
hw sweep --sweep-to MYADDRESS --fee-rate median                       # type the keys when asked
hw sweep --key-file keys.txt --sweep-to MYADDRESS --fee-rate median
hw sweep --key-file keys.txt --sweep-to MYADDRESS --fee-rate 5 --label "old paper wallet"
hw sweep --key-file keys.txt --sweep-to ADDRESS1:0.001 --sweep-to ADDRESS2 --fee-rate low
hw sweep --key-file keys.txt --sweep-to ADDRESS --network bch --fee-rate low   # to an address of no portfolio
```

`sweep` needs the private keys and the server at the same time, so it runs on
an online computer. A computer that was tampered with can steal a private key
that it reads. Use `sweep` for keys that you are willing to give to this
computer. To keep the keys offline, sweep in three steps instead:
`preparesweep` here, `signsweep` on the offline computer, and `broadcast`
here.

**The keys.** `--key-file FILE` names the file that holds the keys. Without
it, or with `--key-file -`, `sweep` asks for them on the terminal, where they
are not shown. Type one or more on a line, or paste a list that has a key on
each line. `sweep` says how many keys it has read after each line, and an
empty line ends them, as for `preparesweep --key-file -`. `sweep` takes every
coin at the addresses of the keys.

**The options** are those of [`preparesweep`](#hw-preparesweep), all but
`--output`, `--sweep-from`, `--address-file` and `--coin`. `sweep` writes no
file. It signs at once, so every coin it takes needs its key, and the keys
name the coins. The other options mean the same, and they build the same
sweep. The section of `preparesweep` explains the destinations, the dust
coins, the portfolio and the network of a sweep, and the fee. Without
`--fee-rate`, `sweep` shows the rates and asks.

**What you see.** `sweep` reads the keys first, because the keys say which
coins the sweep takes. It then shows the sweep once, in the form of the
answer of `preparesweep`, with the dust coins that it leaves below it. Then
it asks whether to sign the sweep and send it:

```console
$ hw sweep --sweep-to 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj --fee-rate 10 --label "old paper wallet"
Private keys (WIF, minikey or hex, separated by spaces):
1 private key read. More private keys, or Enter to continue:
20 Nov 2026 03:03  Incoming     +0.00028080 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  Label    : "old paper wallet"
  NoSigHash: a2cd3280638ce0b9dd7b2470ac91a45c24841f191da20bf4059e8254d79a61a5
  Short id : a2cd3280
  Created  : 20 Nov 2026 03:03:49 CET
  Spends   : 0.00030000 btc of coins that are not this portfolio's
  Fee      : 0.00001920 btc, 10 sat/vB
  Lock time: block 800002
  From     : 1LoVGDgRs9hTfTNJNuXKSpywcbdvwRXpmK  0.00030000 btc
  To       : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00028080 btc  bip44/0/0

Sign this sweep and send it to the network? This cannot be undone. [y/N] y
Sent, txid b6ddfd44eacd18390edf77f67492098e3484bdbeee69a6b85700606ee1add35b

portfolio0  btc
  total 0.00028080 btc, spendable 0.00000000 btc, unspendable 0.00028080 btc, 1 coin
```

Check the sweep at that point: every `From` line, every `To` line and the
fee. Any answer but yes stops the command: nothing is signed, and nothing is
sent. `--yes` signs and sends without the question, for a script, and `sweep`
shows the sweep all the same. The answer is the txid, since the sweep did not
change after you read it. With `--json`, the answer is the transaction as
sent, as with `broadcast --json`.

`sweep` then syncs the portfolio that the sweep pays, as
[`send`](payments.md#hw-send) does after a payment, and shows what the portfolio holds.
The sweep is in [`txs`](transactions.md#hw-txs) at once. Its coin comes from keys outside
the wallet, so it is `unconfirmed`, and `hw` spends it once a block has it.
When that sync fails, the sweep is still sent: `sweep` says so, names
[`sync`](wallets-and-portfolios.md#hw-sync) as the next step, and exits as a success.

**A sweep that pays no portfolio of this wallet** needs `--network`, as for
`preparesweep`. `hw` is then a tool that needs no portfolio, and the wallet
keeps nothing of the sweep. The answer names the network and the txid:

```console
$ hw sweep --key-file keys.txt --sweep-to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU --network btc --fee-rate 10 --yes
...
Sent     : 5dfcc57e972afa9d2a5bd425c3a035e7d24c15ab2b15c5d55b5c4f8701a5b23a
  Short id : 5dfcc57e
  Network  : btc
```

**When the sweep does not go through.** What `sweep` leaves in the wallet
depends on whether the sweep was signed, and on what it pays.

- **Not signed: nothing is kept.** When `sweep` refuses the sweep, and when
  your answer to a question stops it, the wallet is as it was. It has no new
  pending transaction.
- **Signed and not sent, to a portfolio: the sweep stays pending.** `sweep`
  keeps the signed sweep in the wallet before anything leaves the computer.
  When the sending fails, `sweep` says why, as `broadcast` does, and names
  the transaction by the [short id](command-line.md#short-ids) of its txid. The sweep is
  then signed and pending, as it is after `signsweep`. `broadcast` sends it
  again, and [`deletetx`](transactions.md#hw-deletetx) deletes it.
- **Signed and not sent, to no portfolio: nothing is kept.** The three
  commands keep such a sweep in files, and `sweep` writes none. You have the
  keys, so run `sweep` again.
- **Handed to the server and not listed: the sweep may still be confirmed.**
  The server took the sweep and does not list it within ten seconds, so
  `sweep` fails and says so. A sweep to a portfolio stays pending as sent,
  and [`sync`](wallets-and-portfolios.md#hw-sync) looks for it and sends it again. A sweep to no
  portfolio is not kept. Run `sweep` again: the new sweep takes the same
  coins, so only one of the two can be confirmed.

```console
$ hw sweep --key-file keys.txt --sweep-to MYADDRESS --fee-rate 10
...
Error: The store at https://api.haskoin.com/ refused the transaction: The
transaction spends an output that a confirmed transaction has spent:
3b273748d0c04a80d77cc5530af411b3b907480b5d25f1146ae684dd9ef753ab:0 by
747fbb653f5e226ed66c8b59d2d60c90c342dd6b641bd64f4a02b553c8303964. The
transaction is signed and stays pending: broadcast b6ddfd44 sends it again, and
deletetx b6ddfd44 deletes it and frees its coins
```

> **Good to know**
>
> - **`sweep` checks the server before it reads the keys.** A server that
>   does not answer stops it there, so you do not type the keys for nothing.
> - **`--yes` answers two questions.** It takes a fee rate above 100 satoshis
>   per virtual byte without asking, and it signs and sends without asking.
>   The rate must be given as a number: `--yes` takes the rate of `low`,
>   `median` or `high` [up to 100 only](payments.md#hw-fees).
>   It does not answer the question about the dust coins: `--spend-dust` or
>   `--leave-dust` does.
> - **Keys on the standard input leave no line for an answer.** `sweep` reads
>   them to the end of the input. A script gives `--yes`, and `--spend-dust`
>   or `--leave-dust`, as [Scripts](scripts.md#scripts) shows. With `--key-file FILE`,
>   the input stays free for the answers.
> - **A yes pasted with the keys answers nothing.** `hw` discards what was
>   typed ahead once it has read the keys, so the question waits for an
>   answer that you type after you have read the sweep.
> - **`sweep` takes the coins of its keys, and no others.** To sweep one coin
>   of a key and leave the rest, or to sweep an address whose key is
>   elsewhere, use `preparesweep` with `--coin` or `--sweep-from`.
> - **A sweep takes no coin of this wallet**, as the section of
>   [`preparesweep`](#hw-preparesweep) says. A key that holds no coin is not
>   named. When no key holds a coin, `sweep` says that there are no coins to
>   sweep.

## `hw preparesweep`

Prepares a sweep: a transaction that moves coins from outside the wallet,
whose private keys you hold, to new addresses. The coins of an old wallet are
an example. Preparing needs no key. The keys are needed only to sign, with
[`hw signsweep`](#hw-signsweep). `hw` keeps a sweep that pays an address of
this wallet as a pending transaction. [`hw sweep`](#hw-sweep) does the three
steps in one command, for keys that you are willing to give to the online
computer.

```console
hw preparesweep --sweep-from OLDADDRESS --sweep-to MYADDRESS --fee-rate median
hw signsweep NOSIGHASH --key-file keys.txt
hw broadcast TXID
```

| Coins swept | Option |
|---|---|
| The coins at an address | `--sweep-from ADDRESS` |
| The coins at the addresses listed in a file | `--address-file FILE` |
| The coins at the addresses of the keys in a file | `--key-file FILE` |
| A coin given by its txid in full and its index | `--coin TXID:INDEX` |

`--label LABEL` gives the sweep a label, which goes with it to its `--output`
file. `preparesweep` asks before it takes a fee rate above 100 satoshis per
virtual byte, as `preparetx` does. `--yes` answers yes in advance, for a rate
given as a number.

`hw` refuses a `--sweep-to` address given more than once, which is most often
an address pasted twice. With `--repeat-address`, the address gets an output
each time it is given, each a coin of its own, as for
[`preparetx`](payments.md#hw-preparetx).

A dust coin is a coin worth no more than the fee to spend it, and an old
wallet often holds some. Each one lowers what the sweep pays. `preparesweep`
lists the dust coins, with the fee rates at which each is worth spending. It
then tells what the `--sweep-to` addresses get with the dust coins and
without them, and asks whether to spend them too. The answer is for all of
them: any answer but yes leaves them at their addresses, and the sweep takes
the other coins. `--spend-dust` or `--leave-dust` answers in advance, as for
[`preparesendall`](payments.md#hw-preparesendall).

`preparesweep` answers with the sweep in full, as [`show`](addresses.md#hw-show) prints a
transaction that is not sent yet: every address it sweeps, with its amount,
the total it spends, and every address it pays. It names below the sweep what
the sweep leaves out: each address given with `--sweep-from` or in the
`--address-file` that holds no coin, each coin that
[holds tokens](coins.md#coins-that-hold-tokens), and each dust coin that stays, with
its txid in full, as `--coin` takes it:

```console
1 address given holds no coin and is not in the sweep:
  1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2

1 coin is worth less than its fee and is not in the sweep:
  5e2c4f1b9a7d3e6f8b0c1d2a4f6e8b9c0d1e2f3a4b5c6d7e8f9a0b1c2d3e4f5a:0
    at 1GAehh7TsJAHuUAeKZcXf5CnwuGuGgyX2S  0.00000600 btc
```

With `--json`, the answer gives the addresses under `emptyaddrs`, the dust
coins under `dustcoins` and the coins that hold tokens under `tokencoins`,
each coin with its `outpoint`, its `address` and its `value`.

A sweep that pays an address of this wallet belongs to the portfolio of that
address, on its network. `hw` finds both from the `--sweep-to` addresses. When
those addresses belong to several portfolios, `hw` keeps the sweep in the
active portfolio if it is one of them. Otherwise `hw` names the portfolios,
and prepares nothing. Use `switch` to make active the portfolio that must keep
the sweep, and run the command again. A sweep is on one network, so `hw`
refuses `--sweep-to` addresses of this wallet on two networks. The test
networks of one coin share their keys, so the wallet can hold one address on
two of them: `hw` then asks for `--network`, whatever the default network.

`hw` holds one pending sweep of a coin. To prepare a sweep again, at another
fee rate for example, delete the first one with [`deletetx`](transactions.md#hw-deletetx).
Until then, `preparesweep` refuses, and names the coin and the pending sweep:

```console
Error: The transaction spends the coin
cdde9e9d9d163f3dbb6f644c5231915dff702a7445cbb6b184ab8de435ff2f36:0, which the
pending transaction 28119c6b spends already. hw deletetx 28119c6b deletes that
transaction and frees the coin
```

The same sweep prepared again, with the same options, is the transaction that
the wallet holds: `preparesweep` then names it with its next step, `signsweep`
or `broadcast`.

A sweep that pays no address of this wallet belongs to no portfolio. It needs
`--network` and `--output`, and goes from file to file:

```console
hw preparesweep --sweep-from OLDADDRESS --sweep-to ADDRESS --network btc --fee-rate median --output sweep.psbt
hw signsweep --input sweep.psbt --key-file keys.txt --output signed.psbt
hw broadcast --input signed.psbt
```

> **Good to know**
>
> - **`--key-file` reads the private keys on an online computer.**
>   `preparesweep` needs the server, so it cannot run on an offline one. A
>   computer that was tampered with can steal the keys. They are needed only to
>   sign, so keep them on an offline computer if you can. Name the coins with
>   `--sweep-from`, `--address-file` or `--coin` instead.
> - **`--sweep-from` and `--address-file` take addresses, never private
>   keys.** With a paper wallet, the key is what you have in hand. `hw` refuses
>   a private key given where an address goes, and does not print it back: an
>   error goes to the screen and to the log of a script, where a key must not
>   be. Give the address of the key, or give the key with `--key-file`.
> - **A sweep takes no coin of this wallet.** `preparesweep` refuses an
>   address that a portfolio of this wallet has on the network of the sweep,
>   and a coin of `--coin` or of a key that is at such an address.
>   `signsweep` signs with the private keys of the coins, and you hold none
>   for an address of the wallet. To move the coins of the wallet, use
>   [`sendall`](payments.md#hw-sendall) or [`preparetx`](payments.md#hw-preparetx):
>   `--spend-from` chooses the coins of an address.
> - **A private key or a legacy address is written the same way on Bitcoin
>   and Bitcoin Cash.** That is why a sweep that pays no portfolio of the
>   wallet needs `--network`, and the default network does not apply to it. A
>   wrong guess would sweep the coins of the other chain.
> - **Whether a coin is dust depends on the fee rate, and on its key.** A
>   coin that is dust at 10 satoshis per virtual byte may be worth sweeping at
>   1, so a lower `--fee-rate` can take it. Without the keys, a legacy coin
>   counts for its larger size, so it is dust up to a higher value. `--yes`
>   does not answer the question about the dust coins: it is about the fee
>   rate alone.
> - **A key of the `--key-file` that holds no coin is not named.** A key has
>   an address of each type, and most of them hold nothing. Only the
>   addresses that you give are named when they hold no coin. The `From`
>   lines of the sweep show which addresses are swept.
> - **Without the keys, the fee of a legacy coin counts its larger size.**
>   `hw` cannot tell from an address if its key is compressed, and the coin of
>   an uncompressed key, as old paper wallets have, takes 32 bytes more to
>   spend. So `hw` counts the larger size. The fee is never below the rate you
>   ask, and a coin of a compressed key pays about a fifth more. Give
>   `--key-file` for the exact fee. SegWit keys are always compressed, so the
>   fee of a SegWit coin is exact either way.
> - **A sweep takes legacy, native SegWit and nested SegWit coins, and no
>   Taproot coin.** Those are the coins that one private key signs, in the
>   ways `hw` signs. `preparesweep` refuses a Taproot address (`bc1p…`) given
>   with `--sweep-from` or in the `--address-file`, before it reads the keys.
>   For a key of the `--key-file`, it looks at the legacy address and at the
>   two SegWit addresses of the key: coins at the Taproot address of the key
>   are not found, and stay where they are. A coin paid to a public key
>   itself, as in the first blocks of the chain, has no address, and `hw`
>   does not sweep it either.
> - **`preparesweep` and `sweep` need the server, with or without
>   `--fee-rate`.** The coins of a sweep are outside the wallet, so `hw`
>   reads them from the server each time.

## `hw signsweep`

Signs a sweep with the private keys of its coins. Name a pending sweep by its
nosigHash, or give a sweep file with `--input`. `--key-file FILE` names the
file that holds the keys. Without it, `signsweep` asks for the keys on the
terminal. `--key-file -` asks for them there too, here and in `preparesweep`.

```console
hw signsweep NOSIGHASH --key-file keys.txt
hw signsweep --input sweep.psbt --key-file keys.txt --output signed.psbt
```

`signsweep` first shows the sweep in full, as [`show`](addresses.md#hw-show) prints a
transaction that is not sent yet, then asks for the keys. Check every `To`
line and the `Spends` total before you give them, above all for a file that
you did not prepare yourself: the keys sign for every address that the sweep
pays. Stop it with Ctrl-C if an address is not one you mean.

**Typing the keys.** The keys are not shown as you type them. Type one or
more on a line, with spaces between them, or paste a list that has a key on
each line. `signsweep` knows the coins of the sweep, so it stops asking as
soon as every coin has its key: one line and one Enter for most sweeps.
While a coin has no key, it says how many coins have theirs and asks for
another line. For a sweep of two coins, with a key on each line:

```console
Private keys (WIF, minikey or hex, separated by spaces):
1 of the 2 coins has its key. More private keys, or Enter to stop:
```

An empty line stops the question, and `signsweep` then names a coin that has
no key. `preparesweep --key-file -` cannot know which keys are still to come,
because the keys tell it which coins to sweep. It says how many keys it has
read after each line, and an empty line ends them:

```console
Private keys (WIF, minikey or hex, separated by spaces):
1 private key read. More private keys, or Enter to continue:
```

When the keys come from a pipe, both commands read them to its end, as the
[Scripts](scripts.md#scripts) section says.

**A key that does not read.** `hw` reads no key at all when one of them is
wrong, on the terminal, from a pipe or from a file. The error gives the place
of the word and the reason, and never the word itself: a key with one
character wrong is almost the key.

```console
Error: Word 2 of line 1 has the form of a private key, but its checksum is
wrong, as when a character is mistyped. No key was read
```

The other reasons are a key of another network, a key in WIF or in
hexadecimal digits with a character lost or added, and hexadecimal digits
written after `0x`. In a key file, a word that has nothing of a key is a note
beside the keys of its line, and a line that starts with `#` is a comment.

`signsweep` signs the coins from outside the wallet, and asks for the keys
only when it has something to sign. It refuses a payment of the wallet, whose
coins the mnemonic signs, and names the command that signs it: `hw signtx`
with the same hash or the same file. A key file that cannot be read stops
`signsweep` before it shows the sweep.

Without `--output`, `signsweep` offers to replace the `--input` file, as
`signtx` does. `--yes` answers this question in advance, so a script gives
`--yes` or `--output`.

A sweep that pays no portfolio of this wallet needs no portfolio here either.
`signsweep` signs it on the network that its file names.

> **Good to know**
>
> - **An empty line ends the keys typed on a terminal.** A list pasted with
>   an empty line in its middle stops there, and `hw` forgets the lines after
>   it. Paste the list without empty lines, or give its file with
>   `--key-file`, which passes over empty lines and comments.
> - **Keys pasted beyond what `signsweep` needs do not reach the shell.**
>   `signsweep` stops reading once every coin has its key, and `hw` discards
>   the lines after that, as
>   [Keep your funds safe](keep-your-funds-safe.md#keep-your-funds-safe) says of every secret.

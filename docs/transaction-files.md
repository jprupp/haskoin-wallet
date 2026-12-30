# Transaction files

This page is part of the [manual of `hw`](README.md).

A transaction file carries one transaction from a computer to another, so
that an offline computer or another wallet can sign it. The option `--output`
and the command `exporttx` write such a file. The option `--input` and the
command `importtx` read one.

The file is a PSBT, the format of [BIP 174], so other wallets read it too. A
hardware wallet, or another wallet that has the keys, can sign the file in
place of the offline computer. `broadcast --input` then takes the signed
file, finalized or not.

## What a file holds

The standard fields of the format hold:

- The transaction.
- For each coin it spends, the whole transaction that the coin comes from.
- The keys of the portfolio, with their derivation paths, in the inputs that
  are not signed yet and in the outputs.
- The sighash to sign with.
- For each signed input, its final script. A signed input no longer names a
  key. The format asks this of a finalized input, and other wallets write it
  the same way. A field of `hw` still says which address of the portfolio the
  input spends from.

`hw` puts its own data in the proprietary fields of the format, under the
identifier `hw`. Other software ignores these fields. They hold:

- The network.
- The fee rate the transaction was built for.
- For a replacement, the transactions that it replaces. `hw` checks them
  against the coins that the transaction spends:
  [`importtx`](transactions.md#hw-importtx) refuses a file that names a
  transaction it does not replace. `importtx` is the command that checks
  this field, on a computer that holds the payment. `show`,
  `signtx --input` and `broadcast --input` do not: their `Replaces` line
  shows what the file says it replaces. A file that names a payment and
  spends none of its coins replaces nothing, and both can be confirmed.
- The label of the transaction.
- The labels of the addresses of the portfolio that the transaction spends
  from or pays.
- The labels of the coins it spends, as they are when `hw` writes the file.
- The path of the address that each input spends from, such as `/0/5`. This
  field stays after the input is signed, by `hw` or by another wallet, since
  the format lets a signed input keep the fields it does not define. With it,
  `hw` recognizes the input as the portfolio's on any computer that holds the
  portfolio, even an offline one that never gave out an address. `hw` derives
  the address at that path in each account of the portfolio, and checks which
  of them the coin pays.

The file carries no [tag](tags.md). The tags of a
pending transaction and of its addresses stay in the database where you set
them.

Anyone who handles the file can change its labels. So `hw` shows a label with
its control characters written out, such as `\x1b` for an escape or `\n` for
a line break. A label then cannot rewrite what the screen shows, such as a
recipient. `hw` shows a label between double quotes, and writes a double
quote of the label itself as `\"`, and a backslash as `\\`. So the label
ends at the last quote, and cannot go on as a tag that the transaction does
not have. With `--json`, the answer writes the same characters as JSON
escapes, such as `\u001b` and `\u202e`, which a script reads as the label
itself.

A label can also hold characters that show as blank space and are not
spaces, such as U+2800 or U+3000. Left to the terminal, a label wider than
the screen would go on at the left edge of the next line, where the rows of
the view start: a run of blanks could push the rest of the label there, as a
row that the transaction does not have. So on a screen, `hw` breaks a label
wider than its line itself, and every next line of the label starts where the
label starts. It counts the width of a label as the terminal shows it, each
character on its own, so a label in Chinese or Japanese, two columns a
character, breaks before the edge too, and so does a chain of emoji joined by
U+200D.

The file names each key by the fingerprint of the mnemonic and by the full
path of the key. A hardware wallet needs both to find its own keys. `hw`
knows the fingerprint of every wallet from the moment it creates the wallet:
`newportfolio` and `recover` take it from the mnemonic, and `importwallet`
takes it from the file of the wallet. A file of another wallet may instead
name a key of the portfolio by the fingerprint of the account's own key. `hw`
reads such a file, and writes the fingerprint of the mnemonic in the file it
signs.

## Files of other wallets

`hw` reads the transaction files of other wallets as it reads its own. A file
can be in bytes or in base64 text, and in version 0 of the format or in
version 2 ([BIP 370]). `hw` writes the signed file in the version of the file
it read.

- **`importtx` and `broadcast --input`** take a file that another signer
  returned, finalized or not. `hw` finalizes an input that is signed but not
  final, once it has verified its signature. It takes one input at a time, as
  the format asks: an input whose signature does not verify stays as it is,
  and `hw` reads it as not signed. Such a file may lack the paths of its
  signed inputs, the fee rate and the label. `hw` keeps them from the pending
  transaction it holds.
- **`broadcast --input`** also takes the signed transaction alone, in
  hexadecimal, as a wallet gives it once finalized, and as
  [`exporttx --raw`](transactions.md#hw-exporttx) writes it. The wallet must
  hold the transaction as pending.
- **`signtx --input`** signs a file that another wallet prepared for a
  portfolio of the wallet. It signs with the sighash ALL only, and only when
  every input that is not the portfolio's is signed already. It refuses a
  file in which an input has a signature of another sighash than the input
  asks for, since the format lets no wallet finalize such an input. It
  refuses a file in which the final input of another signer does not verify,
  or is signed with another sighash than ALL, a Taproot input too. It
  refuses a file that marks an input as final and gives it no signature. All
  [these refusals](payments.md#hw-signtx) come before the mnemonic. The
  signed file keeps every field of the file it read, except the fields of the
  signed inputs that only the signers needed. `hw` adds the path of the
  address that each signed input spends from.

A file of another wallet names no network. `hw` takes the network from the
portfolio that the file involves. The test networks share their keys, so a
file may involve the same portfolio on several of them. `--network`, or the
default network, then decides. `show`, `broadcast` and `signsweep` also take
a file that involves no portfolio of the wallet. They read it on `--network`,
or else on the `default-network` of the configuration file.

`hw` refuses a file that involves no portfolio on the network it is read on,
but involves one on another network. It says "The transaction involves an
account of another network". The cause is a wrong `--network`, or a file of
the other chain. `hw` does not treat such a file as a transaction from
outside the wallet, since it would then sign or send it on the wrong chain.

The rules of a network may not allow the bytes of a transaction at all.
Bitcoin Cash has no SegWit, for example, so a transaction with a SegWit
signature cannot be read there. `hw` then refuses the file. It says "The
transaction does not read as a transaction of bch", with the reason after it.

## Files and Bitcoin Cash Node

Bitcoin Core reads the files of `hw`, with `bitcoin-cli decodepsbt` for
instance. Bitcoin Cash Node does not: its commands for PSBTs refuse a file of
`hw`. In its own form of a PSBT, a legacy input has only the output that it
spends. [BIP 174] has the whole transaction there, on Bitcoin and on Bitcoin
Cash alike, and `hw` follows it.

To give a signed transaction to Bitcoin Cash Node, write it alone, in
hexadecimal, with [`exporttx --raw`](transactions.md#hw-exporttx). Its
commands `decoderawtransaction`, `testmempoolaccept` and `sendrawtransaction`
read this form, and so do those of Bitcoin Core:

```console
hw exporttx TXID signed.hex --raw
bitcoin-cli decoderawtransaction "$(cat signed.hex)"
```

## Paths `hw` refuses

`hw` signs only for the addresses of an account, which are at the paths
`/0/n` and `/1/n`. `show` and `signtx` both refuse a file that names a key of
an account at any other path. An output at such a path would belong to the
account, but the wallet would never see it, since `hw` scans those two chains
only.

`hw` also refuses an output further than the index 1000000 of a chain of an
account, at `/1/2000000000` for instance. It says `The path
bip44/1/2000000000 of an output is beyond the index 1000000, the furthest
that hw pays along a chain of an account`. No wallet has a million addresses
on a chain, so this limit refuses no genuine file.

The limit is a fixed number because an offline computer has nothing to count
from. It generates no address and it never syncs, so it does not know which
addresses of the wallet are in use. The coins that a file spends are no
measure either: anybody who has the public key of the account can pay a coin
to any address of it, for the file to spend.

## An output that a recovery would not find

A wallet restored from the mnemonic looks along each chain of an account, and
stops after 20 addresses in a row that have no transaction. This is the gap
of [BIP44], and the key `gap` of the
[configuration file](configuration.md#configuration) sets it. A file can name any index for
its change. Change past the gap is under a key of your wallet, but a restored
wallet does not show it.

A computer that has synced the portfolio knows which addresses are in use.
There, the full view of a transaction that is not sent yet has a `Warning`
line for each such output:

```console
$ hw show payment.psbt
from a file        Outgoing     -0.00022260 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  NoSigHash: 6397211649251b98a4c588c59dd95b425a805feabb32da028bfca0d125c8f0d4
  Short id : 63972116
  Warning  : A wallet restored from the mnemonic with a gap of 20 does not find
             bip44/1/30: no address of its chain is in use before it.
  Fee      : 0.00002260 btc, 10 sat/vB
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc
  Change   : 1FvxFVrn5AQdyUUbZKVBKqHtD6cfaGNx5r  0.00027740 btc  bip44/1/30
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0
```

When an address of the chain is in use before the output, the line names it:
`it is 28 addresses past bip44/1/2, the last address in use before it`. An
address is in use when it has a transaction. An address that a pending
transaction of the portfolio pays counts too, and so does one that the same
transaction pays, when a restored wallet reaches it. The gap is the one of
the configuration file.

Every command that shows a transaction in full before it is sent has the
line: `show`, `signtx`, `signsweep`, `importtx` and `broadcast`, and the
commands that prepare a payment. `signtx` shows it before it asks for the
mnemonic, and `broadcast` before its question. `broadcast --yes` shows no
transaction before it sends: it writes the same sentence on the error
output, after the word `Warning:`. The line is a warning, and the command
goes on: you may pay an address far along a chain for a reason. The listing
of `pendingtxs` does not have it.

With `--json`, the answers of `show`, `signtx`, `signsweep`, `importtx` and
of the commands that prepare a payment give the outputs under `pastgap`,
each with its `path` and `type`, the path of the last address in use before
it under `after`, or `null`, and the `gap`. Every other answer does not look
for such outputs, and its `pastgap` is an empty list: `pendingtxs --json`,
for example, and the answer of `broadcast` or `send`, once the transaction
is sent.

A payment that `hw` prepares takes the next change address, which a restored
wallet finds. So the line means that another program wrote the file, that
you pay an address of yours far along its chain, or that the `gap` is now
smaller than when the address was given out. When funds are at such an
address, raise `gap` for one sync, up to 1000: `sync` then looks that far.

**The offline computer shows no such line.** It never syncs, so it cannot
tell change at `/1/30` of a wallet that used 25 change addresses from change
at `/1/30` of a new wallet. It shows the path of each address of the wallet,
on the `Change` line for instance. An index far greater than the number of
payments you made is the sign of a wrong file. To see the line, read the file
with `show` on a computer that syncs the portfolio.

## A coin that a pending transaction holds

A pending transaction holds the coins it spends: no other payment of `hw`
takes them, and [`importtx`](transactions.md#hw-importtx) refuses a file that
spends one. `signtx --input` and `broadcast --input` keep nothing of their
file, and take it all the same. Such a file can be a replacement that another
computer of the wallet made, or a payment that you signed, deleted here and
kept as a file. The network keeps one transaction for a coin, so the pending
transaction and the file cannot both be confirmed.

The full view of a file that the wallet does not hold has a `Warning` line
for each such coin, with its first part in red on a terminal:

```console
$ hw show other.psbt
from a file        Outgoing     -0.00050000 btc  signed, not sent, 52.3 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  Txid     : 571128fdb6561a2068243db110f4e335df5166fe57cf760d7bb642e1a44ef878
  Short id : 571128fd
  Warning  : This transaction spends the coin a16ab47f:0, which the pending
             transaction 89c70fb2 spends already: once this one is sent,
             89c70fb2 can no longer be sent.
  Fee      : 0.00010000 btc, 52.3 sat/vB
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00040000 btc
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0
```

The line names the coin and the pending transaction by their
[short ids](command-line.md#short-ids), and the portfolio of the pending
transaction when it is another one. It ends with what follows:

- `once this one is sent, 89c70fb2 can no longer be sent`: the pending
  transaction was not sent.
- `89c70fb2 was sent, and the network keeps one of the two`: the pending
  transaction may be on the network. A node takes the file only as a
  [replacement](payments.md#hw-bumpfee) of it, with a higher fee.
- `the coin goes once 89c70fb2 is on the network, and this transaction with
  it`: the pending transaction is a replacement, and the file spends a coin
  of the payment it replaces.

`show`, `signtx`, `signsweep` and `broadcast` have the line. `signtx` shows
it before it asks for the mnemonic, and `broadcast` before its question.
`broadcast --yes` shows no transaction before it sends: it writes the same
sentence on the error output, after the word `Warning:`. The line is a
warning, and the command goes on. With `--json`, each such coin is under
`rivals`: the `coin`, whether it is `inwallet`, the hash of the `pending`
transaction and its `portfolio`, or `null` for the portfolio of the view, its
`hold` (`spends` or `replaces`), and whether it was `sent`.

The file of the pending transaction itself has no such line, and neither has
a replacement for the transaction that it names on its `Replaces` line. The
file of a payment does not name the pending replacement that
[`bumpfee`](payments.md#hw-bumpfee) made for it either: the replacement is
sent after the payment, and takes its place. A pending transaction in
conflict is not named: it can no longer be sent. When several pending
transactions spend the coin, as a payment that was sent and a replacement
that waits, each has its line.

Once the server took the file, `hw` marks the pending transaction that spends
the same coin as [conflicted](transactions.md#hw-pendingtxs), and `broadcast`
refuses to send it. The next `sync` checks the mark with the server.

**The offline computer shows no such line.** It holds no pending transaction
of the online computer.

## A lock in a file

A transaction can tell the network to wait. `hw` writes one such lock, the
lock time: the block that the transaction waits for, which `hw` sets near the
best block. A file that `hw` did not write, or that was changed after `hw`
wrote it, can hold two more things. The full view says both before you sign
or send.

**A lock time with no effect.** Each input of a transaction has a sequence
number. A lock time applies only when one of them is below the highest
number, `0xffffffff`, which is called final. When every input is final, the
network takes the transaction at once, whatever block the file names. The
line then says so:

```
  Lock time: block 5000000, with no effect: every input is final
```

`hw` writes the sequence `0xfffffffd` on Bitcoin and `0xfffffffe` on Bitcoin
Cash. The lock time applies under both.

**A lock time that is a date.** From 500000000 on, a lock time counts the
seconds since 1970, and the network takes the transaction only once the chain
has passed that time. `hw` never writes such a lock time, but the file of
another wallet can hold one. The line shows it as a date, on the clock of the
computer, as the time of a transaction:

```
  Lock time: 02 Oct 2096 09:06:40 CEST
```

**A relative lock.** In a transaction of version 2 or more, a low sequence number is
a lock on the age of the coin that its input spends ([BIP 68]). The network
refuses the transaction until that coin has a number of confirmations, up to
65535, which is about 455 days. The lock can also count a time since the coin
was confirmed, up to about 388 days. `hw` never writes such a lock. The full
view of a transaction that is not sent yet has a `Warning` line for it, with
its first sentence in yellow on a terminal:

```console
$ hw show payment.psbt
from a file        Outgoing     -0.00022260 btc  not signed, 10 sat/vB
  Portfolio: portfolio0
  Network  : btc
  Types    : bip44
  NoSigHash: 648d8999f693693f093da3fa56c6718f6cbd863cf848ddc369bb1d32d7fd87aa
  Short id : 648d8999
  Warning  : The network takes this transaction only when a coin that it spends
             has 1000 confirmations (about 7 days). This is a relative lock,
             which hw never writes: the transaction was made or changed outside
             hw.
  Fee      : 0.00002260 btc, 10 sat/vB
  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc
  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0
  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0
```

When several inputs have a relative lock, the line gives the longest one of
each sort. Every command that shows a transaction in full before it is sent
has the line: `show`, `signtx`, `signsweep`, `importtx`, `broadcast` and
`pendingtxs --verbose`. `signtx` shows it before it asks for the mnemonic,
on an offline computer too, since the lock is in the file. `broadcast --yes`
shows no transaction before it sends: it writes the same sentence on the
error output, after the word `Warning:`.

The line is a warning, and the command goes on: the lock is valid, and a
transaction that you sign with somebody else can need one. But a payment that
you prepared with `hw` has none. When its file shows this line on the offline
computer, the file was changed on its way: stop with Ctrl-C, and prepare the
payment again.

A node refuses a transaction whose lock is not over, with the word
`non-BIP68-final` for a relative lock and `non-final` for a lock time, and
`hw` prints it. The signed transaction stays valid: whoever holds a copy of
the file can send it once the lock is over. So do not pay the same bill again
with other coins. Sign and send the payment as `hw` prepared it instead: it
spends the same coins, so the network refuses the other transaction for good
once the payment is confirmed.

`hw` refuses no version of a transaction. Which versions a node relays
changes from one release of the node to the next, and a node that refuses
one says so when you send the transaction.

With `--json`, a transaction has its `locktime`, its `version`, and its
`sequences`: one number for each input, in the order of the inputs.

[BIP 68]: https://github.com/bitcoin/bips/blob/master/bip-0068.mediawiki
[BIP 174]: https://github.com/bitcoin/bips/blob/master/bip-0174.mediawiki
[BIP44]: https://github.com/bitcoin/bips/blob/master/bip-0044.mediawiki
[BIP 370]: https://github.com/bitcoin/bips/blob/master/bip-0370.mediawiki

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
- For a replacement, the transactions that it replaces.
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

The file carries no [tag](using-hw.md#tags-on-addresses-and-transactions). The tags of a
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
  hexadecimal, as a wallet gives it once finalized. The wallet must hold the
  transaction as pending.
- **`signtx --input`** signs a file that another wallet prepared for a
  portfolio of the wallet. It signs with the sighash ALL only, and only when
  every input that is not the portfolio's is signed already. It refuses a
  file in which an input has a signature of another sighash than the input
  asks for, since the format lets no wallet finalize such an input. The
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

## Paths `hw` refuses

`hw` signs only for the addresses of an account, which are at the paths
`/0/n` and `/1/n`. `show` and `signtx` both refuse a file that names a key of
an account at any other path. An output at such a path would belong to the
account, but the wallet would never see it, since `hw` scans those two chains
only.

`hw` also refuses an output that is too far along a chain of an account. The
limit is a thousand addresses past the last address of that chain that the
wallet holds, or that the transaction spends from. No scan of `hw` or of
another wallet looks that far, so a file could hide the change there, at
`/1/2000000000` for instance.

This limit can refuse a genuine file on an offline computer. A wallet that
never gives out an address holds none, so the limit counts from the coins
that the payment spends. When the wallet has used more than a thousand change
addresses, and the payment spends no coin near its change, `hw` refuses the
file. Prepare the payment again, and add a recent change coin to its coins
with `--coin`.

[BIP 174]: https://github.com/bitcoin/bips/blob/master/bip-0174.mediawiki
[BIP 370]: https://github.com/bitcoin/bips/blob/master/bip-0370.mediawiki

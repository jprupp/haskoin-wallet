# Messages

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

## `hw signmsg`

`hw signmsg ADDRESS|PATH MESSAGE` signs a message with the key of an address of
the wallet, to prove that you control the address. It asks for the mnemonic of
the wallet of that address. `--output` writes the signed message to a file
instead of printing it. `--message-file` takes the message from a file, in
place of `MESSAGE`.

The address must be one that the wallet holds: one that this computer gave
out. The offline computer gives out no address, since `receive` runs on the
online computer. On the offline computer, give the path of the address
instead, with its type, such as `bip84/0/3`. `addresses` shows the path on the
online computer. `signmsg` derives the address at the path from the public key
of the account, as [`show`](addresses.md#hw-show) does. The path is in the active
portfolio, on `--network` or the default network. The signed message names the
address, so you see which address signed. It writes the address as `hw` shows
it, however you typed it: a Bitcoin Cash address with its prefix, such as
`bitcoincash:`, which says its network.

```console
hw signmsg MYADDRESS "I control this address" --output signed.txt
hw signmsg bip84/0/3 "I control this address"   # on the offline computer
hw signmsg bip44/0/0 "I control this address" --network bch
hw signmsg MYADDRESS --message-file statement.txt --output signed.txt
hw signmsg MYADDRESS --output signed.txt -- "-1 btc to Bob"
```

**`signmsg` says which key signs before it asks for the mnemonic.** It names
the address, its path, its portfolio and its wallet, with the fingerprint of
the wallet. With several wallets, the line says whose mnemonic to type: the
wallet of the address, which may not be the one you work in. With a path, the
line shows the address that the path gives, before the key signs for it:

```console
$ hw signmsg bip44/0/0 "I control this address"
Signing with the key of 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, at bip44/0/0 in
portfolio0 of wallet0 (fingerprint bc560f95).
Mnemonic, or a share of a backup:
```

After a mnemonic of another wallet, `hw` names the portfolio and the wallet
that the mnemonic does not match, and asks again.

**A message that starts with a dash goes after `--`.** `hw` would read it as
an option, and refuse it: `--` ends the options, so they come before it.
[`verifymsg`](#hw-verifymsg) takes such a message the same way.

**`--message-file` signs the text of a file.** Use it for a text of several
lines, or a long one. The shell cannot pass every text as an argument: it
limits the size of one, and `"$(cat statement.txt)"` drops every line break at
the end of the file. The message is the text of the file without the one line
break that ends the file. Every text file has that line break, and it is not
part of the text: a person who types the message into another wallet, or
pastes it there, gives it without. The file must be UTF-8 text.
[`verifymsg --message-file`](#hw-verifymsg) reads the same file the same way.

Any wallet can verify a signature made from a P2PKH address. A signature made
from a native SegWit address has the header byte of BIP 137. The wallets that
sign from such an address write and verify that byte. Some wallets verify no
signature from a SegWit address.

> **Good to know**
>
> - **A message is signed byte for byte.** A space or a line break added at
>   either end makes the signature fail. `hw` warns about them. The line ends
>   of a file are the one exception: [`verifymsg`](#hw-verifymsg) also
>   checks a message that it reads from a file without the carriage returns
>   of Windows.
> - **A message can hold characters that a screen does not show.** A text
>   that somebody sends you to sign can hold an escape sequence that erases a
>   line on a terminal. You would then read another text than the one your
>   key signs. `signmsg` warns of such a message before it asks for the
>   mnemonic, and shows it with these characters written out, such as `\x1b`
>   for an escape. You can still stop with Ctrl-C. On a terminal, the signed
>   message shows them written out too, so do not copy it from there. The
>   file of `--output`, the `--json` output and a pipe hold the message as it
>   is.
> - **`signmsg` and `verifymsg` work with P2PKH and SegWit addresses of one
>   key,** not with Taproot ones.
> - **`signmsg` finds the portfolio of an address by itself.** It signs with
>   the address whichever portfolio is active. `--network` is needed only when
>   the wallet has the address on several test networks, which share their
>   keys, and none of them is the default network.
> - **Sign with an address you gave out.** A path takes any index, and the
>   signed message shows its address in full. An address far past the ones you
>   gave out may lie past the gap of 20 addresses that a restored wallet looks
>   at. No `sync` would then find a payment to it.

## `hw verifymsg`

Checks that the key of an address signed a message. The signature can come
from `hw` or from another wallet, and the address can be any P2PKH address, or
any SegWit address of one key. Bitcoin Cash has no SegWit, so there the
address must be a P2PKH address. `verifymsg` takes every header byte of
[BIP 137], 27 to 42, whichever the wallet that signed chose. Some wallets read
other header bytes too. So for a P2PKH address, another wallet may find valid
a signature that `hw` does not, or the other way around.

```console
hw verifymsg --signed-message-file signed.txt
hw verifymsg ADDRESS SIGNATURE "I control this address"
hw verifymsg ADDRESS SIGNATURE --message-file statement.txt
hw verifymsg ADDRESS SIGNATURE -- "-1 btc to Bob"   # a message that starts with a dash
```

`verifymsg` reads two kinds of file, and each option is named after what its
file holds:

| Option | What the file holds | What you give with it |
|---|---|---|
| `--signed-message-file` | The message, the address and the signature: the output of `signmsg` | Nothing else |
| `--message-file` | The message alone | `ADDRESS` and `SIGNATURE` |

`--signed-message-file` reads the block of text that `signmsg` prints, or its
`--json` answer. In the block, the message is every line between the first
`BEGIN` line and the last one, so a message may hold a line that is a marker
too. When text with a signature marker of its own follows the block, as a
second block does, the signature is not valid for the message read that way.
`hw` then checks the message that ends at each earlier signature marker, and
answers with the first one whose signature is valid. In place of the `--json`
answer, `hw` also reads any JSON object that has `address`, `message` and
`signature`.

You did not type the message of such a file, so `hw` shows the message that
it checked, above its answer. The answer is about that message, and about no
other text of the file:

```console
$ hw verifymsg --signed-message-file signed.txt
The message of the file signed.txt:
hello

The key of 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj signed this message
```

A file may hold more than the signed message: the lines of a mail above it, a
sentence that somebody added, or a second signed message below it. The
signature covers none of that, and `hw` says so before the message:

```console
$ hw verifymsg --signed-message-file signed.txt
The file signed.txt holds text outside the signed message, which the signature
does not cover.
The message of the file signed.txt:
hello

The key of 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj signed this message
```

`hw` shows the message with the characters that a terminal would obey written
out, as [`signmsg`](#hw-signmsg) does. The message and the sentence go to the
error output, so the standard output still holds the one line of the answer.
With `--json`, `hw` does not show the message, which the answer holds.

`--message-file` reads the message as [`signmsg --message-file`](#hw-signmsg)
does: the text of the file, without the line break that ends the file.

`ADDRESS` and `SIGNATURE` are read without the spaces and line breaks that a
copy from a mail or a chat adds, around them or inside the signature. A
signature that lost the `=` it ends with is refused, and the message says
that the `=` is missing.

**A file may come with the line ends of Windows.** A mail program or an
editor writes them when it saves the file. Each line of the message then ends
with a carriage return that the signer did not write, and the signature is
not valid for that message. `hw` checks the message as the file has it first.
When the signature is not valid for it, `hw` checks the message without the
carriage returns too, and says so when the signature is valid that way:

```console
$ hw verifymsg --signed-message-file signed.txt
The lines of the message end with carriage returns in this file, as Windows
writes them. The signature is valid for the message without them.
The message of the file signed.txt:
hello

The key of 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj signed this message
```

The `--json` answer then holds the message without the carriage returns,
which is the message that the key signed. `hw` does this for the message of
a `--message-file` and for the block of a `--signed-message-file`. It checks
a message given as an argument byte for byte, and the `--json` answer of
`signmsg` keeps its message through a change of line ends. `hw` also passes
over a byte order mark, which some editors write at the start of a file.

`verifymsg` answers in one line. Here the second command adds one character
to the message:

```console
$ hw verifymsg 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj IJ6CSrFWDRjgP/CfS+0UTM6ziJ2pil12tGj0xLBzPTEGeN2FipE7Y/tWxGnLliGzRObBxkgxKXQEZEgCmoeWeMo= hello
The key of 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj signed this message
$ hw verifymsg 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj IJ6CSrFWDRjgP/CfS+0UTM6ziJ2pil12tGj0xLBzPTEGeN2FipE7Y/tWxGnLliGzRObBxkgxKXQEZEgCmoeWeMo= "hello!"
This is not a signature of this message by the key of 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj
```

**"Not a signature" does not mean a forgery.** It says that the address, the
signature and the message do not go together as `hw` received them. One
character changed in a copy gives this answer too. When `hw` cannot read one
of the three at all, as a signature that lost a character and is no longer in
base64, it answers with an error instead.

`hw` exits with 0 only when the signature is valid. It exits with 1 for a
signature that is not valid, and also when it could not make the check.
[Scripts](scripts.md#scripts) says how a script tells the two apart.

`verifymsg` needs no `--network`. It finds the network from the address
itself, whatever the default network. Some addresses are valid on several
networks. One that starts with `1` is valid on `btc` and `bch`, and one that
starts with `m` is valid on every test network. This does not change the
answer, since a message is signed the same way on every network. With
`--network`, `verifymsg` reads the address on that network alone.

`verifymsg` also reads an address of a
[hidden network](wallets-and-portfolios.md#shown-and-hidden-networks), and its `--network` can name
one. No other command does. The check reads nothing of the wallet and shows
nothing of a network, so you do not have to change what your wallet shows to
check the proof of somebody else.

[BIP 137]: https://github.com/bitcoin/bips/blob/master/bip-0137.mediawiki

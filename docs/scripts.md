# Scripts

This page is part of the [manual of `hw`](README.md).

`hw` runs in a script as it runs on a terminal. Give `--json` for an answer
that a program can read. The questions, the warnings and the status line go to
stderr, so stdout holds the answer alone. A listing or a help goes through no
pager when stdout is not a terminal. A transaction shown before a question
goes through none when the answer comes from a pipe or a file.

```console
hw preparetx ADDRESS:0.001 --fee-rate median --yes --json
hw bumpfee TXID --fee-rate high --yes --json
printf '%s\n%s\n' "$MNEMONIC" "$PASSPHRASE" | hw signtx NOSIGHASH --json
```

**A fee level is the word of the server.** `--fee-rate median` takes the rate
that recent blocks paid, as the server reports it. No one reads that rate in
a script, so `--yes` takes it up to 100 satoshis per virtual byte, and the
command stops above. A script that must pay more gives the rate as a number.

**An error is an answer too.** With `--json`, an error comes on stdout as a
JSON object, whose `"type"` is `"error"` and whose `"error"` holds the reason.
That holds for every error once `hw` has read the command line: those of the
command, and those before it runs, such as a database that cannot be opened
or that another `hw` command is using. A command line that `hw` cannot read
gets no JSON: stdout stays empty, and the error and the usage of the command
go to stderr.

**One form for each kind of value.** A script needs one parser for each:

- A time is text in UTC, to the second, such as `"2026-11-17T23:04:10Z"`. It
  is `null` when there is none: a transaction that is in no block has no
  time.
- An amount is a number of satoshis, whatever the unit of the screen.
- The `"type"` of a transaction is `"incoming"`, `"outgoing"`, `"internal"`
  or `"external"`: the words of the screen and of the spreadsheet, in lower
  case.
- The change of a transaction is the address under `"myoutputs"` whose
  `"change"` is `true`, the one that the screen lists under `Change`. Every
  other address of the portfolio there has `false`: see
  [`txs`](transactions.md#hw-txs).
- Every key is in lower case, without a separator. A secret is under
  `"secret"` and nowhere else: the mnemonic or the shares that `newportfolio`
  made, and the master private key that `--show-master-key` asked for.

**The exit code.** `hw` exits with 0 when the command did what it was asked,
and with 1 when it did not. These are failures:

- an error, such as a command line `hw` cannot read;
- a command typed without the arguments it needs: `hw` shows the help of the
  command on stderr;
- a no to a question, or an input that ended before the answer;
- a signature that [`verifymsg`](messages.md#hw-verifymsg) finds not valid;
- a mnemonic that [`checkmnemonic`](wallets-and-portfolios.md#hw-checkmnemonic) finds does not match;
- a `sync` or a `recover` that left out a network because its server is down,
  or on another chain than at the last sync.

[`runindexer`](indexer.md#hw-runindexer) has one more code: 2, when the
indexer stopped on a failure that comes again at each start, until you act.

A help that you ask for is an answer: `hw --help`, `hw COMMAND --help` and
`hw` alone print it on stdout and exit with 0.

**A value that the script did not write goes after `--`.** Before `--`, `hw`
reads `--help` or `-h` as a request for the help, wherever it is: a value of
someone else, such as a signature, would then print the help in place of the
command, and exit with 0. After `--`, every word is a value, and so is the
word after an option that takes one:

```console
hw verifymsg -- "$ADDRESS" "$SIGNATURE" "$MESSAGE"
hw verifymsg --message-file "$FILE" -- "$ADDRESS" "$SIGNATURE"
```

**A sending that fails may have left the computer.** `send`, `sendall`,
`sweep` and `broadcast` exit with 1 when the server took the transaction and
does not list it within ten seconds. They do the same when the request went
and no answer that `hw` can read came back, as from a server that is too
slow. The payment may still be confirmed. So a
script must not pay again on a 1. It reads `hw pendingtxs --json`: a payment
that was handed to the server has `"online": true` there. `hw sync` then
looks for it and sends it again. See [`broadcast`](payments.md#hw-broadcast).

**The exit code does not give the reason.** `hw` has one code for every
failure. So a 1 from `verifymsg` or `checkmnemonic` means that the check did
not pass: its answer is no, or `hw` could not make the check, as with a file
it cannot read. A script that must tell the two apart gives `--json` and reads
stdout:

| stdout | What happened |
|---|---|
| `"type": "verifymsg"` and `"valid": false` | `hw` checked the signature, and it is not valid |
| `"type": "checked"` and `"result": false` | `hw` checked the mnemonic, and it does not match the portfolio |
| `"type": "error"` | `hw` could not make the check. `"error"` holds the reason |
| nothing | `hw` could not read the command line. The error is on stderr |

**Secrets come on the input.** No option takes a mnemonic, a passphrase or a
private key. An option would show them to the other users of the computer in
the list of processes, and keep them in the history of the shell. A script
writes them to the standard input of `hw` instead, one on each line. An empty
line means no passphrase. `printf` is built into the shell, so it shows them
in no list of processes either.

| Command | What it reads, one on each line |
|---|---|
| `newportfolio` | The passphrase, twice when it is not empty |
| `newportfolio --existing` | The mnemonic twice, then the passphrase, twice when it is not empty |
| `recover`, `checkmnemonic`, `signtx`, `send`, `sendall`, `signmsg` | The mnemonic, then the passphrase |
| `sweep`, `signsweep`, `preparesweep --key-file -` | The private keys, one or more on each line, to the end of the input |

The shares of a backup take the place of the mnemonic: one share on each
line, as many as the backup needs. `hw` reads them once, even for
`newportfolio --existing`. When `hw` cannot read a mnemonic, for example
because a word is mistyped, it asks for the mnemonic again. It also asks again
when a mnemonic or a passphrase does not match the portfolio of `signtx`,
`send`, `sendall` or `signmsg`. In a script the input has ended by then, so
the command stops with an error.

**The private keys of a sweep are the last thing a command reads.** A pipe
has an end, so `sweep`, `signsweep` and `preparesweep --key-file -` read the
keys from every line up to it, as they read a key file. The same file works
both ways:

```console
hw signsweep NOSIGHASH --key-file keys.txt
hw signsweep NOSIGHASH < keys.txt
```

No answer to a question can follow the keys on the input. `preparesweep` and
`sweep` ask about the dust coins after they have read them, so give
`--spend-dust` or `--leave-dust`. `sweep` then asks whether to sign and send,
so give it `--yes` too:

```console
hw sweep --sweep-to MYADDRESS --fee-rate median --leave-dust --yes --json < keys.txt
```

**A master private key takes the place of the mnemonic and the passphrase.**
It is one line: the key as [BIP32] writes it, which starts with `xprv`. `hw`
asks for no passphrase after it, because the passphrase is already part of
the key. `hw` reads it once, even for `newportfolio --existing`. A signer
that must sign without anyone typing can keep this key in a file:

```console
hw signtx NOSIGHASH < master-key.txt        # the file holds the key, on one line
```

- The master private key signs for one wallet, as the mnemonic and the
  passphrase of that wallet do. It does not give the mnemonic back, so it is
  not a backup of it. It gives nothing of the wallets that the same mnemonic
  makes with another passphrase.
- `hw` stores no key, so the file is yours to keep. Make it readable by you
  alone, on an encrypted disk.
- [`newportfolio --show-master-key`](wallets-and-portfolios.md#hw-newportfolio) prints the key of a
  new mnemonic, when it makes the mnemonic. For a wallet you have already,
  [`checkmnemonic --show-master-key`](wallets-and-portfolios.md#hw-checkmnemonic) asks for the
  mnemonic and the passphrase, and prints the key when they match. No other
  tool has to see the mnemonic.
- A key that starts with `tprv` is the same master key, as a tool set to a
  test network writes it. `hw` reads it for every network.
- `hw` refuses the private key of an account, which is derived from the
  master key and is not one.

A script or a file that holds a mnemonic or a master private key holds the
key to the funds. Keep it on the offline computer if you can, as
[Keep your funds safe](keep-your-funds-safe.md#keep-your-funds-safe) says.

**An error shows no private key or mnemonic.** An error quotes what was
typed, and the log of a script keeps it. When a private key is given by
mistake where an address, a hash or another word goes, `hw` writes `(a
private key, not shown)` in its place, on the screen and in `--json`. For a
mnemonic, it writes `(a mnemonic, not shown)`. `hw` knows these by their
form, even with a typo:

- A key in WIF, also with a character lost or added, and a minikey.
- An extended private key, such as the master key of
  [`--show-master-key`](wallets-and-portfolios.md#hw-newportfolio), also with
  a character lost or added. It starts with `xprv` or `tprv`, or with
  `yprv`, `zprv`, `Yprv`, `Zprv`, `uprv`, `vprv`, `Uprv` or `Vprv` as other
  wallets write it.
- A private key that BIP 38 encrypted with a passphrase, as a paper wallet
  may hold it: 58 characters that start with `6P`.
- A mnemonic or a share of a backup: 12 words or more in a row, each a
  word of the list of mnemonics or of shares. Between two words, there may
  be spaces, tabs, line breaks, a comma, and the number of the next word,
  as `newportfolio` shows a mnemonic: `1. snow  2. senior`.

Two things are shown. `hw` cannot tell a key in 64 hexadecimal digits from
the id of a transaction. And a mistyped word cuts a mnemonic in two: a part
of fewer than 12 words is shown.

**Options answer the questions.** Each question below has an option that
answers it in advance. Give every option that applies. A question that no
option answers reads the next line of the input. That may be the line of the
mnemonic, and the command then stops with an error. When the input has ended,
the question cancels the command, and the error names the option, as in `In a
script, --yes answers this question.`

| Question | Commands | Option |
|---|---|---|
| Which fee rate | `send`, `sendall`, `preparetx`, `preparesendall`, `bumpfee`, `sweep`, `preparesweep` | `--fee-rate` |
| A fee rate above 100 sat/vB | The same | `--yes`, for a rate given as a number |
| The wallet is behind the chain | `send`, `sendall`, `preparetx`, `preparesendall`, `bumpfee` | `--yes` |
| Spend coins that do not all have the same tags | `send`, `sendall`, `preparetx`, `preparesendall`, `bumpfee` | `--yes` |
| Spend the coins worth less than their fee | `sendall`, `preparesendall`, `sweep`, `preparesweep` | `--spend-dust` or `--leave-dust` |
| Sign the sweep and send it | `sweep` | `--yes` |
| Add coins, replace the payments that spend the change, reduce what a lone recipient receives, or have several pay in equal shares | `bumpfee` | `--yes` |
| Send the transaction | `broadcast` | `--yes` |
| Replace the database with a copy | `restoredatabase` | `--yes` |
| Delete from the database | `deleteportfolio`, `deletewallet`, `deletetx`, `deletetag`, `deletecontact` | `--yes` |
| Replace the `--input` file | `signtx`, `signsweep` | `--yes`, or `--output` to write the signed file elsewhere |
| Set up the indexer of a network, read its chain again, or delete it | `startindexer`, `resyncindexer`, `deleteindexer` | `--yes` |

**The setup reads its answers on the input.** When the input is not a
terminal, the [setup](configuration.md#the-setup) reads the answers to its questions from
it, one on each line: four lines, then `indexer` or `servers`. With
`servers`, a line follows for the server of each network that the first line
chose. With `indexer`, a line follows only for a network that the indexer
does not run on, `btctest` or `bchtest3`. An empty line takes the default of
its question: the indexer, and the public server for a network it has. When
the first line names one network, the setup does not ask for the default
network, which is that network, and the script writes no line for it.

```console
printf '\n\n\n\n\n' | hw                            # btc and bch, btc, bip44, no journal, the indexer of hw for both
printf '%s\n' 'btc bch' btc bip84 yes servers '' none | hw   # the networks, the default network, the default type, a journal for ledger, servers: the public server for btc, no server for bch
printf '%s\n' btcreg '' '' servers http://localhost:3000/ | hw   # one network, which is the default: the default type, no journal, servers: a server of your own
```

A setup whose input ends before the last answer writes nothing.

A script can also write `~/.hw/config.toml` itself, with the keys it wants.
`hw` is set up as soon as that file is there.

[`setconfig`](wallets-and-portfolios.md#hw-setconfig) without an option reads its answers on the
input in the same way. Their number depends on the networks that `hw` shows.
A script gives it options instead, which ask nothing:
`hw setconfig --unit sat`.

**Two questions have no option, on purpose.** In a script the input has ended,
so either one stops the command. The error says that no option answers the
question, and that it needs a person at a terminal.

- After a thousand used addresses in a row, `sync` and `recover` ask whether to
  keep looking. `recover` asks the same after every 20 portfolios it finds
  paid. A server that lies can report used addresses without end, so `--yes`
  does not answer this question. Run the command on a terminal then, to see
  what the server reports. Answer yes if the report is right for your wallet.
  A no keeps nothing of what the command found.
- `bumpfee` asks which recipient pays alone when equal shares would leave one
  below the dust limit. `--yes` picks no recipient. Run it on a terminal then,
  to choose who pays.

[BIP32]: https://github.com/bitcoin/bips/blob/master/bip-0032.mediawiki

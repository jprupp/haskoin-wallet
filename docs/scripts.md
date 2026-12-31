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
JSON object, whose `"type"` is `"error"` and whose `"error"` holds the
sentence that says what went wrong. That holds for every error once `hw` has
read the command line: those of the command, and those before it runs, such
as a database that cannot be opened or that another `hw` command is using. A
command line that `hw` cannot read gets no JSON: stdout stays empty, and the
error and the usage of the command go to stderr. A program does not read the
sentence to choose what to do: for the failures it can act on, the answer has
a word under `"reason"`. See
[The reason of a failure](#the-reason-of-a-failure).

**One form for each kind of value.** A script needs one parser for each:

- A time is text in UTC, to the second, such as `"2026-11-17T23:04:10Z"`. It
  is `null` when there is none: a pending transaction has no time. An
  unconfirmed transaction of `txs` has the time at which the server saw it.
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
The reason `databasebusy` is the exception: the command then sent nothing, as
[A busy wallet](#a-busy-wallet) says.

`"online": false` is no proof that nothing was sent. `hw` records the sending
after the request to the server. A command that is stopped during the request
leaves `false`, and the server may have the payment. So never send again on
that key alone: run `hw sync --json`, read `txs` and `pendingtxs`, and let the
user decide.

**The exit code does not say what failed.** `hw` has one code for every
failure. So a 1 from `verifymsg` or `checkmnemonic` means that the check did
not pass: its answer is no, or `hw` could not make the check, as with a file
it cannot read. A script that must tell the two apart gives `--json` and reads
stdout:

| stdout | What happened |
|---|---|
| `"type": "verifymsg"` and `"valid": false` | `hw` checked the signature, and it is not valid |
| `"type": "checked"` and `"result": false` | `hw` checked the mnemonic, and it does not match the portfolio |
| `"type": "error"` | `hw` could not make the check. `"error"` says why |
| nothing | `hw` could not read the command line, or could not write its answer. The error is on stderr |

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
| The wallet, or the portfolio that pays, is behind the chain | `send`, `sendall`, `preparetx`, `preparesendall`, `bumpfee` | `--yes` |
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

- When the server reports used addresses a thousand addresses past those that
  the wallet has on a chain of an account, `sync` and `recover` ask whether to
  keep looking. `recover` asks the same after every 20 portfolios it finds
  paid. A server that lies can report used addresses without end, so `--yes`
  does not answer this question. Run the command on a terminal then, to see
  what the server reports. Answer yes if the report is right for your wallet.
  A no keeps nothing of what the command found. A program that can put the
  question of `sync` to its user runs `sync --json --events`: see
  [The events of a sync](#the-events-of-a-sync).
- `bumpfee` asks which recipient pays alone when equal shares would leave one
  below the dust limit. `--yes` picks no recipient. Run it on a terminal then,
  to choose who pays.

## Reading a listing

A program that shows the wallet, as a desktop application does, reads
`portfolios`, `balances`, `txs`, `activity`, `pendingtxs`, `coins` and
`addresses` with `--json`. The section of each command says what its rows
are. This section says how to put the answers together without a wrong amount
or a second sending.

**A listing answers while a `sync` runs.** These commands do not wait for
another `hw` command, and show the wallet as it was before that command: see
[One command at a time](command-line.md#one-command-at-a-time). A command that
may change the wallet waits three seconds, then fails with the
[reason](#the-reason-of-a-failure) `databasebusy`: see
[A busy wallet](#a-busy-wallet).

**Whose a row is.** The rows of `balances`, `txs`, `coins` and `addresses` are
in `groups`. Each group has the keys `wallet`, `portfolio` and `network`, and
all its groups are of the [active portfolio](wallets-and-portfolios.md#the-active-portfolio),
or of the portfolio that [the program names](#the-portfolio-a-program-names).
`pendingtxs` has no groups: each row of its `txs` has its own `wallet`,
`portfolio` and `network` beside the transaction, which is under `tx`. It
lists the pending transactions of every portfolio, unless the program names
one. So name the portfolio, or keep its rows alone, before you show them
beside its history. The numbers of the wallet and of the portfolio are those
of `portfolios`.

**What is not known is not zero.** Until a portfolio has synced on a network,
nobody knows what it holds there. The amounts are then zeros, and the key
`synced` is `false`. A network that synced and holds nothing has the same
zeros with `synced` at `true`. Read that key first:

| Answer | Not synced yet | Synced, with nothing to list |
|---|---|---|
| `portfolios` | The network has `"synced": false` and a balance of zeros | The network has `"synced": true` and a balance of zeros |
| `balances`, `txs`, `coins` | A group with `"synced": false` and no row | No group |
| `activity` | A group with `"synced": false` and no month | No group |
| `addresses` | Each address has `"synced": false` and a balance of zeros | Each address has `"synced": true` and a balance of zeros |

A network where the portfolio has no address has no group, synced or not. A
filter that keeps no row and a page after the last row give no group either.
So `"groups": []` does not say that a network is synced: `portfolios` does.
Once a network has synced, `synced` stays `true` when a later sync fails. The
listings then give what the last sync that worked has seen.

**How old an answer is.** Each network of `portfolios` has the key `lastsync`,
which says when the last sync that worked ended, and which block it reached.
Read it when your program starts, to say how old the amounts are before the
first `sync`. It is `null` when `synced` is `false`. `time` says when `hw` last
asked the server, and `blocktime` how far it knows the chain: do not show one
for the other. A sync that fails for a portfolio on a network moves neither
there. Read `lastsync` for each portfolio: when a server fails in the middle of
a sync, the portfolios read before the failure have a new one on that network,
and the others keep theirs. The key `stale` beside it is `true` when a later sync
of another portfolio no longer found the block of `lastsync` in the chain. What
`hw` holds for that portfolio may then be of blocks that the chain replaced, and
a payment from it asks a question first. Run `sync`, which ends it. The section of
[`portfolios`](wallets-and-portfolios.md#hw-portfolios) has the keys.

**The balance beside a transaction is that of the whole history.** `balance`
in a row of `txs` is what the portfolio held on that network after the
transaction. A filter (`--tag`, `--address-tag`, `--untagged`) and a page
(`--max`, `--after`) leave rows out, and change the balance of none. So the
balances of two rows that follow each other under a filter can differ by more
than one `amount`. Do not add up the amounts of a filtered list to find a
balance. The total of `balances` is another matter: under `--tag`, it adds up
the addresses that have the tag, and on a page, it is still the total of the
whole network.

**The months and the balance over time.** [`activity`](transactions.md#hw-activity)
gives the figures of each calendar month and the balance at the end of each
day on which it changed, in one answer that reads no transaction in full. Its
groups are those of `txs`. Its figures are those of an account statement:
they count confirmed transactions only, and stop at the day of `through`.
Read `coverage` before the figures of a month. A month with `"none"` is one
that `hw` knows nothing of, and has no figure: do not draw it as zero.
`through` is the day up to which the last sync of that portfolio knows the
network, which can be older than the last sync of another portfolio on the
same network. It is the day of the last block of that sync, or an earlier day
when another portfolio has a transaction in a higher block dated on that
earlier day. A month is `"whole"` when it ended before that day. No figure counts
what `unconfirmed` holds. Add its `amount` to the last `closing` for what the
portfolio holds with its unconfirmed transactions. `activity` fails with the
reason `syncfirst`, and gives no group, when the account statement of the
portfolio would be refused for one of two reasons. The last sync of a
portfolio reached a block that the chain replaced since. Or a transaction has
an address of this portfolio, and the last sync of the portfolio did not count
it: the portfolio gave the address out later, or the transaction is an
unconfirmed one that only another portfolio has read. Offer the sync, and show
no figure until it is done.

**One page after another.** Give `--network`, `--max`, and `--after` with the
last row that you read: its `txid` for `txs`, and the `txid` and the `index`
of its `outpoint`, as in `TXID:0`, for `coins`. The last page is the one that
has no row. See [Listings](listings.md#listings).

**Which pending transactions can be sent.** The key `pending` of a transaction
is `null` for one that the network has. For the others, it says how far each
one is. Read its keys in this order:

| `pending` | What it means | What is left to do |
|---|---|---|
| `"conflicted": true` | Another transaction spent one of its coins, or the transaction that one of its coins comes from left the network | Do not offer to send it: `broadcast` refuses it. Offer `deletetx`, and let the user choose: a `sync` takes the mark away when the conflict ends, as it can after a reorganisation |
| `"online": true` | It was handed to the server, or may have been | `sync`. Do not offer to send it as a new payment: it may be on its way |
| `"signed": true` | It is signed, and `hw` did not record a sending | `broadcast`, when the user asks for it. After a command that was stopped, or whose answer is missing, `sync` first |
| `"signed": false` | It waits for its signature | `signtx`, or `signsweep` for a sweep, whose `myinputs` is empty |

`replaces` holds the txids of the transactions that a
[replacement](payments.md#hw-bumpfee) replaces. It can name several: a payment,
and the payments that spend its change. Each of them can be in `txs`, or in
`pendingtxs` when no sync has seen it. Read `replaces` as links between
transactions, and never as a reason to leave out an amount. Count each row of
`txs` that is not `dead` once in its portfolio, also when a pending replacement
names it. No balance counts a pending transaction, so count nothing for it. Its
row has no `balance`. Its `nosighash` names it in every state. Its `txid` is
`null` until it is signed.

**What holds a coin.** `spendable` of a row of `coins` says whether a payment
can spend it now, and `lock` says what holds it: `"transaction"` for a pending
transaction, `"replacement"` for a replacement of the payment that it comes
from, `"user"` for [`lockcoin`](coins.md#hw-lockcoin), `"tag"` for a
[tag that locks its coins](tags.md#hw-tag), and `"tokens"` for the tokens on it.
`lockedby` names the pending transaction, for the first two: by its `txid`
when it is signed, and by its `nosighash` until then. A coin with `lock` at
`null` and `spendable` at `false` waits for a confirmation, or for the
hundred confirmations of a mined coin when `immature` is `true`.

**A value that is `null`, or not there:**

| Key | When |
|---|---|
| `balance` of a transaction | `null` for one that is `dead`: it moved nothing. A row of `pendingtxs` does not have the key |
| `time` of a transaction | `null` for a pending one. One that waits for a block has the time at which the server saw it |
| `block` | `height` and `position` in a block. `mempool` alone until a block has the transaction |
| `txid` of a transaction | `null` until it is signed |
| `changeinfee` | The change that was too small for an output, and that the fee took in. `null` when `hw` does not know it, as for a transaction that the network has. `0` when there was none |
| `pending` | `null` for a transaction that the network has |
| `lock`, `lockedby` | `null` when nothing locks the coin, and when no pending transaction holds it |
| `color` of a tag | `null` for a tag without a color |

`replacedby` is an empty list for a dead payment that you received: `hw` knows
that it is gone, and not what replaced it. `feebyte`, the fee in satoshis per
virtual byte, is the one number here that can have a fraction. `type` and
`derivation` of an address say where it is in the portfolio of its group.

**When a command fails.** Read the answer as well as the exit code:

| Exit code | stdout | What happened |
|---|---|---|
| 0 | The answer of the command | It worked. After `broadcast`, `send`, `sendall` and `sweep`, `syncerror` holds the sentence of the failure when the payment was sent and the sync that follows failed. `synced` then has the portfolios that did sync, if any: read both `txs` and `pendingtxs` to find the payment. `syncerror` is `null` otherwise |
| 1 | `"type": "sync"` | Some networks did not sync: `notsynced` names each, with its `error`, and its `reason` when it has one. `syncres` holds each sync that worked, of one portfolio on one network. A network of `notsynced` can have syncs there too: those of the portfolios read before its server failed |
| 1 | `"type": "error"` | Nothing was done or read, such as a tag that does not exist, a row of `--after` that the listing does not have, or a `sync` that reached no server. `reason` says which failure it is, when a program can act on it |
| 1 | nothing | `hw` could not read the command line, and did nothing. Or it could not write its answer, and the command may be done |

Three failures are exceptions of the third line. One is a sending: see
[above](#scripts) what a 1 from `broadcast` can mean. Another is a program
that is not `hw` and holds the database: see [A busy wallet](#a-busy-wallet).
The last is a `sync` that stops at its question: it may have sent a payment
again before, as [The events of a sync](#the-events-of-a-sync) says.

**A missing answer does not say that nothing was done.** `hw` writes its
answer once the work of the command is saved. The answer is then missing, or
cut short, when `hw` cannot write it, as on a full disk, and when a signal
stops `hw`. The exit code does not tell: it is 1 for a full disk, and 0 when
the program closed stdout before the end. So check that stdout holds one whole
JSON object, whatever the exit code. When it does not, the outcome of a
command that writes is unknown. Read the state of the wallet again before any
retry. After a command that sends, run `sync`, then read `txs` and
`pendingtxs`. A sweep that pays none of your portfolios is in neither list,
sent or not.

## The events of a sync

A program that runs `hw sync --json` reads one answer, when `sync` ends. A
sync can take minutes, and it can ask a question that no option answers. So
the program has nothing to show while it waits, and its user cannot answer.
With `--events`, `sync` writes what it is doing on stderr while it works, and
puts its question there. The program answers on stdin. Here a portfolio has
one address on btc and none on bch:

```console
$ hw sync --json --events >answer.json
{"event":"progress","operation":"sync","network":"btc","step":"checkinghealth"}
{"event":"progress","operation":"sync","network":"bch","step":"checkinghealth"}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"checkingstore"}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"lookingforaddresses","found":0}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"readingbalances","done":0,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"readingbalances","done":1,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"listingtransactions","done":0,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"listingtransactions","done":1,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"fetchingtransactions","done":0,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"fetchingtransactions","done":1,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"readingcoins","done":0,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"readingcoins","done":1,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"fetchingrawtransactions","done":0,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"btc","step":"fetchingrawtransactions","done":1,"total":1}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"bch","step":"checkingstore"}
{"event":"progress","operation":"sync","wallet":0,"portfolio":0,"network":"bch","step":"lookingforaddresses","found":0}
```

**What changes, and what does not.** `--events` is an option of `sync` alone,
and goes only with `--json`. Without it, nothing changes. With it, stdout is
as before: one answer at the end, the same exit code, and the networks that
synced when another one failed. stderr then holds events and nothing else: no
status line, no warning in plain words, no question for a person. A command
line that `hw` cannot read is the one exception: its error and the usage go
to stderr as text, as for any command.

**How to read the events.**

- An event is one JSON object on one line, in UTF-8, written at once. Read
  stderr line by line while `sync` runs, and to its end: `sync` waits when
  nobody reads.
- Read stdout at the same time as stderr. A program that reads one to its end
  before the other can wait forever: `hw` stops at an answer larger than a
  pipe holds until somebody reads it, and stderr ends only when `hw` ends.
- A line of stderr that is not JSON is a crash report of `hw`. Keep it in a
  log.
- The key `"event"` names the kind of the event: `"progress"`, `"notice"` or
  `"question"`. Skip an event of a kind that the program does not know, and
  a key that it does not know. A later `hw` may have more.
- A sentence in an event is written for a person. Show it, and never look
  for words in it.

**`progress`** says what `sync` is doing. `"operation"` is `"sync"`, and
`"step"` is one word:

| `step` | What `sync` is doing | Other keys |
|---|---|---|
| `checkinghealth` | Asks the server of a network whether it is up, before the work starts | `network` |
| `checkingstore` | Asks the server where its chain is | the pool |
| `lookingforaddresses` | Looks for used addresses past the last one of each account | the pool, and `found`: the used addresses found so far |
| `readingbalances` | Reads the balances of the addresses | the pool, `done` and `total`, in addresses |
| `listingtransactions` | Lists the transactions of the addresses | the pool, `done` and `total`, in addresses |
| `fetchingtransactions` | Fetches the transactions | the pool, `done` and `total`, in transactions |
| `readingcoins` | Reads the coins of the addresses | the pool, `done` and `total`, in addresses |
| `fetchingrawtransactions` | Fetches the raw transactions, which signing needs | the pool, `done` and `total`, in transactions |
| `sendingagain` | Starts to send again a payment of yours that the server does not list. The server can still refuse it | the pool |

- The pool is the portfolio and the network that the step works on, under
  `"wallet"`, `"portfolio"` and `"network"`: the same values as in the row of
  that pool under `syncres` in the answer.
- There is no figure for the whole sync. `sync` learns how much there is to
  do as it works, so a share of the whole would go backwards. Show the step
  and its count.
- A step can come more than once for a pool, and a step that has nothing to
  do does not come. A skipped step is not a failure. When `hw` cannot reach a
  server, it does not ask that server again for its other networks: one
  `checkinghealth` can stand for several networks.
- `sync` writes ten counts a second at most for a step. The first event of a
  step is always written. So is its last count, where `done` is `total`, when
  the step comes to its end, also for a step that comes twice in a row.
- A step that fails, or that a stop interrupts, has no last count. Do not wait
  for one. The answer, when there is one, says which pools synced.
- A step that the program does not know is a step to show by its word, or
  not at all.

**`notice`** has one key, `"text"`: a sentence that `hw` writes on stderr for
a person when it runs without `--events`: a warning about the configuration,
the news that `hw` made a backup of the database, or work beside the sync
that `hw` could not do, such as the update of the journal. The text can hold
line breaks. A notice asks nothing. Show it, or keep it in a log:

```json
{"event":"notice","text":"Other users of this computer can open the directory /home/example/.hw (mode 755), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\n  chmod 700 /home/example/.hw"}
```

**`question`** is the question that `sync` asks when the used addresses that it
finds on one chain of an account reach a thousand addresses past those that the
wallet has there. The unused addresses between them count too: with a `gap` of
20, fifty used addresses can be enough. The sentence says "and more beyond",
but `sync` asks before it looks there, so a yes may find nothing more. `sync`
then waits for the reply:

```json
{"event":"question","id":1,"kind":"scanlimit","context":["The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond.","A store that lies can report this without end.","If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept."],"question":"Keep looking?","answers":["yes","no"],"default":"no","wallet":0,"portfolio":0,"network":"btc","type":"bip44","derivation":"/44'/0'/0'","internal":false,"discovered":1000}
```

| Key | What it holds |
|---|---|
| `id` | The number of the question in this run, from 1. The reply names it |
| `kind` | What is asked, in one word: `scanlimit` |
| `context` | What a person must read before the answer, one sentence an item: what the server reports, then what a yes and a no mean. These are the words of the terminal |
| `question` | The question, in the words of the terminal |
| `answers` | Every answer that a reply can give |
| `default` | What an empty line answers on a terminal: the safe answer. A reply still names its answer |
| `wallet`, `portfolio`, `network` | The pool, as in a `progress` event |
| `type`, `derivation` | The account whose addresses the server reports: `bip44` or `bip84`, and its path |
| `internal` | `true` for the change chain of the account, `false` for the receiving chain, as for an address |
| `discovered` | How far the used addresses that the server reports reach past the addresses the wallet has on that chain: how many addresses a yes adds so far, the unused ones between them too |

Put the sentences of `context` and the question to the user. The answer is
the user's: a server that lies reports used addresses without end, so no
program can answer for a person.

**The reply** is one line of JSON on stdin, with the `id` of the question and
one of its `answers`:

```json
{"id":1,"answer":"yes"}
```

- `yes`: `sync` keeps looking. It asks again, under the next `id`, when the
  used addresses reach a thousand addresses further on that chain. The next
  question can also be about another chain, where `discovered` starts again.
- `no`: `sync` ends as it does on a terminal. The answer is an error with
  the [reason](#the-reason-of-a-failure) `declined`, `hw` exits with 1, and
  the wallet keeps nothing of this sync, not even what it read on the
  networks before the question:

  ```json
  {
    "error": "The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time.",
    "reason": "declined",
    "type": "error"
  }
  ```

- A stdin that ends at the question: the same, with the reason `cancelled`.
- A reply that is not JSON, that names another `id`, that gives the key `id`
  or the key `answer` more than once, or whose answer is not one of
  `answers`, an empty one too: `sync` ends at once with an error that has no
  reason, and `hw` exits with 1. There is no second attempt: a program that
  writes a wrong reply writes it again. The wallet keeps nothing. `hw` ignores
  any other key.

  ```json
  {
    "error": "The reply to question 1 gives the answer \"maybe\", and the question takes one of: yes, no",
    "type": "error"
  }
  ```

- Write a reply after its question, never before. No option answers the
  question in advance.
- While a question is open, `sync` keeps the
  [lock of the wallet](command-line.md#one-command-at-a-time). A command that
  may change the wallet waits three seconds, then fails with the reason
  `databasebusy`. A command that only reads still answers, with the wallet as
  it was before the sync.

**What `sync` sent stays sent.** `sync` sends again a payment of yours that
the server lost, as a step of its pool. A no, a wrong reply or a stop after
that step leaves the wallet as before the sync, and does not take the payment
back. The network may have the payment again, or not: the event `sendingagain`
comes before the request, and the server can refuse the payment. Do not pay
again. Run `sync` again, then read `txs` and `pendingtxs`.

**To stop a sync**, send `SIGTERM` to `hw`. `hw` ends by the signal, while it
waits for the server and while it waits for a reply: there is no answer on
stdout, and the program that started `hw` sees the signal, where a shell
gives the exit code 143. A sync changes the wallet in one step, at its end.
So a stop keeps nothing, unless it comes when `sync` has just finished: read
the wallet again after a stop, and never take a stop for a failure of the
wallet.

## The portfolio a program names

A person at a terminal works in the
[active portfolio](wallets-and-portfolios.md#the-active-portfolio), and
changes it with [`switch`](wallets-and-portfolios.md#hw-switch). A program
that runs `hw`, as a desktop application does, cannot rely on it. The program
and the terminal share one database, so a `switch` in the terminal can come
between two commands of the program. The next payment would then spend the
coins of another portfolio than the one that the program shows. So a program
names the portfolio of each command, with two options:

| Option | What it takes |
|---|---|
| `--in-wallet FINGERPRINT` | The fingerprint of the wallet, 8 hexadecimal digits: the `fingerprint` of `portfolios --json`. Upper case is accepted |
| `--in-portfolio N` | The index of the portfolio in that wallet: the `portfolio` of `portfolios --json`. `0` and `portfolio0` are the same |

```console
hw portfolios --json                        # the fingerprint and the index of each portfolio
hw receive --json --in-wallet bc560f95 --in-portfolio 0
hw txs --json --in-wallet bc560f95 --in-portfolio 1
hw preparetx ADDRESS:0.001 --fee-rate median --yes --json --in-wallet bc560f95 --in-portfolio 0
```

**The rule.** The portfolio named takes the place of the active one in the
whole command. The command works in that portfolio only. It does not read
which portfolio is active, and does not change it. It refuses what the
portfolio named does not have, and then nothing has changed.

**How to give them.** The two go together, before or after the command, and
only with `--json`. Give them with each command: a command without them works
in the active portfolio. A person at a terminal does not type them, and uses
`switch`.

**Why the fingerprint of the wallet, and not its index.** An index comes back.
After [`deletewallet`](wallets-and-portfolios.md#hw-deletewallet), the next
new wallet can take the index of the one that is gone, with another master key
behind it. A program that kept the index would then work in a wallet that its
user did not choose. The fingerprint comes from the master key, so it stays
with its wallet. A database never holds two wallets with the same one.

**The commands that take them** are those that work in one portfolio:

- `receive`, `show`, `addresses`, `balances`, `coins`, `lockcoin` and
  `unlockcoin`;
- `send`, `sendall`, `preparetx`, `preparesendall`, `signtx`, `broadcast` and
  `bumpfee`;
- `txs`, `activity`, `pendingtxs`, `exporttx`, `importtx` and `deletetx`;
- `sweep`, `preparesweep` and `signsweep`;
- `label` and `untag` without `--contact`, and `tag` with something to tag and
  without `--contact`;
- `checkmnemonic`, `signmsg`, `report` and `exportwallet`.

Every other command refuses them, such as `portfolios`, `sync` or `switch`. So
does `tag TAG` alone, which sets up a tag for every portfolio. So do `label`,
`tag` and `untag` with `--contact`, which work on a contact of the
[address book](address-book.md). Such a command works on the whole database,
or on no portfolio. If it took the options and did the same as without them,
the program would believe that the command was kept to one portfolio.

**What a command does with them.** A command that works in the active
portfolio does the same in the portfolio named. A command that finds the
portfolio by itself, from an address, a coin or a transaction, keeps to the
portfolio named:

| Command | With a portfolio named |
|---|---|
| `send`, `sendall`, `preparetx`, `preparesendall` | `--coin`, `--spend-from` and `--change-back` must name a coin or an address of that portfolio. `--spend-from-tag` counts the addresses of that portfolio only |
| `show`, `label`, `tag`, `untag` and `signmsg` with an address | They look for the address in that portfolio only. They refuse an address of another portfolio, a contact of the [address book](address-book.md), and an address that the wallet does not know |
| `show`, `lockcoin` and `unlockcoin` with a coin | The coin must be one of that portfolio |
| `show`, `label`, `tag` and `untag` with a transaction | The portfolio must hold the transaction, as the one that pays it or as one that it pays. Until a sync has seen a transfer on the network, only the portfolio that pays it holds it. The answer gives the view of that portfolio alone. The label and the tags of a transaction are still shared by every portfolio that holds it |
| `signtx`, `broadcast`, `bumpfee`, `deletetx`, `exporttx`, `importtx` | The portfolio must be the one that pays the transaction, or hold it as pending. The portfolio that only receives a transfer can show it, and cannot act on it |
| `sweep`, `preparesweep`, `signsweep` | One destination of the sweep must be an address of that portfolio. The other destinations can be anywhere: in another portfolio, or outside the wallet |
| `show` with a file | That portfolio must be the one that pays the transaction of the file, or one that it pays when no portfolio of the wallet pays it. A file of a wallet and a database file are refused, with an error that has no `reason`: nothing of them is in a portfolio of the wallet |
| `pendingtxs` | It lists the pending transactions of that portfolio alone. Without the options, it lists those of every portfolio. `--network`, `--max` and `--after` work inside the list of that portfolio |
| `report` | It reports on that portfolio alone. With `--payment`, the portfolio must hold the transaction |
| `exportwallet` | It writes that portfolio alone, without the address book, as `--wallet` and `--portfolio` together do |

**What the answer says.** No answer of these commands has a key
`activeportfolio`. In the answer of `label portfolio` and `label wallet`,
`active` is `true` for the portfolio named, since the command worked there.
`portfolios` still marks the active portfolio of the database. When `label`
gets an address, a path or a transaction without a label, its error gives the
command to type. That command has `--json` and the two options, so it works in
the portfolio named too.

**Another portfolio can still change as a result.** The options say who acts.
A payment to an address of another portfolio reaches that portfolio too, at
the sync that follows the sending.

**A signed sweep file goes back to the database that prepared it.**
`preparesweep` keeps the sweep as a pending transaction of the portfolio
named. `broadcast --input` and `importtx` take the signed file of that sweep
in the database that still holds it as pending. A database without that
pending copy refuses the file with the [reason](#the-reason-of-a-failure)
`notinportfolio`. The sweep spends no coin of the portfolio: it only pays it.
For a program that names a portfolio, `hw` does not send a transaction that
the portfolio does not pay.

**A `switch` while a command runs.** A command that may change the wallet
holds the wallet until it ends, and a `switch` waits for it as any such
command does: see
[One command at a time](command-line.md#one-command-at-a-time). So the
portfolio of a command is settled when the command starts its work, and a
payment ends in the portfolio that it started in.

**When the portfolio named does not fit.** The answer is an error with a
[reason](#the-reason-of-a-failure) of its own. `unknownportfolio` says that
the database does not have the portfolio named, for example because a terminal
deleted its wallet. Read the portfolios again:

```console
$ hw receive --json --in-wallet c0ffee00 --in-portfolio 0
{
  "error": "The database has no wallet with the fingerprint c0ffee00: portfolios lists the wallets",
  "reason": "unknownportfolio",
  "type": "error"
}
```

`notinportfolio` says that the portfolio named does not have what the command
names. Here the address is one of `portfolio1`:

```console
$ hw label 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo Rent --json --in-wallet bc560f95 --in-portfolio 0
{
  "error": "The address 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo is not in portfolio0 of wallet0: it is in portfolio1 of wallet0",
  "reason": "notinportfolio",
  "type": "error"
}
```

The sentence says where the thing is, when `hw` knows. These have the same
reason:

- `The address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not in portfolio0 of
  wallet0: it is a contact of the address book`
- `The address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not in portfolio0 of
  wallet0: the wallet has not generated it on this computer`
- `The transaction is pending in portfolio0 of wallet0 on btc, not in
  portfolio1 of wallet0`
- `The transaction is not in portfolio1 of wallet0: it spends from portfolio0
  of wallet0 on btc`

A coin or a transaction that no wallet of the database has gets this reason
too, with the sentence that it has without the options.

**When the command line is wrong.** `hw` refuses it before it does any work,
as every command line that it cannot read: the error is on stderr, stdout is
empty, and the exit code is 1. A command that does not work in one portfolio
says so:

```console
$ hw sync --json --in-wallet bc560f95 --in-portfolio 0
Error: hw sync does not take --in-wallet and --in-portfolio: this command line
does not work in one portfolio

Usage: hw sync [-n|--network NETWORK] [--full] [--new-chain] [--events]

Type hw sync --help for the help of sync.
```

| Error | What is wrong |
|---|---|
| `--in-wallet goes only with --in-portfolio`, `--in-portfolio goes only with --in-wallet` | One of the two is missing |
| `--in-wallet goes only with --json` | The options are for a program, which reads its answer in JSON |
| `--wallet and --in-wallet cannot go together`, `--portfolio and --in-wallet cannot go together` | `report` and `exportwallet` have options of their own to name what they cover. The two ways could name two portfolios |
| `option --in-wallet: The --in-wallet value 0 is not a fingerprint: 8 hexadecimal digits such as bc560f95, as portfolios --json gives them` | `--in-wallet` does not take the index of a wallet |
| `option --in-portfolio: The --in-portfolio value bc560f95 is not an index, such as 0, or a name, such as portfolio0` | `--in-portfolio` does not take a fingerprint |

## The reason of a failure

The sentence under `"error"` is written for a person, and its words can
change from one version of `hw` to the next. A program that runs `hw` must
not look for words in it. For each failure that a program can act on, the
answer has one more key, `"reason"`, whose value is one word:

```json
{
  "error": "The database is in use by another hw command; try again when it has finished",
  "reason": "databasebusy",
  "type": "error"
}
```

**Where the key is.** In an answer whose `"type"` is `"error"`, and in each
row of `notsynced` of `sync` and of `notsearched` of `recover`, beside
`network` and `error`. An answer of type `error` whose reason is about a
server also has `network`, the name of the network of that server: a command
over several networks fails with the failure of the first one.

**How to read it.**

- A failure without `reason` has no such key: it is never `null`. Show the
  sentence. Most failures have none, since a program can do nothing about a
  tag that does not exist but show what `hw` says.
- A word that the program does not know is read as no reason: show the
  sentence. A later `hw` may have more words.
- Never match the sentence, and never show the word in place of it.

**The failures of `hw` itself**, in an answer of type `error`:

| `reason` | When | What a program can do |
|---|---|---|
| `notsetup` | There is no configuration file, for certain: the file or the directory `~/.hw` does not exist | Send the user to the [setup](configuration.md#the-setup): `hw` without a command |
| `invalidconfig` | `hw` cannot read the configuration file, or refuses what it holds. The file may be out of reach: `hw` has no permission to open `~/.hw`, something else has the name of the file or of the directory, such as a directory or a named pipe in place of the file, or one of the two is a link that `hw` cannot follow, such as one to a drive that is not mounted | Show the sentence, which names the path and what is wrong. The user may have a wallet: never send them to the setup. The setup does not repair it |
| `databasebusy` | Another `hw` command held the wallet for three seconds | Nothing was done. Run the command again later, as [A busy wallet](#a-busy-wallet) says |
| `databaseincompatible` | The database is of another version of `hw`, newer or older, or is not a database of this `hw` | Show the sentence. Trying again does not help |
| `databasedamaged` | SQLite cannot read the database | Show the sentence, which gives the command that puts a backup in its place |
| `hiddennetwork` | `--network` names a network that the configuration hides | Read the networks again with `showconfig` |
| `noserver` | The command needs a server, and the networks it was asked for have none | Offer to give one with `setconfig --host` |
| `cancelled` | The input ended before the answer to a question | Nothing was done, except what a `sync` [sent again](#the-events-of-a-sync) before its question. Give the option that answers the question, or the answer |
| `declined` | The answer to a question was no | Nothing was done, as the user chose, except what a `sync` [sent again](#the-events-of-a-sync) before its question |
| `syncfirst` | `report`, `exportjournal` or `exportsheet` refuses a file that could miss transactions or show a payment to one of your portfolios as one to somebody else, or such a file or the figures of `activity` would count blocks that the chain replaced or miss a payment that another portfolio has read or that paid an address given out since the last sync, and a plain `hw sync` is all that it takes | Offer the sync, then run the command again |
| `unknownportfolio` | The database does not have the portfolio that [the program names](#the-portfolio-a-program-names): no wallet has the fingerprint, or the wallet has no portfolio with the index | Read the portfolios again with `portfolios` |
| `notinportfolio` | The portfolio that [the program names](#the-portfolio-a-program-names) does not have what the command names: something of another portfolio, a contact, a transaction that the portfolio does not pay or hold, or something that no wallet has | Nothing was done. Show the sentence, which says where the thing is when `hw` knows |

**The failures of a server**, in a row of `notsynced` or `notsearched`, and
in an answer of type `error`, which then has `network`:

| `reason` | When | What a program can do |
|---|---|---|
| `serverdown` | `hw` could not reach the server, or got no answer of a haskoin-store from it: the connection failed or timed out, the server closed it, a proxy answered for a server that is down, or the answer is not the JSON asked for | Try again later, and say that the server could not be reached |
| `servernotready` | The server answered, and cannot serve now: it says that it is not healthy, it still loads its unconfirmed transactions, it is too busy, its chain is behind what the wallet synced, or its chain or its unconfirmed transactions changed during the sync | Show the sentence, then wait and try again. After a chain or transactions that changed during the sync, there is no need to wait. For a server behind the wallet, the sentence gives the command that follows its chain, for the user who knows that the chain changed |
| `wrongnetwork` | The server at the address of the network serves another network | Have the user correct the address, with `setconfig --host` |
| `otherchain` | The server is on another chain than the one the wallet synced with. `sync` and `recover` give it in a row only | Show the sentence, which gives the command that follows the new chain |

**What has no reason.** A refusal of a command about its own arguments, other
than `notinportfolio`. An address that has no haskoin-store, or that sends
`hw` elsewhere. A server whose answer `hw` refuses, such as a store of another
version. A database that cannot be written, a disk that is full, or a program
that is not `hw` and holds the database. After `broadcast`, `send`, `sendall`
and `sweep`, `syncerror` is a sentence alone.

## A busy wallet

Only [one command at a time](command-line.md#one-command-at-a-time) may change
the wallet. A command that could not start within three seconds fails with the
reason `databasebusy`. For a command that may change the wallet, this reason
means one thing: **the command did nothing.** It saved nothing and sent
nothing. So a script may run it again, a `send` too, with two cautions:

- **Another run of the same command may have done the work.** Two runs of one
  script can overlap, for instance when a timer starts the second one too
  early. The first run then pays while the second one waits. Read what the
  wallet holds before you run a payment again.
- **The wallet may have changed during the wait.** Another command may have
  spent coins, or made another portfolio the active one. Read again what the
  script goes by, and
  [name the portfolio](#the-portfolio-a-program-names) of the command.

A command that only reads takes no lock, and seldom gives this reason. It does
when the database itself is busy, or when `hw` must first create the database.
A read changes nothing, so read again.

`startindexer` takes the lock two times, each for a moment: when it starts,
and again after its question and its download. The first time comes before the
question, and `startindexer` reads the accounts of the wallet then. It gives
this reason, as any command: nothing was done. The second time, the index may
be set up already, so the failure has no reason: "Another hw command holds the
wallet, so the accounts that the indexer follows were not written". Run
`startindexer` again: it keeps the index, and goes on from there.

**A program that is not `hw` can hold the database too.** This failure has no
reason, because the command may have done a part of its work:

```json
{
  "error": "A program that is not an hw command holds the database /home/you/.hw/portfolios.sqlite, so this command stopped: what it saved before that, if anything, stays saved",
  "type": "error"
}
```

After it, a script does not run `send`, `sendall`, `sweep` or `broadcast`
again at once: the payment may be on the network. It reads
`hw pendingtxs --json` and `hw txs --json` first, to see whether the payment
is there.

[BIP32]: https://github.com/bitcoin/bips/blob/master/bip-0032.mediawiki

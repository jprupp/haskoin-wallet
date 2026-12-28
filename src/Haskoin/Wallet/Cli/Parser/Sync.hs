{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The command line of sync, with its options and its help.
-- "Haskoin.Wallet.Commands.Sync" runs it.
module Haskoin.Wallet.Cli.Parser.Sync
  ( syncCommand,
  )
where

import Haskoin.Wallet.Cli.Command (Command (..), SyncWatch (..))
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Options (networkOptionWith)
import Haskoin.Wallet.Sync (SyncMode (..))
import Text.RawString.QQ (r)

-- | sync, which updates the portfolios from the network
syncCommand :: CommandSpec Command
syncCommand =
  CommandSpec
    { name = "sync",
      secretUse = NoSecret,
      summary = "Update the portfolios from the network",
      details =
        [r|
`sync` updates the portfolios from the server. It asks for the latest
balances, transactions and coins of every portfolio of every wallet, on every
network, the test networks included. Run it before you prepare a payment and
after you send one. For each portfolio and network that holds something or
where something changed, it shows the balances as `portfolios` does, the
block it is synced to, and what changed. --network syncs one network only.

On a terminal, a status line says what `sync` is doing while it works, with a
bar for the steps whose size it knows. The line goes to stderr and is gone
when `sync` ends, so scripts never see it.

A program that runs `sync` with --json gets one answer at the end. With
--events, `sync` also writes what it is doing on stderr while it works, one
JSON object a line, and stderr then holds nothing else. The question that
`sync` may ask, below, is one of these lines, and the program answers it with
one line of JSON on stdin. The manual lists the events under Scripts.

`sync` also works on a network that hw hides, when it has a server, so that
the network is up to date the day you show it with setconfig --show-network.
The status line names the hidden networks as `sync` works on them. The answer
leaves them out, and a hidden network whose server is down is no error.

`sync` first looks for used addresses that each account does not have yet.
Someone who pays to addresses derived from the public key of the account, or
another wallet of the same mnemonic, may have used them. `sync` looks past
the last used address of each account, as far as the key gap of the
configuration file says, 20 addresses by default. It adds each used address
that it finds, with the addresses before it, and then looks as far past that
one. So the first sync of a portfolio finds every address used so far. It
stops at 20 unused addresses in a row, as a wallet restored from the mnemonic
does, and misses a used address that comes after them. The count starts at
the last used address, not at the last address hw `receive` gave out. So two
computers with the same mnemonic and the same gap find the same payments. To
look further, raise the gap for one sync. The same gap limits how many unused
addresses in a row hw `receive` gives out.

When the server reports a thousand used addresses in a row, and more after
them, `sync` asks whether to keep looking. A server that lies reports used
addresses without end. The addresses that `sync` would then generate are past
any gap that a wallet restoring the mnemonic looks at. Answer yes if the
wallet was used that much. A no is for a report you do not believe: `sync`
stops, and keeps nothing of what it found. A `sync` that cannot ask stops
there, and generates none of them.

`sync` also checks each pending transaction. When the network lists the
transaction, it is no longer pending, and `sync` removes it from the pending
transactions. It does so even when the network lists it under another id, as
when a miner or another signer changed its signatures. When you sent the
transaction and the server does not list it, `sync` sends it again, since
nodes forget unconfirmed transactions. When another transaction spent one of
its coins, `sync` marks it conflicted. It does the same when one of its coins
is gone, as after a reorganization that removed the payment the coin came
from. `sync` leaves alone a signed transaction that you never sent.

A payment of yours that the server stops listing before a block holds it is
pending again, marked as sent, unless another transaction spent its coins.
`sync` sends it again as it does any sent transaction. The payment holds its
coins until it is confirmed, replaced or deleted. A payment made on another
computer with the same mnemonic is pending again the same way.

After a conflict, the next steps that `sync` prints are `pendingtxs` and
deletetx. `pendingtxs` lists the pending transactions of every portfolio, so
it shows the conflicted one wherever it is. `txs` lists the transactions of
the active portfolio only. So when `sync` finds new transactions only in
other portfolios, its next steps start with the `switch` to them.

`sync` sends a sent transaction again on every sync while the server does not
list it, unless the transaction is conflicted. The server may answer that it
did not publish the transaction. `sync` then goes on. It names the
transaction with what the server said, and gives the deletetx command that
frees its coins. This happens on every sync for a transaction that the
network refuses for good, for example because its fee is below what the nodes
relay. A haskoin-store server waits for its nodes before it gives that
answer, 30 seconds by default, so such a sync takes that long. When a server
gives no answer at all, the sync of its network fails, as it does for any
other request.

The server may also take the transaction again and still not list it. `sync`
waits up to ten seconds for that. It then names the transaction as sent again
and not listed, and does not say that it was not sent: the network may have
it. The transaction stays pending, and deletetx gives it up.

Each network has a server of its own, which the configuration file names. A
network that the file gives no server has none, and hw asks nothing about it.
`sync` names in one line the shown networks without a server, and syncs the
others. That is no error. hw setconfig --host NETWORK=URL gives a network its
server.

When the server of a network is down, `sync` leaves out that network and says
why. It still syncs the other networks, then exits with an error, so that a
script can tell.

`sync` keeps two blocks of each network from one sync to the next: the block
it reached, and the block a hundred blocks below it. A reorganization replaces
the last blocks of a chain, and `sync` follows one by itself. It never reaches
a hundred blocks down. So when the server does not have the deeper block, the
server is far behind the wallet or on another chain: a new server that still
reads the chain, for example, or an address that names another server.
Following it would show the payments of the wallet as dropped from the
network. `sync` then leaves that network as it was and says why, as for a
server that is down.
When the chain of the server is the right one, as after a test network was
reset or when the server of the last sync was wrong, --new-chain follows it.
|],
      args =
        CommandSync
          <$> networkOptionWith "Sync only this network. Without it, sync every network that has a server, the hidden ones too."
          <*> (syncMode <$> fullOption <*> newChainOption)
          <*> eventsOption
    }

-- | --events of sync: the steps and the question of the sync as events,
-- for the program that runs hw. It goes with --json alone, which the
-- program refuses it without
-- ('Haskoin.Wallet.Cli.Parser.Args.optionLacking').
eventsOption :: Args SyncWatch
eventsOption =
  flag OnTerminal ByEvents $
    long "events"
      <> help
        [r|
For a program that runs `sync` with --json: write what `sync` is doing on
stderr as it works, one JSON object a line, and put its question there the
same way. The program answers with one line of JSON on stdin.
|]

-- | The sync that --full and --new-chain ask for. A sync on a new chain
-- is a full one already, so --full adds nothing to it.
syncMode :: Bool -> Bool -> SyncMode
syncMode _ True = NewChain
syncMode True False = Full
syncMode False False = Incremental

-- | --new-chain of sync: follow a server whose chain is not the one of
-- the last sync
newChainOption :: Args Bool
newChainOption =
  switch $
    long "new-chain"
      <> help
        [r|
Follow the server of --network although its chain is not the one of the last
sync, and download everything again as --full does. `sync` refuses such a
server without it. Use it only when you know why the chain changed, as after a
test network was reset: the transactions that the new chain does not have are
marked as dead.
|]

-- | --full of sync: download everything again, in place of what changed
fullOption :: Args Bool
fullOption =
  switch $
    long "full"
      <> help
        [r|
Download all the balances, transactions and coins of the portfolios again,
instead of only what changed, and write them anew. Use it if the wallet shows
something wrong. It replaces any damaged copy of a raw transaction, and marks
as dead a transaction that the server no longer lists. It keeps what the
server cannot tell: labels, locked coins and pending transactions. A
reorganization of the chain does not need it: `sync` sees one by itself.
|]

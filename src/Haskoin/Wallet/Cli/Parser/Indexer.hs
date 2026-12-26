{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The command line of the indexer that hw runs on this computer:
-- startindexer, stopindexer, indexerstatus, resyncindexer, deleteindexer
-- and runindexer, each with its options and its help.
-- "Haskoin.Wallet.Commands.Indexer" runs the first five, and
-- "Haskoin.Wallet.Indexer.Run" runs runindexer.
module Haskoin.Wallet.Cli.Parser.Indexer
  ( startIndexerCommand,
    stopIndexerCommand,
    indexerStatusCommand,
    resyncIndexerCommand,
    deleteIndexerCommand,
    runIndexerCommand,
  )
where

import Haskoin.Wallet.Cli.Command (Command (..))
import Haskoin.Wallet.Cli.Completion (indexerNetworkNames)
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Options (defaultNetworkWords, deleteYesOption, networkOptionWithOffering, yesOption)
import Haskoin.Wallet.Network (AnyNetwork)
import Text.RawString.QQ (r)

-- | startindexer, which sets up the indexer of a network and starts it
startIndexerCommand :: CommandSpec Command
startIndexerCommand =
  CommandSpec
    { name = "startindexer",
      secretUse = NoSecret,
      summary = "Set up and start the indexer that hw runs on this computer",
      details =
        [r|
hw can learn about the chain from an indexer that it runs on this computer,
in place of a server: a node of the network, and an index of the accounts of
your wallets. No other server then sees your addresses. The indexer runs on
btc, bch, btctest4, bchtest4, btcreg and bchreg, one for each network, and
answers hw at http://127.0.0.1:3100/ for btc, 3101 for bch, and so on.

The first startindexer of a network sets the indexer up in ~/.hw/indexer/NET.
It says what that costs and asks first: its node downloads the whole chain,
which takes hours, or days on a slow computer or line, and needs room on the
drive, 22 GB for the node and 9 GB for the index on btc. When no bitcoind of
the network is on the PATH, hw downloads Bitcoin Core, or Bitcoin Cash Node
for bch, from its publisher into ~/.hw/indexer/programs, and checks it. --yes
answers the question in advance, for scripts.

The indexer then runs in the background, as a service of systemd that starts
it at each login. indexerstatus shows how far its first sync is. On a computer
without systemd of the user, startindexer sets the indexer up and gives the
command that runs it, hw runindexer, for you to run in your own way.

The indexer follows every account of every portfolio of the network. After
newportfolio, recover or importwallet, hw writes the new accounts for it and
restarts it, which takes minutes, since its node stops first.

startindexer changes no setting. hw asks the indexer about a network once the
key host-NET of the configuration says local:

  hw setconfig --host btc=local

So you can keep a server while the first sync runs, and move to the indexer
once it ends. A run of startindexer on an indexer set up already starts it, and
writes its accounts again.
|],
      args =
        CommandStartIndexer
          <$> indexerNetworkOption
          <*> yesOption "Set the indexer up without asking first"
    }

-- | stopindexer, which stops the service of the indexer of a network
stopIndexerCommand :: CommandSpec Command
stopIndexerCommand =
  CommandSpec
    { name = "stopindexer",
      secretUse = NoSecret,
      summary = "Stop the indexer of a network",
      details =
        [r|
stopindexer stops the service of systemd that runs the indexer of a network,
and keeps it from starting at the next login. The indexer stops its node
first, which writes its data and can take minutes. stopindexer waits until it
is done. hw cannot sync the network with the indexer until startindexer starts
it again, which keeps its index and its blocks.

On a computer without systemd of the user, stop the hw runindexer you started,
with Ctrl-C or kill.
|],
      args = CommandStopIndexer <$> indexerNetworkOption
    }

-- | indexerstatus, which tells the state of the indexers
indexerStatusCommand :: CommandSpec Command
indexerStatusCommand =
  CommandSpec
    { name = "indexerstatus",
      secretUse = NoSecret,
      summary = "Show the state of the indexers that hw runs",
      details =
        [r|
indexerstatus shows the state of the indexer of each network that has one, or
of the network that --network names: its folder, whether its service runs,
what it says of itself, how far its first sync is, and whether hw asks it
about the network. It changes nothing.

When the service failed, it shows its last lines, which say what to do. When
the indexer refuses addresses, which an account added after the first sync
with transactions before it causes, it gives their count: resyncindexer then
reads the chain again for every account.
|],
      args = CommandIndexerStatus <$> networkOptionWithOffering indexerNetworkNames "Without it, every network that has an indexer."
    }

-- | resyncindexer, which reads the whole chain again
resyncIndexerCommand :: CommandSpec Command
resyncIndexerCommand =
  CommandSpec
    { name = "resyncindexer",
      secretUse = NoSecret,
      summary = "Read the whole chain again for the indexer of a network",
      details =
        [r|
resyncindexer starts a new first sync of the indexer of a network: its node
deletes its blocks and downloads the chain again, and the index reads it for
every account. It takes as long as the first sync, and hw cannot sync the
network with the indexer until it ends.

The indexer says when it needs one: when it refuses addresses of an account
added after the first sync, which had transactions before, and when it stops
on a chain it can no longer follow. indexerstatus shows both. resyncindexer
asks first, and --yes answers in advance, for scripts. It then starts the
service of the indexer again. On a computer without systemd of the user, start
your hw runindexer again: the new first sync begins at its next start.
|],
      args =
        CommandResyncIndexer
          <$> indexerNetworkOption
          <*> yesOption "Start the new first sync without asking first"
    }

-- | deleteindexer, which deletes the indexer of a network
deleteIndexerCommand :: CommandSpec Command
deleteIndexerCommand =
  CommandSpec
    { name = "deleteindexer",
      secretUse = NoSecret,
      summary = "Delete the indexer of a network, with its index and its blocks",
      details =
        [r|
deleteindexer stops the indexer of a network, deletes its service, and
deletes ~/.hw/indexer/NET: the index of your accounts, and the blocks of its
node. It asks first, with what goes and its size. The programs of the nodes in
~/.hw/indexer/programs stay, for the indexers of the other networks. A new
indexer of the network downloads the whole chain again.

It changes no setting: when host-NET of the configuration says local, hw
still asks the indexer about the network, which no longer answers. Give the
network a server with setconfig --host.
|],
      args =
        CommandDeleteIndexer
          <$> indexerNetworkOption
          <*> deleteYesOption
    }

-- | runindexer, which runs the indexer of a network in the foreground
runIndexerCommand :: CommandSpec Command
runIndexerCommand =
  CommandSpec
    { name = "runindexer",
      secretUse = NoSecret,
      summary = "Run the indexer of a network in the foreground",
      details =
        [r|
runindexer runs the indexer of a network that startindexer set up, until
SIGTERM or Ctrl-C stops it: it starts its node, follows the chain, and answers
hw. Its lines go to stderr. On a stop, it stops its node first, which can take
minutes.

The service of systemd that startindexer installs runs it. Run it yourself on
a computer without systemd of the user. It reads the accounts that hw writes
for it at each start, and holds no database of hw, so the other commands run
beside it. It ends with exit code 2 when the indexer stopped on a failure that
comes again at each start until you act: its last line says what to do.
|],
      args = CommandRunIndexer <$> indexerNetworkOption
    }

-- | The network of a command of the indexer, when given: the shell offers
-- the networks hw shows that the indexer runs on, since the commands
-- refuse the others
indexerNetworkOption :: Args (Maybe AnyNetwork)
indexerNetworkOption = networkOptionWithOffering indexerNetworkNames defaultNetworkWords

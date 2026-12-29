# The regtest chains of haskoin-wallet

The tests of `Haskoin.Wallet.Regtest` run the `hw` of the build against real
nodes and real haskoin-store servers, on regtest chains of Bitcoin and
Bitcoin Cash. Nothing in them touches a real network.

Each chain has three programs:

| Program | What it is |
|---|---|
| `bitcoind` of Bitcoin Core 32.1, or of Bitcoin Cash Node 29.2.0 | the node of `btcreg`, or of `bchreg` |
| `valkey-server` 9.2.0 | the Redis of the store |
| `haskoin-store` 4 | the store, which reads the node |

## Why real chains

The other tests of `hw` talk to a store that the tests fake. A fake answers
what a test tells it to. This lets a test cover a store that lies, or a
failure at one exact step of a sync. It is also the limit of a fake: it
answers as its author thought a store answers.

Here is a bug that the fakes missed. haskoin-store 1.11 began to answer with
an error for a transaction that no node accepts. The fakes went on accepting
every transaction. So a `sync` that failed for good on such a transaction
passed every test. Only a real store showed the failure.

So the two kinds of test stay, each for what it does best:

- **The fake stores** test every rule of the wallet, fast, and every answer a
  store could give, the wrong ones too.
- **The regtest chains** test that the wallet and the real programs agree. A
  real node checks every signature `hw` makes, and makes every
  reorganization. A real store answers about every transaction.

## Run the tests

```console
haskell-dev test Regtest
```

`haskell-dev` is the development loop of
[jprupp/tools](https://github.com/jprupp/tools), on your `PATH`. Without it,
`stack test` runs these tests too, with all the other tests.

[testbed](https://github.com/jprupp/testbed) finds the programs and runs them.
Each is named by a variable:

| Variable | Program |
|---|---|
| `HASKOIN_TEST_BITCOIND` | `bitcoind` of Bitcoin Core |
| `HASKOIN_TEST_BCHN` | `bitcoind` of Bitcoin Cash Node |
| `HASKOIN_TEST_VALKEY` | `valkey-server` |
| `HASKOIN_TEST_STORE` | `haskoin-store` |

- **With the variable**, the program runs as a process of the computer. The Nix
  build sets the four.
- **Without it**, testbed gets the program from the Nix flake of
  [jprupp/haskoin](https://github.com/jprupp/haskoin) and runs it in Podman.
  Nix itself runs in Podman, so the computer needs none. The first run fetches
  some hundreds of megabytes, and compiles the store if the binary cache of the
  flake does not hold it. Later runs find the programs.

A test whose programs cannot be had is pending, with the reason. With
`TESTBED_NO_SKIP=1` it fails instead: set it where no regtest may be missed.
A program that does not start fails the test, with its last lines. The README of
testbed has its other variables.

To run the tests with programs of your own, set the variables:

```console
flake='git+https://github.com/jprupp/haskoin?submodules=1'
store=$(nix build --accept-flake-config --no-link --print-out-paths "$flake#haskoin-store")
export HASKOIN_TEST_STORE=$store/bin/haskoin-store
```

## Change the programs

`test/Haskoin/Wallet/RegtestPrograms.hs` names one commit of jprupp/haskoin,
whose flake gives the four programs. The packages of that repository are in
submodules, so its address is one of Git with `submodules=1`.

hw reads the JSON of the store with the haskoin-client that `stack.yaml` pins.
The store of the commit must write the same JSON, so look at the two together
when one moves. The binary cache holds the nodes, and the store of a release.
Any other store is compiled at the first run of each computer.

## How the tests drive the chains

The helpers are in `test/Haskoin/Wallet/RegtestUtils.hs`. Each test has two
chains of its own, and each chain a workspace of testbed: a folder, which is the
home of its programs, and free ports. The programs end with the test, and the
folder goes. So tests can run at once, and no test sees what another did.

The node keeps its data in `.bitcoin` of that home. The store finds its node
there as `bitcoin-cli` would, by `bitcoin.conf` and the cookie, so no test makes
a password. The RPC of the node and the store listen on `127.0.0.1`. Valkey and
the ZeroMQ of the node are on Unix sockets.

| To | The helpers do |
|---|---|
| start from empty chains | kill the programs, delete their folders, start them at the same ports (`startAgain`) |
| stop a node or a store | ask it to end, and wait until it has (`stopService`) |
| start a node or a store with other options | stop it, and start it with them (`restartNode`, `startStoreWith`) |
| make a node forget its mempool | stop it, delete its `mempool.dat`, start it again (`forgetMempool`) |
| set the clock | `-mocktime` at start, then `setmocktime` before each block |
| mine | `generatetoaddress` over the RPC of the node |
| wait for the store | `waitSynced` (below) |

## What the tests cover

Every case runs on both chains, unless it is about something only Bitcoin
has: native SegWit, Taproot addresses and `bumpfee`.

| Spec | What it covers |
|---|---|
| `ReceiveSpec` | The addresses `hw` gives out, against those Bitcoin Core derives. A payment before and after it is in a block, a payment whose sender raises the fee after the user locked its coin, payments to both types of address, and the same key paid on both networks. |
| `PaymentSpec` | Payments that a node checks: legacy, native SegWit and both together, each made in three commands and with `send` alone. A payment of everything, made in three commands and with `sendall` alone. A transfer between portfolios, coins of a coinbase, `bumpfee`. |
| `RelaySpec` | The limits of what nodes relay: 1 satoshi per byte, the dust limit of each kind of address, a payment from unconfirmed change, a lock time on a fresh chain. The fee and the size are read back from the node. |
| `OfflineSpec` | A payment prepared online, signed on a computer that never saw the chain, and sent from the file. |
| `SweepSpec` | The coins of a private key outside the wallet: compressed and uncompressed, legacy, native and nested SegWit, to the wallet or from file to file. |
| `PendingSpec` | Pending transactions whose coin was spent elsewhere, or was removed by a reorganization. Payments that the network forgot, or no longer accepts, and what `sync` and `broadcast` say then. |
| `ReorgSpec` | Payments received and made, when their blocks are replaced by blocks that hold them and by blocks that do not. Rival payments, the first chain coming back, a `bumpfee` undone, a full sync, a chain that starts again. |
| `RecoverSpec` | `recover` by the gap of addresses and of portfolios, with and without the passphrase, after a reorganization, and with funds at paths `hw` cannot spend. |
| `ManySpec` | An address paid 120 times, which is more than the store gives in one page, and one payment that spends its 120 coins. |
| `StoreFailureSpec` | A store that is down, a node that is down, a store that calls itself unhealthy, during `sync` and `recover`. |

What the regtest tests leave to the fake stores:

- The rules that need no real store: coin selection, coin control, labels,
  the views, the files, the hidden networks, shell completion.
- A store that lies or fails at one step. A real one does neither on demand.
- The main networks and the public test networks. Their keys, addresses and
  rules are tested from fixed vectors.

## Rules of a regtest chain

These rules took time to find. A test that breaks one of them waits for a
timeout, or sees a wallet that looks wrong but is right. The helpers keep
them, so a test that uses the helpers keeps them too.

- **Wait for the store after every change of the chain.** The store learns
  of a block or a transaction a moment after its node. `waitSynced` waits
  until the store has the best block of its node and the same mempool,
  says it is healthy, and says that its mempool lacks nothing: `synced` and
  `primed`, not `restoring` or `dirty`, and its fleet not `rebuilding`. `hw`
  refuses a store whose mempool is still loading. `mine` waits by itself.
- **The store says up to a second late that its mempool is short.** A
  reorganisation takes transactions out of the mempool of the store until
  it has read the mempool of its node again (`restoring`), and a store that
  starts fills its mempool from nothing (`rebuilding`). A haskoin-store 4
  says both from a view that it keeps in memory, one second old at most.
  So just after the change it has the new block and says that it lacks
  nothing, and a moment later it says that it lacks something when it no
  longer does: a sync at that moment is refused, "still loading its
  unconfirmed transactions". After `takeOff`, `giveBack` or a start of a
  store, `waitSynced` therefore takes the word of the store only once the
  store has said that its mempool is short, or one second after it first
  found it in step. A new helper that replaces blocks or starts a store
  notes it the same way (`mempoolMayFallShort`).
- **A chain that replaces another must be longer.** A node keeps the chain
  it saw first until another one has more work, and so does the store. After
  `invalidateblock` takes N blocks off, mine at least N+1.
- **The wallet of a node puts its own transactions back.** At start, a
  node adds to its mempool every unconfirmed transaction of its wallet,
  including those it received. To make a node forget a transaction, pay an
  address that its wallet does not hold.
- **Start the nodes with a set clock.** A hundred blocks mined in one
  second are dated up to 95 seconds ahead. `-mocktime` at start, and
  `setmocktime` before each block, give every block a time that follows from
  its height. The wallet of Bitcoin Core ignores blocks dated before it was
  made, so the clock must be set from the start, not after. A node that
  starts again is given its clock again: it refuses to start when its best
  block is more than two hours ahead of it.
- **A node here is always far behind the clock of the world.** The clock of
  the tests is in 2026. `-maxtipage` of some sixty years keeps the node out
  of its initial block download.
- **The store never calls itself unhealthy for a quiet chain here.** A
  haskoin-store fails its health check when the last block is older than
  its `--block-timeout`. On regtest it has no such limit unless it is given
  one: its `/health` says `"max-age": -1`. The stores here are given none,
  and a test of that failure starts a store with one second.
- **Mine 50 blocks at most between two waits.** `mineTo` waits for the
  store after each 50 blocks, as a store that moved far at once may take a
  moment more to say that its mempool is synced.

## What haskoin-store 4 does that a test must know

- **It reads everything from its node, over RPC and ZeroMQ.** It has no
  peers. Its mempool is a copy of the mempool of its node, so a transaction
  the node drops is gone from the store too. There is nothing to refill.
- **It answers a transaction with the word of its node.** It hands the
  transaction to its node over RPC and answers 202 when the node took it,
  400 with the reason of the node when it refused it (`min relay fee not
  met, 2260 < 4520` from Bitcoin Core, `min relay fee not met (code 66)`
  from Bitcoin Cash Node), and 200 for a transaction already in a block.
- **It goes on after its node starts again.** It reconnects by itself, and
  says that it is not healthy while its node is away. It first notices that
  the messages of its node stopped: for about a second it says that it
  owes a check of its chain and that the RPC of its node still answers. A
  request of its health makes it ask its node, and the next one says that
  the RPC does not answer. The tests wait for that word (`waitForNodeLost`)
  before they ask `hw`.
- **It needs a Valkey that evicts.** It refuses to start on one that never
  evicts a key: the Valkey of the tests has `--maxmemory-policy volatile-lru`.

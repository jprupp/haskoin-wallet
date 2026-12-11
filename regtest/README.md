# The regtest chains of haskoin-wallet

The tests of `Haskoin.Wallet.Regtest` run the `hw` of the build against real
nodes and real haskoin-store servers, on regtest chains of Bitcoin and
Bitcoin Cash. Nothing in them touches a real network. This folder holds
one file, [`images`](images): the images the tests run, pinned by digest.

| Container | Image | What it is |
|---|---|---|
| `node-btc` | `bitcoin-core` 32.1 | the node of `btcreg` |
| `node-bch` | `bitcoin-cash-node` 29.2.0 | the node of `bchreg` |
| `store-btc`, `store-bch` | `store-btcreg`, `store-bchreg` | haskoin-store 3, one for each chain, reading its node over RPC |
| `valkey` | `valkey` 9.2.0 | the Redis of both stores |

All five images are published ones, and no image is built here. The nodes
and Valkey are the test images of haskoin-store, as its
`containers/test-images` lists them. The stores are the regtest pod images
of haskoin-store 3 (`ghcr.io/jprupp/haskoin-pod-btcreg` and
`haskoin-pod-bchreg`), which hold its `haskoin-store` program.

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
`stack test` runs these tests too, with all the other tests. The first run
on a computer pulls the five images, some hundreds of megabytes. Later runs
find them.

Each spec runs one Podman pod, which starts with Valkey alone; the first
test starts the nodes and the stores, and every test starts from two empty
chains. The pod is run by
[podman-test](https://github.com/jprupp/podman-test), as the integration
tests of haskoin-store run theirs. It pulls the images by digest, starts the
containers, gives the ports of the nodes and of the stores ports of the
computer, and removes the pod when the tests of the spec end. Each store has
an address of its own, which the tests give `hw` with `host-btcreg` and
`host-bchreg` of its configuration.

The tests are skipped, each marked pending with the reason, when:

- podman is missing, or cannot run a container here;
- `HW_NO_REGTEST` or `PODMAN_TEST_SKIP` is set.

When podman runs containers and the pod does not start, or Valkey does not
answer within two minutes, each test of the spec fails with the reason: a
run that left them pending would pass without them.

| Variable | What it sets |
|---|---|
| `HW_NO_REGTEST` | When it is set to any value but `0`, the regtest tests are skipped |
| `PODMAN_TEST_SKIP` | When it is set to any value, every test that uses podman-test is skipped, in this package and in the others |
| `PODMAN_TEST_PODMAN` | The podman that the tests run, instead of the first one on the `PATH` |

A test run that is interrupted may leave its pod behind. The pods carry the
label `podman-test.run`, and the next run removes the pods whose test
process is gone. To list them, and to remove them by hand:

```console
podman pod ps --filter label=podman-test.run
podman pod rm --force $(podman pod ps --quiet --filter label=podman-test.run)
```

The second command also removes the pods of a test run that is still going,
in this package or in another one that uses podman-test.

## Change an image

Each line of `images` gives a name, a tag, the reference the tests pull (by
digest alone, so that every machine runs the same image) and the content ID
of the image: the SHA-256 of its configuration as `skopeo inspect --config`
gives it, with its keys sorted. The tests read the file when they are
compiled. To move to another image, put its digest and content ID in its
line:

```console
skopeo inspect --no-creds --format '{{.Digest}}' docker://ghcr.io/jprupp/haskoin-pod-btcreg:TAG
skopeo inspect --no-creds --config docker://ghcr.io/jprupp/haskoin-pod-btcreg@DIGEST | jq -S -c . | sha256sum
```

## How the tests drive the chains

Everything a test changes, it changes with Podman and with the programs'
own commands. No script runs in a container. The helpers are in
`test/Haskoin/Wallet/RegtestUtils.hs`.

| To | The helpers do |
|---|---|
| start from empty chains | for each chain that may have changed since it started (`startAgain`): remove its node and its store, delete its keys `hs3:NET:*` in Valkey with `valkey-cli`, delete their folders, and run them again |
| stop or start a store | `podman stop` and `podman start` of its container |
| start a node or a store with other options | run a new container of the same image in its place |
| make a node forget its mempool | stop it, delete its `mempool.dat`, start it again |
| set the clock | `-mocktime` at start, then `setmocktime` before each block |
| mine | `generatetoaddress` over the RPC of the node |
| wait for the store | `waitSynced` (below) |

The containers share one folder of the computer, mounted at `/podman-test`:
the data of the nodes and the stores, and the sockets of Valkey and of
ZeroMQ. The nodes and the stores run as root of their containers, which is
the user of the tests on the computer, so that a store reads the block files
of its node and the tests can delete them.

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
  says it is healthy, and says that its mempool is synced and primed. `hw`
  refuses a store whose mempool is still loading. `mine` waits by itself.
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
  the tests is in 2026. `-maxtipage` of some sixty years keeps the node from
  saying that it is still loading the chain, which a store waits out.
- **The store never calls itself unhealthy for a quiet chain here.** A
  haskoin-store fails its health check when the last block is older than
  its `--block-timeout`. The stores here run with a hundred years, and a
  test of that failure starts a store with one second.
- **Mine 50 blocks at most between two waits.** `mineTo` waits for the
  store after each 50 blocks, as a store that moved far at once may take a
  moment more to say that its mempool is synced.

## What haskoin-store 3 does that a test must know

- **It reads everything from its node, over RPC and ZeroMQ.** It has no
  peers. Its mempool is a copy of the mempool of its node, so a transaction
  the node drops is gone from the store too. There is nothing to refill.
- **It answers a transaction with the word of its node.** It hands the
  transaction to its node over RPC and answers 202 when the node took it,
  400 with the reason of the node when it refused it (`min relay fee not
  met, 2260 < 4520` from Bitcoin Core, `min relay fee not met (code 66)`
  from Bitcoin Cash Node), and 200 for a transaction already in a block.
- **It goes on after its node starts again.** It reconnects by itself, and
  says that it is not healthy while the RPC of its node does not answer.
  The tests wait for that word (`waitForNodeLost`) before they ask `hw`.
- **A store that is stopped drops the connections to its port.** Its port
  belongs to the pod, which stays. So `hw` finds the connection lost, or
  closed without an answer, and not refused.

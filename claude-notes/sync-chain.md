# The chain of the server at a sync

What `sync` keeps of the chain of its last sync, the server it refuses for
being on another chain, and `sync --new-chain`.

## The rule

- A pool keeps two blocks in one row (`Database/BestBlock.hs`): the block the
  sync reached, and its settled block, 100 below (`settledHeightBelow`).
  `chainSeen` of `Sync.hs` is the pure check, and `seenChain` asks the store
  about every height in one question (`storeBlocksAtHeights`).
- `SyncMode` replaces the flag of a full sync. `NewChain` is a full sync that
  skips the refusal. `Full` refuses as `Incremental` does.
- The last question of the sync of a pool is whether the main chain still
  holds the block it began with (`refuseChangedChain`). If not, the sync is
  undone, `servernotready`. A new question to the store goes before it. It
  asks `plainStore`: no step of the status line, no event of `--events`.
- The unconfirmed transactions can change between two answers too. The pure
  checks: `returnedAsListed` and `coinsAsListed` (the listings against the
  transactions and the coins), `coinsUnspent` (no coin that a live unconfirmed
  transaction spends). `agreedAnswers` refuses, `servernotready`, after it
  asked `refuseChangedChain`, which gives its own sentence first.
- A new transaction must have all its addresses of the pool among those the
  sync looks at, and none that the scan found unused (`missedAddresses`): else
  it came after the scan or the balances. A transaction that the pool had is
  left out: it can be fetched again for one address (`transactionsToFetch`).
- A listing or the coins of an address that do not match its balance, or such
  a missed address: `refuseChangedBalances` asks for that balance again.
  Another answer is a change during the sync, refused as above. The same
  answer is a store that does not add up, or a pool that an earlier build
  left without a transaction: a wrong count keeps its own sentence, with no
  reason, and the rest refuses nothing (the pool goes by the coins).
- Nothing a pool keeps as confirmed is above the block it reached. The history
  and the coins are read through `storeAsOf best`, which gives a later block
  as the mempool, and `balancesFromCoins` splits the balances the same way. A
  new read that enters either goes through it.
- What asks where a transaction stands now (`resumeDropped`, `syncPending`)
  takes the store without it: a rival in a later block is confirmed.
- `chainMoved` is true too when the store is below the block of the last sync,
  though it still has that block (two stores at one address).
- A chain of 100 blocks or fewer has its first block as settled block, which
  every chain of the network shares: no refusal comes from it.

## A stale block

- The row has `stale`: a later sync of another pool of the network did not
  find the reached block in the main chain of its store. `report` and
  `activity` refuse on it (`pdf-reports.md`); `sync` prints nothing of it.
- The confirmations of a pool, in `txs`, `coins`, `--min-conf`, the maturity
  of a mined coin and `exportwallet`, are counted up to `confirmationsHeight`
  (`Database/BestBlock.hs`), never `bestHeight`: a stale pool stops at its own
  block, or at a lower best block. Through hw: `portfolio1LeftOut`, then `portfolio1Stale`.
- A payment from a stale pool asks first (`behindTheChain`,
  `Commands/Payment.hs`), by `staleHeight`, which reads nothing of a pool that
  is not stale. `portfolios --json` has `stale` beside `lastsync`: both come
  from `LastSync` (`lastSyncPairs`). By hand: `portfolio1StaleActive`.
- Each sync writes it for every other pool of the network, both ways
  (`markOthers`), from `staleElsewhere` of `chainSeen`, in the savepoint of
  the sync. A block above the best block of the sync is stale, whatever the
  store has at its height by then (`vouchedFor`). A pool's own sync clears its
  own (`updateSyncedBlock`).
- The heights of the other pools go in the one question of `seenChain`. The
  web store sends them a hundred at a time (`batched`): Store 4 refuses more
  than 5000 heights in one request (`maxFullItemCount`).

## Tests

- A store of `TestUtils.hs` has `deepBlock` at every height below the blocks
  it lists. For another chain, list another block at the height of the best
  block less 100. For a server that is behind, lower `fakeBest`.
- A stale pool by hand: `poolStale` (`TestUtils.hs`). A sync of a second
  pool asks about one more height: a spec that pins the heights asked changes.
- A chain that changes during a sync: `changingChain` (`TestUtils.hs`) goes
  from one store to another at a question. The best block of a fake store must
  be among its `fakeBlocks`, or the last question fails the sync.
- A block that comes during a sync: `whenAskedForBalances (writeIORef chain
  later) (chainStore chain time)` in `SyncSpec`. Through hw: `laterBlockSpec`
  of `Workflow/LastSyncSpec.hs`.
- A payment made after the scan: count the questions about balances (the scan
  asks four for `account`, the balances come fifth).
- A payment replaced or dropped during a sync: the same with
  `whenAskedForListings`, `whenAskedForTransactions` or `whenAskedForCoins`.
  Through hw: `withChainActingAtTransactions`.
- The `Chain` of `HwTestUtils.hs` names a block by its height alone: it can be
  shorter, never another chain at the same height. Shorten it during a sync
  with `withChainAskedForBalancesLater`.
- A regtest that calls `startAgain` under a wallet that synced: `sync` then
  refuses the chain. Follow it with `sync --network NET --new-chain`, as
  `Regtest/ReorgSpec.hs` does.

## The message

- A failure of a network in `sync` and `recover` is wrapped by `wrappedAfter`
  of `Cli/Style.hs`, as an error is. A command it gives is on a line of its
  own, after `\n` and two spaces. In a test, `unwrapped` leaves three spaces
  before that command: check the sentence and the command line apart.

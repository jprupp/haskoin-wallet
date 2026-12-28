# The address gap

The gap of BIP44: how many unused addresses `receive` gives out, and how far
the scan of `sync` and `recover` looks for used addresses.

## The rule

- The gap is counted from the last used address of a chain, never from the
  last address the chain has. `afterLastUsed` of `Database/Address.hs` is the
  one place that says where: `checkGap`, `withinScanLimit` and `watchGap` of
  `Sync.hs` read it.
- The scan is `usedChainAddresses` of `Sync.hs`. It asks about every address
  the chain has from the last used one (`ChainState`), then the gap past the
  last used address found, each address once. A chain of a seed with no
  account, as `recover` scans, is `newChain`.
- The refusal of `receive` (`gapReached`) names the paths of the gap after
  the last used address, not the last rows of the chain: a file or a server
  can make hw generate further. A test of it writes the two paths out.
- What a recovery would miss of a transaction not sent yet: `beyondGap` of
  `Database/PastGap.hs` walks a chain as the scan does. See "A transaction
  that is not sent yet" in `claude-notes/transaction-view.md`.

## Tests

- A change of what the scan asks moves pinned values of `SyncSpec.hs`: the
  requests ("Scanning a chain", "Watching the gap", the funds at other
  paths), the `LookingForAddresses` counts of "The steps a sync tells", and
  the "as far as N" of the question of a store that reports every address.
- That N is the used addresses found past the ones the chain has: 1002 for a
  gap of 3 on a new chain, 1001 when the account has one address, 1019 for
  the gap of 20 and one address.
- The test wallet has ten written-out addresses for each chain, so the scan
  tests set `configGap = 3`. `account` has the receiving address 0, never
  paid: the gap still counts from the start of the chain.

## The question of the limit

- A change of its words: the lines before "Keep looking?" are `scanNotice`,
  the question `scanQuestionWords`, and the error after a no `stoppedAt`, all
  of `Sync.hs`. `sync --events` gives the same words (`scanLimitQuestion`). The
  sync after `send` asks it too (`syncAfterSending`), once the transaction is
  sent: no sentence may tell the user to run the command again.

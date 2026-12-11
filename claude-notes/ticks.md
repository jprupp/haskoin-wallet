# Bitcoin Cash with one-minute blocks (ticks)

What counts blocks and what counts ticks, and how the wallet knows where its
chain switched. `docs/coins.md` has the user's side.

## The rule

- A tick is a second of target block time: 600 per block before the switch,
  60 after (BCH only, `Network.fasterBlocksTime`). `Wallet/Ticks.hs` holds
  the arithmetic (`confirmationsFor`, `maturityConfirmations`,
  `lockTimeValue`); `blockTicks` and `fasterBlocksHeight` are haskoin-core's.
- The switch is a `Maybe BlockHeight`, never a default: `Nothing` is "not
  switched at the last sync", always on BTC. It is stored with the best
  block (`bestSwitch` column, `BestBlock.blockSwitch`); `chainSwitch` in
  `Sync.hs` reuses it below the settled block, else `switchHeight` asks the
  store (a binary search, about 20 requests, once). The sweep reuses the
  kept one the same way. The fee rates never search: `latestIntervals`
  tells each latest block's interval from the latest blocks' own times.
- Ticks, not blocks: coinbase maturity (60,000 ticks, per coin:
  `coinMaturity` in `Database/Coin.hs`), the lock time of a new transaction
  (`lockTimeValue`), the fee-rate window (`hourOfBlocks`), BIP 329 `settled`.
  Blocks stay: `settledDepth` (100), user confirmation counts, staleness.

## Tests

- No regtest reaches the switch: BCHN 29.2.0 has no one-minute activation
  setting. Set the switch by hand: `updateBest ... (Just h)`,
  `spendingSwitch`, or a fake chain (`chainStore` in `TicksSpec.hs`).

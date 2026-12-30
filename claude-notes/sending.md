# Sending a transaction

Handing a transaction to the store (send, sendall, sweep, broadcast, the
resending of sync), what a failure leaves, and the sync after a sending.
Building the payment: `payments.md`. A file: `transaction-files.md`.

## A transaction handed to the store

- A transaction the store took is sent from then: `sendPending`
  (`Database/PendingTx.hs`) marks it and saves, then waits for the store to
  list it (`listingOf` in `Store.hs`, ten seconds). `NotListed` of `Listing`
  is data down there, and a failure in `sendTxRead` alone. `syncPending` too.
- A transaction goes on a connection of its own (`sendingClient`, `Store.hs`):
  a store closes an idle connection after 30 s, and a request on one hw kept
  gets no answer, as a lost answer does. warpy sends a question (always a
  `GET`) again by itself, never a `POST`. Test server: `withServerClosingIdle`.
- A request that went with no readable answer is sent too: `publishFailure`
  (`Store.hs`) sorts each failure of the client into the three cases of
  `PublishFailure`, and `handOver` turns `MaybePublished` into `MaybeTaken`.
  A server error of the store is one: its node may have the transaction.
- haskoin-store answers 202 to a transaction a node took by RPC and to one
  it only handed to peers (`Web.hs` of the store): hw cannot tell which.
- In a unit test, the fake store of `TestUtils.hs` takes a transaction and
  never lists it, without a pause: sent and `NotListed`, then
  `syncResNotListed`. `takingPublished` lists what it took. For the `hw` of
  the build: `withChainNotListing` (`HwTestUtils.hs`), ten seconds a test.
- A fake store that fails to publish: `failingToPublish` and
  `maybePublishing` (`TestUtils.hs`). `withChainNotPublishing` answers 400
  for `NotPublished`, 429 for `PublishFailed`, 500 for `MaybePublished`.
- What a command that ends during the wait leaves: `endingAtListing`
  (`Database/PendingTxSpec.hs`) undoes the unsaved work at the listing.
- What a failed sending says the wallet keeps: `whatIsLeft` and
  `mayStillConfirm` of `sendTxRead`, glued by `followedBy` (`Store.hs`), which starts a new
  line after a failure that ends with a command line (`\n  hw ...`). `BeforeSending` (`Database/PendingTx.hs`)
  returns what a failure after the agreement adds; `Agreement` says who agreed.

## A payment sent, and the sync that follows

- `sendTxRead` in `Commands/Send.hs` ends every sending (send, sendall, sweep,
  broadcast) with `syncAfterSending`. It syncs `touchedPools` of
  `Database/Coin.hs`, and its failure is data (`SyncAfter` in `Sync.hs`),
  never an error. The answers: `ResponseSentPending`, `ResponseSentTx`.
- When that sync failed for the pool that paid, which syncs first, the payment
  stays pending, with `pendingTxOnline`, until a sync finds it. The wallet then
  lists the coins it spent and not its change: `sentHolds` (`PendingTx.hs`), and
  `notSpendableNow` (`Coin.hs`) for their total. A store that fails only in the
  next pool, one it pays, leaves the payment in `txs` of the payer. Any other
  failure there (a no to a scan) undoes the sync of the payer too: `syncEach`.
- A payment that a sync saw and that the store stops listing: `resumeDropped`
  (`Sync.hs`) makes it pending again through `pendingAgain`, from the raw
  transaction its summary keeps (`rawToKeep`, `DBTxInfo.rawTx`), and deletes
  the summary. One received, confirmed or replaced is marked dead.

## Tests

- The rules that every command which signs or sends keeps, each tested over
  every path: the header of `Workflow/SendingRulesSpec.hs`. A new path (a
  command, a way in) is one new row of a table there. The usual fault is a
  rule that one path keeps and its sibling does not.
- A sending that fails with no ten-second wait: `withChainAwayOnceItTook`
  (`HwTestUtils.hs`), whose store took the transaction; `withChainLosingAnswer`
  lists it after. A command stopped in the middle: `hwInterruptedOnce` with
  `withChainAskedToTake` or `withChainAskedToList`.
- A test of a payment sent and still pending needs that sync to fail:
  `withChainAwayAfterSending` of `HwTestUtils.hs` in a workflow test,
  `payUnseen` of `RegtestUtils.hs` on a live chain. With `withChain`, the
  payment is in the history: `latestTx` of `Workflow/TestUtils.hs` reads it.

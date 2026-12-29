# The server of each network

The keys `host-NET` of `config.toml`, a network without a server, what
`sync` and `recover` do with a server that fails its first question, and the
tests of all this. The memory `host-per-network` has the decisions.

## Where things are

- The address of a network is `networkHost cfg net` (`Config.hs`): `Nothing`
  for `offline`, `none` and a missing key, the address of the indexer for
  `local` (`indexerAddress`). `networkServer` keeps the word: `LocalIndexer`
  or `ServerAt`. The key shows or hides the network too
  (`claude-notes/hidden-networks.md`). `publicHost` is what the setup
  (`askChoices`) and the commented lines of `newConfigFile` propose.
- `webStores` (`Store.hs`) gives the `Stores` of a run: `storeOn stores net` is
  the store of a network. A network without a server gets a store that
  fails every question with `noServer`, so a command on one network needs no
  check of its own. `servedNetworks` sorts networks into up, down and none.
- The health question of `webStore` checks the network of the store, then
  `storeRefusal` (`Store.hs`): a store not well, whose mempool check hw cannot
  read, or whose mempool is not synced. A store of `webStores` asks it before its first answer and once
  in a run (`checkedOnce`): a new command needs no check of its own. Call
  `checkHealth` only where the moment matters, as before a mnemonic.
- A message names the address as the file has it, with its path: `The store
  at http://localhost:3000/btc/`. No quotes: `hostOfText`, the one reader of
  an address the user gives, refuses a space, a control character, a user
  and a password (`holdsUser`), so no address breaks a message.
- hw follows no redirect because it gives warpy no `recovery`; a test of
  `StoreSpec` fails if one is set.
- Calls go through `Haskoin.Store.Api.Client` of haskoin-client, on warpy: one
  client per network and address (`Connections`). `callFailure` puts warpy's
  `Failure` in words; warpy passes the HTTP library's names, as
  "NoResponseDataReceived" (`unansweredReason`), with the values of the
  failure after the name: bytes of the server for some. hw keeps the name
  alone, and an answer that breaks HTTP is one it could not read
  (`unansweredStore`). `answerLimit` (64 MiB) is the
  `maxAnswer` of the client: warpy's own bound is 512 MiB. Only `sync` asks
  again, in halves, a batch of transactions whose answer passes it, and stores
  each half first (`TxsTooLarge`, `storeFetched`). Other callers take
  `transactionsOf`; no other question halves.
- A list endpoint answers a `Stream` (warpy's `Warpy.Stream`): `webStore` reads
  it whole with `callList` (`storeStrict`), a single value with `call`.
- A failing check is told from its data (`failingReasons`), in the store's
  text only for a kind hw does not know. A check haskoin-client cannot read
  is an `OtherDetail` with the name of its kind: no reader fails.
- `mempoolLoading` refuses a mempool check that is not `primed`, `restoring`
  or `dirty`, and takes one that is only not `synced` (one refused
  transaction keeps it so until the next block).
- On Store 4, `restoring`, `rebuilding` and `generation` are up to one second old
  (`healthNewsAge`). A sync that found a live transaction gone (`stillGone`,
  `Sync.hs`) reads it again through `readSteadily` (`Store.hs`): report, pause,
  reading, pause, report (`storeHealthAgain`, `storeNewsPause`). It refuses when
  a report fails, when the two generations differ, or when the transaction is
  back. A failure undoes the sync of the pool, as any store failure.
- `generation` (the `fleet` check) changes when the shared mempool of the
  Stores may have lost transactions. A fleet check without it is refused
  (`mempoolGeneration`), also that of a new Store whose mempool never held a
  transaction: a regtest that starts a chain again sends one first
  (`startedAgainAndUsed`, `ReorgSpec.hs`); a report without a fleet check, as the indexer's, passes.
- A new `Store` record sets `storeHealthAgain` and `storeNewsPause` too. `webStore`
  reads every report with one action. A wrapper of `storeHealth`
  (`notingFailures`, `tellingStore`) wraps `storeHealthAgain` the same way, or a
  later check that fails stops the whole command instead of its network.
- The haskoin-core pin is the one of the haskoin-store commit of the
  regtests (`storeCommit`, `RegtestPrograms.hs`; its `flake.lock` names it) and
  of haskoin-indexer, or a commit with the same library: move them together,
  with haskoin-client and bytewise (`stack.yaml` has the list). A new store
  commit may rename the flake packages of the nodes (`cachedProgram`).
- `max-age` of the blocks check is `Maybe Word64`: `Nothing` (`-1` in the
  JSON) is no limit, the default of a regtest store since haskoin-store
  cc09fef9. The regtest stores get `--block-timeout` only in the test of it.
- A server that cannot be reached is not asked again for its other networks.
  "The same server" is `sameServer` (`Config.hs`): scheme, name and port as
  http-client's `parseRequest` reads them, the reader warpy uses. The server
  of one network is asked about addresses of another only where
  `mayLearnAddressesOf` holds: `recoverForeignKinds` (`Sync.hs`) for bch.

## Tests

- Two servers, btc at one and bch at another: `withChainOnTwoServers`
  (`HwTestUtils.hs`), which gives the addresses the server of bch was asked.
- A test home (`useStore`) names `URL/NET/` for each network. The fake store
  has each network under its name, and names it in its health answer. For the
  other networks, `withChainServing` writes `offline`, `withChainMissing`
  answers 404, and `withChainDownOn` answers 502.
- `newConfig` (`TestUtils.hs`) shows btc and bch offline: no server. A
  message that names the store then reads "The store at none": give the
  network a server with `withNetworkHost`, or take `storesAt`.
- Regtest: `withHomeOn` names the store of the test for btcreg and bchreg,
  each its own URL, and `none` for the six others. `storeOf chains chain` is the address
  that a message names.
- A test of one question against `withServerAnswering` takes
  `uncheckedWebStores`: with `webStores`, the one text is read as a health
  answer first. `misnameStore` gives a home a store that fails the check.
- A sending that no sync saw (`withChainAwayAfterSending`, `payUnseen`): the
  server fails the first question about the best block after a transaction
  (`awayOnce`), since the sync after a sending asks no health again.
- A health answer of your own: `withServerAnswering` with its JSON, which
  answers every question (`StoreSpec`, `Workflow/CommandLineSpec`). The fake
  store answers `wellReport`, with a mempool and a fleet check. `waitSynced` of
  `RegtestUtils.hs` waits for a loading mempool too.
- A store whose health changes between two checks of one command:
  `withChainSaying` (`HwTestUtils.hs`) takes the reports of the next checks and
  gives the time of each check, and of each other answer (`answersAt`).
  `restoringReport`, `rebuildingReport`: `TestUtils.hs`.
- An `hw` whose sync finds a transaction gone waits a little over two seconds
  (`readSteadily`), in a test too, once for each pool, most in the `BumpFee` and
  `Payment` specs. A store built by `toStore` or
  `chainStore` and given to `sync` in the test process does not wait.

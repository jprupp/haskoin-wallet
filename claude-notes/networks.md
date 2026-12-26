# Networks in types, and JSON

The network of an address, a transaction, a PSBT or an answer of the store is
in its type (`Address n`, `Tx n`, `Store.Unspent n`), as haskoin-core has it.
What to write for a function, a type or an answer that holds one, and the JSON
of hw. The header of `Network.hs` says why. The bytes of a row: `database.md`.

## Which type to take

- A type that holds an address, a transaction or a value of the store takes
  `n` (`TxInfo n`, `Pool n`, `Store n`). One that only names a network holds an
  `AnyNetwork`: the configuration, an option, `Place`, `AccountRef`.
- A function that takes or gives a typed value: `(HwNetwork n) => Network n ->
  ...`, the one constraint of hw. Leave the `Network n` out when another
  argument or the result fixes `n` and the body does not read the record.
- A function that only reads the record (name, chain, coin type, prefixes):
  `(NetworkRecord net) => net -> ...`, which takes a `Network n` and an
  `AnyNetwork`. A new field read on an `AnyNetwork` needs its `HasField`
  instance and a line of the class, both in `Network.hs`.
- A value of a network known only as hw runs is an `On f` (`On Pool`, `On
  PendingTx`), and a list over several networks is `[On f]`. With its
  portfolio too: `On (Placed f)`, `placedAt` (`Database/Portfolio.hs`).
- Two values of one network go in one record under one `On`, as `Prepared n`
  and `Swept n` of `Cli/Response.hs`, never in two `On`. `Response` itself has no
  existential constructor: its `Eq` could not be derived.

## Opening a network

- A command opens it once, at its top: `AnyNetwork net <- ...`, `On net x <- ...`
  or `withAnyNetwork`. The pattern works in a `do`, a lambda, a `case` and a
  list comprehension, never in a `let` or a `where`.
- Two networks that must be one: `sameNetwork a b`, and a match on `Just Refl`.
  `Nothing` is a refusal of hw, never an `error`: a file or a row can cause it.
  To compare names only: `AnyNetwork a == b`.
- An argument that must work on every network is of rank 2 (`RankNTypes`):
  `forall n. (HwNetwork n) => ...`, as `Stores` (`Store.hs`) and `BeforeSending`.
- What exists on Bitcoin alone (`pubKeyWitnessAddr`, `xPubWitnessAddr`):
  `onChain (Proxy @n) there elsewhere` of haskoin-core, as `keyAddress` of
  `Keys.hs`. With a SegWit address at hand, a match on its constructor is enough.
- The same transaction on another network: `txOnNetwork` (`Tx/SignData.hs`),
  which may refuse, never a copy of the fields: `claude-notes/transaction-files.md`.
- `SomeNetwork` of haskoin-core may be `bchchip`: turn it into an `AnyNetwork`
  by its name (`networkNamed`) where a library gives one.

## Errors of the compiler

- A match on `Refl` or on a SegWit constructor needs `GADTs`, which stops the
  generalization of local functions: give a signature to one used at two
  types. One that names the outer `n` needs `ScopedTypeVariables` and `forall n.`.
- "No instance for HasField "get" Satoshi": import `Satoshi (..)`. An amount, a
  `LockTime` and a `Sequence` are read with `.get`. hw counts in its own number
  types: never add with the `<>` of `Satoshi`, which wraps around.
- An ambiguous type at `getRawTx` or `lookupRawTx`: only their result names the
  network. Take a `Network n` in the caller, as `isCoinbaseTx` does.
- `Haskoin` exports `network`, `networkOf`, `onChain` and `Key`, and
  `Data.Bytewise.Json` exports `value`, `text`, `word`, `pairs`: import the
  second by a list, and hide or rename where a name of hw shadows.

## JSON

- JSON is `Data.Bytewise.Json`, with the names of aeson. Its instances are plain:
  `(HwNetwork n) => ToJSON (T n)`. An answer reads its network first, then the
  values on it (`placedTx`, `Cli/Response.hs`).
- `encodeJsonPretty` (`Util.hs`) is hw's own printer: scripts read its bytes.
  Keys sort by character code, 0.04 is `4.0e-2`, and a whole number above
  10^19 has an exponent, which bytewise alone would not write. `UtilSpec` pins it.
- A line of BIP 329 keeps the order of its fields (`Json.pairs`,
  `WalletFile/Bip329.hs`): build no `object` there, which sorts them.
- A transaction of an answer is written by `txInfoPairs` (`Database/TxInfo.hs`)
  alone, and its row by `summaryPairs` (`Tx/Summary.hs`). A key that a view
  adds to an address of `myoutputs`, as `change` (`changePairs`), goes through
  `summaryPairsWith`, never into the row. Tests: `ownOutputsIn` (`TestUtils.hs`).

## Tests

- `TestUtils.hs`: `valueOn btc` takes the value out of an `On`, and stops the
  test when it is on another network. `atMainPlace`, `onBtc` and
  `preparedAtMainPlace` build what an answer holds.
- The `Stores` of a test: `storesOf net fake`, `btcStores`, `sameStores`,
  `storeAmong` for two networks with two stores.
- A fixture of Bitcoin on Bitcoin Cash: `keyHashOn` (a P2PKH address, else the
  test stops), `retypedTx`, `summaryOn`, `infoOn`.

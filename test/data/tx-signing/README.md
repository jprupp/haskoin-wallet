# Transaction signing test vectors

Test vectors for `signtx` (`signWalletTx` in `Haskoin.Wallet.Tx.Signing`). They
are loaded by `test/Haskoin/Wallet/Tx/SigningSpec.hs`. Every `.json` file in this
directory is tested, so new vectors can be added without changing the test code.
Sweep vectors, signed with external keys, are in [../tx-sweep](../tx-sweep/README.md)
in the same format.

## Files

| File | Origin |
| --- | --- |
| `trezor.json` | Trezor firmware device tests: Bitcoin, Testnet and Bitcoin Cash transactions signed by a Trezor, which hw must reproduce byte for byte |
| `external.json` | A Ledger device test: a P2PKH transaction signed by a Ledger, which hw must reproduce byte for byte |
| `hw-regression.json` | Produced by hw itself (regression vectors) |
| `edge-cases.json` | Transactions that hw must refuse to sign, with the exact error |

External vectors were extracted from the upstream sources at the commits given
in each `sourceUrl`. All signed transactions were independently verified with
the pure-Python script in [tools/](tools/README.md).

The vectors taken from other projects stay under the licenses of those
projects. The [MIT license](../../../LICENSE) of hw does not cover them. The
device tests of the Trezor firmware are under the GPL version 3, and the tests
of the Ledger Bitcoin app under the Apache License 2.0. The `source` and
`sourceUrl` of a vector say where it came from.

## Format

Each file is a JSON object with a `description` and a list of `vectors`:

| Field | Description |
| --- | --- |
| `name` | Unique name, prefixed by the origin |
| `network` | haskoin network name: `btc`, `btctest`, `bch`, `bchtest3` |
| `account` | The wallet account: `{"mnemonic", "passphrase", "account", "type"}` (passphrase optional, type `bip44` unless given). Its key `m/44'/coin'/account'`, or `m/84'/coin'/account'` for a `bip84` account, signs the transaction, or only identifies the wallet's own inputs and outputs when `sweepKeys` is given |
| `sweepKeys` | Only in `../tx-sweep`. Private keys of a sweep transaction, in the key format of the message signing vectors (`wif`, `secretHex`, or `mnemonic` with `path`). The transaction is then signed like `signsweep` does |
| `txSignData` | The transaction to sign, in hw's own TxSignData format: unsigned `tx` (hex), the previous transactions `txinputs` (hex), the `inputpaths` and `outputpaths` of the wallet's own inputs and outputs, relative to the account (`/chain/index`), and optionally the `feerate` the transaction was built for, in satoshis per byte. From that rate, hw reports the change that was too small for an output, which the fee includes. A path is written without the type of its account, as the tools of the vectors read it. hw itself writes the type of the account with each path, and reads no path without it. A vector has one account, so the tests give each of its paths the `type` of that account before hw reads the signing data (`signDataOf` in `test/Haskoin/Wallet/TxVectors.hs`) |
| `signed` | What hw must produce: the signed `tx` (hex), its `txid`, and `txInfo`, the `type` (`outgoing`, `incoming` or `internal`), `amount`, `fee`, `size` (of the signed transaction, in virtual bytes) and `feeByte` reported with it (the fee over the size, cut to one decimal: `44.2`, and `10` for a whole rate) |
| `expect` | `match` (default): hw must produce `signed`. `error`: hw must refuse to sign with the message in `error`. A vector with both `expect: error` and `signed` documents a known bug: the comment says what to do once it is fixed |
| `source`, `sourceUrl`, `comment` | Provenance and explanations |

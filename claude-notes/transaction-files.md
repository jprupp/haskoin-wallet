# Transaction files

Reading, signing and sending a transaction file (`show FILE`, `signtx
--input`, `broadcast --input`, `importtx`): its network and its portfolio.

## Reading a file

- `readTxFileIn` and `txFileOfBytes` in `Commands/TxFile.hs`, then `psbtTxFile`
  in `Tx/PsbtFile.hs`, whose header says what a file holds. A transaction alone,
  in hexadecimal, is read only when the wallet holds it as pending.
- A file `hw` wrote names its network, in a field of its own. A file of another
  wallet names none. `fileNetwork` in `Commands/TxFile.hs` puts the file and
  `--network` together, and refuses when they differ.
- The network the signatures of a PSBT are finalized on (the end of
  `psbtFileOn`): that of the file, else that of the pool its derivation
  records name, else the network of the command, if it reads the PSBT.
- A file is read on the first network that reads its bytes (`txFileOfBytes`),
  then copied to its own: `signDataOnNetwork`, `txFileOnNetwork`,
  `psbtOnNetwork`. Each goes through the reader of haskoin-core and may refuse
  (a witness on bch). A search over the pools skips such a network.

- Bitcoin Cash Node (29.2.0, as Bitcoin ABC) reads no PSBT that hw writes: its input key
  0x00 holds the output spent, where BIP 174 has the whole transaction. For a
  node, `exporttx --raw` (`writeRawTx` in `Commands/TxFile.hs`) writes the
  signed transaction alone.

## The portfolio of a file

- `transactionPool` in `Database/PendingTx.hs` finds it, for show, signtx
  and broadcast (`sendSigned`). Its Haddock has the rules: the portfolio that
  pays first, the active one among several, the test networks.
- Its refusals: a hidden network, several portfolios, "The transaction
  involves an account of another network" (a portfolio on another network
  than the one named), an output past the index 1000000 of a chain
  (`checkOutputReach` in `Tx/Signing.hs`: a fixed limit, which reads no
  database, the same for the signers and for `checkedForPool`).
- `importtx` generates the addresses its file pays, with a limit of its own:
  see "The change address" in `claude-notes/payments.md`.
- No portfolio: the transaction is from outside the wallet
  (`parseOutsideTxSignData` in `Tx/Signing.hs`, type `TxExternal`), on the
  network named, or else on the default network.

## Importing and signing a file

- `importedTx` in `Database/PendingTx.hs` says what an import did (`Imported`).
  The version held, or the unsigned file of a transaction held signed, is
  `HeldAlready`, and no error. `sendSigned` counts on it: a file that
  `signsweep --output` wrote has the fingerprint of the pool, the data held none.
- `transactionToSign` in `Commands/Signing.hs` reads what signtx and signsweep
  sign. `refuseForMnemonic` and `refuseForPrivateKeys` then refuse the wrong
  signer, and only then `signedFileOf` asks about the `--input` file. A new
  refusal goes before that question and before the secret.
- A refusal that needs no key: `checkBeforeSigning` in `Tx/Signing.hs` (no
  fee, a signed input that fails `inputChecks`). `signWalletTx` and
  `cmdSignSweep` call it after the wrong-signer refusals, not
  `transactionToSign`: with no pool the network may be a guess.
- A pending transaction sent or in conflict, by its hash or its file:
  `refuseBeyondSigning` in `transactionToSign`.
- A reason no pool can read (coin spent twice, negative fee, an output of no
  address): `involvement` keeps no reason of a pool that fails, so
  `transactionPool` reads a transaction of none as from outside before it
  answers `Nothing`, and refuses with that reason.
- The sighash of a signature another signer left: `inputSigHashes`. A Taproot
  witness is read by `viewTaprootWitness`, never item by item: a control
  block can be 65 bytes, as a signature.
- A signature that a file already has: haskoin-core's `finalizePsbt` refuses
  no input, and an input it leaves reads as unsigned (`psbtTxFile`). A file to
  refuse for its signatures, before the secret: `signerChecks` in
  `Tx/PsbtFile.hs`, haskoin-core's `signPsbt` with no key, in `transactionToSign`.
  It also refuses an input with empty final fields, which reads as unsigned.
- A coin no key of a sweep signs (Taproot, a SegWit script): `checkSweptCoins`
  in `Tx/Sweep.hs`, before the keys; `signCoin` gives the same sentence.
- signsweep signs a transaction only with a key for every input. One that
  spends a coin of the wallet and a coin from outside is signed outside `hw`
  first, then by signtx (`outsideUnsigned` in `Tx/Signing.hs`).

## Sending a file

- `sendTxRead` in `Commands/Send.hs`, then `sendSigned`. A transaction held as
  pending goes on the network of its pool and is marked sent. One not held
  goes through `transactionPool`. Once the store took it, `keptAsSent` imports
  one of a portfolio as sent, before the wait for the listing: the sync after
  the sending retires it. The answer is `SentOutside` when the store lists it.
- A file not held that spends the coin of a pending transaction is sent, and
  `conflictWith` (in `sendSigned`) marks that transaction conflicted. A test of
  the warning before it: `withRivalFile` in `Workflow/SigningSpec.hs`.
- "Invalid signature for input N (ADDRESS)" comes from `verifyInputs` in
  `Tx/Signing.hs`. A file signed for Bitcoin and sent on bch gets it when no
  portfolio is involved, since the two chains sign differently.

## Tests

- `Workflow/TestUtils.hs`: `writeTxFile` writes signing data as `hw` does,
  `writeOtherWalletTxFile` without the network. Both carry the keys of the
  accounts of portfolio0 on btc, so the file involves the test portfolio
  once the home has it.
- `Workflow/SigningSpec.hs`: `unsignedPayment` and `signedPayment`, a payment
  of the test wallet from the coin at `/0/0`, and `coreFile` for the files
  Bitcoin Core wrote.
- An input another signer signed: `sharedPaymentSignedWith` (P2PKH) and
  `paymentWithTaprootSignedWith` in `Workflow/SigningSpec.hs`, the second on
  `signedByTaprootKey` of `TestUtils.hs`. A script path spend:
  `scriptPathSpentWith` in `Tx/SigningSpec.hs`.
- A partial signature in a file that `hw` reads: `decodePsbt` wants the
  encoding of BIP 66 and a sighash byte that nodes accept. Bytes such as
  "a signature" serve only a test that hands the `Psbt` to the function.
- `transactionPool` alone: the tests around the local `poolFound` in
  `Database/PendingTxSpec.hs`.
- `importtx` of a payment the wallet sent: a payment shuffles its outputs, so
  its id changes from run to run. Take the id `broadcast` answers (`txidOf`),
  and compare its `shortOf`. The unsigned file of a legacy payment has another
  id than the payment sent, so it gets the "spent already" refusal.

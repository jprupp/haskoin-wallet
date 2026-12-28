# Commands

This page is part of the [manual of `hw`](README.md).

The commands marked `!` ask for a mnemonic or private keys. Run them on an
offline computer if you can. The commands marked `!!` ask for them too, and
need the server, so they run on an online computer. Their sections say how to
keep the secret offline. [`preparesweep`](sweeps.md#hw-preparesweep) has no mark, since
it asks for private keys only with `--key-file`.

| Command | What it does |
|---|---|
| **[Wallets and portfolios](wallets-and-portfolios.md#wallets-and-portfolios)** | |
| [`newportfolio`](wallets-and-portfolios.md#hw-newportfolio) `!` | Make a mnemonic and its wallet, or add a portfolio to a wallet |
| [`recover`](wallets-and-portfolios.md#hw-recover) `!!` | Find the portfolios of a mnemonic that were paid |
| [`checkmnemonic`](wallets-and-portfolios.md#hw-checkmnemonic) `!` | Check a mnemonic and passphrase against the active portfolio |
| [`mnemonicsheet`](wallets-and-portfolios.md#hw-mnemonicsheet) | Write a sheet to print, to write a mnemonic on by hand |
| [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) | Write every wallet and its labels to a file |
| [`importwallet`](wallets-and-portfolios.md#hw-importwallet) | Add the portfolios and labels of a file |
| [`portfolios`](wallets-and-portfolios.md#hw-portfolios) | Show the wallets and their portfolios: fingerprints, balances and descriptors |
| [`switch`](wallets-and-portfolios.md#hw-switch) | Make another portfolio the active one |
| [`setconfig`](wallets-and-portfolios.md#hw-setconfig) | Change the settings of `hw`, by questions or by options |
| [`showconfig`](wallets-and-portfolios.md#hw-showconfig) | Show the settings of `hw`, and the active portfolio |
| [`deleteportfolio`](wallets-and-portfolios.md#hw-deleteportfolio) | Delete a portfolio that was never used |
| [`deletewallet`](wallets-and-portfolios.md#hw-deletewallet) | Delete a wallet with all of its portfolios |
| [`sync`](wallets-and-portfolios.md#hw-sync) | Update the portfolios from the network |
| **[Addresses](addresses.md#addresses)** | |
| [`receive`](addresses.md#hw-receive) | Get a new address to receive a payment |
| [`show`](addresses.md#hw-show) | Show an address, a transaction or a coin, or a file of a transaction, of a wallet or of a database |
| [`addresses`](addresses.md#hw-addresses) | List the receiving addresses of a portfolio, or its change addresses |
| [`balances`](addresses.md#hw-balances) | List the addresses of a portfolio that hold coins |
| [`label`](addresses.md#hw-label) | Label an address, a transaction or a contact, or describe a portfolio or a wallet |
| **[Coins](coins.md#coins)** | |
| [`coins`](coins.md#hw-coins) | List the coins of a portfolio |
| [`lockcoin`](coins.md#hw-lockcoin) | Keep a coin from being spent |
| [`unlockcoin`](coins.md#hw-unlockcoin) | Unlock a coin locked with `lockcoin` |
| **[Payments](payments.md#payments)** | |
| [`fees`](payments.md#hw-fees) | Show the fee rates of recent blocks |
| [`send`](payments.md#hw-send) `!!` | Prepare, sign and send a payment in one command |
| [`sendall`](payments.md#hw-sendall) `!!` | Prepare, sign and send all the coins in one command |
| [`preparetx`](payments.md#hw-preparetx) | Prepare a payment, without signing it |
| [`preparesendall`](payments.md#hw-preparesendall) | Prepare a payment of all the coins of a portfolio |
| [`signtx`](payments.md#hw-signtx) `!` | Sign a pending transaction or a transaction file |
| [`broadcast`](payments.md#hw-broadcast) | Send a signed transaction to the network |
| [`bumpfee`](payments.md#hw-bumpfee) | Replace a stuck payment with one that pays a higher fee |
| **[Transactions](transactions.md#transactions)** | |
| [`txs`](transactions.md#hw-txs) | List the transactions of a portfolio |
| [`activity`](transactions.md#hw-activity) | Show what the portfolio received, sent and held each month |
| [`pendingtxs`](transactions.md#hw-pendingtxs) | List the pending transactions |
| [`exporttx`](transactions.md#hw-exporttx) | Write a pending transaction to a file |
| [`importtx`](transactions.md#hw-importtx) | Add a transaction file to the pending transactions |
| [`deletetx`](transactions.md#hw-deletetx) | Delete a pending transaction and free its coins |
| **[Tags](tags.md#tags)** | |
| [`tag`](tags.md#hw-tag) | Put tags on an address, a transaction or a contact, or colour or lock a tag |
| [`untag`](tags.md#hw-untag) | Take tags off an address, a transaction or a contact |
| [`tags`](tags.md#hw-tags) | List the tags, with their colours and what has them |
| [`renametag`](tags.md#hw-renametag) | Give a tag a new name, or merge it into another tag |
| [`deletetag`](tags.md#hw-deletetag) | Delete a tag from every address, transaction and contact |
| **[Address book](address-book.md#address-book)** | |
| [`newcontact`](address-book.md#hw-newcontact) | Add an address of somebody else to the address book |
| [`contacts`](address-book.md#hw-contacts) | List the contacts of the address book |
| [`deletecontact`](address-book.md#hw-deletecontact) | Delete a contact from the address book |
| **[Sweeps](sweeps.md#sweeps)** | |
| [`sweep`](sweeps.md#hw-sweep) `!!` | Prepare, sign and send a sweep in one command |
| [`preparesweep`](sweeps.md#hw-preparesweep) | Prepare a transaction that moves coins from outside the wallet |
| [`signsweep`](sweeps.md#hw-signsweep) `!` | Sign a sweep with the private keys of its coins |
| **[Messages](messages.md#messages)** | |
| [`signmsg`](messages.md#hw-signmsg) `!` | Sign a message with the key of an address |
| [`verifymsg`](messages.md#hw-verifymsg) | Check the signature of a message |
| **[The wallet](the-wallet.md#the-wallet)** | |
| [`backup`](the-wallet.md#hw-backup) | Copy the wallet database to a backup file |
| [`showbackups`](the-wallet.md#hw-showbackups) | Show the backups `hw` keeps, and how old the newest are |
| [`restoredatabase`](the-wallet.md#hw-restoredatabase) | Put a copy of the database back in place of the database |
| [`exportsheet`](the-wallet.md#hw-exportsheet) | Write every listing of the wallet to a spreadsheet |
| [`exportjournal`](the-wallet.md#hw-exportjournal) | Write the transactions of the wallet to a journal for ledger |
| [`report`](the-wallet.md#hw-report) | Write a report of the wallet as a PDF file |
| **[The indexer](indexer.md#the-indexer)** | |
| [`startindexer`](indexer.md#hw-startindexer) | Set up and start the indexer that `hw` runs on this computer |
| [`stopindexer`](indexer.md#hw-stopindexer) | Stop the indexer of a network |
| [`indexerstatus`](indexer.md#hw-indexerstatus) | Show the state of the indexers that `hw` runs |
| [`resyncindexer`](indexer.md#hw-resyncindexer) | Read the whole chain again for the indexer of a network |
| [`deleteindexer`](indexer.md#hw-deleteindexer) | Delete the indexer of a network, with its index and its blocks |
| [`runindexer`](indexer.md#hw-runindexer) | Run the indexer of a network in the foreground |

# Upgrading from an earlier version

This page is part of the [manual of `hw`](README.md).

`hw` 0.10 reads nothing that an earlier version wrote: no database, no
configuration file, no backup and no transaction file. Run `hw` alone to
[set it up](quick-start.md#set-up-hw), then create the wallet again from its mnemonic. On an
online computer, [`recover`](wallets-and-portfolios.md#hw-recover) finds the portfolios of the mnemonic
that were paid. To keep the mnemonic offline, run
[`newportfolio --existing`](wallets-and-portfolios.md#hw-newportfolio) on the offline computer, once
for each account index the old wallet used, and carry the portfolios over with
[`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) and [`importwallet`](wallets-and-portfolios.md#hw-importwallet).
Your funds are on the chain, and the mnemonic finds them again. The labels and
the settings are not carried over. [CHANGELOG.md](../CHANGELOG.md) lists what
changed, and the commands and options that were renamed or removed.

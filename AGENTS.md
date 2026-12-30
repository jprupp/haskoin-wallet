# haskoin-wallet

`hw` is a command-line BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash. It keeps
its accounts in SQLite and asks a haskoin-store server for the chain, or the
indexer it runs on the computer: haskoin-indexer, a library pinned in
`stack.yaml`. Signing can happen on an offline machine.

What is known about the code is in [claude-notes](claude-notes/README.md): read its index first.

Use [Haskoin's rules](../../AGENTS.md) and [skills](../../.agents/skills) in the umbrella checkout.
Standalone: [rules](https://github.com/jprupp/haskoin/blob/master/AGENTS.md) and
[skills](https://github.com/jprupp/haskoin/tree/master/.agents/skills).

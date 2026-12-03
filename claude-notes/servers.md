# The server of each network

The keys `host-NET` of `config.toml`, a network without a server, what
`sync` and `recover` do with a server that fails its first question, and the
tests of all this. The memory `host-per-network` has the decisions.

## Where things are

- The address of a network is `networkHost cfg net` (`Config.hs`): `Nothing`
  for the word `none` and for a key the file does not have. No network has a
  server by default. `publicHost` is what the setup (`askChoices`) and the
  commented lines of `newConfigFile` propose, and no default of `def`.
- `webStores` (`Store.hs`) gives a network without a server a store that
  fails every question with `noServer`, so a command on one network needs no
  check of its own. `servedNetworks` sorts networks into up, down and none.
- The health question of `webStore` checks the network of the store, then
  `storeRefusal` (`Store.hs`): a store not well, or whose mempool is still
  loading. `sync`, `recover`, `send`, `broadcast` and the sweeps ask it
  (`checkHealth`). `fees` does not, and never learns its store's network.
- A message names the address as the file has it, with its path: `The store
  at http://localhost:3000/btc/`.
- A server that cannot be reached is not asked again for its other networks.
  "The same server" is the scheme, the name and the port (`serverOf`).

## Tests

- A test home (`useStore`) names `URL/NET/` for each network. The fake store
  has each network under its name, and names it in its health answer. For the
  other networks, `withChainServing` writes `none`, `withChainMissing` answers
  404, and `withChainDownOn` answers 502.
- A configuration of `def`, or a file a test writes by hand, has no server.
  A message that names the store then reads "The store at none": give the
  network a server with `withNetworkHost`, or take `storesAt` (`TestUtils.hs`).
- Regtest: `withHomeOn` names the proxy of the container for btcreg and
  bchreg, and `none` for the six others. `storeOf chains chain` is the address
  that a message names.
- A health answer of your own: `withServerAnswering` with its JSON, which
  answers every question (`StoreSpec`, `Workflow/CommandLineSpec`). The fake
  store reports no mempool, which is taken. `waitSynced` of `RegtestUtils.hs`
  waits for a loading mempool too: ~1 s with `STORE_MEMPOOL_WAIT` of the image.
- `regtest/rootfs/usr/local/bin/hw-home` writes the two regtest keys for the
  hw inside the image. It is part of the recipe: `regtest/build.sh services`.

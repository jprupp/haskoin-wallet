-- | The programs of the regtests ("Haskoin.Wallet.RegtestUtils"): Bitcoin
-- Core, Bitcoin Cash Node, Valkey and haskoin-store.
--
-- Each is the program that its variable names, and without the variable the
-- one of the Nix flake of jprupp\/haskoin at the commit below, which
-- [testbed](https://github.com/jprupp/testbed) gets and runs with Podman. The
-- Nix build sets the four variables. The computer needs one of the two: the
-- variables, or Podman. It needs no Nix.
--
-- The binary cache of the flake holds the nodes and Valkey. It holds the
-- store of a release: any other is compiled at its first use, once for the
-- computer.
module Haskoin.Wallet.RegtestPrograms
  ( bitcoinCore,
    bitcoinCashNode,
    valkey,
    haskoinStore,
  )
where

import Testbed (Program, flake, inVariable)

-- | @bitcoind@ of Bitcoin Core, or the program in @HASKOIN_TEST_BITCOIND@
bitcoinCore :: Program
bitcoinCore = inVariable "HASKOIN_TEST_BITCOIND" (flake (haskoin "bitcoind") "bitcoind")

-- | @bitcoind@ of Bitcoin Cash Node, or the program in @HASKOIN_TEST_BCHN@
bitcoinCashNode :: Program
bitcoinCashNode = inVariable "HASKOIN_TEST_BCHN" (flake (haskoin "bitcoin-cash-node") "bitcoind")

-- | @valkey-server@, or the program in @HASKOIN_TEST_VALKEY@
valkey :: Program
valkey = inVariable "HASKOIN_TEST_VALKEY" (flake (haskoin "valkey") "valkey-server")

-- | @haskoin-store@, or the program in @HASKOIN_TEST_STORE@
haskoinStore :: Program
haskoinStore = inVariable "HASKOIN_TEST_STORE" (flake (haskoin "haskoin-store") "haskoin-store")

-- | A package of the flake of jprupp\/haskoin, at one commit of its master.
--
-- The packages of the project are in submodules of that repository, which Nix
-- fetches only when the address says so, and only by Git. The commit must hold
-- a store that says the generation of its mempool, which a sync that finds a
-- transaction gone needs ('Haskoin.Wallet.Store.MempoolGeneration').
haskoin :: String -> String
haskoin package = "git+https://github.com/jprupp/haskoin?rev=" <> commit <> "&submodules=1#" <> package
  where
    commit = "965c62c3b7e1327c584b839f6ebcda009cc8c20f"

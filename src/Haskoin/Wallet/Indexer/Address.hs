{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where hw finds the indexer it runs on this computer: the networks it
-- runs on, and the address at which it answers on each.
--
-- The key host-NET of the configuration takes the word local for a network
-- that hw asks its own indexer about ("Haskoin.Wallet.Config"). hw then asks
-- the address of that network here, as it would ask a haskoin-store at an
-- address the user typed: the indexer answers the same routes, in the same
-- JSON.
--
-- Each network has a port of its own, so that the indexers of several
-- networks run at once. The ports are fixed rather than chosen at the
-- start: hw finds its indexer with no file to read, and a command that
-- asks it needs nothing but the configuration. They start at 3100, past
-- 3000 to 3005, which the regtest pods of haskoin-store take. The indexer
-- listens on 127.0.0.1 alone, so no other computer reaches it.
--
-- This module has no other part of hw in it, so that the configuration
-- can read the word local with it.
module Haskoin.Wallet.Indexer.Address
  ( indexerNetworks,
    runsIndexer,
    indexerPort,
    indexerAddress,
    indexerOfAddress,
  )
where

import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin (bch, bchRegTest, bchTest4, btc, btcRegTest, btcTest4)
import Haskoin.Wallet.Network (AnyNetwork (..), NetworkRecord)

-- | The networks of the indexer of hw, each with its port: those of
-- haskoin-indexer, which has no node of testnet3
-- ('Haskoin.Indexer.Embedded.supportedNetwork')
indexerPorts :: [(AnyNetwork, Int)]
indexerPorts =
  [ (AnyNetwork btc, 3100),
    (AnyNetwork bch, 3101),
    (AnyNetwork btcTest4, 3102),
    (AnyNetwork bchTest4, 3103),
    (AnyNetwork btcRegTest, 3104),
    (AnyNetwork bchRegTest, 3105)
  ]

-- | The networks the indexer of hw runs on, in the order of the networks
-- of a portfolio
indexerNetworks :: [AnyNetwork]
indexerNetworks = fst <$> indexerPorts

-- | Whether the indexer of hw runs on the network
runsIndexer :: (NetworkRecord net) => net -> Bool
runsIndexer = isJust . indexerPort

-- | The port of the indexer of a network, or Nothing for a network it
-- does not run on
indexerPort :: (NetworkRecord net) => net -> Maybe Int
indexerPort net = snd <$> find ((== net.name) . (.name) . fst) indexerPorts

-- | The address hw asks the indexer of a network at, as hw asks a store
-- ("Haskoin.Wallet.Store"), or Nothing for a network it does not run on
indexerAddress :: (NetworkRecord net) => net -> Maybe Text
indexerAddress net = addressOfPort <$> indexerPort net

-- | The network whose indexer answers at an address, or Nothing for any
-- other address. A message about a server that does not answer says then
-- that it is the indexer of hw, and how to see why it does not run.
indexerOfAddress :: Text -> Maybe AnyNetwork
indexerOfAddress address = fst <$> find ((== address) . addressOfPort . snd) indexerPorts

-- | The address of a port of this computer
addressOfPort :: Int -> Text
addressOfPort port = "http://127.0.0.1:" <> Text.pack (show port) <> "/"

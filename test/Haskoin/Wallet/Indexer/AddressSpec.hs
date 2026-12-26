{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Haskoin.Wallet.Indexer.AddressSpec (spec) where

import Haskoin (bch, bchRegTest, bchTest3, bchTest4, btc, btcRegTest, btcTest4)
import Haskoin.Indexer.Embedded (supportedNetwork)
import Haskoin.Wallet.Indexer.Address
import Haskoin.Wallet.Network (AnyNetwork (..), portfolioNetworks)
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Test.Hspec

spec :: Spec
spec =
  describe "The indexer of hw" $ do
    it "runs on btc, bch, btctest4, bchtest4, btcreg and bchreg" $
      [net.name | net <- indexerNetworks] `shouldBe` ["btc", "bch", "btctest4", "bchtest4", "btcreg", "bchreg"]

    -- hw and the library of the indexer must name the same networks
    it "runs on each network of a portfolio that haskoin-indexer serves, and on no other" $
      [net.name | AnyNetwork net <- portfolioNetworks, supportedNetwork net] `shouldBe` [net.name | net <- portfolioNetworks, runsIndexer net]

    it "does not run on the networks of testnet3" $
      (runsIndexer btcTestnet3, runsIndexer bchTest3) `shouldBe` (False, False)

    it "answers each network on a port of its own of this computer, from 3100 on" $
      (indexerAddress <$> [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTest4, AnyNetwork bchTest4, AnyNetwork btcRegTest, AnyNetwork bchRegTest])
        `shouldBe` [ Just "http://127.0.0.1:3100/",
                     Just "http://127.0.0.1:3101/",
                     Just "http://127.0.0.1:3102/",
                     Just "http://127.0.0.1:3103/",
                     Just "http://127.0.0.1:3104/",
                     Just "http://127.0.0.1:3105/"
                   ]

    it "has no address on a network it does not run on" $
      indexerAddress btcTestnet3 `shouldBe` Nothing

    it "knows the network of an indexer by its address" $
      ((.name) <$> indexerOfAddress "http://127.0.0.1:3101/") `shouldBe` Just "bch"

    -- A store of the user at the same port is no indexer of hw: only
    -- the address hw writes for the word local is
    it "takes no other address for one of its indexers" $
      ((.name) <$>) . indexerOfAddress <$> ["http://localhost:3101/", "http://127.0.0.1:3101", "http://127.0.0.1:3000/"]
        `shouldBe` [Nothing, Nothing, Nothing]

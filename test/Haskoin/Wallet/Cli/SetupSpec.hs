{-# LANGUAGE OverloadedStrings #-}

-- | The setup of hw, once its questions are answered: what it
-- writes and what it says. "Haskoin.Wallet.Workflow.SetupSpec" runs the
-- setup itself, with keys pressed and lines typed.
-- "Haskoin.Wallet.Cli.Question.SettingsSpec" has its questions, and
-- "Haskoin.Wallet.Cli.Question.MenuSpec" the rules of the menus.
module Haskoin.Wallet.Cli.SetupSpec (spec) where

import qualified Data.ByteString as BS
import Haskoin (bch, bchRegTest, btc, btcRegTest, btcTest4)
import Haskoin.Wallet.Cli.Setup
import Haskoin.Wallet.Cli.Style (Output (..), putDoc, renderPlain)
import Haskoin.Wallet.Config (NetworkHost (..), Server (..))
import Haskoin.Wallet.Keys (AccountKind (..))
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils (inScratchDirectory)
import System.FilePath ((</>))
import System.IO (IOMode (..), withFile)
import Test.Hspec
import qualified Toml

spec :: Spec
spec = writtenSpec

{- What the setup writes -}

writtenSpec :: Spec
writtenSpec =
  describe "What the setup writes" $ do
    -- btc and btctest4 shown, btctest4 the default network, bip84 the
    -- default type, a journal kept, a server of the user for btc and no
    -- server for btctest4
    let choices = Choices (AnyNetwork btcTest4) Bip84 True [(AnyNetwork btc, ServedBy (ServerAt "http://localhost:3000/")), (AnyNetwork btcTest4, OfflineNetwork)]
        -- btc and bch shown, each at the public server
        usual journal = Choices (AnyNetwork btc) Bip84 journal [(AnyNetwork btc, ServedBy (ServerAt "https://api.haskoin.com/btc/")), (AnyNetwork bch, ServedBy (ServerAt "https://api.haskoin.com/bch/"))]
        -- What the setup says of these files and choices, line by line
        saidOf = lines . renderPlain . doneDoc "/home/someone/.hw/config.toml" "/home/someone/.hw/portfolios.ledger"
    -- A network that the file gives no key is hidden. The setup writes
    -- "offline" for a network chosen without a server, so that it is
    -- shown.
    it "is the keys of the configuration file the questions are about, each with what was chosen, the key of each network chosen first" $
      choiceKeys choices
        `shouldBe` [ ("host-btc", "http://localhost:3000/"),
                     ("host-btctest4", "offline"),
                     ("default-network", "btctest4"),
                     ("default-type", "bip84"),
                     ("journal", Toml.Bool True)
                   ]

    it "is shown key by key, in the order of the questions" $
      choiceRows choices
        `shouldBe` [ ("default-network", "btctest4"),
                     ("default-type", "bip84"),
                     ("journal", "true"),
                     ("host-btc", "http://localhost:3000/"),
                     ("host-btctest4", "offline")
                   ]

    it "is said with the file it went to, and with the two ways to change it later" $
      take 8 (saidOf (usual False))
        `shouldBe` [ "hw is set up. Your settings were written to /home/someone/.hw/config.toml",
                     "default-network: btc",
                     "default-type   : bip84",
                     "journal        : false",
                     "host-btc       : https://api.haskoin.com/btc/",
                     "host-bch       : https://api.haskoin.com/bch/",
                     "",
                     "To change them later, run hw setconfig, or edit that file. It lists every setting of hw, with its default."
                   ]

    -- The user includes that file in a journal of their own, so the setup
    -- gives its path. The setup writes no journal itself.
    it "is said with where the journal will be, and that the next command writes it, when a journal was asked for" $
      take 2 (drop 6 (saidOf (usual True)))
        `shouldBe` [ "Your next command writes the journal for ledger to /home/someone/.hw/portfolios.ledger",
                     ""
                   ]

    -- A new user has no wallet yet, so the first two steps make one
    it "ends with the commands to run next: a new wallet, the wallet of a mnemonic, the help" $
      drop 8 (saidOf (usual False))
        `shouldBe` [ "",
                     "Next, create a wallet, with a new mnemonic to write down:",
                     "  hw newportfolio",
                     "Or create the wallet of a mnemonic you have already:",
                     "  hw newportfolio --existing",
                     "To see what else hw does:",
                     "  hw --help"
                   ]

    -- hw asks no server about a network without one, and the user chose
    -- to work with these two. So the setup says how to give each a server.
    it "adds, before the help, the command that names a server for each network chosen that was given none" $
      drop 9 (saidOf (Choices (AnyNetwork btc) Bip44 False [(AnyNetwork btc, ServedBy (ServerAt "https://api.haskoin.com/btc/")), (AnyNetwork btcRegTest, OfflineNetwork), (AnyNetwork bchRegTest, OfflineNetwork)]))
        `shouldBe` [ "",
                     "Next, create a wallet, with a new mnemonic to write down:",
                     "  hw newportfolio",
                     "Or create the wallet of a mnemonic you have already:",
                     "  hw newportfolio --existing",
                     "btcreg has no server. To sync it, name its haskoin-store:",
                     "  hw setconfig --host btcreg=URL",
                     "bchreg has no server. To sync it, name its haskoin-store:",
                     "  hw setconfig --host bchreg=URL",
                     "To see what else hw does:",
                     "  hw --help"
                   ]

    -- The setup starts no indexer, and an indexer follows the accounts of
    -- a wallet, so its step comes after the wallet. btcreg has no server.
    it "adds, after the wallet, the command that starts the indexer of each network that has it, then those that name a server" $
      drop 9 (saidOf (Choices (AnyNetwork btc) Bip44 False [(AnyNetwork btc, ServedBy LocalIndexer), (AnyNetwork bch, ServedBy LocalIndexer), (AnyNetwork btcRegTest, OfflineNetwork)]))
        `shouldBe` [ "",
                     "Next, create a wallet, with a new mnemonic to write down:",
                     "  hw newportfolio",
                     "Or create the wallet of a mnemonic you have already:",
                     "  hw newportfolio --existing",
                     "Then start the indexer of btc, which downloads its chain:",
                     "  hw startindexer --network btc",
                     "Then start the indexer of bch, which downloads its chain:",
                     "  hw startindexer --network bch",
                     "btcreg has no server. To sync it, name its haskoin-store:",
                     "  hw setconfig --host btcreg=URL",
                     "To see what else hw does:",
                     "  hw --help"
                   ]

    -- The word local in the file, as setconfig writes it
    it "writes the indexer of hw as the word local" $
      choiceKeys (Choices (AnyNetwork btc) Bip44 False [(AnyNetwork btc, ServedBy LocalIndexer)])
        `shouldBe` [ ("host-btc", "local"),
                     ("default-network", "btc"),
                     ("default-type", "bip44"),
                     ("journal", Toml.Bool False)
                   ]

    -- A regtest chain of the user, at its own server
    it "adds no such command for a network the public server does not have, once the user gave it a server" $
      drop 5 (saidOf (Choices (AnyNetwork btcRegTest) Bip44 False [(AnyNetwork btcRegTest, ServedBy (ServerAt "http://localhost:3000/"))]))
        `shouldBe` [ "",
                     "To change them later, run hw setconfig, or edit that file. It lists every setting of hw, with its default.",
                     "",
                     "Next, create a wallet, with a new mnemonic to write down:",
                     "  hw newportfolio",
                     "Or create the wallet of a mnemonic you have already:",
                     "  hw newportfolio --existing",
                     "To see what else hw does:",
                     "  hw --help"
                   ]

    -- Cyan, the colour of a command everywhere in hw: 36 is its code
    it "names setconfig in the colour of a command" $
      inScratchDirectory $ \dir -> do
        withFile (dir </> "said") WriteMode $ \h ->
          putDoc h Styled (doneDoc "/home/someone/.hw/config.toml" "/home/someone/.hw/portfolios.ledger" choices)
        said <- BS.readFile (dir </> "said")
        said `shouldSatisfy` BS.isInfixOf "\ESC[0;36mhw setconfig\ESC[0m"

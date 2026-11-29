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
import Haskoin.Wallet.Keys (AccountKind (..))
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
    let choices = Choices [btc, btcTest4] btcTest4 Bip84 True [(btc, Just "http://localhost:3000/"), (btcTest4, Nothing)]
        -- btc and bch shown, each at the public server
        usual journal = Choices [btc, bch] btc Bip84 journal [(btc, Just "https://api.haskoin.com/btc/"), (bch, Just "https://api.haskoin.com/bch/")]
        -- What the setup says of these files and choices, line by line
        saidOf = lines . renderPlain . doneDoc "/home/someone/.hw/config.toml" "/home/someone/.hw/portfolios.ledger"
    -- A network that the file gives no server has none. The setup writes
    -- "none" all the same, so that the file says what the user answered.
    it "is the keys of the configuration file the questions are about, each with what was chosen, the server of each network chosen first" $
      choiceKeys choices
        `shouldBe` [ ("host-btc", "http://localhost:3000/"),
                     ("host-btctest4", "none"),
                     ("default-network", "btctest4"),
                     ("shown-networks", Toml.List ["btc", "btctest4"]),
                     ("default-type", "bip84"),
                     ("journal", Toml.Bool True)
                   ]

    it "is shown key by key, in the order of the questions" $
      choiceRows choices
        `shouldBe` [ ("shown-networks", "btc, btctest4"),
                     ("default-network", "btctest4"),
                     ("default-type", "bip84"),
                     ("journal", "true"),
                     ("host-btc", "http://localhost:3000/"),
                     ("host-btctest4", "none")
                   ]

    it "is said with the file it went to, and with the two ways to change it later" $
      take 9 (saidOf (usual False))
        `shouldBe` [ "hw is set up. Your settings were written to /home/someone/.hw/config.toml",
                     "shown-networks : btc, bch",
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
      take 2 (drop 7 (saidOf (usual True)))
        `shouldBe` [ "Your next command writes the journal for ledger to /home/someone/.hw/portfolios.ledger",
                     ""
                   ]

    -- A new user has no wallet yet, so the first two steps make one
    it "ends with the commands to run next: a new wallet, the wallet of a mnemonic, the help" $
      drop 9 (saidOf (usual False))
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
      drop 10 (saidOf (Choices [btc, btcRegTest, bchRegTest] btc Bip44 False [(btc, Just "https://api.haskoin.com/btc/"), (btcRegTest, Nothing), (bchRegTest, Nothing)]))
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

    -- A regtest chain of the user, at its own server
    it "adds no such command for a network the public server does not have, once the user gave it a server" $
      drop 6 (saidOf (Choices [btcRegTest] btcRegTest Bip44 False [(btcRegTest, Just "http://localhost:3000/")]))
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

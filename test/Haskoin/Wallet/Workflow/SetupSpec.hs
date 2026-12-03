{-# LANGUAGE OverloadedStrings #-}

-- | The setup of hw as its user meets it, in a home hw never ran in: a
-- command run before the setup, which is refused and creates nothing;
-- plain hw with its questions answered by typed lines, as a script or a
-- pipe answers them; and plain hw on a terminal, where the first four
-- questions are menus and the answers are keys. "Haskoin.Wallet.Cli.SetupSpec" has
-- the rules of the menus themselves.
--
-- A new home has no ~/.hw ('withNewHome'). The setup writes
-- ~/.hw/config.toml, and nothing else. A journal asked for in the setup
-- is written by the command that comes next.
module Haskoin.Wallet.Workflow.SetupSpec (spec) where

import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Workflow.TestUtils (errorOf, seedTwice)
import System.Directory (createDirectory, createDirectoryLink, createFileLink, doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Test.Hspec
import qualified Toml

spec :: Spec
spec = do
  beforeSetupSpec
  unwritableSpec
  typedSpec
  serverSpec
  keyboardSpec

-- | The refusal of a command run in a home where hw was never set up
notSetUpIn :: FilePath -> Text
notSetUpIn home =
  "hw is not set up yet: there is no configuration file at "
    <> Text.pack (configOf home)
    <> ". Run hw without a command to set it up."

{- Before the setup -}

beforeSetupSpec :: Spec
beforeSetupSpec =
  describe "A command run before hw is set up" $ do
    it "is refused, and told to run hw without a command" $
      withNewHome $ \home -> do
        run <- hw home ["portfolios"] []
        unwrapped (runErr run) `shouldBe` notSetUpIn home

    it "exits with 1, and answers nothing" $
      withNewHome $ \home -> do
        run <- hw home ["portfolios"] []
        (runExit run, runOut run) `shouldBe` (ExitFailure 1, "")

    -- A script reads one kind of failure: the JSON error of a command
    it "is refused with --json as the JSON error of a command, on the output" $
      withNewHome $ \home ->
        (errorOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right (notSetUpIn home)

    -- The setup creates ~/.hw, when it writes the file
    it "creates nothing: not even the directory ~/.hw" $
      withNewHome $ \home -> do
        _ <- hw home ["portfolios"] []
        doesPathExist (home </> ".hw") `shouldReturn` False

    it "is refused the same when it would write the configuration file, as setconfig does" $
      withNewHome $ \home -> do
        run <- hw home ["setconfig", "--unit", "sat"] []
        unwrapped (runErr run) `shouldBe` notSetUpIn home

    -- Options that go with any command, and no command: the parser said
    -- "Missing: COMMAND"
    it "is refused the same when it is options alone, as hw --json" $
      withNewHome $ \home -> do
        run <- hw home ["--json"] []
        unwrapped (runErr run) `shouldBe` notSetUpIn home

    it "is refused the same when it is an option with its value alone, as hw --unit sat" $
      withNewHome $ \home -> do
        run <- hw home ["--unit", "sat", "--no-pager"] []
        unwrapped (runErr run) `shouldBe` notSetUpIn home

    it "still shows its help" $
      withNewHome $ \home -> do
        run <- hw home ["receive", "--help"] []
        runExit run `shouldBe` ExitSuccess
        runOut run `shouldSatisfy` Text.isInfixOf "Usage: hw receive"

    it "still shows the version of hw, when the command is --version" $
      withNewHome $ \home -> do
        run <- hw home ["--version"] []
        runExit run `shouldBe` ExitSuccess
        runOut run `shouldSatisfy` Text.isPrefixOf "Software version: "

    -- A script, or the user, may write the file: it is what says that hw
    -- is set up. An empty file sets nothing, so every default applies.
    it "runs once a configuration file is there, even an empty one written by hand" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        writeFile (configOf home) ""
        run <- hw home ["showconfig", "--network"] []
        runOut run `shouldBe` "default-network: btc\nRead from " <> Text.pack (configOf home) <> "\n"

    -- The configuration file is on a drive that is not mounted: hw is
    -- set up, and the setup would refuse the link too
    it "is refused for the link, not for a missing setup, when the configuration file links to nothing" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        createFileLink (home </> "drive" </> "config.toml") (configOf home)
        run <- hw home ["portfolios"] []
        unwrapped (runErr run) `shouldBe` linkedToNothingIn home

    -- The drive of the wallet is not mounted: the wallet is set up, and
    -- must not be set up again
    it "is refused for the link, not for a missing setup, when ~/.hw links to a directory that is not there" $
      withNewHome $ \home -> do
        createDirectoryLink (home </> "drive") (home </> ".hw")
        run <- hw home ["portfolios"] []
        unwrapped (runErr run)
          `shouldBe` Text.pack ("The directory " <> (home </> ".hw") <> " links to " <> (home </> "drive") <> ", which does not exist. If it is on a drive, mount the drive and try again.")

-- The refusal of a configuration file that links to nothing: the drive
-- that holds it is not mounted, as for ~/.hw itself
linkedToNothingIn :: FilePath -> Text
linkedToNothingIn home =
  Text.pack ("The configuration file " <> configOf home <> " links to " <> (home </> "drive" </> "config.toml") <> ", which does not exist. If it is on a drive, mount the drive and try again.")

-- | Plain hw in a home where the configuration file could not be written.
-- The setup says so before its first question, and the user types no
-- answer for nothing: the answers are typed, and none is read.
unwritableSpec :: Spec
unwritableSpec =
  describe "Plain hw, where the configuration file could not be written" $ do
    it "is refused before the first question when a directory has the name of the file" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        createDirectory (configOf home)
        run <- hw home [] ["", "", "", "", "", ""]
        (runExit run, runOut run, unwrapped (runErr run))
          `shouldBe` (ExitFailure 1, "", "The file " <> Text.pack (configOf home) <> " could not be written: is a directory")

    it "is refused before the first question when a file has the name of the directory ~/.hw" $
      withNewHome $ \home -> do
        writeFile (home </> ".hw") ""
        run <- hw home [] ["", "", "", "", "", ""]
        (runExit run, runOut run, unwrapped (runErr run))
          `shouldBe` (ExitFailure 1, "", "The directory " <> Text.pack (home </> ".hw") <> " could not be created: file exists")

    -- A home on a disk mounted read-only, or of another owner
    it "is refused before the first question when ~/.hw cannot be created, and leaves nothing behind" $
      withNewHome $ \home -> do
        setFileMode home 0o500
        run <- hw home [] ["", "", "", "", "", ""]
        setFileMode home 0o700
        (runExit run, runOut run, unwrapped (runErr run))
          `shouldBe` (ExitFailure 1, "", "The directory " <> Text.pack (home </> ".hw") <> " could not be created: permission denied")
        doesPathExist (home </> ".hw") `shouldReturn` False

    it "is refused before the first question when the file links to nothing, which is named" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        createFileLink (home </> "drive" </> "config.toml") (configOf home)
        run <- hw home [] ["", "", "", "", "", ""]
        (runExit run, runOut run, unwrapped (runErr run)) `shouldBe` (ExitFailure 1, "", linkedToNothingIn home)

{- Typed answers -}

-- | The keys the setup sets in a configuration file, with the version
-- every file of hw sets, when no journal was asked for: the networks
-- shown, the default network, the default type and the key of the server
-- of each network shown are given
setUpWith :: [Text] -> Text -> Text -> [(Text, Text)] -> Map.Map Text Toml.Value
setUpWith shown defaultNetwork defaultType servers =
  Map.fromList $
    [ ("version", Toml.Integer 1),
      ("shown-networks", Toml.List (Toml.Text <$> shown)),
      ("default-network", Toml.Text defaultNetwork),
      ("default-type", Toml.Text defaultType),
      ("journal", Toml.Bool False)
    ]
      <> [(key, Toml.Text server) | (key, server) <- servers]

-- | The key of the server of btc, set to the public server
publicBtc :: (Text, Text)
publicBtc = ("host-btc", "https://api.haskoin.com/btc/")

-- | The key of the server of bch, set to the public server
publicBch :: (Text, Text)
publicBch = ("host-bch", "https://api.haskoin.com/bch/")

-- | The key of the server of btctest4, set to the public server
publicBtcTest4 :: (Text, Text)
publicBtcTest4 = ("host-btctest4", "https://api.haskoin.com/btctest4/")

-- The input of hw is no terminal here: each question is a line to type.
-- The four questions come first, then the server of each network chosen.
typedSpec :: Spec
typedSpec =
  describe "Plain hw, where it was never set up, with its answers typed" $ do
    it "writes the networks to show, the default network and the default type that were typed" $
      withNewHome $ \home -> do
        _ <- hw home [] ["btc btctest4", "btctest4", "bip84", "no", "", ""]
        configKeysOf home `shouldReturn` setUpWith ["btc", "btctest4"] "btctest4" "bip84" [publicBtc, publicBtcTest4]

    it "takes btc and bch, btc, bip44, no journal and the public server of btc and of bch for six empty lines" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "", ""]
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "btc" "bip44" [publicBtc, publicBch]

    it "turns the journal for ledger on when yes is typed for the fourth question" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "yes", "", ""]
        configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    -- Every other yes or no question of hw takes y, in any case
    it "turns the journal on for y and for Yes, as the other yes or no questions take them" $
      forM_ ["y", "Y", "Yes", "YES"] $ \typed ->
        withNewHome $ \home -> do
          _ <- hw home [] ["", "", "", typed, "", ""]
          configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    it "keeps no journal for n and for NO" $
      forM_ ["n", "N", "NO"] $ \typed ->
        withNewHome $ \home -> do
          _ <- hw home [] ["", "", "", typed, "", ""]
          configKeyOf home "journal" `shouldReturn` Just (Toml.Bool False)

    it "takes its four first answers in capitals" $
      withNewHome $ \home -> do
        _ <- hw home [] ["BTC BTCTEST4", "BTCTEST4", "BIP84", "NO", "", ""]
        configKeysOf home `shouldReturn` setUpWith ["btc", "btctest4"] "btctest4" "bip84" [publicBtc, publicBtcTest4]

    it "does not take maybe for the journal: it asks again, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "maybe", "yes", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of no, yes, or nothing for no\n"
        configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    -- hw always has a default network and a default type
    it "does not take none for the default network: it asks again, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "none", "bch", "", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of btc, bch, or nothing for btc\n"
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "bch" "bip44" [publicBtc, publicBch]

    it "does not take none for the default type: it asks again, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "none", "bip84", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of bip44, bip84, or nothing for bip44\n"
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "btc" "bip84" [publicBtc, publicBch]

    it "exits with success" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", "", ""]
        runExit run `shouldBe` ExitSuccess

    -- The lines are those of a terminal 80 columns wide
    it "says what it wrote, in which file, how to change it later, and what to run next" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc btctest4", "btctest4", "bip84", "no", "", ""]
        runOut run
          `shouldBe` Text.unlines
            [ "hw is set up. Your settings were written to " <> Text.pack (configOf home),
              "shown-networks : btc, btctest4",
              "default-network: btctest4",
              "default-type   : bip84",
              "journal        : false",
              "host-btc       : https://api.haskoin.com/btc/",
              "host-btctest4  : https://api.haskoin.com/btctest4/",
              "",
              "To change them later, run hw setconfig, or edit that file. It lists every",
              "setting of hw, with its default.",
              "",
              "Next, create a wallet, with a new mnemonic to write down:",
              "  hw newportfolio",
              "Or create the wallet of a mnemonic you have already:",
              "  hw newportfolio --existing",
              "To see what else hw does:",
              "  hw --help"
            ]

    it "asks its questions on the error output, each with its default in brackets" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", "", ""]
        filter (Text.isSuffixOf "] ") (Text.lines (runErr run))
          `shouldBe` [ "Networks to show, separated by spaces [btc bch] ",
                       "Default network: btc or bch [btc] ",
                       "Default type of address: bip44 or bip84 [bip44] ",
                       "Keep a journal for ledger: no or yes [no] ",
                       "Server of btc, or none [https://api.haskoin.com/btc/] ",
                       "Server of bch, or none [https://api.haskoin.com/bch/] "
                     ]

    it "explains each question before it asks it" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", "", ""]
        filter (\line -> any (`Text.isPrefixOf` line) ["1. ", "2. ", "3. ", "4. ", "5. ", "6. "]) (Text.lines (runErr run))
          `shouldBe` [ "1. Which networks do you work with?",
                       "2. Which network is the default?",
                       "3. Which type of address is the default?",
                       "4. Should hw keep a journal for ledger, the accounting program?",
                       "5. Which server does hw ask about btc?",
                       "6. Which server does hw ask about bch?"
                     ]

    it "says before the first question that a few questions set hw up" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "A few questions set it up"

    -- The lines are those of a terminal 80 columns wide
    it "says where the journal will be, below the settings, when a journal was asked for" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "yes", "", ""]
        take 4 (drop 4 (Text.lines (runOut run)))
          `shouldBe` [ "journal        : true",
                       "host-btc       : https://api.haskoin.com/btc/",
                       "host-bch       : https://api.haskoin.com/bch/",
                       "Your next command writes the journal for ledger to " <> Text.pack (home </> ".hw" </> "portfolios.ledger")
                     ]

    -- The new home has no wallet, so the journal holds its two comments
    it "has the next command write the journal that was asked for" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "yes", "", ""]
        _ <- hw home ["portfolios"] []
        Text.lines <$> Text.IO.readFile (home </> ".hw" </> "portfolios.ledger")
          `shouldReturn` [ "; The transactions of every portfolio of hw on the chain, as a journal for ledger.",
                           "; hw writes this file whole each time. Do not edit it: your changes would be lost."
                         ]

    -- The default network must be one hw shows
    it "offers the networks just chosen, and no other, as the default network" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch btctest4", "", "", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Default network: bch or btctest4 [bch] "

    it "asks again for a default network that is none of those chosen, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch btctest4", "btc", "btctest4", "", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of bch, btctest4, or nothing for bch\n"
        configKeysOf home `shouldReturn` setUpWith ["bch", "btctest4"] "btctest4" "bip44" [publicBch, publicBtcTest4]

    -- One network chosen is the only default network there can be. The
    -- three lines after the first are the type, the journal and the server.
    it "asks nothing about the default network when one network is chosen, and writes that network as the default" $
      withNewHome $ \home -> do
        _ <- hw home [] ["bch", "", "", ""]
        configKeysOf home `shouldReturn` setUpWith ["bch"] "bch" "bip44" [publicBch]

    it "has no line to type for the default network when one network is chosen" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch", "", "", ""]
        filter (Text.isSuffixOf "] ") (Text.lines (runErr run))
          `shouldBe` [ "Networks to show, separated by spaces [btc bch] ",
                       "Default type of address: bip44 or bip84 [bip44] ",
                       "Keep a journal for ledger: no or yes [no] ",
                       "Server of bch, or none [https://api.haskoin.com/bch/] "
                     ]

    -- The second question keeps its number and its title, so the numbers
    -- of the questions after it do not move
    it "says under the second question that the one network chosen is the default" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch", "", "", ""]
        take 3 (dropWhile (/= "2. Which network is the default?") (Text.lines (runErr run)))
          `shouldBe` ["2. Which network is the default?", "", "   bch, the only network hw shows."]

    it "keeps the numbers of the questions after the second when one network is chosen" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch", "", "", ""]
        filter (\line -> any (`Text.isPrefixOf` line) ["1. ", "2. ", "3. ", "4. ", "5. "]) (Text.lines (runErr run))
          `shouldBe` [ "1. Which networks do you work with?",
                       "2. Which network is the default?",
                       "3. Which type of address is the default?",
                       "4. Should hw keep a journal for ledger, the accounting program?",
                       "5. Which server does hw ask about bch?"
                     ]

    it "names the one network chosen as the default network in what it wrote" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch", "", "", ""]
        take 2 (drop 1 (Text.lines (runOut run))) `shouldBe` ["shown-networks : bch", "default-network: bch"]

    -- btc alone is chosen in the end, so the three lines after it are
    -- the type, the journal and the server
    it "asks again for the networks when one typed is no network, naming those there are" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc doge", "btc", "", "", ""]
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "\"doge\" is none of btc, bch, btctest, btctest4, btcreg, bchtest3, bchtest4, bchreg "
        configKeysOf home `shouldReturn` setUpWith ["btc"] "btc" "bip44" [publicBtc]

    -- Three answers that name no network. The fourth line, a good answer,
    -- is not read: a question allows three attempts.
    it "stops after three answers it cannot read, says so, and writes nothing" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc doge", "nope", "x y", "btcreg"]
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isSuffixOf "\"x\" is none of btc, bch, btctest, btctest4, btcreg, bchtest3, bchtest4, bchreg. The setup stopped after three answers it could not read. Nothing was written."
        doesPathExist (home </> ".hw") `shouldReturn` False

    -- Two answers out of four: one network is chosen, so the default
    -- network has no line
    it "writes nothing when the input ends before the last answer, and exits with 1" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc", "bip84"]
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isSuffixOf "Cancelled: the input ended before the answer\n"
        doesPathExist (home </> ".hw") `shouldReturn` False

    -- The networks, the type and the journal, and no server for btc: a
    -- server is asked for, and hw does not take the public server without
    -- an answer
    it "writes nothing when the input ends before the server of a network chosen" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc", "bip84", "no"]
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isSuffixOf "Cancelled: the input ended before the answer\n"
        doesPathExist (home </> ".hw") `shouldReturn` False

    -- A line that proposes the public server of btctest4 is a comment:
    -- hw asks that server nothing until the user removes the #
    it "keeps every setting it did not ask about as a comment of the file" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "", ""]
        written <- Text.lines <$> Text.IO.readFile (configOf home)
        filter (`elem` ["# gap = 20", "# unit = \"btc\"", "# host-btctest4 = \"https://api.haskoin.com/btctest4/\"", "# host-btcreg = \"none\""]) written
          `shouldBe` ["# host-btctest4 = \"https://api.haskoin.com/btctest4/\"", "# host-btcreg = \"none\"", "# unit = \"btc\"", "# gap = 20"]

    it "sets hw up: the next command runs with what was chosen" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "bch", "bip84", "", "", ""]
        run <- hw home ["showconfig", "--network", "--type"] []
        runOut run `shouldBe` "default-network: bch\ndefault-type   : bip84\nRead from " <> Text.pack (configOf home) <> "\n"

    -- The setup ends by naming this command. The new home has no wallet,
    -- so the wallet of the mnemonic is the first one.
    it "leaves hw ready for the command it names next: newportfolio --existing creates the first wallet" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "none", "none"]
        run <- hw home ["newportfolio", "--existing"] seedTwice
        take 1 (Text.lines (runOut run)) `shouldBe` ["Created portfolio0 of wallet0"]

    -- With a configuration file, plain hw asks for the help of hw
    it "asks nothing the second time: plain hw then shows its help, and leaves the file as it is" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "bch", "", "", "", ""]
        again <- hw home [] ["btc", "btc", "bip84", "yes", "", ""]
        runOut again `shouldSatisfy` Text.isPrefixOf "\n▁ ▄ ▄ ▁ ▄ ▁ ▁ ▁\n▁ ▄ ▄ ▄ ▁ ▄ ▄ ▄  hw\n\nhw is a BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash."
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "bch" "bip44" [publicBtc, publicBch]

    it "is refused before its first question when ~/.hw links to a directory that is not there" $
      withNewHome $ \home -> do
        createDirectoryLink (home </> "drive") (home </> ".hw")
        run <- hw home [] ["", "", "", "", "", ""]
        unwrapped (runErr run)
          `shouldBe` Text.pack ("The directory " <> (home </> ".hw") <> " links to " <> (home </> "drive") <> ", which does not exist. If it is on a drive, mount the drive and try again.")

{- The server of each network chosen -}

-- A server sees the addresses hw asks it about. So hw asks a server only
-- when the configuration file names it, and the setup is where the user
-- says which one: the public server, proposed for the networks it has, a
-- server of their own, or none.
serverSpec :: Spec
serverSpec =
  describe "The server of each network, in the setup with its answers typed" $ do
    it "is asked for each network chosen, in their order, after the four questions" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc bchtest4 btcreg", "", "", "", "", "", ""]
        filter (Text.isPrefixOf "Server of ") (Text.lines (runErr run))
          `shouldBe` [ "Server of btc, or none [https://api.haskoin.com/btc/] ",
                       "Server of btcreg, or none [none] ",
                       "Server of bchtest4, or none [https://api.haskoin.com/bchtest4/] "
                     ]

    it "is the address typed, for a user with a haskoin-store of their own" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "http://localhost:3000/", "http://localhost:3001/"]
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "btc" "bip44" [("host-btc", "http://localhost:3000/"), ("host-bch", "http://localhost:3001/")]

    it "is none when none is typed, and the file says so" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "", "none"]
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "btc" "bip44" [publicBtc, ("host-bch", "none")]

    -- btctest4 is not chosen. The public server has it, and hw must not
    -- ask it about a network the user did not choose.
    it "is not set for a network that was not chosen: hw then has no server for it" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "", ""]
        _ <- hw home ["setconfig", "--show-network", "btctest4"] []
        run <- hw home ["showconfig", "--host"] []
        take 3 (Text.lines (runOut run))
          `shouldBe` [ "host-btc     : https://api.haskoin.com/btc/",
                       "host-bch     : https://api.haskoin.com/bch/",
                       "host-btctest4: none"
                     ]

    -- The public server has no regtest chain
    it "starts on none for a network the public server does not have, and ends with the command that names its server" $
      withNewHome $ \home -> do
        run <- hw home [] ["btcreg", "", "", ""]
        configKeysOf home `shouldReturn` setUpWith ["btcreg"] "btcreg" "bip44" [("host-btcreg", "none")]
        Text.lines (runOut run)
          `shouldContain` ["btcreg has no server. To sync it, name its haskoin-store:", "  hw setconfig --host btcreg=URL"]

    it "says where the public server of the network is, and that the server sees the addresses hw asks about" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", "", ""]
        -- The explanation is indented and wrapped: its words are compared
        let said = Text.unwords (Text.words (runErr run))
        said `shouldSatisfy` Text.isInfixOf "The server sees the addresses hw asks about."
        said `shouldSatisfy` Text.isInfixOf "The public server of bch is https://api.haskoin.com/bch/."

    -- hw can send a request to a web address only
    it "is asked again when what is typed is no web address, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc", "", "", "localhost:3000", "http://localhost:3000/"]
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "Type the address of a server, which starts with http:// or https://, or none for no server"
        configKeysOf home `shouldReturn` setUpWith ["btc"] "btc" "bip44" [("host-btc", "http://localhost:3000/")]

{- Keys on a terminal -}

-- | What a menu shows last, once it is ready for keys
menuShown :: Text
menuShown = "Enter confirms."

-- The input and the error output of hw are a terminal here: each of the
-- four first questions is a menu, and the server of a network is a line
-- to type, which Enter leaves as proposed. Down is the escape sequence of
-- its arrow key. The colours are off, so that the rows read as text.
keyboardSpec :: Spec
keyboardSpec =
  describe "Plain hw, where it was never set up, on a terminal" $ do
    let atKeyboard home = hwAtKeyboard [("NO_COLOR", "1")] home []
        enter = "\r"
        down = "\ESC[B"
        -- Enter on the server proposed for each of these networks
        serversOf names = [("Server of " <> name <> ", or none [", enter) | name <- names]
        -- Enter on each of the four menus, then on each server proposed
        allEnter = replicate 4 (menuShown, enter) <> serversOf ["btc", "bch"]
    it "takes btc and bch, btc, and bip44 when Enter is pressed on each menu" $
      withNewHome $ \home -> do
        _ <- atKeyboard home allEnter
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "btc" "bip44" [publicBtc, publicBch]

    -- The server of a network has no menu: no list holds the servers
    -- there are. The address is typed after the last menu.
    it "takes the server typed for a network after the four menus, and the one proposed for Enter" $
      withNewHome $ \home -> do
        _ <-
          atKeyboard
            home
            ( replicate 4 (menuShown, enter)
                <> [ ("Server of btc, or none [https://api.haskoin.com/btc/] ", "http://localhost:3000/" <> enter),
                     ("Server of bch, or none [https://api.haskoin.com/bch/] ", enter)
                   ]
            )
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "btc" "bip44" [("host-btc", "http://localhost:3000/"), publicBch]

    -- The fourth menu lists no, then yes
    it "turns the journal for ledger on when Enter is pressed on yes in the fourth menu" $
      withNewHome $ \home -> do
        _ <- atKeyboard home ([(menuShown, enter), (menuShown, enter), (menuShown, enter), (menuShown, down <> enter)] <> serversOf ["btc", "bch"])
        configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    -- Down to bch and Space unchecks it. Down to btctest and Space checks
    -- it. The second menu then lists btc and btctest, and the third bip44
    -- and bip84. Enter on the fourth takes no journal.
    it "checks and unchecks networks with Space, and picks the row the arrow keys moved to" $
      withNewHome $ \home -> do
        _ <-
          atKeyboard
            home
            ( [ (menuShown, down <> " " <> down <> " " <> enter),
                (menuShown, down <> enter),
                (menuShown, down <> enter),
                (menuShown, enter)
              ]
                <> serversOf ["btc", "btctest"]
            )
        configKeysOf home `shouldReturn` setUpWith ["btc", "btctest"] "btctest" "bip84" [publicBtc, ("host-btctest", "none")]

    -- The lists have no row past their last network or type
    it "keeps the cursor on the last row of a list when Down is pressed there" $
      withNewHome $ \home -> do
        _ <-
          atKeyboard
            home
            ( [ (menuShown, enter),
                (menuShown, down <> down <> down <> enter),
                (menuShown, down <> down <> down <> enter),
                (menuShown, enter)
              ]
                <> serversOf ["btc", "bch"]
            )
        configKeysOf home `shouldReturn` setUpWith ["btc", "bch"] "bch" "bip84" [publicBtc, publicBch]

    it "shows the networks as a checklist, btc and bch checked, with the cursor on the first" $
      withNewHome $ \home -> do
        run <- atKeyboard home allEnter
        runErr run
          `shouldSatisfy` Text.isInfixOf "  > [x] btc       Bitcoin\r\n    [x] bch       Bitcoin Cash\r\n    [ ] btctest   Bitcoin, test network 3 (deprecated)\r\n"

    it "says below each menu which keys it takes" $
      withNewHome $ \home -> do
        run <- atKeyboard home allEnter
        runErr run `shouldSatisfy` Text.isInfixOf "   Up and Down move. Space checks or unchecks. Enter confirms. Escape cancels.\r\n"
        runErr run `shouldSatisfy` Text.isInfixOf "   Up and Down move. Enter confirms. Escape cancels.\r\n"

    -- Space on btc, Down, Space on bch: nothing is checked. Then Space
    -- checks bch again, where the cursor is. bch alone is checked, so the
    -- default network has no menu: two menus follow, the type and the
    -- journal.
    it "does not take Enter with no network checked: it says to check one, and waits" $
      withNewHome $ \home -> do
        run <-
          atKeyboard
            home
            ( [ (menuShown, " " <> down <> " " <> enter),
                ("Check at least one network: press Space on its row.", " " <> enter),
                (menuShown, enter),
                (menuShown, enter)
              ]
                <> serversOf ["bch"]
            )
        runErr run `shouldSatisfy` Text.isInfixOf "Check at least one network: press Space on its row."
        configKeysOf home `shouldReturn` setUpWith ["bch"] "bch" "bip44" [publicBch]

    -- Down to bch and Space unchecks it: btc alone is checked. Two menus
    -- follow, the type and the journal, then the server of btc.
    it "shows no menu for the default network when one network is checked, and says which network it is" $
      withNewHome $ \home -> do
        run <- atKeyboard home ([(menuShown, down <> " " <> enter), (menuShown, enter), (menuShown, enter)] <> serversOf ["btc"])
        runErr run `shouldSatisfy` Text.isInfixOf "   btc, the only network hw shows.\r\n"
        configKeysOf home `shouldReturn` setUpWith ["btc"] "btc" "bip44" [publicBtc]

    -- ESC [ n F moves the cursor up n lines, and ESC [ 0 J clears the
    -- screen from there. The checklist is 8 networks, an empty line and
    -- its keys: 10 lines. Each of the three lists is 2 rows and the same
    -- two lines: 4 lines.
    it "leaves the answer to each question where its menu was, the menu erased" $
      withNewHome $ \home -> do
        run <- atKeyboard home ([(menuShown, enter), (menuShown, down <> enter), (menuShown, enter), (menuShown, enter)] <> serversOf ["btc", "bch"])
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[10F\ESC[0J\ESC[?25h   btc, bch\r\n"
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[4F\ESC[0J\ESC[?25h   bch\r\n"
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[4F\ESC[0J\ESC[?25h   bip44\r\n"
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[4F\ESC[0J\ESC[?25h   no\r\n"

    it "is cancelled with Escape: nothing is written, and hw exits with 1" $
      withNewHome $ \home -> do
        run <- atKeyboard home [(menuShown, "\ESC")]
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "The setup was cancelled. Nothing was written."
        doesPathExist (home </> ".hw") `shouldReturn` False

    -- ESC [ ? 25 l hides the cursor and ESC [ ? 25 h shows it
    it "shows the cursor of the terminal again after the last menu" $
      withNewHome $ \home -> do
        run <- atKeyboard home allEnter
        snd (Text.breakOnEnd "\ESC[?25l" (runErr run)) `shouldSatisfy` Text.isInfixOf "\ESC[?25h"

    it "says what it wrote on its output, as with typed answers" $
      withNewHome $ \home -> do
        run <- atKeyboard home allEnter
        take 5 (Text.lines (runOut run))
          `shouldBe` [ "hw is set up. Your settings were written to " <> Text.pack (configOf home),
                       "shown-networks : btc, bch",
                       "default-network: btc",
                       "default-type   : bip44",
                       "journal        : false"
                     ]

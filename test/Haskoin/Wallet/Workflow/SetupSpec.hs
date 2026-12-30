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

import Control.Exception (finally)
import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.TestUtils (underUmask)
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
    -- is set up. One line that shows btc is enough: every other default
    -- applies.
    it "runs once a configuration file is there, even one of a line written by hand" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        writeFile (configOf home) "host-btc = \"offline\"\n"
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

-- | Plain hw in a home where the configuration file could not be written,
-- or may be there already, out of the reach of hw.
-- The setup says so before its first question, and the user types no
-- answer for nothing: the answers are typed, and none is read.
unwritableSpec :: Spec
unwritableSpec =
  describe "Plain hw, where the configuration file could not be written or reached" $ do
    it "is refused before the first question when a directory has the name of the file" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        createDirectory (configOf home)
        run <- hw home [] ["", "", "", "", "", ""]
        (runExit run, runOut run, unwrapped (runErr run))
          `shouldBe` (ExitFailure 1, "", "The configuration file " <> Text.pack (configOf home) <> " could not be read, since it is a directory and not a file")

    it "is refused before the first question when a file has the name of the directory ~/.hw" $
      withNewHome $ \home -> do
        writeFile (home </> ".hw") ""
        run <- hw home [] ["", "", "", "", "", ""]
        (runExit run, runOut run, unwrapped (runErr run))
          `shouldBe` (ExitFailure 1, "", "The configuration file " <> Text.pack (configOf home) <> " could not be read, since " <> Text.pack (home </> ".hw") <> " is a file and not a directory")

    -- hw is set up there, and its user must not set it up again
    it "is refused before the first question when hw may not open the ~/.hw of a valid configuration, which stays as it was" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        writeFile (configOf home) "host-btc = \"offline\"\n"
        setFileMode (home </> ".hw") 0o600
        run <- hw home [] ["", "", "", "", "", ""] `finally` setFileMode (home </> ".hw") 0o700
        (runExit run, runOut run, unwrapped (runErr run))
          `shouldBe` (ExitFailure 1, "", "The configuration file " <> Text.pack (configOf home) <> " could not be read, since hw has no permission to open the directory " <> Text.pack (home </> ".hw"))
        readFile (configOf home) `shouldReturn` "host-btc = \"offline\"\n"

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

    -- The database is on a drive that is not mounted: hw is in use there
    it "is refused before the first question when the database links to nothing, which is named" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        createDirectory (home </> "drive")
        createFileLink (home </> "drive" </> "portfolios.sqlite") (home </> ".hw" </> "portfolios.sqlite")
        run <- hw home [] ["", "", "", "", "", ""]
        (runExit run, runOut run, unwrapped (runErr run))
          `shouldBe` (ExitFailure 1, "", Text.pack ("The database " <> (home </> ".hw" </> "portfolios.sqlite") <> " links to " <> (home </> "drive" </> "portfolios.sqlite") <> ", which does not exist. If it is on a drive, mount the drive and try again."))

{- Typed answers -}

-- | The keys the setup sets in a configuration file, with the version
-- every file of hw sets, when no journal was asked for: the default
-- network, the default type and the key of each network shown, with its
-- server, are given
setUpWith :: Text -> Text -> [(Text, Text)] -> Map.Map Text Toml.Value
setUpWith defaultNetwork defaultType servers =
  Map.fromList $
    [ ("version", Toml.Integer 1),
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

-- | The key of the server of a network, set to the indexer of hw
localOn :: Text -> (Text, Text)
localOn name = ("host-" <> name, "local")

-- The input of hw is no terminal here: each question is a line to type.
-- The four questions come first, then where hw learns about the chain:
-- Enter takes the indexer of hw, for every network it runs on.
typedSpec :: Spec
typedSpec =
  describe "Plain hw, where it was never set up, with its answers typed" $ do
    it "writes the networks to show, the default network and the default type that were typed" $
      withNewHome $ \home -> do
        _ <- hw home [] ["btc btctest4", "btctest4", "bip84", "no", ""]
        configKeysOf home `shouldReturn` setUpWith "btctest4" "bip84" [localOn "btc", localOn "btctest4"]

    it "takes btc and bch, btc, bip44, no journal and the indexer of hw for btc and bch, for five empty lines" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", ""]
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [localOn "btc", localOn "bch"]

    it "turns the journal for ledger on when yes is typed for the fourth question" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "yes", ""]
        configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    -- Every other yes or no question of hw takes y, in any case
    it "turns the journal on for y and for Yes, as the other yes or no questions take them" $
      forM_ ["y", "Y", "Yes", "YES"] $ \typed ->
        withNewHome $ \home -> do
          _ <- hw home [] ["", "", "", typed, ""]
          configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    it "keeps no journal for n and for NO" $
      forM_ ["n", "N", "NO"] $ \typed ->
        withNewHome $ \home -> do
          _ <- hw home [] ["", "", "", typed, ""]
          configKeyOf home "journal" `shouldReturn` Just (Toml.Bool False)

    it "takes its five first answers in capitals" $
      withNewHome $ \home -> do
        _ <- hw home [] ["BTC BTCTEST4", "BTCTEST4", "BIP84", "NO", "INDEXER"]
        configKeysOf home `shouldReturn` setUpWith "btctest4" "bip84" [localOn "btc", localOn "btctest4"]

    it "does not take maybe for the journal: it asks again, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "maybe", "yes", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of no, yes, or nothing for no\n"
        configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    -- hw always has a default network and a default type
    it "does not take none for the default network: it asks again, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "none", "bch", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of btc, bch, or nothing for btc\n"
        configKeysOf home `shouldReturn` setUpWith "bch" "bip44" [localOn "btc", localOn "bch"]

    it "does not take none for the default type: it asks again, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "none", "bip84", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of bip44, bip84, or nothing for bip44\n"
        configKeysOf home `shouldReturn` setUpWith "btc" "bip84" [localOn "btc", localOn "bch"]

    it "exits with success" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", ""]
        runExit run `shouldBe` ExitSuccess

    -- The lines are those of a terminal 80 columns wide
    it "says what it wrote, in which file, how to change it later, and what to run next" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc btctest4", "btctest4", "bip84", "no", ""]
        runOut run
          `shouldBe` Text.unlines
            [ "hw is set up. Your settings were written to " <> Text.pack (configOf home),
              "default-network: btctest4",
              "default-type   : bip84",
              "journal        : false",
              "host-btc       : local",
              "host-btctest4  : local",
              "",
              "To change them later, run hw setconfig, or edit that file. It lists every",
              "setting of hw, with its default.",
              "",
              "Next, create a wallet, with a new mnemonic to write down:",
              "  hw newportfolio",
              "Or create the wallet of a mnemonic you have already:",
              "  hw newportfolio --existing",
              "Then start the indexer of btc, which downloads its chain:",
              "  hw startindexer --network btc",
              "Then start the indexer of btctest4, which downloads its chain:",
              "  hw startindexer --network btctest4",
              "To see what else hw does:",
              "  hw --help"
            ]

    it "asks its questions on the error output, each with its default in brackets" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", ""]
        filter (Text.isSuffixOf "] ") (Text.lines (runErr run))
          `shouldBe` [ "Networks to show, separated by spaces [btc bch] ",
                       "Default network: btc or bch [btc] ",
                       "Default type of address: bip44 or bip84 [bip44] ",
                       "Keep a journal for ledger: no or yes [no] ",
                       "The chain from: indexer or servers [indexer] "
                     ]

    it "explains each question before it asks it" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", ""]
        filter (\line -> any (`Text.isPrefixOf` line) ["1. ", "2. ", "3. ", "4. ", "5. ", "6. "]) (Text.lines (runErr run))
          `shouldBe` [ "1. Which networks do you work with?",
                       "2. Which network is the default?",
                       "3. Which type of address is the default?",
                       "4. Should hw keep a journal for ledger, the accounting program?",
                       "5. Where does hw learn about the chain?"
                     ]

    it "says before the first question that a few questions set hw up" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "A few questions set it up"

    -- The lines are those of a terminal 80 columns wide
    it "says where the journal will be, below the settings, when a journal was asked for" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "yes", ""]
        take 4 (drop 3 (Text.lines (runOut run)))
          `shouldBe` [ "journal        : true",
                       "host-btc       : local",
                       "host-bch       : local",
                       "Your next command writes the journal for ledger to " <> Text.pack (home </> ".hw" </> "portfolios.ledger")
                     ]

    -- The new home has no wallet, so the journal holds its two comments
    it "has the next command write the journal that was asked for" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "yes", ""]
        _ <- hw home ["portfolios"] []
        Text.lines <$> Text.IO.readFile (home </> ".hw" </> "portfolios.ledger")
          `shouldReturn` [ "; The transactions of every portfolio of hw on the chain, as a journal for ledger.",
                           "; hw writes this file whole each time. Do not edit it: your changes would be lost."
                         ]

    -- The default network must be one hw shows
    it "offers the networks just chosen, and no other, as the default network" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch btctest4", "", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Default network: bch or btctest4 [bch] "

    it "asks again for a default network that is none of those chosen, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch btctest4", "btc", "btctest4", "", "", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of bch, btctest4, or nothing for bch\n"
        configKeysOf home `shouldReturn` setUpWith "btctest4" "bip44" [localOn "bch", localOn "btctest4"]

    -- One network chosen is the only default network there can be. The
    -- three lines after the first are the type, the journal and where hw
    -- learns about the chain.
    it "asks nothing about the default network when one network is chosen, and writes that network as the default" $
      withNewHome $ \home -> do
        _ <- hw home [] ["bch", "", "", ""]
        configKeysOf home `shouldReturn` setUpWith "bch" "bip44" [localOn "bch"]

    it "has no line to type for the default network when one network is chosen" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch", "", "", ""]
        filter (Text.isSuffixOf "] ") (Text.lines (runErr run))
          `shouldBe` [ "Networks to show, separated by spaces [btc bch] ",
                       "Default type of address: bip44 or bip84 [bip44] ",
                       "Keep a journal for ledger: no or yes [no] ",
                       "The chain from: indexer or servers [indexer] "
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
                       "5. Where does hw learn about the chain?"
                     ]

    it "names the one network chosen as the default network in what it wrote" $
      withNewHome $ \home -> do
        run <- hw home [] ["bch", "", "", ""]
        take 1 (drop 1 (Text.lines (runOut run))) `shouldBe` ["default-network: bch"]

    -- btc alone is chosen in the end, so the three lines after it are
    -- the type, the journal and where hw learns about the chain
    it "asks again for the networks when one typed is no network, naming those there are" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc doge", "btc", "", "", ""]
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "\"doge\" is none of btc, bch, btctest, btctest4, btcreg, bchtest3, bchtest4, bchreg "
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [localOn "btc"]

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

    -- The networks, the type and the journal, and no answer to where hw
    -- learns about the chain: hw does not take the indexer without one
    it "writes nothing when the input ends before it says where hw learns about the chain" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc", "bip84", "no"]
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isSuffixOf "Cancelled: the input ended before the answer\n"
        doesPathExist (home </> ".hw") `shouldReturn` False

    -- The networks, the type, the journal and servers, and no server for
    -- btc: hw does not take the public server without an answer
    it "writes nothing when the input ends before the server of a network chosen" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc", "bip84", "no", "servers"]
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isSuffixOf "Cancelled: the input ended before the answer\n"
        doesPathExist (home </> ".hw") `shouldReturn` False

    -- A line that proposes the public server of btctest4 is a comment:
    -- hw asks that server nothing until the user removes the #
    it "keeps every setting it did not ask about as a comment of the file" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", ""]
        written <- Text.lines <$> Text.IO.readFile (configOf home)
        filter (`elem` ["# gap = 20", "# unit = \"btc\"", "# host-btctest4 = \"https://api.haskoin.com/btctest4/\"", "# host-btcreg = \"none\""]) written
          `shouldBe` ["# host-btctest4 = \"https://api.haskoin.com/btctest4/\"", "# host-btcreg = \"none\"", "# unit = \"btc\"", "# gap = 20"]

    it "sets hw up: the next command runs with what was chosen" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "bch", "bip84", "", ""]
        run <- hw home ["showconfig", "--network", "--type"] []
        runOut run `shouldBe` "default-network: bch\ndefault-type   : bip84\nRead from " <> Text.pack (configOf home) <> "\n"

    -- The setup ends by naming this command. The new home has no wallet,
    -- so the wallet of the mnemonic is the first one. No network has a
    -- server, so that hw asks none.
    it "leaves hw ready for the command it names next: newportfolio --existing creates the first wallet" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "servers", "offline", "offline"]
        run <- hw home ["newportfolio", "--existing"] seedTwice
        take 1 (Text.lines (runOut run)) `shouldBe` ["Created portfolio0 of wallet0"]

    -- With a configuration file, plain hw asks for the help of hw
    it "asks nothing the second time: plain hw then shows its help, and leaves the file as it is" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "bch", "", "", ""]
        again <- hw home [] ["btc", "btc", "bip84", "yes", ""]
        runOut again `shouldSatisfy` Text.isPrefixOf "\n▁ ▄ ▄ ▁ ▄ ▁ ▁ ▁\n▁ ▄ ▄ ▄ ▁ ▄ ▄ ▄  hw\n\nhw is a BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash."
        configKeysOf home `shouldReturn` setUpWith "bch" "bip44" [localOn "btc", localOn "bch"]

    -- hw leaves the mode of a ~/.hw that is there as it is
    it "warns after its last output when ~/.hw was there already, open to other users" $
      withNewHome $ \home -> do
        createDirectory (home </> ".hw")
        setFileMode (home </> ".hw") 0o755
        run <- hw home [] ["", "", "", "", ""]
        runExit run `shouldBe` ExitSuccess
        unwrappedParagraphs (runErr run)
          `shouldSatisfy` Text.isSuffixOf (openToOthersIn (home </> ".hw") "755")

    -- The setup makes ~/.hw for its owner alone, whatever the umask lets
    it "gives no warning about the mode of the ~/.hw it creates" $
      withNewHome $ \home -> underUmask 0o022 $ do
        run <- hw home [] ["", "", "", "", ""]
        runErr run `shouldNotSatisfy` Text.isInfixOf "Other users of this computer"

    it "is refused before its first question when ~/.hw links to a directory that is not there" $
      withNewHome $ \home -> do
        createDirectoryLink (home </> "drive") (home </> ".hw")
        run <- hw home [] ["", "", "", "", ""]
        unwrapped (runErr run)
          `shouldBe` Text.pack ("The directory " <> (home </> ".hw") <> " links to " <> (home </> "drive") <> ", which does not exist. If it is on a drive, mount the drive and try again.")

{- The server of each network chosen -}

-- A server sees the addresses hw asks it about. So hw asks a server only
-- when the configuration file names it, and the setup is where the user
-- says which one: the indexer of hw, the public server, proposed for the
-- networks it has, a server of their own, or offline for no server.
serverSpec :: Spec
serverSpec = do
  describe "Where hw learns about the chain, in the setup with its answers typed" $ do
    it "says what the indexer needs on the drive for the default network: 22 GB for the node and 9 GB for the index on btc" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", ""]
        -- The explanation is indented and wrapped: its words are compared
        Text.unwords (Text.words (runErr run))
          `shouldSatisfy` Text.isInfixOf "needs room on the drive: 22 GB for the node and 9 GB for the index on btc."

    it "asks the server of a network the indexer does not run on, after the indexer was chosen" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc btctest", "", "", "", "", ""]
        filter (Text.isSuffixOf "] ") (Text.lines (runErr run))
          `shouldContain` ["The chain from: indexer or servers [indexer] ", "Server of btctest, or offline [offline] "]
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [localOn "btc", ("host-btctest", "offline")]

    -- The indexer does not run on btctest: the fifth question is its server
    it "does not ask where hw learns about the chain when no network chosen has the indexer" $
      withNewHome $ \home -> do
        run <- hw home [] ["btctest", "", "", ""]
        filter (Text.isPrefixOf "5. ") (Text.lines (runErr run)) `shouldBe` ["5. Which server does hw ask about btctest?"]
        configKeysOf home `shouldReturn` setUpWith "btctest" "bip44" [("host-btctest", "offline")]

    it "asks again for an answer that is neither indexer nor servers, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc", "", "", "both", "servers", ""]
        runErr run `shouldSatisfy` Text.isInfixOf "Type one of indexer, servers, or nothing for indexer\n"
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [publicBtc]

  describe "The server of each network, in the setup with its answers typed" $ do
    it "is asked for each network chosen, in their order, once servers are chosen" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc bchtest4 btcreg", "", "", "", "servers", "", "", ""]
        filter (Text.isPrefixOf "Server of ") (Text.lines (runErr run))
          `shouldBe` [ "Server of btc, local or offline [https://api.haskoin.com/btc/] ",
                       "Server of btcreg, local or offline [offline] ",
                       "Server of bchtest4, local or offline [https://api.haskoin.com/bchtest4/] "
                     ]

    it "is the address typed, for a user with a haskoin-store of their own" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "servers", "http://localhost:3000/", "http://localhost:3001/"]
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [("host-btc", "http://localhost:3000/"), ("host-bch", "http://localhost:3001/")]

    -- A computer that signs offline asks no server
    it "is offline when offline is typed, and the file says so" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "servers", "", "offline"]
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [publicBtc, ("host-bch", "offline")]

    -- The networks to hide are those left out of the first question
    it "is not none: it asks again, says how to hide the network, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", "servers", "", "none", ""]
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The word none hides a network. To hide bch, leave it out of the networks of the first question"
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [publicBtc, publicBch]

    it "is the indexer of hw when local is typed" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "servers", "local", ""]
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [localOn "btc", publicBch]

    -- btctest4 is not chosen. The public server has it, and hw must not
    -- ask it about a network the user did not choose.
    it "is not set for a network that was not chosen: hw hides it, and asks no server about it" $
      withNewHome $ \home -> do
        _ <- hw home [] ["", "", "", "", "servers", "", ""]
        configKeyOf home "host-btctest4" `shouldReturn` Nothing

    -- The public server has no regtest chain
    it "starts on offline for a network the public server does not have, and ends with the command that names its server" $
      withNewHome $ \home -> do
        run <- hw home [] ["btcreg", "", "", "servers", ""]
        configKeysOf home `shouldReturn` setUpWith "btcreg" "bip44" [("host-btcreg", "offline")]
        Text.lines (runOut run)
          `shouldContain` ["btcreg has no server. To sync it, name its haskoin-store:", "  hw setconfig --host btcreg=URL"]

    it "says where the public server of the network is, and that the server sees the addresses hw asks about" $
      withNewHome $ \home -> do
        run <- hw home [] ["", "", "", "", "servers", "", ""]
        -- The explanation is indented and wrapped: its words are compared
        let said = Text.unwords (Text.words (runErr run))
        said `shouldSatisfy` Text.isInfixOf "The server sees the addresses hw asks about."
        said `shouldSatisfy` Text.isInfixOf "The public server of bch is https://api.haskoin.com/bch/."

    -- hw can send a request to a web address only
    it "is asked again when what is typed is no web address, and takes the next answer" $
      withNewHome $ \home -> do
        run <- hw home [] ["btc", "", "", "servers", "localhost:3000", "http://localhost:3000/"]
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "Type the address of a server, which starts with http:// or https://, local for the indexer of hw, or offline for no server"
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [("host-btc", "http://localhost:3000/")]

{- Keys on a terminal -}

-- | What a menu shows last, once it is ready for keys
menuShown :: Text
menuShown = "Enter confirms."

-- The input and the error output of hw are a terminal here: each of the
-- five first questions is a menu, and the server of a network is a line
-- to type, which Enter leaves as proposed. Down is the escape sequence of
-- its arrow key. The colours are off, so that the rows read as text.
keyboardSpec :: Spec
keyboardSpec =
  describe "Plain hw, where it was never set up, on a terminal" $ do
    let atKeyboard home = hwAtKeyboard [("NO_COLOR", "1")] home []
        enter = "\r"
        down = "\ESC[B"
        -- Enter on each of the five menus: the indexer of hw for btc and bch
        allEnter = replicate 5 (menuShown, enter)
    it "takes btc and bch, btc, bip44 and the indexer of hw when Enter is pressed on each menu" $
      withNewHome $ \home -> do
        _ <- atKeyboard home allEnter
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [localOn "btc", localOn "bch"]

    -- The server of a network has no menu: no list holds the servers
    -- there are. The address is typed after the last menu, whose second
    -- row is servers.
    it "takes the server typed for a network after the five menus, and the one proposed for Enter" $
      withNewHome $ \home -> do
        _ <-
          atKeyboard
            home
            ( replicate 4 (menuShown, enter)
                <> [ (menuShown, down <> enter),
                     ("Server of btc, local or offline [https://api.haskoin.com/btc/] ", "http://localhost:3000/" <> enter),
                     ("Server of bch, local or offline [https://api.haskoin.com/bch/] ", enter)
                   ]
            )
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [("host-btc", "http://localhost:3000/"), publicBch]

    -- The fourth menu lists no, then yes
    it "turns the journal for ledger on when Enter is pressed on yes in the fourth menu" $
      withNewHome $ \home -> do
        _ <- atKeyboard home [(menuShown, enter), (menuShown, enter), (menuShown, enter), (menuShown, down <> enter), (menuShown, enter)]
        configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    -- Down to bch and Space unchecks it. Down to btctest and Space checks
    -- it. The second menu then lists btc and btctest, and the third bip44
    -- and bip84. Enter on the fourth takes no journal, and on the fifth
    -- the indexer, which does not run on btctest: its server is asked.
    it "checks and unchecks networks with Space, and picks the row the arrow keys moved to" $
      withNewHome $ \home -> do
        _ <-
          atKeyboard
            home
            [ (menuShown, down <> " " <> down <> " " <> enter),
              (menuShown, down <> enter),
              (menuShown, down <> enter),
              (menuShown, enter),
              (menuShown, enter),
              ("Server of btctest, or offline [", enter)
            ]
        configKeysOf home `shouldReturn` setUpWith "btctest" "bip84" [localOn "btc", ("host-btctest", "offline")]

    -- The lists have no row past their last network or type
    it "keeps the cursor on the last row of a list when Down is pressed there" $
      withNewHome $ \home -> do
        _ <-
          atKeyboard
            home
            [ (menuShown, enter),
              (menuShown, down <> down <> down <> enter),
              (menuShown, down <> down <> down <> enter),
              (menuShown, enter),
              (menuShown, enter)
            ]
        configKeysOf home `shouldReturn` setUpWith "bch" "bip84" [localOn "btc", localOn "bch"]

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
    -- default network has no menu: three menus follow, the type, the
    -- journal and where hw learns about the chain.
    it "does not take Enter with no network checked: it says to check one, and waits" $
      withNewHome $ \home -> do
        run <-
          atKeyboard
            home
            [ (menuShown, " " <> down <> " " <> enter),
              ("Check at least one network: press Space on its row.", " " <> enter),
              (menuShown, enter),
              (menuShown, enter),
              (menuShown, enter)
            ]
        runErr run `shouldSatisfy` Text.isInfixOf "Check at least one network: press Space on its row."
        configKeysOf home `shouldReturn` setUpWith "bch" "bip44" [localOn "bch"]

    -- Down to bch and Space unchecks it: btc alone is checked. Three menus
    -- follow, the type, the journal and where hw learns about the chain.
    it "shows no menu for the default network when one network is checked, and says which network it is" $
      withNewHome $ \home -> do
        run <- atKeyboard home [(menuShown, down <> " " <> enter), (menuShown, enter), (menuShown, enter), (menuShown, enter)]
        runErr run `shouldSatisfy` Text.isInfixOf "   btc, the only network hw shows.\r\n"
        configKeysOf home `shouldReturn` setUpWith "btc" "bip44" [localOn "btc"]

    -- ESC [ n F moves the cursor up n lines, and ESC [ 0 J clears the
    -- screen from there. The checklist is 8 networks, an empty line and
    -- its keys: 10 lines. Each of the four lists is 2 rows and the same
    -- two lines: 4 lines.
    it "leaves the answer to each question where its menu was, the menu erased" $
      withNewHome $ \home -> do
        run <- atKeyboard home [(menuShown, enter), (menuShown, down <> enter), (menuShown, enter), (menuShown, enter), (menuShown, enter)]
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[10F\ESC[0J\ESC[?25h   btc, bch\r\n"
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[4F\ESC[0J\ESC[?25h   bch\r\n"
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[4F\ESC[0J\ESC[?25h   bip44\r\n"
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[4F\ESC[0J\ESC[?25h   no\r\n"
        runErr run `shouldSatisfy` Text.isInfixOf "\ESC[4F\ESC[0J\ESC[?25h   indexer\r\n"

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
        take 4 (Text.lines (runOut run))
          `shouldBe` [ "hw is set up. Your settings were written to " <> Text.pack (configOf home),
                       "default-network: btc",
                       "default-type   : bip44",
                       "journal        : false"
                     ]

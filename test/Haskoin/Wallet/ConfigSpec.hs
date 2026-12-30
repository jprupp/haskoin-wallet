{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The configuration file of hw: the file hw writes, what its keys
-- take and what they refuse, its version, the keys that say where a
-- command works, the networks hw shows, the table that gives tags an
-- account of the journal, the data directory around the
-- file, which may be a link to a directory elsewhere, the first file of
-- a directory, which the setup writes, and the keys a command changes in
-- it
module Haskoin.Wallet.ConfigSpec (spec) where

import Control.Exception (finally)
import Control.Monad.Except (runExceptT)
import qualified Data.ByteString as BS
import Data.Default (def)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Haskoin (bch, bchRegTest, bchTest3, bchTest4, btc, btcRegTest, btcTest4)
import Haskoin.Wallet.Amounts (AmountUnit (..))
import Haskoin.Wallet.Config
import Haskoin.Wallet.Config.View (View (..))
import Haskoin.Wallet.Failure (Reason (InvalidConfig, NotSetUp), failureBecause, failureSaying)
import Haskoin.Wallet.FileIO (checkDirectoryLink)
import Haskoin.Wallet.Keys (AccountKind (..))
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils (configIn, configWith, inScratchDirectory, kycTag, rentTag)
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import System.Directory (createDirectory, createDirectoryLink, createFileLink, doesDirectoryExist, doesFileExist, doesPathExist)
import System.FilePath ((</>))
import System.Posix.Files (createNamedPipe, setFileMode)
import Test.Hspec
import Text.RawString.QQ (r)
import qualified Toml

spec :: Spec
spec = do
  newFileSpec
  keySpec
  versionSpec
  defaultsSpec
  shownNetworksSpec
  sameServerSpec
  journalAccountsSpec
  directorySpec
  firstFileSpec
  changeSpec

-- | The file of every setting as a comment, which the setup starts from
newFileSpec :: Spec
newFileSpec =
  describe "The configuration file hw writes" $ do
    it "shows every setting in a comment: what it is for, the values it takes and its default" $
      newConfigFile `shouldBe` newFile

    it "sets nothing but its version, so it reads as the default configuration, without a key hw does not know" $
      configOfText newFile `shouldBe` Right (def, [])

    -- hw refuses it until the setup, or the user, names a network
    it "shows no network, so that hw refuses it as the file it runs on" $
      configOfFile newFile
        `shouldBe` Left "since it shows no network: no key such as \"host-btc\" names a server, \"local\" or \"offline\". Add a line for each network you work with, as in:\n  host-btc = \"offline\""

    -- A server sees the addresses hw asks it about. The file proposes the
    -- public server on four lines, and each is a comment.
    it "names no server that hw asks: no network has a server until the user gives it one" $
      (\(cfg, _) -> networkHost cfg <$> [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTestnet3, AnyNetwork btcTest4, AnyNetwork btcRegTest, AnyNetwork bchTest3, AnyNetwork bchTest4, AnyNetwork bchRegTest]) <$> configOfText newFile
        `shouldBe` Right [Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing]

    -- The lines of the file that show a setting, with the # before each
    -- one removed. The four lines that propose the public server are no
    -- default: without their #, hw asks the public server about these
    -- four networks.
    it "shows each setting on a line that sets its default once the # before it is removed, but for the public server it proposes for four networks" $
      configOfText everyDefaultSet
        `shouldBe` Right
          ( def
              { configHosts =
                  [ (AnyNetwork btc, ServedBy (ServerAt "https://api.haskoin.com/btc/")),
                    (AnyNetwork bch, ServedBy (ServerAt "https://api.haskoin.com/bch/")),
                    (AnyNetwork btcTestnet3, HiddenNetwork),
                    (AnyNetwork btcTest4, ServedBy (ServerAt "https://api.haskoin.com/btctest4/")),
                    (AnyNetwork btcRegTest, HiddenNetwork),
                    (AnyNetwork bchTest3, HiddenNetwork),
                    (AnyNetwork bchTest4, ServedBy (ServerAt "https://api.haskoin.com/bchtest4/")),
                    (AnyNetwork bchRegTest, HiddenNetwork)
                  ]
              },
            []
          )

keySpec :: Spec
keySpec =
  describe "A key of the configuration file" $ do
    it "takes its default when missing, so an empty file is the default configuration" $
      decodeConfig "" `shouldBe` Right def

    it "sets its value alone, the others keeping their defaults" $
      decodeConfig "gap = 30" `shouldBe` Right def {configGap = 30}

    it "may have a comment after its value" $
      decodeConfig "gap = 30  # my old wallet used many addresses" `shouldBe` Right def {configGap = 30}

    it "sets nothing on a line that starts with #, which is a comment" $
      decodeConfig "# gap = 30" `shouldBe` Right def

    it "sets the address of the server hw asks about one network" $
      (`networkHost` btcRegTest) <$> decodeConfig "host-btcreg = \"http://localhost:3000/\"" `shouldBe` Right (Just "http://localhost:3000/")

    it "leaves the servers of the other networks as they were" $
      (`networkHost` bch) <$> decodeConfig "host-bch = \"http://localhost:3001/\"\nhost-btcreg = \"http://localhost:3000/\"" `shouldBe` Right (Just "http://localhost:3001/")

    -- The public server has btc, and it sees the addresses hw asks about.
    -- A user who removes the key of btc must not go on asking it.
    it "gives no server to a network whose key the file does not have, one of the public server too" $
      (`networkHost` btc) <$> decodeConfig "host-btcreg = \"http://localhost:3000/\"" `shouldBe` Right Nothing

    it "gives a network the public server only when its key names it" $
      (`networkHost` btc) <$> decodeConfig "host-btc = \"https://api.haskoin.com/btc/\"" `shouldBe` Right (Just "https://api.haskoin.com/btc/")

    it "gives no server to a network whose key is the word none, as when the key is missing" $
      (`networkHost` btc) <$> decodeConfig "host-btc = \"none\"" `shouldBe` Right Nothing

    -- The indexer that hw runs on this computer answers at a port of its own
    it "gives a network the indexer of hw when its key is the word local, in any case" $
      ((`networkServer` btc) <$> decodeConfig "host-btc = \"local\"", (`networkServer` bch) <$> decodeConfig "host-bch = \"Local\"")
        `shouldBe` (Right (Just LocalIndexer), Right (Just LocalIndexer))

    it "asks the indexer of hw at its address on this computer, the port of its network" $
      ((`networkHost` btc) <$> decodeConfig "host-btc = \"local\"", (`networkHost` bchRegTest) <$> decodeConfig "host-bchreg = \"local\"")
        `shouldBe` (Right (Just "http://127.0.0.1:3100/"), Right (Just "http://127.0.0.1:3105/"))

    -- haskoin-indexer has no node of testnet3
    it "cannot be the indexer of hw on testnet3, which it does not run on" $
      decodeConfig "host-btctest = \"local\""
        `shouldBe` Left "at line 1: the key \"host-btctest\" is \"local\", but the indexer of hw does not run on btctest. It runs on btc, bch, btctest4, bchtest4, btcreg and bchreg."

    it "cannot be an address of the server that is not a text" $
      decodeConfig "host-btc = 3000"
        `shouldBe` Left "at line 1: the key \"host-btc\" must be the address of a server, which starts with http:// or https://, \"local\" for the indexer of hw, \"offline\" to show the network without a server, or \"none\" to hide it"

    it "names no indexer of hw in its refusal on testnet3, where the indexer does not run" $
      decodeConfig "host-btctest = 3000"
        `shouldBe` Left "at line 1: the key \"host-btctest\" must be the address of a server, which starts with http:// or https://, \"offline\" to show the network without a server, or \"none\" to hide it"

    -- hw can send a request to a web address only
    it "cannot be an address of the server without http:// or https://" $
      decodeConfig "gap = 20\nhost-bch = \"localhost:3000\""
        `shouldBe` Left "at line 2: the key \"host-bch\" must be the address of a server, which starts with http:// or https://, \"local\" for the indexer of hw, \"offline\" to show the network without a server, or \"none\" to hide it"

    -- A line break of the address would start a line of its own in each
    -- message that names the store
    it "cannot be an address of the server with a line break" $
      decodeConfig "gap = 20\nhost-btc = \"http://127.0.0.1:3000/x\\nError:\""
        `shouldBe` Left "at line 2: the key \"host-btc\" must be the address of a server, which starts with http:// or https://, \"local\" for the indexer of hw, \"offline\" to show the network without a server, or \"none\" to hide it"

    it "cannot be an address of the server with a tab, a carriage return or an escape character" $
      map (fmap (`networkHost` btc) . decodeConfig) ["host-btc = \"http://127.0.0.1:3000/a\\tb\"", "host-btc = \"http://127.0.0.1:3000/a\\rb\"", "host-btc = \"http://127.0.0.1:3000/a\\u001bb\""]
        `shouldBe` replicate 3 (Left "at line 1: the key \"host-btc\" must be the address of a server, which starts with http:// or https://, \"local\" for the indexer of hw, \"offline\" to show the network without a server, or \"none\" to hide it")

    -- U+00A0 and U+3000 look like the space of a web page and of CJK text
    it "cannot be an address of the server with a no-break space or an ideographic space" $
      map (fmap (`networkHost` btc) . decodeConfig) ["host-btc = \"http://127.0.0.1:3000/a\\u00a0b\"", "host-btc = \"http://127.0.0.1:3000/a\\u3000b\""]
        `shouldBe` replicate 2 (Left "at line 1: the key \"host-btc\" must be the address of a server, which starts with http:// or https://, \"local\" for the indexer of hw, \"offline\" to show the network without a server, or \"none\" to hide it")

    -- hw sends no user and no password to a server, and would show the
    -- password in each message that names the store
    it "cannot be an address of the server with a user and a password, and says that hw does not send them" $
      decodeConfig "host-btc = \"http://alice:secret@127.0.0.1:3000/\""
        `shouldBe` Left "at line 1: the key \"host-btc\" holds a user or a password, which hw does not send to a server"

    it "cannot be an address of the server with a user and no password" $
      decodeConfig "host-btc = \"https://alice@store.example.org/btc/\""
        `shouldBe` Left "at line 1: the key \"host-btc\" holds a user or a password, which hw does not send to a server"

    -- Only the part before the path names a user (RFC 3986, 3.2)
    it "takes an address of the server with an @ in its path or its parameters" $
      map (fmap (`networkHost` btc) . decodeConfig) ["host-btc = \"http://127.0.0.1:3000/a@b/\"", "host-btc = \"http://127.0.0.1:3000?to=a@b\""]
        `shouldBe` [Right (Just "http://127.0.0.1:3000/a@b/"), Right (Just "http://127.0.0.1:3000?to=a@b")]

    -- The key of every network, before each network had a server of its own
    it "leaves aside the key host without a network, as a key hw does not know" $
      snd <$> configOfText "host = \"http://localhost:3000/\"" `shouldBe` Right ["host"]

    it "sets the number of parallel requests" $
      configParallelRequests <$> decodeConfig "parallel-requests = 2" `shouldBe` Right 2

    -- For a user who counts in satoshis: the amounts are shown in them, and
    -- read in them when typed without a unit
    it "sets the unit of the amounts when --unit is not given" $
      configUnit <$> decodeConfig "unit = \"sat\"" `shouldBe` Right UnitSatoshi

    it "names a unit as --unit does, by its plural too, in any case" $
      configUnit <$> decodeConfig "unit = \"Bits\"" `shouldBe` Right UnitBit

    -- The key is one for every network: bch asks for whole coins, as btc
    -- does, and each network shows them under its own name
    it "takes bch for the unit, the whole coin of Bitcoin Cash" $
      configUnit <$> decodeConfig "unit = \"bch\"" `shouldBe` Right UnitBitcoinCash

    it "cannot be a unit hw does not know, and the refusal lists the units as they are typed" $
      decodeConfig "unit = \"mbtc\""
        `shouldBe` Left "at line 1: the key \"unit\" must be a unit: \"btc\", \"bch\", \"bit\", \"sat\""

    -- For a user who always wants a table: the listings show one without
    -- --tabular
    it "sets the view of the listings when no option asks for one" $
      configListingView <$> decodeConfig "listing-view = \"tabular\"" `shouldBe` Right Table

    it "names each view as the option that asks for it does" $ do
      configListingView <$> decodeConfig "listing-view = \"compact\"" `shouldBe` Right Compact
      configListingView <$> decodeConfig "listing-view = \"verbose\"" `shouldBe` Right Verbose

    -- "table" is what the help calls the view, but not its name
    it "cannot be a view hw does not know, naming the views it knows" $
      decodeConfig "listing-view = \"table\""
        `shouldBe` Left "at line 1: the key \"listing-view\" must be a view: \"compact\", \"verbose\", \"tabular\""

    it "lists the rows of the listings in their usual order unless the file says otherwise" $
      configListingReverse <$> decodeConfig "" `shouldBe` Right False

    -- For a user who always reads the oldest transaction first
    it "lists the rows of the listings in the reverse order when the file says so" $
      configListingReverse <$> decodeConfig "listing-reverse = true" `shouldBe` Right True

    it "cannot reverse the listings by anything but true or false" $
      decodeConfig "listing-reverse = \"yes\""
        `shouldBe` Left "at line 1: the key \"listing-reverse\" must be true or false"

    it "cannot be a gap of zero, which would refuse every new address" $
      decodeConfig "gap = 0"
        `shouldBe` Left "at line 1: the key \"gap\" must be a whole number from 1 to 1000"

    it "cannot be zero requests at a time, which would send none" $
      decodeConfig "parallel-requests = 0"
        `shouldBe` Left "at line 1: the key \"parallel-requests\" must be a whole number from 1 to 100"

    -- A sync looks at this many addresses of each chain of each account,
    -- so a gap in the billions never ends (finding J-14 of the usability
    -- review of 0.10)
    it "cannot be a gap above 1000, which a sync would never finish looking at" $
      decodeConfig "gap = 1001"
        `shouldBe` Left "at line 1: the key \"gap\" must be a whole number from 1 to 1000"

    it "can be a gap of 1000, the largest" $
      configGap <$> decodeConfig "gap = 1000" `shouldBe` Right 1000

    it "cannot be the gap of four billion addresses that made a sync run without end" $
      decodeConfig "gap = 4294967296"
        `shouldBe` Left "at line 1: the key \"gap\" must be a whole number from 1 to 1000"

    -- No server takes that many, and the largest number a file can hold
    -- made a sync take all the memory of the computer (finding J-13)
    it "cannot be more than 100 requests at a time" $
      decodeConfig "parallel-requests = 101"
        `shouldBe` Left "at line 1: the key \"parallel-requests\" must be a whole number from 1 to 100"

    it "can be 100 requests at a time, the most" $
      configParallelRequests <$> decodeConfig "parallel-requests = 100" `shouldBe` Right 100

    it "cannot be the nine billion billion requests at a time that took all the memory" $
      decodeConfig "parallel-requests = 9223372036854775807"
        `shouldBe` Left "at line 1: the key \"parallel-requests\" must be a whole number from 1 to 100"

    it "must be a number when its default is one" $
      decodeConfig "gap = \"twenty\""
        `shouldBe` Left "at line 1: the key \"gap\" must be a whole number from 1 to 1000"

    it "cannot be a count with decimals" $
      decodeConfig "gap = 20.5"
        `shouldBe` Left "at line 1: the key \"gap\" must be a whole number from 1 to 1000"

    it "turns the copies of the database off when false" $
      configAutoBackupDatabase <$> decodeConfig "autobackup-database = false" `shouldBe` Right False

    it "turns the copies of the labels off when false" $
      configAutoBackupLabels <$> decodeConfig "autobackup-labels = false" `shouldBe` Right False

    it "must be true or false when its default is one of them" $
      decodeConfig "autobackup-labels = \"no\""
        `shouldBe` Left "at line 1: the key \"autobackup-labels\" must be true or false"

    -- The journal tells the whole history in plain text, and most users
    -- never run ledger
    it "keeps no journal for ledger unless the file says otherwise" $
      configJournal <$> decodeConfig "" `shouldBe` Right False

    it "keeps a journal for ledger when the file says so" $
      configJournal <$> decodeConfig "journal = true" `shouldBe` Right True

    it "cannot turn the journal on by anything but true or false" $
      decodeConfig "journal = \"yes\""
        `shouldBe` Left "at line 1: the key \"journal\" must be true or false"

    -- The gap is on the third line of the file
    it "is refused with the line it is at" $
      decodeConfig "# My settings\nunit = \"sat\"\ngap = 0\n"
        `shouldBe` Left "at line 3: the key \"gap\" must be a whole number from 1 to 1000"

    it "cannot be set twice, and the refusal gives the line of the second time" $
      decodeConfig "gap = 30\ngap = 40\n"
        `shouldBe` Left "at line 2: the key \"gap\" is set twice"

    -- The word sat starts at the eighth character of the line
    it "cannot be a text without quotes, and the refusal says where the quotes go" $
      decodeConfig "unit = sat"
        `shouldBe` Left "at line 1, column 8: parse error: unexpected bare key. A text goes in quotes, as in \"btc\"."

    -- True starts at the nineteenth character of the line. The file
    -- itself says "Accepted: true, false".
    it "cannot be true or false with a capital, and the refusal says to write it in small letters" $
      decodeConfig "listing-reverse = True"
        `shouldBe` Left "at line 1, column 19: parse error: unexpected bare key. Write true or false in small letters."

    -- The line ends at its eleventh character, inside the text
    it "cannot be a text without its closing quote, and the refusal says the quote is missing" $
      decodeConfig "unit = \"sat\ngap = 30\n"
        `shouldBe` Left "at line 1, column 12: lexical error: unexpected end-of-line. A closing quote is missing."

    -- TOML also takes a text in single quotes. The line ends at its
    -- eleventh character, inside the text.
    it "cannot be a text in single quotes without its closing quote, and the refusal says the quote is missing" $
      decodeConfig "unit = 'sat\ngap = 30\n"
        `shouldBe` Left "at line 1, column 12: lexical error: unexpected end-of-line. A closing quote is missing."

    -- The quote after the backslash is a character of the text, so the
    -- text of 14 characters has no closing quote
    it "cannot be a text whose last quote follows a backslash, and the refusal says the quote is missing" $
      decodeConfig "unit = \"sa\\\"t\n"
        `shouldBe` Left "at line 1, column 14: lexical error: unexpected end-of-line. A closing quote is missing."

    -- The key has no value. The quote is in the comment, where it opens
    -- no text.
    it "gets no hint about a quote for a quote in a comment, on a line whose key has no value" $
      decodeConfig "gap = # say \"hi\n"
        `shouldBe` Left "at line 1, column 16: parse error: unexpected end-of-line"

    it "is told apart from a key hw does not know, which is left aside and named" $
      configOfText "gap = 30\ngaps = 5\n" `shouldBe` Right (def {configGap = 30}, ["gaps"])

    -- hw reads one table, journal-accounts, and no other
    it "is not in a table of another name: such a table is named as a key hw does not know" $
      configOfText "gap = 30\n\n[backups]\nkeep = 2\n" `shouldBe` Right (def {configGap = 30}, ["backups"])

-- | The key that says which format the file is in
versionSpec :: Spec
versionSpec =
  describe "The version of the configuration file" $ do
    it "is 1, a key hw knows" $
      configOfText "version = 1\ngap = 30\n" `shouldBe` Right (def {configGap = 30}, [])

    it "may be left out: the file then reads as version 1" $
      configOfText "gap = 30\n" `shouldBe` Right (def {configGap = 30}, [])

    it "cannot be higher: the file is in the format of a later hw, and is refused" $
      decodeConfig "version = 2\n"
        `shouldBe` Left "at line 1: the key \"version\" is 2, the format of a later hw. This hw reads version 1."

    -- A gap of zero is refused in a file of version 1. Here the file is
    -- of another format, where the key may mean something else.
    it "is looked at before any other key of the file" $
      decodeConfig "gap = 0\nversion = 2\n"
        `shouldBe` Left "at line 2: the key \"version\" is 2, the format of a later hw. This hw reads version 1."

    it "cannot be lower than 1" $
      decodeConfig "version = 0\n" `shouldBe` Left "at line 1: the key \"version\" must be 1"

    it "cannot be a text" $
      decodeConfig "version = \"1\"\n" `shouldBe` Left "at line 1: the key \"version\" must be 1"

-- | The two keys that say where in the active portfolio a command works
-- when its options do not: the network and the type of account
defaultsSpec :: Spec
defaultsSpec =
  describe "Where a command works without an option" $ do
    it "is on btc in a file without the key default-network" $
      configDefaultNetwork <$> decodeConfig "" `shouldBe` Right (AnyNetwork btc)

    it "is in the bip44 account in a file without the key default-type" $
      configDefaultType <$> decodeConfig "" `shouldBe` Right Bip44

    it "is on the network the key default-network names" $
      configDefaultNetwork <$> decodeConfig "default-network = \"bch\"" `shouldBe` Right (AnyNetwork bch)

    it "is in the account of the type the key default-type names" $
      configDefaultType <$> decodeConfig "default-type = \"bip84\"" `shouldBe` Right Bip84

    it "takes each key alone, the other keeping its default" $
      decodeConfig "default-type = \"bip84\"" `shouldBe` Right def {configDefaultType = Bip84}

    it "cannot be on a network hw does not know, and the refusal lists the networks as they are typed" $
      decodeConfig "default-network = \"doge\""
        `shouldBe` Left "at line 1: the key \"default-network\" must be a network: \"btc\", \"bch\", \"btctest\", \"btctest4\", \"btcreg\", \"bchtest3\", \"bchtest4\", \"bchreg\""

    -- haskoin-core reads bchchip, the chipnet of Bitcoin Cash
    it "cannot be a network of haskoin-core that a portfolio does not have" $
      decodeConfig "default-network = \"bchchip\""
        `shouldBe` Left "at line 1: the key \"default-network\" must be a network: \"btc\", \"bch\", \"btctest\", \"btctest4\", \"btcreg\", \"bchtest3\", \"bchtest4\", \"bchreg\""

    -- hw looks for the funds of a bip49 account when it recovers a seed,
    -- and holds no such account
    it "cannot be in an account of a type hw does not hold, naming the types it holds" $
      decodeConfig "default-type = \"bip49\""
        `shouldBe` Left "at line 1: the key \"default-type\" must be a type of address: \"bip44\", \"bip84\""

    it "is on the network --network names, whatever the default network" $
      commandNetwork (configWith "default-network = \"bch\"") (Just (AnyNetwork btcTestnet3)) `shouldBe` (AnyNetwork btcTestnet3)

    it "is on the default network without --network" $
      commandNetwork (configWith "default-network = \"bch\"") Nothing `shouldBe` (AnyNetwork bch)

-- | The networks hw shows: those whose key names a server, the indexer of
-- hw or offline. The others are hidden: left out of every answer, and no
-- server is asked about them.
shownNetworksSpec :: Spec
shownNetworksSpec =
  describe "The networks hw shows" $ do
    it "are none in a file without a key for a network" $
      shownNetworks <$> decodeConfig "" `shouldBe` Right []

    it "are those whose key names a server, the indexer of hw or offline" $
      shownNetworks <$> decodeConfig "host-btc = \"https://api.haskoin.com/btc/\"\nhost-bch = \"local\"\nhost-btctest4 = \"offline\""
        `shouldBe` Right [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTest4]

    it "leave out a network whose key is none, as one without a key" $
      shownNetworks <$> decodeConfig "host-btc = \"offline\"\nhost-bch = \"none\"" `shouldBe` Right [AnyNetwork btc]

    -- The computer that signs offline shows its networks
    it "include a network whose key is the word offline, in any case" $
      ((`hostOf` btc) <$> decodeConfig "host-btc = \"offline\"", (`hostOf` bch) <$> decodeConfig "host-bch = \"Offline\"")
        `shouldBe` (Right OfflineNetwork, Right OfflineNetwork)

    it "ask no server about a network whose key is offline" $
      (`networkHost` btc) <$> decodeConfig "host-btc = \"offline\"" `shouldBe` Right Nothing

    -- An empty file shows no network too
    it "cannot be none in the file hw runs on, which is refused with a line to add" $
      configOfFile "gap = 30"
        `shouldBe` Left "since it shows no network: no key such as \"host-btc\" names a server, \"local\" or \"offline\". Add a line for each network you work with, as in:\n  host-btc = \"offline\""

    -- A command without --network works on the default network
    it "must include the default network: a file that hides it is refused, with both ways out" $
      configOfFile "host-btc = \"offline\"\nhost-bch = \"offline\"\ndefault-network = \"btctest4\""
        `shouldBe` Left "at line 3: the key \"default-network\" names btctest4, which is hidden, since the file has no key \"host-btctest4\". Set \"host-btctest4\" to a server, \"local\" or \"offline\", or set \"default-network\" to \"btc\" or \"bch\""

    -- The default network is btc when no key names it. The refusal is on
    -- the line of the key that hides btc, and says where btc comes from.
    it "must include btc when no key names another default network: the refusal says that btc is the default" $
      configOfFile "host-bch = \"offline\"\nhost-btc = \"none\"\n"
        `shouldBe` Left "at line 2: btc, the default network when the key \"default-network\" is not set, is hidden, since the key \"host-btc\" is \"none\". Set \"host-btc\" to a server, \"local\" or \"offline\", or set \"default-network\" to \"bch\""

    -- The indexer of hw does not run on testnet3
    it "say how to show a hidden default network of testnet3 without the indexer of hw" $
      configOfFile "host-btc = \"offline\"\ndefault-network = \"btctest\""
        `shouldBe` Left "at line 2: the key \"default-network\" names btctest, which is hidden, since the file has no key \"host-btctest\". Set \"host-btctest\" to a server or \"offline\", or set \"default-network\" to \"btc\""

    it "may leave out btc, when the default network is another one they include" $
      fst <$> configOfFile "default-network = \"bch\"\nhost-bch = \"offline\"\n"
        `shouldBe` Right (withNetworkHost bch OfflineNetwork def) {configDefaultNetwork = AnyNetwork bch}

    it "include a network whose key shows it, and no other" $ do
      let cfg = configWith "host-btc = \"offline\"\nhost-btctest4 = \"offline\""
      (isShown cfg <$> [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTestnet3, AnyNetwork btcTest4]) `shouldBe` [True, False, False, True]

    -- Each element is given with its network: a number here
    it "keep what is on one of them, in its order, and leave out the rest" $ do
      let cfg = configWith "host-btc = \"offline\"\nhost-btctest4 = \"offline\""
      onShownNetworks cfg snd [(1 :: Int, AnyNetwork btcTest4), (2, AnyNetwork bch), (3, AnyNetwork btc), (4, AnyNetwork btcTestnet3)] `shouldBe` [(1, AnyNetwork btcTest4), (3, AnyNetwork btc)]

    it "are named in the order of the networks of a portfolio, each once" $
      inPortfolioOrder [AnyNetwork btcRegTest, AnyNetwork bchTest3, AnyNetwork btc, AnyNetwork btcTest4, AnyNetwork btc] `shouldBe` [AnyNetwork btc, AnyNetwork btcTest4, AnyNetwork btcRegTest, AnyNetwork bchTest3]

    it "do not include a hidden network named with --network, which is refused with the networks shown and the command that shows it" $
      hiddenNetworkRefusal (configWith "host-btc = \"offline\"\nhost-bch = \"offline\"") btcTest4
        `shouldBe` "The network btctest4 is hidden. hw shows btc and bch. To show btctest4 too, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\n  hw setconfig --host btctest4=URL"

    it "do not include what the wallet has on one hidden network, which is refused with the command that shows the network" $
      onHiddenNetworks "The coin a1075db5:1" [AnyNetwork btcTest4]
        `shouldBe` "The coin a1075db5:1 is on btctest4, which is hidden. To show btctest4, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\n  hw setconfig --host btctest4=URL"

    -- The test networks share their keys: one address is on several. The
    -- first in the order of a portfolio is the one offered. The indexer of
    -- hw does not run on btctest.
    it "do not include what the wallet has on several hidden networks, which are all named" $
      onHiddenNetworks "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih" [AnyNetwork btcTest4, AnyNetwork btcTestnet3]
        `shouldBe` "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest and btctest4, which are hidden. To show one of them, such as btctest, run this command, with the address of its haskoin-store for URL, or offline to work on it without a server:\n  hw setconfig --host btctest=URL"

    it "are named as a sentence names them" $ do
      networksText [btc] `shouldBe` "btc"
      networksText [AnyNetwork btc, AnyNetwork bch] `shouldBe` "btc and bch"
      networksText [AnyNetwork btc, AnyNetwork bch, AnyNetwork btcTestnet3] `shouldBe` "btc, bch and btctest"

-- | Whether two addresses of the file name one server: two stores there
-- fail together when it cannot be reached, and it learns the addresses
-- asked of both
sameServerSpec :: Spec
sameServerSpec =
  describe "Two addresses of servers" $ do
    it "are one server with the same scheme, name and port, whatever the path" $
      sameServer "https://api.haskoin.com/btc/" "https://api.haskoin.com/bch/" `shouldBe` True

    it "are one server when one has a slash at the end and the other no path" $
      sameServer "http://localhost:3000" "http://localhost:3000/" `shouldBe` True

    it "are one server when one writes the port of its scheme and the other leaves it out" $ do
      sameServer "https://api.haskoin.com/btc/" "https://api.haskoin.com:443/bch/" `shouldBe` True
      sameServer "http://store.example/btc/" "http://store.example:80/bch/" `shouldBe` True

    -- DNS reads a name without its case
    it "are one server when their names differ in case alone" $
      sameServer "https://API.Haskoin.com/btc/" "https://api.haskoin.com/bch/" `shouldBe` True

    it "are two servers at two ports of one computer" $
      sameServer "http://localhost:3001/" "http://localhost:3002/" `shouldBe` False

    it "are two servers with two names, though one operator runs both" $
      sameServer "https://btc.example.com/" "https://bch.example.com/" `shouldBe` False

    -- hw cannot tell that both names lead to one computer
    it "are two servers with two names of one computer" $
      sameServer "http://localhost:3000/" "http://127.0.0.1:3000/" `shouldBe` False

    it "are two servers with two schemes, though the port is the same" $
      sameServer "http://store.example:443/" "https://store.example/" `shouldBe` False

    -- A port that is no number: the client of the store cannot read it
    it "are two servers when the client cannot read one, the same address too" $
      sameServer "http://store.example:port/" "http://store.example:port/" `shouldBe` False

-- | The table that gives tags an account of the journal for ledger. A
-- payment with such a tag is posted to its account, where it would go to
-- Expenses:Unknown or Income:Unknown.
journalAccountsSpec :: Spec
journalAccountsSpec =
  describe "The table journal-accounts" $ do
    it "gives no tag an account in a file without it" $
      configJournalAccounts <$> decodeConfig "" `shouldBe` Right Map.empty

    it "gives each tag the account of its line" $
      configJournalAccounts <$> decodeConfig "[journal-accounts]\nrent = \"Expenses:Housing:Rent\"\nkyc = \"Expenses:Fees:Exchange\"\n"
        `shouldBe` Right (Map.fromList [(rentTag, "Expenses:Housing:Rent"), (kycTag, "Expenses:Fees:Exchange")])

    it "is a key hw knows, and leaves the settings above it as they are" $
      configOfText "gap = 30\n\n[journal-accounts]\nrent = \"Expenses:Housing:Rent\"\n"
        `shouldBe` Right (def {configGap = 30, configJournalAccounts = Map.fromList [(rentTag, "Expenses:Housing:Rent")]}, [])

    it "may be empty, with its header alone" $
      decodeConfig "[journal-accounts]\n" `shouldBe` Right def

    -- TOML writes a table in three ways, which mean the same
    it "may be written on one line inside braces" $
      configJournalAccounts <$> decodeConfig "journal-accounts = { rent = \"Expenses:Housing:Rent\" }\n"
        `shouldBe` Right (Map.fromList [(rentTag, "Expenses:Housing:Rent")])

    it "may be written as keys with a dot, without a header" $
      configJournalAccounts <$> decodeConfig "journal-accounts.rent = \"Expenses:Housing:Rent\"\n"
        `shouldBe` Right (Map.fromList [(rentTag, "Expenses:Housing:Rent")])

    it "takes a tag written with capital letters as the tag in small letters, as a command does" $
      configJournalAccounts <$> decodeConfig "[journal-accounts]\nRent = \"Expenses:Housing:Rent\"\n"
        `shouldBe` Right (Map.fromList [(rentTag, "Expenses:Housing:Rent")])

    it "must be a table, and the refusal shows a line of one" $
      decodeConfig "journal-accounts = \"Expenses:Housing:Rent\"\n"
        `shouldBe` Left "at line 1: the key \"journal-accounts\" must be a table of tags, each with an account of the journal, as in rent = \"Expenses:Housing:Rent\""

    -- A tag is one word
    it "cannot have a line for a word that is no tag, which is refused with the rules of a tag" $
      decodeConfig "[journal-accounts]\n\"my rent\" = \"Expenses:Housing:Rent\"\n"
        `shouldBe` Left "at line 2: the key \"journal-accounts\" has a line for \"my rent\", which is no tag. A tag is made of the letters a to z, digits, - and _, starts with a letter or a digit, and has 32 characters at most."

    -- Rent and rent are one tag, which the third line gives a second account
    it "cannot give a tag two accounts, and the refusal gives the line of the second" $
      decodeConfig "[journal-accounts]\nrent = \"Expenses:Housing:Rent\"\nRent = \"Expenses:Rent\"\n"
        `shouldBe` Left "at line 3: the key \"journal-accounts\" gives the tag rent an account twice"

    it "cannot give a tag anything but the name of an account in quotes" $
      decodeConfig "[journal-accounts]\nrent = true\n"
        `shouldBe` Left "at line 2: the tag \"rent\" of \"journal-accounts\" must have an account of the journal, in quotes, as in rent = \"Expenses:Housing:Rent\""

    it "cannot give a tag a name the journal cannot write as an account, and the refusal says why" $
      decodeConfig "[journal-accounts]\nrent = \"Expenses::Rent\"\n"
        `shouldBe` Left "at line 2: the tag \"rent\" of \"journal-accounts\" has \"Expenses::Rent\", which is no account of a journal: a name is missing before or after a colon"

    -- The journal states the balance of each portfolio at its end, and a
    -- payment posted there a second time would break it
    it "cannot file a payment under the account of a portfolio" $
      decodeConfig "[journal-accounts]\nrent = \"Assets:hw:wallet0:portfolio0\"\n"
        `shouldBe` Left "at line 2: the tag \"rent\" of \"journal-accounts\" has \"Assets:hw:wallet0:portfolio0\", which is no account of a journal: the accounts under Assets:hw are those of the portfolios, whose balances the journal states"

    -- In TOML, the line of the unit belongs to the table above it. It
    -- would give a tag named unit the account sat, and leave the unit of
    -- the amounts as it was, without a word.
    it "cannot have a line for a setting of hw, which was most likely written below the table by mistake" $
      decodeConfig "[journal-accounts]\nrent = \"Expenses:Housing:Rent\"\nunit = \"sat\"\n"
        `shouldBe` Left "at line 3: the key \"journal-accounts\" has a line for \"unit\", which is a setting of hw and cannot have an account. If you meant the setting, move the line above the header [journal-accounts]: every line below a header belongs to its table."

directorySpec :: Spec
directorySpec = do
  describe "The data directory" $ do
    it "holds the database, portfolios.sqlite" $
      databaseFile (configIn "/home/someone/.hw") `shouldBe` "/home/someone/.hw/portfolios.sqlite"

    it "holds the journal hw keeps for ledger, portfolios.ledger, next to the database" $
      journalFile (configIn "/home/someone/.hw") `shouldBe` "/home/someone/.hw/portfolios.ledger"

    it "holds the configuration file, config.toml" $
      configFile "/home/someone/.hw" `shouldBe` "/home/someone/.hw/config.toml"

    -- Only the setup writes the file: it asks the user what to put in it
    it "is refused without a configuration file, with the way to set hw up, and gets no file" $
      inScratchDirectory $ \dir -> do
        cfg <- runExceptT $ readConfig dir
        cfg `shouldBe` Left (failureBecause NotSetUp ("hw is not set up yet: there is no configuration file at " <> (dir </> "config.toml") <> ". Run hw without a command to set it up."))
        doesFileExist (dir </> "config.toml") `shouldReturn` False

    it "is not created by a command that finds it missing" $
      inScratchDirectory $ \dir -> do
        _ <- runExceptT $ readConfig (dir </> ".hw")
        doesPathExist (dir </> ".hw") `shouldReturn` False

    it "has a configuration file once one is written in it, and not before" $
      inScratchDirectory $ \dir -> do
        configPresence dir `shouldReturn` NoConfigFile
        Text.IO.writeFile (dir </> "config.toml") "gap = 30\n"
        configPresence dir `shouldReturn` ConfigFileThere

    it "has no configuration file when the directory itself is not there" $
      inScratchDirectory $ \dir ->
        configPresence (dir </> ".hw") `shouldReturn` NoConfigFile

    -- hw looks at the path and opens nothing: the read of a pipe that a
    -- program holds open for writing would never end
    it "is out of the reach of hw when a named pipe has the name of its configuration file" $
      inScratchDirectory $ \dir -> do
        createNamedPipe (dir </> "config.toml") 0o600
        configPresence dir `shouldReturn` ConfigOutOfReach ("The configuration file " <> (dir </> "config.toml") <> " could not be read, since it is a named pipe and not a file")

    it "is out of the reach of hw when its configuration file is a link to a device" $
      inScratchDirectory $ \dir -> do
        createFileLink "/dev/null" (dir </> "config.toml")
        configPresence dir `shouldReturn` ConfigOutOfReach ("The configuration file " <> (dir </> "config.toml") <> " could not be read, since it is a device and not a file")

    -- The user keeps the file elsewhere, and links it into ~/.hw
    it "has a configuration file when it is a link to a file" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (dir </> "settings.toml") "gap = 30\n"
        createFileLink (dir </> "settings.toml") (dir </> "config.toml")
        configPresence dir `shouldReturn` ConfigFileThere

    -- The Tab key reads the configuration this way, and must not take the
    -- networks of the defaults for those of the user
    it "gives the Tab key no configuration, and not the defaults, when a directory has the name of the file" $
      inScratchDirectory $ \dir -> do
        createDirectory (configFile dir)
        configAsItIs dir `shouldReturn` Nothing

    it "keeps the configuration file it has, and reads it" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) twoRequestsFile
        cfg <- runExceptT $ readConfig dir
        configParallelRequests . fst <$> cfg `shouldBe` Right 2
        Text.IO.readFile (configFile dir) `shouldReturn` twoRequestsFile

    -- An editor of Windows may start a text file with the byte order mark
    -- of UTF-8, EF BB BF, which no one sees
    it "reads a configuration file that starts with a byte order mark" $
      inScratchDirectory $ \dir -> do
        BS.writeFile (configFile dir) "\xef\xbb\xbfgap = 30\nhost-btc = \"offline\"\n"
        cfg <- runExceptT $ readConfig dir
        configGap . fst <$> cfg `shouldBe` Right 30

    it "refuses a configuration file that does not read, naming it, the line and the reason" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) "gap = 0\n"
        cfg <- runExceptT $ readConfig dir
        cfg `shouldBe` Left (failureBecause InvalidConfig ("The configuration file " <> configFile dir <> " could not be read, at line 1: the key \"gap\" must be a whole number from 1 to 1000"))

    -- The configuration read works on the directory it was read from
    it "reads the defaults from a configuration file that only shows networks, without a warning" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) btcAndBchShown
        cfg <- runExceptT $ readConfig dir
        cfg `shouldBe` Right (configIn dir, [])

    -- An empty file shows no network: no command could work
    it "refuses an empty configuration file, naming it, with the line to add" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) ""
        cfg <- runExceptT $ readConfig dir
        cfg `shouldBe` Left (failureBecause InvalidConfig ("The configuration file " <> configFile dir <> " could not be read, since it shows no network: no key such as \"host-btc\" names a server, \"local\" or \"offline\". Add a line for each network you work with, as in:\n  host-btc = \"offline\""))

    it "warns about a mistyped key, whose setting would otherwise keep its default without a word" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) (btcAndBchShown <> "gaps = 30\n")
        cfg <- runExceptT $ readConfig dir
        cfg `shouldBe` Right (configIn dir, ["The configuration file " <> configFile dir <> " has keys hw does not know, left aside: gaps"])

    -- The pager is no key of the file: HW_PAGER names it
    it "warns once about all the keys it does not know, in the order of the alphabet, and reads the others" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) (btcAndBchShown <> "pager = \"less\"\ngap = 30\ngaps = 5\n")
        cfg <- runExceptT $ readConfig dir
        cfg `shouldBe` Right ((configIn dir) {configGap = 30}, ["The configuration file " <> configFile dir <> " has keys hw does not know, left aside: gaps, pager"])

    -- The file hw writes shows the header of the table as a comment. A
    -- line for a tag written below it, with the # left in place, is a key
    -- at the top of the file, which gives no tag an account.
    it "warns that the header [journal-accounts] is still a comment when a line for a tag is under it, and says to remove the #" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) (btcAndBchShown <> "journal = true\n\n# Default: no tag\n# [journal-accounts]\nfaucet = \"Income:Faucet\"\n")
        cfg <- runExceptT $ readConfig dir
        cfg
          `shouldBe` Right
            ( (configIn dir) {configJournal = True},
              [ "The configuration file "
                  <> configFile dir
                  <> " has lines under the header [journal-accounts], which is still a comment, so hw left them aside: faucet. Remove the # before [journal-accounts] to give each tag its account."
              ]
            )

    it "names every line under the commented header [journal-accounts], in the order of the file" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) (btcAndBchShown <> "#[journal-accounts]\nsalary = \"Income:Salary\"\nfaucet = \"Income:Faucet\"\n")
        warnings <- fmap snd <$> runExceptT (readConfig dir)
        warnings
          `shouldBe` Right
            [ "The configuration file "
                <> configFile dir
                <> " has lines under the header [journal-accounts], which is still a comment, so hw left them aside: salary, faucet. Remove the # before [journal-accounts] to give each tag its account."
            ]

    -- gaps is above the commented header, so it is a mistyped key as any
    -- other
    it "keeps the warning about a mistyped key apart from the one about the commented header" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) (btcAndBchShown <> "gaps = 5\n# [journal-accounts]\nfaucet = \"Income:Faucet\"\n")
        warnings <- fmap snd <$> runExceptT (readConfig dir)
        warnings
          `shouldBe` Right
            [ "The configuration file "
                <> configFile dir
                <> " has lines under the header [journal-accounts], which is still a comment, so hw left them aside: faucet. Remove the # before [journal-accounts] to give each tag its account.",
              "The configuration file " <> configFile dir <> " has keys hw does not know, left aside: gaps"
            ]

    it "reads the line of a tag without a warning once the # before the header is removed" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) (btcAndBchShown <> "[journal-accounts]\nfaucet = \"Income:Faucet\"\n")
        warnings <- fmap snd <$> runExceptT (readConfig dir)
        warnings `shouldBe` Right []

    it "is created when missing" $
      inScratchDirectory $ \dir -> do
        opened <- runExceptT $ openDataDirectory (dir </> ".hw")
        opened `shouldBe` Right (dir </> ".hw")
        doesDirectoryExist (dir </> ".hw") `shouldReturn` True

    -- ~/.hw made a link to a directory on another disk, to keep the
    -- wallet there
    it "may be a link to a directory elsewhere, which then gets the configuration file" $
      inScratchDirectory $ \dir -> do
        createDirectory (dir </> "drive")
        createDirectoryLink (dir </> "drive") (dir </> ".hw")
        opened <- runExceptT $ openDataDirectory (dir </> ".hw")
        opened `shouldBe` Right (dir </> ".hw")
        _ <- runExceptT $ writeFirstConfig (dir </> ".hw") []
        doesFileExist (dir </> "drive" </> "config.toml") `shouldReturn` True

    -- A command looks at the link before it says that hw is not set up:
    -- the wallet is on the drive
    it "is refused by its link alone when the link leads nowhere, and nothing is created" $
      inScratchDirectory $ \dir -> do
        createDirectoryLink (dir </> "drive") (dir </> ".hw")
        checked <- runExceptT $ checkDirectoryLink (dir </> ".hw")
        checked `shouldBe` Left (failureSaying ("The directory " <> (dir </> ".hw") <> " links to " <> (dir </> "drive") <> ", which does not exist. If it is on a drive, mount the drive and try again."))
        doesPathExist (dir </> "drive") `shouldReturn` False

    -- The second link leads to a drive that is not mounted: the path of the
    -- drive is the one to know
    it "is refused by its link with the directory that is missing, when the link leads to a second link" $
      inScratchDirectory $ \dir -> do
        createDirectoryLink (dir </> "drive") (dir </> "second")
        createDirectoryLink (dir </> "second") (dir </> ".hw")
        checked <- runExceptT $ checkDirectoryLink (dir </> ".hw")
        checked `shouldBe` Left (failureSaying ("The directory " <> (dir </> ".hw") <> " links to " <> (dir </> "drive") <> ", which does not exist. If it is on a drive, mount the drive and try again."))

    -- Nothing is missing, and no drive would help
    it "is refused by its link with the reason of the system, and no word about a drive, when the link leads to itself" $
      inScratchDirectory $ \dir -> do
        createDirectoryLink ".hw" (dir </> ".hw")
        checked <- runExceptT $ checkDirectoryLink (dir </> ".hw")
        checked `shouldBe` Left (failureSaying ("The directory " <> (dir </> ".hw") <> " links to .hw, which could not be read: too many levels of symbolic links"))

    -- The directory is there, in one that the user may not enter
    it "is refused by its link with the reason of the system when hw may not reach the directory it leads to" $
      inScratchDirectory $ \dir -> do
        createDirectory (dir </> "shut")
        createDirectory (dir </> "shut" </> "hw")
        createDirectoryLink (dir </> "shut" </> "hw") (dir </> ".hw")
        setFileMode (dir </> "shut") 0o000
        checked <- runExceptT (checkDirectoryLink (dir </> ".hw")) `finally` setFileMode (dir </> "shut") 0o700
        checked `shouldBe` Left (failureSaying ("The directory " <> (dir </> ".hw") <> " links to " <> (dir </> "shut" </> "hw") <> ", which could not be read: permission denied"))

    it "passes the check of its link when it is not there at all, and is not created by it" $
      inScratchDirectory $ \dir -> do
        checked <- runExceptT $ checkDirectoryLink (dir </> ".hw")
        checked `shouldBe` Right ()
        doesPathExist (dir </> ".hw") `shouldReturn` False

    -- A drive that is not mounted leaves such a link. A new directory
    -- there would hold a new, empty wallet on another disk.
    it "is refused when it links to a directory that does not exist, which it does not create" $
      inScratchDirectory $ \dir -> do
        createDirectoryLink (dir </> "drive") (dir </> ".hw")
        opened <- runExceptT $ openDataDirectory (dir </> ".hw")
        opened `shouldBe` Left (failureSaying ("The directory " <> (dir </> ".hw") <> " links to " <> (dir </> "drive") <> ", which does not exist. If it is on a drive, mount the drive and try again."))
        doesPathExist (dir </> "drive") `shouldReturn` False

    it "is refused when it links to a file" $
      inScratchDirectory $ \dir -> do
        writeFile (dir </> "notes.txt") "my notes\n"
        createFileLink (dir </> "notes.txt") (dir </> ".hw")
        opened <- runExceptT $ openDataDirectory (dir </> ".hw")
        opened `shouldBe` Left (failureSaying ("The directory " <> (dir </> ".hw") <> " links to " <> (dir </> "notes.txt") <> ", which is not a directory"))

    -- The home directory it goes in is not there
    it "is refused when it cannot be created, with the reason the system gives" $
      inScratchDirectory $ \dir -> do
        opened <- runExceptT $ openDataDirectory (dir </> "no-home" </> ".hw")
        opened `shouldBe` Left (failureSaying ("The directory " <> (dir </> "no-home" </> ".hw") <> " could not be created: no such file or directory"))

  -- hw makes ~/.hw with mode 700 and leaves the mode of one that is there
  -- as it is: it warns while other users may open it
  describe "The warning about a data directory that other users may open" $ do
    it "names the mode and the command that closes it, for a directory every user may enter" $
      openDirectoryWarning "/home/you/.hw" 0o755
        `shouldBe` ["Other users of this computer can open the directory /home/you/.hw (mode 755), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\n  chmod 700 /home/you/.hw"]

    it "is not given for a directory its owner alone may open" $
      openDirectoryWarning "/home/you/.hw" 0o700 `shouldBe` []

    it "is given for a directory open to its group alone" $
      openDirectoryWarning "/home/you/.hw" 0o750
        `shouldBe` ["Other users of this computer can open the directory /home/you/.hw (mode 750), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\n  chmod 700 /home/you/.hw"]

    -- The system gives the mode of a directory with the bits of its kind,
    -- 040000, which say nothing of who may open it
    it "shows the permission bits of the mode alone" $
      openDirectoryWarning "/home/you/.hw" 0o40711
        `shouldBe` ["Other users of this computer can open the directory /home/you/.hw (mode 711), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\n  chmod 700 /home/you/.hw"]

    it "quotes a path with a space in the command, for the shell to read it as one word" $
      openDirectoryWarning "/home/my name/.hw" 0o755
        `shouldBe` ["Other users of this computer can open the directory /home/my name/.hw (mode 755), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\n  chmod 700 '/home/my name/.hw'"]

-- | The file the setup writes in a data directory that has none, from
-- what the user chose
firstFileSpec :: Spec
firstFileSpec =
  describe "The first configuration file of a data directory" $ do
    it "reads as the configuration the user chose" $
      (configOfText =<< newConfigFileWith chosenKeys)
        `shouldBe` Right ((withNetworkHost btc OfflineNetwork (withNetworkHost btcTest4 OfflineNetwork def)) {configDefaultNetwork = AnyNetwork btcTest4, configDefaultType = Bip84}, [])

    it "sets each choice on a line below the comment that shows the default of its key" $
      (Text.lines <$> newConfigFileWith [("default-type", "bip84")])
        `shouldSatisfy` either (const False) (isInfixOf ["# Default: \"bip44\"", "# default-type = \"bip44\"", "default-type = \"bip84\"", ""])

    it "is the file of every setting as a comment, with those lines more and no other change" $
      (filter (/= "default-type = \"bip84\"") . Text.lines <$> newConfigFileWith [("default-type", "bip84")])
        `shouldBe` Right (Text.lines newFile)

    it "is that file as it is when nothing was chosen" $
      newConfigFileWith [] `shouldBe` Right newFile

    it "is written in a data directory that is created for it, and its path is given" $
      inScratchDirectory $ \dir -> do
        written <- runExceptT $ writeFirstConfig (dir </> ".hw") chosenKeys
        written `shouldBe` Right (dir </> ".hw" </> "config.toml")
        cfg <- runExceptT $ readConfig (dir </> ".hw")
        (configDefaultNetwork . fst <$> cfg) `shouldBe` Right (AnyNetwork btcTest4)

    -- The file may hold what the user wrote in it
    it "is not written over a configuration file that is there" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) twoRequestsFile
        written <- runExceptT $ writeFirstConfig dir chosenKeys
        written `shouldBe` Left (failureSaying ("The file " <> configFile dir <> " could not be written: file exists"))
        Text.IO.readFile (configFile dir) `shouldReturn` twoRequestsFile

    -- A directory stands where the file goes
    it "says why it could not be written" $
      inScratchDirectory $ \dir -> do
        createDirectory (configFile dir)
        written <- runExceptT $ writeFirstConfig dir chosenKeys
        written `shouldBe` Left (failureSaying ("The file " <> configFile dir <> " could not be written: is a directory"))
  where
    -- btc and btctest4 shown without a server, btctest4 the default
    -- network, bip84 the default type
    chosenKeys =
      [ ("host-btc", "offline"),
        ("host-btctest4", "offline"),
        ("default-network", "btctest4"),
        ("default-type", "bip84")
      ]

-- | The keys a command changes in the file: setconfig writes the settings
-- the user chooses
changeSpec :: Spec
changeSpec =
  describe "Setting keys of the configuration file" $ do
    it "names the two keys that say where in a portfolio a command works as the file writes them" $
      [defaultNetworkKey, defaultTypeKey] `shouldBe` ["default-network", "default-type"]

    it "names the keys of the unit, of the view of the listings and of their reverse order as the file writes them" $
      [unitKey, listingViewKey, listingReverseKey] `shouldBe` ["unit", "listing-view", "listing-reverse"]

    it "names the key of a network as the file writes it" $
      hostKey btcTest4 `shouldBe` "host-btctest4"

    it "names the key of the journal hw keeps as the file writes it" $
      journalKey `shouldBe` "journal"

    it "names the table that gives tags an account of the journal as the file writes it" $
      journalAccountsKey `shouldBe` "journal-accounts"

    -- The table is the last setting of the file hw writes. The user
    -- removed the # before its header and wrote a line below it.
    it "adds a key above the table of the file hw writes, below the comment that shows its default, and the table keeps its lines" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) (Text.replace "# [journal-accounts]\n" "[journal-accounts]\nrent = \"Expenses:Housing:Rent\"\n" newFile)
        changed <- runExceptT $ setConfigKeys dir (btcAndBchKeys <> [("unit", "sat")])
        changed `shouldBe` Right ()
        cfg <- runExceptT $ readConfig dir
        cfg `shouldBe` Right ((configIn dir) {configUnit = UnitSatoshi, configJournalAccounts = Map.fromList [(rentTag, "Expenses:Housing:Rent")]}, [])

    it "changes the keys given, which the configuration then reads" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) newFile
        changed <- runExceptT $ setConfigKeys dir (btcAndBchKeys <> [("default-type", "bip84"), ("default-network", "bch")])
        changed `shouldBe` Right ()
        cfg <- runExceptT $ readConfig dir
        cfg `shouldBe` Right ((configIn dir) {configDefaultType = Bip84, configDefaultNetwork = AnyNetwork bch}, [])

    -- The file sets a gap of 30 with a comment, and has a mistyped key
    it "leaves every other character of the file as it is: the comments, and the keys hw does not know" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) "# My settings\ngap = 30  # many addresses\ndefault-network = \"btc\"\n\ngaps = 5\n"
        changed <- runExceptT $ setConfigKeys dir [("default-network", "bch")]
        changed `shouldBe` Right ()
        Text.IO.readFile (configFile dir)
          `shouldReturn` "# My settings\ngap = 30  # many addresses\ndefault-network = \"bch\"\n\ngaps = 5\n"

    it "adds a key the file did not have at its end, and no other" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) "gap = 30\n"
        changed <- runExceptT $ setConfigKeys dir [("default-type", "bip84")]
        changed `shouldBe` Right ()
        Text.IO.readFile (configFile dir) `shouldReturn` "gap = 30\ndefault-type = \"bip84\"\n"

    -- The file is then the one hw wrote, with one line more
    it "adds a key to the file hw writes below the comment that shows its default" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) newFile
        changed <- runExceptT $ setConfigKeys dir [("unit", "sat")]
        changed `shouldBe` Right ()
        written <- Text.lines <$> Text.IO.readFile (configFile dir)
        written `shouldSatisfy` isInfixOf ["# Default: \"btc\"", "# unit = \"btc\"", "unit = \"sat\"", ""]
        filter (/= "unit = \"sat\"") written `shouldBe` Text.lines newFile

    it "changes nothing when no key is given" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) twoRequestsFile
        changed <- runExceptT $ setConfigKeys dir []
        changed `shouldBe` Right ()
        Text.IO.readFile (configFile dir) `shouldReturn` twoRequestsFile

    -- The unit could be set, but the file has a table named gap
    it "writes none of the keys when one of them cannot be written, and gives the line to write by hand" $
      inScratchDirectory $ \dir -> do
        let file = "unit = \"btc\"\n[gap]\nmine = 30\n"
        Text.IO.writeFile (configFile dir) file
        changed <- runExceptT $ setConfigKeys dir [("unit", "sat"), ("gap", Toml.Integer 40)]
        changed
          `shouldBe` Left (failureSaying ("The configuration file " <> configFile dir <> " would not read as before with this key changed. hw left it as it is. Change it by hand, with this line: gap = 40"))
        Text.IO.readFile (configFile dir) `shouldReturn` file

    -- The file of a user who wrote the table of the manual by hand: a
    -- line at its end would be read as the account of a tag
    it "adds a key to a file with a table and no comment above the table, and the table keeps its lines" $
      inScratchDirectory $ \dir -> do
        Text.IO.writeFile (configFile dir) "unit = \"sat\"\n\n[journal-accounts]\nrent = \"Expenses:Housing:Rent\"\n"
        changed <- runExceptT $ setConfigKeys dir [("journal", Toml.Bool True)]
        changed `shouldBe` Right ()
        Text.IO.readFile (configFile dir)
          `shouldReturn` "unit = \"sat\"\njournal = true\n\n[journal-accounts]\nrent = \"Expenses:Housing:Rent\"\n"

-- | What hw makes of the text of a configuration file
decodeConfig :: Text -> Either String Config
decodeConfig = fmap fst . configOfText

-- | The file of a data directory that has none, before the setup sets in
-- it what the user chose
newFile :: Text
newFile =
  [r|# The settings of hw.
#
# A line that starts with # is a comment. Each setting is written below as a
# comment, with its default. hw takes the default of a setting until you set
# it. To set one, remove the # before its line and change its value, or add a
# line of your own. hw setconfig asks about each setting but the table at the
# end, and writes your answers. It keeps your comments.

# The version of the format of this file. Leave it as it is.
version = 1

# The networks hw shows, and the haskoin-store server that hw asks about the
# chain of each: a key for each network. hw shows a network whose line names
# its server, "local" or "offline". A server is its full address: hw asks that
# address as it is, and adds nothing to it. A server sees the addresses hw
# asks it about, so hw asks none that no line here names. "local" names the
# indexer that hw runs on this computer, which hw startindexer starts, on
# every network but btctest and bchtest3. "offline" shows the network without
# a server, as on a computer that signs offline: sync leaves it alone. "none",
# or no line, hides the network: hw leaves it out of every answer, and no
# command can name it. hw setconfig --host NETWORK=URL sets one.
# Accepted: an address that starts with http:// or https://, "local",
# "offline" or "none"
# Default: none for every network: hw shows no network until a line here names
# one. The lines below are not defaults: those of btc, bch, btctest4 and
# bchtest4 propose the public server, which has these networks. hw asks it
# about a network only once the line of that network has no # before it.
# host-btc = "https://api.haskoin.com/btc/"
# host-bch = "https://api.haskoin.com/bch/"
# host-btctest = "none"
# host-btctest4 = "https://api.haskoin.com/btctest4/"
# host-btcreg = "none"
# host-bchtest3 = "none"
# host-bchtest4 = "https://api.haskoin.com/bchtest4/"
# host-bchreg = "none"

# The network of a command given no --network. It must be a network hw shows:
# its key above must not be "none". hw setconfig --network sets it.
# Accepted: "btc", "bch", "btctest", "btctest4", "btcreg", "bchtest3",
# "bchtest4", "bchreg"
# Default: "btc"
# default-network = "btc"

# The type of address of a command given no --type. The networks of Bitcoin
# Cash take bip44 whatever it says. hw setconfig --type sets it.
# Accepted: "bip44", "bip84"
# Default: "bip44"
# default-type = "bip44"

# The unit of the amounts of a command given no --unit: of the amounts shown,
# and of those typed without a unit. btc and bch both stand for whole coins,
# which show as btc on Bitcoin and as bch on Bitcoin Cash. A bit is 100
# satoshis. hw setconfig --unit sets it.
# Accepted: "btc", "bch", "bit", "sat"
# Default: "btc"
# unit = "btc"

# The view of a listing given no --compact, --verbose or --tabular. hw
# setconfig with one of these options sets it.
# Accepted: "compact", "verbose", "tabular"
# Default: "compact"
# listing-view = "compact"

# Whether a listing given no --reverse or --no-reverse lists its rows in the
# reverse order on the screen: the oldest transaction first, for instance.
# --json and --csv keep the usual order. hw setconfig --reverse and
# --no-reverse set it.
# Accepted: true, false
# Default: false
# listing-reverse = false

# How many unused addresses in a row receive gives out and sync looks at, in
# each account.
# Accepted: a whole number from 1 to 1000
# Default: 20
# gap = 20

# How many requests go to a server at once. The public server takes one at a
# time, so keep it at 1 unless every server is a haskoin-store of your own.
# Accepted: a whole number from 1 to 100
# Default: 1
# parallel-requests = 1

# Whether hw copies the database into auto-backups after each command that
# adds a wallet or a portfolio. It also covers the backup hw makes there
# before deletewallet, deleteportfolio and restoredatabase.
# Accepted: true, false
# Default: true
# autobackup-database = true

# Whether hw copies the labels into auto-backups after each command that
# changes them.
# Accepted: true, false
# Default: true
# autobackup-labels = true

# Whether hw keeps a journal of the transactions for ledger, the accounting
# tool, in portfolios.ledger next to the database, and writes it again after
# each command that changes it. hw setconfig --journal and --no-journal set
# it.
# Accepted: true, false
# Default: false
# journal = false

# The accounts your tags stand for in the journal for ledger. To give a tag an
# account, remove the # before [journal-accounts] below, and write a line for
# the tag under it. hw does not read a line under a header that is still a
# comment. A payment with the tag, or to a contact with the tag, is then
# posted to that account, where it would go to Expenses:Unknown or
# Income:Unknown. Keep this table the last setting of the file: every line
# below its header belongs to it.
# Accepted: lines such as rent = "Expenses:Housing:Rent"
# Default: no tag
# [journal-accounts]
|]

-- | The lines of the file hw writes that show a setting, each without
-- the # before it
everyDefaultSet :: Text
everyDefaultSet =
  [r|host-btc = "https://api.haskoin.com/btc/"
host-bch = "https://api.haskoin.com/bch/"
host-btctest = "none"
host-btctest4 = "https://api.haskoin.com/btctest4/"
host-btcreg = "none"
host-bchtest3 = "none"
host-bchtest4 = "https://api.haskoin.com/bchtest4/"
host-bchreg = "none"
default-network = "btc"
default-type = "bip44"
unit = "btc"
listing-view = "compact"
listing-reverse = false
gap = 20
parallel-requests = 1
autobackup-database = true
autobackup-labels = true
journal = false
[journal-accounts]
|]

-- | A file asking for two requests at a time, with a comment
twoRequestsFile :: Text
twoRequestsFile = "host-btc = \"http://localhost:3000/\"\n# My own store takes two requests at once\nparallel-requests = 2\n"

-- | The lines that show btc and bch without a server, as 'configIn' does:
-- the least a file has, since hw refuses one that shows no network
btcAndBchShown :: Text
btcAndBchShown = "host-btc = \"offline\"\nhost-bch = \"offline\"\n"

-- | The keys of these lines, for 'setConfigKeys'
btcAndBchKeys :: [(Text, Toml.Value)]
btcAndBchKeys = [("host-btc", "offline"), ("host-bch", "offline")]

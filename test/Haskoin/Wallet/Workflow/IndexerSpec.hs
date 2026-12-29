{-# LANGUAGE OverloadedStrings #-}

-- | The commands of the indexer that hw runs on this computer, run as a
-- user runs them, in a home of their own. The home has no systemd of the
-- user: hw runs with HOME and PATH alone in its environment. Its PATH
-- holds a bitcoind that answers --version and nothing else: the set-up
-- asks the node what it is, and starts it never. A run of the indexer
-- with its node is a regtest ("Haskoin.Wallet.Regtest.IndexerSpec").
--
-- The indexer of bchreg is used here, which answers at port 3105: the
-- regtest runs the indexer of btcreg, at port 3104, at the same time.
module Haskoin.Wallet.Workflow.IndexerSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.IndexerUtils (holdingLock, hwWithNode, hwWithNodePiped, placeUnit)
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (canonicalizePath, createDirectory, doesDirectoryExist, doesFileExist, getPermissions, listDirectory, removeDirectory, removeFile, setOwnerExecutable, setPermissions)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import qualified Toml
import UnliftIO.Async (async, wait)

spec :: Spec
spec = do
  startSpec
  statusSpec
  accountsSpec
  laterSpec
  unreachedSpec
  recoverSpec

-- | A home with the test wallet, and a bitcoind of Bitcoin Cash Node on
-- its PATH that says its version, and does nothing else
withNodeHome :: (FilePath -> IO a) -> IO a
withNodeHome test =
  withHome $ \home -> do
    newTestPortfolio home
    let bin = home </> "bin"
        node = bin </> "bitcoind"
    createDirectory bin
    writeFile node "#!/bin/sh\necho 'Bitcoin Cash Node Daemon version v29.2.0'\n"
    setPermissions node . setOwnerExecutable True =<< getPermissions node
    test home

-- | The folder of the indexer of bchreg in a home
bchregFolder :: FilePath -> FilePath
bchregFolder home = home </> ".hw" </> "indexer" </> "bchreg"

-- | The descriptor of the bip44 account of portfolio0 of the test wallet
-- on bchreg, with the checksum Bitcoin Core 32.1 gives it
-- (getdescriptorinfo)
bchregDescriptor :: Text.Text
bchregDescriptor = "pkh([bc560f95/44h/1h/0h]" <> testAccountXPubTest <> "/<0;1>/*)#etwa23nl"

startSpec :: Spec
startSpec =
  describe "startindexer" $ do
    -- The home has no systemd of the user, and its configuration names a
    -- server for bchreg
    it "sets up the indexer with --yes, gives the command line that runs it, and how to switch to it" $
      withNodeHome $ \home -> do
        run <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        hwPath <- canonicalizePath =<< hwBinary
        runOut run
          `shouldBe` Text.unlines
            [ "The indexer of bchreg is set up.",
              "",
              "This computer has no systemd of the user. Run the indexer with this command, in your own way, and keep it running:",
              "  " <> Text.pack hwPath <> " runindexer --network bchreg",
              "",
              "hw asks http://127.0.0.1:1/bchreg/ about bchreg until you switch to the indexer, best once its first sync ends:",
              "  hw setconfig --host bchreg=local"
            ]

    it "writes the accounts of the network for the indexer, under a line that says what the file is" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        Text.IO.readFile (bchregFolder home </> "hw-accounts")
          `shouldReturn` Text.unlines ["# The accounts that the indexer of hw follows on bchreg. hw writes this file.", bchregDescriptor]

    -- startindexer read the accounts before its question, and holds no
    -- lock while it waits there. The last sentence before the question
    -- says how the indexer will run. portfolio1 comes then, from another
    -- command, before the answer.
    it "writes the accounts of a portfolio that another command added while it waited at its question" $
      withNodeHome $ \home -> do
        (code, _) <- hwWithNodePiped home ["startindexer", "--network", "bchreg"] $ \run -> do
          _ <- errorLinesTo run ("runindexer." `Text.isSuffixOf`)
          _ <- answer home ["newportfolio", "--existing"] seedTwice
          writeLine run "y"
          pipedEnd run
        accounts <- drop 1 . Text.lines <$> Text.IO.readFile (bchregFolder home </> "hw-accounts")
        -- portfolio0 and portfolio1, a bip44 account each
        (code, take 1 accounts, length accounts) `shouldBe` (ExitSuccess, [bchregDescriptor], 2)

    -- Another command takes the wallet while startindexer waits at its
    -- question, and keeps it. startindexer has set the index up by the
    -- time it needs the wallet again, so its failure must not have the
    -- reason databasebusy, which says that a command did nothing.
    it "fails with no reason, and says to run it again, when another command holds the wallet after its question" $
      withNodeHome $ \home -> do
        (code, out) <- hwWithNodePiped home ["startindexer", "--network", "bchreg", "--json"] $ \run -> do
          _ <- errorLinesTo run ("runindexer." `Text.isSuffixOf`)
          whileLockHeld (databaseOf home) $ do
            writeLine run "y"
            pipedEnd run
        (code, out)
          `shouldBe` ( ExitFailure 1,
                       "{\n\
                       \  \"error\": \"Another hw command holds the wallet, so the accounts that the indexer follows were not written. What startindexer did before that stays done: run it again when the other command has finished\",\n\
                       \  \"type\": \"error\"\n\
                       \}\n"
                     )

    -- The lock file cannot be opened once startindexer waits at its
    -- question: a directory took its name. The index is set up after the
    -- answer, before startindexer needs the lock again. So the failure
    -- must not say that the command did not run.
    it "fails with no reason when the lock file cannot be opened after its question, and says that the accounts were not written and that the rest stays done" $
      withNodeHome $ \home -> do
        let sentence = "The lock file " <> Text.pack (databaseOf home) <> ".lock could not be opened: is a directory. It keeps two commands from changing the wallet at the same time, so the accounts that the indexer follows were not written. What startindexer did before that stays done: run it again once the lock file can be opened"
        startedThenWithoutLock home `shouldReturn` (ExitFailure 1, "{\n  \"error\": \"" <> sentence <> "\",\n  \"type\": \"error\"\n}\n")

    it "keeps the index that it set up, without the file of its accounts, when the lock file cannot be opened after its question" $
      withNodeHome $ \home -> do
        _ <- startedThenWithoutLock home
        removeDirectory (databaseOf home <> ".lock")
        status <- hwWithNode home ["indexerstatus"]
        written <- doesFileExist (bchregFolder home </> "hw-accounts")
        (filter (Text.isPrefixOf "  Index") (Text.lines (runOut status)), written) `shouldBe` (["  Index   : set up"], False)

    it "writes the accounts when it is run again once the lock file can be opened" $
      withNodeHome $ \home -> do
        _ <- startedThenWithoutLock home
        removeDirectory (databaseOf home <> ".lock")
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        Text.IO.readFile (bchregFolder home </> "hw-accounts")
          `shouldReturn` Text.unlines ["# The accounts that the indexer of hw follows on bchreg. hw writes this file.", bchregDescriptor]

    -- Another command holds the wallet as startindexer starts, and hides
    -- bchreg 0.3 seconds later, as setconfig --host bchreg=none does,
    -- before it lets go. startindexer read the configuration before
    -- that, with bchreg shown. The home shows btc, bch and bchreg.
    it "is refused with the reason hiddennetwork when another command hid its network while it waited for the wallet" $
      withNodeHome $ \home -> do
        run <- startedThenHidden home
        (runExit run, runOut run)
          `shouldBe` ( ExitFailure 1,
                       "{\n\
                       \  \"error\": \"The network bchreg is hidden. hw shows btc and bch. To show bchreg too, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\\n  hw setconfig --host bchreg=URL\",\n\
                       \  \"reason\": \"hiddennetwork\",\n\
                       \  \"type\": \"error\"\n\
                       \}\n"
                     )

    it "sets nothing up, and makes no folder for an indexer, when another command hid its network while it waited for the wallet" $
      withNodeHome $ \home -> do
        _ <- startedThenHidden home
        doesDirectoryExist (home </> ".hw" </> "indexer") `shouldReturn` False

    -- The question says what the set-up costs, and an input that ends
    -- answers nothing
    it "sets nothing up without an answer to its question, and names --yes" $
      withNodeHome $ \home -> do
        run <- hwWithNode home ["startindexer", "--network", "bchreg"]
        runExit run `shouldBe` ExitFailure 1
        -- hw ends the line of the question when the input ends
        runErr run `shouldSatisfy` Text.isSuffixOf "Set up the indexer of bchreg? [y/N] \n"
        unwrapped (runOut run) `shouldBe` "Error: Cancelled: the input ended before the answer. In a script, --yes answers this question."
        doesDirectoryExist (bchregFolder home) `shouldReturn` False

    -- The program of the node may move away from the PATH, or the folder
    -- of the programs be emptied: runindexer then names startindexer
    it "asks before it downloads the node program of an index set up already, when that program is gone" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        removeFile (home </> "bin" </> "bitcoind")
        run <- hwWithNode home ["startindexer", "--network", "bchreg"]
        runErr run `shouldSatisfy` Text.isSuffixOf "Download Bitcoin Cash Node for the indexer of bchreg? [y/N] \n"
        unwrapped (runOut run) `shouldBe` "Error: Cancelled: the input ended before the answer. In a script, --yes answers this question."

    it "downloads nothing for an index set up already without an answer to its question" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        removeFile (home </> "bin" </> "bitcoind")
        let programs = home </> ".hw" </> "indexer" </> "programs"
        held <- listDirectory programs
        _ <- hwWithNode home ["startindexer", "--network", "bchreg"]
        listDirectory programs `shouldReturn` held

    -- haskoin-indexer has no node of testnet3
    it "is refused on a network the indexer does not run on, with those it runs on" $
      withNodeHome $ \home -> do
        (errorOf <$> hwJson home ["startindexer", "--network", "btctest", "--yes"] [])
          `shouldReturn` Right "The indexer of hw does not run on btctest. It runs on btc, bch, btctest4, bchtest4, btcreg and bchreg."

    -- An index of no account would follow nothing
    it "is refused in a database without a wallet, with how to make one" $
      withHome $ \home -> do
        (errorOf <$> hwJson home ["startindexer", "--network", "bchreg", "--yes"] [])
          `shouldReturn` Right "There is no wallet yet: newportfolio makes one, and recover or importwallet bring one back"
  where
    -- startindexer --json, answered yes at its question, once a
    -- directory has taken the name of the lock file: how it ended, and
    -- all it wrote on its output
    startedThenWithoutLock home =
      hwWithNodePiped home ["startindexer", "--network", "bchreg", "--json"] $ \run -> do
        _ <- errorLinesTo run ("runindexer." `Text.isSuffixOf`)
        removeFile (databaseOf home <> ".lock")
        createDirectory (databaseOf home <> ".lock")
        writeLine run "y"
        pipedEnd run
    -- startindexer --yes --json, started while another command holds
    -- the lock of the commands. That command hides bchreg 0.3 seconds
    -- later, and lets go of the lock.
    startedThenHidden home = do
      setShownNetworks home ["btc", "bch", "bchreg"]
      waiting <- whileLockHeld (databaseOf home) $ do
        started <- async (hwWithNode home ["startindexer", "--network", "bchreg", "--yes", "--json"])
        threadDelay 300000
        setConfigKey home "host-bchreg" (Toml.Text "none")
        return started
      wait waiting

statusSpec :: Spec
statusSpec =
  describe "indexerstatus" $ do
    it "says that no network has an indexer before startindexer" $
      withNodeHome $ \home -> do
        run <- hwWithNode home ["indexerstatus"]
        runOut run `shouldBe` "No network has an indexer of hw. To set one up:\n  hw startindexer --network NETWORK\n"

    -- Nothing runs the indexer, so nothing answers at its port
    it "shows the indexer set up, which no service runs and which does not answer, and the server hw asks" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- hwWithNode home ["indexerstatus"]
        runOut run
          `shouldBe` Text.unlines
            [ "Indexer of bchreg",
              "  Folder  : " <> Text.pack (bchregFolder home),
              "  Index   : set up",
              "  Service : none: this computer has no systemd of the user, so hw runindexer runs it",
              "  Sync    : " <> Text.pack (replicate 30 '─') <> "  no answer",
              "  Health  : no answer: the connection failed",
              "  Asked   : hw asks http://127.0.0.1:1/bchreg/, not this indexer"
            ]

accountsSpec :: Spec
accountsSpec =
  describe "The accounts an indexer follows" $ do
    -- The indexer adds the accounts it does not follow at its start
    it "take the accounts of a new portfolio at once, which the indexer follows from its next start" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- hw home ["newportfolio", "--existing"] seedTwice
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The indexer of bchreg follows the new accounts from its next start."
        -- portfolio0 and portfolio1, a bip44 account each
        length . drop 1 . Text.lines <$> Text.IO.readFile (bchregFolder home </> "hw-accounts") `shouldReturn` 2

    it "are written for no network without an indexer" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        _ <- hw home ["newportfolio", "--existing"] seedTwice
        doesFileExist (home </> ".hw" </> "indexer" </> "btcreg" </> "hw-accounts") `shouldReturn` False

laterSpec :: Spec
laterSpec =
  describe "The indexer once set up" $ do
    it "is not stopped by stopindexer where no systemd of the user runs it, which says how to stop it" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        (errorOf <$> hwJson home ["stopindexer", "--network", "bchreg"] [])
          `shouldReturn` Right "This computer has no systemd of the user, so hw runs no service of the indexer. Stop the hw runindexer --network bchreg that you started, with Ctrl-C or kill."

    -- The index keeps the request in its file new-sync-request, which
    -- the start that begins the new first sync takes (haskoin-indexer)
    it "reads the whole chain again from its next start after resyncindexer --yes" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- hwWithNode home ["resyncindexer", "--network", "bchreg", "--yes"]
        take 1 (Text.lines (runOut run)) `shouldBe` ["The indexer of bchreg reads the whole chain again from its next start."]
        doesFileExist (bchregFolder home </> "new-sync-request") `shouldReturn` True

    -- The programs of the nodes serve the other networks
    it "is deleted by deleteindexer --yes, with its folder" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- hwWithNode home ["deleteindexer", "--network", "bchreg", "--yes"]
        runExit run `shouldBe` ExitSuccess
        doesDirectoryExist (bchregFolder home) `shouldReturn` False
        doesDirectoryExist (home </> ".hw" </> "indexer" </> "programs") `shouldReturn` True

    -- A run holds the lock of the folder while it starts and while it
    -- stops, when nothing answers at its port: flock stands for it
    it "is not deleted by deleteindexer while another process holds its folder, though nothing answers at its port" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        run <- holdingLock (bchregFolder home </> "lock") $ hwWithNode home ["deleteindexer", "--network", "bchreg", "--yes"]
        unwrapped (runOut run) `shouldBe` "Error: The indexer of bchreg runs. Stop the hw runindexer --network bchreg that you started, with Ctrl-C or kill, then delete it."
        doesDirectoryExist (bchregFolder home) `shouldReturn` True

    -- Exit code 2 is the failure that needs a person, which the unit of
    -- systemd does not start again
    it "is not run by runindexer before startindexer, which is named" $
      withNodeHome $ \home -> do
        run <- hwWithNode home ["runindexer", "--network", "bchreg"]
        runExit run `shouldBe` ExitFailure 2
        unwrappedParagraphs (runErr run) `shouldBe` "hw has no index of bchreg in " <> Text.pack (bchregFolder home) <> ". To set one up:\n  hw startindexer --network bchreg\n"

    -- hw asks the indexer at its port, where nothing answers until
    -- runindexer runs
    it "is named, with the command that says why, when hw asks it and it does not answer" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        _ <- answer home ["setconfig", "--host", "bchreg=local"] []
        (errorOf <$> hwJson home ["sync", "--network", "bchreg"] [])
          `shouldReturn` Right "The store at http://127.0.0.1:3105/ could not be reached: the connection failed. It is the indexer that hw runs for bchreg, which may not run. To see why:\n  hw indexerstatus --network bchreg"

    it "is not run by runindexer once its node program is gone, which ends with the exit code of a failure that needs a person" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        removeFile (home </> "bin" </> "bitcoind")
        run <- hwWithNode home ["runindexer", "--network", "bchreg"]
        runExit run `shouldBe` ExitFailure 2

-- | A unit of the indexer, in a shell that does not reach the systemd of
-- the user, as one of sudo does not: the tests run hw with no runtime
-- folder, so hw finds no systemd there
unreachedSpec :: Spec
unreachedSpec =
  describe "A service of the indexer that this shell cannot reach" $ do
    forM_ [["startindexer", "--yes"], ["stopindexer"], ["resyncindexer", "--yes"], ["deleteindexer", "--yes"]] $ \command ->
      it ("refuses " <> unwords command <> ", and keeps the index") $
        withNodeHome $ \home -> do
          _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
          placeUnit home "bchreg"
          run <- hwWithNode home (command <> ["--network", "bchreg"])
          unwrapped (runOut run) `shouldBe` "Error: The indexer of bchreg is a service of the systemd of the user, which this shell cannot reach, as a shell of sudo or su cannot. Run the command again in your own login session."
          doesDirectoryExist (bchregFolder home) `shouldReturn` True

    it "is shown by indexerstatus as a service that this shell cannot reach" $
      withNodeHome $ \home -> do
        _ <- hwWithNode home ["startindexer", "--network", "bchreg", "--yes"]
        placeUnit home "bchreg"
        run <- hwWithNode home ["indexerstatus"]
        filter (Text.isPrefixOf "  Service") (Text.lines (runOut run))
          `shouldBe` ["  Service : a service of the systemd of the user, which this shell cannot reach"]

-- | recover in a home whose only network is served by the indexer of hw,
-- with no wallet yet: the indexer cannot set up without one
recoverSpec :: Spec
recoverSpec =
  describe "recover with the indexer of hw alone" $
    -- Nothing answers at the port of the indexer of bchreg
    it "is refused before the mnemonic, with the way to add the portfolios and start the indexer" $
      withHome $ \home -> do
        setShownNetworks home ["bchreg"]
        setConfigKey home "host-bchreg" (Toml.Text "local")
        setDefaultNetwork home (Just "bchreg")
        (errorOf <$> hwJson home ["recover"] [])
          `shouldReturn` Right
            ( "The store at http://127.0.0.1:3105/ could not be reached: the connection failed. It is the indexer that hw runs for bchreg, which may not run. To see why:\n  hw indexerstatus --network bchreg\n"
                <> "recover cannot search with the indexer of hw, which knows only the portfolios that it follows. Add each portfolio of the mnemonic that you used, one at a time, then start the indexer:\n  hw newportfolio --existing\n  hw startindexer --network bchreg"
            )

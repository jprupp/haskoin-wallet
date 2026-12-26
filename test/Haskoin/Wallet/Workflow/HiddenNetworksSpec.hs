{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The networks hw hides. A portfolio has accounts on eight networks, and
-- the key of each network in the configuration file says whether hw shows
-- it: a server, local or offline shows it, and none, or no key, hides it.
-- A hidden network keeps what the wallet has there, for the day the user
-- shows it again.
--
-- What these tests hold hw to:
--
-- * A file that shows no network, or hides the default network, stops
--   hw before it runs.
-- * sync and recover ask no server about a hidden network: they leave it
--   alone, and do not name it, even when its store is down.
-- * Every answer leaves a hidden network out: portfolios and the
--   listings. A portfolio that is used on hidden networks alone is not
--   said to have no addresses.
-- * A command cannot name a hidden network with --network, nor work on
--   what the wallet has there alone, nor on an address that only hidden
--   networks read. The refusal gives the command that shows the network.
--   verifymsg is the exception: it reads anyone's address, on a hidden
--   network too, since it reads nothing of the wallet.
-- * setconfig --host shows and hides networks, and never hides the
--   default one.
--
-- The homes of these tests set the networks they show ('setShownNetworks').
-- Most hide Bitcoin Cash, whose addresses no other network shares, with
-- the coin of 'cashCoinTx' on it: 50000 at the first receiving address of
-- portfolio0 there, bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u.
-- The test networks share their keys, so the tests of an address on
-- several networks hide those. What the shell offers is in
-- "Haskoin.Wallet.Workflow.CommandLineSpec".
module Haskoin.Wallet.Workflow.HiddenNetworksSpec (spec) where

import qualified Data.Text as Text
import Haskoin
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Database.Account (PortfolioView (..))
import Haskoin.Wallet.Database.Portfolio (Place (..), accountRefNetwork)
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Network (AnyNetwork (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import qualified Toml

spec :: Spec
spec = do
  newHomeSpec
  namedSpec
  setConfigSpec
  answersSpec
  lookedForSpec
  verifySpec
  syncSpec
  recoverSpec

-- | A home with portfolio0 of the test wallet, its first receiving
-- addresses on btc and on bch handed out, synced with the chain while it
-- shows both networks, and then hiding bch: it shows btc alone
cashThenHidden :: FilePath -> IO ()
cashThenHidden home = do
  newTestPortfolio home
  _ <- answer home ["receive"] []
  _ <- answer home ["receive", "--network", "bch"] []
  _ <- answer home ["sync"] []
  setShownNetworks home ["btc"]

{- A new home -}

newHomeSpec :: Spec
newHomeSpec =
  describe "The networks hw shows in a new home" $ do
    -- The home of a test comes with a configuration file that shows
    -- every network. This one sets nothing: hw would show no network.
    it "cannot be none: an empty configuration file stops hw before it runs, with the line to add" $
      withHome $ \home -> do
        writeFile (home </> ".hw" </> "config.toml") ""
        run <- hw home ["portfolios"] []
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "since it shows no network: no key such as \"host-btc\" names a server, \"local\" or \"offline\". Add a line for each network you work with, as in:"

    it "must include the default network: a file that hides it stops hw before it runs, naming the keys to change" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        setDefaultNetwork home (Just "btctest4")
        run <- hw home ["portfolios"] []
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "the key \"default-network\" names btctest4, which is hidden, since the key \"host-btctest4\" is \"none\". Set \"host-btctest4\" to a server, \"local\" or \"offline\", or set \"default-network\" to \"btc\" or \"bch\""

{- A hidden network named with --network -}

namedSpec :: Spec
namedSpec =
  describe "A hidden network named with --network" $ do
    let showBtcTest4 = "The network btctest4 is hidden. hw shows btc and bch. To show btctest4 too, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\n  hw setconfig --host btctest4=URL"
    -- The home has no portfolio: the refusal comes before receive looks
    -- for one
    it "is refused before the command runs, with the networks hw shows and the command that shows it" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        (errorOf <$> hwJson home ["receive", "--network", "btctest4"] [])
          `shouldReturn` Right showBtcTest4

    it "makes the command exit with 1" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        run <- hw home ["receive", "--network", "btctest4"] []
        runExit run `shouldBe` ExitFailure 1

    -- send pays, so it must not pay on a network the user hid
    it "is refused by send, before it prepares anything or asks for the mnemonic" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        newTestPortfolio home
        (errorOf <$> hwJson home ["send", fixedTo (otherAddr 0) "0.0002", "--network", "btctest4", "--fee-rate", "10"] seedOnce)
          `shouldReturn` Right showBtcTest4

    -- sendall sends every coin, so it must not send those of a network
    -- the user hid
    it "is refused by sendall, before it prepares anything or asks for the mnemonic" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        newTestPortfolio home
        (errorOf <$> hwJson home ["sendall", textOf (otherAddr 0), "--network", "btctest4", "--fee-rate", "10"] seedOnce)
          `shouldReturn` Right showBtcTest4

    it "is refused by sync too, which names one network with --network" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        newTestPortfolio home
        (errorOf <$> hwJson home ["sync", "--network", "btctest4"] [])
          `shouldReturn` Right showBtcTest4

    it "is taken once setconfig --host shows it, offline" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        newTestPortfolio home
        _ <- answer home ["setconfig", "--host", "btctest4=offline"] []
        (placeOf <$> hwJson home ["receive", "--network", "btctest4"] []) `shouldReturn` Right (Place mainPortfolioRef (AnyNetwork btcTest4))

{- setconfig -}

setConfigSpec :: Spec
setConfigSpec =
  describe "The networks setconfig --host shows and hides" $ do
    let showingBtcAndBch home = setShownNetworks home ["btc", "bch"]
        hostIn home name = configKeyOf home ("host-" <> name)
    it "gain a network given offline, written to its key" $
      withHome $ \home -> do
        showingBtcAndBch home
        _ <- answer home ["setconfig", "--host", "btctest4=offline"] []
        hostIn home "btctest4" `shouldReturn` Just "offline"

    it "say the key of a network they gain in the answer, with the file it was written to" $
      withHome $ \home -> do
        showingBtcAndBch home
        run <- hw home ["setconfig", "--host", "btctest4=offline"] []
        runOut run `shouldBe` "host-btctest4: offline\nWritten to " <> Text.pack (home </> ".hw" </> "config.toml") <> "\n"

    it "gain a network given a server, which a command may then name" $
      withHome $ \home -> do
        showingBtcAndBch home
        newTestPortfolio home
        _ <- answer home ["setconfig", "--host", "btctest4=http://localhost:3000/"] []
        (placeOf <$> hwJson home ["receive", "--network", "btctest4"] []) `shouldReturn` Right (Place mainPortfolioRef (AnyNetwork btcTest4))

    it "lose a network given none, which a command can then name no more" $
      withHome $ \home -> do
        showingBtcAndBch home
        _ <- answer home ["setconfig", "--host", "bch=none"] []
        hostIn home "bch" `shouldReturn` Just "none"
        (errorOf <$> hwJson home ["receive", "--network", "bch"] [])
          `shouldReturn` Right "The network bch is hidden. hw shows btc. To show bch too, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\n  hw setconfig --host bch=URL"

    -- The default network of the home is btc
    it "keep the default network: hiding it is refused, with the command that names another default" $
      withHome $ \home -> do
        showingBtcAndBch home
        earlier <- hostIn home "btc"
        (errorOf <$> hwJson home ["setconfig", "--host", "btc=none"] [])
          `shouldReturn` Right "The network btc is the default network, which hw always shows. To hide it, name another default in the same command, as in:\n  hw setconfig --host btc=none --network bch"
        hostIn home "btc" `shouldReturn` earlier

    it "lose the default network when --network names another default in the same command" $
      withHome $ \home -> do
        showingBtcAndBch home
        _ <- answer home ["setconfig", "--host", "btc=none", "--network", "bch"] []
        hostIn home "btc" `shouldReturn` Just "none"
        configKeyOf home "default-network" `shouldReturn` Just (Toml.Text "bch")

    it "do not take a hidden network as the default: it is refused, with the command that shows it too" $
      withHome $ \home -> do
        showingBtcAndBch home
        (errorOf <$> hwJson home ["setconfig", "--network", "btctest4"] [])
          `shouldReturn` Right "The network btctest4 is hidden, and the default network must be one hw shows. To show it and make it the default, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\n  hw setconfig --host btctest4=URL --network btctest4"
        configKeyOf home "default-network" `shouldReturn` Just (Toml.Text "btc")

    it "take a hidden network as the default when --host shows it in the same command" $
      withHome $ \home -> do
        showingBtcAndBch home
        _ <- answer home ["setconfig", "--host", "btctest4=offline", "--network", "btctest4"] []
        hostIn home "btctest4" `shouldReturn` Just "offline"
        configKeyOf home "default-network" `shouldReturn` Just (Toml.Text "btctest4")

{- The answers -}

-- The home synced the coin of 50000 on bch, then hid bch.
answersSpec :: Spec
answersSpec = do
  describe "A hidden network that holds funds" $ do
    it "has no line in portfolios" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        (networksShownOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right [(mainPortfolioRef, ["btc"])]

    it "has no section in coins, which lists none of its coins" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        (coinNetworksOf <$> hwJson home ["coins"] []) `shouldReturn` Right []

    -- The portfolio gave out an address on btc and one on bch
    it "has no section in addresses" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        (fmap (map ((.name) . accountRefNetwork . fst)) . addressGroupsOf <$> hwJson home ["addresses"] []) `shouldReturn` Right ["btc"]

    it "has no section in txs, which lists none of its transactions" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        (txsOf <$> hwJson home ["txs"] []) `shouldReturn` Right []

    -- A payment of 20000 prepared on bch before the network is hidden
    it "has none of its pending transactions in pendingtxs" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        setShownNetworks home ["btc", "bch"]
        _ <- answer home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] []
        setShownNetworks home ["btc"]
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- portfolio0 gave out an address on bch and none on btc, was paid
    -- 50000 there, and then hid bch
    it "leaves its portfolio with nothing on the shown networks, and not with no addresses yet" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        _ <- answer home ["sync"] []
        setShownNetworks home ["btc"]
        run <- hw home ["portfolios"] []
        Text.lines (runOut run) `shouldSatisfy` \case
          ["wallet0  fingerprint bc560f95", "  * portfolio0", created, "      nothing on the shown networks"] -> "      created " `Text.isPrefixOf` created
          _ -> False

    -- The same portfolio. The JSON has no name of a hidden network
    -- either: "has no line in portfolios", above, reads its networks.
    it "marks its portfolio in JSON as used on a hidden network" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        _ <- answer home ["sync"] []
        setShownNetworks home ["btc"]
        (fmap (map viewUsedOnHidden) . portfolioViewsOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right [True]

    it "shows its funds again once the network is shown" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        setShownNetworks home ["btc", "bch"]
        (spendableOn (AnyNetwork bch) <$> hwJson home ["portfolios"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]

  describe "The hidden networks in the answer of newportfolio" $
    -- The portfolio has twelve accounts. The networks shown hold
    -- 2 on btctest4 + 1 on bchtest4 = 3 of them.
    it "are left out of the accounts it names and counts, which add up on the line" $
      withHome $ \home -> do
        setShownNetworks home ["btctest4", "bchtest4"]
        setDefaultNetwork home (Just "btctest4")
        run <- hw home ["newportfolio", "--existing"] seedTwice
        take 1 (drop 2 (Text.lines (runOut run)))
          `shouldBe` ["  Accounts   : 3, on btctest4 (bip44 and bip84) and bchtest4 (bip44)"]

{- What the user names -}

lookedForSpec :: Spec
lookedForSpec =
  describe "What the user names that the wallet has on a hidden network alone" $ do
    let showBch = "To show bch, run this command, with the address of its haskoin-store for URL, local for the indexer of hw, or offline to work on it without a server:\n  hw setconfig --host bch=URL"
        showBtcTest = "To show one of them, such as btctest, run this command, with the address of its haskoin-store for URL, or offline to work on it without a server:\n  hw setconfig --host btctest=URL"
    it "is an address refused, with its network and the command that shows it" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        (errorOf <$> hwJson home ["show", "bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u"] [])
          `shouldReturn` Right ("The address bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u is on bch, which is hidden. " <> showBch)

    it "is a coin refused, with its network and the command that shows it" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        (errorOf <$> hwJson home ["lockcoin", coinArg cashCoinTx 0] [])
          `shouldReturn` Right ("The coin " <> Text.pack (coinArg cashCoinTx 0) <> " is on bch, which is hidden. " <> showBch)

    it "is a transaction refused, with its network and the command that shows it" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        (errorOf <$> hwJson home ["show", txidArg cashCoinTx] [])
          `shouldReturn` Right ("The transaction " <> Text.pack (txidArg cashCoinTx) <> " is on bch, which is hidden. " <> showBch)

    -- A payment prepared on bch before the network is hidden: signtx
    -- refuses it before it asks for the mnemonic
    it "is a pending transaction refused, with its network and the command that shows it" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        cashThenHidden home
        setShownNetworks home ["btc", "bch"]
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] []
        setShownNetworks home ["btc"]
        (errorOf <$> hwJson home ["signtx", nosig] [])
          `shouldReturn` Right ("The pending transaction " <> Text.pack nosig <> " is on bch, which is hidden. " <> showBch)

    -- btctest and btctest4 share their keys: the address was handed out
    -- on both, and both are hidden
    it "is an address two hidden test networks share, refused with both named and the command that shows the first" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "btctest"] []
        _ <- answer home ["receive", "--network", "btctest4"] []
        setShownNetworks home ["btc", "bch"]
        (errorOf <$> hwJson home ["show", "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"] [])
          `shouldReturn` Right ("The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest and btctest4, which are hidden. " <> showBtcTest)

    -- The address is of nobody the wallet knows. The six test networks
    -- read it, and all are hidden. newcontact would refuse it, so show
    -- does not advise it.
    it "is an address of somebody else that only hidden networks read, refused by show with those networks and the command that shows the first" $
      withHome $ \home -> do
        newTestPortfolio home
        setShownNetworks home ["btc", "bch"]
        (errorOf <$> hwJson home ["show", "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"] [])
          `shouldReturn` Right ("The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest, btctest4, btcreg, bchtest3, bchtest4 and bchreg, which are hidden. " <> showBtcTest)

    it "is an address of somebody else that only hidden networks read, refused by label the same way" $
      withHome $ \home -> do
        newTestPortfolio home
        setShownNetworks home ["btc", "bch"]
        (errorOf <$> hwJson home ["label", "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih", "rent"] [])
          `shouldReturn` Right ("The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest, btctest4, btcreg, bchtest3, bchtest4 and bchreg, which are hidden. " <> showBtcTest)

    -- With both shown, show asks for --network. With btctest hidden, the
    -- address is on one network as far as hw shows: btctest4.
    it "is found on the one shown network among those that share it, without --network" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "btctest"] []
        _ <- answer home ["receive", "--network", "btctest4"] []
        setShownNetworks home ["btc", "bch", "btctest4"]
        (placeOf <$> hwJson home ["show", "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"] []) `shouldReturn` Right (Place mainPortfolioRef (AnyNetwork btcTest4))

{- verifymsg -}

-- The address is that of a message signed on Bitcoin Cash testnet. It
-- reads on bchtest3 and on bchtest4 alone.
verifySpec :: Spec
verifySpec =
  describe "The address of a message verifymsg checks" $ do
    -- The check reads nothing of the wallet, and its answer names no
    -- network: the signature is valid whatever hw shows
    it "is read when only hidden networks read it, and its signature is checked" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        hwJson home ["verifymsg", Text.unpack bchTestAddrText, Text.unpack bchTestSignature, Text.unpack bchTestMessage] []
          `shouldReturn` ResponseVerifyMsg bchTestMessage bchTestSignature bchTestAddrText True

    it "is read on the hidden network that --network names" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        hwJson home ["verifymsg", Text.unpack bchTestAddrText, Text.unpack bchTestSignature, Text.unpack bchTestMessage, "--network", "bchtest4"] []
          `shouldReturn` ResponseVerifyMsg bchTestMessage bchTestSignature bchTestAddrText True

    it "is read on the one shown network among those that read it, without --network" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch", "bchtest4"]
        hwJson home ["verifymsg", Text.unpack bchTestAddrText, Text.unpack bchTestSignature, Text.unpack bchTestMessage] []
          `shouldReturn` ResponseVerifyMsg bchTestMessage bchTestSignature bchTestAddrText True

{- sync -}

-- The homes show btc alone, and never handed out an address on bch.
syncSpec :: Spec
syncSpec =
  describe "sync with a hidden network" $ do
    let showingBtc home = do
          newTestPortfolio home
          setShownNetworks home ["btc"]
    -- The address paid on bch is within the gap: a sync of bch finds it
    -- by itself
    it "leaves it alone: its funds wait for a sync once the network is shown" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        showingBtc home
        _ <- answer home ["sync"] []
        setShownNetworks home ["btc", "bch"]
        (spendableOn (AnyNetwork bch) <$> hwJson home ["portfolios"] []) `shouldReturn` Right [(mainPortfolioRef, 0)]
        (spendableOn (AnyNetwork bch) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 50000)]

    it "gives no sync of it in its answer" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        showingBtc home
        (fmap (map ((.name) . placeNetwork . fst)) . syncedOf <$> hwJson home ["sync"] []) `shouldReturn` Right ["btc"]

    it "does not name it on the status line of a terminal" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        showingBtc home
        run <- hwOnTerminal [] home ["sync"] []
        runErr run `shouldNotSatisfy` Text.isInfixOf "portfolio0 bch"

    it "does not name it as not synced when its store is down" $
      withChainDownOn [AnyNetwork bch] paidChain $ \home _ -> do
        showingBtc home
        (notSyncedOf <$> hwJson home ["sync"] []) `shouldReturn` Right []

    -- A store that is down on a shown network makes sync exit with 1
    it "exits with 0 when its store is down, and the shown networks are synced" $
      withChainDownOn [AnyNetwork bch] paidChain $ \home _ -> do
        showingBtc home
        run <- hw home ["sync"] []
        runExit run `shouldBe` ExitSuccess

    -- The host serves btc alone: the seven other networks are hidden
    it "does not name it among the networks the host does not serve" $
      withChainServing [AnyNetwork btc] [] paidChain $ \home _ -> do
        showingBtc home
        (notServedOf <$> hwJson home ["sync"] []) `shouldReturn` Right []

{- recover -}

-- The homes show btc alone, and have no wallet before recover.
recoverSpec :: Spec
recoverSpec =
  describe "recover with a hidden network" $ do
    -- portfolio0 of the test mnemonic was paid on bch, and nowhere else
    it "does not search it: a portfolio that was paid there alone is not found" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        setShownNetworks home ["btc"]
        (recoveredOf <$> hwJson home ["recover"] seedOnce) `shouldReturn` Right (Nothing, [])

    it "names the shown networks alone as searched" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        setShownNetworks home ["btc"]
        (searchedOf <$> hwJson home ["recover"] seedOnce) `shouldReturn` Right ["btc"]

    -- The same payment, found once bch is shown
    it "searches it once the network is shown" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        setShownNetworks home ["btc", "bch"]
        (recoveredOf <$> hwJson home ["recover"] seedOnce) `shouldReturn` Right (Just 0, [0])

    it "does not name it as left out when its store is down" $
      withChainDownOn [AnyNetwork bch] paidChain $ \home _ -> do
        setShownNetworks home ["btc"]
        (leftOutOf <$> hwJson home ["recover"] seedOnce) `shouldReturn` Right []

    it "exits with 0 when its store is down, and the shown networks are searched" $
      withChainDownOn [AnyNetwork bch] paidChain $ \home _ -> do
        setShownNetworks home ["btc"]
        run <- hw home ["recover"] seedOnce
        runExit run `shouldBe` ExitSuccess

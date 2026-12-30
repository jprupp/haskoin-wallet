{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What hw shows: the listings, their paging and the view the
-- configuration file names for them, a transaction as hw
-- lays it out, the pending transactions, the balances of the addresses,
-- the coins, the next step shown after a payment or a sweep, the pager of
-- a listing and of a help, the CSV files of --csv, and the spreadsheet of
-- exportsheet, the journal of exportjournal, the journal hw keeps next
-- to the database, and the balance statement and the account statement
-- of report.
--
-- A listing covers the active portfolio, and portfolios and exportsheet
-- every portfolio, the active one marked. A listing over a portfolio comes
-- in sections, one for each network, or for each account for addresses. A
-- section always says where it is in a title line, which in balances
-- also gives the total of the network. pendingtxs lists the active portfolio, in one list sorted by
-- network, each transaction naming its place.
module Haskoin.Wallet.Workflow.OutputSpec (spec) where

import Codec.Archive.Zip (findEntryByPath, fromEntry, toArchive)
import Control.Monad (forM_, replicateM_, void)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Bytewise.Json as Json
import Data.Char (isDigit, isHexDigit)
import Data.IORef (modifyIORef, writeIORef)
import Data.List (elemIndex, findIndex, isInfixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime (..), addDays, addUTCTime, getCurrentTime, showGregorian)
import Data.Word (Word64)
import Database.Persist.Sql (rawExecute)
import Haskoin
import Haskoin.Wallet.Cli.Response (ActiveShown (..), Group (..), GroupOf (..), JournalSwitch (..), Response (..))
import Haskoin.Wallet.Database.Account (CoinTotals (..), NetworkView (..), PortfolioView (..), networkViewSynced)
import Haskoin.Wallet.Database.Address (AddressFunds (..), AddressView (..), CoinBalance (..), coinBalanceUnspendable)
import Haskoin.Wallet.Database.Coin (JsonCoin (..))
import Haskoin.Wallet.Database.Portfolio (AccountRef (..), Place (..), PortfolioRef (..), placedAt)
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Keys (AccountKind (..))
import Haskoin.Wallet.Network (AnyNetwork (..), On (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Haskoin.Wallet.Workflow.TestUtils
import Numeric.Natural (Natural)
import System.Directory (createDirectory, doesDirectoryExist, doesFileExist, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (fileID, fileMode, getFileStatus, modificationTimeHiRes, setFileMode)
import System.Posix.Signals (sigKILL, signalProcess)
import Test.Hspec
import qualified Toml

spec :: Spec
spec = do
  describe "The status line" $ do
    let shown text run = text `Text.isInfixOf` runErr run

    it "tells on a terminal what sync is doing" $
      withChain paidChain $ \home _ -> do
        newTestPortfolio home
        run <- hwOnTerminal [] home ["sync"] []
        run `shouldSatisfy` shown "\rportfolio0 btc: checking the store\ESC[0K"

    it "shows on a sync with nothing new as well" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hwOnTerminal [] home ["sync"] []
        run `shouldSatisfy` shown "\rportfolio0 btc: reading balances  [--------------------]  0/1 addresses\ESC[0K"

    it "is gone from the terminal when sync ends" $
      withChain paidChain $ \home _ -> do
        newTestPortfolio home
        run <- hwOnTerminal [] home ["sync"] []
        runErr run `shouldSatisfy` Text.isSuffixOf "\r\ESC[0K"

    it "leaves the answer of sync as it is off a terminal" $
      withChain paidChain $ \home _ -> do
        synced home
        plain <- hw home ["sync"] []
        run <- hwOnTerminal [] home ["sync"] []
        runOut run `shouldBe` runOut plain

    it "writes nothing off a terminal" $
      withChain paidChain $ \home _ -> do
        newTestPortfolio home
        run <- hw home ["sync"] []
        runErr run `shouldBe` ""

    -- The question comes right after the code that clears the line, so
    -- it starts at the left edge and nothing is left behind it
    it "makes room for the question of a scan" $
      withLyingChain paidChain $ \home _ -> do
        newTestPortfolio home
        run <- hwOnTerminal [] home ["sync"] ["n"]
        run `shouldSatisfy` shown "\r\ESC[0KThe store reports used addresses as far as 1000"

    -- The chain pays portfolio0, so the search has found one portfolio
    -- paid when it looks at portfolio1
    it "tells on a terminal which portfolio recover looks at, after the mnemonic is typed" $
      withChain paidChain $ \home _ -> do
        run <- hwOnTerminal [] home ["recover"] seedOnce
        run `shouldSatisfy` shown "\rrecover: looking at portfolio0, 0 portfolios paid so far\ESC[0K"
        run `shouldSatisfy` shown "\rrecover: looking at portfolio1, 1 portfolio paid so far\ESC[0K"

    -- The funds at paths hw cannot spend from: bip49 at m/49' on Bitcoin,
    -- and the accounts of Bitcoin, at m/44'/0', on Bitcoin Cash. A path
    -- alone would not tell the two networks apart.
    it "tells on a terminal which network and account recover looks at for the funds hw cannot spend" $
      withChain paidChain $ \home _ -> do
        run <- hwOnTerminal [] home ["recover"] seedOnce
        run `shouldSatisfy` shown "\rrecover on btc: looking at /49'/0'/0', 0 accounts paid so far\ESC[0K"
        run `shouldSatisfy` shown "\rrecover on bch: looking at /44'/0'/0', 0 accounts paid so far\ESC[0K"

  listingSpec
  listingViewSpec
  listingReverseSpec
  layoutSpec
  selfPaidSpec
  pendingListSpec
  addressesHoldSpec
  notSyncedSpec
  notSyncedPortfolioSpec
  csvSpec
  exportSheetSpec
  exportJournalSpec
  keptJournalSpec
  reportSpec
  accountReportSpec
  paymentReportSpec
  addressGivenOutLaterSpec
  replacedBlockHashSpec
  staleConfirmationsSpec
  balancesListSpec
  coinsListSpec
  sectionsSpec
  syncAnswerSpec
  pagerSpec
  helpPagerSpec
  beforeQuestionPagerSpec
  addressCodeSpec
  screenWidthSpec
  nextStepSpec

{- Listings -}

-- | How many rows a listing shows, over all its sections
rowsOf :: Response -> Either String Int
rowsOf (ResponseAddresses groups) = Right (sum (length . groupRows <$> groups))
rowsOf (ResponseBalances groups) = Right (sum (length . groupRows . fst <$> groups))
rowsOf (ResponseTxs groups) = Right (length (listedRows groups))
rowsOf (ResponsePendingTxs _ held) = Right (length held)
rowsOf answered@(ResponseCoins _) = length <$> coinRowsOf (const ()) answered
rowsOf other = Left (show other)

-- | What names each row of a listing, as --after takes it: the address,
-- the coin, the txid, or the hash of a pending transaction as shown. The
-- sections of a listing come one after the other.
keysOf :: Response -> Either String [String]
keysOf (ResponseAddresses groups) = Right [Text.unpack (addressViewAddress addr) | g <- groups, (addr, _, _) <- groupRows g]
keysOf (ResponseBalances groups) = Right [Text.unpack (addressViewAddress addr) | (g, _) <- groups, (addr, _, _) <- groupRows g]
keysOf (ResponseTxs groups) = Right [Text.unpack (txHashToHex (chainTxid status)) | ListedTx info _ <- listedRows groups, OnChain status <- [txInfoStatus info]]
keysOf (ResponsePendingTxs _ held) = Right [Text.unpack (txHashToHex (pendingShownHash status)) | Pending status <- txInfoStatus . placedInfo <$> held]
keysOf answered@(ResponseCoins _) = map (\outpoint -> Text.unpack (txHashToHex outpoint.hash) <> ":" <> show outpoint.index) <$> coinRowsOf jsonCoinOutpoint answered
keysOf other = Left (show other)

-- | The listings, each with one row in a synced home with a payment
-- prepared: the address paid, the payment received, its coin, the payment
-- prepared, and the address that holds the coin
listings :: [String]
listings = ["addresses", "txs", "coins", "pendingtxs", "balances"]

-- | The time of each transaction an answer lists
timesOf :: Response -> Either String [Maybe UTCTime]
timesOf (ResponseTxs groups) = Right [chainTime (chainOf (listedTxInfo listed)) | listed <- listedRows groups]
timesOf other = Left (show other)

listingSpec :: Spec
listingSpec = do
  -- The fake store gives every transaction the time 1700000000
  describe "The history txs lists" $
    it "gives each transaction the time the store gives it" $
      withChain paidChain $ \home _ -> do
        synced home
        (timesOf <$> hwJson home ["txs"] []) `shouldReturn` Right [Just seenTime]

  describe "A listing" $ do
    it "shows every row without --max" $
      withHome $ \home -> do
        newTestPortfolio home
        replicateM_ 6 (answer home ["receive"] [])
        (rowsOf <$> hwJson home ["addresses"] []) `shouldReturn` Right 6

    -- The title of the account takes one line, though --network and
    -- --type narrow the listing to it. The header takes two lines: the
    -- headings, and the line under them. Each of the 6 addresses takes
    -- one row: 1 + 2 + 6 = 9.
    it "shows each address on one row under the title of its account and a header with addresses --tabular, for one account" $
      withHome $ \home -> do
        newTestPortfolio home
        replicateM_ 6 (answer home ["receive"] [])
        listed <- runOut <$> hw home ["addresses", "--network", "btc", "--type", "bip44", "--tabular"] []
        length (Text.lines listed) `shouldBe` 9

    -- The listing covers every account of the portfolio, so its section
    -- says which account it is, above the two lines of the header and the
    -- row of the address
    it "puts the title of the account above the header with addresses --tabular, over the whole portfolio" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        listed <- Text.lines . runOut <$> hw home ["addresses", "--tabular"] []
        (take 1 listed, length listed) `shouldBe` (["portfolio0  btc  bip44"], 4)

    -- The header takes two lines. A portfolio that has no address yet has
    -- one row, with no network.
    it "shows a portfolio on one row under a header with portfolios --tabular" $
      withHome $ \home -> do
        newTestPortfolio home
        listed <- runOut <$> hw home ["portfolios", "--tabular"] []
        length (Text.lines listed) `shouldBe` 3

    -- The payment waits in the mempool. Yellow is colour 33 of the
    -- terminal. --no-pager prints the listing itself.
    it "shows what a portfolio cannot spend yet in yellow on a terminal" $
      withChain (Chain 800002 [(payment, Nothing)]) $ \home _ -> do
        synced home
        run <- hwOnScreen [] home ["portfolios", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "unspendable \ESC[0;33m0.00050000\ESC[0m btc"

    -- The title of the network takes one line, though --network narrows
    -- the listing to it, the header two lines, and the coin of the
    -- payment one row: 1 + 2 + 1 = 4
    it "shows each coin on one row under the title of its network and a header with coins --tabular, on one network" $
      withChain paidChain $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["coins", "--network", "btc", "--tabular"] []
        length (Text.lines listed) `shouldBe` 4

    -- The title of the network with its total, the two lines of the
    -- header, and the address paid on one row
    it "shows each address on one row under the title of its network and a header with balances --tabular" $
      withChain paidChain $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["balances", "--tabular"] []
        length (Text.lines listed) `shouldBe` 4

    -- The header takes two lines, and the payment prepared one row
    it "shows each pending transaction on one row under a header with pendingtxs --tabular" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        listed <- runOut <$> hw home ["pendingtxs", "--tabular"] []
        length (Text.lines listed) `shouldBe` 3

    it "shows the row of each listing" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        forM_ listings $ \listing ->
          (rowsOf <$> hwJson home [listing] []) `shouldReturn` Right 1

    -- 2^64 + 1 wrapped around to 1, and showed one address of the three
    it "shows every row with a --max past 64 bits, rather than wrapping around" $
      withHome $ \home -> do
        newTestPortfolio home
        replicateM_ 3 $ answer home ["receive"] []
        (rowsOf <$> hwJson home ["addresses", "--max", "18446744073709551617"] []) `shouldReturn` Right 3

    it "refuses a --max of 0" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hw home ["addresses", "--max", "0"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "option --max: 0 is not a number of rows: give a whole number, 1 or more"

    it "refuses to start after a row that is not in it" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (errorOf <$> hwJson home ["addresses", "--after", Text.unpack (internalAddrsText !! 0)] [])
          `shouldReturn` Right ("The address " <> internalAddrsText !! 0 <> " is not among the addresses listed")

    -- Every view writes the path of an address first, but --after is a
    -- cursor that a listing gives as an address
    it "refuses a path after --after, and says that it takes an address" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (errorOf <$> hwJson home ["addresses", "--after", "bip44/0/0"] [])
          `shouldReturn` Right "bip44/0/0 is not an address: --after takes the address of a row of the listing"

    -- The payment of the wallet in block 800001, a94ab55b, spent the coin
    -- of the payment to the wallet, a16ab47f:0, copied from a listing of before
    it "refuses a coin that was spent after coins --after, with the transaction that spent it" $
      withChain spentChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["coins", "--after", "a16ab47f:0"] []) `shouldReturn` Right "The coin a16ab47f:0 was spent by the transaction a94ab55b. hw show a94ab55b shows it"

    it "refuses a word that is no address after balances --after, and says that it takes an address" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["balances", "--after", "nonsense"] [])
          `shouldReturn` Right "nonsense is not an address: --after takes the address of a row of the listing"

    -- portfolio1 is a portfolio of its own, without any row. pendingtxs
    -- lists every portfolio, as "The pending transactions pendingtxs
    -- lists" checks.
    it "shows the rows of the active portfolio only, but for pendingtxs" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        newTestPortfolio home
        let ofActive = filter (/= "pendingtxs") listings
        forM_ ofActive $ \listing ->
          (rowsOf <$> hwJson home [listing] []) `shouldReturn` Right 1
        switchTo home 0 1
        forM_ ofActive $ \listing ->
          (rowsOf <$> hwJson home [listing] []) `shouldReturn` Right 0

    -- Two of each: the addresses /0/0 and /0/1, the two payments to them,
    -- their coins, and a payment prepared from each coin
    it "shows --max rows of each listing, then the rows after the one --after names" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--fee-rate", "10"] []
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", "--coin", coinArg newerPayment 0, "--fee-rate", "10"] []
        forM_ listings $ \listing -> do
          keys <- either fail return . keysOf =<< hwJson home [listing] []
          length keys `shouldBe` 2
          (keysOf <$> hwJson home [listing, "--max", "1"] []) `shouldReturn` Right [keys !! 0]
          (keysOf <$> hwJson home [listing, "--after", keys !! 0] []) `shouldReturn` Right [keys !! 1]
          (rowsOf <$> hwJson home [listing, "--after", keys !! 1] []) `shouldReturn` Right 0

    -- The two rows of each listing of the test before
    it "shows the rows of each listing from the last to the first with --reverse, and pages them in that order" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--fee-rate", "10"] []
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", "--coin", coinArg newerPayment 0, "--fee-rate", "10"] []
        forM_ listings $ \listing -> do
          keys <- either fail return . keysOf =<< hwJson home [listing] []
          length keys `shouldBe` 2
          (keysOf <$> hwJson home [listing, "--reverse"] []) `shouldReturn` Right [keys !! 1, keys !! 0]
          (keysOf <$> hwJson home [listing, "--reverse", "--max", "1"] []) `shouldReturn` Right [keys !! 1]
          (keysOf <$> hwJson home [listing, "--reverse", "--after", keys !! 1] []) `shouldReturn` Right [keys !! 0]
          (rowsOf <$> hwJson home [listing, "--reverse", "--after", keys !! 0] []) `shouldReturn` Right 0

    -- The address at /0/0 was given out first, then the one at /0/1
    it "lists the addresses from the first one given out with --reverse" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        _ <- answer home ["receive"] []
        (addressesOf <$> hwJson home ["addresses", "--reverse"] [])
          `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", ""), ("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "")]

    -- The listings of the test before that name a row by a hash. A coin is
    -- the short id of its txid, then its index.
    it "shows the rows after the one --after names by its short id" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--fee-rate", "10"] []
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", "--coin", coinArg newerPayment 0, "--fee-rate", "10"] []
        let shortKey key = shortOf key <> dropWhile (/= ':') key
        forM_ ["txs", "coins", "pendingtxs"] $ \listing -> do
          keys <- either fail return . keysOf =<< hwJson home [listing] []
          (keysOf <$> hwJson home [listing, "--after", shortKey (keys !! 0)] []) `shouldReturn` Right [keys !! 1]

    -- btctest and btctest4 share their keys, so each has the address in a
    -- section of its own: starting in the first of them would loop
    it "refuses to start addresses after an address two test networks share, and asks for the --network" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "btctest"] []
        _ <- answer home ["receive", "--network", "btctest4"] []
        (errorOf <$> hwJson home ["addresses", "--after", "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"] [])
          `shouldReturn` Right "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest and btctest4: give the --network"

    -- Two addresses handed out on each network, the same two. The newer,
    -- /0/1, is listed first, then mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih at
    -- /0/0.
    it "starts addresses after an address two test networks share on the --network named" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "btctest"] []
        _ <- answer home ["receive", "--network", "btctest"] []
        _ <- answer home ["receive", "--network", "btctest4"] []
        newer <- receiveWith home ["--network", "btctest4"]
        (addressesOf <$> hwJson home ["addresses", "--network", "btctest4", "--after", newer] [])
          `shouldReturn` Right [("mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih", "")]

    -- The host serves btctest and btctest4 alone, and the coin is at the
    -- address on both
    it "refuses to start balances after an address two test networks share, and asks for the --network" $
      withChainServing [AnyNetwork btcTestnet3, AnyNetwork btcTest4] [] (confirmedChain testnetCoinTx) $ \home _ -> do
        testnetCoinSynced home
        (errorOf <$> hwJson home ["balances", "--after", "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"] [])
          `shouldReturn` Right "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is on btctest and btctest4: give the --network"

    -- The two payments of the test before, signed. The newer is listed
    -- first.
    it "shows the pending transactions after the signed one --after names by its txid" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        older <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--fee-rate", "10"] []
        newer <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", "--coin", coinArg newerPayment 0, "--fee-rate", "10"] []
        olderId <- txidOf =<< txOf =<< answer home ["signtx", older] seedOnce
        newerId <- txidOf =<< txOf =<< answer home ["signtx", newer] seedOnce
        (keysOf <$> hwJson home ["pendingtxs", "--after", newerId] []) `shouldReturn` Right [olderId]

    -- No pending transaction has a hash that starts with 00000000
    it "refuses a pending transaction --after names that the wallet does not have, by the hash typed" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["pendingtxs", "--after", "00000000"] [])
          `shouldReturn` Right "The pending transaction 00000000 is not among those listed"

-- | The key listing-view of the configuration file, for a user who always
-- wants the same view, and --compact, which brings back the compact view
listingViewSpec :: Spec
listingViewSpec =
  describe "The view of the listings that the configuration file names" $ do
    -- Each column is as wide as its heading, which is longer than the
    -- cells under it. The portfolio has one address on btc, and never
    -- synced there.
    it "shows a listing in that view when no option asks for one" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        setListingView home "tabular"
        listed <- Text.lines . runOut <$> hw home ["portfolios"] []
        take 1 listed `shouldBe` ["  │ Wallet  │ Fingerprint │ Portfolio  │ Network │              Total │          Spendable │        Unspendable │ Coins │ Addresses │ Description"]
        listed `shouldContain` ["* │ wallet0 │ bc560f95    │ portfolio0 │ btc     │         not synced │                    │                    │       │         1 │"]

    -- Only the verbose view gives the block of a coin
    it "can be the verbose view" $
      withChain paidChain $ \home _ -> do
        synced home
        setListingView home "verbose"
        run <- hw home ["coins"] []
        Text.lines (runOut run) `shouldContain` ["  Block    : 800000"]

    -- A table has a line of dashes under its headings, which no other
    -- view has: the second line, or the third under the title of a
    -- section. The payment prepared gives each listing a row.
    it "is the view of each of the six listings" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        setListingView home "tabular"
        let ruleOfTable line = not (Text.null line) && Text.all (`elem` ("─┼" :: String)) line
        forM_ ("portfolios" : listings) $ \listing -> do
          listed <- Text.lines . runOut <$> hw home [listing] []
          -- The name of the listing goes with the check, so that a
          -- failure tells which listing it was
          (listing, any ruleOfTable (take 3 listed)) `shouldBe` (listing, True)

    -- The compact view of a portfolio nothing has paid, in four lines:
    -- the line of its wallet, its name, marked as the active portfolio,
    -- the day it was created, which is today, and that it has no address
    -- yet
    it "gives way to --compact, which shows the compact view" $
      withHome $ \home -> do
        newTestPortfolio home
        setListingView home "tabular"
        listed <- Text.lines . runOut <$> hw home ["portfolios", "--compact"] []
        (take 2 listed, drop 3 listed) `shouldBe` (["wallet0  fingerprint bc560f95", "  * portfolio0"], ["      no addresses yet"])

    -- Only the verbose view gives the output descriptor of an account
    it "gives way to the view another option asks for" $
      withHome $ \home -> do
        newTestPortfolio home
        setListingView home "tabular"
        run <- hw home ["portfolios", "--verbose"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\n          Descriptor: pkh([bc560f95/44h/0h/0h]"

    -- A script that reads the JSON answers is not affected by the view
    it "leaves the JSON answer of a listing as it is" $
      withHome $ \home -> do
        newTestPortfolio home
        setListingView home "tabular"
        (portfolioRefsOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right [mainPortfolioRef]

    -- lockcoin answers with one coin, as a listing of coins does, but it
    -- is not a listing. The block is in its verbose view only.
    it "leaves a command that answers with one element in its own view" $
      withChain paidChain $ \home _ -> do
        synced home
        setListingView home "tabular"
        run <- hw home ["lockcoin", coinArg payment 0] []
        Text.lines (runOut run) `shouldContain` ["  Block    : 800000"]

-- | The key listing-reverse of the configuration file, for a user who
-- always reads the oldest row first, and --no-reverse, which brings back
-- the usual order. The address at /0/0 was given out first, then the one
-- at /0/1. The second line of each address says it is unused.
listingReverseSpec :: Spec
listingReverseSpec =
  describe "The reverse order of the listings that the configuration file asks for" $ do
    let twoAddresses home = do
          newTestPortfolio home
          _ <- answer home ["receive"] []
          _ <- answer home ["receive"] []
          return ()
        addressLines = filter ("bip44/" `Text.isPrefixOf`) . Text.lines . runOut
    it "lists the rows of a listing in the reverse order on the screen when no option asks for one" $
      withHome $ \home -> do
        twoAddresses home
        setListingReverse home True
        (addressLines <$> hw home ["addresses"] [])
          `shouldReturn` ["bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg"]

    it "lists the rows in the usual order when the key is off, as without it" $
      withHome $ \home -> do
        twoAddresses home
        setListingReverse home False
        (addressLines <$> hw home ["addresses"] [])
          `shouldReturn` ["bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    it "gives way to --no-reverse, which lists the rows in the usual order" $
      withHome $ \home -> do
        twoAddresses home
        setListingReverse home True
        (addressLines <$> hw home ["addresses", "--no-reverse"] [])
          `shouldReturn` ["bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    -- A script that pages through the JSON answers reads the same rows
    -- whatever the file says
    it "leaves the JSON answer of a listing in the usual order" $
      withHome $ \home -> do
        twoAddresses home
        setListingReverse home True
        (addressesOf <$> hwJson home ["addresses"] [])
          `shouldReturn` Right [("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", ""), ("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "")]

    it "leaves --reverse to reverse the JSON answer of a listing" $
      withHome $ \home -> do
        twoAddresses home
        setListingReverse home True
        (addressesOf <$> hwJson home ["addresses", "--reverse"] [])
          `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", ""), ("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "")]

    -- With the reverse order, the payment of 50000 comes first, then the
    -- one of 30000: 50000 + 30000 = 80000
    it "is the order of txs too, each transaction with the balance after it" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        setListingReverse home True
        listed <- runOut <$> hw home ["txs", "--verbose"] []
        filter ("Balance" `Text.isInfixOf`) (Text.lines listed)
          `shouldBe` ["  Balance  : 0.00050000 btc", "  Balance  : 0.00080000 btc"]

{- Transactions as hw shows them -}

-- | A payment of 50000 to the first receiving address of the test wallet,
-- from another wallet that keeps 70000 of change at an address of its own.
-- The store gives its input 121000, so that its fee is 1000. The payer
-- spends from otherAddr 0.
paymentWithPayerChange :: Tx 'Btc
paymentWithPayerChange = fundingTx 9 [(externalAddr 0, 50000), (otherAddr 1, 70000)]

-- | What hw shows of the payment of 20000 prepared in a synced home
shownPayment :: FilePath -> [String] -> IO Text
shownPayment home options = runOut <$> hw home (["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] <> options) []

-- | What a view shows of a payment of 20000 to another wallet and of 10000
-- to /0/1 of the portfolio, from the coin of 50000: the other wallet,
-- then the address of the portfolio with its path, under To, and the
-- change under Change. One input and three outputs make 260 bytes, so
-- the fee at 10 satoshis a byte is 2600, and the change 50000 - 20000 -
-- 10000 - 2600 = 17400.
selfPaidLines :: Text
selfPaidLines =
  "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc\n"
    <> "             1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  0.00010000 btc  bip44/0/1\n"
    <> "  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00017400 btc  bip44/1/0\n"

-- | The arguments that pay 20000 to another wallet and 10000 to /0/1 of
-- the portfolio, after the command
selfPaying :: [String]
selfPaying = [fixedTo (otherAddr 0) "0.0002", fixedTo (externalAddr 1) "0.0001", "--fee-rate", "10"]

-- A receiving address of the portfolio that the user names as a recipient
-- is a payment to check, as any recipient: it is under To, and not under
-- Change, where it read as an address hw chose. synced hands out /0/0,
-- and a second receive hands out /0/1.
selfPaidSpec :: Spec
selfPaidSpec =
  describe "A payment that pays a receiving address of its own portfolio" $ do
    it "shows that address under To, after the other recipient, and the change under Change" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        run <- hw home ("preparetx" : selfPaying) []
        runOut run `shouldSatisfy` Text.isInfixOf selfPaidLines

    it "is shown the same way by signtx, before the mnemonic" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        nosig <- nosigOf =<< txOf =<< answer home ("preparetx" : selfPaying) []
        run <- hw home ["signtx", nosig] seedOnce
        shownBeforeMnemonic run `shouldSatisfy` Text.isInfixOf selfPaidLines

    -- The wallet deleted the payment after writing its file, as a second
    -- computer with the same wallet never held it
    it "is shown the same way when it is read from a file" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        nosig <- nosigOf =<< txOf =<< answer home ("preparetx" : selfPaying <> ["--output", home </> "unsigned.psbt"]) []
        _ <- answer home ["deletetx", nosig, "--yes"] []
        run <- hw home ["show", home </> "unsigned.psbt"] []
        runOut run `shouldSatisfy` Text.isInfixOf selfPaidLines

    -- The command that sends syncs the wallet, so the payment is in the
    -- history, as the store reports it
    it "is shown the same way in the history, once it is sent" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        txid <- txidOf =<< txOf =<< answer home ("send" : selfPaying) seedOnce
        run <- hw home ["show", txid] []
        runOut run `shouldSatisfy` Text.isInfixOf selfPaidLines

-- The payment of 20000 spends the coin of 50000 at /0/0, and leaves 27740
-- of change
layoutSpec :: Spec
layoutSpec =
  describe "A transaction as hw shows it" $ do
    it "shows the addresses of the wallet a payment spends from, with their paths" $
      withChain paidChain $ \home _ -> do
        synced home
        shown <- shownPayment home []
        shown `shouldSatisfy` Text.isInfixOf "  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0\n"

    it "shows the labels of the addresses of the wallet" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["label", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "salary"] []
        shown <- shownPayment home []
        shown `shouldSatisfy` Text.isInfixOf "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0\n             \"salary\"\n"

    it "shows the recipients of a payment" $
      withChain paidChain $ \home _ -> do
        synced home
        shown <- shownPayment home []
        shown `shouldSatisfy` Text.isInfixOf "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc\n"

    it "shows the change of a payment, at its change address" $
      withChain paidChain $ \home _ -> do
        synced home
        shown <- shownPayment home []
        shown `shouldSatisfy` Text.isInfixOf "  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0\n"

    it "shows the change a payment sends back to the address it spends from" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        shown <- shownPayment home ["--spend-from", textOf (externalAddr 0), "--change-back", textOf (externalAddr 0)]
        shown `shouldSatisfy` Text.isInfixOf "  Change   : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00027740 btc  bip44/0/0\n"

    -- /0/1 holds a coin the payment does not spend. hw cannot tell this
    -- change from a payment to /0/1, so the user checks it as one.
    it "shows the change --change-back sends to a receiving address the payment does not spend from under To, with its path" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        shown <- shownPayment home ["--spend-from", textOf (externalAddr 0), "--change-back", textOf (externalAddr 1)]
        shown `shouldSatisfy` Text.isInfixOf ("  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc\n" <> "             1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  0.00027740 btc  bip44/0/1\n")
        shown `shouldNotSatisfy` Text.isInfixOf "  Change   : "

    -- The payer's coins are worth 121000, nothing to the wallet
    it "shows the addresses the payer of a payment received spends from, without their amounts, in txs --verbose" $
      withChain (confirmedChain paymentWithPayerChange) $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs", "--verbose"] []
        listed `shouldSatisfy` Text.isInfixOf "  From     : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\n"

    it "shows the address of the wallet a payment received is sent to, with its path, in txs --verbose" $
      withChain (confirmedChain paymentWithPayerChange) $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs", "--verbose"] []
        listed `shouldSatisfy` Text.isInfixOf "  To       : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0\n"

    -- A portfolio has an address at /0/0 in each of its accounts on btc,
    -- so the path names the type of the account
    it "shows the type and the path of the address of the portfolio a payment received is paid at, in txs" $
      withChain (confirmedChain paymentWithPayerChange) $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs"] []
        listed `shouldSatisfy` Text.isInfixOf "\n  balance 0.00050000 btc, at bip44/0/0\n"

    -- Blue is colour 34 of the terminal, and 3 sets italics, as labels
    -- have them. --no-pager prints the listing itself, which a pager would
    -- read.
    it "shows the path of an address of the wallet in blue on a terminal" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hwOnScreen [] home ["txs", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "at \ESC[0;34mbip44/0/0\ESC[0m"

    it "shows the label of an address of the wallet in its blue on a terminal, in italics" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["label", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "rent"] []
        run <- hwOnScreen [] home ["txs", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "\ESC[0;34;3m\"rent\""

    -- Yellow is colour 33 of the terminal. The address is of portfolio1,
    -- which receive gave out while it was active, and portfolio0 is active
    -- when show shows it.
    it "says in yellow on a terminal that an answer is about another portfolio than the active one" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        switchTo home 0 1
        addr <- receiveWith home []
        switchTo home 0 0
        run <- hwOnScreen [] home ["show", addr]
        runOut run `shouldSatisfy` Text.isInfixOf "portfolio1\ESC[0m, \ESC[0;33mnot the active portfolio0\ESC[0m"

    it "shows an address of the wallet in full in blue on a terminal, in txs --verbose" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hwOnScreen [] home ["txs", "--verbose", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "\ESC[0;34m1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\ESC[0m"

    -- portfolio0 pays 20000 of its coin of 50000 to the first receiving
    -- address of portfolio1, 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo. Blue is
    -- colour 34 of the terminal, and 2 is faint. The 20000 leave
    -- portfolio0, so they are not green, as what it receives is.
    it "shows an address of another portfolio that a payment pays in blue on a terminal, its value in no colour, its path and its portfolio faint" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        _ <- answer home ["preparetx", fixedTo account1Addr "0.0002", "--fee-rate", "10"] []
        run <- hwOnScreen [] home ["pendingtxs", "--verbose", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "\ESC[0;34m17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo\ESC[0m  0.00020000 btc  \ESC[0;2mbip44/0/0 of portfolio1\ESC[0m"

    it "shows the path and the portfolio of an address of another portfolio that a payment pays in blue on a terminal, in the compact view" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        _ <- answer home ["preparetx", fixedTo account1Addr "0.0002", "--fee-rate", "10"] []
        run <- hwOnScreen [] home ["pendingtxs", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "to \ESC[0;34mbip44/0/0 of portfolio1\ESC[0m"

    it "does not show the change the payer of a payment received keeps, in either view" $
      withChain (confirmedChain paymentWithPayerChange) $ \home _ -> do
        synced home
        compact <- runOut <$> hw home ["txs"] []
        verbose <- runOut <$> hw home ["txs", "--verbose"] []
        compact `shouldNotSatisfy` Text.isInfixOf (Text.pack (textOf (otherAddr 1)))
        verbose `shouldNotSatisfy` Text.isInfixOf (Text.pack (textOf (otherAddr 1)))

    -- The title of the network and a blank line, then the two lines of
    -- the transaction: 2 + 2 = 4
    it "lists each transaction in two lines without --verbose, under the title of its network" $
      withChain (confirmedChain paymentWithPayerChange) $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs", "--network", "btc"] []
        length (Text.lines listed) `shouldBe` 4

    -- The title of the network, a blank line, then the two payments, two
    -- lines each, and a blank line between them
    it "sets the transactions apart with a blank line without --verbose" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs", "--network", "btc"] []
        map Text.null (Text.lines listed) `shouldBe` [False, True, False, False, True, False, False]

    -- The title of the network takes one line. The header takes two
    -- lines: the headings, and the line under them. Each of the two
    -- payments takes one row: 1 + 2 + 2 = 5.
    it "lists each transaction on one row under a header with --tabular" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs", "--network", "btc", "--tabular"] []
        length (Text.lines listed) `shouldBe` 5

    -- The newest payment brought 30000 to the 50000: 50000 + 30000 = 80000
    it "puts the balance after each transaction next to its amount with --tabular" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs", "--network", "btc", "--tabular"] []
        -- The title and the two lines of the header come first
        map (Text.isInfixOf "│    +0.00030000 btc │     0.00080000 btc │") (Text.lines listed) `shouldBe` [False, False, False, True, False]
        map (Text.isInfixOf "│    +0.00050000 btc │     0.00050000 btc │") (Text.lines listed) `shouldBe` [False, False, False, False, True]

    -- The newest payment brought 30000 to the 50000 at /0/1: 50000 + 30000
    -- = 80000
    it "shows the balance after each transaction, the newest with what the portfolio holds on the network" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs"] []
        filter ("balance" `Text.isInfixOf`) (Text.lines listed)
          `shouldBe` [ "  balance 0.00080000 btc, at bip44/0/1",
                       "  balance 0.00050000 btc, at bip44/0/0"
                     ]

    it "shows the balance after each transaction as a field in txs --verbose" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        listed <- runOut <$> hw home ["txs", "--verbose"] []
        filter ("Balance" `Text.isInfixOf`) (Text.lines listed)
          `shouldBe` ["  Balance  : 0.00080000 btc", "  Balance  : 0.00050000 btc"]

    it "writes the balance after each transaction in satoshis with --json" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        run <- hw home ["txs", "--json"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\"balance\": 80000"
        runOut run `shouldSatisfy` Text.isInfixOf "\"balance\": 50000"

    -- The transaction after the newest one keeps the balance it has in the
    -- whole listing: 80000 - 30000 = 50000
    it "gives the transaction after the one --after names the balance it has in the whole listing" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        Right (newest : _) <- keysOf <$> hwJson home ["txs"] []
        (txBalancesOf <$> hwJson home ["txs", "--after", newest] []) `shouldReturn` Right [Just 50000]

    -- The payment of 50000 comes first, then the one of 30000:
    -- 50000 + 30000 = 80000
    it "lists the oldest transaction first with --reverse, each with the balance after it" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        (txBalancesOf <$> hwJson home ["txs", "--reverse"] []) `shouldReturn` Right [Just 50000, Just 80000]

    it "gives the transaction after the one --after names with --reverse the balance it has in the whole listing" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        Right (oldest : _) <- keysOf <$> hwJson home ["txs", "--reverse"] []
        (txBalancesOf <$> hwJson home ["txs", "--reverse", "--after", oldest] []) `shouldReturn` Right [Just 80000]

    -- The payment of 20000 with its fee of 2260: 50000 - 22260 = 27740
    it "counts an unconfirmed payment in the balance of the newest transaction" $
      withChain paidChain $ \home _ -> do
        _ <- sentPayment home
        _ <- answer home ["sync"] []
        (txBalancesOf <$> hwJson home ["txs"] []) `shouldReturn` Right [Just 27740, Just 50000]

    it "shows no balance in a transaction a command answers with" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0001"] []
        runOut run `shouldNotSatisfy` Text.isInfixOf "Balance"

    -- The store saw the payment at 22:13:20 UTC, 23:13:20 in Central
    -- Europe in November
    it "shows the time of a transaction in the time zone of the computer, to the minute" $
      withChain (confirmedChain paymentWithPayerChange) $ \home _ -> do
        synced home
        listed <- runOut <$> hwWithEnv [("TZ", centralEurope)] home ["txs"] []
        listed `shouldSatisfy` Text.isInfixOf "  14 Nov 2023 23:13     +0.00050000 btc  "

    it "shows the time of a transaction to the second, with its time zone, in txs --verbose" $
      withChain (confirmedChain paymentWithPayerChange) $ \home _ -> do
        synced home
        listed <- runOut <$> hwWithEnv [("TZ", centralEurope)] home ["txs", "--verbose"] []
        listed `shouldSatisfy` Text.isInfixOf "  Time     : 14 Nov 2023 23:13:20 CET\n"

    -- A zone an hour ahead of UTC, and two hours ahead in its summer time,
    -- from 10 to 20 November. 22:13:20 UTC on 14 November is then 00:13:20
    -- the next day. Today's offset would give 23:13, unless the tests run
    -- in that summer time.
    it "shows the time of a transaction with the offset of its day, summer time or not" $
      withChain (confirmedChain paymentWithPayerChange) $ \home _ -> do
        synced home
        listed <- runOut <$> hwWithEnv [("TZ", "XST-1XDT,J314/0,J324/0")] home ["txs"] []
        listed `shouldSatisfy` Text.isInfixOf "  15 Nov 2023 00:13     +0.00050000 btc  "

    -- Paying the second receiving address from the first leaves 27740 of
    -- change at /1/0: both outputs are the wallet's. The address the user
    -- named is the one paid, and the new change address has the change,
    -- as in a payment to another wallet.
    it "shows the address a transaction between addresses of the wallet pays under To, and its change under Change" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        synced home
        shown <- runOut <$> hw home ["preparetx", fixedTo (externalAddr 1) "0.0002", "--spend-from", textOf (externalAddr 0), "--fee-rate", "10"] []
        let firstLine = Text.takeWhile (/= '\n') shown
            (_, sent) = Text.breakOn "  To       : " shown
        firstLine `shouldSatisfy` Text.isInfixOf "  Internal  "
        Text.takeWhile (/= '\n') <$> take 2 (Text.splitOn "\n" sent)
          `shouldBe` [ "  To       : 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg  0.00020000 btc  bip44/0/1",
                       "  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0"
                     ]

{- Pending transactions -}

-- | A home with portfolio0 and portfolio1 of the test wallet, synced with
-- 'twoPortfoliosTx', and a payment prepared in each: 20000 from the coin
-- of 50000 of portfolio0, then 10000 from the coin of 30000 of portfolio1,
-- while it is active. portfolio0 is active again afterwards.
twoPortfoliosPending :: FilePath -> IO ()
twoPortfoliosPending home = do
  syncedTwoPortfolios home
  _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
  switchTo home 0 1
  _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", "--fee-rate", "10"] []
  switchTo home 0 0

-- | A chain that pays portfolio0 of the test wallet on two networks: on
-- btc 50000 at the bip44 /0/0 and 30000 at the bip44 /0/1, and on bch
-- 50000 at the bip44 /0/0
twoNetworksChain :: Chain
twoNetworksChain = Chain 800002 [(payment, Just 800000), (newerPayment, Just 800000), (cashCoinTx, Just 800000)]

-- | A home with portfolio0 of the test wallet, synced with
-- 'twoNetworksChain', and three payments prepared in this order: one
-- from the coin of 50000 on btc, one on bch, and one from the coin of
-- 30000 on btc. The nosigHash of each, in that order.
threePendingOnTwoNetworks :: FilePath -> IO (String, String, String)
threePendingOnTwoNetworks home = do
  newTestPortfolio home
  _ <- answer home ["receive"] []
  _ <- answer home ["receive", "--network", "bch"] []
  _ <- answer home ["sync"] []
  olderOnBtc <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--fee-rate", "10"] []
  onBch <- nosigOf =<< txOf =<< answer home ["preparetx", cashFixedTo (otherAddr 0) "0.0002", "--network", "bch", "--fee-rate", "10"] []
  newerOnBtc <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", "--coin", coinArg newerPayment 0, "--fee-rate", "10"] []
  return (olderOnBtc, onBch, newerOnBtc)

-- | Where each pending transaction pendingtxs lists is
pendingPlacesOf :: Response -> Either String [Place]
pendingPlacesOf (ResponsePendingTxs _ held) = Right (placedAt <$> held)
pendingPlacesOf other = Left (show other)

-- | The network of each pending transaction pendingtxs lists, with its
-- nosigHash
pendingNetworksOf :: Response -> Either String [(String, String)]
pendingNetworksOf (ResponsePendingTxs _ held) =
  Right [((placeNetwork (placedAt value)).name, Text.unpack (txHashToHex (pendingNosigHash status))) | value <- held, Pending status <- [txInfoStatus (placedInfo value)]]
pendingNetworksOf other = Left (show other)

-- | When each pending transaction pendingtxs lists was created
createdTimesOf :: Response -> Either String [Maybe UTCTime]
createdTimesOf (ResponsePendingTxs _ held) = Right (created . placedInfo <$> held)
  where
    created info = case txInfoStatus info of
      Pending status -> pendingCreated status
      OnChain _ -> Nothing
createdTimesOf other = Left (show other)

pendingListSpec :: Spec
pendingListSpec =
  describe "The pending transactions pendingtxs lists" $ do
    -- portfolio0 is active, and each portfolio has one
    it "are those of every portfolio, each with its place" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        twoPortfoliosPending home
        (pendingPlacesOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right [mainPlace, portfolio1Place]

    it "are the same whichever portfolio is active" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        twoPortfoliosPending home
        switchTo home 0 1
        (pendingPlacesOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right [mainPlace, portfolio1Place]

    -- The payment is of portfolio0 of wallet1, and portfolio0 of wallet0
    -- is active
    it "are those of every wallet" $
      withChain (chainPaying externalAddr2) $ \home _ -> do
        paymentOfSecondWallet home
        switchTo home 0 0
        (pendingPlacesOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right [Place (PortfolioRef 1 0) (AnyNetwork btc)]

    -- The payment on bch was prepared between the two on btc. btc comes
    -- before bch among the networks of a portfolio.
    it "are sorted by network, in the order of the networks of a portfolio, and the newest first on each" $
      withChain twoNetworksChain $ \home _ -> do
        (olderOnBtc, onBch, newerOnBtc) <- threePendingOnTwoNetworks home
        (pendingNetworksOf <$> hwJson home ["pendingtxs"] [])
          `shouldReturn` Right [("btc", newerOnBtc), ("btc", olderOnBtc), ("bch", onBch)]

    it "keep the order of the networks with --reverse, the oldest first on each" $
      withChain twoNetworksChain $ \home _ -> do
        (olderOnBtc, onBch, newerOnBtc) <- threePendingOnTwoNetworks home
        (pendingNetworksOf <$> hwJson home ["pendingtxs", "--reverse"] [])
          `shouldReturn` Right [("btc", olderOnBtc), ("btc", newerOnBtc), ("bch", onBch)]

    it "are those of the --network named alone" $
      withChain twoNetworksChain $ \home _ -> do
        (_, onBch, _) <- threePendingOnTwoNetworks home
        (pendingNetworksOf <$> hwJson home ["pendingtxs", "--network", "bch"] []) `shouldReturn` Right [("bch", onBch)]

    -- The database has one wallet, so no line names it
    it "name the portfolio and the network of each on its second line" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        twoPortfoliosPending home
        run <- hw home ["pendingtxs"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\n  portfolio1 btc, "

    it "name the wallet of each portfolio when the database has several wallets" $
      withChain (chainPaying externalAddr2) $ \home _ -> do
        paymentOfSecondWallet home
        run <- hw home ["pendingtxs"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\n  portfolio0 of wallet1 btc, "

    -- "wallet1" takes 7, more than "Wallet"
    it "give the wallet a column of the table when the database has several wallets" $
      withChain (chainPaying externalAddr2) $ \home _ -> do
        paymentOfSecondWallet home
        listed <- Text.lines . runOut <$> hw home ["pendingtxs", "--tabular"] []
        take 1 listed `shouldBe` ["Hash     │ Wallet  │ Portfolio  │ Network │ Time              │ Type     │             Amount │ Status     │ sat/vB │ Tags │ Description"]

    it "show their portfolio and their network as fields with --verbose" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        twoPortfoliosPending home
        run <- hw home ["pendingtxs", "--verbose"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\n  Portfolio: portfolio0\n  Network  : btc\n"

    -- portfolio0 pays 20000 of its coin of 50000 to the first receiving
    -- address of portfolio1, with 2260 of fee: 50000 - 20000 - 2260 =
    -- 27740 come back to its first change address. portfolio1 is active
    -- when pendingtxs lists the payment.
    it "name the portfolio after every path with --verbose, when their portfolio is not the active one" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        _ <- answer home ["preparetx", fixedTo account1Addr "0.0002", "--fee-rate", "10"] []
        switchTo home 0 1
        run <- hw home ["pendingtxs", "--verbose"] []
        filter (\l -> any (`Text.isPrefixOf` l) ["  From", "  To", "  Change"]) (Text.lines (runOut run))
          `shouldBe` [ "  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00020000 btc  bip44/0/0 of portfolio1",
                       "  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0 of portfolio0",
                       "  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0"
                     ]

    -- The same payment while portfolio0, which pays it, is active
    it "leave the paths of the active portfolio alone with --verbose, and name the other portfolio the payment pays" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        _ <- answer home ["preparetx", fixedTo account1Addr "0.0002", "--fee-rate", "10"] []
        run <- hw home ["pendingtxs", "--verbose"] []
        filter (\l -> any (`Text.isPrefixOf` l) ["  From", "  To", "  Change"]) (Text.lines (runOut run))
          `shouldBe` [ "  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00020000 btc  bip44/0/0 of portfolio1",
                       "  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0",
                       "  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0"
                     ]

    it "take two lines each without --verbose" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home ["pendingtxs"] []
        length (Text.lines (runOut run)) `shouldBe` 2

    -- Two payments of the default portfolio, two lines each, and a blank
    -- line between them
    it "are set apart by a blank line without --verbose" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", coinArg payment 0, "--fee-rate", "10"] []
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", "--coin", coinArg newerPayment 0, "--fee-rate", "10"] []
        run <- hw home ["pendingtxs"] []
        map Text.null (Text.lines (runOut run)) `shouldBe` [False, False, True, False, False]

    -- The time is the wallet's clock when preparetx ran, within a second
    it "have the time they were created" $
      withChain paidChain $ \home _ -> do
        synced home
        started <- getCurrentTime
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        ended <- getCurrentTime
        times <- createdTimesOf <$> hwJson home ["pendingtxs"] []
        let duringRun time = addUTCTime (-1) started <= time && time <= addUTCTime 1 ended
        (fmap (fmap duringRun) <$> times) `shouldBe` Right [Just True]

    it "start with the short id of the nosigHash of an unsigned transaction" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home ["pendingtxs"] []
        runOut run `shouldSatisfy` Text.isPrefixOf (Text.pack (shortOf nosig) <> "  ")

    it "start with the short id of the txid of a signed transaction" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home ["pendingtxs"] []
        runOut run `shouldSatisfy` Text.isPrefixOf (Text.pack (shortOf txid) <> "  ")

    it "hide the nosigHash of a signed transaction, even its short id" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["pendingtxs"] []
        runOut run `shouldNotSatisfy` Text.isInfixOf (Text.pack (shortOf nosig))

    it "show the time they were created to the second with --verbose" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home ["pendingtxs", "--verbose"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\n  Created  : "

    it "are none, which pendingtxs says" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["pendingtxs"] []
        runOut run `shouldSatisfy` Text.isInfixOf "There are no pending transactions"

{- Balances -}

-- | The addresses balances lists, each by its text, with the total, the
-- spendable and the unspendable balances of its coins, the sections of
-- the listing one after the other
balancesOf :: Response -> Either String [(Text, Word64, Word64, Word64)]
balancesOf (ResponseBalances groups) =
  Right [(addressViewAddress addr, coinBalanceTotal b, coinBalanceSpendable b, coinBalanceUnspendable b) | (g, _) <- groups, (addr, b, _) <- groupRows g]
balancesOf other = Left (show other)

-- | The total balances gives each network of the listing, with what can
-- be spent of it: the value of every coin of the portfolio there
balanceTotalsOf :: Response -> Either String [(String, Word64, Word64)]
balanceTotalsOf (ResponseBalances groups) =
  Right [((placeNetwork (groupPlace g)).name, coinBalanceTotal total, coinBalanceSpendable total) | (g, total) <- groups]
balanceTotalsOf other = Left (show other)

-- The coin of the paid chain is in block 800000, three blocks deep at best
-- block 800002. Only the verbose view gives the block.
coinsListSpec :: Spec
coinsListSpec =
  describe "The coins coins lists" $ do
    it "show the block that holds each coin with --verbose" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["coins", "--verbose"] []
        Text.lines (runOut run) `shouldContain` ["  Block    : 800000"]

    it "do not show the block without --verbose" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["coins"] []
        runOut run `shouldNotSatisfy` Text.isInfixOf "Block"

    it "are shown with every detail by lockcoin, which answers with one" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["lockcoin", coinArg payment 0] []
        Text.lines (runOut run) `shouldContain` ["  Block    : 800000"]

    it "are shown with every detail by unlockcoin, which answers with one" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", coinArg payment 0] []
        run <- hw home ["unlockcoin", coinArg payment 0] []
        Text.lines (runOut run) `shouldContain` ["  Block    : 800000"]

-- The chain pays 50000 to the first receiving address and 30000 to the
-- second, and lockcoin locks the coin of the second. Finding ADR-11 of
-- the usability review: its line read "spendable 0.00000000 btc", as that
-- of an address that a payment had emptied.
addressesHoldSpec :: Spec
addressesHoldSpec =
  describe "What an address holds, as addresses shows it" $ do
    let lockedSecond home = do
          synced home
          _ <- answer home ["lockcoin", coinArg twoAddressesTx 1] []
          return ()
        ofAccount more = ["addresses", "--network", "btc", "--type", "bip44"] <> more

    it "starts with the total of its coins, and names what it cannot spend only for an address whose coin is locked" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        lockedSecond home
        listed <- Text.lines . runOut <$> hw home (ofAccount []) []
        listed
          `shouldBe` [ "portfolio0  btc  bip44",
                       "",
                       "bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
                       "  total 0.00030000 btc, unspendable 0.00030000 btc, received 0.00030000 btc, 1 transaction",
                       "",
                       "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
                       "  total 0.00050000 btc, received 0.00050000 btc, 1 transaction"
                     ]

    -- The wallet pays from its only coin, of 50000 at the first address:
    -- the payment that paid the address and the one that spent from it
    -- make two transactions
    it "gives an address that a payment emptied a total of zero, which a locked coin never reads as" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- hw home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] seedOnce
        listed <- Text.lines . runOut <$> hw home (ofAccount []) []
        listed
          `shouldBe` [ "portfolio0  btc  bip44",
                       "",
                       "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
                       "  total 0.00000000 btc, received 0.00050000 btc, 2 transactions"
                     ]

    -- Another wallet pays 20000 to the second receiving address, and no
    -- block has confirmed it
    it "names as unspendable a payment from another wallet that waits for its confirmation" $
      withChain paidChain $ \home chain -> do
        twoUnconfirmed home chain
        _ <- hw home ["sync"] []
        listed <- Text.lines . runOut <$> hw home (ofAccount []) []
        -- Below the title of the account and a blank line
        take 2 (drop 2 listed)
          `shouldSatisfy` \shown ->
            take 1 shown == ["bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg"]
              && all (Text.isPrefixOf "  total 0.00020000 btc, unspendable 0.00020000 btc, received ") (drop 1 shown)

    -- The two amounts side by side: 30000 held and nothing to spend at the
    -- second address, 50000 and 50000 at the first
    it "gives with --tabular the total of each address in a column before what it can spend" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        lockedSecond home
        listed <- Text.lines . runOut <$> hw home (ofAccount ["--tabular"]) []
        listed
          `shouldBe` [ "portfolio0  btc  bip44",
                       "Path      │ Address                            │              Total │          Spendable │           Received │   Txs │ Tags │ Label",
                       "──────────┼────────────────────────────────────┼────────────────────┼────────────────────┼────────────────────┼───────┼──────┼──────",
                       "bip44/0/1 │ 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg │     0.00030000 btc │     0.00000000 btc │     0.00030000 btc │     1 │      │",
                       "bip44/0/0 │ 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj │     0.00050000 btc │     0.00050000 btc │     0.00050000 btc │     1 │      │"
                     ]

    -- The second address comes first: its coin of 30000 is confirmed, and
    -- locked
    it "gives with --verbose the total of an address, what it can spend of it and the rest, then its confirmed and unconfirmed balances" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        lockedSecond home
        listed <- Text.lines . runOut <$> hw home (ofAccount ["--verbose"]) []
        take 11 listed
          `shouldBe` [ "portfolio0  btc  bip44",
                       "",
                       "bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
                       "  Transactions: 1",
                       "  Received    : 0.00030000 btc",
                       "  Total       : 0.00030000 btc",
                       "  Spendable   : 0.00000000 btc",
                       "  Unspendable : 0.00030000 btc",
                       "  Confirmed   : 0.00030000 btc",
                       "  Unconfirmed : 0.00000000 btc",
                       "  Coins       : 1"
                     ]

    it "gives the total of each address and what it can spend of it to a script, with --json" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        lockedSecond home
        (addressFundsOf <$> hwJson home (ofAccount []) [])
          `shouldReturn` Right [("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", Holds (CoinTotals 30000 0)), ("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", Holds (CoinTotals 50000 50000))]

    -- lockcoin answers about the coin, and show about its address
    it "gives the same amounts in the answer of show for the address" $
      withChain (confirmedChain twoAddressesTx) $ \home _ -> do
        lockedSecond home
        run <- hw home ["show", "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg"] []
        Text.lines (runOut run)
          `shouldContain` [ "  Total       : 0.00030000 btc",
                            "  Spendable   : 0.00000000 btc",
                            "  Unspendable : 0.00030000 btc"
                          ]

-- Before the first sync of a portfolio on a network, hw has asked no
-- server about its addresses. The chain of these tests pays 50000 to the
-- first receiving address, 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, and the
-- wallet does not know: as on a computer that signs offline.

-- | Whether the portfolios of a listing ever synced on the network: one
-- answer for each portfolio that has the network
syncedOn :: AnyNetwork -> Response -> Either String [Bool]
syncedOn net (ResponsePortfolios views) = Right [networkViewSynced figures | view <- views, figures <- viewNetworks view, networkViewNetwork figures == net]
syncedOn _ other = Left (show other)

-- | The networks balances, coins or txs list as not synced, each with
-- the number of rows the listing has there
listedNotSyncedOf :: Response -> Either String [(String, Int)]
listedNotSyncedOf = \case
  ResponseBalances groups -> Right (concatMap (notSynced . fst) groups)
  ResponseCoins groups -> Right (concat [notSynced g | On _ (GroupOf g) <- groups])
  ResponseTxs groups -> Right (concat [notSynced g | On _ (GroupOf g) <- groups])
  other -> Left (show other)
  where
    notSynced :: Group row -> [(String, Int)]
    notSynced g = [((placeNetwork (groupPlace g)).name, length (groupRows g)) | not (groupSynced g)]

-- | A home with portfolio0 of the test wallet and its first receiving
-- address on btc handed out, 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, which
-- never synced
neverSynced :: FilePath -> IO ()
neverSynced home = do
  newTestPortfolio home
  void $ answer home ["receive"] []

-- The chain pays 50000 to the first receiving address of btc. hw asked
-- no server about it before the first sync.
notSyncedPortfolioSpec :: Spec
notSyncedPortfolioSpec = do
  describe "A network of a portfolio that never synced there" $ do
    it "is not synced in portfolios, which gives no amount and no coin, and still counts its addresses" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (drop 3 . Text.lines . runOut <$> hw home ["portfolios"] [])
          `shouldReturn` ["      btc  not synced, 1 address"]

    it "has one row that says so in portfolios --verbose, in place of its amounts and its coins" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (take 3 . dropWhile (/= "      btc") . Text.lines . runOut <$> hw home ["portfolios", "--verbose"] [])
          `shouldReturn` [ "      btc",
                           "        Balance    : not synced",
                           "        Addresses  : 1"
                         ]

    it "is not synced for a script too, with --json" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (syncedOn (AnyNetwork btc) <$> hwJson home ["portfolios"] []) `shouldReturn` Right [False]

    it "shows what the portfolio holds there once it synced" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        _ <- answer home ["sync"] []
        (drop 3 . Text.lines . runOut <$> hw home ["portfolios"] [])
          `shouldReturn` ["      btc  total 0.00050000 btc, spendable 0.00050000 btc, 1 coin, 1 address"]
        (syncedOn (AnyNetwork btc) <$> hwJson home ["portfolios"] []) `shouldReturn` Right [True]

    -- The store serves btc alone, as a public server serves some of the
    -- networks: the address on bch was never asked about
    it "stays not synced while the store does not serve it, beside a network that synced" $
      withChainServing [AnyNetwork btc] [] paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive", "--network", "bch"] []
        (drop 3 . Text.lines . runOut <$> hw home ["portfolios"] [])
          `shouldReturn` [ "      btc  total 0.00050000 btc, spendable 0.00050000 btc, 1 coin, 1 address",
                           "      bch  not synced, 1 address"
                         ]

  describe "The balances of a portfolio on a network that never synced" $ do
    -- The listing once said that there were no addresses with coins, of
    -- an address the chain pays
    it "are not synced, which balances says in the line of the network, and lists no address" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home ["balances"] []) `shouldReturn` ["portfolio0  btc  not synced"]

    it "are not synced with --tabular too, without the header of a table" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home ["balances", "--tabular"] []) `shouldReturn` ["portfolio0  btc  not synced"]

    it "are not synced for a script too, with --json, in a group without an address" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (listedNotSyncedOf <$> hwJson home ["balances"] []) `shouldReturn` Right [("btc", 0)]

    -- The portfolio has an address on btc alone
    it "are left out for a network where the portfolio has no address, as portfolios leaves the network out" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home ["balances", "--network", "bch"] []) `shouldReturn` ["There are no addresses with coins to display"]

    it "are listed once the portfolio synced" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        _ <- answer home ["sync"] []
        (take 1 . Text.lines . runOut <$> hw home ["balances"] [])
          `shouldReturn` ["portfolio0  btc  total 0.00050000 btc, spendable 0.00050000 btc, unspendable 0.00000000 btc"]
        (listedNotSyncedOf <$> hwJson home ["balances"] []) `shouldReturn` Right []

    -- The store serves btc alone: the address on bch was never asked
    -- about. Each section starts with the line of its network.
    it "are not synced on the network the store does not serve, under the balances of a network that synced" $
      withChainServing [AnyNetwork btc] [] paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive", "--network", "bch"] []
        (titlesOf . runOut <$> hw home ["balances"] [])
          `shouldReturn` [ "portfolio0  btc  total 0.00050000 btc, spendable 0.00050000 btc, unspendable 0.00000000 btc",
                           "portfolio0  bch  not synced"
                         ]

  -- coins and txs once said that there were no coins and no
  -- transactions to display, of an address the chain pays
  describe "The coins and the transactions of a portfolio on a network that never synced" $ do
    it "are not synced, which coins says in a line that names the network, and lists no coin" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home ["coins"] []) `shouldReturn` ["portfolio0  btc  not synced"]

    it "are not synced, which txs says the same way, and lists no transaction" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home ["txs"] []) `shouldReturn` ["portfolio0  btc  not synced"]

    it "are not synced in a listing narrowed to the network too, on the one line that names it" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home ["coins", "--network", "btc", "--tabular"] []) `shouldReturn` ["portfolio0  btc  not synced"]
        (Text.lines . runOut <$> hw home ["txs", "--network", "btc", "--tabular"] []) `shouldReturn` ["portfolio0  btc  not synced"]

    it "are not synced for a script too, with --json, in a group without a row" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (listedNotSyncedOf <$> hwJson home ["coins"] []) `shouldReturn` Right [("btc", 0)]
        (listedNotSyncedOf <$> hwJson home ["txs"] []) `shouldReturn` Right [("btc", 0)]

    -- The portfolio has an address on btc alone
    it "are left out for a network where the portfolio has no address, as portfolios leaves the network out" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home ["coins", "--network", "bch"] []) `shouldReturn` ["There are no coins to display"]
        (Text.lines . runOut <$> hw home ["txs", "--network", "bch"] []) `shouldReturn` ["There are no transactions to display"]

    -- The chain has no transaction
    it "are none once the portfolio synced and found nothing, which coins and txs say" $
      withChain (Chain 800002 []) $ \home _ -> do
        synced home
        (Text.lines . runOut <$> hw home ["coins"] []) `shouldReturn` ["There are no coins to display"]
        (Text.lines . runOut <$> hw home ["txs"] []) `shouldReturn` ["There are no transactions to display"]

    it "are listed once the portfolio synced, and no network is then not synced" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        _ <- answer home ["sync"] []
        (rowsOf <$> hwJson home ["coins"] []) `shouldReturn` Right 1
        (rowsOf <$> hwJson home ["txs"] []) `shouldReturn` Right 1
        (listedNotSyncedOf <$> hwJson home ["coins"] []) `shouldReturn` Right []
        (listedNotSyncedOf <$> hwJson home ["txs"] []) `shouldReturn` Right []

    -- The store serves btc alone: the address on bch was never asked
    -- about. Each section starts with the line of its network.
    it "are not synced on the network the store does not serve, under the coins and the transactions of a network that synced" $
      withChainServing [AnyNetwork btc] [] paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive", "--network", "bch"] []
        (titlesOf . runOut <$> hw home ["coins"] []) `shouldReturn` ["portfolio0  btc", "portfolio0  bch  not synced"]
        (titlesOf . runOut <$> hw home ["txs"] []) `shouldReturn` ["portfolio0  btc", "portfolio0  bch  not synced"]

notSyncedSpec :: Spec
notSyncedSpec =
  describe "An address of a portfolio that never synced" $ do
    let ofAccount more = ["addresses", "--network", "btc", "--type", "bip44"] <> more

    it "is not synced in addresses, and not unused, though the chain holds a payment to it" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home (ofAccount []) [])
          `shouldReturn` [ "portfolio0  btc  bip44",
                           "",
                           "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
                           "  not synced"
                         ]

    -- The third line tells when the address was created, which changes
    it "shows no amount and no count in the answer of show, which says that it is not synced" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        shown <- Text.lines . runOut <$> hw home ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"] []
        (take 2 shown, drop 3 shown)
          `shouldBe` ( [ "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
                         "  Balance     : not synced"
                       ],
                       ["  Account     : portfolio0  btc  bip44"]
                     )

    it "leaves its amounts and its transactions empty with --tabular" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (Text.lines . runOut <$> hw home (ofAccount ["--tabular"]) [])
          `shouldReturn` [ "portfolio0  btc  bip44",
                           "Path      │ Address                            │              Total │          Spendable │           Received │   Txs │ Tags │ Label",
                           "──────────┼────────────────────────────────────┼────────────────────┼────────────────────┼────────────────────┼───────┼──────┼──────",
                           "bip44/0/0 │ 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj │                    │                    │                    │       │      │"
                         ]

    it "is not synced for a script too, with --json" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        (addressFundsOf <$> hwJson home (ofAccount []) [])
          `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", NotSynced)]

    it "shows what it holds once the portfolio synced" $
      withChain paidChain $ \home _ -> do
        neverSynced home
        _ <- answer home ["sync"] []
        (Text.lines . runOut <$> hw home (ofAccount []) [])
          `shouldReturn` [ "portfolio0  btc  bip44",
                           "",
                           "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
                           "  total 0.00050000 btc, received 0.00050000 btc, 1 transaction"
                         ]

    -- The second receiving address, which the chain does not pay
    it "is unused once a sync found no transaction for it" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        (take 4 . Text.lines . runOut <$> hw home (ofAccount []) [])
          `shouldReturn` [ "portfolio0  btc  bip44",
                           "",
                           "bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
                           "  unused"
                         ]

    -- portfolio1 is created after the sync of portfolio0. Its first
    -- receiving address is 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo.
    it "is not synced in a portfolio created after the sync of another one, whose addresses stay as the sync left them" $
      withChain paidChain $ \home _ -> do
        synced home
        newTestPortfolio home
        switchTo home 0 1
        _ <- answer home ["receive"] []
        (Text.lines . runOut <$> hw home (ofAccount []) [])
          `shouldReturn` [ "portfolio1  btc  bip44",
                           "",
                           "bip44/0/0  17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo",
                           "  not synced"
                         ]
        switchTo home 0 0
        (Text.lines . runOut <$> hw home (ofAccount []) [])
          `shouldReturn` [ "portfolio0  btc  bip44",
                           "",
                           "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
                           "  total 0.00050000 btc, received 0.00050000 btc, 1 transaction"
                         ]

balancesListSpec :: Spec
balancesListSpec =
  describe "The addresses balances lists" $ do
    -- The second receiving address holds nothing
    it "are those that hold coins, each with the value of its coins and what it can spend" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        (balancesOf <$> hwJson home ["balances"] []) `shouldReturn` Right [(externalAddrsText !! 0, 50000, 50000, 0)]

    -- The payment of 50000 from another wallet is not confirmed yet, so
    -- none of it can be spent, and nothing locks it
    it "give in JSON the total of a network with its unspendable value and the value not spendable yet" $
      withChain (Chain 800002 [(payment, Nothing)]) $ \home _ -> do
        synced home
        answered <- hwJsonValue home ["balances"] []
        Json.parseEither (Json.withObject "answer" (\o -> mapM (Json.withObject "group" (Json..: "total")) =<< o Json..: "groups")) answered
          `shouldBe` Right
            [ Json.object
                [ "total" Json..= (50000 :: Int),
                  "spendable" Json..= (0 :: Int),
                  "unspendable" Json..= (50000 :: Int),
                  "lockedbytx" Json..= (0 :: Int),
                  "lockedbyuser" Json..= (0 :: Int),
                  "lockedbytag" Json..= (0 :: Int),
                  "lockedbytokens" Json..= (0 :: Int),
                  "notspendableyet" Json..= (50000 :: Int)
                ]
            ]

    it "count the coin a pending payment spends as unspendable" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        (balancesOf <$> hwJson home ["balances"] []) `shouldReturn` Right [(externalAddrsText !! 0, 50000, 0, 50000)]

    -- The payment of 20000 spends the coin of 50000 and leaves 27740 of
    -- change at the first change address
    it "include the change addresses" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        _ <- answer home ["broadcast", nosig, "--yes"] []
        modifyIORef chain mine
        _ <- answer home ["sync"] []
        (balancesOf <$> hwJson home ["balances"] []) `shouldReturn` Right [(internalAddrsText !! 0, 27740, 27740, 0)]

    -- The payment of 20000 spends the coin of 50000 at /0/0
    it "tell with --verbose that a pending payment locks the coin it spends" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home ["balances", "--verbose"] []
        Text.lines (runOut run) `shouldContain` ["  Locked by tx     : 0.00050000 btc"]

    it "show the path of each address, then its total, spendable and unspendable balances" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home ["balances"] []
        runOut run `shouldSatisfy` Text.isInfixOf ("/0/0  " <> externalAddrsText !! 0 <> "\n  total 0.00050000 btc, spendable 0.00000000 btc, unspendable 0.00050000 btc\n")

    -- 50000 at the bip44 /0/0 and 30000 at the bip84 /0/0 on btc: 50000
    -- + 30000 = 80000. 50000 on bch.
    it "give each network its total, which adds up both accounts on btc" $
      withChain (Chain 800002 [(bothTypesTx, Just 800000), (cashCoinTx, Just 800000)]) $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        _ <- answer home ["receive", "--type", "bip84"] []
        _ <- answer home ["receive", "--network", "bch"] []
        _ <- answer home ["sync"] []
        (balanceTotalsOf <$> hwJson home ["balances"] []) `shouldReturn` Right [("btc", 80000, 80000), ("bch", 50000, 50000)]

    -- The title line of the network: its place, then the total of its
    -- coins, what can be spent now, and the rest
    it "give the total of the network in the title of its section" $
      withChain (confirmedChain bothTypesTx) $ \home _ -> do
        syncedBothTypes home
        run <- hw home ["balances"] []
        take 1 (Text.lines (runOut run))
          `shouldBe` ["portfolio0  btc  total 0.00080000 btc, spendable 0.00080000 btc, unspendable 0.00000000 btc"]

    -- --network narrows the listing to one network, and the title stays
    it "give the total of the network in the title of its section, though --network names one" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["balances", "--network", "btc"] []
        take 1 (Text.lines (runOut run))
          `shouldBe` ["portfolio0  btc  total 0.00050000 btc, spendable 0.00050000 btc, unspendable 0.00000000 btc"]

    -- The chain has no transaction
    it "are none before a payment, which balances says" $
      withChain (Chain 800002 []) $ \home _ -> do
        synced home
        (Text.lines . runOut <$> hw home ["balances"] []) `shouldReturn` ["There are no addresses with coins to display"]

    -- The first coin takes an address, a payment and a sync: no one
    -- command brings it, so balances names none
    it "are none in a portfolio that gave out no address, which balances says without a next step" $
      withHome $ \home -> do
        newTestPortfolio home
        (Text.lines . runOut <$> hw home ["balances"] []) `shouldReturn` ["There are no addresses with coins to display"]

{- Sections -}

-- | The lines of a listing that are the titles of its sections: those
-- that name portfolio0
titlesOf :: Text -> [Text]
titlesOf = filter (Text.isPrefixOf "portfolio0") . Text.lines

-- A listing over the whole portfolio covers several places, so each
-- section says where it is on a line of its own
sectionsSpec :: Spec
sectionsSpec =
  describe "A listing over a whole portfolio" $ do
    -- The addresses of the bip44 account come before those of the bip84
    -- account
    it "lists the addresses of each account under a title that names the account" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        _ <- answer home ["receive", "--type", "bip84"] []
        (titlesOf . runOut <$> hw home ["addresses"] []) `shouldReturn` ["portfolio0  btc  bip44", "portfolio0  btc  bip84"]

    -- A blank line ends each address, the last of a section included,
    -- before the title of the next section. The chain has no transaction,
    -- and the sync found each address unused.
    it "sets the sections apart with a blank line" $
      withChain (Chain 800002 []) $ \home _ -> do
        syncedBothTypes home
        (Text.lines . runOut <$> hw home ["addresses"] [])
          `shouldReturn` [ "portfolio0  btc  bip44",
                           "",
                           "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
                           "  unused",
                           "",
                           "portfolio0  btc  bip84",
                           "",
                           "bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc",
                           "  unused"
                         ]

    -- The bip44 account has the addresses /0/0 and /0/1, and the bip84
    -- account comes after it, as without --reverse. The chain has no
    -- transaction, and the sync found each address unused.
    it "keeps the sections in their order with --reverse, each from its first address" $
      withChain (Chain 800002 []) $ \home _ -> do
        syncedBothTypes home
        _ <- answer home ["receive"] []
        (Text.lines . runOut <$> hw home ["addresses", "--reverse"] [])
          `shouldReturn` [ "portfolio0  btc  bip44",
                           "",
                           "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
                           "  unused",
                           "",
                           "bip44/0/1  1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
                           "  unused",
                           "",
                           "portfolio0  btc  bip84",
                           "",
                           "bip84/0/0  bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc",
                           "  unused"
                         ]

    -- btc comes before bch among the networks of a portfolio
    it "lists the coins of each network under a title that names the network" $
      withChain (Chain 800002 [(payment, Just 800000), (cashCoinTx, Just 800000)]) $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        _ <- answer home ["receive", "--network", "bch"] []
        _ <- answer home ["sync"] []
        (titlesOf . runOut <$> hw home ["coins"] []) `shouldReturn` ["portfolio0  btc", "portfolio0  bch"]

    it "lists the transactions of each network under a title that names the network" $
      withChain (Chain 800002 [(payment, Just 800000), (cashCoinTx, Just 800000)]) $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        _ <- answer home ["receive", "--network", "bch"] []
        _ <- answer home ["sync"] []
        (titlesOf . runOut <$> hw home ["txs"] []) `shouldReturn` ["portfolio0  btc", "portfolio0  bch"]

    -- The payment of 50000 on btc: the title, a blank line, as above the
    -- addresses, then the two lines of the payment
    it "titles the one network that has rows, and leaves the others out" $
      withChain paidChain $ \home _ -> do
        synced home
        listed <- Text.lines . runOut <$> hw home ["txs"] []
        (take 1 listed, Text.null <$> listed) `shouldBe` (["portfolio0  btc"], [False, True, False, False])

    -- The title of a network in --verbose and --tabular too
    it "titles each section in every view" $
      withChain paidChain $ \home _ -> do
        synced home
        forM_ ["--compact", "--verbose", "--tabular"] $ \view -> do
          listed <- Text.lines . runOut <$> hw home ["coins", view] []
          (view, take 1 listed) `shouldBe` (view, ["portfolio0  btc"])

    -- The database has wallet0 and wallet1, and portfolio0 of wallet1 is
    -- active
    it "names the wallet of the portfolio in the titles when the database has several wallets" $
      withChain (chainPaying externalAddr2) $ \home _ -> do
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        switchTo home 1 0
        _ <- answer home ["receive"] []
        _ <- answer home ["sync"] []
        (take 1 . Text.lines . runOut <$> hw home ["coins"] []) `shouldReturn` ["portfolio0 of wallet1  btc"]

    -- The same two wallets, with portfolio0 of wallet0 active: portfolio0
    -- alone could be that of either wallet
    it "names wallet0 too in the titles when the database has several wallets" $
      withChain paidChain $ \home _ -> do
        synced home
        newPortfolioOf home testMnemonic2
        (take 1 . Text.lines . runOut <$> hw home ["coins"] []) `shouldReturn` ["portfolio0 of wallet0  btc"]

    -- portfolio0 of wallet0 pays 20000 of its coin of 50000 to the first
    -- receiving address of portfolio0 of wallet1, with 2260 of fee:
    -- 50000 - 20000 - 2260 = 27740 come back to its first change address.
    -- portfolio0 of wallet1 is active when show answers. A portfolio0
    -- named alone would read there as the active one.
    it "names the wallet of every portfolio of a payment between two wallets, wallet0 too" $
      withChain paidChain $ \home _ -> do
        synced home
        newPortfolioOf home testMnemonic2
        switchTo home 1 0
        _ <- answer home ["receive"] []
        switchTo home 0 0
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo externalAddr2 "0.0002", "--fee-rate", "10"] []
        switchTo home 1 0
        run <- hw home ["show", nosig] []
        filter (\l -> any (`Text.isPrefixOf` l) ["  Portfolio", "  From", "  To", "  Change"]) (Text.lines (runOut run))
          `shouldBe` [ "  Portfolio: portfolio0 of wallet0, not the active portfolio0 of wallet1",
                       "  To       : 1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2  0.00020000 btc  bip44/0/0 of portfolio0 of wallet1",
                       "  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0 of portfolio0 of wallet0",
                       "  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0 of portfolio0 of wallet0"
                     ]

{- The answer of sync -}

-- sync goes over every network of every portfolio, and most of them
-- hold nothing
syncAnswerSpec :: Spec
syncAnswerSpec =
  describe "The answer of sync" $
    -- portfolio0 holds the coin of 50000 on btc, and nothing else. The
    -- sync before found it, so this one finds nothing new.
    it "shows each portfolio under the line of its wallet, with each network it holds something on, then its quiet networks in one line" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        run <- hw home ["sync"] []
        take 8 (Text.lines (runOut run))
          `shouldBe` [ "wallet0  fingerprint bc560f95",
                       "  * portfolio0",
                       "      btc  total 0.00050000 btc, spendable 0.00050000 btc, 1 coin",
                       "           synced at block 800002, nothing new",
                       "      nothing on bch, btctest, btctest4, btcreg, bchtest3, bchtest4 and bchreg",
                       "",
                       "    portfolio1",
                       "      nothing on btc, bch, btctest, btctest4, btcreg, bchtest3, bchtest4 and bchreg"
                     ]

{- The pager -}

-- | Run hw on a terminal through a pager that keeps what it was given:
-- the options hw gave less in LESS, and the lines of the listing or of
-- the help.
paged :: FilePath -> [String] -> IO (Text, [Text])
paged home args = do
  environment <- pagerOfTests home
  _ <- hwOnScreen environment home args
  kept home

-- | Put the pager of the tests in a home, and give the environment that
-- has hw use it. The pager is a script named less, which answers
-- less --version as less 668 does, so that hw gives it the options of
-- that version. It keeps the options hw gave it in LESS and the lines it
-- was given, in two files of the home, and prints the lines as a pager
-- does. hw looks for the pager on the PATH, and NO_COLOR keeps what it
-- prints plain.
pagerOfTests :: FilePath -> IO [(String, String)]
pagerOfTests home = do
  let pager = home </> "less"
  writeFile pager $
    unlines
      [ "#!/bin/sh",
        "if [ \"$1\" = --version ]; then echo 'less 668 (a pager of the tests)'; exit 0; fi",
        "printf '%s' \"$LESS\" > \"$HOME/less-options\"",
        "printf '%s' \"$LESSSECURE\" > \"$HOME/less-secure\"",
        "exec /usr/bin/tee \"$HOME/paged\""
      ]
  setFileMode pager 0o700
  return [("HW_PAGER", pager), ("PATH", "/usr/bin:/bin"), ("NO_COLOR", "1")]

-- | What the pager of the tests kept in a home: the options hw gave it,
-- and the lines it was given
kept :: FilePath -> IO (Text, [Text])
kept home = do
  options <- Text.pack <$> readFile (home </> "less-options")
  lines' <- Text.lines . Text.pack <$> readFile (home </> "paged")
  return (options, lines')

-- | The environment of 'pagerOfTests', with HW_PAGER naming the command
-- given in place of the pager of the tests
pagerInTests :: String -> FilePath -> IO [(String, String)]
pagerInTests command home = (("HW_PAGER", command) :) . filter ((/= "HW_PAGER") . fst) <$> pagerOfTests home

-- | Put in a home a pager that ends by a signal, as a pager killed while
-- it is open, and give its path
killedPager :: FilePath -> IO FilePath
killedPager home = do
  let pager = home </> "killed-pager"
  writeFile pager "#!/bin/sh\nkill -TERM $$\n"
  setFileMode pager 0o700
  return pager

-- | Put in a home a pager that sends an interrupt to the shell that runs
-- it, then pages as the pager of the tests does and ends with the code
-- 0, and give its path. Ctrl-C in less does so: the terminal sends the
-- interrupt to less, which handles it, and to the shell that started
-- less.
interruptingPager :: FilePath -> IO FilePath
interruptingPager home = do
  let pager = home </> "interrupting-pager"
  writeFile pager "#!/bin/sh\nkill -INT $PPID\nexec /usr/bin/tee \"$HOME/paged\"\n"
  setFileMode pager 0o700
  return pager

-- | Put in a home a pager that keeps the modes of the terminal it prints
-- on, as stty -a tells them, in the file pager-terminal of the home,
-- then pages as the pager of the tests does, and give its path
terminalNotingPager :: FilePath -> IO FilePath
terminalNotingPager home = do
  let pager = home </> "terminal-noting-pager"
  writeFile pager "#!/bin/sh\nstty -a <&1 > \"$HOME/pager-terminal\"\nexec /usr/bin/tee \"$HOME/paged\"\n"
  setFileMode pager 0o700
  return pager

-- The terminal of the tests has no size, so every table counts as taller
-- than the screen, which is when less can keep its header at the top
pagerSpec :: Spec
pagerSpec =
  describe "A listing on a terminal" $ do
    it "goes through the pager whole, as hw prints it without one" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (_, listed) <- paged home ["addresses"]
        listed `shouldBe` ["portfolio0  btc  bip44", "", "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "  not synced"]

    -- --header=3 keeps the title of the account, the line of headings
    -- and the line under it: 1 + 2 = 3
    it "keeps the title and the header of a table on the screen as its rows scroll, when the listing is of one section" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (fst <$> paged home ["addresses", "--network", "btc", "--type", "bip44", "--tabular"]) `shouldReturn` "FRXS --header=3"

    -- --header=2 keeps the line of headings and the line under it: the
    -- portfolios are one list, without a title

    it "keeps the header of the table of portfolios on the screen as its rows scroll" $
      withHome $ \home -> do
        newTestPortfolio home
        (fst <$> paged home ["portfolios", "--tabular"]) `shouldReturn` "FRXS --header=2"

    -- The first lines of the listing are the title and the header of its
    -- first section, which must not stay above the rows of the others
    it "lets the header of a table scroll with its rows in a listing of several sections" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (fst <$> paged home ["addresses", "--tabular"]) `shouldReturn` "FRXS"

    -- The title of the network with its total, then the two lines of the
    -- header: 1 + 2 = 3
    it "keeps the title of the network and the header of a table of balances on the screen, when the listing is of one network" $
      withChain paidChain $ \home _ -> do
        synced home
        (fst <$> paged home ["balances", "--network", "btc", "--tabular"]) `shouldReturn` "FRXS --header=3"

    -- Each account ends with its descriptor, which the user copies whole
    it "wraps the lines of portfolios --verbose rather than cut them" $
      withHome $ \home -> do
        newTestPortfolio home
        (fst <$> paged home ["portfolios", "--verbose"]) `shouldReturn` "FRX"

    -- hw lays the compact view out for the width of the screen, so the
    -- one line wider than it holds a piece that cannot break: it wraps,
    -- and all of it shows
    it "wraps the lines of a compact listing rather than cut them" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (fst <$> paged home ["addresses"]) `shouldReturn` "FRX"

    -- less reads LESS from left to right: the options of the user come
    -- after those of hw, so the user's win where both set the same thing
    it "gives less its options in front of those the user set in LESS, which still apply" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        environment <- pagerOfTests home
        _ <- hwOnScreen (("LESS", "-i") : environment) home ["addresses", "--tabular"]
        (fst <$> kept home) `shouldReturn` "FRXS -i"

    it "keeps the header of a table on the screen when the user set LESS" $
      withHome $ \home -> do
        newTestPortfolio home
        environment <- pagerOfTests home
        _ <- hwOnScreen (("LESS", "-M") : environment) home ["portfolios", "--tabular"]
        (fst <$> kept home) `shouldReturn` "FRXS --header=2 -M"

    it "gives less its own options alone when the LESS of the user is empty" $
      withHome $ \home -> do
        newTestPortfolio home
        environment <- pagerOfTests home
        _ <- hwOnScreen (("LESS", "") : environment) home ["portfolios", "--tabular"]
        (fst <$> kept home) `shouldReturn` "FRXS --header=2"

    -- An earlier build made the database: its pending transactions lack
    -- a column, so pendingtxs fails before its first row. The pager cuts
    -- a long line at the edge of the screen, which no error must be. The
    -- pager of the tests would keep what it is given in a file.
    it "that fails prints its error on the terminal, wrapped, through no pager" $
      withHome $ \home -> do
        newTestPortfolio home
        inDatabaseFile (home </> ".hw" </> "portfolios.sqlite") (rawExecute "alter table d_b_pending_tx drop column opened_tags" [])
        environment <- pagerOfTests home
        run <- hwOnScreen environment home ["pendingtxs"]
        runExit run `shouldBe` ExitFailure 1
        Text.take 19 (runOut run) `shouldBe` "Error: The database"
        doesFileExist (home </> "paged") `shouldReturn` False

    -- The terminal of the tests gives hw no PATH, so less, the pager
    -- without HW_PAGER, cannot be found. A new line reaches the terminal
    -- as a carriage return and a line feed.
    it "is printed without a pager, which hw says, when there is no PATH to find one" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hwOnScreen [("NO_COLOR", "1")] home ["addresses"]
        (runExit run, runErr run, runOut run)
          `shouldBe` ( ExitSuccess,
                       "The pager less was not found. The listing is printed without one.\n",
                       "portfolio0  btc  bip44\r\n\r\nbip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\r\n  not synced\r\n"
                     )

    -- false shows nothing and ends with the code 1. The listing came in
    -- chunks, which hw cannot write again.
    it "is followed by a warning, and hw still ends well, when the pager ends with an error" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        environment <- pagerInTests "false" home
        run <- hwOnScreen environment home ["addresses"]
        runExit run `shouldBe` ExitSuccess
        Text.unwords (Text.words (runErr run)) `shouldBe` "The pager false ended with an error. The listing may not have been shown in full."

    -- The pager started a program that outlives it and hw, as a pager
    -- that opens an editor does: sleep, for a minute, which the test
    -- ends. That program keeps open every file hw left open for its
    -- pager. It closes the terminal and the pipes of the test alone,
    -- which would wait for it. A program that kept the lock file of hw
    -- open would keep the lock. The journal is on and not written yet,
    -- so the listing took the lock of the commands to write it, before
    -- the pager.
    it "leaves the lock of the commands free once hw has ended, while a program that its pager started still runs" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        keepJournalIn home
        let pager = home </> "pager-with-a-child"
        writeFile pager . unlines $
          [ "#!/bin/bash",
            "(",
            "  for link in /proc/$BASHPID/fd/*; do",
            "    case \"$(readlink \"$link\")\" in /dev/pt*|pipe:*) eval \"exec ${link##*/}>&-\" ;; esac",
            "  done",
            "  echo $BASHPID > \"$HOME/child\"",
            "  exec sleep 60",
            ") &",
            "until [ -s \"$HOME/child\" ]; do sleep 0.01; done",
            "exec cat"
          ]
        setFileMode pager 0o700
        environment <- pagerInTests pager home
        run <- hwOnScreen environment home ["addresses"]
        child <- filter isDigit <$> readFile (home </> "child")
        free <- lockFree (databaseOf home)
        childRuns <- doesDirectoryExist ("/proc" </> child)
        signalProcess sigKILL (read child)
        (runExit run, childRuns, free) `shouldBe` (ExitSuccess, True, True)

-- The payment of 20000 of 'paymentSigned' takes 12 lines on the screen,
-- from its first line to the address it pays and its change. The user
-- is at the keyboard: the input of hw and its error output are one
-- terminal.
beforeQuestionPagerSpec :: Spec
beforeQuestionPagerSpec = do
  describe "A transaction taller than the terminal, shown before a question at the keyboard" $ do
    it "goes through the pager before the question of broadcast, with lines that wrap" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        environment <- pagerOfTests home
        run <- hwAtKeyboardOfRows 10 environment home ["broadcast", nosig] [("Send this transaction to the network?", "n\n")]
        (options, shown) <- kept home
        options `shouldBe` "FRX"
        shown `shouldSatisfy` elem "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc"
        runErr run `shouldSatisfy` Text.isInfixOf "Send this transaction to the network?"

    it "goes through the pager before the mnemonic of send" $
      withChain paidChain $ \home _ -> do
        synced home
        environment <- pagerOfTests home
        _ <- hwAtKeyboardOfRows 10 environment home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] [("Mnemonic", encodeUtf8 (Text.unlines seedOnce))]
        (_, shown) <- kept home
        shown `shouldSatisfy` elem "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc"

    it "goes through the pager before the mnemonic of signtx" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        environment <- pagerOfTests home
        _ <- hwAtKeyboardOfRows 10 environment home ["signtx", nosig] [("Mnemonic", encodeUtf8 (Text.unlines seedOnce))]
        (_, shown) <- kept home
        shown `shouldSatisfy` elem "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc"

    -- The wallet spends its 10 coins of 5000 to pay 5 addresses 9000 each,
    -- at 1 satoshi a byte. 10 inputs × 148 bytes + 6 outputs × 34 bytes +
    -- 10 bytes = 1694 bytes, so the fee is 1694. The change is 50000 -
    -- 45000 - 1694 = 3306. The view takes 25 lines: 9 of fields, 10 of
    -- coins, 5 of recipients and the change.
    it "has the recipients and the change on the first screen, before the coins it spends" $
      withChain coinsAtManyAddresses $ \home _ -> do
        synced home
        environment <- pagerOfTests home
        let payees = [fixedTo (otherAddr i) "0.00009" | i <- [0 .. 4]]
        _ <- hwAtKeyboardOfRows 24 environment home (["send"] <> payees <> ["--fee-rate", "1"]) [("Mnemonic", encodeUtf8 (Text.unlines seedOnce))]
        (_, shown) <- kept home
        let toLine = "  To       : 191J7K3FaXXyM7C9ceSMRsJNF6aWCvvf1Q  0.00009000 btc"
            changeLine = "  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00003306 btc  bip44/1/0"
            firstScreen = take 23 shown
        length shown `shouldSatisfy` (>= 25)
        firstScreen `shouldSatisfy` elem toLine
        firstScreen `shouldSatisfy` elem changeLine
        findIndex (Text.isPrefixOf "  From     : ") shown `shouldSatisfy` (> elemIndex changeLine shown)

    -- A mnemonic pasted while the pager is open is keys for less: in
    -- its secure mode, no key runs a shell or writes a file
    it "is paged by less in its secure mode" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        environment <- pagerOfTests home
        _ <- hwAtKeyboardOfRows 10 environment home ["broadcast", nosig] [("Send this transaction to the network?", "n\n")]
        readFile (home </> "less-secure") `shouldReturn` "1"

    it "is printed as it is with --no-pager" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        environment <- pagerOfTests home
        run <- hwAtKeyboardOfRows 10 environment home ["broadcast", nosig, "--no-pager"] [("Send this transaction to the network?", "n\n")]
        doesFileExist (home </> "paged") `shouldReturn` False
        runErr run `shouldSatisfy` Text.isInfixOf "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc"

    -- The answer comes from a pipe, as in a script: a pager would wait
    -- for a key nobody presses
    it "is printed as it is when the answer is not typed at the keyboard" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        environment <- pagerOfTests home
        run <- hwOnTerminalOfRows 10 environment home ["broadcast", nosig] ["n"]
        doesFileExist (home </> "paged") `shouldReturn` False
        runErr run `shouldSatisfy` Text.isInfixOf "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc"

    -- false shows nothing and ends with the code 1
    it "is printed without the pager before the mnemonic, after a warning that names the pager, when the pager ends with an error" $
      withChain paidChain $ \home _ -> do
        synced home
        environment <- pagerInTests "false" home
        run <- hwAtKeyboardOfRows 10 environment home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] [("Mnemonic", encodeUtf8 (Text.unlines seedOnce))]
        let shownFirst = shownBeforeMnemonic run
        shownFirst `shouldSatisfy` Text.isInfixOf "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc"
        Text.unwords (Text.words shownFirst) `shouldSatisfy` Text.isInfixOf "The pager false ended with an error. The view is printed without it."

    it "is printed without the pager before the question of broadcast, after a warning that names the pager, when the pager is ended by a signal" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        pager <- killedPager home
        environment <- pagerInTests pager home
        run <- hwAtKeyboardOfRows 10 environment home ["broadcast", nosig] [("Send this transaction to the network?", "n\n")]
        let shownFirst = fst (Text.breakOn "Send this transaction to the network?" (runErr run))
        shownFirst `shouldSatisfy` Text.isInfixOf "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc"
        Text.unwords (Text.words shownFirst) `shouldSatisfy` Text.isInfixOf (Text.pack ("The pager " <> pager <> " ended with an error. The view is printed without it."))

    -- The pager of the tests prints the view on the terminal, and ends
    -- with the code 0
    it "is shown once, with no warning, by a pager that ends well" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        environment <- pagerOfTests home
        run <- hwAtKeyboardOfRows 10 environment home ["broadcast", nosig] [("Send this transaction to the network?", "n\n")]
        Text.count "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc" (runErr run) `shouldBe` 1
        runErr run `shouldNotSatisfy` Text.isInfixOf "The pager"

    -- Ctrl-C in less stops a search there, and less ends with 0 at q. A
    -- shell that stays the parent of less, as dash does, got the Ctrl-C
    -- too, and once died of it when less ended: hw then took the pager
    -- for one that failed.
    it "is shown once, with no warning, by a pager that ends well after an interrupt reached the shell that runs it" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        pager <- interruptingPager home
        environment <- pagerInTests pager home
        run <- hwAtKeyboardOfRows 10 environment home ["broadcast", nosig] [("Send this transaction to the network?", "n\n")]
        Text.count "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc" (runErr run) `shouldBe` 1
        runErr run `shouldNotSatisfy` Text.isInfixOf "The pager"

    -- sweep asks for the keys, which are not shown, then shows the sweep
    -- before its question. The pager reads the keys of the user, who must
    -- see them again: stty names echo among the modes that are on, and
    -- writes -echo when it is off.
    it "is paged on a terminal that shows what is typed, when a secret was typed before it" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        pager <- terminalNotingPager home
        environment <- pagerInTests pager home
        _ <-
          hwAtKeyboardOfRows
            10
            environment
            home
            ["sweep", "--sweep-to", textOf (externalAddr 0), "--fee-rate", "10"]
            [ ("separated by spaces): ", encodeUtf8 wikiKeyWif <> "\n"),
              ("More private keys, or Enter to continue: ", "\n"),
              (sweepQuestion, "n\n")
            ]
        modes <- words <$> readFile (home </> "pager-terminal")
        modes `shouldSatisfy` elem "echo"

  describe "A transaction that fits on the terminal, shown before a question at the keyboard" $
    it "is printed as it is, through no pager" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        environment <- pagerOfTests home
        run <- hwAtKeyboardOfRows 40 environment home ["broadcast", nosig] [("Send this transaction to the network?", "n\n")]
        doesFileExist (home </> "paged") `shouldReturn` False
        runErr run `shouldSatisfy` Text.isInfixOf "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc"

-- unlockcoin has a short help, and needs a coin as its argument
helpPagerSpec :: Spec
helpPagerSpec =
  describe "A help on a terminal" $ do
    it "of a command goes through the pager, from its summary to its last line" $
      withHome $ \home -> do
        (_, shown) <- paged home ["unlockcoin", "--help"]
        (take 1 shown, drop (length shown - 1) shown)
          `shouldBe` (["Unlock a coin locked with lockcoin"], ["See also: lockcoin, deletetx, coins"])

    -- The logo and the blank lines around it are the first four lines
    it "of the program goes through the pager" $
      withHome $ \home -> do
        (_, shown) <- paged home ["--help"]
        take 1 (drop 4 shown) `shouldBe` ["hw is a BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash. It stores public"]

    -- Cyan is colour 36 of the terminal. A clear bit is the square of a
    -- set bit made faint, which is code 2. The name is bold, code 1.
    -- h is 0x68, 0110 1000, and w is 0x77, 0111 0111.
    it "of the program draws the logo in cyan, a clear bit as a faint square, and the name in bold" $
      withHome $ \home -> do
        run <- hwOnScreen [] home ["--help", "--no-pager"]
        let set = "\ESC[0;36m▄\ESC[0m"
            clear = "\ESC[0;2;36m▄\ESC[0m"
        take 2 (drop 1 (Text.splitOn "\r\n" (runOut run)))
          `shouldBe` [ Text.unwords [clear, set, set, clear, set, clear, clear, clear],
                       Text.unwords [clear, set, set, set, clear, set, set, set] <> "  \ESC[0;1;36mhw\ESC[0m"
                     ]

    -- Without colours a faint square would look like a set one
    it "of the program draws a clear bit of the logo as a low line with NO_COLOR set, and the rest at the same place" $
      withHome $ \home -> do
        shown <- screen home ["--help", "--no-pager"]
        take 2 (drop 1 shown) `shouldBe` ["▁ ▄ ▄ ▁ ▄ ▁ ▁ ▁", "▁ ▄ ▄ ▄ ▁ ▄ ▄ ▄  hw"]

    -- A help is sentences: one cut at the edge of a narrow screen would
    -- be read by scrolling sideways
    it "has its lines wrapped by the pager rather than cut" $
      withHome $ \home ->
        (fst <$> paged home ["unlockcoin", "--help"]) `shouldReturn` "FRX"

    it "gives less its options in front of those the user set in LESS" $
      withHome $ \home -> do
        environment <- pagerOfTests home
        _ <- hwOnScreen (("LESS", "-i") : environment) home ["unlockcoin", "--help"]
        (fst <$> kept home) `shouldReturn` "FRX -i"

    -- The pager of the tests would keep the help in a file of the home
    it "is printed as it is with --no-pager, through no pager" $
      withHome $ \home -> do
        environment <- pagerOfTests home
        run <- hwOnScreen environment home ["unlockcoin", "--help", "--no-pager"]
        runOut run `shouldSatisfy` Text.isPrefixOf "Unlock a coin locked with lockcoin\r\n"
        doesFileExist (home </> "paged") `shouldReturn` False

    it "of the program goes through the pager when nothing is typed, and hw exits with success" $
      withHome $ \home -> do
        environment <- pagerOfTests home
        run <- hwOnScreen environment home []
        (_, shown) <- kept home
        (runExit run, take 1 (drop 4 shown))
          `shouldBe` (ExitSuccess, ["hw is a BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash. It stores public"])

    -- The help of a command typed without its arguments is a failure, on
    -- stderr. The terminal of this test is stderr, and stdout is a pipe.
    it "of a command typed alone is printed by the pager on stderr, and nothing on stdout" $
      withHome $ \home -> do
        environment <- pagerOfTests home
        run <- hwOnTerminal environment home ["unlockcoin"] []
        runExit run `shouldBe` ExitFailure 1
        runOut run `shouldBe` ""
        runErr run `shouldSatisfy` Text.isPrefixOf "Unlock a coin locked with lockcoin\r\n"

    -- The terminal of the tests gives hw no PATH, so less, the pager
    -- without HW_PAGER, cannot be found
    it "is printed without a pager, which hw says, when there is no PATH to find one" $
      withHome $ \home -> do
        run <- hwOnScreen [("NO_COLOR", "1")] home ["unlockcoin", "--help"]
        runErr run `shouldBe` "The pager less was not found. The help is printed without one.\n"
        runOut run `shouldSatisfy` Text.isPrefixOf "Unlock a coin locked with lockcoin\r\n"

{- Next steps -}

-- | The short id of the nosigHash of the one pending transaction of a
-- home, its first 8 digits, by which the next steps name it
onePendingShortId :: FilePath -> IO Text
onePendingShortId home = Text.pack . shortOf <$> (nosigOf =<< onePendingTx home)

-- | Whether the output of a run shows the command
showsCommand :: Text -> Run -> Bool
showsCommand command run = command `Text.isInfixOf` runOut run

{- The QR code of an address -}

-- | What a person reads on a terminal, without colours
screen :: FilePath -> [String] -> IO [Text]
screen home args = Text.lines . Text.filter (/= '\r') . runOut <$> hwOnScreen [("NO_COLOR", "1")] home args

-- | The lines of an answer under the text of an address of a portfolio
-- that never synced, as the homes of these tests are. The text takes 4
-- lines: its path and the address, that it is not synced, when it was
-- created, and its account. Under them are the code, then the address
-- again, alone on the last line.
codeUnderAddress :: [Text] -> [Text]
codeUnderAddress = drop 4

-- An address given out, as a terminal receives it
addressCodeSpec :: Spec
addressCodeSpec = do
  describe "An address on a terminal" $ do
    it "comes with its QR code from receive, under its text, and is again under the code" $
      withHome $ \home -> do
        newTestPortfolio home
        (codeUnderAddress <$> screen home ["receive"]) `shouldReturn` p2pkhAddressCode <> ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    -- The third line tells when it was created, which changes. The
    -- fourth names the account of the address.
    it "keeps its text whole above the code, with nothing beside it" $
      withHome $ \home -> do
        newTestPortfolio home
        shown <- screen home ["receive", "--label", "rent"]
        (take 2 shown, take 1 (drop 3 shown))
          `shouldBe` ( [ "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  \"rent\"",
                         "  Balance     : not synced"
                       ],
                       ["  Account     : portfolio0  btc  bip44"]
                     )

    -- The portfolio synced on a chain with no transaction: the text has
    -- its eight figures, all zero. The tenth line tells when the address
    -- was created, which changes.
    it "comes under the figures of the address once the portfolio synced" $
      withChain (Chain 800002 []) $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["sync"] []
        shown <- screen home ["receive", "--label", "rent"]
        (take 9 shown, take 1 (drop 10 shown), drop 11 shown)
          `shouldBe` ( [ "bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  \"rent\"",
                         "  Transactions: 0",
                         "  Received    : 0.00000000 btc",
                         "  Total       : 0.00000000 btc",
                         "  Spendable   : 0.00000000 btc",
                         "  Unspendable : 0.00000000 btc",
                         "  Confirmed   : 0.00000000 btc",
                         "  Unconfirmed : 0.00000000 btc",
                         "  Coins       : 0"
                       ],
                       ["  Account     : portfolio0  btc  bip44"],
                       p2pkhAddressCode <> ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]
                     )

    it "shows the same text as off a terminal" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        piped <- hw home ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"] []
        (take 4 <$> screen home ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]) `shouldReturn` Text.lines (runOut piped)

    it "draws the code of a BIP84 account from its bech32 address" $
      withHome $ \home -> do
        newTestPortfolio home
        (codeUnderAddress <$> screen home ["receive", "--type", "bip84"]) `shouldReturn` p2wpkhAddressCode <> ["bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"]

    -- Black is colour 16 of the palette, and white 231
    it "draws the code in black on white, whatever the colours of the terminal" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hwOnScreen [] home ["receive"]
        runOut run `shouldSatisfy` Text.isInfixOf "\ESC[0;38;5;16;48;5;231m"

    it "sets no colour with NO_COLOR, and still draws the code" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hwOnScreen [("NO_COLOR", "1")] home ["receive"]
        runOut run `shouldSatisfy` (not . Text.isInfixOf "\ESC[")
        runOut run `shouldSatisfy` Text.isInfixOf "█"

    it "has no code when the answer goes to a pipe" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hw home ["receive"] []
        runOut run `shouldSatisfy` (not . Text.isInfixOf "█")

    it "has no code with --json, even on a terminal" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hwOnScreen [] home ["receive", "--json"]
        runOut run `shouldSatisfy` (not . Text.isInfixOf "█")

    it "has no code in the answer of label, which gives out no address" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hwOnScreen [] home ["label", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "rent"]
        runOut run `shouldSatisfy` (not . Text.isInfixOf "█")

  describe "show for an address" $ do
    it "shows the QR code of an address the wallet holds" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (codeUnderAddress <$> screen home ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]) `shouldReturn` p2pkhAddressCode <> ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    it "hands out no new address" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        _ <- answer home ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"] []
        (addressesOf <$> hwJson home ["receive"] []) `shouldReturn` Right [("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "")]

    it "answers in JSON as receive does" $
      withHome $ \home -> do
        newTestPortfolio home
        given <- hwJson home ["receive"] []
        (addressesOf <$> hwJson home ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"] []) `shouldReturn` addressesOf given

    -- 1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1 is /0/3 of portfolio0, which receive
    -- has not given out
    it "refuses an address this computer has not generated, and shows no code" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hwOnScreen [] home ["show", "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1"]
        runExit run `shouldBe` ExitFailure 1
        -- The words of the screen, whose lines end with a carriage return
        Text.unwords (Text.words (runOut run)) `shouldSatisfy` Text.isInfixOf "The wallet has not generated the address 1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1 on this computer"
        runOut run `shouldSatisfy` (not . Text.isInfixOf "█")

    -- The default type is bip44, and the address is of the bip84 account
    it "finds the account of the address, whatever the default type" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--type", "bip84"] []
        (accountRefOf <$> hwJson home ["show", "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"] []) `shouldReturn` Right (AccountRef mainPlace Bip84)

    it "takes a Bitcoin Cash address without its prefix, and shows the whole address" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        (take 1 <$> screen home ["show", "qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u"])
          `shouldReturn` ["bip44/0/0  bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u"]

    it "shows a change address at its path on the change chain" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        (take 1 <$> screen home ["show", "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"])
          `shouldReturn` ["bip44/1/0  17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"]

  describe "show for a path or for the newest address" $ do
    it "shows the QR code at a path the wallet holds" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (codeUnderAddress <$> screen home ["show", "/0/0"]) `shouldReturn` p2pkhAddressCode <> ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    -- receive gave out none: /0/0 may lie past the gap of a restored wallet
    it "shows no code at a path the wallet does not hold" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hwOnScreen [] home ["show", "/0/0"]
        runOut run `shouldSatisfy` (not . Text.isInfixOf "█")

    it "shows the QR code of the newest receiving address without a word" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (codeUnderAddress <$> screen home ["show"]) `shouldReturn` p2pkhAddressCode <> ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

-- The pretty output, after the answer
nextStepSpec :: Spec
nextStepSpec =
  describe "The next step of a payment or a sweep, shown after the answer" $ do
    it "is to sign the transaction preparetx made, or to export it to sign it offline, by the short id of its nosigHash" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        short <- onePendingShortId home
        run `shouldSatisfy` showsCommand ("hw signtx " <> short)
        run `shouldSatisfy` showsCommand ("hw exporttx " <> short <> " FILE")

    it "is to sign the file preparetx wrote on an offline computer, or the transaction here" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", home </> "unsigned.psbt", "--fee-rate", "10"] []
        short <- onePendingShortId home
        run `shouldSatisfy` showsCommand ("hw signtx --input " <> Text.pack (home </> "unsigned.psbt") <> "\n")
        run `shouldSatisfy` showsCommand ("hw signtx " <> short)

    it "is to sign the transaction preparesendall made, or to export it to sign it offline" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparesendall", textOf (otherAddr 0), "--fee-rate", "10"] []
        short <- onePendingShortId home
        run `shouldSatisfy` showsCommand ("hw signtx " <> short)
        run `shouldSatisfy` showsCommand ("hw exporttx " <> short <> " FILE")

    it "is to send the transaction signtx signed in the wallet, by the short id of its txid" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home ["signtx", nosig] seedOnce
        txid <- txidOf =<< onePendingTx home
        run `shouldSatisfy` showsCommand ("hw broadcast " <> Text.pack (shortOf txid) <> "\n")

    it "is to send the file signtx signed offline, from the online computer" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        run <- hw signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        run `shouldSatisfy` showsCommand ("hw broadcast --input " <> Text.pack (signer </> "signed.psbt"))

    it "is to send the --input file signtx replaced with the signed transaction" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        run <- hw signer ["signtx", "--input", online </> "unsigned.psbt"] (["y"] <> seedOnce)
        run `shouldSatisfy` showsCommand ("hw broadcast --input " <> Text.pack (online </> "unsigned.psbt"))

    -- broadcast synced the wallet itself
    it "is none once broadcast sent the transaction" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig, "--yes"] []
        run `shouldSatisfy` (not . showsCommand "hw sync\n")

    -- The store was away for the sync that follows the sending. sync
    -- covers every portfolio on every network.
    it "is to sync the wallet once broadcast sent the transaction and could not sync after it" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig, "--yes"] []
        run `shouldSatisfy` showsCommand "hw sync\n"

    -- The payment is in the active portfolio, which txs lists without
    -- an option. The sync checked is the first one, which finds the
    -- payment.
    it "is to see the transactions sync found, with no option for the active portfolio" $
      withChain paidChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hw home ["sync"] []
        run `shouldSatisfy` showsCommand "hw txs\n"

    -- txs would show what it showed before that sync
    it "is none after a sync that found no new transaction" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["sync"] []
        run `shouldSatisfy` (not . showsCommand "hw txs\n")

    -- The chain pays 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo, the first
    -- receiving address of portfolio1, and nothing of portfolio0, which is
    -- active. txs lists the active portfolio alone, so the steps start with
    -- the switch to portfolio1. The sync checked is the first one, which
    -- finds the payment.
    it "starts with the switch to see the transactions sync found in another portfolio than the active one" $
      withChain (chainPaying account1Addr) $ \home _ -> do
        newTestPortfolio home
        newTestPortfolio home
        switchTo home 0 1
        _ <- answer home ["receive"] []
        switchTo home 0 0
        run <- hw home ["sync"] []
        run
          `shouldSatisfy` showsCommand
            "Next, switch to portfolio1 of wallet0, where the sync found new transactions:\n\
            \  hw switch 1 --wallet 0\n\
            \Then see the transactions:\n\
            \  hw txs\n"

    -- Another transaction of the mempool spends the coin of the payment,
    -- which is of the active portfolio
    it "is to find and delete the pending transaction a sync found in conflict" $
      withChain paidChain $ \home chain -> do
        _ <- paymentSigned home
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        run <- hw home ["sync"] []
        run `shouldSatisfy` showsCommand "hw pendingtxs\n"
        run `shouldSatisfy` showsCommand "hw deletetx HASH"
        run `shouldNotSatisfy` showsCommand "hw switch"

    -- The payment in conflict is of portfolio0, and portfolio1 is active.
    -- pendingtxs lists both.
    it "is to find and delete the pending transaction a sync found in conflict, without a switch, when another portfolio is active" $
      withChain paidChain $ \home chain -> do
        _ <- paymentSigned home
        newTestPortfolio home
        switchTo home 0 1
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        run <- hw home ["sync"] []
        run
          `shouldSatisfy` showsCommand
            "Next, find the pending transaction in conflict, which can no longer be sent:\n\
            \  hw pendingtxs\n\
            \Then delete it, to free its coins:\n\
            \  hw deletetx HASH\n"
        run `shouldNotSatisfy` showsCommand "hw switch"

    -- A payment is signed in each portfolio, from its coin of
    -- 'twoPortfoliosTx', and the mempool spends both coins otherwise
    it "is to find and delete the pending transactions a sync found in conflict in several portfolios, without a switch" $
      withChain (confirmedChain twoPortfoliosTx) $ \home chain -> do
        syncedTwoPortfolios home
        forM_ [0, 1] $ \portfolio -> do
          switchTo home 0 portfolio
          nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", "--fee-rate", "10"] []
          answer home ["signtx", nosig] seedOnce
        let other = spendingTx [(txHash twoPortfoliosTx, 0), (txHash twoPortfoliosTx, 1)] [(otherAddr 1, 70000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        run <- hw home ["sync"] []
        run
          `shouldSatisfy` showsCommand
            "Next, find the pending transactions in conflict, which can no longer be sent:\n\
            \  hw pendingtxs\n\
            \Then delete them, to free their coins:\n\
            \  hw deletetx HASH\n"
        run `shouldNotSatisfy` showsCommand "hw switch"

    -- The key of the old wallet is in a file, and the sweep pays
    -- portfolio0
    it "is to sign the sweep preparesweep made with the keys of its file, or to export it to sign it where the keys are" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        keys <- writeKeyFile home
        run <- hw home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (externalAddr 0), "--fee-rate", "10"] []
        short <- onePendingShortId home
        run `shouldSatisfy` showsCommand ("hw signsweep " <> short <> " --key-file " <> Text.pack keys)
        run `shouldSatisfy` showsCommand ("hw exporttx " <> short <> " FILE")

    -- Prepared from the address of the key, without it: signsweep asks
    -- for the key on the terminal
    it "is to sign the sweep preparesweep made from addresses, the keys typed when asked" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hw home ["preparesweep", "--sweep-from", textOf wikiAddr, "--sweep-to", textOf (externalAddr 0), "--fee-rate", "10"] []
        short <- onePendingShortId home
        run `shouldSatisfy` showsCommand ("hw signsweep " <> short <> "\n")

    it "is to sign the file of the sweep where the keys are, when preparesweep wrote one" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hw home ["preparesweep", "--sweep-from", textOf wikiAddr, "--sweep-to", textOf (externalAddr 0), "--output", home </> "sweep.json", "--fee-rate", "10"] []
        run `shouldSatisfy` showsCommand ("hw signsweep --input " <> Text.pack (home </> "sweep.json") <> "\n")

    -- In a database without wallets, the sweep is in its file only
    it "is to sign the file of a sweep outside the wallet with the keys of its file" $
      withChain oldKeyChain $ \home _ -> do
        keys <- writeKeyFile home
        run <- hw home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (otherAddr 0), "--network", "btc", "--output", home </> "sweep.json", "--fee-rate", "10"] []
        run `shouldSatisfy` showsCommand ("hw signsweep --input " <> Text.pack (home </> "sweep.json") <> " --key-file " <> Text.pack keys)

    it "is to send the sweep signsweep signed in the wallet, by the short id of its txid" $
      withChain oldKeyChain $ \home _ -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        keys <- writeKeyFile home
        nosig <- nosigOf =<< txOf =<< answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (externalAddr 0), "--fee-rate", "10"] []
        run <- hw home ["signsweep", nosig, "--key-file", keys] []
        txid <- txidOf =<< onePendingTx home
        run `shouldSatisfy` showsCommand ("hw broadcast " <> Text.pack (shortOf txid) <> "\n")

    it "is to send the file of a sweep outside the wallet that signsweep signed" $
      withChain oldKeyChain $ \home _ -> do
        keys <- writeKeyFile home
        _ <- answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (otherAddr 0), "--network", "btc", "--output", home </> "sweep.json", "--fee-rate", "10"] []
        run <- hw home ["signsweep", "--input", home </> "sweep.json", "--output", home </> "signed.psbt", "--key-file", keys] []
        run `shouldSatisfy` showsCommand ("hw broadcast --input " <> Text.pack (home </> "signed.psbt"))

    -- The name of the file with a space would be two words for the shell
    it "quotes a file name the shell would split" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", home </> "my payment.psbt", "--fee-rate", "10"] []
        run `shouldSatisfy` showsCommand ("hw signtx --input '" <> Text.pack (home </> "my payment.psbt") <> "'\n")

    it "is not shown with --json, whose output is the answer alone" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--json", "--fee-rate", "10"] []
        run `shouldNotSatisfy` showsCommand "hw signtx"

{- CSV files -}

-- | The listings --csv writes to a file
csvSpec :: Spec
csvSpec =
  describe "A listing written with --csv" $ do
    let -- The lines of a CSV file, without the mark it starts with
        linesOf file = filter (not . Text.null) . Text.splitOn "\r\n" . Text.drop 1 . decodeUtf8 <$> BS.readFile file
        -- A line without its last three fields: when the wallet created
        -- the element, which is the time of the test
        withoutCreated = Text.intercalate "," . reverse . drop 3 . reverse . Text.splitOn ","
        balanceHeadings = "Wallet,Portfolio,Network,Type,Address,Path,Chain,Address label,Address tags,Total (sats),Spendable (sats),Locked by tx (sats),Locked by you (sats),Locked by tag (sats),Locked by tokens (sats),Not spendable yet (sats),Confirmed (sats),Unconfirmed (sats),Received (sats),Coins,Transactions,Created (UTC),Created (local),Created (offset)"

    -- The coin of the payment, 3 confirmations deep, can be spent: 50000
    -- in all and spendable, nothing locked or waiting. The store counts
    -- 50000 confirmed and received at /0/0, in one coin and one
    -- transaction.
    it "is written to the file --csv names, a row for each address that holds coins, and hw says where" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.csv"
        run <- hw home ["balances", "--csv", file] []
        runOut run `shouldBe` "Written to " <> Text.pack file <> "\n"
        rows <- linesOf file
        (take 1 rows, withoutCreated <$> drop 1 rows)
          `shouldBe` ([balanceHeadings], ["wallet0,portfolio0,btc,bip44,1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj,bip44/0/0,receiving,,,50000,50000,0,0,0,0,0,50000,0,50000,1,1"])

    -- EF BB BF is the byte order mark of UTF-8: 3 bytes, then the 24
    -- characters of the first three headings and their commas
    it "starts with the byte order mark of UTF-8, then its headings" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.csv"
        _ <- answer home ["balances", "--csv", file] []
        BS.take 27 <$> BS.readFile file `shouldReturn` "\xEF\xBB\xBF\&Wallet,Portfolio,Network"

    -- The store saw the payment at 22:13:20 UTC, 23:13:20 in Central
    -- Europe in November, an hour ahead of UTC
    it "gives the time of a transaction in UTC, then on the clock of the computer, then how far that clock is from UTC" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "txs.csv"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["txs", "--csv", file] []
        content <- BS.readFile file
        content `shouldSatisfy` BS.isInfixOf ",2023-11-14T22:13:20,2023-11-14T23:13:20,UTC+01:00,Incoming,"

    it "names the wallet, the portfolio, the network and the type on every row, though the listing covers one portfolio" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "coins.csv"
        _ <- answer home ["coins", "--csv", file] []
        rows <- linesOf file
        Text.intercalate "," . take 4 . Text.splitOn "," <$> rows
          `shouldBe` ["Wallet,Portfolio,Network,Type", "wallet0,portfolio0,btc,bip44"]

    it "writes the headings alone for a listing with no rows" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "pending.csv"
        _ <- answer home ["pendingtxs", "--csv", file] []
        linesOf file
          `shouldReturn` ["Wallet,Portfolio,Network,Type,Nosighash,Short nosighash,Txid,Short txid,Direction,Amount (sats),Fee (sats),Fee rate (sat/vB),Size (vB),Change in fee (sats),Status,Replaces,Transaction label,Transaction tags,From address,From path,From label,From tags,From contact label,From contact tags,From value (sats),To address,To path,To label,To tags,To contact label,To contact tags,To value (sats),Change address,Change path,Change tags,Change value (sats),Other addresses,Lock time,Created (UTC),Created (local),Created (offset)"]

    -- 50000 at /0/0 is the largest total, before 30000 at /0/1
    it "writes the rows --max allows, the first ones of the listing" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        let file = home </> "balances.csv"
        _ <- answer home ["balances", "--csv", file, "--max", "1"] []
        rows <- linesOf file
        (take 1 rows, withoutCreated <$> drop 1 rows)
          `shouldBe` ([balanceHeadings], ["wallet0,portfolio0,btc,bip44,1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj,bip44/0/0,receiving,,,50000,50000,0,0,0,0,0,50000,0,50000,1,1"])

    -- 30000 at /0/1 is the smallest total
    it "writes the rows in the reverse order with --reverse" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        let file = home </> "balances.csv"
        _ <- answer home ["balances", "--csv", file, "--reverse", "--max", "1"] []
        rows <- linesOf file
        (take 1 rows, withoutCreated <$> drop 1 rows)
          `shouldBe` ([balanceHeadings], ["wallet0,portfolio0,btc,bip44,1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg,bip44/0/1,receiving,,,30000,30000,0,0,0,0,0,30000,0,30000,1,1"])

    -- The key listing-reverse changes the screen alone. 50000 at /0/0 is
    -- the largest total, the first row of balances in the usual order.
    it "writes the rows in the usual order when the configuration file reverses the listings" $
      withChain olderAndNewerChain $ \home _ -> do
        synced home
        setListingReverse home True
        let file = home </> "balances.csv"
        _ <- answer home ["balances", "--csv", file, "--max", "1"] []
        rows <- linesOf file
        (take 1 rows, withoutCreated <$> drop 1 rows)
          `shouldBe` ([balanceHeadings], ["wallet0,portfolio0,btc,bip44,1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj,bip44/0/0,receiving,,,50000,50000,0,0,0,0,0,50000,0,50000,1,1"])

    -- Each network of the portfolio on a row of its own, eight in all,
    -- after the row of the headings
    it "gives the portfolios a row for each network" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "portfolios.csv"
        _ <- answer home ["portfolios", "--csv", file] []
        rows <- linesOf file
        (take 1 rows, length rows) `shouldBe` (["Wallet,Portfolio,Network,Type,Active,Description,Wallet description,Account paths,Total (sats),Spendable (sats),Confirmed (sats),Unconfirmed (sats),Coins,Addresses,Created (UTC),Created (local),Created (offset)"], 9)

    -- A portfolio has a bip44 and a bip84 account on Bitcoin and on its
    -- test networks, and a bip44 account alone on Bitcoin Cash and on its
    -- test networks. The two types of a row are one field, in quotes
    -- since it holds a comma.
    it "starts each row of the portfolios with its wallet, its portfolio, its network and the types of its accounts there, then yes for the active portfolio and no for the others" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        switchTo home 0 1
        let file = home </> "portfolios.csv"
        _ <- answer home ["portfolios", "--csv", file] []
        rows <- drop 1 <$> linesOf file
        let expected =
              [ "wallet0,portfolio0,btc,\"bip44, bip84\",no,",
                "wallet0,portfolio0,bch,bip44,no,",
                "wallet0,portfolio0,btctest,\"bip44, bip84\",no,",
                "wallet0,portfolio0,btctest4,\"bip44, bip84\",no,",
                "wallet0,portfolio0,btcreg,\"bip44, bip84\",no,",
                "wallet0,portfolio0,bchtest3,bip44,no,",
                "wallet0,portfolio0,bchtest4,bip44,no,",
                "wallet0,portfolio0,bchreg,bip44,no,",
                "wallet0,portfolio1,btc,\"bip44, bip84\",yes,",
                "wallet0,portfolio1,bch,bip44,yes,",
                "wallet0,portfolio1,btctest,\"bip44, bip84\",yes,",
                "wallet0,portfolio1,btctest4,\"bip44, bip84\",yes,",
                "wallet0,portfolio1,btcreg,\"bip44, bip84\",yes,",
                "wallet0,portfolio1,bchtest3,bip44,yes,",
                "wallet0,portfolio1,bchtest4,bip44,yes,",
                "wallet0,portfolio1,bchreg,bip44,yes,"
              ]
        [Text.take (Text.length start) row | (start, row) <- zip expected rows] `shouldBe` expected
        length rows `shouldBe` 16

    it "is refused a --csv file that exists, and the file is kept" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "portfolios.csv"
        writeFile file "kept\n"
        run <- hw home ["portfolios", "--csv", file] []
        run `shouldSatisfy` printed (alreadyExists file)
        readFile file `shouldReturn` "kept\n"

    it "can be read and written by its owner alone" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "portfolios.csv"
        _ <- answer home ["portfolios", "--csv", file] []
        (.&. 0o777) . fileMode <$> getFileStatus file `shouldReturn` 0o600

    it "is answered in --json by the file written" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "portfolios.csv"
        hwJson home ["portfolios", "--csv", file] [] `shouldReturn` ResponseFile file

{- The spreadsheet of exportsheet -}

-- | The spreadsheet exportsheet writes
exportSheetSpec :: Spec
exportSheetSpec =
  describe "The spreadsheet of exportsheet" $ do
    let contentOf file = do
          archive <- toArchive <$> BL.readFile file
          maybe (fail "The spreadsheet has no content.xml") (return . decodeUtf8 . BL.toStrict . fromEntry) (findEntryByPath "content.xml" archive)
        -- The names of the tables, in the order of the file
        tabsOf content = [Text.takeWhile (/= '"') rest | rest <- drop 1 (Text.splitOn "<table:table table:name=\"" content)]
        -- How many rows a tab has below the row of its headings
        tabRows :: Text -> Text -> Int
        tabRows tab content =
          let (_, fromTab) = Text.breakOn ("<table:table table:name=\"" <> tab <> "\"") content
           in Text.count "<table:table-row>" (fst (Text.breakOn "</table:table>" fromTab)) - 1

    -- The type of the file shows at byte 30, after the header of the
    -- first entry of the archive and its name, mimetype
    it "is written to the file exportsheet names, as an OpenDocument spreadsheet, and hw says where" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "wallet.ods"
        run <- hw home ["exportsheet", file] []
        runOut run `shouldBe` "Written to " <> Text.pack file <> "\n"
        BS.take 54 . BS.drop 30 <$> BS.readFile file `shouldReturn` "mimetypeapplication/vnd.oasis.opendocument.spreadsheet"

    it "has a tab for each listing, in the order of the help, one for the addresses of the transactions after each tab of transactions, and one for the address book last" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "wallet.ods"
        _ <- answer home ["exportsheet", file] []
        tabsOf <$> contentOf file `shouldReturn` ["Portfolios", "Addresses", "Balances", "Coins", "Transactions", "Transaction addresses", "Pending transactions", "Pending transaction addresses", "Address book"]

    -- The payment pays 50000 at /0/0 of the bip44 account,
    -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, a receiving address without a
    -- label, which portfolio0 of wallet0 holds
    it "gives the address a payment was received at a row in the tab of the addresses of transactions: its role, its value, the address, its path and chain, and the portfolio that holds it" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "wallet.ods"
        _ <- answer home ["exportsheet", file] []
        content <- contentOf file
        let (_, fromTab) = Text.breakOn "<table:table table:name=\"Transaction addresses\"" content
            tab = fst (Text.breakOn "</table:table>" fromTab)
        tab
          `shouldSatisfy` Text.isInfixOf
            ( Text.concat
                [ "<table:table-cell office:value-type=\"string\"><text:p>to</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"50000\"><text:p>50000</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>bip44/0/0</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>receiving</text:p></table:table-cell>",
                  -- No label
                  "<table:table-cell/>",
                  -- No tags
                  "<table:table-cell/>",
                  "<table:table-cell office:value-type=\"string\"><text:p>wallet0</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>portfolio0</text:p></table:table-cell>"
                ]
            )

    -- The prepared payment spends from one address of the portfolio, pays
    -- one address of another wallet and sends its change back: 3 rows,
    -- after the row of the headings
    it "gives each address of a pending transaction a row in the tab of the addresses of pending transactions" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        let file = home </> "wallet.ods"
        _ <- answer home ["exportsheet", file] []
        content <- contentOf file
        let (_, fromTab) = Text.breakOn "<table:table table:name=\"Pending transaction addresses\"" content
            tab = fst (Text.breakOn "</table:table>" fromTab)
            roleCells = [role | role <- ["from", "to", "change"], Text.isInfixOf ("<text:p>" <> role <> "</text:p>") tab]
        (Text.count "<table:table-row>" tab, roleCells) `shouldBe` (4, ["from", "to", "change"])

    -- The coin of the payment, 3 confirmations deep, can be spent: 50000
    -- in all and spendable, nothing locked or waiting. The store counts
    -- 50000 confirmed and received at /0/0, in one coin and one
    -- transaction. The row ends with when the address was created, the
    -- time of the test, which is left out.
    it "gives the balance of each address, as numbers of satoshis, after the columns that say where it is" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "wallet.ods"
        _ <- answer home ["exportsheet", file] []
        content <- contentOf file
        content
          `shouldSatisfy` Text.isInfixOf
            ( Text.concat
                [ "<table:table-row>",
                  -- Wallet, portfolio, network and type
                  "<table:table-cell office:value-type=\"string\"><text:p>wallet0</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>portfolio0</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>btc</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>bip44</text:p></table:table-cell>",
                  -- Address, path and chain
                  "<table:table-cell office:value-type=\"string\"><text:p>1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>bip44/0/0</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>receiving</text:p></table:table-cell>",
                  -- No label
                  "<table:table-cell/>",
                  -- No tags
                  "<table:table-cell/>",
                  -- Total, spendable, locked by tx, locked by you, locked by tag, locked by tokens, not spendable yet
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"50000\"><text:p>50000</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"50000\"><text:p>50000</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"0\"><text:p>0</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"0\"><text:p>0</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"0\"><text:p>0</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"0\"><text:p>0</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"0\"><text:p>0</text:p></table:table-cell>",
                  -- Confirmed, unconfirmed and received
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"50000\"><text:p>50000</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"0\"><text:p>0</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"satoshis\" office:value-type=\"float\" office:value=\"50000\"><text:p>50000</text:p></table:table-cell>",
                  -- Coins and transactions
                  "<table:table-cell office:value-type=\"float\" office:value=\"1\"><text:p>1</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"float\" office:value=\"1\"><text:p>1</text:p></table:table-cell>"
                ]
            )

    -- The headings of a tab are the texts of its header row. No heading
    -- holds a comma, so those of a CSV file are apart by its commas.
    it "has in each tab the headings of the CSV file of its listing, in the same order, so that the rows of one fit the other" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "wallet.ods"
        _ <- answer home ["exportsheet", file] []
        content <- contentOf file
        let headingsOfTab name =
              let (_, tab) = Text.breakOn ("<table:table table:name=\"" <> name <> "\"") content
                  header = fst (Text.breakOn "</table:table-header-rows>" tab)
               in [Text.takeWhile (/= '<') rest | rest <- drop 1 (Text.splitOn "<text:p>" header)]
            headingsOfCsv listing = do
              let csv = home </> (listing <> ".csv")
              _ <- answer home [listing, "--csv", csv] []
              Text.splitOn "," . Text.takeWhile (/= '\r') . Text.drop 1 . decodeUtf8 <$> BS.readFile csv
            tabsOfListings = [("Portfolios", "portfolios"), ("Addresses", "addresses"), ("Balances", "balances"), ("Coins", "coins"), ("Transactions", "txs"), ("Pending transactions", "pendingtxs")]
        inCsv <- mapM (headingsOfCsv . snd) tabsOfListings
        map (headingsOfTab . fst) tabsOfListings `shouldBe` inCsv
        map length inCsv `shouldSatisfy` all (> 4)

    -- The store saw the payment at 22:13:20 UTC, 23:13:20 in Central
    -- Europe in November, an hour ahead of UTC
    it "gives the time of a transaction in UTC, then on the clock of the computer, then how far that clock is from UTC" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "wallet.ods"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["exportsheet", file] []
        content <- contentOf file
        content
          `shouldSatisfy` Text.isInfixOf
            ( Text.concat
                [ "<table:table-cell table:style-name=\"time\" office:value-type=\"date\" office:date-value=\"2023-11-14T22:13:20\"><text:p>2023-11-14 22:13:20</text:p></table:table-cell>",
                  "<table:table-cell table:style-name=\"time\" office:value-type=\"date\" office:date-value=\"2023-11-14T23:13:20\"><text:p>2023-11-14 23:13:20</text:p></table:table-cell>",
                  "<table:table-cell office:value-type=\"string\"><text:p>UTC+01:00</text:p></table:table-cell>"
                ]
            )

    it "holds every portfolio, whichever is active" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        switchTo home 0 1
        let file = home </> "wallet.ods"
        _ <- answer home ["exportsheet", file] []
        content <- contentOf file
        (Text.isInfixOf "<text:p>portfolio0</text:p>" content, Text.isInfixOf "<text:p>portfolio1</text:p>" content) `shouldBe` (True, True)

    -- pendingtxs lists one portfolio, and the spreadsheet every portfolio
    -- it holds: the payment of portfolio0 and that of portfolio1
    it "holds the pending transactions of every portfolio in one tab" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        twoPortfoliosPending home
        let file = home </> "wallet.ods"
        _ <- answer home ["exportsheet", file] []
        content <- contentOf file
        let (_, pendingTab) = Text.breakOn "<table:table table:name=\"Pending transactions\"" content
        (Text.isInfixOf "<text:p>portfolio0</text:p>" pendingTab, Text.isInfixOf "<text:p>portfolio1</text:p>" pendingTab) `shouldBe` (True, True)

    it "is refused a file that exists, and the file is kept" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "wallet.ods"
        writeFile file "kept\n"
        run <- hw home ["exportsheet", file] []
        run `shouldSatisfy` printed (alreadyExists file)
        readFile file `shouldReturn` "kept\n"

    it "is refused in a database without wallets, and writes no file" $
      withHome $ \home -> do
        let file = home </> "wallet.ods"
        run <- hw home ["exportsheet", file] []
        run `shouldSatisfy` printed "There is no wallet yet: newportfolio makes one, and recover or importwallet bring one back"
        doesFileExist file `shouldReturn` False

    it "can be read and written by its owner alone" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "wallet.ods"
        _ <- answer home ["exportsheet", file] []
        (.&. 0o777) . fileMode <$> getFileStatus file `shouldReturn` 0o600

    it "is answered in --json by the file written" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "wallet.ods"
        hwJson home ["exportsheet", file] [] `shouldReturn` ResponseFile file

    -- The wallet has the payment it received and the payment it made.
    -- The second alone has the tag.
    it "keeps in the tab of the transactions those that have the tag of --tag" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "business.ods"
        _ <- answer home ["exportsheet", file, "--tag", "business"] []
        tabRows "Transactions" <$> contentOf file `shouldReturn` 1

    -- The change address of the payment made, 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn,
    -- holds the one coin of the wallet, and has the tag
    it "keeps in the tabs of the addresses, of the balances and of the coins the addresses that have the tag of --tag" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", textOf (internalAddr 0), "business"] []
        let file = home </> "business.ods"
        _ <- answer home ["exportsheet", file, "--tag", "business"] []
        content <- contentOf file
        (tabRows "Addresses" content, tabRows "Balances" content, tabRows "Coins" content) `shouldBe` (1, 1, 1)

    -- The payment made has a tag, and the payment received has none
    it "keeps in the tab of the transactions those left to sort with --untagged" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "unsorted.ods"
        _ <- answer home ["exportsheet", file, "--untagged"] []
        tabRows "Transactions" <$> contentOf file `shouldReturn` 1

    -- The tab has a row for each network of each portfolio. The home of
    -- the tests shows the eight networks, and has one portfolio:
    -- 1 x 8 = 8 rows.
    it "keeps the tab of the portfolios whole, whatever the tags" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "business.ods"
        _ <- answer home ["exportsheet", file, "--tag", "business"] []
        tabRows "Portfolios" <$> contentOf file `shouldReturn` 8

    it "is refused a word that is no tag, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "business.ods"
        run <- hw home ["exportsheet", file, "--tag", "business"] []
        run `shouldSatisfy` printed "There is no tag business. hw tags lists the tags."
        doesFileExist file `shouldReturn` False

{- The journal of exportjournal -}

-- | The journal exportjournal writes for the ledger command line tool
exportJournalSpec :: Spec
exportJournalSpec =
  describe "The journal of exportjournal" $ do
    let linesOf file = Text.lines . decodeUtf8 <$> BS.readFile file
        -- The lines of the postings: the indented lines that start with
        -- the name of an account. They name no hash and no time, which
        -- differ from one run of a test to the next.
        postingsOf file = filter (\line -> any (`Text.isPrefixOf` line) ["    Assets:", "    Income:", "    Expenses:"]) <$> linesOf file

    it "is written to the file exportjournal names, and hw says where" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "hw.ledger"
        run <- hw home ["exportjournal", file] []
        runOut run `shouldBe` "Written to " <> Text.pack file <> "\n"
        take 1 <$> linesOf file `shouldReturn` ["; The transactions of every portfolio of hw on the chain, as a journal for ledger."]

    -- The payment of 50000 is in block 800000, with a best block at
    -- 800002, so it is confirmed. The last posting is the balance.
    it "posts a payment received to the account of its portfolio, from Income:Unknown, then states the balance" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        postingsOf file
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00050000 BTC"
                         ]

    -- The store saw the payment at 22:13:20 UTC on 14 Nov 2023, which is
    -- 00:13:20 on 15 Nov on a clock two hours ahead of UTC
    it "dates an entry on the clock of the computer, as cleared for a confirmed transaction, and gives its time in UTC in a note" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "hw.ledger"
        _ <- hwWithEnv [("TZ", "EET-2")] home ["exportjournal", file] []
        journal <- linesOf file
        ( [Text.take 14 line | line <- journal, Text.isSuffixOf "Payment received" line],
          [line | line <- journal, Text.isInfixOf "; time:" line]
          )
          `shouldBe` (["2023-11-15 * ("], ["    ; time: 2023-11-14 22:13:20 UTC"])

    -- portfolio0 pays 20000 of its coin of 50000 to the first receiving
    -- address of portfolio1, at 10 satoshis a byte for 226 bytes: 2260 of
    -- fee. 20000 + 2260 = 22260 leave portfolio0, which keeps 50000 -
    -- 22260 = 27740. The journal has the payment received first, then the
    -- payment between the portfolios, then the balances.
    it "writes a payment from a portfolio to another as one entry, which moves the money between their two accounts" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        _ <- answer home ["send", fixedTo account1Addr "0.0002", "--fee-rate", "10"] seedOnce
        _ <- answer home ["sync"] []
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        postingsOf file
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio1   0.00020000 BTC",
                           "    Expenses:Fees:Mining           0.00002260 BTC",
                           "    Assets:hw:wallet0:portfolio0  -0.00022260 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00027740 BTC",
                           "    Assets:hw:wallet0:portfolio1   0.00000000 BTC = 0.00020000 BTC"
                         ]

    it "holds every portfolio, whichever is active" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        filter (Text.isPrefixOf "account Assets") <$> linesOf file
          `shouldReturn` ["account Assets:hw:wallet0:portfolio0", "account Assets:hw:wallet0:portfolio1"]

    it "names an entry after the label of its transaction" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["label", txidArg payment, "Salary of November"] []
        let file = home </> "hw.ledger"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["exportjournal", file] []
        journal <- linesOf file
        [Text.drop 24 line | line <- journal, Text.isPrefixOf "2023-11-14 * (" line] `shouldBe` ["Salary of November"]

    -- The table journal-accounts of the configuration file gives the tag
    -- salary the account Income:Salary
    it "files a payment received under the account the configuration file gives to its tag" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg payment, "salary"] []
        setJournalAccounts home [("salary", "Income:Salary")]
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        postingsOf file
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Salary                 -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00050000 BTC"
                         ]

    -- The payment of 50000 to the wallet comes from
    -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, as the fake store says of every
    -- payment from outside. That address is a contact with the tag
    -- salary, and the payment itself has no tag.
    it "files a payment received under the account the configuration file gives to a tag of the contact it came from" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", textOf (otherAddr 0), "Employer", "--tag", "salary"] []
        setJournalAccounts home [("salary", "Income:Salary")]
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        postingsOf file
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Salary                 -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00050000 BTC"
                         ]

    -- The payment of 50000 to the wallet comes from
    -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, which then becomes the contact
    -- Employer
    it "names a payment received after the contact it came from, with the address and the label of the contact below what came from it" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", textOf (otherAddr 0), "Employer"] []
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        entry <- takeWhile (not . Text.null) . dropWhile (not . Text.isSuffixOf "Employer") <$> linesOf file
        (Text.drop 24 <$> take 1 entry, drop 4 entry)
          `shouldBe` ( ["Employer"],
                       [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                         "    Income:Unknown                -0.00050000 BTC",
                         "    ; address: 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
                         "    ; contact: Employer"
                       ]
                     )

    -- The wallet pays 20000 to 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ at 10
    -- satoshis a byte for 226 bytes: 2260 of fee. 20000 + 2260 = 22260
    -- leave the portfolio, which keeps 50000 - 22260 = 27740. The address
    -- is a contact with the tag rent, and the payment itself has no tag.
    -- The 50000 the wallet received came from another address, which is
    -- no contact, so they stay in Income:Unknown.
    it "files a payment to a contact under the account the configuration file gives to a tag of the contact" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["send", fixedTo (otherAddr 1) "0.0002", "--fee-rate", "10"] seedOnce
        _ <- answer home ["sync"] []
        _ <- answer home ["newcontact", textOf (otherAddr 1), "Landlord", "--tag", "rent"] []
        setJournalAccounts home [("rent", "Expenses:Housing:Rent")]
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        postingsOf file
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC",
                           "    Expenses:Housing:Rent          0.00020000 BTC",
                           "    Expenses:Fees:Mining           0.00002260 BTC",
                           "    Assets:hw:wallet0:portfolio0  -0.00022260 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00027740 BTC"
                         ]

    -- The same payment of 20000, with 2260 of fee. Its address is no
    -- contact. The payment was tagged rent as it was sent, and the sync
    -- that found it on the network kept the tag.
    it "files a payment sent with --tag under the account the configuration file gives to that tag" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--tag", "rent"] seedOnce
        _ <- answer home ["sync"] []
        setJournalAccounts home [("rent", "Expenses:Housing:Rent")]
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        postingsOf file
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC",
                           "    Expenses:Housing:Rent          0.00020000 BTC",
                           "    Expenses:Fees:Mining           0.00002260 BTC",
                           "    Assets:hw:wallet0:portfolio0  -0.00022260 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00027740 BTC"
                         ]

    it "is refused a file that exists, and the file is kept" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "hw.ledger"
        writeFile file "kept\n"
        run <- hw home ["exportjournal", file] []
        run `shouldSatisfy` printed (alreadyExists file)
        readFile file `shouldReturn` "kept\n"

    it "is refused in a database without wallets, and writes no file" $
      withHome $ \home -> do
        let file = home </> "hw.ledger"
        run <- hw home ["exportjournal", file] []
        run `shouldSatisfy` printed "There is no wallet yet: newportfolio makes one, and recover or importwallet bring one back"
        doesFileExist file `shouldReturn` False

    it "can be read and written by its owner alone" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        (.&. 0o777) . fileMode <$> getFileStatus file `shouldReturn` 0o600

    it "is answered in --json by the file written" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "hw.ledger"
        hwJson home ["exportjournal", file] [] `shouldReturn` ResponseFile file

    -- The wallet received 50000, then paid 40000 to another wallet with
    -- 1000 of fee: 41000 left the portfolio. The payment made alone has
    -- the tag. No last posting states a balance.
    it "holds the entries of the transactions that have the tag of --tag, and states no balance" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "business.ledger"
        _ <- answer home ["exportjournal", file, "--tag", "business"] []
        postingsOf file
          `shouldReturn` [ "    Expenses:Unknown               0.00040000 BTC",
                           "    Expenses:Fees:Mining           0.00001000 BTC",
                           "    Assets:hw:wallet0:portfolio0  -0.00041000 BTC"
                         ]

    it "says in its first comment which transactions it holds" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "business.ledger"
        _ <- answer home ["exportjournal", file, "--tag", "business"] []
        take 1 . drop 3 <$> linesOf file `shouldReturn` ["; Only the transactions tagged business are in this file."]

    -- The payment made has a tag, so the payment received is the one
    -- left to sort
    it "holds the entries of the transactions left to sort with --untagged" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "unsorted.ledger"
        _ <- answer home ["exportjournal", file, "--untagged"] []
        postingsOf file
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC"
                         ]

    it "is refused a word that is no tag, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "business.ledger"
        run <- hw home ["exportjournal", file, "--tag", "business"] []
        run `shouldSatisfy` printed "There is no tag business. hw tags lists the tags."
        doesFileExist file `shouldReturn` False

{- The journal hw keeps -}

-- | The journal hw keeps for ledger next to the database of a home
keptJournalOf :: FilePath -> FilePath
keptJournalOf home = home </> ".hw" </> "portfolios.ledger"

-- | Turn on the journal hw keeps, in the configuration file of a home, as
-- a user who edits the file does
keepJournalIn :: FilePath -> IO ()
keepJournalIn home = setConfigKey home "journal" (Toml.Bool True)

-- | The journal hw keeps next to the database when the key journal of
-- the configuration is on, and writes again after each command that
-- changes it
keptJournalSpec :: Spec
keptJournalSpec =
  describe "The journal hw keeps next to the database" $ do
    let linesOf file = Text.lines . decodeUtf8 <$> BS.readFile file
        -- The lines of the postings: the indented lines that start with
        -- the name of an account
        postingsOf file = filter (\line -> any (`Text.isPrefixOf` line) ["    Assets:", "    Income:", "    Expenses:"]) <$> linesOf file
        -- The first line of each entry of a transaction, without its
        -- date, its state and its code, which take 24 characters, as in
        -- "2023-11-14 * (a16ab47f) "
        entryNamesOf file = do
          journal <- linesOf file
          return [Text.drop 24 line | line <- journal, Text.isPrefixOf "20" line, not (Text.isSuffixOf "Balances of hw" line)]

    it "is not written unless the configuration asks for it" $
      withChain paidChain $ \home _ -> do
        synced home
        doesFileExist (keptJournalOf home) `shouldReturn` False

    it "is turned on by setconfig --journal, which writes the key and says where the journal is kept" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hw home ["setconfig", "--journal"] []
        runOut run
          `shouldBe` Text.unlines
            [ "journal: true",
              "Written to " <> Text.pack (configOf home),
              "hw now keeps a journal for ledger at " <> Text.pack (keptJournalOf home)
            ]
        configKeyOf home "journal" `shouldReturn` Just (Toml.Bool True)

    -- The payment of 50000 was synced before the journal was turned on
    it "is written at once by setconfig --journal, with the transactions the wallet has" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["setconfig", "--journal"] []
        postingsOf (keptJournalOf home)
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00050000 BTC"
                         ]

    it "holds what exportjournal writes, byte for byte" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["setconfig", "--journal"] []
        let file = home </> "hw.ledger"
        _ <- answer home ["exportjournal", file] []
        keptBytes <- BS.readFile (keptJournalOf home)
        exported <- BS.readFile file
        keptBytes `shouldBe` exported

    it "is answered in --json by where the journal is kept" $
      withHome $ \home -> do
        newTestPortfolio home
        hwJson home ["setconfig", "--journal"] []
          `shouldReturn` ResponseSetConfig [("journal", Toml.Bool True)] (configOf home) (Just (JournalSwitch True (keptJournalOf home)))

    -- The journal is on before the wallet syncs the payment of 50000
    it "is written after a sync, with the transactions the sync found" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        postingsOf (keptJournalOf home)
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00050000 BTC"
                         ]

    it "is written again after label, with the new label of a transaction as the name of its entry" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        _ <- answer home ["label", txidArg payment, "Salary of November"] []
        entryNamesOf (keptJournalOf home) `shouldReturn` ["Salary of November"]

    -- The payment was received at 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj,
    -- and has no label of its own
    it "is written again after label, with the new label of an address as the name of the payment received there" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        _ <- answer home ["label", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Invoice 42"] []
        entryNamesOf (keptJournalOf home) `shouldReturn` ["Invoice 42"]

    it "is written again after tag, with the new tag of a transaction on its entry" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        _ <- answer home ["tag", txidArg payment, "salary"] []
        filter (Text.isInfixOf ":salary:") <$> linesOf (keptJournalOf home) `shouldReturn` ["    ; :salary:"]

    it "is written again after renametag, with the new name of the tag of a transaction on its entry" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        _ <- answer home ["tag", txidArg payment, "salary"] []
        _ <- answer home ["renametag", "salary", "wages"] []
        filter (Text.isPrefixOf "    ; :") <$> linesOf (keptJournalOf home) `shouldReturn` ["    ; :wages:"]

    -- The wallet pays 20000 to 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ, and
    -- the sync finds the payment in the mempool. The address then
    -- becomes a contact. The payment the wallet received came from
    -- another address.
    it "is written again after newcontact, with the label of the contact as the name of the payment to it" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        _ <- answer home ["send", fixedTo (otherAddr 1) "0.0002", "--fee-rate", "10"] seedOnce
        _ <- answer home ["sync"] []
        _ <- answer home ["newcontact", textOf (otherAddr 1), "Landlord"] []
        entryNamesOf (keptJournalOf home) `shouldReturn` ["Payment received", "Landlord"]

    -- The payment the wallet sent is in preparation until a sync finds
    -- it on the chain: the journal still holds the payment received alone
    it "does not hold a payment the wallet sent before the sync that finds it on the chain" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        _ <- answer home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] seedOnce
        entryNamesOf (keptJournalOf home) `shouldReturn` ["Payment received"]

    -- The wallet has a coin of 50000 on bch and nothing on btc
    it "loses the entries of a network once setconfig hides that network" $
      withChain (confirmedChain cashCoinTx) $ \home _ -> do
        setShownNetworks home ["btc", "bch"]
        keepJournalIn home
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        _ <- answer home ["sync"] []
        earlier <- entryNamesOf (keptJournalOf home)
        _ <- answer home ["setconfig", "--host", "bch=none"] []
        later <- entryNamesOf (keptJournalOf home)
        (earlier, later) `shouldBe` (["Payment received"], [])

    -- The second sync finds nothing new. A file written again would be a
    -- new file, with another number in the file system.
    it "is left as it is by a command that did not change it" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        earlier <- getFileStatus (keptJournalOf home)
        _ <- answer home ["sync"] []
        later <- getFileStatus (keptJournalOf home)
        (fileID later, modificationTimeHiRes later) `shouldBe` (fileID earlier, modificationTimeHiRes earlier)

    -- The payment of 50000 was synced before the key was set in the file
    -- by hand. portfolios changes nothing of the wallet.
    it "is written by the next command, whatever the command, once the key is set by hand in the configuration file" $
      withChain paidChain $ \home _ -> do
        synced home
        keepJournalIn home
        _ <- answer home ["portfolios"] []
        postingsOf (keptJournalOf home)
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00050000 BTC"
                         ]

    -- The block that portfolio1 reached is stale, so exportjournal asks for
    -- a sync first. The journal hw keeps has nobody to ask. portfolio0
    -- received the payment a16ab47f and paid portfolio1.
    it "is written again after label while exportjournal is refused until a sync" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        keepJournalIn home
        syncedTwoPortfolios home
        portfolio1Stale home
        run <- hw home ["exportjournal", home </> "hw.ledger"] []
        runExit run `shouldBe` ExitFailure 1
        _ <- answer home ["label", txidArg payment, "Salary of November"] []
        entryNamesOf (keptJournalOf home) `shouldReturn` ["Salary of November", "Transfer between portfolios"]

    it "is written by the next command when it is missing, while exportjournal is refused until a sync" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        run <- hw home ["exportjournal", home </> "hw.ledger"] []
        runExit run `shouldBe` ExitFailure 1
        keepJournalIn home
        _ <- answer home ["portfolios"] []
        entryNamesOf (keptJournalOf home) `shouldReturn` ["Payment received", "Transfer between portfolios"]

    it "is written at once by setconfig --journal, while exportjournal is refused until a sync" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        run <- hw home ["exportjournal", home </> "hw.ledger"] []
        runExit run `shouldBe` ExitFailure 1
        _ <- answer home ["setconfig", "--journal"] []
        entryNamesOf (keptJournalOf home) `shouldReturn` ["Payment received", "Transfer between portfolios"]

    -- A listing answers beside a command that holds the database, a sync
    -- for instance, and the journal is written under the lock of the
    -- commands: the listing does not wait for it
    it "is not written by a listing while another command holds the database, and the listing says nothing of it" $
      withChain paidChain $ \home _ -> do
        synced home
        keepJournalIn home
        run <- whileHeld (databaseOf home) (return ()) (hw home ["txs", "--json"] [])
        written <- doesFileExist (keptJournalOf home)
        (runExit run, runErr run, written) `shouldBe` (ExitSuccess, "", False)

    -- A command that waits for the database waits three seconds for it
    it "does not make a listing wait while another command holds the database" $
      withChain paidChain $ \home _ -> do
        synced home
        keepJournalIn home
        (_, seconds) <- whileHeld (databaseOf home) (return ()) (secondsOf (hw home ["txs", "--json"] []))
        seconds `shouldSatisfy` (< 3)

    -- The payment of 50000 has the tag salary, and the journal holds it
    -- as coming from Income:Unknown. The table journal-accounts is then
    -- written in the configuration file by hand. portfolios changes
    -- nothing of the wallet.
    it "is written again by the next command, whatever the command, once the configuration file gives a tag an account" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        _ <- answer home ["tag", txidArg payment, "salary"] []
        setJournalAccounts home [("salary", "Income:Salary")]
        _ <- answer home ["portfolios"] []
        postingsOf (keptJournalOf home)
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Salary                 -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00050000 BTC"
                         ]

    -- The line of the tag is removed from the configuration file by hand
    it "is written again by the next command once the configuration file no longer gives a tag its account" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        setJournalAccounts home [("salary", "Income:Salary")]
        synced home
        _ <- answer home ["tag", txidArg payment, "salary"] []
        setJournalAccounts home []
        _ <- answer home ["portfolios"] []
        postingsOf (keptJournalOf home)
          `shouldReturn` [ "    Assets:hw:wallet0:portfolio0   0.00050000 BTC",
                           "    Income:Unknown                -0.00050000 BTC",
                           "    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00050000 BTC"
                         ]

    -- The journal was written for the table the configuration file has.
    -- A file written again would be a new file, with another number in
    -- the file system.
    it "is left as it is by a command that changes nothing, when the configuration file gives the tags the accounts it was written for" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        setJournalAccounts home [("salary", "Income:Salary")]
        synced home
        earlier <- getFileStatus (keptJournalOf home)
        _ <- answer home ["portfolios"] []
        later <- getFileStatus (keptJournalOf home)
        (fileID later, modificationTimeHiRes later) `shouldBe` (fileID earlier, modificationTimeHiRes earlier)

    -- The wallet pays 20000 to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, a
    -- contact, at 10 satoshis a byte for 226 bytes: 2260 of fee. The
    -- contact then gets the tag rent.
    it "is written again after tag, with a payment to a contact filed under the account of the new tag of the contact" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        setJournalAccounts home [("rent", "Expenses:Housing:Rent")]
        synced home
        _ <- answer home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] seedOnce
        _ <- answer home ["sync"] []
        _ <- answer home ["newcontact", textOf (otherAddr 0), "Landlord"] []
        _ <- answer home ["tag", textOf (otherAddr 0), "rent"] []
        filter (Text.isInfixOf "0.00020000 BTC") <$> postingsOf (keptJournalOf home)
          `shouldReturn` ["    Expenses:Housing:Rent          0.00020000 BTC"]

    -- A journal that includes the file does not read while it is missing
    it "is written again by the next command when its file was deleted, even a listing on the screen" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        removeFile (keptJournalOf home)
        _ <- hw home ["txs"] []
        entryNamesOf (keptJournalOf home) `shouldReturn` ["Payment received"]

    it "is not written by a command when the key is off, though the file is missing" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["portfolios"] []
        doesFileExist (keptJournalOf home) `shouldReturn` False

    it "holds its first comment alone in a database without a wallet, so that a journal that includes it still reads" $
      withHome $ \home -> do
        _ <- answer home ["setconfig", "--journal"] []
        linesOf (keptJournalOf home)
          `shouldReturn` [ "; The transactions of every portfolio of hw on the chain, as a journal for ledger.",
                           "; hw writes this file whole each time. Do not edit it: your changes would be lost."
                         ]

    it "can be read and written by its owner alone" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["setconfig", "--journal"] []
        (.&. 0o777) . fileMode <$> getFileStatus (keptJournalOf home) `shouldReturn` 0o600

    it "is removed by setconfig --no-journal, which says so" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        run <- hw home ["setconfig", "--no-journal"] []
        runOut run
          `shouldBe` Text.unlines
            [ "journal: false",
              "Written to " <> Text.pack (configOf home),
              "hw no longer keeps a journal, and removes " <> Text.pack (keptJournalOf home)
            ]
        doesFileExist (keptJournalOf home) `shouldReturn` False

    -- hw keeps no journal in this home, so none goes
    it "is not said to go by setconfig --no-journal when hw kept none" $
      withHome $ \home -> do
        run <- hw home ["setconfig", "--no-journal"] []
        runOut run `shouldBe` "journal: false\nWritten to " <> Text.pack (configOf home) <> "\n"

    it "is no longer written once setconfig --no-journal turned it off" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        synced home
        _ <- answer home ["setconfig", "--no-journal"] []
        _ <- answer home ["label", txidArg payment, "Salary of November"] []
        doesFileExist (keptJournalOf home) `shouldReturn` False

    -- A directory stands where the journal goes, so the file cannot take
    -- its place. It is there before the first command, which would
    -- otherwise write the missing journal. The sync itself worked.
    it "leaves a command that worked as it is when the journal cannot be written, and says on stderr that the journal is behind" $
      withChain paidChain $ \home _ -> do
        keepJournalIn home
        createDirectory (keptJournalOf home)
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hw home ["sync"] []
        (runExit run, Text.isPrefixOf ("The journal " <> Text.pack (keptJournalOf home) <> " was not brought up to date. ") (unwrapped (runErr run)))
          `shouldBe` (ExitSuccess, True)
        unwrapped (runErr run) `shouldSatisfy` Text.isSuffixOf ". The command itself is done. To write the journal now, run: hw setconfig --journal"

    it "is shown by showconfig --journal, as on or off" $
      withHome $ \home -> do
        newTestPortfolio home
        earlier <- hwJson home ["showconfig", "--journal"] []
        _ <- answer home ["setconfig", "--journal"] []
        later <- hwJson home ["showconfig", "--journal"] []
        (earlier, later)
          `shouldBe` ( ResponseShowConfig [("journal", Toml.Bool False)] (configOf home) ActiveNotAsked,
                       ResponseShowConfig [("journal", Toml.Bool True)] (configOf home) ActiveNotAsked
                     )

{- The balance statement of report -}

-- | The balance statement report writes as a PDF file
reportSpec :: Spec
reportSpec =
  describe "The balance statement of report" $ do
    let textsOf file = pdfTexts <$> BS.readFile file
        -- The first row of the summary, that of Bitcoin: the four texts
        -- after the titles of the columns, of which Balance is the last
        bitcoinRow file = take 4 . drop 1 . dropWhile (/= "BALANCE") <$> textsOf file

    it "is written to the file report names, as a PDF file, and hw says where" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances"] []
        runOut run `shouldBe` "Written to " <> Text.pack file <> "\n"
        BS.take 8 <$> BS.readFile file `shouldReturn` "%PDF-1.4"

    -- The payment of 50000 is in block 800000, with a best block at
    -- 800002, so it is confirmed: 0.00050000 btc at one address
    it "sums up what the wallet holds of Bitcoin: how many addresses hold coins, and the balance" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances"] []
        bitcoinRow file `shouldReturn` ["Bitcoin", "BTC", "1", "0.00050000"]

    it "gives the address that holds the coins, with its path and its balance" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "bip44/0/0", "0.00050000"]

    -- The store dates the payment at 22:13:20 UTC on 14 Nov 2023, which
    -- is 23:13:20 on the same day in Central Europe
    it "counts a payment of the day --date names, and is dated that day" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", file, "--balances", "--date", "2023-11-14"] []
        row <- bitcoinRow file
        texts <- textsOf file
        (row, "As of 14 November 2023" `elem` texts) `shouldBe` (["Bitcoin", "BTC", "1", "0.00050000"], True)

    it "leaves out a payment that came after the day --date names" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", file, "--balances", "--date", "2023-11-13"] []
        bitcoinRow file `shouldReturn` ["Bitcoin", "BTC", "0", "0.00000000"]

    -- 22:13:20 UTC on the 14th is 00:13:20 on the 15th on a clock two
    -- hours ahead of UTC
    it "reads the day of a payment on the clock of the computer" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", "EET-2")] home ["report", file, "--balances", "--date", "2023-11-14"] []
        bitcoinRow file `shouldReturn` ["Bitcoin", "BTC", "0", "0.00000000"]

    it "leaves out an unconfirmed payment, and says in a note what it would add" $
      withChain (Chain 800002 [(payment, Nothing)]) $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances"] []
        row <- bitcoinRow file
        texts <- textsOf file
        (row, "On Bitcoin, 1 unconfirmed transaction was left out, which would change the balance by +0.00050000 BTC." `Text.isInfixOf` Text.unwords texts)
          `shouldBe` (["Bitcoin", "BTC", "0", "0.00000000"], True)

    -- 50000 at portfolio0 and 30000 at portfolio1 are 80000 in all
    it "holds every portfolio, whichever is active, and their total" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["portfolio0", "1", "0.00050000", "portfolio1", "1", "0.00030000", "Total Bitcoin", "2", "0.00080000"]

    -- portfolio1 holds 30000, and portfolio0 its 50000
    it "holds the one portfolio --portfolio names, of the wallet of the active portfolio, and says so" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances", "--portfolio", "1"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Wallets", "portfolio1 only"]
        texts `shouldSatisfy` isInfixOf ["portfolio1", "1", "0.00030000", "Total Bitcoin", "1", "0.00030000"]

    it "holds every portfolio of the wallet --wallet names, which is everything in a database of one wallet" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances", "--wallet", "0"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Wallets", "1 wallet, 2 portfolios"]
        texts `shouldSatisfy` isInfixOf ["Total Bitcoin", "2", "0.00080000"]

    it "is refused a wallet the database does not have, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances", "--wallet", "5"] []
        run `shouldSatisfy` printedSentence "There is no wallet5: portfolios lists the wallets"
        doesFileExist file `shouldReturn` False

    it "is refused a portfolio its wallet does not have, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances", "--portfolio", "7"] []
        run `shouldSatisfy` printedSentence "wallet0 has no portfolio7: portfolios lists the portfolios"
        doesFileExist file `shouldReturn` False

    it "names the holder --holder gives" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances", "--holder", "Jane Doe"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Holder", "Jane Doe"]

    it "says that the holder prepared it, and that the wallets are in self-custody" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Prepared by", "The holder, from public blockchain data. Not audited."]
        texts `shouldSatisfy` isInfixOf ["Custody", "Self-custody: the holder keeps the keys. No exchange or online wallet."]

    -- Central Europe is an hour ahead of UTC in November and two hours
    -- ahead in June
    it "states the midnight that ends its day with the zone of the clock that night" $
      withChain paidChain $ \home _ -> do
        synced home
        let winter = home </> "winter.pdf"
            summer = home </> "summer.pdf"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", winter, "--balances", "--date", "2023-11-14"] []
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", summer, "--balances", "--date", "2023-06-30"] []
        winterTexts <- textsOf winter
        summerTexts <- textsOf summer
        winterTexts `shouldSatisfy` isInfixOf ["Statement date", "14 November 2023, 24:00 (UTC+01:00)"]
        summerTexts `shouldSatisfy` isInfixOf ["Statement date", "30 June 2023, 24:00 (UTC+02:00)"]

    -- The reference is the first eight digits of the SHA-256 hash of the
    -- lines "end of 2023-11-14", "holder " and "btc 0 0
    -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj 50000", worked out with
    -- sha256sum
    it "has a reference that follows from its date and its balances, at the foot of each page" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", file, "--balances", "--date", "2023-11-14"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Reference", "99EF-0FD3"]
        texts `shouldSatisfy` elem "Digital Asset Balance Statement \183 As of 14 November 2023 \183 Ref. 99EF-0FD3"

    -- 50000 satoshis are 0.0005 bitcoins: 0.0005 x 87500 = 43.75
    it "states the value of what the wallet holds at the price --price gives, and the total" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances", "--price", "btc=87500", "--currency", "CHF", "--price-source", "Rate list of the tax office"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Bitcoin", "BTC", "1", "0.00050000", "87,500.00", "43.75"]
        texts `shouldSatisfy` isInfixOf ["Total value", "43.75"]
        texts `shouldSatisfy` elem "Source of the prices: Rate list of the tax office"

    it "is refused a price without a currency, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances", "--price", "btc=87500"] []
        run `shouldSatisfy` printedSentence "Give the currency of the prices with --currency, such as --currency CHF"
        doesFileExist file `shouldReturn` False

    it "is refused a currency without a price, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances", "--currency", "CHF"] []
        run `shouldSatisfy` printedSentence "--currency goes with --price: give the price of a coin of each network, such as --price btc=87500"
        doesFileExist file `shouldReturn` False

    it "is refused when the wallet holds coins on a network that has no price, and writes no file" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances", "--price", "bch=400", "--currency", "CHF"] []
        run `shouldSatisfy` printedSentence "The wallets hold coins on btc, which has no price: give one with --price btc=PRICE, or the total value would leave them out"
        doesFileExist file `shouldReturn` False

    -- The 50000 are at 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, which has the
    -- tag kyc
    it "counts the addresses that have the tag of --tag" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", textOf (externalAddr 0), "kyc"] []
        let file = home </> "kyc.pdf"
        _ <- answer home ["report", file, "--balances", "--tag", "kyc"] []
        bitcoinRow file `shouldReturn` ["Bitcoin", "BTC", "1", "0.00050000"]

    it "says with --tag which addresses it lists" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", textOf (externalAddr 0), "kyc"] []
        let file = home </> "kyc.pdf"
        _ <- answer home ["report", file, "--balances", "--tag", "kyc"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Addresses", "Only those tagged kyc"]

    -- On the spent chain the 50000 were spent, and the wallet holds 9000
    -- of change at 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn. The tag kyc is on
    -- the address that was spent from, which holds nothing.
    it "leaves out with --tag what the addresses without the tag hold" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", textOf (externalAddr 0), "kyc"] []
        let file = home </> "kyc.pdf"
        _ <- answer home ["report", file, "--balances", "--tag", "kyc"] []
        bitcoinRow file `shouldReturn` ["Bitcoin", "BTC", "0", "0.00000000"]

    -- The same wallet: the change address has no tag, and holds 9000
    it "counts the addresses that have no tag with --untagged, and says so" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", textOf (externalAddr 0), "kyc"] []
        let file = home </> "unsorted.pdf"
        _ <- answer home ["report", file, "--balances", "--untagged"] []
        texts <- textsOf file
        row <- bitcoinRow file
        (row, isInfixOf ["Addresses", "Only those without a tag"] texts) `shouldBe` (["Bitcoin", "BTC", "1", "0.00009000"], True)

    -- 50000 satoshis are 0.0005 bitcoins: 0.0005 x 87500 = 43.75
    it "values with --price what the addresses of --tag hold" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", textOf (externalAddr 0), "kyc"] []
        let file = home </> "kyc.pdf"
        _ <- answer home ["report", file, "--balances", "--tag", "kyc", "--price", "btc=87500", "--currency", "CHF"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Total value", "43.75"]

    it "is refused a word of --tag that is no tag, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "kyc.pdf"
        run <- hw home ["report", file, "--balances", "--tag", "kyc"] []
        run `shouldSatisfy` printed "There is no tag kyc. hw tags lists the tags."
        doesFileExist file `shouldReturn` False

    it "is refused --address-tag, which is about transactions: --tag is about its addresses" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "kyc.pdf"
        run <- hw home ["report", file, "--balances", "--address-tag", "kyc"] []
        run `shouldSatisfy` printedSentence "--address-tag goes with --transactions: it keeps an account statement to the transactions at the addresses of a tag. --tag keeps a balance statement to the addresses that have a tag"
        doesFileExist file `shouldReturn` False

    -- The payment is in the block 800000, and the sync reached 800002:
    -- hw asks the server for the hash of the block 800000. A hash is 64
    -- hexadecimal digits, after the word Hash and a space: 69 characters.
    it "names the last block it counts by the hash the server gives" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", file, "--balances"] []
        texts <- textsOf file
        [(Text.take 5 below, Text.length below, Text.all isHexDigit (Text.drop 5 below)) | (block, below) <- zip texts (drop 1 texts), block == "Block 800000, dated 14 November 2023, 23:13"]
          `shouldBe` [("Hash ", 69, True)]

    -- Nothing listens on the port 1
    it "is written without that hash when the server does not answer, and says so" $
      withChain paidChain $ \home _ -> do
        synced home
        setConfigKey home "host-btc" (Toml.Text "http://127.0.0.1:1")
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", file, "--balances"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Block 800000, dated 14 November 2023, 23:13", "Hash not available: the server did not give it"]

    -- The key host-btc names the store of bch after the sync. That store
    -- has a block 800000 too, which is not the one of the statement.
    it "is written without that hash when the server is the store of another network" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- misnameStore home "btc" "bch"
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", file, "--balances"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Block 800000, dated 14 November 2023, 23:13", "Hash not available: the server did not give it"]

    it "is refused for a day that is not over, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances", "--date", "2999-12-31"] []
        run `shouldSatisfy` printedSentence "The day of --date must be over, and today is"
        doesFileExist file `shouldReturn` False

    -- The best block of the chain was mined forty days ago, and the day
    -- asked for ended ten days ago: the wallet knows nothing of the
    -- thirty days between
    it "is refused for a day the last sync does not reach, and writes no file" $
      withChainMinedAgo [] (40 * 86400) paidChain $ \home _ -> do
        synced home
        tenDaysAgo <- showGregorian . addDays (-10) . utctDay <$> getCurrentTime
        let file = home </> "balances.pdf"
        run <- hwWithEnv [("TZ", "UTC")] home ["report", file, "--balances", "--date", tenDaysAgo] []
        run `shouldSatisfy` printedSentence "The last sync of portfolio0 on btc reached a block dated"
        run `shouldSatisfy` printedSentence "it could miss transactions. Run hw sync first"
        doesFileExist file `shouldReturn` False

    -- The sync that followed a payment of portfolio0 left portfolio1 at
    -- the block 800002, which is dated 20 Nov 2023 at 12:00 UTC here.
    -- portfolio0 synced minutes ago, up to the block 800003.
    it "is refused for a day one portfolio was last synced on, though the other synced after it, names that portfolio, and writes no file" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        portfolio1SyncInNovember home
        let file = home </> "balances.pdf"
        run <- hwWithEnv [("TZ", "UTC0")] home ["report", file, "--balances", "--date", "2023-11-20"] []
        run `shouldSatisfy` printedSentence "The last sync of portfolio1 on btc reached a block dated 20 November 2023, and the statement is for the end of 20 November 2023: it could miss transactions. Run hw sync first"
        doesFileExist file `shouldReturn` False

    -- portfolio0 received 50000, then paid 40000 to portfolio1 with a fee
    -- of 1000: 50000 - 41000 = 9000 on 20 Nov 2023. Its payment of 5000
    -- is in no block.
    it "is made for that day with --portfolio, for the portfolio that synced after it" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        portfolio1SyncInNovember home
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", "UTC0")] home ["report", file, "--balances", "--date", "2023-11-20", "--portfolio", "0"] []
        bitcoinRow file `shouldReturn` ["Bitcoin", "BTC", "1", "0.00009000"]

    -- Both last syncs are dated 2 Jan 2024 at 12:00 UTC here: that of
    -- portfolio0 reached the block 800003, the best block of btc, and
    -- that of portfolio1 the block 800002
    it "is made for now when a portfolio is behind another, and names the lower of the blocks their last syncs reached" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        lastSyncInJanuary home
        let file = home </> "balances.pdf"
        _ <- hwWithEnv [("TZ", "UTC0")] home ["report", file, "--balances"] []
        texts <- textsOf file
        take 1 (filter ("Bitcoin: " `Text.isPrefixOf`) texts) `shouldBe` ["Bitcoin: synchronised to block 800002, dated 2 January 2024, 12:00"]

    -- The last sync of portfolio0 reached the block 800003. That of
    -- portfolio1 stopped at the block 800000 here, and the payment of
    -- portfolio0 to portfolio1 is in the block 800001.
    it "is refused for now when it counts a transaction of a block above the block the last sync of a portfolio stopped at, names that portfolio and both blocks, and writes no file" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        portfolio1StoppedAt800000 home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances"] []
        run `shouldSatisfy` printedSentence "The last sync of portfolio1 on btc stopped at block 800000, and the statement counts a transaction of block 800001: it could miss transactions. Run hw sync first"
        doesFileExist file `shouldReturn` False

    -- One sync brought portfolio0 and portfolio1 to the block 800002. The
    -- block of portfolio1 is stale here, as a later sync of portfolio0
    -- alone leaves it after the chain replaced that block.
    it "is refused when the last sync of a portfolio reached a block that the chain replaced since, names that portfolio and the height of the block, and writes no file" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances"] []
        run `shouldSatisfy` printedSentence "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the statement would count blocks that the chain may have replaced. Run hw sync first"
        doesFileExist file `shouldReturn` False

    -- The account statement is refused as the balance statement
    it "is refused in the same words when it is an account statement, and writes no file" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        let file = home </> "transactions.pdf"
        run <- hw home ["report", file, "--transactions"] []
        run `shouldSatisfy` printedSentence "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the statement would count blocks that the chain may have replaced. Run hw sync first"
        doesFileExist file `shouldReturn` False

    -- The store still has the block 800002 that portfolio1 reached: the
    -- sync of portfolio0 says that it is in the chain again
    it "is made again after the sync that the refusal asks for" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        _ <- answer home ["sync"] []
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances"] []
        run.runExit `shouldBe` ExitSuccess
        doesFileExist file `shouldReturn` True

    -- portfolio0 synced. portfolio1 was created after that sync, and has
    -- a receiving address on btc.
    it "is refused when a portfolio has an address on a network and never synced there, beside a portfolio that did, and writes no file" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        synced home
        portfolio1WithAddress home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances"] []
        run `shouldSatisfy` printedSentence "The addresses of portfolio1 on btc were never synced: the statement could miss their transactions. Run hw sync first"
        doesFileExist file `shouldReturn` False

    -- portfolio1 has no address on any network: it holds nothing
    it "is made when the portfolio that never synced has no address, with a balance of zero for it" $
      withChain paidChain $ \home _ -> do
        synced home
        newTestPortfolio home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["portfolio0", "1", "0.00050000", "portfolio1", "0", "0.00000000", "Total Bitcoin", "1", "0.00050000"]

    -- No portfolio ever synced, as on an offline computer
    it "is made when no portfolio ever synced, though each has an address, and says that the network is not synchronised" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        portfolio1WithAddress home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances"] []
        texts <- textsOf file
        take 1 (filter ("Bitcoin: " `Text.isPrefixOf`) texts) `shouldBe` ["Bitcoin: not synchronised"]

    it "is refused a file that exists, and the file is kept" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        writeFile file "kept\n"
        run <- hw home ["report", file, "--balances"] []
        run `shouldSatisfy` printed (alreadyExists file)
        readFile file `shouldReturn` "kept\n"

    it "is refused in a database without wallets, and writes no file" $
      withHome $ \home -> do
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances"] []
        run `shouldSatisfy` printed "There is no wallet yet: newportfolio makes one, and recover or importwallet bring one back"
        doesFileExist file `shouldReturn` False

    it "can be read and written by its owner alone" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        _ <- answer home ["report", file, "--balances"] []
        (.&. 0o777) . fileMode <$> getFileStatus file `shouldReturn` 0o600

    it "is answered in --json by the file written" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        hwJson home ["report", file, "--balances"] [] `shouldReturn` ResponseFile file

{- The account statement of report -}

-- | The account statement report writes as a PDF file. The payment of
-- 50000 of the chain is in block 800000, which the store dates at
-- 22:13:20 UTC on 14 Nov 2023: 23:13:20 on the same day in Central
-- Europe.
accountReportSpec :: Spec
accountReportSpec =
  describe "The account statement of report" $ do
    let textsOf file = pdfTexts <$> BS.readFile file
        -- The statement of a period, made on a clock of Central Europe
        statementOf home file period = hwWithEnv [("TZ", centralEurope)] home (["report", file, "--transactions"] <> period) []

    it "is written to the file report names, as a PDF file, and hw says where" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "statement.pdf"
        run <- hw home ["report", file, "--transactions"] []
        runOut run `shouldBe` "Written to " <> Text.pack file <> "\n"
        BS.take 8 <$> BS.readFile file `shouldReturn` "%PDF-1.4"

    it "is titled with the period --from and --to give" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Digital Asset Account Statement", "1 November 2023 to 30 November 2023"]

    -- Nothing before November, then 0.00050000 received and nothing
    -- sent
    it "lists a payment of the period between an opening balance and a closing balance" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["1 Nov 2023", "Opening balance", "0.00000000", "14 Nov 2023", "Payment received"]
        texts `shouldSatisfy` isInfixOf ["30 Nov 2023", "Closing balance", "0.00050000", "0.00000000", "0.00050000"]

    it "counts a payment that came before the period in the opening balance, and does not list it" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-15", "--to", "2023-11-30"]
        texts <- textsOf file
        (isInfixOf ["15 Nov 2023", "Opening balance", "0.00050000"] texts, "Payment received" `elem` texts) `shouldBe` (True, False)

    it "leaves out a payment that came after the period" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-13"]
        texts <- textsOf file
        (isInfixOf ["Bitcoin (BTC)", "0 transactions", "0.00000000", "0.00000000", "0.00000000", "0.00000000"] texts, "Payment received" `elem` texts) `shouldBe` (True, False)

    -- The month that is running holds no payment of 2023
    it "is for the month that is running without --from and --to, so an old payment is in its opening balance" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- statementOf home file []
        texts <- textsOf file
        (isInfixOf ["Opening balance", "0.00050000"] texts, "Payment received" `elem` texts) `shouldBe` (True, False)

    it "is for the month of the day --to gives, from its first day, without --from" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--to", "2023-11-30"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Statement period", "From 1 November 2023, 00:00 (UTC+01:00)", "To 30 November 2023, 24:00 (UTC+01:00)"]

    it "runs up to now without --to, and lists a payment made since the day --from gives" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Statement period", "From 1 November 2023, 00:00 (UTC+01:00)"]
        texts `shouldSatisfy` isInfixOf ["14 Nov 2023", "Payment received"]

    -- 22:13:20 UTC on the 14th is 00:13:20 on the 15th on a clock two
    -- hours ahead of UTC
    it "reads the day of a payment on the clock of the computer" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- hwWithEnv [("TZ", "EET-2")] home ["report", file, "--transactions", "--from", "2023-11-01", "--to", "2023-11-30"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["15 Nov 2023", "Payment received"]

    -- 50000 received at portfolio0 and 30000 at portfolio1 are 80000 in
    -- all
    it "holds the account of every portfolio, whichever is active, and their totals" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Total Bitcoin", "0.00000000", "0.00080000", "0.00000000", "0.00080000"]
        texts `shouldSatisfy` isInfixOf ["30 Nov 2023", "Closing balance", "0.00050000", "0.00000000", "0.00050000"]
        texts `shouldSatisfy` isInfixOf ["30 Nov 2023", "Closing balance", "0.00030000", "0.00000000", "0.00030000"]

    -- portfolio0 receives 50000, then pays 40000 to portfolio1 with 1000
    -- of fee. The 40000 stayed in the wallet: 50000 came from others and
    -- 1000 went to others, so 0 + 50000 - 1000 = 49000.
    it "leaves a payment from one portfolio to another out of what an asset received and sent, and names the other portfolio on its lines" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Transfers between portfolios", "-0.00040000", "-0.00040000", "Total Bitcoin", "0.00000000", "0.00050000", "0.00001000", "0.00049000"]
        texts `shouldSatisfy` isInfixOf ["Transfer to portfolio1"]
        texts `shouldSatisfy` isInfixOf ["Transfer from portfolio0"]

    -- portfolio1 received 30000, and portfolio0 its 50000
    it "holds the account of the one portfolio --portfolio names, and says so" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30", "--portfolio", "1"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Wallets", "portfolio1 only"]
        texts `shouldSatisfy` isInfixOf ["Total Bitcoin", "0.00000000", "0.00030000", "0.00000000", "0.00030000"]

    -- portfolio1 is the active one, and a program names portfolio0, which
    -- received 50000
    it "holds the account of the one portfolio a program names with --in-wallet and --in-portfolio, and says so" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30", "--json", "--in-wallet", "bc560f95", "--in-portfolio", "0"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Wallets", "portfolio0 only"]
        texts `shouldSatisfy` isInfixOf ["Total Bitcoin", "0.00000000", "0.00050000", "0.00000000", "0.00050000"]

    it "names the holder --holder gives" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "statement.pdf"
        _ <- answer home ["report", file, "--transactions", "--holder", "Jane Doe"] []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Holder", "Jane Doe"]

    -- 0.0005 bitcoins at 87500 are 43.75
    it "states the value of the closing balance at the price --price gives" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "statement.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30", "--price", "btc=87500", "--currency", "CHF"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Bitcoin (BTC)", "0.00050000", "87,500.00", "43.75"]
        texts `shouldSatisfy` isInfixOf ["Total value", "43.75"]

    it "is refused a last day that is not over, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "statement.pdf"
        run <- hw home ["report", file, "--transactions", "--to", "2999-12-31"] []
        run `shouldSatisfy` printedSentence "The day of --to must be over, and today is"
        doesFileExist file `shouldReturn` False

    it "is refused a first day that is still to come, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "statement.pdf"
        run <- hw home ["report", file, "--transactions", "--from", "2999-01-01"] []
        run `shouldSatisfy` printedSentence "The day of --from is still to come, and today is"
        doesFileExist file `shouldReturn` False

    it "is refused a period that stops before it starts, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "statement.pdf"
        run <- hw home ["report", file, "--transactions", "--from", "2023-12-01", "--to", "2023-11-30"] []
        run `shouldSatisfy` printedSentence "The period starts on 1 December 2023 and stops on 30 November 2023: give a day of --from that is not after the day of --to"
        doesFileExist file `shouldReturn` False

    it "is refused --date, which is the day of a balance statement" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "statement.pdf"
        run <- hw home ["report", file, "--transactions", "--date", "2023-11-30"] []
        run `shouldSatisfy` printedSentence "--date goes with --balances: give the period of an account statement with --from and --to"
        doesFileExist file `shouldReturn` False

    it "keeps its period to itself: a balance statement is refused --from and --to" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances", "--from", "2023-11-01"] []
        run `shouldSatisfy` printedSentence "--from and --to go with --transactions: give the day of a balance statement with --date"
        doesFileExist file `shouldReturn` False

    -- The best block of the chain was mined forty days ago, and the
    -- period ended ten days ago: the wallet knows nothing of the thirty
    -- days between
    it "is refused a period the last sync does not reach, and writes no file" $
      withChainMinedAgo [] (40 * 86400) paidChain $ \home _ -> do
        synced home
        tenDaysAgo <- showGregorian . addDays (-10) . utctDay <$> getCurrentTime
        let file = home </> "statement.pdf"
        run <- hwWithEnv [("TZ", "UTC")] home ["report", file, "--transactions", "--from", "2023-11-01", "--to", tenDaysAgo] []
        run `shouldSatisfy` printedSentence "The last sync of portfolio0 on btc reached a block dated"
        run `shouldSatisfy` printedSentence "it could miss transactions. Run hw sync first"
        doesFileExist file `shouldReturn` False

    -- The sync that followed a payment of portfolio0 left portfolio1 at
    -- the block 800002, which is dated 20 Nov 2023 at 12:00 UTC here.
    -- portfolio0 synced minutes ago, up to the block 800003.
    it "is refused a period that ends on the day one portfolio was last synced on, though the other synced after it, and names that portfolio" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        portfolio1SyncInNovember home
        let file = home </> "statement.pdf"
        run <- hwWithEnv [("TZ", "UTC0")] home ["report", file, "--transactions", "--from", "2023-11-01", "--to", "2023-11-20"] []
        run `shouldSatisfy` printedSentence "The last sync of portfolio1 on btc reached a block dated 20 November 2023, and the statement is for the end of 20 November 2023: it could miss transactions. Run hw sync first"
        doesFileExist file `shouldReturn` False

    it "is answered in --json by the file written" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "statement.pdf"
        hwJson home ["report", file, "--transactions"] [] `shouldReturn` ResponseFile file

    -- On the spent chain the wallet received 50000 on 14 Nov 2023, then
    -- paid 40000 to another wallet, with 9000 of change and 1000 of fee:
    -- 41000 left the portfolio. The payment made alone has the tag
    -- business.
    it "is titled a transaction statement with --tag, and says which transactions it lists" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "business.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30", "--tag", "business"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Digital Asset Transaction Statement", "1 November 2023 to 30 November 2023"]
        texts `shouldSatisfy` isInfixOf ["Transactions", "Only those tagged business"]

    it "lists the transactions that have the tag of --tag, and no other" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "business.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30", "--tag", "business"]
        texts <- textsOf file
        (isInfixOf ["14 Nov 2023", "Payment sent"] texts, "Payment received" `elem` texts) `shouldBe` (True, False)

    -- Nothing received and 0.00041000 sent
    it "totals what its lines received and sent with --tag, and states no opening and no closing balance" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "business.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30", "--tag", "business"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Total", "0.00000000", "0.00041000"]
        ("Opening balance" `elem` texts, "Closing balance" `elem` texts) `shouldBe` (False, False)

    -- The payment made sends its change to 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn,
    -- which the payment received does not touch
    it "lists the transactions at an address that has the tag of --address-tag" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", textOf (internalAddr 0), "kyc"] []
        let file = home </> "kyc.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30", "--address-tag", "kyc"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Transactions", "Only those at addresses tagged kyc"]
        (isInfixOf ["14 Nov 2023", "Payment sent"] texts, "Payment received" `elem` texts) `shouldBe` (True, False)

    -- The payment made has a tag, so the payment received is the one
    -- left to sort
    it "lists the transactions left to sort with --untagged" $
      withChain spentChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", txidArg paymentSpent, "business"] []
        let file = home </> "unsorted.pdf"
        _ <- statementOf home file ["--from", "2023-11-01", "--to", "2023-11-30", "--untagged"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Transactions", "Only those without a tag or a tagged contact"]
        (isInfixOf ["14 Nov 2023", "Payment received"] texts, "Payment sent" `elem` texts) `shouldBe` (True, False)

    it "is refused a word that is no tag, and writes no file" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "business.pdf"
        run <- hw home ["report", file, "--transactions", "--tag", "business"] []
        run `shouldSatisfy` printed "There is no tag business. hw tags lists the tags."
        doesFileExist file `shouldReturn` False

    it "is refused prices with --tag: it states no closing balance for them to value" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "business.pdf"
        run <- hw home ["report", file, "--transactions", "--tag", "business", "--price", "btc=87500", "--currency", "CHF"] []
        run `shouldSatisfy` printedSentence "--price, --currency and --price-source go with a statement of every transaction: they value the closing balances, and a statement kept to some transactions with --tag, --address-tag or --untagged states none"
        doesFileExist file `shouldReturn` False

{- The payment confirmation of report -}

-- | The payment confirmation report writes as a PDF file. The payment
-- of 50000 to the wallet is in block 800000:
-- a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e.
-- On the spent chain, the wallet pays 40000 of it to another wallet in
-- block 800001, with 9000 of change and 1000 of fee. The store dates
-- both at 22:13:20 UTC on 14 Nov 2023: 23:13:20 on the same day in
-- Central Europe.
paymentReportSpec :: Spec
paymentReportSpec =
  describe "The payment confirmation of report" $ do
    let textsOf file = pdfTexts <$> BS.readFile file
        -- The confirmation of a transaction, made on a clock of Central
        -- Europe
        confirmationOf home file hash options = hwWithEnv [("TZ", centralEurope)] home (["report", file, "--payment", hash] <> options) []

    it "is written to the file report names, as a PDF file, and hw says where" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        run <- hw home ["report", file, "--payment", "a16ab47f"] []
        runOut run `shouldBe` "Written to " <> Text.pack file <> "\n"
        BS.take 8 <$> BS.readFile file `shouldReturn` "%PDF-1.4"

    it "of a payment the wallet received is a receipt, dated the day of the payment" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file "a16ab47f" []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Digital Asset Payment Receipt", "Payment of 14 November 2023"]

    it "of a payment received lists the address it was received at, with the amount, and their total" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file "a16ab47f" []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "0.00050000", "Total received", "0.00050000"]

    it "of a payment the wallet made is a confirmation" $
      withChain spentChain $ \home _ -> do
        synced home
        let file = home </> "confirmation.pdf"
        _ <- confirmationOf home file (txidArg paymentSpent) []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Digital Asset Payment Confirmation", "Payment of 14 November 2023"]

    it "of a payment made lists the address paid with the amount, and not the change" $
      withChain spentChain $ \home _ -> do
        synced home
        let file = home </> "confirmation.pdf"
        _ <- confirmationOf home file (txidArg paymentSpent) []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "0.00040000", "Total paid", "0.00040000"]
        texts `shouldNotSatisfy` elem "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"

    -- 40000 paid + 1000 of fee = 41000 left the wallet
    it "of a payment made states the fee, and what left the wallet in all" $
      withChain spentChain $ \home _ -> do
        synced home
        let file = home </> "confirmation.pdf"
        _ <- confirmationOf home file (txidArg paymentSpent) []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Network fee", "0.00001000 BTC, paid by the payer on top of the amount", "Total with fee", "0.00041000 BTC"]

    it "names the transaction by its txid, whole, when it was asked for by its short id" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file "a16ab47f" []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Transaction ID", "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e"]

    -- hw asks the server for the hash of the block 800000. A hash is 64
    -- hexadecimal digits, after the word Hash and a space: 69 characters.
    it "names the block of the payment by the hash the server gives" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file "a16ab47f" []
        texts <- textsOf file
        [(Text.take 5 next, Text.length next, Text.all isHexDigit (Text.drop 5 next)) | (block, next) <- zip texts (drop 1 texts), block == "Block 800000, dated 14 November 2023, 23:13"]
          `shouldBe` [("Hash ", 69, True)]

    -- The payment is in block 800000 and the best block is 800002: the
    -- blocks 800000, 800001 and 800002 are 3 confirmations
    it "states the confirmations of the payment, up to the block the last sync reached" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file "a16ab47f" []
        texts <- textsOf file
        [Text.take 57 next | (name, next) <- zip texts (drop 1 texts), name == "Confirmations"]
          `shouldBe` ["3 at the last synchronisation, which reached block 800002"]

    it "names the holder as the recipient of a payment received, the other side as its payer, and its purpose" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file "a16ab47f" ["--holder", "Jane Doe", "--counterparty", "ACME Ltd", "--purpose", "Invoice 42"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Payer", "ACME Ltd", "Recipient", "Jane Doe", "Purpose", "Invoice 42"]

    it "names the holder as the payer of a payment made, and the other side as its recipient" $
      withChain spentChain $ \home _ -> do
        synced home
        let file = home </> "confirmation.pdf"
        _ <- confirmationOf home file (txidArg paymentSpent) ["--holder", "Jane Doe", "--counterparty", "ACME Ltd"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Payer", "Jane Doe", "Recipient", "ACME Ltd"]

    -- 0.0005 bitcoins at 87500 are 43.75
    it "states the value of the amount at the price --price gives" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file "a16ab47f" ["--price", "btc=87500", "--currency", "CHF"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Amount received", "0.00050000 BTC", "43.75 CHF, at 87,500.00 CHF per BTC"]

    -- The payment of the chain pays 50000 to portfolio0 and 30000 to
    -- portfolio1: 80000 in all
    it "lists the addresses of every portfolio the payment paid, the one paid the most first, whichever is active" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file (txidArg twoPortfoliosTx) []
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "0.00050000", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "0.00030000", "Total received", "0.00080000"]

    it "lists the one address --address names, and says what the other payments add up to" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file (txidArg twoPortfoliosTx) ["--address", "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "0.00030000", "Total received", "0.00030000"]
        texts `shouldSatisfy` isInfixOf ["Other payments", "0.00050000 BTC to other addresses of the recipient, which this receipt leaves out"]

    it "is of the side of the one portfolio --portfolio names: it lists what that portfolio received" $
      withChain (confirmedChain twoPortfoliosTx) $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "receipt.pdf"
        _ <- confirmationOf home file (txidArg twoPortfoliosTx) ["--portfolio", "1"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Amount received", "0.00030000 BTC"]
        texts `shouldNotSatisfy` elem "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"

    it "is refused a payment from one portfolio to another, which pays nobody else, and says how to confirm it" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "transfer.pdf"
        run <- confirmationOf home file (txidArg paymentToPortfolio1) []
        run `shouldSatisfy` printedSentence "pays no one outside the wallet: it moves coins between its own addresses. To confirm it as a payment between portfolio0 of wallet0 and portfolio1 of wallet0, name the one that paid, or the one that was paid, with --wallet and --portfolio"
        doesFileExist file `shouldReturn` False

    it "confirms a payment from one portfolio to another as sent, with --portfolio and the one that paid" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "transfer.pdf"
        _ <- confirmationOf home file (txidArg paymentToPortfolio1) ["--portfolio", "0"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Digital Asset Payment Confirmation", "Payment of 14 November 2023"]
        texts `shouldSatisfy` isInfixOf ["17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "0.00040000", "Total paid", "0.00040000"]

    it "confirms a payment from one portfolio to another as received, with --portfolio and the one that was paid" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        let file = home </> "transfer.pdf"
        _ <- confirmationOf home file (txidArg paymentToPortfolio1) ["--portfolio", "1"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["Digital Asset Payment Receipt", "Payment of 14 November 2023"]
        texts `shouldSatisfy` isInfixOf ["17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "0.00040000", "Total received", "0.00040000"]

    -- One sync brought portfolio0 and portfolio1 to the block 800002. The
    -- block of portfolio1 is stale here, as a later sync of portfolio0
    -- alone leaves it after the chain replaced that block.
    it "is refused when the last sync of the portfolio paid reached a block that the chain replaced since, and writes no file" $
      withChain paidToPortfolio1Chain $ \home _ -> do
        syncedTwoPortfolios home
        portfolio1Stale home
        let file = home </> "receipt.pdf"
        run <- confirmationOf home file (txidArg paymentToPortfolio1) ["--portfolio", "1"]
        run.runExit `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The block that the last sync of portfolio1 on btc reached, at height 800002, was not in the chain at a later sync of another portfolio: the confirmation would count blocks that the chain may have replaced. Run hw sync first"
        doesFileExist file `shouldReturn` False

    -- The first sync brought both portfolios to the block 800000.
    -- portfolio0 pays portfolio1 in the block 800001, and the server fails
    -- at portfolio1 in the next sync, which reads portfolio0 first. So
    -- portfolio1 does not know that it was paid.
    it "of a payment to a portfolio whose sync failed is refused for all the wallets, and made for the portfolio that paid" $
      withChainFailingAt "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo" (Chain 800000 [(payment, Just 800000)]) $ \home chain failAtPortfolio1 -> do
        setShownNetworks home ["btc"]
        syncedTwoPortfolios home
        writeIORef chain paidToPortfolio1Chain
        failAtPortfolio1
        _ <- hw home ["sync"] []
        let file = home </> "confirmation.pdf"
        run <- confirmationOf home file (txidArg paymentToPortfolio1) []
        run.runExit `shouldBe` ExitFailure 1
        run `shouldSatisfy` printedSentence "The last sync of portfolio1 on btc stopped at block 800000, and the confirmation counts a transaction of block 800001: it could miss transactions. Run hw sync first"
        doesFileExist file `shouldReturn` False
        _ <- confirmationOf home file (txidArg paymentToPortfolio1) ["--portfolio", "0"]
        texts <- textsOf file
        texts `shouldSatisfy` isInfixOf ["17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo", "0.00040000", "Total paid", "0.00040000"]

    it "is refused a transaction that is not in a block yet, and writes no file" $
      withChain (Chain 800002 [(payment, Nothing)]) $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        run <- hw home ["report", file, "--payment", "a16ab47f"] []
        run `shouldSatisfy` printedSentence "is not confirmed yet, and could still be replaced: a payment is confirmed once its transaction is in a block. Run hw sync once it is"
        doesFileExist file `shouldReturn` False

    it "is refused a transaction in preparation, which has paid nothing yet" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        let file = home </> "confirmation.pdf"
        run <- hw home ["report", file, "--payment", nosig] []
        run `shouldSatisfy` printedSentence "is in preparation, and has paid nothing yet: a payment is confirmed once its transaction is in a block"
        doesFileExist file `shouldReturn` False

    it "is refused a short id the wallet has no transaction of" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        run <- hw home ["report", file, "--payment", "a1075db5"] []
        run `shouldSatisfy` printedSentence "The wallet has no transaction a1075db5"
        doesFileExist file `shouldReturn` False

    it "is refused an address the payment does not pay, and names the one it could list" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        run <- hw home ["report", file, "--payment", "a16ab47f", "--address", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"] []
        run `shouldSatisfy` printedSentence "--address names 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, which is not among the addresses the receipt lists: 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"
        doesFileExist file `shouldReturn` False

    it "is refused the price of another network than that of the payment" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        run <- hw home ["report", file, "--payment", "a16ab47f", "--price", "bch=400", "--currency", "CHF"] []
        run `shouldSatisfy` printedSentence "The payment is on btc, and --price names bch: give the price of a coin of btc alone"
        doesFileExist file `shouldReturn` False

    it "is refused a day or a period, which go with the statements" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        run <- hw home ["report", file, "--payment", "a16ab47f", "--date", "2023-11-14"] []
        run `shouldSatisfy` printedSentence "--date, --from and --to go with --balances and --transactions: a payment confirmation is dated as its transaction is"
        doesFileExist file `shouldReturn` False

    it "is refused the tags, which keep a statement to some addresses or transactions" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        run <- hw home ["report", file, "--payment", "a16ab47f", "--tag", "business"] []
        run `shouldSatisfy` printedSentence "--tag, --address-tag and --untagged go with --balances and --transactions: they keep a statement to some of the addresses or to some of the transactions"
        doesFileExist file `shouldReturn` False

    it "keeps its options to itself: a statement is refused --purpose" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "balances.pdf"
        run <- hw home ["report", file, "--balances", "--purpose", "Invoice 42"] []
        run `shouldSatisfy` printedSentence "--counterparty, --purpose and --address go with --payment: they say who a payment was with, what it was for and which address it paid"
        doesFileExist file `shouldReturn` False

    it "is answered in --json by the file written" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "receipt.pdf"
        hwJson home ["report", file, "--payment", "a16ab47f"] [] `shouldReturn` ResponseFile file

{- An address that a portfolio gave out after its last sync -}

-- portfolio1 received 50000 in the block 800000, and paid the second
-- receiving address of portfolio0, 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg, in
-- the block 800001. One sync brought both to the block 800002. portfolio0
-- gave out that address after the sync, so hw knows whose it is, and
-- portfolio0 does not have the payment ('addressGivenOutAfterSync').
addressGivenOutLaterSpec :: Spec
addressGivenOutLaterSpec =
  describe "A report when a payment in a block paid an address that a portfolio gave out after its last sync" $ do
    let textsOf file = pdfTexts <$> BS.readFile file
        withTransfer = withChain (chainPaidByPortfolio1 transferToLaterAddress)
        reportOf home options = do
          let file = home </> "report.pdf"
          run <- hwWithEnv [("TZ", "UTC0")] home (["report", file] <> options) []
          return (file, run)
        isRefused home options sentence = do
          (file, run) <- reportOf home options
          run.runExit `shouldBe` ExitFailure 1
          run `shouldSatisfy` printedSentence sentence
          doesFileExist file `shouldReturn` False
        isMade home options = do
          (file, run) <- reportOf home options
          run.runExit `shouldBe` ExitSuccess
          textsOf file
        ofTransfer = ["--payment", txidArg transferToLaterAddress]
        ofPart = ["--payment", txidArg paymentPartlyToLaterAddress]

    it "is refused as the confirmation of that payment for all the wallets, names the portfolio that must sync, and writes no file" $
      withTransfer $ \home _ -> do
        addressGivenOutAfterSync home
        isRefused home ofTransfer "The transaction 6b7eadc7 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the confirmation would count it as an address of somebody else. Run hw sync first"

    it "is refused as the confirmation of that payment for the portfolio that gave out the address" $
      withTransfer $ \home _ -> do
        addressGivenOutAfterSync home
        isRefused home (ofTransfer <> ["--portfolio", "0"]) "The transaction 6b7eadc7 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the confirmation would count it as an address of somebody else. Run hw sync first"

    it "is made as the confirmation of that payment for the portfolio that paid" $
      withTransfer $ \home _ -> do
        addressGivenOutAfterSync home
        texts <- isMade home (ofTransfer <> ["--portfolio", "1"])
        texts `shouldSatisfy` isInfixOf ["1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "0.00049000", "Total paid", "0.00049000"]

    it "is refused as the confirmation of a payment that pays somebody else too" $
      withChain (chainPaidByPortfolio1 paymentPartlyToLaterAddress) $ \home _ -> do
        addressGivenOutAfterSync home
        isRefused home ofPart "The transaction 96c127c5 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the confirmation would count it as an address of somebody else. Run hw sync first"

    -- 40000 of the 49000 paid went to portfolio0
    it "confirms what the payment paid to somebody else alone after the sync that the refusal asks for" $
      withChain (chainPaidByPortfolio1 paymentPartlyToLaterAddress) $ \home _ -> do
        addressGivenOutAfterSync home
        _ <- answer home ["sync"] []
        texts <- isMade home ofPart
        texts `shouldSatisfy` isInfixOf ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "0.00009000", "Total paid", "0.00009000"]

    it "is refused as the confirmation of a payment of a portfolio to an address of its own" $
      withChain (Chain 800002 [(payment, Just 800000), (paymentToOwnLaterAddress, Just 800001)]) $ \home _ -> do
        ownAddressGivenOutAfterSync home
        isRefused home ["--payment", txidArg paymentToOwnLaterAddress] "The transaction 9fd654b3 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the confirmation would count it as an address of somebody else. Run hw sync first"

    it "is refused as a balance statement and as an account statement of all the wallets" $
      withTransfer $ \home _ -> do
        addressGivenOutAfterSync home
        let sentence = "The transaction 6b7eadc7 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the statement would count it as an address of somebody else. Run hw sync first"
        isRefused home ["--balances"] sentence
        isRefused home ["--transactions", "--from", "2023-11-01"] sentence

    -- portfolio1 paid 49000 and 1000 of fee from its 50000
    it "is made as a balance statement of the portfolio that paid" $
      withTransfer $ \home _ -> do
        addressGivenOutAfterSync home
        texts <- isMade home ["--balances", "--portfolio", "1"]
        texts `shouldSatisfy` isInfixOf ["Bitcoin", "BTC", "0", "0.00000000"]

    it "is refused as a balance statement of the portfolio that paid an address of its own" $
      withChain (Chain 800002 [(payment, Just 800000), (paymentToOwnLaterAddress, Just 800001)]) $ \home _ -> do
        ownAddressGivenOutAfterSync home
        isRefused home ["--balances", "--portfolio", "0"] "The transaction 9fd654b3 on btc has an address of portfolio0, which the last sync of portfolio0 did not count as its own: the statement would count it as an address of somebody else. Run hw sync first"

    it "is made as a balance statement with the coin at that address after the sync that the refusal asks for" $
      withTransfer $ \home _ -> do
        addressGivenOutAfterSync home
        _ <- answer home ["sync"] []
        texts <- isMade home ["--balances"]
        texts `shouldSatisfy` isInfixOf ["Bitcoin", "BTC", "1", "0.00049000"]

{- The hash of a block that the chain replaced after the last sync -}

-- The payment of 50000 is in the block 800000, and the payment made in the
-- block 800001. The last sync reached the block 800002. The chain then
-- replaced its blocks from 800001 on, and no sync followed.
replacedBlockHashSpec :: Spec
replacedBlockHashSpec =
  describe "The hash of the block of a payment in a report, once the chain replaced that block after the last sync" $ do
    let textsOf file = pdfTexts <$> BS.readFile file
        namesNoHash options =
          withChainReplacing 800001 spentChain $ \home replaceBlocks -> do
            synced home
            replaceBlocks
            let file = home </> "report.pdf"
            _ <- hwWithEnv [("TZ", centralEurope)] home (["report", file] <> options) []
            texts <- textsOf file
            texts `shouldSatisfy` isInfixOf ["Block 800001, dated 14 November 2023, 23:13", "Hash not available: the server did not give it"]

    it "is not that of the new block in a payment confirmation, which says that it is not available" $
      namesNoHash ["--payment", txidArg paymentSpent]

    it "is not that of the new block in a balance statement, which says that it is not available" $
      namesNoHash ["--balances"]

    it "is not that of the new block in an account statement, which says that it is not available" $
      namesNoHash ["--transactions", "--from", "2023-11-01"]

    -- The chain has the block 800003 now. The hash is 64 hexadecimal
    -- digits, after the word Hash and a space: 69 characters.
    it "is still named when the chain only went on after the last sync" $
      withChain spentChain $ \home chain -> do
        synced home
        modifyIORef chain mine
        let file = home </> "report.pdf"
        _ <- hwWithEnv [("TZ", centralEurope)] home ["report", file, "--payment", txidArg paymentSpent] []
        texts <- textsOf file
        [(Text.take 5 next, Text.length next) | (block, next) <- zip texts (drop 1 texts), block == "Block 800001, dated 14 November 2023, 23:13"]
          `shouldBe` [("Hash ", 69)]

{- The confirmations of a portfolio whose last block was replaced -}

-- portfolio0 paid 40000 to portfolio1 in the block 800001, and one sync
-- brought both to the block 800002. A later sync read portfolio0 alone, up
-- to the best block, 800003 ('portfolio1LeftOut'), and did not find the
-- block of portfolio1 in the chain any more ('portfolio1Stale').
staleConfirmationsSpec :: Spec
staleConfirmationsSpec =
  describe "The confirmations of a payment to a portfolio whose last sync reached a block that the chain replaced since" $ do
    let staleBelowBest home chain = do
          portfolio1LeftOut home chain
          portfolio1Stale home
          switchTo home 0 1
        confirmationsIn listing home = confirmationsOf <$> hwJson home [listing] []
        confirmationsOf :: Response -> Either String [Natural]
        confirmationsOf (ResponseTxs groups) = Right [chainConfirmations (chainOf (listedTxInfo listed)) | listed <- listedRows groups]
        confirmationsOf answered = coinRowsOf jsonCoinConfirmations answered

    -- 800001 and 800002
    it "are counted by txs and by coins up to the block that the portfolio reached" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        staleBelowBest home chain
        confirmationsIn "txs" home `shouldReturn` Right [2]
        confirmationsIn "coins" home `shouldReturn` Right [2]

    -- 800001, 800002 and 800003
    it "are counted by txs and by coins up to the best block of the network again after a sync" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        staleBelowBest home chain
        _ <- answer home ["sync"] []
        confirmationsIn "txs" home `shouldReturn` Right [3]
        confirmationsIn "coins" home `shouldReturn` Right [3]

    it "are counted by txs up to the best block of the network for a portfolio that is only behind on the same chain" $
      withChain paidToPortfolio1Chain $ \home chain -> do
        portfolio1LeftOut home chain
        switchTo home 0 1
        confirmationsIn "txs" home `shouldReturn` Right [3]

{- The width of the terminal -}

-- | What a person reads on a terminal of the columns given, without
-- colours and through no pager, with its times on the clock of Central
-- Europe
screenOf :: Int -> FilePath -> [String] -> IO [Text]
screenOf columns home args =
  Text.lines . Text.filter (/= '\r') . runOut <$> hwOnScreenOf columns [("NO_COLOR", "1"), ("TZ", centralEurope)] home (args <> ["--no-pager"])

-- | The last lines of an answer, as many as given
lastLines :: Int -> [Text] -> [Text]
lastLines count shown = drop (length shown - count) shown

screenWidthSpec :: Spec
screenWidthSpec =
  describe "An answer on a terminal that tells its width" $ do
    it "has each transaction on two lines on a terminal of 80 columns, as in a file" $
      withChain paidChain $ \home _ -> do
        synced home
        screenOf 80 home ["txs", "--network", "btc"]
          `shouldReturn` [ "portfolio0  btc",
                           "",
                           "a16ab47f  14 Nov 2023 23:13     +0.00050000 btc  3 confirmations",
                           "  balance 0.00050000 btc, at bip44/0/0"
                         ]

    it "breaks the first line of a transaction after its time on a terminal of 40 columns" $
      withChain paidChain $ \home _ -> do
        synced home
        screenOf 40 home ["txs", "--network", "btc"]
          `shouldReturn` [ "portfolio0  btc",
                           "",
                           "a16ab47f  14 Nov 2023 23:13",
                           "  +0.00050000 btc  3 confirmations",
                           "  balance 0.00050000 btc, at bip44/0/0"
                         ]

    -- The row takes 113 columns
    it "keeps a row of a table whole on a terminal of 40 columns" $
      withChain paidChain $ \home _ -> do
        synced home
        -- Below the title of the network and the two lines of the header
        (drop 3 <$> screenOf 40 home ["txs", "--network", "btc", "--tabular"])
          `shouldReturn` ["a16ab47f │ 14 Nov 2023 23:13 │ Incoming │    +0.00050000 btc │     0.00050000 btc │     3 │      │ at bip44/0/0"]

    -- The pager reads a pipe, which has no width: the width is that of
    -- the terminal the pager prints on
    it "gives the pager a listing laid out for the terminal of 40 columns" $
      withChain paidChain $ \home _ -> do
        synced home
        environment <- pagerOfTests home
        _ <- hwOnScreenOf 40 (("TZ", centralEurope) : environment) home ["txs", "--network", "btc"]
        (snd <$> kept home)
          `shouldReturn` [ "portfolio0  btc",
                           "",
                           "a16ab47f  14 Nov 2023 23:13",
                           "  +0.00050000 btc  3 confirmations",
                           "  balance 0.00050000 btc, at bip44/0/0"
                         ]

    -- The code takes 37 columns. The text above it takes more lines
    -- than on a wide terminal, so the tests read the end of the answer.
    it "draws no QR code on a terminal of 36 columns, and says that the screen is too narrow" $
      withHome $ \home -> do
        newTestPortfolio home
        shown <- screenOf 36 home ["receive"]
        (lastLines 2 shown, any (Text.isInfixOf "█") shown)
          `shouldBe` (["The screen is too narrow for the QR", "code, which takes 37 columns."], False)

    -- The 19 lines of the code, then the address
    it "draws the QR code on a terminal of 37 columns, as wide as the code" $
      withHome $ \home -> do
        newTestPortfolio home
        (lastLines 20 <$> screenOf 37 home ["receive"]) `shouldReturn` p2pkhAddressCode <> ["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    it "wraps a help at 80 columns on a terminal of 120 columns, as in a file" $
      withHome $ \home -> do
        piped <- hw home ["txs", "--help"] []
        screenOf 120 home ["txs", "--help"] `shouldReturn` Text.lines (runOut piped)

    -- The help of an option starts at column 28 beside its names, which
    -- leaves it 12 columns here
    it "puts the help of an option below its names on a terminal of 40 columns" $
      withHome $ \home -> do
        shown <- screenOf 40 home ["txs", "--help"]
        take 3 (drop 1 (dropWhile (/= "Options:") shown))
          `shouldBe` [ "  -n, --network NETWORK",
                       "          The network. It is one of the",
                       "          networks hw shows: btc and"
                     ]

    it "puts the parts of a usage under it, two columns in, on a terminal of 40 columns" $
      withHome $ \home -> do
        shown <- screenOf 40 home ["txs", "--help"]
        take 3 (dropWhile (not . Text.isPrefixOf "Usage:") shown)
          `shouldBe` [ "Usage: hw txs [-n|--network NETWORK]",
                       "  [--tag TAG]... [--address-tag TAG]...",
                       "  [--untagged]"
                     ]

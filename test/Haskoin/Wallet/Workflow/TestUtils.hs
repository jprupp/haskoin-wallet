{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

-- | What the tests of whole workflows share. Each spec of this directory
-- runs the hw binary of this build in a home of its own, with the mnemonic
-- typed on its input, against a fake store when it needs the network
-- ("Haskoin.Wallet.HwTestUtils"). The modules under the commands are
-- tested on their own; these tests put them together, as the user meets
-- them, from what hw prints and the code it exits with.
--
-- Here: the words the user types, the commands most workflows run, how an
-- answer of hw is read, and the payments and chains of the fixtures.
--
-- A home holds portfolios, made from the test mnemonic with newportfolio
-- --existing: portfolio0 of wallet0 first, then portfolio1. portfolio0,
-- the first created, is the active portfolio, the one the commands work
-- in, until a switch ('switchTo'). The fake store serves the same chain
-- on every network, and each sync covers the eight networks of every
-- portfolio. A payment to an address of the bip44 account of
-- portfolio0 on btc, as the chains below make, is seen on btc alone: the
-- other networks derive other keys. The answers are read from the JSON hw
-- writes with --json, each place named by its 'Place' or its
-- 'PortfolioRef', such as 'mainPlace', portfolio0 of wallet0 on btc.
module Haskoin.Wallet.Workflow.TestUtils
  ( -- * What the user types
    seedOnce,
    seedTwice,
    seedOnceOf,
    seedTwiceOf,
    sharesOnce,
    sharesForNew,
    sharesTestnetAddr,

    -- * Running a command
    answer,
    newTestPortfolio,
    newPortfolioOf,
    switchTo,
    activePortfolioIn,
    receiveWith,
    homeToRead,
    backupPutInPlace,
    inWalModeIn,
    synced,
    syncedTagged,
    twoUnconfirmed,
    syncedBothTypes,
    syncedTwoPortfolios,
    portfolio1LeftOut,
    portfolio1WithAddress,
    paymentOfSecondWallet,
    testnetCoinSynced,
    signerAndOnline,
    writeKeyFile,
    writeBothKeysFile,
    paymentSigned,
    sentPayment,
    forgottenPayment,
    PayWith (..),
    paidWith,
    paidAllWith,
    sweptWith,
    pendingTxsOf,
    pendingTxsWith,
    onePendingTx,
    latestTx,
    onePendingState,
    textOf,
    fixedTo,
    cashTextOf,
    cashFixedTo,
    txidArg,
    coinArg,
    shortOf,
    shortCoinArg,

    -- * The whole text of an answer
    jsonText,
    jsonTextTyping,
    fixedText,
    EventsRun (..),
    syncByEvents,
    eventsNamed,
    withScanQuestion,
    withForgottenPaymentAndQuestion,
    datedAsFixtures,
    fundedLedger,
    answerInLedger,
    withBchDown,
    withBchMissing,
    lastSyncInJanuary,
    portfolio1SyncInNovember,
    portfolio1StoppedAt800000,
    portfolio1Stale,
    portfolio1StaleActive,
    activityTextOn,
    pendingPayments,
    everyPendingState,

    -- * Reading an answer
    errorOf,
    failureOf,
    givenTwice,
    shownAfter,
    alreadyExists,
    noSuchFile,
    highFeeRefused,
    highFeeQuestion,
    mixingRefused,
    mixingQuestion,
    dustQuestion,
    sendQuestion,
    sweepQuestion,
    askedMnemonic,
    shownBeforeMnemonic,
    printed,
    printedSentence,
    portfolio1Place,
    portfolioRefsOf,
    portfolioViewsOf,
    activePortfoliosOf,
    lastSyncsIn,
    lastSyncOf,
    toSecond,
    networksShownOf,
    spendableOn,
    fingerprintsOf,
    walletDescriptionsOf,
    descriptorsOf,
    slip132KeysOf,
    accountXPubsOf,
    checkedOf,
    checkedMasterKeyOf,
    syncedOf,
    notServedOf,
    notSyncedOf,
    notPublishedOf,
    locksMovedOf,
    recoveredOf,
    searchedOf,
    leftOutOf,
    leftOutKindsOf,
    unspendableOf,
    bitcoinAccountsNotSearchedOf,
    walletsImportedOf,
    portfoliosImportedOf,
    addedAccountsOf,
    leftAsideOf,
    labelsSetOf,
    placeOf,
    accountRefOf,
    addressesOf,
    addressFundsOf,
    addressGroupsOf,
    cutAddressOf,
    heldTxsOf,
    historyLabels,
    labelledOf,
    coinsShown,
    coinLabelsShown,
    coinNetworksOf,
    coinPathsOf,
    coinRowsOf,
    leftOf,
    unsweptOf,
    txOf,
    placedInfo,
    listedRows,
    syncedAfterOf,
    txsOf,
    txRow,
    txBalancesOf,
    namesOf,
    ownTagsOf,
    addressTagsIn,
    addressTagsOf,
    txTagsOf,
    tagUsesOf,
    tagLocksOf,
    deadTxsOf,
    txidOf,
    feeOf,
    pendingState,
    createdOf,
    nosigOf,
    paidToOthers,
    paidToWallet,
    spentFromWallet,
    walletPathsOf,
    addressLabelsOf,
    spendsAndPays,
    readTxFile,
    writeTxFile,
    importedFile,
    psbtOnBitcoin,
    writeOtherWalletTxFile,

    -- * Payments and chains
    payment,
    paymentSent,
    paidChain,
    manyCoins,
    coinsAtManyAddresses,
    paymentSpent,
    chainSpending,
    spentChain,
    paymentToPortfolio1,
    paidToPortfolio1Chain,
    transferWaitsChain,
    withTransferReadByPayer,
    chainPaidByPortfolio1,
    transferToLaterAddress,
    paymentPartlyToLaterAddress,
    addressGivenOutAfterSync,
    paymentToOwnLaterAddress,
    ownAddressGivenOutAfterSync,
    feesChain,
    chainPaying,
    shortIdClashChain,
    newerPayment,
    olderAndNewerChain,
    twoCoinsTx,
    dustCoinsTx,
    twoAddressesTx,
    bothTypesTx,
    twoPortfoliosTx,
    cashCoinTx,
    cashChangeAddr,
    testnetCoinTx,
    confirmedChain,
    wikiKeyWif,
    wikiAddr,
    keyTokenFunding,
    otherKeyWif,
    numberedKeyWifs,
    showsPartOf,
    otherKeyAddr,
    oldCoin,
    oldKeyChain,
    wikiUncompressedAddr,
    uncompressedKeyChain,
    rentPayment,
    invoicePayment,
    savingsPayment,
    refundPayment,
    unconfirmedPayment,
    ledgerChain,
    fiveCoinsTx,
    unminedPayment,
    rivalOfPending,
    pendingChain,
  )
where

import Control.Monad (forM_, replicateM_, unless, void)
import Control.Monad.Except (runExceptT)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, modifyIORef, writeIORef)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import qualified Data.Text.IO as Text.IO
import Data.Time (Day, UTCTime, utc)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Word (Word32, Word64, Word8)
import Database.Persist.Sql (rawExecute)
import Haskoin
import Haskoin.Wallet.Cli.Response (Group (..), GroupOf (..), Prepared (..), Response (..), Swept (..), groupAccountRef)
import Haskoin.Wallet.Commands.Activity (Clock (..), activityAnswer)
import Haskoin.Wallet.Config (Config (..), configOfFile)
import Haskoin.Wallet.Database (inWalMode, runDBReadOnly)
import Haskoin.Wallet.Database.Account (AccountKeys (..), NetworkView (..), PortfolioView (..))
import Haskoin.Wallet.Database.Address (AddressFunds, AddressView (..))
import Haskoin.Wallet.Database.BestBlock (LastSync)
import Haskoin.Wallet.Database.Coin (CoinLock (..), JsonCoin (..), LeftCoin (..), LeftReason (..))
import Haskoin.Wallet.Database.Portfolio (AccountRef (..), Place (..), Placed (..), PortfolioRef (..), WalletShown (..), placedAt)
import Haskoin.Wallet.Database.Tag (TagUse (..))
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (FailureKind, failureKind, failureText)
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Keys (AccountKind (..), MnemonicPass (..), PoolPath, foreignKindName, legacyPath)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..))
import Haskoin.Wallet.Sync (ForeignFunds (..), SyncAfter (..), SyncRes (..), foreignPath)
import Haskoin.Wallet.Tags (ShownTag (..), colorName, tagText)
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.PsbtFile (FileAccount (..), hwIdentifier, networkField, psbtTxFile, txFilePsbt)
import Haskoin.Wallet.Tx.SignData (TxFile (..), TxSignData (..), noLabel)
import Haskoin.Wallet.Tx.Sweep (UnsweptCoin)
import Haskoin.Wallet.Util (encodeJsonPrettyLazy)
import Haskoin.Wallet.WalletFile (AccountImport (..), ImportReport (..), PortfolioImport (..), WalletImport (..))
import Numeric.Natural (Natural)
import System.Directory (copyFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec (shouldBe)
import qualified Toml

{- What the user types -}

-- | The words and the passphrase of a mnemonic, typed once each, as the
-- commands that check a seed ask for them: signtx, checkmnemonic,
-- recover
seedOnceOf :: MnemonicPass -> [Text]
seedOnceOf mnem = [mnemonicWords mnem, mnemonicPass mnem]

-- | The same, typed twice each, as newportfolio --existing asks for them
seedTwiceOf :: MnemonicPass -> [Text]
seedTwiceOf mnem = [mnemonicWords mnem, mnemonicWords mnem, mnemonicPass mnem, mnemonicPass mnem]

-- | The words and the passphrase of the test wallet, typed once each
seedOnce :: [Text]
seedOnce = seedOnceOf testMnemonic

-- | The same, typed twice each, as newportfolio --existing asks for them
seedTwice :: [Text]
seedTwice = seedTwiceOf testMnemonic

-- | The shares of the backup of the device tests, then its passphrase,
-- typed once each, as the commands that check a seed ask for them
sharesOnce :: [Text]
sharesOnce = testShares <> [testSharesPassphrase]

-- | The shares typed once and the passphrase twice, as newportfolio
-- --existing asks for them: the checksum of a share catches a typo, so a
-- share is not typed again
sharesForNew :: [Text]
sharesForNew = testShares <> [testSharesPassphrase, testSharesPassphrase]

-- | The first receiving address of the bip44 account of portfolio0 of
-- that backup on testnet
sharesTestnetAddr :: Address 'BtcTest
sharesTestnetAddr = fromMaybe (error "sharesTestnetAddr") (textToAddr =<< listToMaybe testSharesTestnetAddrs)

{- Running a command -}

-- | The answer of hw with --json, which must not be an error
answer :: FilePath -> [String] -> [Text] -> IO Response
answer home args typed = do
  response <- hwJson home args typed
  case response of
    ResponseError err -> fail $ "hw " <> unwords args <> " failed: " <> failureText err
    _ -> return response

-- | Add the next portfolio of a mnemonic to a home, as newportfolio
-- --existing does: portfolio0 of a new wallet when the home has no wallet
-- of the mnemonic, then portfolio1, and so on. The second test mnemonic
-- makes wallet1 in a home that has the wallet of the first.
newPortfolioOf :: FilePath -> MnemonicPass -> IO ()
newPortfolioOf home mnem = void $ answer home ["newportfolio", "--existing"] (seedTwiceOf mnem)

-- | Add the next portfolio of the test mnemonic to a home: portfolio0 of
-- wallet0 in a new home, whole, with its twelve accounts
newTestPortfolio :: FilePath -> IO ()
newTestPortfolio home = newPortfolioOf home testMnemonic

-- | The portfolio portfolios marks as the active one in a home, the one
-- the commands work in: none in a database without a portfolio
activePortfolioIn :: FilePath -> IO (Either String [PortfolioRef])
activePortfolioIn home = activePortfoliosOf <$> hwJson home ["portfolios"] []

-- | Make the portfolio of the indexes given, of a wallet and of one of its
-- portfolios, the active one of a home, as switch PORTFOLIO --wallet
-- does: the commands that run next work in it
switchTo :: FilePath -> Natural -> Natural -> IO ()
switchTo home wallet portfolio = void $ answer home ["switch", show portfolio, "--wallet", show wallet] []

-- | The address receive hands out with the options given, as text: the
-- first receiving address of the bip44 account of portfolio0 on btc
-- without options in a home of the test wallet, and with --network or
-- --type one of another account of the active portfolio
receiveWith :: FilePath -> [String] -> IO String
receiveWith home options = do
  shown <- addressesOf <$> answer home ("receive" : options) []
  case shown of
    Right [(addr, _)] -> return (Text.unpack addr)
    other -> fail $ "Not an address: " <> show other

-- | A home with portfolio0 of the test wallet, the first receiving address
-- of its bip44 account on btc handed out, 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj,
-- and synced with the chain of the store
synced :: FilePath -> IO ()
synced home = do
  newTestPortfolio home
  _ <- answer home ["receive"] []
  void $ answer home ["sync"] []

-- | A home with portfolio0 of the test wallet, the first receiving
-- address of its bip44 account on btc handed out and tagged rent, and a
-- contact, Landlord: a row for each listing that needs no sync, and a tag
-- for tags
homeToRead :: FilePath -> IO ()
homeToRead home = do
  newTestPortfolio home
  address <- receiveWith home []
  _ <- answer home ["tag", address, "rent"] []
  void $ answer home ["newcontact", textOf (otherAddr 0), "Landlord"] []

-- | Put a backup of the database of a home in the place of that
-- database, as a user does by hand with cp. The backup keeps a rollback
-- journal, where the database that hw opened is in WAL mode.
backupPutInPlace :: FilePath -> IO ()
backupPutInPlace home = do
  let copy = home </> "copy.sqlite"
  _ <- answer home ["backup", copy] []
  copyFile copy (databaseOf home)

-- | Whether the database of a home is in WAL mode, read without
-- changing the file
inWalModeIn :: FilePath -> IO Bool
inWalModeIn home = runDBReadOnly 100 (databaseOf home) inWalMode

-- | A home synced as 'synced' leaves it, on a chain with a coin at each
-- of the first two receiving addresses of its bip44 account, such as that
-- of 'twoAddressesTx', with the tags given on the first address, then
-- those on the second. An address given no tag has none.
syncedTagged :: [String] -> [String] -> FilePath -> IO ()
syncedTagged firstTags secondTags home = do
  synced home
  forM_ [(externalAddr 0, firstTags), (externalAddr 1, secondTags)] $ \(addr, tags) ->
    unless (null tags) . void $ answer home (["tag", textOf addr] <> tags) []

-- | A home synced as 'synced' leaves it on 'paidChain', then two
-- transactions that no block has confirmed. The wallet pays 20000 from
-- its coin of 50000, at 10 satoshis a byte: 226 bytes × 10 = 2260 of
-- fee, and 50000 - 20000 - 2260 = 27740 of change at its first change
-- address, which it can spend. Then another wallet pays 20000 to its
-- second receiving address, which it cannot spend yet. It holds 27740 +
-- 20000 = 47740, at three addresses: two receiving ones and the change
-- one. A sync has not seen the second transaction yet.
twoUnconfirmed :: FilePath -> IORef Chain -> IO ()
twoUnconfirmed home chain = do
  synced home
  _ <- answer home ["receive"] []
  _ <- hw home ["send", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] seedOnce
  modifyIORef chain (takingTx (fundingTx 9 [(externalAddr 1, 20000)]))

-- | A home with portfolio0 of the test wallet, the first receiving address
-- of each of its accounts on btc handed out, the bip44 one and the bip84
-- one, bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc, and synced with the
-- chain of the store
syncedBothTypes :: FilePath -> IO ()
syncedBothTypes home = do
  newTestPortfolio home
  _ <- answer home ["receive"] []
  _ <- answer home ["receive", "--type", "bip84"] []
  void $ answer home ["sync"] []

-- | A home with portfolio0 and portfolio1 of the test wallet, the first
-- receiving address of the bip44 account of each on btc handed out,
-- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj and 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo,
-- and synced with the chain of the store. portfolio0, the first one
-- created, is the active portfolio afterwards, as it was before: receive
-- gives the address of portfolio1 after a switch to it, and a switch back.
syncedTwoPortfolios :: FilePath -> IO ()
syncedTwoPortfolios home = do
  newTestPortfolio home
  newTestPortfolio home
  _ <- answer home ["receive"] []
  switchTo home 0 1
  _ <- answer home ["receive"] []
  switchTo home 0 0
  void $ answer home ["sync"] []

-- | 'syncedTwoPortfolios' on 'paidToPortfolio1Chain', then a sync that
-- leaves portfolio1 out. A block is mined, the block 800003. portfolio0
-- then pays 5000 to another wallet from its 9000, at 10 satoshis a byte,
-- and the sync that follows a sending reads the portfolios of the
-- payment alone: portfolio0. The last sync of portfolio0 then reached the
-- block 800003, the best block of btc, and the last sync of portfolio1
-- the block 800002: each portfolio has the time of its own block.
portfolio1LeftOut :: FilePath -> IORef Chain -> IO ()
portfolio1LeftOut home chain = do
  syncedTwoPortfolios home
  modifyIORef chain mine
  void $ paidWith WithSend home [fixedTo (otherAddr 0) "0.00005", "--fee-rate", "10"] []

-- | Add portfolio1 of the test wallet to a home that has portfolio0, and
-- hand out its first receiving address on btc,
-- 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo, without a sync: portfolio1 then
-- has an address on btc and never synced there. portfolio0 is the active
-- portfolio afterwards, as it was before.
portfolio1WithAddress :: FilePath -> IO ()
portfolio1WithAddress home = do
  newTestPortfolio home
  switchTo home 0 1
  _ <- answer home ["receive"] []
  switchTo home 0 0

-- | A home with the test wallet, wallet0, and the wallet of the second
-- test mnemonic, wallet1, whose first receiving address 'chainPaying'
-- pays. portfolio0 of wallet1 is active, synced, and has a payment
-- prepared.
paymentOfSecondWallet :: FilePath -> IO ()
paymentOfSecondWallet home = do
  newTestPortfolio home
  newPortfolioOf home testMnemonic2
  switchTo home 1 0
  _ <- answer home ["receive"] []
  _ <- answer home ["sync"] []
  void $ answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []

-- | A home with portfolio0 of the test wallet, its first receiving address
-- on the test networks handed out on btctest and on btctest4, which share
-- it, mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih, and synced. With a host that
-- serves those two networks alone, as 'withChainServing' gives one, the
-- coin of 'testnetCoinTx' is on two networks, rather than on the six that
-- share the key.
testnetCoinSynced :: FilePath -> IO ()
testnetCoinSynced home = do
  newTestPortfolio home
  _ <- answer home ["receive", "--network", "btctest"] []
  _ <- answer home ["receive", "--network", "btctest4"] []
  void $ answer home ["sync"] []

-- | A signer holding portfolio0 of the test wallet, and an online computer
-- holding the same portfolio, imported from the file exportwallet wrote on
-- the signer, with its first receiving address handed out, and synced with
-- the chain
signerAndOnline :: FilePath -> FilePath -> IO ()
signerAndOnline signer online = do
  newTestPortfolio signer
  _ <- answer signer ["exportwallet", signer </> "wallet.jsonl"] []
  _ <- answer online ["importwallet", signer </> "wallet.jsonl"] []
  _ <- answer online ["receive"] []
  void $ answer online ["sync"] []

-- | Write the key to a file in a home, as the user keeps it, with a note
-- after it, and give its path
writeKeyFile :: FilePath -> IO FilePath
writeKeyFile home = do
  writeFile (home </> "keys.txt") (Text.unpack wikiKeyWif <> " old wallet\n")
  return (home </> "keys.txt")

-- | Write the key of the wiki and the other key to a file in a home, one
-- on each line, and give its path
writeBothKeysFile :: FilePath -> IO FilePath
writeBothKeysFile home = do
  writeFile (home </> "both-keys.txt") (Text.unpack (Text.unlines [wikiKeyWif, otherKeyWif]))
  return (home </> "both-keys.txt")

-- | A home synced with the paid chain, with the payment of 20000 to the
-- other wallet prepared and signed: its nosigHash
paymentSigned :: FilePath -> IO String
paymentSigned home = do
  synced home
  nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
  _ <- answer home ["signtx", nosig] seedOnce
  return nosig

-- | A home synced with the paid chain, with the payment of 20000 to the
-- other wallet sent at 10 satoshis a byte: the id of the payment
sentPayment :: FilePath -> IO String
sentPayment home = do
  nosig <- paymentSigned home
  txidOf =<< txOf =<< answer home ["broadcast", nosig, "--yes"] []

-- | 'sentPayment', seen on the network by a sync, then forgotten by the
-- network: the node of the store dropped its mempool, and the store no
-- longer lists the payment. The id of the payment. No sync has found it
-- gone yet: the history still has it, unconfirmed.
forgottenPayment :: FilePath -> IORef Chain -> IO String
forgottenPayment home chain = do
  txid <- sentPayment home
  _ <- answer home ["sync"] []
  modifyIORef chain withoutMempool
  return txid

-- | The two ways to make a payment from the same options: one command
-- that takes the three steps, send or sendall, or the command that
-- prepares the transaction, preparetx or preparesendall, then signtx and
-- broadcast, one after the other. Both must make the same payment. A
-- sweep has the same two ways: sweep, or preparesweep, signsweep and
-- broadcast ('sweptWith').
data PayWith = WithSend | WithThreeCommands
  deriving (Eq, Show)

-- | Make a payment in a home, one way or the other, with the options of
-- preparetx given, signed with the test mnemonic: the transaction as the
-- command that sent it answers with it. The lines are what the user types
-- for the questions of the options, such as the fee rate, before the
-- mnemonic. broadcast takes --yes: send asks no question of its own
-- either.
paidWith :: PayWith -> FilePath -> [String] -> [Text] -> IO (TxInfo 'Btc)
paidWith = paidThrough "send" "preparetx"

-- | Send all the coins of a home, one way or the other, with the options
-- of preparesendall given, as 'paidWith' makes a payment: sendall alone,
-- or preparesendall, signtx and broadcast.
paidAllWith :: PayWith -> FilePath -> [String] -> [Text] -> IO (TxInfo 'Btc)
paidAllWith = paidThrough "sendall" "preparesendall"

-- | Make a payment with the one command named first, or with the command
-- named second, which prepares it, then signtx and broadcast
paidThrough :: String -> String -> PayWith -> FilePath -> [String] -> [Text] -> IO (TxInfo 'Btc)
paidThrough inOne _ WithSend home options typed = txOf =<< answer home (inOne : options) (typed <> seedOnce)
paidThrough _ preparing WithThreeCommands home options typed = do
  nosig <- nosigOf =<< txOf =<< answer home (preparing : options) typed
  txid <- txidOf =<< txOf =<< answer home ["signtx", nosig] seedOnce
  txOf =<< answer home ["broadcast", txid, "--yes"] []

-- | Sweep into a portfolio of a home, one way or the other, with the keys
-- of the file and the options of sweep given: sweep alone, or
-- preparesweep, signsweep and broadcast with the same options. The answer
-- is the transaction as the command that sent it answers with it. The
-- lines are what the user types for the questions of the options. sweep
-- asks one question more, whether to sign and send, which gets a yes.
-- broadcast takes --yes.
sweptWith :: PayWith -> FilePath -> FilePath -> [String] -> [Text] -> IO (TxInfo 'Btc)
sweptWith WithSend home keys options typed = txOf =<< answer home (["sweep", "--key-file", keys] <> options) (typed <> ["y"])
sweptWith WithThreeCommands home keys options typed = do
  nosig <- nosigOf =<< txOf =<< answer home (["preparesweep", "--key-file", keys] <> options) typed
  txid <- txidOf =<< txOf =<< answer home ["signsweep", nosig, "--key-file", keys] []
  txOf =<< answer home ["broadcast", txid, "--yes"] []

-- | The pending transactions of a home, in its active portfolio, as
-- pendingtxs lists them
pendingTxsOf :: FilePath -> IO [TxInfo 'Btc]
pendingTxsOf home = pendingTxsWith home []

-- | The pending transactions of a home as pendingtxs lists them with the
-- options given: those of a network, a page of them, or those of the
-- portfolio that a program names
pendingTxsWith :: FilePath -> [String] -> IO [TxInfo 'Btc]
pendingTxsWith home options = do
  listed <- hwJson home ("pendingtxs" : options) []
  case listed of
    ResponsePendingTxs _ held -> return (placedInfo <$> held)
    other -> fail $ "Not the pending transactions: " <> show other

-- | The one pending transaction of a home, in its active portfolio
onePendingTx :: FilePath -> IO (TxInfo 'Btc)
onePendingTx home = do
  held <- pendingTxsOf home
  case held of
    [info] -> return info
    other -> fail $ "Not one pending transaction: " <> show other

-- | The latest transaction of the history of a home, in its active
-- portfolio: the one txs lists first. A payment just sent is there,
-- since the command that sends syncs the wallet.
latestTx :: FilePath -> IO (TxInfo 'Btc)
latestTx home = do
  listed <- hwJson home ["txs"] []
  case listed of
    ResponseTxs (On _ (GroupOf g) : _) | (latest : _) <- groupRows g -> return (infoOnBitcoin (listedTxInfo latest))
    other -> fail $ "No transaction in the history: " <> show other

-- | Whether the one pending transaction of a home is signed, and online
onePendingState :: FilePath -> IO (Maybe (Bool, Bool))
onePendingState home = pendingState <$> onePendingTx home

-- | The text of an address of the tests on Bitcoin
textOf :: Address 'Btc -> String
textOf = Text.unpack . addrToText

-- | An address and its amount, as preparetx and preparesendall take them:
-- ADDRESS:AMOUNT
fixedTo :: Address 'Btc -> String -> String
fixedTo addr amount = textOf addr <> ":" <> amount

-- | The text of an address of the tests on Bitcoin Cash, in the CashAddr
-- form: the form a recipient there must have
cashTextOf :: Address n -> String
cashTextOf = Text.unpack . addrToText @'Bch . keyHashOn

-- | An address of Bitcoin Cash and its amount, as 'fixedTo' writes those
-- of Bitcoin
cashFixedTo :: Address n -> String -> String
cashFixedTo addr amount = cashTextOf addr <> ":" <> amount

-- | A transaction by its txid in full, as typed
txidArg :: Tx n -> String
txidArg tx = Text.unpack (txHashToHex (txHash tx))

-- | A coin of a transaction, as --coin takes it
coinArg :: Tx n -> Int -> String
coinArg tx i = txidArg tx <> ":" <> show i

-- | The short id of a hash as typed: its first 8 digits, as the listings
-- show it
shortOf :: String -> String
shortOf = take 8

-- | A coin of a transaction by the short id of its txid, as coins shows it
-- and --coin takes it
shortCoinArg :: Tx n -> Int -> String
shortCoinArg tx i = shortOf (coinArg tx i) <> ":" <> show i

{- The whole text of an answer -}

-- | Run hw with --json and nothing typed: the code it exits with, and all
-- that it wrote on its output, for a test that compares the whole text of
-- an answer with a literal. Some values of an answer differ from run to
-- run, and no setup can fix them, so each gets a fixed text in its place:
--
-- * the address of the fake store, whose port is the one the system gave
--   it, reads http:\/\/127.0.0.1:1\/, the store of 'withHome'. An error
--   about a store names it.
-- * the hash under "bestblock" is 64 zeros: the fake store dates its best
--   block from the clock. So is the hash of the block that a store on
--   another chain does not have, which the error about that store names.
-- * the last sync of a network, under "lastsync", ended at 14 Nov 2023
--   22:30:00 UTC, by the clock, and reached a block with a hash of 64
--   zeros, dated 22:13:20 of that day. Its height stays the one hw gave.
-- * the home of the test, a folder the system names, reads \/home\/example.
--   An error about a file of hw names it.
--
-- The times at which hw created a row are the fixed ones of
-- 'datedAsFixtures', when the test calls it first.
jsonText :: FilePath -> [String] -> IO (ExitCode, Text)
jsonText home args = jsonTextTyping home args []

-- | 'jsonText', with the lines given typed as the answers to the
-- questions of the command
jsonTextTyping :: FilePath -> [String] -> [Text] -> IO (ExitCode, Text)
jsonTextTyping home args typed = do
  run <- hw home (args <> ["--json"]) typed
  (,) run.runExit <$> fixedText home run.runOut

-- | What hw wrote in a home, with a fixed text in the place of each value
-- that differs from run to run, as 'jsonText' says: the address of the
-- fake store, the hash of its best block, the last syncs, and the home
fixedText :: FilePath -> Text -> IO Text
fixedText home written = do
  server <- serverOf home
  return . withLastSyncs . fixedAfter "\"bestblock\": \"" noHash . fixedAfter "does not have the block " noHash . inExampleHome $
    Text.replace server "http://127.0.0.1:1/" written
  where
    inExampleHome = Text.replace (Text.pack home) "/home/example"
    noHash = Text.replicate 64 "0"
    -- The value in the place of the text as long as it that comes after
    -- the words given, wherever they are
    fixedAfter before value = afterEach before (\rest -> value <> Text.drop (Text.length value) rest)
    -- The keys of a last sync have fixed values up to the end of its
    -- object. Its key time is also a key of other objects.
    withLastSyncs = afterEach "\"lastsync\": {" $ \rest ->
      let (keys, after) = Text.breakOn "}" rest
       in fixedAfter "\"time\": \"" "2023-11-14T22:30:00Z" (fixedAfter "\"blocktime\": \"" "2023-11-14T22:13:20Z" (fixedAfter "\"block\": \"" noHash keys)) <> after
    afterEach before change text = case Text.splitOn before text of
      start : after -> Text.concat (start : [before <> change rest | rest <- after])
      [] -> text

-- | What a run of sync --json --events left: the code hw exited with, the
-- text of its output, and the lines of its error output, one event each
data EventsRun = EventsRun
  { eventsExit :: ExitCode,
    eventsOut :: Text,
    eventsErr :: [Text]
  }
  deriving (Eq, Show)

-- | Run hw sync --json --events in a home with the options given, as a
-- program does that talks to hw through pipes, and reply to its
-- questions. Each action is run when hw has asked the next question, the
-- first at the first one, and gives the line written on the input of hw
-- as the reply. At a question that no action is left for, the input
-- ends. The texts have the fixed values of 'jsonText'.
syncByEvents :: FilePath -> [String] -> [IO Text] -> IO EventsRun
syncByEvents home options replies =
  hwPiped home (["sync", "--json", "--events"] <> options) $ \run -> do
    events <- conversation run replies
    (code, out) <- pipedEnd run
    EventsRun code <$> fixedText home out <*> mapM (fixedText home) events
  where
    conversation run left = do
      next <- nextErrorLine run
      case (next, left) of
        (Nothing, _) -> return []
        (Just line, _) | eventsNamed "question" [line] == [] -> (line :) <$> conversation run left
        (Just line, reply : later) -> (reply >>= writeLine run) >> (line :) <$> conversation run later
        (Just line, []) -> endInput run >> (line :) <$> conversation run []

-- | Run a test with a home whose sync asks the question of a scan at its
-- limit, on the paid chain. The home shows btc alone, and has portfolio0
-- of the test wallet, with no address yet. Its store reports every
-- address used: after a thousand on the receiving chain of the bip44
-- account, the first chain a sync looks at, sync asks whether to keep
-- looking, and asks again a thousand further after a yes. The test gets
-- the action that has the store tell the truth from then on, so that a
-- sync ends.
withScanQuestion :: (FilePath -> IO () -> IO a) -> IO a
withScanQuestion test =
  withChainLyingOn ["btc"] paidChain $ \home _ lie -> do
    setShownNetworks home ["btc"]
    newTestPortfolio home
    lie True
    test home (lie False)

-- | Run a test with a home whose next sync sends a payment again on btc,
-- then asks the question of a scan at its limit on bch. The home shows
-- every network, and has the payment of 'forgottenPayment', on the paid
-- chain. Its store reports every address of bch used: a sync works on
-- the pool of btc first, so it has sent the payment when it asks.
withForgottenPaymentAndQuestion :: (FilePath -> IORef Chain -> IO a) -> IO a
withForgottenPaymentAndQuestion test =
  withChainLyingOn ["bch"] paidChain $ \home chain lie -> do
    _ <- forgottenPayment home chain
    lie True
    test home chain

-- | The events of one kind among the lines of sync --events: the kind is
-- the value of the first key of a line, event
eventsNamed :: Text -> [Text] -> [Text]
eventsNamed kind = filter (("{\"event\":\"" <> kind <> "\",") `Text.isPrefixOf`)

-- | Date what a home holds at fixed times, so that the answers give the
-- same times at each run, and list the pending transactions in one order.
-- Each address, portfolio and contact was then created at 14 Nov 2023
-- 22:13:20 UTC, the time of every block of the fake store. The pending
-- transactions were created one minute apart, in the order the home got
-- them: the first at 22:21:00 of that day, the second at 22:22:00.
datedAsFixtures :: FilePath -> IO ()
datedAsFixtures home =
  inDatabaseFile (databaseOf home) $ do
    forM_ ["d_b_address", "d_b_portfolio", "d_b_contact"] $ \table ->
      rawExecute ("update " <> table <> " set created = '2023-11-14T22:13:20'") []
    rawExecute "update d_b_pending_tx set created = strftime('%Y-%m-%dT%H:%M:%S', '2023-11-14 22:20:00', '+' || rowid || ' minutes')" []

-- | A home synced with 'ledgerChain', which leaves one portfolio with
-- coins of every kind that a reader of --json must tell apart. It shows
-- btc and bch, and holds on btc, in portfolio0:
--
-- * 15000 it can spend, from 'refundPayment'
-- * 30000 it locked with lockcoin, from 'invoicePayment', which has the
--   label "Invoice 17" and the tag salary
-- * 25000 at an address with the tag savings, which locks its coins, from
--   'savingsPayment'
-- * 9000, the change of 'rentPayment', which a pending payment of 5000
--   holds. It has the label "Deposit", and is not signed.
-- * 20000 of 'unconfirmedPayment', which wait for a confirmation
--
-- In all 15000 + 30000 + 25000 + 9000 + 20000 = 99000. The address book
-- has 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ, with the label "Landlord" and
-- the tag rent. 'rentPayment' and the pending payment both pay it.
fundedLedger :: FilePath -> IO ()
fundedLedger home = do
  setShownNetworks home ["btc", "bch"]
  synced home
  _ <- answer home ["newcontact", textOf (otherAddr 1), "Landlord", "--tag", "rent"] []
  _ <- answer home ["tag", txidArg invoicePayment, "salary"] []
  _ <- answer home ["label", txidArg invoicePayment, "Invoice 17"] []
  _ <- answer home ["lockcoin", coinArg invoicePayment 0] []
  _ <- answer home ["tag", textOf (externalAddr 2), "savings"] []
  _ <- answer home ["tag", "savings", "--lock-coins"] []
  _ <- importedFile [mainFileAccount] home (TxSignData deposit [rentPayment] [changePath 0] [changePath 1] Nothing Nothing [] "Deposit")
  datedAsFixtures home
  where
    -- 9000 - 5000 - 3000 = 1000 of fee
    deposit = spendingTx [(txHash rentPayment, 1)] [(otherAddr 1, 5000), (internalAddr 1, 3000)]

-- | What 'jsonText' gives for the arguments in 'fundedLedger', in a home
-- of its own
answerInLedger :: [String] -> IO (ExitCode, Text)
answerInLedger args =
  withChain ledgerChain $ \home _ -> do
    fundedLedger home
    jsonText home args

-- | Run a test in a home that shows btc and bch, with portfolio0 and a
-- receiving address on each network, whose server of btc has the chain
-- given and whose server of bch is down, before its first sync. A sync
-- there reads btc alone, and bch stays a network that never synced.
withBchDown :: Chain -> (FilePath -> IO a) -> IO a
withBchDown = withoutBch (withChainDownOn [AnyNetwork bch])

-- | 'withBchDown', with a server that has no store of bch in place of
-- one whose store of bch is down: it answers 404 for bch
-- ('withChainMissing')
withBchMissing :: Chain -> (FilePath -> IO a) -> IO a
withBchMissing = withoutBch (withChainMissing [AnyNetwork bch])

-- | The home of 'withBchDown', at the server given, which serves btc
-- alone
withoutBch :: (Chain -> (FilePath -> IORef Chain -> IO a) -> IO a) -> Chain -> (FilePath -> IO a) -> IO a
withoutBch withServer chain test =
  withServer chain $ \home _ -> do
    setShownNetworks home ["btc", "bch"]
    newTestPortfolio home
    _ <- answer home ["receive"] []
    _ <- answer home ["receive", "--network", "bch"] []
    datedAsFixtures home
    test home

-- | Date the block that the last sync of each portfolio of a home reached
-- at 2 Jan 2024, 12:00 UTC, which is 1704196800 seconds after 1970, on
-- every network it synced with. The fake store dates its best block from
-- the clock, and activity stops the figures of a portfolio at the day of
-- the block its last sync reached: without this, an answer of activity
-- differs from day to day. The best block of each network keeps the time
-- of the fake store, which activity does not read.
lastSyncInJanuary :: FilePath -> IO ()
lastSyncInJanuary home = inDatabaseFile (databaseOf home) $ rawExecute "update d_b_synced_block set time = 1704196800" []

-- | Date the block that the last sync of portfolio1 reached at 20 Nov
-- 2023, 12:00 UTC, which is 1700481600 seconds after 1970, on every
-- network it synced with. The other portfolios keep the time of their
-- own last sync.
portfolio1SyncInNovember :: FilePath -> IO ()
portfolio1SyncInNovember home =
  inDatabaseFile (databaseOf home) $
    rawExecute "update d_b_synced_block set time = 1700481600 where portfolio in (select id from d_b_portfolio where \"index\" = 1)" []

-- | Set the block that the last sync of portfolio1 reached to the block
-- 800000, on every network it synced with: its hash and its time stay
-- those of its own last sync. The other portfolios keep their block.
-- portfolio1 is then under the block 800001, which holds a transaction
-- in the chains of the tests: a state that takes two payments and a
-- block between them to reach through hw.
portfolio1StoppedAt800000 :: FilePath -> IO ()
portfolio1StoppedAt800000 home =
  inDatabaseFile (databaseOf home) $
    rawExecute "update d_b_synced_block set height = 800000 where portfolio in (select id from d_b_portfolio where \"index\" = 1)" []

-- | Say that the block the last sync of portfolio1 reached is stale, on
-- every network it synced with: what a later sync of another portfolio
-- stores when it no longer finds that block in the chain. The blocks
-- themselves stay those of its own last sync. It is a state that takes a
-- reorganisation, then a sync that ends for one portfolio alone, to
-- reach through hw: @SyncSpec@ reaches it by such a sync.
portfolio1Stale :: FilePath -> IO ()
portfolio1Stale home =
  inDatabaseFile (databaseOf home) $
    rawExecute "update d_b_synced_block set stale = 1 where portfolio in (select id from d_b_portfolio where \"index\" = 1)" []

-- | 'syncedTwoPortfolios', then portfolio1 stale ('portfolio1Stale') and
-- the active portfolio. Its last sync reached the block 800002, the best
-- block of btc, and portfolio0 is not stale.
portfolio1StaleActive :: FilePath -> IO ()
portfolio1StaleActive home = do
  syncedTwoPortfolios home
  portfolio1Stale home
  switchTo home 0 1

-- | What activity writes with --json in a home, for as many months as
-- given and on the one network given or on each shown one, on a computer
-- whose clock is in UTC and reads the day given.
--
-- hw has no option that sets its clock, and the months of activity end
-- with the month of the clock: a run of hw answers with other months each
-- month. So the answer is made here by the code of the command
-- ('activityAnswer'), from the configuration file and the database of the
-- home, and written as hw writes an answer ('encodeJsonPrettyLazy').
activityTextOn :: Day -> FilePath -> Maybe AnyNetwork -> Natural -> IO Text
activityTextOn today home netM months = do
  cfg <- either fail (return . fst) . configOfFile =<< Text.IO.readFile (configOf home)
  answered <-
    inDatabaseFile (databaseOf home) . runExceptT $
      activityAnswer cfg {configDataDirectory = home </> ".hw"} (Clock today (const (return utc))) netM months
  either (fail . failureText) (return . decodeUtf8 . BL.toStrict . encodeJsonPrettyLazy) answered

-- | A home that shows btc alone, with portfolio0 and portfolio1, synced
-- with 'pendingChain', and with a pending transaction in each state before
-- a sending. In portfolio0, each spending one coin of 'fiveCoinsTx':
--
-- 1. the coin of 60000 pays 20000. It is not signed.
-- 2. the coin of 50000 pays 15000. It is signed.
-- 3. the coin of 40000 pays 10000. It is signed. 'everyPendingState'
--    sends it.
-- 4. the coin of 30000 pays 12000. It is not signed, and
--    'rivalOfPending' takes that coin.
-- 5. the coin of 20000 pays 10000 and a fee of 3000, to replace
--    'unminedPayment', which pays the same with a fee of 1000. It is not
--    signed.
--
-- Then in portfolio1, the coin of 25000 pays 24000, and it is not signed.
-- Each comes from a file, since a payment that hw builds shuffles its
-- outputs, and so has another hash at each run. A signature of hw is the
-- same at each run, and so are the ids of the two signed ones.
pendingPayments :: FilePath -> IO ()
pendingPayments home = do
  setShownNetworks home ["btc"]
  syncedTwoPortfolios home
  _ <- held [(otherAddr 0, 20000), (internalAddr 1, 39000)] 0 (receivingPath 0) [changePath 1] []
  signed <- held [(otherAddr 1, 15000), (internalAddr 2, 34000)] 1 (receivingPath 1) [changePath 2] []
  _ <- answer home ["signtx", signed] seedOnce
  toSend <- held [(otherAddr 2, 10000), (internalAddr 3, 29000)] 2 (receivingPath 2) [changePath 3] []
  _ <- answer home ["signtx", toSend] seedOnce
  _ <- held [(otherAddr 4, 12000), (internalAddr 4, 17000)] 3 (receivingPath 3) [changePath 4] []
  _ <- held [(otherAddr 3, 10000), (internalAddr 0, 7000)] 4 (receivingPath 4) [changePath 0] [txHash unminedPayment]
  _ <- importedFile [portfolio1FileAccount] home (spendingCoin [(otherAddr 0, 24000)] 5 (receivingPath 0) [] [])
  datedAsFixtures home
  where
    held outputs coin from to replaces = importedFile [mainFileAccount] home (spendingCoin outputs coin from to replaces)
    spendingCoin outputs coin from to replaces =
      TxSignData (spendingTx [(txHash fiveCoinsTx, coin)] outputs) [fiveCoinsTx] [from] to Nothing Nothing replaces noLabel

-- | 'pendingPayments', then what makes the other two states of a pending
-- transaction, on a chain of 'withChainAwayAfterSending'. The network
-- takes 'rivalOfPending', and a sync finds the fourth payment in conflict.
-- Then the third payment is sent, and the sync that follows the sending
-- fails, so that it stays pending. The next sync finds it on the network.
everyPendingState :: FilePath -> IORef Chain -> IO ()
everyPendingState home chain = do
  pendingPayments home
  modifyIORef chain (takingTx rivalOfPending)
  _ <- answer home ["sync"] []
  _ <- answer home ["broadcast", "86374fe639980dfe090b0822b6a0bf23fd95d008d1aaecc8189e82c0953d11f6", "--yes"] []
  datedAsFixtures home

{- Reading an answer -}

-- | The error of an answer
errorOf :: Response -> Either String Text
errorOf (ResponseError err) = Right (Text.pack (failureText err))
errorOf other = Left (show other)

-- | The error of an answer with what hw knows of it beside its sentence:
-- the reason that a program reads under "reason", when it has one
failureOf :: Response -> Either String (FailureKind, Text)
failureOf (ResponseError err) = Right (failureKind err, Text.pack (failureText err))
failureOf other = Left (show other)

-- | What a view of a transaction shows after an address, on each line
-- that names it, sorted. A payment shuffles its outputs, so the order of
-- two outputs to one address differs from run to run.
shownAfter :: Text -> Text -> [Text]
shownAfter address shown =
  sort [Text.strip (snd (Text.breakOnEnd address line)) | line <- Text.lines shown, address `Text.isInfixOf` line]

-- | The refusal of an address given more than once among the recipients
-- of a payment or the destinations of a sweep
givenTwice :: Text -> Text
givenTwice address = "The address " <> address <> " is given more than once. To pay it in several outputs, each a coin of its own, add --repeat-address. Otherwise, give it once."

-- | The refusal of a file that exists already
alreadyExists :: FilePath -> Text
alreadyExists file = "The file " <> Text.pack file <> " exists already, and hw never overwrites a file: give another name, or delete it first"

-- | The refusal of a file to read that does not exist
noSuchFile :: FilePath -> Text
noSuchFile file = "The file " <> Text.pack file <> " could not be read: no such file or directory"

-- | The refusal of a high fee rate the user does not take
highFeeRefused :: Text
highFeeRefused = "The transaction was not prepared: give a lower --fee-rate"

-- | The question of a fee rate of 101 satoshis per virtual byte, one above
-- the highest rate taken without asking
highFeeQuestion :: Text
highFeeQuestion = "The fee rate of 101 satoshis per virtual byte is above 100, the most hw takes without asking. Prepare the transaction anyway? [y/N] "

-- | What hw fails with when the user answers no to a payment that spends
-- coins of different tags
mixingRefused :: Text
mixingRefused = "The transaction was not prepared: --spend-from-tag, --spend-from and --coin choose the coins it spends"

-- | The question of a payment that spends coins of different tags, after
-- the report on them
mixingQuestion :: Text
mixingQuestion = "Prepare the transaction anyway? [y/N] "

-- | The question of preparesendall, sendall and preparesweep about the
-- coins worth less than their fee, after the report on them
dustQuestion :: Text
dustQuestion = "Spend them too? [y/N] "

-- | The question of broadcast
sendQuestion :: Text
sendQuestion = "Send this transaction to the network? This cannot be undone. [y/N] "

-- | The question of sweep, once it has read the keys and shown the sweep
sweepQuestion :: Text
sweepQuestion = "Sign this sweep and send it to the network? This cannot be undone. [y/N] "

-- | Whether hw asked for a mnemonic
askedMnemonic :: Run -> Bool
askedMnemonic run = "Mnemonic" `Text.isInfixOf` runErr run

-- | What hw wrote on its error output before it asked for a mnemonic:
-- what the user reads before typing it
shownBeforeMnemonic :: Run -> Text
shownBeforeMnemonic run = fst (Text.breakOn "Mnemonic" (runErr run))

-- | Whether hw printed the text, on its output or its error output
-- as it wrote it, or wrapped over lines ('unwrapped'): hw wraps a long
-- sentence of an error, a question or a warning
printed :: Text -> Run -> Bool
printed text run = any (text `Text.isInfixOf`) [whole, unwrapped whole]
  where
    whole = runOut run <> runErr run

-- | Whether hw printed the sentence, wrapped over lines or not
printedSentence :: Text -> Run -> Bool
printedSentence sentence run = sentence `Text.isInfixOf` unwrapped (runOut run <> runErr run)

-- | Where portfolio1 of wallet0 is on btc, as the answers name it:
-- 'mainPlace' is portfolio0 there
portfolio1Place :: Place
portfolio1Place = Place (PortfolioRef 0 1) (AnyNetwork btc)

-- | The portfolios an answer shows, as portfolios lists them, or as
-- newportfolio leaves them, or switch makes active: each by its wallet
-- and its index
portfolioRefsOf :: Response -> Either String [PortfolioRef]
portfolioRefsOf response = fmap viewRef <$> portfolioViewsOf response

-- | The views of the portfolios of an answer
portfolioViewsOf :: Response -> Either String [PortfolioView]
portfolioViewsOf = \case
  ResponsePortfolios views -> Right views
  ResponsePortfolio view -> Right [view]
  ResponseSwitched view -> Right [view]
  ResponseNewPortfolio _ _ view _ _ _ -> Right [view]
  other -> Left (show other)

-- | The portfolios an answer marks as the active one, as portfolios marks
-- it in its JSON: one at most
activePortfoliosOf :: Response -> Either String [PortfolioRef]
activePortfoliosOf response = fmap viewRef . filter viewActive <$> portfolioViewsOf response

-- | The last sync of each portfolio of a home on each network it shows,
-- as portfolios gives it with --json: the portfolio, the name of the
-- network, and the sync, or nothing where the portfolio never synced
lastSyncsIn :: FilePath -> IO [((PortfolioRef, String), Maybe LastSync)]
lastSyncsIn home =
  either fail (return . concatMap ofPortfolio) . portfolioViewsOf =<< hwJson home ["portfolios"] []
  where
    ofPortfolio view = [((viewRef view, (networkViewNetwork net).name), networkViewLastSync net) | net <- viewNetworks view]

-- | The last sync of a portfolio of wallet0 on a network, which the test
-- expects to have synced there
lastSyncOf :: Int -> String -> FilePath -> IO LastSync
lastSyncOf portfolio net home =
  maybe (fail "The portfolio never synced there") return . (>>= id) . lookup (PortfolioRef 0 (fromIntegral portfolio), net) =<< lastSyncsIn home

-- | A time cut to the second, as the JSON of hw gives one: what a test
-- compares a time of an answer with, when it read the clock itself
toSecond :: UTCTime -> UTCTime
toSecond = posixSecondsToUTCTime . fromInteger . floor . utcTimeToPOSIXSeconds

-- | The networks an answer shows of each portfolio, by their names, in
-- the order it shows them: the lines of portfolios
networksShownOf :: Response -> Either String [(PortfolioRef, [String])]
networksShownOf response = do
  views <- portfolioViewsOf response
  return [(viewRef v, [(networkViewNetwork n).name | n <- viewNetworks v]) | v <- views]

-- | What each portfolio of an answer can spend now on the network: from
-- the figures portfolios shows, or from what sync and recover synced. A
-- portfolio without an account on the network is left out.
spendableOn :: AnyNetwork -> Response -> Either String [(PortfolioRef, Word64)]
spendableOn net = \case
  ResponseSync results _ _ _ _ -> Right (fromSyncs results)
  ResponseRecover _ _ _ _ results _ _ _ _ _ _ -> Right (fromSyncs results)
  other -> do
    views <- portfolioViewsOf other
    return [(viewRef v, networkViewSpendable n) | v <- views, n <- viewNetworks v, networkViewNetwork n == net]
  where
    fromSyncs results = [(placePortfolio (syncResPlace s), syncResSpendable s) | s <- results, placeNetwork (syncResPlace s) == net]

-- | The portfolios of an answer, with the fingerprint of the seed of their
-- wallet, which every wallet has
fingerprintsOf :: Response -> Either String [(PortfolioRef, Text)]
fingerprintsOf response = do
  views <- portfolioViewsOf response
  return [(viewRef v, fingerprintToText (viewFingerprint v)) | v <- views]

-- | The portfolios of an answer, with the description of their wallet,
-- empty for a wallet the user did not describe
walletDescriptionsOf :: Response -> Either String [(PortfolioRef, Text)]
walletDescriptionsOf response = do
  views <- portfolioViewsOf response
  return [(viewRef v, viewWalletDescription v) | v <- views]

-- | The accounts of the portfolios of an answer, each by its portfolio,
-- its network and its type, with its output descriptor, as portfolios
-- --json gives it
descriptorsOf :: Response -> Either String [(PortfolioRef, String, AccountKind, Text)]
descriptorsOf response = fmap (\(ref, net, keys) -> (ref, net, keysKind keys, keysDescriptor keys)) <$> accountKeysOf response

-- | The same accounts, each with its key in the form of SLIP-132: its xpub
-- or tpub for a bip44 account, a zpub or a vpub for a bip84 one
slip132KeysOf :: Response -> Either String [(PortfolioRef, String, AccountKind, Maybe Text)]
slip132KeysOf response = fmap (\(ref, net, keys) -> (ref, net, keysKind keys, keysSlip132 keys)) <$> accountKeysOf response

-- | The same accounts, each with its extended public key as the database
-- holds it: an xpub, or a tpub on a test network, whatever its type
accountXPubsOf :: Response -> Either String [(PortfolioRef, String, AccountKind, Text)]
accountXPubsOf response = fmap (\(ref, net, keys) -> (ref, net, keysKind keys, keysXPubKey keys)) <$> accountKeysOf response

-- | The keys of each account of the portfolios of an answer, with the
-- portfolio and the network of the account
accountKeysOf :: Response -> Either String [(PortfolioRef, String, AccountKeys)]
accountKeysOf response = do
  views <- portfolioViewsOf response
  return [(viewRef v, (networkViewNetwork n).name, keys) | v <- views, n <- viewNetworks v, keys <- networkViewAccounts n]

-- | Whether checkmnemonic found the mnemonic to match the portfolio, and
-- what it says of it
checkedOf :: Response -> Either String (Bool, Text)
checkedOf (ResponseChecked _ result text _) = Right (result, text)
checkedOf other = Left (show other)

-- | The master private key in the answer of checkmnemonic, which has one
-- when --show-master-key asked for it and the mnemonic matched
checkedMasterKeyOf :: Response -> Either String (Maybe Text)
checkedMasterKeyOf (ResponseChecked _ _ _ masterKeyM) = Right masterKeyM
checkedMasterKeyOf other = Left (show other)

-- | The pools sync or recover synced, each by its portfolio and its
-- network, with what it can spend now
syncedOf :: Response -> Either String [(Place, Word64)]
syncedOf = \case
  ResponseSync results _ _ _ _ -> Right (fromSyncs results)
  ResponseRecover _ _ _ _ results _ _ _ _ _ _ -> Right (fromSyncs results)
  other -> Left (show other)
  where
    fromSyncs results = [(syncResPlace s, syncResSpendable s) | s <- results]

-- | The networks the host does not serve, as sync and recover name them
notServedOf :: Response -> Either String [String]
notServedOf = \case
  ResponseSync _ unserved _ _ _ -> Right ((.name) <$> unserved)
  ResponseRecover _ _ _ _ _ _ _ unserved _ _ _ -> Right ((.name) <$> unserved)
  other -> Left (show other)

-- | The networks a sync left out, each with the failure of its store
notSyncedOf :: Response -> Either String [(String, Text)]
notSyncedOf (ResponseSync _ _ notSynced _ _) = Right [(net.name, Text.pack (failureText failure)) | (net, failure) <- notSynced]
notSyncedOf other = Left (show other)

-- | The transactions a sync handed to the store again, and that the store
-- did not publish: each by its txid, as typed, with what the store said
notPublishedOf :: Response -> Either String [(String, String)]
notPublishedOf (ResponseSync results _ _ _ _) =
  Right [(Text.unpack (txHashToHex txid), why) | s <- results, (txid, why) <- syncResNotPublished s]
notPublishedOf other = Left (show other)

-- | The locks of the user a sync moved: each as the coin that is gone,
-- then the coin that took its lock
locksMovedOf :: Response -> Either String [(OutPoint, OutPoint)]
locksMovedOf (ResponseSync results _ _ _ _) = Right (concatMap syncResLocksMoved results)
locksMovedOf other = Left (show other)

-- | What recover found of a seed: the index of its wallet, if it has one
-- now, and the indexes of the portfolios it created
recoveredOf :: Response -> Either String (Maybe Natural, [Natural])
recoveredOf (ResponseRecover _ _ walletM created _ _ _ _ _ _ _) = Right (walletShownIndex <$> walletM, created)
recoveredOf other = Left (show other)

-- | The networks recover names as searched, by their names
searchedOf :: Response -> Either String [String]
searchedOf (ResponseRecover searched _ _ _ _ _ _ _ _ _ _) = Right ((.name) <$> searched)
searchedOf other = Left (show other)

-- | The networks recover left out, each with the failure of its store, as
-- it prints them after "left out"
leftOutOf :: Response -> Either String [(String, Text)]
leftOutOf (ResponseRecover _ _ _ _ _ _ _ _ leftOut _ _) = Right [(net.name, Text.pack (failureText failure)) | (net, failure) <- leftOut]
leftOutOf other = Left (show other)

-- | The networks recover left out, each with the kind of the failure of
-- its store: its reason, if it has one, as the answer gives it
leftOutKindsOf :: Response -> Either String [(String, FailureKind)]
leftOutKindsOf (ResponseRecover _ _ _ _ _ _ _ _ leftOut _ _) = Right [(net.name, failureKind failure) | (net, failure) <- leftOut]
leftOutKindsOf other = Left (show other)

-- | The funds recover found at paths hw cannot spend from: the network,
-- the kind and the path of each account, how many of its addresses were
-- used, and what they hold in satoshis
unspendableOf :: Response -> Either String [(String, Text, String, Natural, Word64)]
unspendableOf (ResponseRecover _ _ _ _ _ elsewhere _ _ _ _ _) =
  Right [(net.name, foreignKindName (foreignKind funds), pathToStr (foreignPath net funds), foreignUsed funds, foreignBalance funds) | (net, funds) <- elsewhere]
unspendableOf other = Left (show other)

-- | Whether recover says that it did not search the bip44 accounts of
-- Bitcoin on bch
bitcoinAccountsNotSearchedOf :: Response -> Either String Bool
bitcoinAccountsNotSearchedOf (ResponseRecover _ _ _ _ _ _ bitcoinLeftOut _ _ _ _) = Right bitcoinLeftOut
bitcoinAccountsNotSearchedOf other = Left (show other)

-- | The wallets importwallet answers for, each by its index, with whether
-- it created the wallet
walletsImportedOf :: Response -> Either String [(Natural, Bool)]
walletsImportedOf (ResponseImport report _) =
  Right [(walletImportIndex w, walletImportCreated w) | w <- reportWallets report]
walletsImportedOf other = Left (show other)

-- | The portfolios importwallet answers for, each by the index of its
-- wallet and its own, with whether it created the portfolio, whole, or
-- found it in the database
portfoliosImportedOf :: Response -> Either String [(Natural, Natural, Bool)]
portfoliosImportedOf (ResponseImport report _) =
  Right
    [ (walletImportIndex w, portfolioImportIndex p, portfolioImportCreated p)
    | w <- reportWallets report,
      p <- walletImportPortfolios w
    ]
portfoliosImportedOf other = Left (show other)

-- | The accounts importwallet added to the database, with the portfolios
-- it created
addedAccountsOf :: Response -> Either String [AccountRef]
addedAccountsOf (ResponseImport report _) = Right [ref | AccountAdded ref <- reportAccounts report]
addedAccountsOf other = Left (show other)

-- | The key records importwallet left aside, by the start of their key,
-- each with the reason
leftAsideOf :: Response -> Either String [(Text, Text)]
leftAsideOf (ResponseImport report _) = Right [(key, why) | AccountLeftAside key why <- reportAccounts report]
leftAsideOf other = Left (show other)

-- | How many labels importwallet set: on addresses, and on transactions,
-- each portfolio counting once
labelsSetOf :: Response -> Either String (Natural, Natural)
labelsSetOf (ResponseImport report _) = Right (reportAddressLabels report, reportTxLabels report)
labelsSetOf other = Left (show other)

-- | Where the address, the transaction or the payment of an answer is: its
-- portfolio and its network
placeOf :: Response -> Either String Place
placeOf = \case
  ResponseAddress ref _ _ _ _ _ _ -> Right (accountRefPlace ref)
  ResponseDerivedAddr ref _ _ -> Right (accountRefPlace ref)
  ResponseTx held _ -> Right (placedAt held)
  ResponseSentPending held _ _ -> Right (placedAt held)
  ResponsePrepared (On net prepared) _ -> Right (Place (preparedPortfolio prepared) (AnyNetwork net))
  ResponseSweep (On net Swept {sweptPortfolio = Just ref}) _ -> Right (Place ref (AnyNetwork net))
  other -> Left (show other)

-- | The account of the address an answer shows: its portfolio, its
-- network and its type
accountRefOf :: Response -> Either String AccountRef
accountRefOf = \case
  ResponseAddress ref _ _ _ _ _ _ -> Right ref
  ResponseDerivedAddr ref _ _ -> Right ref
  other -> Left (show other)

-- | The addresses of an answer, with their labels, the sections of a
-- listing one after the other
addressesOf :: Response -> Either String [(Text, Text)]
addressesOf (ResponseAddress _ addr _ _ _ _ _) = Right [(addressViewAddress addr, addressViewLabel addr)]
addressesOf (ResponseAddresses groups) = Right [(addressViewAddress addr, addressViewLabel addr) | g <- groups, (addr, _, _) <- groupRows g]
addressesOf other = Left (show other)

-- | The addresses of a listing, each with what hw knows of its funds:
-- the totals of its coins, what they are worth and what it can spend of
-- them now, or that its pool was never synced
addressFundsOf :: Response -> Either String [(Text, AddressFunds)]
addressFundsOf (ResponseAddresses groups) = Right [(addressViewAddress addr, funds) | g <- groups, (addr, funds, _) <- groupRows g]
addressFundsOf other = Left (show other)

-- | The addresses of a listing section by section: each section by its
-- account, with its addresses and their labels
addressGroupsOf :: Response -> Either String [(AccountRef, [(Text, Text)])]
addressGroupsOf (ResponseAddresses groups) =
  traverse (\g -> maybe (Left "A group of addresses of no one account") (\ref -> Right (ref, [(addressViewAddress addr, addressViewLabel addr) | (addr, _, _) <- groupRows g])) (groupAccountRef g)) groups
addressGroupsOf other = Left (show other)

-- | The address that show derives at a path the wallet does not hold, cut,
-- with its middle hidden: no address, so not one of 'addressesOf'
cutAddressOf :: Response -> Either String Text
cutAddressOf (ResponseDerivedAddr _ _ cut) = Right cut
cutAddressOf other = Left (show other)

-- | The transactions of the history, each by its id, with its label, the
-- sections of the listing one after the other
historyLabels :: Response -> Either String [(String, Text)]
historyLabels (ResponseTxs groups) =
  Right [(Text.unpack (txHashToHex (chainTxid status)), txInfoLabel info) | ListedTx info _ <- listedRows groups, OnChain status <- [txInfoStatus info]]
historyLabels other = Left (show other)

-- | The answer of label for a transaction: each portfolio that holds it,
-- by where it is, with the label of the transaction
labelledOf :: Response -> Either String [(Place, Text)]
labelledOf (ResponseLabelledTxs _ held _) = Right [(placedAt value, txInfoLabel (placedInfo value)) | value <- held]
labelledOf other = Left (show other)

-- | A transaction as show answers with it, as each portfolio that holds it
-- sees it: where, and what the transaction adds to the portfolio there,
-- or takes from it when negative
heldTxsOf :: Response -> Either String [(Place, Integer)]
heldTxsOf (ResponseHeldTxs held _) = Right [(placedAt value, summaryAmount (txInfoSummary (placedInfo value))) | value <- held]
heldTxsOf other = Left (show other)

-- | The coins of an answer, the sections of a listing one after the
-- other: outpoint, value, confirmations, lock, and whether the builder may
-- spend it now
coinsShown :: Response -> Either String [(OutPoint, Word64, Natural, Maybe CoinLock, Bool)]
coinsShown = coinRowsOf (\c -> (c.jsonCoinOutpoint, c.jsonCoinValue, c.jsonCoinConfirmations, c.jsonCoinLock, c.jsonCoinSpendable))

-- | The coins of an answer with the label each shows, that of the
-- transaction that paid it
coinLabelsShown :: Response -> Either String [(OutPoint, Text)]
coinLabelsShown = coinRowsOf (\c -> (c.jsonCoinOutpoint, c.jsonCoinTxLabel))

-- | The coins of an answer, each with the network of its section
coinNetworksOf :: Response -> Either String [(String, OutPoint)]
coinNetworksOf (ResponseCoins groups) = Right [(net.name, c.jsonCoinOutpoint) | On net (GroupOf g) <- groups, c <- groupRows g]
coinNetworksOf (ResponseCoin _ (On net c) _) = Right [(net.name, (placedValue c).jsonCoinOutpoint)]
coinNetworksOf other = Left (show other)

-- | The coins of an answer, each with the path of its address in the
-- portfolio, which names the type of its account
coinPathsOf :: Response -> Either String [(OutPoint, Maybe PoolPath)]
coinPathsOf = coinRowsOf (\c -> (c.jsonCoinOutpoint, c.jsonCoinPath))

-- | What the function reads of each row of an answer of coins, every
-- section together
coinRowsOf :: (forall n. JsonCoin n -> r) -> Response -> Either String [r]
coinRowsOf field (ResponseCoins groups) = Right [field coin | On _ (GroupOf g) <- groups, coin <- groupRows g]
coinRowsOf field (ResponseCoin _ (On _ coin) _) = Right [field (placedValue coin)]
coinRowsOf _ other = Left (show other)

-- | The coins preparetx or preparesendall leaves in the portfolio, as its
-- answer lists them: outpoint, value and why
leftOf :: Response -> Either String [(OutPoint, Word64, LeftReason)]
leftOf (ResponsePrepared (On _ prepared) _) = Right [(jsonCoinOutpoint c.leftCoin, jsonCoinValue c.leftCoin, c.leftCoinReason) | c <- preparedLeft prepared]
leftOf other = Left (show other)

-- | The coins a sweep just prepared leaves at their addresses, on the
-- network of the sweep: none in another answer
unsweptOf :: (HwNetwork n) => Network n -> Response -> [UnsweptCoin n]
unsweptOf net = \case
  ResponseSweep swept _ -> sweptLeft (valueOn net swept)
  _ -> []

-- | The transaction of an answer, of a portfolio or outside the wallet,
-- on any network ('infoOnBitcoin')
txOf :: Response -> IO (TxInfo 'Btc)
txOf (ResponseTx held _) = return (placedInfo held)
txOf (ResponseSentPending held _ _) = return (placedInfo held)
txOf (ResponsePrepared (On _ prepared) _) = return (infoOnBitcoin (preparedInfo prepared))
txOf (ResponseSweep (On _ swept) _) = return (infoOnBitcoin (sweptInfo swept))
txOf (ResponseOutsideTx (On _ info)) = return (infoOnBitcoin info)
txOf other = fail $ "Not a transaction: " <> show other

-- | A transaction of an answer with its addresses as those of the same
-- hashes on Bitcoin ('asBitcoin'), so that a spec compares them with the
-- addresses of the test wallet whatever the network of the answer. A spec
-- checks that network apart, with 'placeOf' or on the text hw prints.
infoOnBitcoin :: TxInfo n -> TxInfo 'Btc
infoOnBitcoin = infoWithAddresses asBitcoin

-- | The same, of a transaction of a portfolio
placedInfo :: On (Placed TxInfo) -> TxInfo 'Btc
placedInfo (On _ held) = infoOnBitcoin (placedValue held)

-- | The rows of an answer that lists transactions, the sections one after
-- the other
listedRows :: [On (GroupOf ListedTx)] -> [ListedTx 'Btc]
listedRows groups = [listed {listedTxInfo = infoOnBitcoin (listedTxInfo listed)} | On _ (GroupOf g) <- groups, listed <- groupRows g]

-- | The sync that followed the sending of an answer: each portfolio
-- synced with what it can spend, and why the sync did not go through,
-- when it did not
syncedAfterOf :: Response -> Either String ([(PortfolioRef, Word64)], Maybe Text)
syncedAfterOf = \case
  ResponseSentPending _ after _ -> Right (shown after)
  ResponseSentTx _ _ after -> Right (shown after)
  other -> Left (show other)
  where
    shown :: SyncAfter -> ([(PortfolioRef, Word64)], Maybe Text)
    shown after = ([(placePortfolio (syncResPlace res), syncResSpendable res) | res <- after.syncedAfter], after.notSyncedAfter)

-- | The transactions of an answer, the sections of a listing one after the
-- other: type, amount, and confirmations once on the chain
txsOf :: Response -> Either String [(TxType, Integer, Maybe Natural)]
txsOf (ResponseTxs groups) = Right (txRow . listedTxInfo <$> listedRows groups)
txsOf (ResponsePendingTxs _ held) = Right (txRow . placedInfo <$> held)
txsOf other = Left (show other)

-- | A transaction as 'txsOf' gives it
txRow :: TxInfo 'Btc -> (TxType, Integer, Maybe Natural)
txRow i = (summaryType (txInfoSummary i), summaryAmount (txInfoSummary i), confirmations (txInfoStatus i))
  where
    confirmations (OnChain status) = Just (chainConfirmations status)
    confirmations (Pending _) = Nothing

-- | The words of tags as an answer shows them
namesOf :: [ShownTag] -> [Text]
namesOf = map (tagText . shownTag)

-- | The tags of a transaction, its own and not those of its addresses, as
-- an answer shows them: in the order of the alphabet
ownTagsOf :: TxInfo 'Btc -> [Text]
ownTagsOf = namesOf . txOwnTags . txInfoTags

-- | The tags of an address of the wallet a transaction spends from or
-- pays, as an answer shows them beside it: none for an address without
-- tags
addressTagsIn :: TxInfo 'Btc -> Address 'Btc -> [Text]
addressTagsIn info addr = namesOf (Map.findWithDefault [] addr (txAddressTags (txInfoTags info)))

-- | The addresses of an answer, each with its tags
addressTagsOf :: Response -> Either String [(Text, [Text])]
addressTagsOf (ResponseAddress _ addr _ tags _ _ _) = Right [(addressViewAddress addr, namesOf tags)]
addressTagsOf (ResponseAddresses groups) = Right [(addressViewAddress addr, namesOf tags) | g <- groups, (addr, _, tags) <- groupRows g]
addressTagsOf other = Left (show other)

-- | The tags of each transaction of an answer, its own
txTagsOf :: Response -> Either String [[Text]]
txTagsOf = \case
  ResponseTxs groups -> Right (ownTagsOf . listedTxInfo <$> listedRows groups)
  ResponsePendingTxs _ held -> Right (ownTagsOf . placedInfo <$> held)
  ResponseLabelledTxs _ held _ -> Right (ownTagsOf . placedInfo <$> held)
  other -> Left (show other)

-- | The tags an answer of tags lists: each with the name of its colour,
-- and how many addresses and transactions have it
tagUsesOf :: Response -> Either String [(Text, Maybe Text, Natural, Natural)]
tagUsesOf (ResponseTags uses) =
  Right [(tagText (shownTag use.tagUseTag), colorName <$> shownTagColor use.tagUseTag, use.tagUseAddresses, use.tagUseTxs) | use <- uses]
tagUsesOf other = Left (show other)

-- | The tags an answer of tags lists, each with whether it locks its
-- coins
tagLocksOf :: Response -> Either String [(Text, Bool)]
tagLocksOf (ResponseTags uses) = Right [(tagText (shownTag use.tagUseTag), use.tagUseLocksCoins) | use <- uses]
tagLocksOf other = Left (show other)

-- | The balance of its portfolio on its network after each transaction
-- txs lists
txBalancesOf :: Response -> Either String [Maybe Integer]
txBalancesOf (ResponseTxs groups) = Right (listedTxBalance <$> listedRows groups)
txBalancesOf other = Left (show other)

-- | The transactions of a listing that are dead, replaced or dropped from
-- the network, each by its txid, the sections of the listing one after
-- the other
deadTxsOf :: Response -> Either String [TxHash]
deadTxsOf (ResponseTxs groups) =
  Right [chainTxid status | listed <- listedRows groups, OnChain status <- [txInfoStatus (listedTxInfo listed)], chainDead status]
deadTxsOf other = Left (show other)

-- | The id of a signed transaction, as typed
txidOf :: TxInfo 'Btc -> IO String
txidOf info = case txInfoStatus info of
  Pending status | Just tid <- pendingTxid status -> return $ Text.unpack (txHashToHex tid)
  OnChain status -> return $ Text.unpack (txHashToHex (chainTxid status))
  _ -> fail "The transaction is not signed"

-- | The fee of a transaction
feeOf :: TxInfo 'Btc -> Natural
feeOf = summaryFee . txInfoSummary

-- | The state of a transaction in preparation: signed, and online
pendingState :: TxInfo 'Btc -> Maybe (Bool, Bool)
pendingState info = case txInfoStatus info of
  Pending status -> Just (pendingSigned status, pendingOnline status)
  OnChain _ -> Nothing

-- | When the wallet started holding a transaction in preparation, or none
-- for one it does not hold
createdOf :: TxInfo 'Btc -> Maybe UTCTime
createdOf info = case txInfoStatus info of
  Pending status -> pendingCreated status
  OnChain _ -> Nothing

-- | The nosigHash of a transaction in preparation, as typed
nosigOf :: TxInfo 'Btc -> IO String
nosigOf info = case txInfoStatus info of
  Pending status -> return $ Text.unpack (txHashToHex (pendingNosigHash status))
  OnChain _ -> fail "The transaction is not in preparation"

-- | What a transaction pays to the outputs of other wallets
paidToOthers :: TxInfo 'Btc -> Map.Map (Address 'Btc) Natural
paidToOthers = summaryOtherOutputs . txInfoSummary

-- | What a transaction pays to the outputs of the portfolio
paidToWallet :: TxInfo 'Btc -> Map.Map (Address 'Btc) Natural
paidToWallet = fmap myOutputsValue . summaryMyOutputs . txInfoSummary

-- | What a transaction spends from the portfolio, by address
spentFromWallet :: TxInfo 'Btc -> Map.Map (Address 'Btc) Natural
spentFromWallet = fmap myInputsValue . summaryMyInputs . txInfoSummary

-- | The paths of the portfolio's addresses in a transaction, those it
-- spends from and those it pays, each with the type of its account
walletPathsOf :: TxInfo 'Btc -> Map.Map (Address 'Btc) PoolPath
walletPathsOf info = Map.union (myInputsPath <$> summaryMyInputs summary) (myOutputsPath <$> summaryMyOutputs summary)
  where
    summary = txInfoSummary info

-- | The labels of the portfolio's addresses in a transaction, those it
-- spends from and those it pays, by address
addressLabelsOf :: TxInfo 'Btc -> Map.Map (Address 'Btc) Text
addressLabelsOf info = Map.union (myInputsLabel <$> summaryMyInputs summary) (myOutputsLabel <$> summaryMyOutputs summary)
  where
    summary = txInfoSummary info

-- | What a transaction spends and pays: its outpoints, and its outputs by
-- amount, with their addresses
spendsAndPays :: Tx 'Btc -> ([OutPoint], [(Word64, Either String (Address 'Btc))])
spendsAndPays tx = ((.outpoint) <$> tx.inputs, sortOn fst [(out.value.get, scriptToAddressBS out.script) | out <- tx.outputs])

-- | The two accounts of portfolio0 of the test wallet on Bitcoin, the
-- first account of the second wallet, and the bip44 account of portfolio1
-- of the test wallet, as the derivation records of their files name their
-- keys
mainFileAccount, segwitFileAccount, otherFileAccount, portfolio1FileAccount :: FileAccount
mainFileAccount = FileAccount testAccountPub Bip44 "m/44'/0'/0'" testFingerprint (AnyNetwork btc)
segwitFileAccount = FileAccount testSegwitAccountPub Bip84 "m/84'/0'/0'" testFingerprint (AnyNetwork btc)
otherFileAccount = FileAccount (fromMaybe (error "otherFileAccount") (xPubImport btc testAccountXPub2)) Bip44 "m/44'/0'/0'" testFingerprint2 (AnyNetwork btc)
portfolio1FileAccount = FileAccount (fromMaybe (error "portfolio1FileAccount") (xPubImport btc testAccountXPub1)) Bip44 "m/44'/0'/1'" testFingerprint (AnyNetwork btc)

-- | The transaction file at the path, as hw wrote it: a PSBT, read with
-- the paths of portfolio0 of the test wallet on Bitcoin, both of its
-- accounts, or of the second wallet's
readTxFile :: FilePath -> IO (TxFile 'Btc)
readTxFile file = do
  bytes <- BS.readFile file
  either (\reason -> fail ("Not a transaction file: " <> file <> ": " <> reason)) return $
    fmap (valueOn btc) . psbtTxFile @'Btc Nothing [[mainFileAccount, segwitFileAccount], [otherFileAccount]] =<< decodePsbt bytes

-- | Write the signing data of a transaction at the path, as hw writes a
-- file: a PSBT on Bitcoin, with the keys of the two accounts of
-- portfolio0 of the test wallet in its derivation records, and without
-- labels
writeTxFile :: FilePath -> TxSignData 'Btc -> IO ()
writeTxFile file tsd = BS.writeFile file . encodePsbt =<< psbtOnBitcoin tsd

-- | Write the signing data of a transaction at the path as a file of
-- another wallet names it: the PSBT of 'writeTxFile' without the field of
-- hw that names the network
writeOtherWalletTxFile :: FilePath -> TxSignData 'Btc -> IO ()
writeOtherWalletTxFile file tsd = do
  psbt <- psbtOnBitcoin tsd
  let globals = Map.delete (proprietaryKey (Proprietary hwIdentifier networkField BS.empty)) psbt.globals
  BS.writeFile file (encodePsbt (Psbt psbt.version psbt.unsignedTx globals psbt.inputs psbt.outputs))

-- | The PSBT of the signing data on Bitcoin, with the keys of the two
-- accounts of portfolio0 of the test wallet, as 'writeTxFile' writes it
psbtOnBitcoin :: TxSignData 'Btc -> IO (Psbt 'Btc)
psbtOnBitcoin = psbtOfAccounts [mainFileAccount, segwitFileAccount]

-- | The path of a receiving address and of a change address of a bip44
-- account, by its index: \/0\/i and \/1\/i
receivingPath, changePath :: Word32 -> PoolPath
receivingPath = legacyPath . (Deriv :/ idx 0 :/) . testIndex
changePath = legacyPath . (Deriv :/ idx 1 :/) . testIndex

-- | A small number as an index of a path
testIndex :: Word32 -> PathIndex
testIndex = fromMaybe (error "testIndex") . pathIndex

-- | The PSBT of the signing data on Bitcoin, with the keys of the accounts
-- given in its derivation records
psbtOfAccounts :: [FileAccount] -> TxSignData 'Btc -> IO (Psbt 'Btc)
psbtOfAccounts accounts tsd = expectRight (txFilePsbt accounts (TxFile (Just btc) tsd Map.empty Map.empty))

-- | Import signing data into a home, from a file with the keys of the
-- accounts given, as importtx takes it: the nosigHash of the transaction,
-- which the home then holds as pending
importedFile :: [FileAccount] -> FilePath -> TxSignData 'Btc -> IO String
importedFile accounts home tsd = do
  BS.writeFile (home </> "imported.psbt") . encodePsbt =<< psbtOfAccounts accounts tsd
  nosigOf =<< txOf =<< answer home ["importtx", home </> "imported.psbt"] []

{- Payments and chains -}

-- | A payment of 50000 satoshis from another wallet to the first receiving
-- address of the bip44 account of portfolio0 of the test wallet on btc
payment :: Tx 'Btc
payment = fundingTx 1 [(externalAddr 0, 50000)]

-- | What the payment of 20000 satoshis to the other wallet spends and
-- pays, as the store sees it once sent at 10 satoshis a byte: the coin of
-- the payment to the wallet, and 27740 of change. The transaction of one
-- input and two outputs is 226 bytes, so the fee is 2260, and the change
-- 50000 - 20000 - 2260 = 27740.
paymentSent :: ([OutPoint], [(Word64, Either String (Address 'Btc))])
paymentSent = ([OutPoint (txHash payment) 0], [(20000, Right (otherAddr 0)), (27740, Right (internalAddr 0))])

-- | A chain whose block 800000 holds the payment, two blocks below its best
paidChain :: Chain
paidChain = Chain 800002 [(payment, Just 800000)]

-- | A chain whose block 800000 holds @n@ payments of 1000 satoshis to the
-- first receiving address, one coin each, two blocks below its best
manyCoins :: Word8 -> Chain
manyCoins n = Chain 800002 [(fundingTx i [(externalAddr 0, 1000)], Just 800000) | i <- [1 .. n]]

-- | A chain whose block 800000 holds one payment of 5000 satoshis to
-- each of the 10 receiving addresses of the test wallet, 50000 in all. A payment that
-- spends many of these coins has a long @From@ list, which names each
-- address once.
coinsAtManyAddresses :: Chain
coinsAtManyAddresses = Chain 800002 [(fundingTx 1 [(externalAddr i, 5000) | i <- [0 .. 9]], Just 800000)]

-- | The payment the wallet makes from the coin of 'payment': 40000
-- satoshis to an address of another wallet,
-- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, and 9000 of change to the first
-- change address of the account, 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn.
-- The fee is 50000 - 40000 - 9000 = 1000.
paymentSpent :: Tx 'Btc
paymentSpent = spendingTx [(txHash payment, 0)] [(otherAddr 0, 40000), (internalAddr 0, 9000)]

-- | The paid chain with that payment of the wallet in block 800001, one
-- block below its best
spentChain :: Chain
spentChain = Chain 800002 [(payment, Just 800000), (paymentSpent, Just 800001)]

-- | The paid chain with a transaction of the wallet in block 800001 that
-- spends the coin of 'payment', 50000 satoshis at /0/0, and pays the
-- outputs given, in their order. What they leave of the 50000 is the fee.
-- 'spentChain' is such a chain.
chainSpending :: [(Address 'Btc, Natural)] -> Chain
chainSpending outputs = Chain 800002 [(payment, Just 800000), (spendingTx [(txHash payment, 0)] outputs, Just 800001)]

-- | The same payment of portfolio0, with its 40000 going to the first
-- receiving address of portfolio1 of the same wallet,
-- 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo
paymentToPortfolio1 :: Tx 'Btc
paymentToPortfolio1 = spendingTx [(txHash payment, 0)] [(account1Addr, 40000), (internalAddr 0, 9000)]

-- | The paid chain with that payment between the two portfolios in
-- block 800001
paidToPortfolio1Chain :: Chain
paidToPortfolio1Chain = Chain 800002 [(payment, Just 800000), (paymentToPortfolio1, Just 800001)]

-- | The paid chain with that payment between the two portfolios in the
-- mempool: no block has it yet
transferWaitsChain :: Chain
transferWaitsChain = Chain 800002 [(payment, Just 800000), (paymentToPortfolio1, Nothing)]

-- | Run a test in a home whose portfolio0 has that waiting payment, and
-- whose portfolio1, which it pays, does not. 'syncedTwoPortfolios' comes
-- first, on the paid chain. The payment then comes, and the store fails
-- when the next sync asks about the address of portfolio1, after it read
-- portfolio0. It fails from then on.
withTransferReadByPayer :: (FilePath -> IO a) -> IO a
withTransferReadByPayer test =
  withChainFailingAt "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo" paidChain $ \home chain failAtPortfolio1 -> do
    syncedTwoPortfolios home
    writeIORef chain transferWaitsChain
    failAtPortfolio1
    failed <- hw home ["sync"] []
    failed.runExit `shouldBe` ExitFailure 1
    test home

-- | A chain with a coin of 50000 at the first receiving address of
-- portfolio1, 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo, in block 800000, and
-- the transaction given in block 800001
chainPaidByPortfolio1 :: Tx 'Btc -> Chain
chainPaidByPortfolio1 tx = Chain 800002 [(coinOfPortfolio1, Just 800000), (tx, Just 800001)]

-- | The coin of 50000 that portfolio1 spends in 'transferToLaterAddress'
-- and in 'paymentPartlyToLaterAddress'
coinOfPortfolio1 :: Tx 'Btc
coinOfPortfolio1 = fundingTx 1 [(account1Addr, 50000)]

-- | portfolio1 pays 49000 of its 50000 to the second receiving address of
-- portfolio0, 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg, with 1000 of fee
transferToLaterAddress :: Tx 'Btc
transferToLaterAddress = spendingTx [(txHash coinOfPortfolio1, 0)] [(externalAddr 1, 49000)]

-- | portfolio1 pays 40000 of its 50000 to that same address of portfolio0,
-- and 9000 to another wallet, at 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, with
-- 1000 of fee
paymentPartlyToLaterAddress :: Tx 'Btc
paymentPartlyToLaterAddress = spendingTx [(txHash coinOfPortfolio1, 0)] [(externalAddr 1, 40000), (otherAddr 0, 9000)]

-- | 'syncedTwoPortfolios', then portfolio0 gives out its second receiving
-- address, which 'transferToLaterAddress' already paid. The sync looked one
-- address past those given out, so it did not find that address: this is
-- what a payment past the gap meets. portfolio1 then has the payment, and
-- portfolio0 has the address and not the payment. Both reached the block
-- 800002. The configuration has its usual gap again afterwards.
addressGivenOutAfterSync :: FilePath -> IO ()
addressGivenOutAfterSync home = do
  setConfigKey home "gap" (Toml.Integer 1)
  syncedTwoPortfolios home
  removeConfigKey home "gap"
  void $ receiveWith home []

-- | The payment that portfolio0 makes from the coin of 'payment' to its own
-- third receiving address: 49000, with 1000 of fee
paymentToOwnLaterAddress :: Tx 'Btc
paymentToOwnLaterAddress = spendingTx [(txHash payment, 0)] [(externalAddr 2, 49000)]

-- | 'synced', then portfolio0 gives out its second and its third receiving
-- address. 'paymentToOwnLaterAddress' already paid the third, and the sync
-- looked at one address past the first, which is in use. portfolio0 then
-- has the payment, as one to somebody else, and the address it pays.
ownAddressGivenOutAfterSync :: FilePath -> IO ()
ownAddressGivenOutAfterSync home = do
  setConfigKey home "gap" (Toml.Integer 1)
  synced home
  removeConfigKey home "gap"
  replicateM_ 2 (receiveWith home [])

-- | A chain whose latest two blocks hold three transactions: one paying
-- the wallet, of 85 bytes and a fee of 1000 satoshis (11.76 per byte);
-- one of two outputs, of 119 bytes and 1000 satoshis (8.40 per byte); and
-- one spending the latter, of 85 bytes and 10000 satoshis (117.65 per
-- byte). The sizes follow from the serialization: 4 bytes of version, 41
-- per input, 34 per P2PKH output, 4 of lock time, and a count byte each
-- for the inputs and the outputs. Sorted by rate, the 289 bytes reach a
-- quarter within the 119 at 8.40, half within the next 85 at 11.76, and
-- nine tenths within the last 85 at 117.65: rounded up, 9, 12 and 118.
-- The transaction that pays the wallet is 'payment'.
feesChain :: Chain
feesChain =
  Chain
    800001
    [ (payment, Just 800000),
      (twoOutputs, Just 800001),
      (spendingTx [(txHash twoOutputs, 0)] [(otherAddr 2, 50000)], Just 800001)
    ]
  where
    twoOutputs = fundingTx 2 [(otherAddr 1, 60000), (otherAddr 1, 70000)]

-- | A chain whose block 800000 pays 50000 to the address
chainPaying :: Address n -> Chain
chainPaying addr = confirmedChain (fundingTx 1 [(addr, 50000)])

-- | A chain whose block 800000 holds two payments whose txids share their
-- short id, 61ecd188. One pays 42720 satoshis to the first receiving
-- address of portfolio0:
-- 61ecd1881ba374b36e5476bdadccd2c625bf9ff486cb8196ee4909f304e6fa51. The
-- other pays 17008 to the first receiving address of portfolio1,
-- account1Addr:
-- 61ecd188f00503cb0e11cfd351e5934e45ec7894bb048c903bb86b2cca75d36e. The
-- amounts were searched for until the first 8 digits of the two txids
-- matched. Each payment has one output, so the two coins share their
-- short id and their index too: 61ecd188:0.
shortIdClashChain :: Chain
shortIdClashChain =
  Chain
    800002
    [ (fundingTx 1 [(externalAddr 0, 42720)], Just 800000),
      (fundingTx 2 [(account1Addr, 17008)], Just 800000)
    ]

-- | A payment of 30000 satoshis from another wallet to the second
-- receiving address of the same account
newerPayment :: Tx 'Btc
newerPayment = fundingTx 10 [(externalAddr 1, 30000)]

-- | The paid chain with the newer payment in its best block, 800002: the
-- coin of 50000 has 3 confirmations, and the coin of 30000 has 1
olderAndNewerChain :: Chain
olderAndNewerChain = Chain 800002 [(payment, Just 800000), (newerPayment, Just 800002)]

-- | Coins of 50000 and 30000 satoshis at the first receiving address of
-- the same account
twoCoinsTx :: Tx 'Btc
twoCoinsTx = fundingTx 5 [(externalAddr 0, 50000), (externalAddr 0, 30000)]

-- | The same coins, and dust coins of 1200, 900 and 546 satoshis
dustCoinsTx :: Tx 'Btc
dustCoinsTx = fundingTx 6 [(externalAddr 0, 50000), (externalAddr 0, 30000), (externalAddr 0, 1200), (externalAddr 0, 900), (externalAddr 0, 546)]

-- | Coins of 50000 satoshis at the first receiving address of the same
-- account, and 30000 at the second
twoAddressesTx :: Tx 'Btc
twoAddressesTx = fundingTx 7 [(externalAddr 0, 50000), (externalAddr 1, 30000)]

-- | Coins of both types of portfolio0 of the test wallet on btc: 50000
-- satoshis at the first receiving address of its bip44 account, output 0,
-- and 30000 at the first receiving address of its bip84 account,
-- bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc, output 1
bothTypesTx :: Tx 'Btc
bothTypesTx = fundingTx 12 [(externalAddr 0, 50000), (segwitExternalAddr 0, 30000)]

-- | A payment from another wallet to two portfolios of the test wallet: 50000
-- satoshis to the first receiving address of the bip44 account of
-- portfolio0 on btc, and 30000 to that of portfolio1,
-- 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo
twoPortfoliosTx :: Tx 'Btc
twoPortfoliosTx = fundingTx 3 [(externalAddr 0, 50000), (account1Addr, 30000)]

-- | A coin of 50000 satoshis at the first receiving address of the bip44
-- account of portfolio0 of the test wallet on Bitcoin Cash
cashCoinTx :: Tx 'Btc
cashCoinTx = retypedTx (fundingTx 8 [(bchExternalAddr, 50000)])

-- | The first change address of the bip44 account of portfolio0 of the
-- test wallet on Bitcoin Cash, m/44'/145'/0'/1/0, in the legacy form,
-- derived apart from hw (see TEST-CHANGES, the transaction modules)
cashChangeAddr :: Address 'Btc
cashChangeAddr = testAddress "1Eb2U8LPm71fMhgL5EF2fg4UktNkuGY6ia"

-- | A coin of 50000 satoshis at the first receiving address of the bip44
-- account of portfolio0 on the test networks of Bitcoin,
-- mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih, which btctest and btctest4 share
testnetCoinTx :: Tx 'Btc
testnetCoinTx = retypedTx (fundingTx 13 [(testnetExternalAddr, 50000)])

-- | A chain whose block 800000 holds the transaction, two blocks below its
-- best
confirmedChain :: Tx n -> Chain
confirmedChain tx = Chain 800002 [(retypedTx tx, Just 800000)]

-- | The key of the Bitcoin wiki's "Wallet import format" page, in WIF for
-- its compressed public key, and the address of that key, computed with
-- test/data/message-signing/tools/btc.py
wikiKeyWif :: Text
wikiKeyWif = "KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617"

wikiAddr :: Address 'Btc
wikiAddr = testAddress "1LoVGDgRs9hTfTNJNuXKSpywcbdvwRXpmK"

-- | A transaction that pays the address of the wiki key twice: 50000
-- satoshis in output 0, and 30000 satoshis that hold tokens of Bitcoin
-- Cash in output 1
keyTokenFunding :: Tx 'Btc
keyTokenFunding = holdingTokens 1 $ fundingTx 9 [(wikiAddr, 50000), (wikiAddr, 30000)]

-- | The key of the number 1, in WIF for its compressed public key, and
-- the address of that key: a key of no coin of the chains of the old key
otherKeyWif :: Text
otherKeyWif = "KwDiBf89QgGbjEhKnhXJuH7LrciVrZi3qYjgd9M7rFU73sVHnoWn"

-- | The private keys of the numbers 1, 2, 3 and so on, as many as asked,
-- in WIF on btc with compressed public keys: a long list to paste, of
-- keys that hold nothing. Each is 52 characters. The first one is
-- 'otherKeyWif'.
numberedKeyWifs :: Int -> [Text]
numberedKeyWifs count = [toWif btc (wrapSecKey True (numbered n)) | n <- [1 .. count]]
  where
    numbered n = fromMaybe (error "numberedKeyWifs") (secKey (BS.replicate 30 0 <> BS.pack [fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]))

-- | Whether a text shows a part of one of the secrets: 8 of its
-- characters in a row. A terminal that echoes a part of a paste shows
-- pieces of lines, and not whole lines.
showsPartOf :: Text -> [Text] -> Bool
showsPartOf shown secrets = or [part `Text.isInfixOf` shown | secret <- secrets, part <- parts secret]
  where
    parts secret = [Text.take 8 (Text.drop from secret) | from <- [0 .. Text.length secret - 8]]

otherKeyAddr :: Address 'Btc
otherKeyAddr = testAddress "1BgGZ9tcN4rm9KBzDn7KprQz87SZ26SAMH"

-- | A coin of 30000 satoshis at the address of the key
oldCoin :: Tx 'Btc
oldCoin = fundingTx 2 [(wikiAddr, 30000)]

-- | A chain whose block 800000 holds the coin of the key
oldKeyChain :: Chain
oldKeyChain = Chain 800002 [(oldCoin, Just 800000)]

-- | The address of the uncompressed public key of the same key, as an old
-- paper wallet has it, computed the same way
wikiUncompressedAddr :: Address 'Btc
wikiUncompressedAddr = testAddress "1GAehh7TsJAHuUAeKZcXf5CnwuGuGgyX2S"

-- | A chain whose block 800000 holds a coin of 30000 satoshis at the
-- address of the uncompressed public key of the key
uncompressedKeyChain :: Chain
uncompressedKeyChain = Chain 800002 [(fundingTx 2 [(wikiUncompressedAddr, 30000)], Just 800000)]

-- | What the wallet pays its landlord from the coin of 'payment': 40000
-- satoshis to 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ, and 9000 of change to
-- its first change address. The fee is 50000 - 40000 - 9000 = 1000.
rentPayment :: Tx 'Btc
rentPayment = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000), (internalAddr 0, 9000)]

-- | Four payments from another wallet: 30000 satoshis to the second
-- receiving address, 25000 to the third, 15000 to the fourth and 20000 to
-- the fifth
invoicePayment, savingsPayment, refundPayment, unconfirmedPayment :: Tx 'Btc
invoicePayment = fundingTx 21 [(externalAddr 1, 30000)]
savingsPayment = fundingTx 22 [(externalAddr 2, 25000)]
refundPayment = fundingTx 23 [(externalAddr 3, 15000)]
unconfirmedPayment = fundingTx 24 [(externalAddr 4, 20000)]

-- | A chain with a history of six payments, five received and one made.
-- After each, from the oldest, the wallet holds 50000, then 50000 - 41000
-- = 9000, then 39000, 64000, 79000 and 99000. The last one is in no block.
ledgerChain :: Chain
ledgerChain =
  Chain
    800002
    [ (payment, Just 800000),
      (rentPayment, Just 800001),
      (invoicePayment, Just 800001),
      (savingsPayment, Just 800002),
      (refundPayment, Just 800002),
      (unconfirmedPayment, Nothing)
    ]

-- | One payment to five receiving addresses of portfolio0, 60000, 50000,
-- 40000, 30000 and 20000 satoshis, which are 200000 in all, and 25000 to
-- the first receiving address of portfolio1
fiveCoinsTx :: Tx 'Btc
fiveCoinsTx =
  fundingTx 20 $
    [(externalAddr i, amount) | (i, amount) <- zip [0 ..] [60000, 50000, 40000, 30000, 20000]] <> [(account1Addr, 25000)]

-- | A payment of 10000 satoshis that portfolio0 made with its coin of
-- 20000: 9000 of change at its first change address, and a fee of 1000
unminedPayment :: Tx 'Btc
unminedPayment = spendingTx [(txHash fiveCoinsTx, 4)] [(otherAddr 3, 10000), (internalAddr 0, 9000)]

-- | A payment of 29000 satoshis from the coin of 30000 of portfolio0, that
-- another computer with the same mnemonic made
rivalOfPending :: Tx 'Btc
rivalOfPending = spendingTx [(txHash fiveCoinsTx, 3)] [(otherAddr 5, 29000)]

-- | A chain whose block 800000 holds 'fiveCoinsTx', two blocks below its
-- best, with 'unminedPayment' in its mempool
pendingChain :: Chain
pendingChain = Chain 800002 [(fiveCoinsTx, Just 800000), (unminedPayment, Nothing)]

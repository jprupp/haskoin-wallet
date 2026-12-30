{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | QuickCheck generators for the wallet types, used by the property tests.
-- Generators for haskoin-core types come from "Haskoin.Util.Arbitrary".
module Haskoin.Wallet.Arbitrary where

import qualified Data.Map.Strict as Map
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Time (UTCTime, addDays, fromGregorian)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word
import Database.Persist.Sql (toSqlKey)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Util.Arbitrary hiding (arbitraryNetwork)
import Haskoin.Wallet.Activity
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Config (NetworkHost (..), Server (..))
import Haskoin.Wallet.Contacts (Contact (..), Holder (..))
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Backup (BackupsShown (..), CopiesShown (..))
import Haskoin.Wallet.Database.BestBlock (LastSync (..), Staleness (..))
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.File (DatabaseShown (..))
import Haskoin.Wallet.Database.PendingTx (Retag (..))
import Haskoin.Wallet.Database.Portfolio (AccountRef (..), ActiveAfter (..), Place (..), Placed (..), PortfolioRef (..), PortfolioShown (..), WalletShown (..))
import Haskoin.Wallet.Database.Tag (TagUse (..))
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, failureBecause, failureSaying, serverFailure)
import Haskoin.Wallet.Indexer.Address (indexerNetworks)
import Haskoin.Wallet.Indexer.Answer (IndexShown (..), IndexerAnswer (..), IndexerStatus (..), Runner (..), ServiceShown (..), SyncShown (..))
import Haskoin.Wallet.Keys (AccountKind (..), PoolPath (..), accountDeriv, networkKinds)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), portfolioNetworks)
import Haskoin.Wallet.Sync
import Haskoin.Wallet.Tags (ShownTag (..), Tag, readTag, tagColors)
import Haskoin.Wallet.Tx.FeeRates (FeeRates (..))
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Sweep (UnsweptCoin (..), UnsweptReason (..))
import Haskoin.Wallet.WalletFile (AccountImport (..), FileRecord (..), FileShown (..), FileTag (..), ImportReport (..), LabelImport (..), PortfolioImport (..), RecordFate (..), WalletImport (..))
import Haskoin.Wallet.WalletFile.Bip329 (Record (..))
import Numeric.Natural
import Test.QuickCheck
import qualified Toml

genNatural :: Test.QuickCheck.Gen Natural
genNatural = arbitrarySizedNatural

arbitraryText :: Gen Text
arbitraryText = cs <$> (arbitrary :: Gen String)

arbitraryPositive :: (Arbitrary a, Integral a) => Gen a
arbitraryPositive = abs <$> arbitrary

arbitraryNatural :: Gen Natural
arbitraryNatural = fromIntegral <$> (arbitraryPositive :: Gen Word64)

arbitraryBlockRef :: Gen Store.BlockRef
arbitraryBlockRef =
  oneof [a, b]
  where
    a = Store.BlockRef <$> arbitraryPositive <*> arbitraryPositive
    b = Store.MemRef <$> arbitrary

arbitraryDBAccount :: (HwNetwork n) => Network n -> Gen DBAccount
arbitraryDBAccount net =
  DBAccount
    <$> (toSqlKey <$> arbitraryPositive)
    <*> return (cs net.name)
    <*> elements [44, 84]
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> (xPubExport net <$> arbitraryXPubKey)
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryUTCTime

-- | A type of account
arbitraryKind :: Gen AccountKind
arbitraryKind = elements [Bip44, Bip84]

-- | How an answer names a portfolio: the indexes of its wallet and of the
-- portfolio
arbitraryPortfolioRef :: Gen PortfolioRef
arbitraryPortfolioRef = PortfolioRef <$> index <*> index
  where
    -- The index of a portfolio is a hardened step of a path: below 2^31
    index = fromIntegral <$> choose (0, 0x7fffffff :: Integer)

-- | A portfolio on the network
arbitraryPlace :: (HwNetwork n) => Network n -> Gen Place
arbitraryPlace net = (`Place` AnyNetwork net) <$> arbitraryPortfolioRef

-- | An account of a portfolio on the network, of a type the network has
arbitraryAccountRef :: (HwNetwork n) => Network n -> Gen AccountRef
arbitraryAccountRef net = AccountRef <$> arbitraryPlace net <*> elements (networkKinds net)

-- | The path of an address in a pool: the type of its account, and its
-- path there
arbitraryPoolPath :: Gen PoolPath
arbitraryPoolPath = PoolPath <$> arbitraryKind <*> arbitrarySoftPath

-- | A portfolio as portfolios shows it, with a few networks and accounts
arbitraryPortfolioView :: Gen PortfolioView
arbitraryPortfolioView =
  PortfolioView
    <$> arbitraryPortfolioRef
    <*> arbitrary
    <*> arbitraryText
    <*> arbitraryText
    <*> arbitraryFingerprint
    <*> arbitraryUTCTime
    <*> resize 3 (listOf arbitraryNetworkView)
    <*> arbitrary

arbitraryNetworkView :: Gen NetworkView
arbitraryNetworkView = do
  named@(AnyNetwork net) <- arbitraryNetwork
  NetworkView named
    <$> arbitraryMaybe arbitraryLastSync
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryNatural
    <*> resize 2 (listOf (arbitraryAccountKeys net))

-- | A last sync of a portfolio on a network
arbitraryLastSync :: Gen LastSync
arbitraryLastSync = LastSync <$> arbitraryUTCTime <*> (blockHashToHex <$> arbitraryBlockHash) <*> arbitrary <*> arbitraryUTCTime <*> elements [InMainChain, Stale]

arbitraryAccountKeys :: (HwNetwork n) => Network n -> Gen AccountKeys
arbitraryAccountKeys net = do
  kind <- arbitraryKind
  index <- choose (0, 1000 :: Integer)
  AccountKeys kind (accountDeriv kind net (fromIntegral index))
    <$> (xPubExport net <$> arbitraryXPubKey)
    <*> arbitraryText
    <*> arbitraryMaybe arbitraryText

-- | A group of a listing on the network, with its accounts and a few rows
arbitraryGroup :: (HwNetwork n) => Network n -> Gen row -> Gen (Group row)
arbitraryGroup net row =
  Group
    <$> arbitraryPlace net
    <*> resize 2 (listOf (AccountCounts <$> arbitraryKind <*> arbitraryNatural <*> arbitraryNatural))
    <*> arbitrary
    <*> resize 10 (listOf row)

-- | The path of an address on one of the two chains of an account: /0/i
-- or /1/i, with i below 2^31
arbitraryChainPath :: Gen SoftPath
arbitraryChainPath = chainPath <$> arbitrary <*> choose (0, 0x7fffffff)

-- | The text of an address of the network
arbitraryAddressText :: forall n. (HwNetwork n) => Network n -> Gen Text
arbitraryAddressText _ = addrToText <$> arbitraryAddress @n

-- | An address of the network, as an answer gives it
arbitraryAddressView :: (HwNetwork n) => Network n -> Gen AddressView
arbitraryAddressView net =
  AddressView
    <$> arbitrary
    <*> arbitraryPositive
    <*> arbitraryAddressText net
    <*> arbitraryText
    <*> arbitraryAddressBalance
    <*> arbitraryUTCTime

-- | The balance of the coins at an address: what can be spent now, what
-- pending transactions and the user lock, and what is not spendable yet
-- are parts of the total
arbitraryCoinBalance :: Gen CoinBalance
arbitraryCoinBalance = do
  spendable <- choose (0, 2100000000000000)
  lockedByTx <- choose (0, 2100000000000000)
  lockedByUser <- choose (0, 2100000000000000)
  lockedByTag <- choose (0, 2100000000000000)
  lockedByTokens <- choose (0, 2100000000000000)
  notYet <- choose (0, 2100000000000000)
  return $ CoinBalance (spendable + lockedByTx + lockedByUser + lockedByTag + lockedByTokens + notYet) spendable lockedByTx lockedByUser lockedByTag lockedByTokens

arbitraryAddressBalance :: Gen AddressBalance
arbitraryAddressBalance =
  AddressBalance
    <$> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive

arbitraryJsonCoin :: (HwNetwork n) => Gen (JsonCoin n)
arbitraryJsonCoin =
  JsonCoin
    <$> arbitraryOutPoint
    <*> arbitraryAddress
    <*> arbitraryPositive
    <*> arbitraryBlockRef
    <*> arbitraryNatural
    <*> arbitraryMaybe arbitraryCoinLock
    <*> arbitraryMaybe arbitraryTxHash
    <*> arbitrary
    <*> arbitrary
    <*> arbitraryText
    <*> arbitraryText
    <*> arbitraryShownTags
    <*> arbitrary
    <*> arbitraryMaybe (PoolPath <$> arbitraryKind <*> arbitraryChainPath)
    <*> arbitraryMaybe arbitraryUTCTime

-- | A tag: a word of the letters, digits and signs a tag is made of
arbitraryTag :: Gen Tag
arbitraryTag = do
  first <- elements (['a' .. 'z'] <> ['0' .. '9'])
  others <- resize 8 (listOf (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-_")))
  either error return (readTag (cs (first : others)))

-- | A tag as an answer shows it, with a colour or without
arbitraryShownTag :: Gen ShownTag
arbitraryShownTag = ShownTag <$> arbitraryTag <*> arbitraryMaybe (elements tagColors)

-- | The tags of an address or of a transaction in an answer: a few
arbitraryShownTags :: Gen [ShownTag]
arbitraryShownTags = resize 3 (listOf arbitraryShownTag)

-- | The change addresses of the network that followed an address tag or
-- untag was given with --with-change, which may be none
arbitraryChangeFollowed :: (HwNetwork n) => Network n -> Gen ChangeFollowed
arbitraryChangeFollowed net = do
  retag <- elements [AddTags, RemoveTags]
  rows <- resize 3 (listOf shown)
  -- Only tags that are put on stop somewhere
  stops <- if retag == AddTags then resize 2 (listOf stop) else return []
  return (ChangeFollowed retag rows stops)
  where
    shown = (,,) <$> arbitraryAddressView net <*> arbitraryAddressFunds <*> arbitraryShownTags
    stop = ChangeStop <$> shown <*> arbitraryShownTags <*> arbitraryTxHash <*> arbitraryMaybe shown

-- | What hw knows of the funds of an address: the totals of its coins,
-- or that its pool was never synced
arbitraryAddressFunds :: Gen AddressFunds
arbitraryAddressFunds = oneof [pure NotSynced, Holds <$> arbitraryCoinTotals]

-- | The totals of some coins: what they are worth, and what can be spent
-- of them, which is never more
arbitraryCoinTotals :: Gen CoinTotals
arbitraryCoinTotals = do
  spendable <- arbitraryPositive
  rest <- arbitraryPositive
  return (CoinTotals (spendable + rest) spendable)

-- | A tag with its uses, as tags lists it
arbitraryTagUse :: Gen TagUse
arbitraryTagUse = TagUse <$> arbitraryShownTag <*> arbitraryNatural <*> arbitraryNatural <*> arbitraryNatural <*> arbitrary

-- | The tags of a transaction: its own, those of some addresses of the
-- network, and those a listing was asked to keep
arbitraryTxTags :: (HwNetwork n) => Gen (TxTags n)
arbitraryTxTags =
  TxTags
    <$> arbitraryShownTags
    <*> (Map.fromList <$> resize 3 (listOf ((,) <$> arbitraryAddress <*> arbitraryShownTags)))
    <*> resize 3 (listOf arbitraryTag)

arbitraryCoinLock :: Gen CoinLock
arbitraryCoinLock = elements [LockedByTokens, LockedByTransaction, LockedByReplacement, LockedByUser, LockedByTag]

arbitraryLeftCoin :: (HwNetwork n) => Gen (LeftCoin n)
arbitraryLeftCoin = LeftCoin <$> arbitraryJsonCoin <*> elements leftReasons <*> resize 2 (listOf arbitraryTag)

-- | The labels of a few transactions, by id
arbitraryTxidLabels :: Gen (Map.Map TxHash Text)
arbitraryTxidLabels = Map.fromList <$> resize 3 (listOf ((,) <$> arbitraryTxHash <*> arbitraryText))

arbitraryTxSignData :: (HwNetwork n) => Gen (TxSignData n)
arbitraryTxSignData =
  TxSignData
    <$> arbitraryTx
    <*> resize 10 (listOf arbitraryTx)
    <*> resize 10 (listOf arbitraryPoolPath)
    <*> resize 10 (listOf arbitraryPoolPath)
    <*> arbitraryMaybe arbitraryNatural
    <*> arbitraryMaybe arbitraryFingerprint
    <*> resize 3 (listOf arbitraryTxHash)
    <*> arbitraryText

arbitraryMyOutputs :: Gen MyOutputs
arbitraryMyOutputs =
  MyOutputs
    <$> arbitraryNatural
    <*> arbitraryPoolPath
    <*> arbitraryText

arbitraryMyInputs :: Gen MyInputs
arbitraryMyInputs =
  MyInputs
    <$> arbitraryNatural
    <*> arbitraryPoolPath
    <*> arbitraryText
    <*> resize 10 (listOf arbitraryOutPoint)

arbitraryTxType :: Gen TxType
arbitraryTxType = oneof [pure TxOutgoing, pure TxInternal, pure TxIncoming, pure TxExternal]

arbitraryStoreOutput :: (HwNetwork n) => Gen (Store.StoreOutput n)
arbitraryStoreOutput =
  Store.StoreOutput
    <$> (Satoshi <$> arbitrary)
    <*> arbitraryBS1
    <*> arbitraryMaybe arbitrarySpender
    <*> arbitraryMaybe arbitraryAddress

arbitrarySpender :: Gen Store.Spender
arbitrarySpender = Store.Spender <$> arbitraryTxHash <*> arbitrary

arbitraryStoreInput :: (HwNetwork n) => Gen (Store.StoreInput n)
arbitraryStoreInput =
  oneof
    [ Store.StoreCoinbase
        <$> arbitraryOutPoint
        <*> arbitrarySequence
        <*> arbitraryBS1
        <*> listOf arbitraryBS1,
      Store.StoreInput
        <$> arbitraryOutPoint
        <*> arbitrarySequence
        <*> arbitraryBS1
        <*> arbitraryBS1
        <*> (Satoshi <$> arbitrary)
        <*> listOf arbitraryBS1
        <*> arbitraryMaybe arbitraryAddress
    ]

arbitraryTxSummary :: (HwNetwork n) => Gen (TxSummary n)
arbitraryTxSummary =
  TxSummary
    <$> arbitraryTxType
    <*> arbitrary
    <*> arbitraryNatural
    <*> arbitraryMaybe arbitraryNatural
    <*> arbitraryNatural
    <*> arbitrary
    <*> arbitrary
    <*> resize 10 (listOf arbitrary)
    <*> addressMap arbitraryMyOutputs
    <*> addressMap arbitraryNatural
    <*> addressMap (resize 3 (listOf arbitraryNatural))
    <*> resize 10 (listOf arbitraryStoreOutput)
    <*> addressMap arbitraryMyInputs
    <*> addressMap arbitraryNatural
    <*> resize 10 (listOf arbitraryStoreInput)
  where
    addressMap gen = Map.fromList <$> resize 10 (listOf $ (,) <$> arbitraryAddress <*> gen)

arbitraryTxStatus :: Gen TxStatus
arbitraryTxStatus =
  oneof
    [ OnChain <$> (ChainStatus <$> arbitraryTxHash <*> arbitraryBlockRef <*> arbitraryMaybe arbitraryUTCTime <*> arbitraryNatural <*> arbitrary <*> resize 3 (listOf arbitraryTxHash)),
      Pending <$> (PendingStatus <$> arbitraryTxHash <*> arbitraryMaybe arbitraryTxHash <*> arbitrary <*> arbitrary <*> arbitraryMaybe arbitraryUTCTime <*> resize 3 (listOf arbitraryTxHash))
    ]

arbitraryTxInfo :: (HwNetwork n) => Gen (TxInfo n)
arbitraryTxInfo = TxInfo <$> arbitraryTxSummary <*> arbitraryTxStatus <*> arbitraryText <*> arbitraryTxidLabels <*> arbitraryElsewhere <*> arbitraryTxTags <*> arbitraryContacts <*> resize 2 (listOf arbitraryPastGap) <*> resize 2 (listOf arbitraryRival)

-- | A pending transaction that holds a coin another transaction spends
arbitraryRival :: Gen Rival
arbitraryRival = Rival <$> arbitraryOutPoint <*> arbitrary <*> arbitraryTxHash <*> arbitraryMaybe arbitraryPortfolioRef <*> elements [SpendsCoin, ReplacesItsPayment] <*> arbitrary

-- | An output that a recovery from the mnemonic would not find
arbitraryPastGap :: Gen PastGap
arbitraryPastGap = PastGap <$> arbitraryPoolPath <*> oneof [pure Nothing, Just <$> arbitrarySoftPath] <*> arbitraryNatural

-- | A contact of the address book on the network, as an answer shows it
arbitraryContact :: (HwNetwork n) => Network n -> Gen Contact
arbitraryContact net =
  Contact
    <$> arbitraryAddressText net
    <*> arbitraryText
    <*> arbitraryShownTags
    <*> arbitraryUTCTime

-- | An address of the wallet that a contact turned out to be
arbitraryHolder :: Gen Holder
arbitraryHolder = Holder <$> arbitraryPortfolioRef <*> arbitraryPoolPath

-- | Addresses of the network that are contacts of the address book
arbitraryContacts :: forall n. (HwNetwork n) => Gen (Map.Map (Address n) Contact)
arbitraryContacts = Map.fromList <$> resize 3 (listOf ((,) <$> arbitraryAddress <*> arbitraryContact (network @n)))

-- | Addresses of the network that another portfolio holds, each with its
-- portfolio, its path there and its label there
arbitraryElsewhere :: (HwNetwork n) => Gen (Map.Map (Address n) HeldElsewhere)
arbitraryElsewhere =
  Map.fromList <$> resize 3 (listOf ((,) <$> arbitraryAddress <*> (HeldElsewhere <$> arbitraryPortfolioRef <*> arbitraryPoolPath <*> arbitraryText)))

-- | Some coins a sweep leaves for a reason. A sweep names the coins that
-- hold tokens before the dust coins, and its JSON keeps each kind in a
-- list of its own.
unswept :: (HwNetwork n) => UnsweptReason -> Gen [UnsweptCoin n]
unswept why = resize 3 (listOf (UnsweptCoin <$> arbitraryOutPoint <*> arbitraryAddress <*> arbitraryNatural <*> pure why))

arbitrarySyncRes :: (HwNetwork n) => Network n -> Gen SyncRes
arbitrarySyncRes net =
  SyncRes
    <$> arbitraryPlace net
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryPositive
    <*> arbitraryBlockHash
    <*> arbitrary
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> resize 2 (listOf ((,) <$> arbitraryOutPoint <*> arbitraryOutPoint))
    <*> resize 2 (listOf arbitraryPositive)
    <*> arbitraryNatural
    <*> resize 2 (listOf ((,) <$> arbitraryTxHash <*> arbitrary))
    <*> resize 2 (listOf ((,) <$> arbitraryTxHash <*> arbitrary))
    <*> arbitraryNatural
    <*> arbitraryNatural

-- | The secret newportfolio shows: a mnemonic, or the shares of a backup
arbitraryNewSecret :: Gen NewSecret
arbitraryNewSecret =
  oneof
    [ NewMnemonic <$> arbitraryText <*> resize 12 (listOf arbitraryText),
      NewShares <$> arbitraryText <*> arbitraryNatural <*> resize 5 (listOf $ resize 12 $ listOf arbitraryText)
    ]

-- | A transaction with the place of the portfolio that holds it
arbitraryHeldTx :: (HwNetwork n) => Network n -> Gen (On (Placed TxInfo))
arbitraryHeldTx net = On net <$> (Placed <$> arbitraryPortfolioRef <*> arbitraryTxInfo)

-- | A network of hw. The generator of haskoin-core also draws networks
-- that hw does not know, such as @bchchip@, which no answer of hw holds.
arbitraryNetwork :: Gen AnyNetwork
arbitraryNetwork = elements portfolioNetworks

-- | A time at a whole second, from 1970 to 2106: what a timestamp of 32
-- bits holds, as in a block header
arbitraryUTCTime :: Gen UTCTime
arbitraryUTCTime = posixSecondsToUTCTime . fromIntegral <$> (arbitrary :: Gen Word32)

-- | A network left out, with the failure of its store: one with no
-- reason, or with a reason about the server of that network
arbitraryFailedNetwork :: Gen (AnyNetwork, Failure)
arbitraryFailedNetwork = do
  net <- arbitraryNetwork
  (,) net <$> (serverFailure net <$> arbitraryMaybe arbitraryBoundedEnum <*> (cs <$> arbitraryText))

-- | A failure of a command: one with no reason, with a reason of hw, or
-- with a reason about the server of a network
arbitraryFailure :: Gen Failure
arbitraryFailure =
  oneof
    [ failureSaying <$> arbitraryString,
      failureBecause <$> arbitraryBoundedEnum <*> arbitraryString,
      serverFailure <$> arbitraryNetwork <*> (Just <$> arbitraryBoundedEnum) <*> arbitraryString
    ]
  where
    arbitraryString = cs <$> arbitraryText

-- | What showconfig says of the active portfolio: nothing, the
-- portfolio or the wallet, each maybe none
arbitraryActiveShown :: Gen ActiveShown
arbitraryActiveShown =
  oneof
    [ pure ActiveNotAsked,
      ActivePortfolioShown <$> arbitraryMaybe arbitraryPortfolioRef,
      ActiveWalletShown <$> arbitraryMaybe (fromIntegral <$> chooseInt (0, 5))
    ]

-- | What a command of the indexer of hw answers, on a network the
-- indexer runs on
arbitraryIndexerAnswer :: Gen IndexerAnswer
arbitraryIndexerAnswer =
  oneof
    [ IndexerStarted <$> indexerNetwork <*> arbitrary <*> arbitraryRunner <*> arbitraryHost,
      IndexerStopped <$> indexerNetwork,
      IndexerResync <$> indexerNetwork <*> arbitraryRunner,
      IndexerDeleted <$> indexerNetwork <*> (cs <$> arbitraryText) <*> (toInteger <$> chooseInt (0, maxBound)) <*> arbitrary,
      IndexerStatuses <$> resize 3 (listOf arbitraryIndexerStatus)
    ]
  where
    indexerNetwork = elements indexerNetworks
    arbitraryRunner = oneof [pure AsService, ByHand <$> resize 4 (listOf arbitraryText)]
    -- The key of a network hw shows, as the configuration has it
    arbitraryHost = elements [OfflineNetwork, ServedBy LocalIndexer, ServedBy (ServerAt "https://api.haskoin.com/btc/"), ServedBy (ServerAt "http://localhost:3000/")]
    arbitraryIndexerStatus =
      IndexerStatus
        <$> indexerNetwork
        <*> (cs <$> arbitraryText)
        <*> oneof [pure IndexReady, pure IndexMissing, IndexUnusable <$> arbitraryText]
        -- The states systemctl is-active gives, but for failed, which
        -- comes with the last lines
        <*> oneof [pure NoManager, pure UnitUnreached, pure NoUnit, UnitIs <$> elements ["active", "activating", "deactivating", "inactive", "reloading"], UnitFailed <$> resize 5 (listOf arbitraryText)]
        <*> arbitraryHost
        <*> oneof [Left <$> arbitraryText, Right <$> resize 3 (listOf arbitraryText)]
        <*> arbitraryMaybe (oneof [SyncRuns <$> arbitraryMaybe arbitrary <*> arbitraryMaybe arbitrary, SyncEnded <$> arbitrary])
        <*> (toInteger <$> chooseInt (0, 1000))

arbitraryResponse :: (HwNetwork n) => Network n -> Gen Response
arbitraryResponse net =
  oneof
    [ ResponseError <$> arbitraryFailure,
      ResponseNewPortfolio
        <$> arbitraryMaybe arbitraryNewSecret
        <*> arbitraryMaybe arbitraryText
        <*> arbitraryPortfolioView
        <*> arbitraryActiveAfter
        <*> arbitraryMaybe arbitraryText
        <*> arbitraryMaybe (cs <$> arbitraryText),
      ResponsePortfolio <$> arbitraryPortfolioView,
      ResponseSwitched <$> arbitraryPortfolioView,
      ResponseChecked <$> arbitraryPortfolioRef <*> arbitrary <*> arbitraryText <*> arbitraryMaybe arbitraryText,
      ResponseDeleted <$> arbitraryText <*> arbitraryMaybe arbitraryBackupFiles,
      ResponseSetConfig <$> resize 4 (listOf arbitrarySetting) <*> (cs <$> arbitraryText) <*> oneof [pure Nothing, Just <$> (JournalSwitch <$> arbitrary <*> (cs <$> arbitraryText))],
      ResponseShowConfig <$> resize 4 (listOf arbitrarySetting) <*> (cs <$> arbitraryText) <*> arbitraryActiveShown,
      ResponseFile <$> (cs <$> arbitraryText),
      ResponseBackup <$> (cs <$> arbitraryText) <*> (cs <$> arbitraryText),
      ResponseRestored <$> (cs <$> arbitraryText) <*> arbitraryDatabaseShown <*> arbitraryMaybe arbitraryBackupFiles <*> arbitraryMaybe (cs <$> arbitraryText),
      ResponseBackups <$> arbitraryBackupsShown,
      ResponseIndexer <$> arbitraryIndexerAnswer,
      ResponseImport <$> arbitraryImportReport net <*> arbitraryMaybe arbitraryActiveAfter,
      ResponseWalletFile <$> (cs <$> arbitraryText) <*> arbitraryFileShown net,
      ResponseDatabaseFile <$> (cs <$> arbitraryText) <*> arbitraryDatabaseShown,
      ResponsePortfolios <$> resize 5 (listOf arbitraryPortfolioView),
      -- The JSON of an answer about one thing leaves out the active
      -- portfolio, and reads back as naming none
      ResponseAddress <$> arbitraryAccountRef net <*> arbitraryAddressView net <*> arbitraryAddressFunds <*> arbitraryShownTags <*> arbitraryMaybe (arbitraryContact net) <*> arbitraryMaybe (arbitraryChangeFollowed net) <*> pure Nothing,
      ResponseAddresses
        <$> resize 3 (listOf $ arbitraryGroup net ((,,) <$> arbitraryAddressView net <*> arbitraryAddressFunds <*> arbitraryShownTags)),
      ResponseBalances
        <$> resize 3 (listOf $ (,) <$> arbitraryGroup net ((,,) <$> arbitraryAddressView net <*> arbitraryCoinBalance <*> arbitraryShownTags) <*> arbitraryCoinBalance),
      ResponseTags <$> resize 5 (listOf arbitraryTagUse),
      ResponseTagRenamed <$> arbitraryTag <*> arbitraryTagUse,
      ResponseTagMerged <$> arbitraryTag <*> arbitraryTagUse,
      ResponseTagDeleted <$> arbitraryTagUse,
      ResponseContact (AnyNetwork net) <$> arbitraryContact net,
      ResponseContacts <$> resize 3 (listOf ((,) (AnyNetwork net) <$> resize 5 (listOf ((,) <$> arbitraryContact net <*> arbitraryMaybe arbitraryHolder)))),
      ResponseContactDeleted (AnyNetwork net) <$> arbitraryContact net,
      ResponseDerivedAddr
        <$> arbitraryAccountRef net
        <*> arbitraryChainPath
        <*> arbitraryAddressText net,
      -- The JSON leaves out how the screen names the wallets, and reads
      -- back as naming none
      ResponsePendingTxs Nothing <$> resize 10 (listOf (arbitraryHeldTx net)),
      ResponseTxs
        <$> resize 3 (listOf $ On net . GroupOf <$> arbitraryGroup net (ListedTx <$> arbitraryTxInfo <*> arbitraryMaybe arbitrary)),
      ResponseActivity <$> resize 3 (listOf ((,) <$> arbitraryPlace net <*> arbitraryMaybe arbitraryActivity)),
      ResponseTx <$> arbitraryHeldTx net <*> pure Nothing,
      ResponseSentPending <$> arbitraryHeldTx net <*> arbitrarySyncAfter net <*> pure Nothing,
      ResponseLabelledTxs <$> elements [TxLabelled, TxTagged, TxUntagged] <*> resize 3 (listOf (arbitraryHeldTx net)) <*> pure Nothing,
      ResponseHeldTxs <$> resize 3 (listOf (arbitraryHeldTx net)) <*> pure Nothing,
      ResponsePrepared
        <$> (On net <$> (Prepared <$> arbitraryPortfolioRef <*> arbitraryTxInfo <*> resize 20 (listOf arbitraryLeftCoin)))
        <*> pure Nothing,
      ResponseSweep
        <$> ( On net
                <$> ( Swept
                        <$> arbitraryMaybe arbitraryPortfolioRef
                        <*> arbitraryTxInfo
                        <*> resize 5 (listOf arbitraryAddress)
                        <*> ((<>) <$> unswept HoldsTokens <*> unswept WorthLessThanItsFee)
                    )
            )
        <*> pure Nothing,
      ResponseOutsideTx . On net <$> arbitraryTxInfo,
      ResponseSentTx <$> arbitraryNetwork <*> arbitraryTxHash <*> arbitrarySyncAfter net,
      ResponseDeleteTx
        <$> arbitraryTxHash
        <*> arbitraryMaybe arbitraryTxHash
        <*> arbitraryNatural
        <*> arbitraryNatural,
      ResponseCoins
        <$> resize 3 (listOf $ On net . GroupOf <$> arbitraryGroup net arbitraryJsonCoin),
      ResponseCoin <$> elements (networkKinds net) <*> (On net <$> (Placed <$> arbitraryPortfolioRef <*> arbitraryJsonCoin)) <*> pure Nothing,
      ResponseSync
        <$> (resize 10 $ listOf $ arbitrarySyncRes net)
        <*> (resize 3 $ listOf arbitraryNetwork)
        <*> (resize 3 $ listOf arbitraryFailedNetwork)
        <*> resize 2 (listOf ((,) (AnyNetwork net) <$> resize 3 (listOf ((,) <$> arbitraryContact net <*> arbitraryHolder))))
        <*> resize 3 (listOf arbitraryWalletShown),
      ResponseRecover
        <$> (resize 2 $ listOf arbitraryNetwork)
        <*> arbitraryNatural
        <*> arbitraryMaybe arbitraryWalletShown
        <*> resize 3 (listOf arbitraryNatural)
        <*> (resize 10 $ listOf $ arbitrarySyncRes net)
        <*> (resize 10 $ listOf $ (,) <$> arbitraryNetwork <*> arbitraryForeignFunds)
        <*> arbitrary
        <*> (resize 3 $ listOf arbitraryNetwork)
        <*> (resize 3 $ listOf arbitraryFailedNetwork)
        <*> arbitraryMaybe arbitraryActiveAfter
        <*> arbitraryMaybe arbitraryText,
      ResponseFees (AnyNetwork net) <$> arbitraryFeeRates
    ]

-- | The activity of a portfolio on a network that it synced with: a few
-- months, with figures or without, and the balance of a few days
arbitraryActivity :: Gen Activity
arbitraryActivity =
  Activity
    <$> resize 4 (listOf (MonthActivity <$> arbitraryMonth <*> arbitraryMaybe ((,) <$> elements [WholeMonth, UpToSync] <*> arbitraryFigures)))
    <*> arbitraryDay
    <*> (LeftOut <$> arbitraryNatural <*> arbitrary)
    <*> resize 4 (listOf (BalancePoint <$> arbitraryDay <*> arbitraryNatural))
  where
    arbitraryMonth = CalendarMonth <$> choose (2009, 2100) <*> choose (1, 12)
    arbitraryFigures = MonthFigures <$> arbitraryNatural <*> arbitraryNatural <*> arbitraryNatural <*> arbitraryNatural <*> arbitraryNatural
    -- A day from 2009 to 2100, of four digits for its year
    arbitraryDay = (`addDays` fromGregorian 2009 1 1) <$> choose (0, 33000)

-- | The sync that follows a sending: the syncs of a few portfolios, and
-- a failure or none
arbitrarySyncAfter :: (HwNetwork n) => Network n -> Gen SyncAfter
arbitrarySyncAfter net = SyncAfter <$> resize 3 (listOf (arbitrarySyncRes net)) <*> arbitraryMaybe arbitraryText

-- | The active portfolio after a command that may create portfolios, and
-- whether the command activated it
arbitraryActiveAfter :: Gen ActiveAfter
arbitraryActiveAfter = ActiveAfter <$> arbitraryPortfolioRef <*> arbitrary

-- | The funds of a seed at an account hw does not hold, of any kind
arbitraryForeignFunds :: Gen ForeignFunds
arbitraryForeignFunds =
  ForeignFunds
    <$> elements [minBound .. maxBound]
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryPositive

-- | What importwallet did with a file
arbitraryImportReport :: (HwNetwork n) => Network n -> Gen ImportReport
arbitraryImportReport net =
  ImportReport
    <$> resize 3 (listOf arbitraryWalletImport)
    <*> resize 5 (listOf (arbitraryAccountImport net))
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> arbitraryNatural
    <*> resize 5 (listOf arbitraryNatural)
    <*> resize 3 (listOf arbitraryFileRecord)

-- | What became of a wallet a file names, and of its portfolios
arbitraryWalletImport :: Gen WalletImport
arbitraryWalletImport =
  WalletImport
    <$> arbitraryNatural
    <*> arbitraryFingerprint
    <*> arbitrary
    <*> arbitraryLabelImport
    <*> resize 3 (listOf (PortfolioImport <$> arbitraryNatural <*> arbitrary <*> arbitraryLabelImport))

-- | The label a file gives a wallet or a portfolio, if any, taken or left
-- aside for a description kept
arbitraryLabelImport :: Gen (Maybe LabelImport)
arbitraryLabelImport = oneof [pure Nothing, Just <$> (LabelImport <$> arbitraryText <*> oneof [pure Nothing, Just <$> arbitraryText])]

-- | A record of a file as show shows it, with the labels the wallet would
-- keep in place of its label
arbitraryFileRecord :: Gen FileRecord
arbitraryFileRecord = FileRecord <$> arbitraryRecord <*> resize 2 (listOf arbitraryText) <*> elements [FateSet, FateNotInWallet, FateOtherAccount, FateOwnAddress, FateKept]

-- | What became of an account a file names
arbitraryAccountImport :: (HwNetwork n) => Network n -> Gen AccountImport
arbitraryAccountImport net =
  oneof
    [ AccountAdded <$> arbitraryAccountRef net,
      AccountHeld <$> arbitraryAccountRef net,
      AccountLeftAside <$> arbitraryText <*> arbitraryText
    ]

-- | A file of a wallet as show shows it. The accounts of its report are
-- those its records are under, as its JSON gives them once.
arbitraryFileShown :: (HwNetwork n) => Network n -> Gen FileShown
arbitraryFileShown net = do
  report <- arbitraryImportReport net
  records <- vectorOf (length (reportAccounts report)) (resize 5 (listOf arbitraryFileRecord))
  FileShown report (zip (reportAccounts report) records)
    <$> resize 5 (listOf arbitraryFileRecord)
    <*> resize 3 (listOf (FileTag <$> arbitraryShownTag <*> arbitrary))

-- | A database file as show shows it
-- | The two files of a backup hw made before a command lost something
arbitraryBackupFiles :: Gen BackupFiles
arbitraryBackupFiles = BackupFiles <$> (cs <$> arbitraryText) <*> (cs <$> arbitraryText)

-- | The copies hw keeps, as showbackups shows them: each kind on or off,
-- with or without a newest copy
arbitraryBackupsShown :: Gen BackupsShown
arbitraryBackupsShown =
  BackupsShown
    <$> (cs <$> arbitraryText)
    <*> arbitrary
    <*> copies
    <*> arbitrary
    <*> copies
    <*> (cs <$> arbitraryText)
    <*> copies
  where
    copies = CopiesShown <$> chooseInt (0, 60) <*> arbitraryMaybe ((,) <$> (cs <$> arbitraryText) <*> arbitraryUTCTime)

arbitraryDatabaseShown :: Gen DatabaseShown
arbitraryDatabaseShown =
  DatabaseShown <$> chooseInt (1, 9) <*> resize 3 (listOf arbitraryWalletShown)

-- | A wallet with its portfolios, as the views that list wallets show it
arbitraryWalletShown :: Gen WalletShown
arbitraryWalletShown =
  WalletShown <$> arbitraryNatural <*> arbitraryFingerprint <*> arbitraryText <*> resize 3 (listOf portfolio)
  where
    portfolio = PortfolioShown <$> arbitraryNatural <*> arbitrary <*> arbitraryText <*> arbitraryUTCTime

-- | A record of a file of BIP 329, of any type the BIP defines
arbitraryRecord :: Gen Record
arbitraryRecord =
  Record
    <$> elements [minBound .. maxBound]
    <*> arbitraryText
    <*> arbitraryMaybe arbitraryText
    <*> arbitraryMaybe arbitraryText
    <*> arbitraryMaybe arbitrary
    <*> arbitraryMaybe arbitraryText
    <*> arbitraryMaybe arbitraryNatural
    <*> arbitraryMaybe arbitraryNatural
    <*> arbitraryMaybe arbitrary
    <*> arbitraryMaybe arbitraryText
    <*> arbitraryMaybe arbitraryNatural
    <*> arbitraryMaybe arbitraryText
    <*> arbitraryMaybe (resize 3 (listOf arbitraryText))
    <*> arbitraryMaybe (Map.fromList <$> resize 3 (listOf ((,) <$> arbitraryText <*> arbitraryText)))
    <*> arbitraryMaybe (resize 3 (listOf arbitraryText))
    <*> arbitraryMaybe arbitrary
    <*> arbitraryMaybe arbitraryUTCTime

arbitraryKeyBytes :: Gen KeyBytes
arbitraryKeyBytes = KeyBytes <$> arbitraryBS

-- | The fee rates recent blocks paid, as fees answers them
arbitraryFeeRates :: Gen FeeRates
arbitraryFeeRates = FeeRates <$> arbitraryNatural <*> arbitraryNatural <*> arbitraryNatural <*> arbitrary <*> arbitrary <*> arbitraryUTCTime

-- | A key of the configuration file with a value in one of the types hw
-- writes there: a text, a switch or a number
arbitrarySetting :: Gen (Text, Toml.Value)
arbitrarySetting = (,) <$> arbitraryText <*> value
  where
    value =
      oneof
        [ Toml.Text <$> arbitraryText,
          Toml.Bool <$> arbitrary,
          Toml.Integer <$> arbitrary
        ]

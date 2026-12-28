{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | The answer of hw to a command, which the pretty printer shows to the
-- user and --json writes for scripts. In JSON, an answer is an object that
-- names its type, and reads back as the answer it was.
--
-- An answer says where what it shows is: the wallet and the portfolio by
-- their indexes, the network, and for an address the type of its account
-- (the types t'PortfolioRef', t'Place' and t'AccountRef'). A listing that
-- covers a whole portfolio comes in groups (the type t'Group'), one for
-- each network, or for each account for the addresses: each group says
-- where it is, then lists its rows.
--
-- An answer about one address, one coin or one transaction carries the
-- active portfolio too. A command given one of them finds its portfolio
-- by itself, whichever is active, so the answer may be about
-- another one. The screen then says so, since the paths and the labels it
-- shows are of that portfolio, and names that portfolio after each path.
-- The listing of the pending transactions carries it for the same
-- reason: it covers every portfolio. JSON leaves the active portfolio
-- out: the answer names its own portfolio, and portfolios names the
-- active one. An answer read back from JSON has none, and the screen then
-- says nothing of it.
--
-- An answer about the address book names no portfolio: a contact is of
-- the whole database ("Haskoin.Wallet.Contacts"). It names the network
-- of the contact, which the address alone does not always tell.
--
-- An answer does not say whether the screen names the wallet of a portfolio
-- (the type t'Haskoin.Wallet.Database.Portfolio.WalletNaming'). That
-- follows from the wallets of the database, the same for every answer, so
-- the pretty printer is given it apart, as it is given the unit of the
-- amounts.
module Haskoin.Wallet.Cli.Response
  ( Response (..),
    NewSecret (..),
    ActiveShown (..),
    JournalSwitch (..),
    BackupFiles (..),
    Group (..),
    GroupOf (..),
    Prepared (..),
    Swept (..),
    ChangeFollowed (..),
    ChangeStop (..),
    AccountCounts (..),
    TxEdit (..),
    groupAccountRef,
    responseFailed,
    joinListings,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (forM)
import Data.Bytewise.Json (FromJSON (..), Object, Pair, Parser, ToJSON (..), Value (..), object, withObject, (.!=), (.:), (.:!), (.:?), (.=))
import qualified Data.Bytewise.Json as Json
import qualified Data.Bytewise.Json.KeyMap as KeyMap
import Data.Kind (Type)
import Data.List (find)
import Data.Maybe (isJust)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Haskoin
import Haskoin.Wallet.Activity (Activity, activityPairs, notSyncedPairs, parseActivity)
import Haskoin.Wallet.Config.TomlEdit (tomlValue)
import Haskoin.Wallet.Contacts (Contact, Holder)
import Haskoin.Wallet.Database.Account (PortfolioView)
import Haskoin.Wallet.Database.Address (AddressFunds, AddressView, CoinBalance (..), addressWithCoinBalance, addressWithFunds, coinBalancePairs, parseAddressWithCoinBalance, parseAddressWithFunds)
import Haskoin.Wallet.Database.Backup (BackupsShown, backupsShownPairs, parseBackupsShown)
import Haskoin.Wallet.Database.Coin (JsonCoin, LeftCoin)
import Haskoin.Wallet.Database.File (DatabaseShown, databaseShownPairs, parseDatabaseShown)
import Haskoin.Wallet.Database.PendingTx (Retag (..))
import Haskoin.Wallet.Database.Portfolio (AccountRef (..), ActiveAfter, Place (..), Placed (..), PortfolioRef (..), WalletShown, accountRefNetwork, parsePlace, parsePortfolioRef, placePairs, placedAt, portfolioRefPairs)
import Haskoin.Wallet.Database.Tag (TagUse)
import Haskoin.Wallet.Database.TxInfo (ListedTx, TxInfo)
import Haskoin.Wallet.Failure (Failure, FailureKind (..), failureBecause, failureKind, failureSaying, failureText, reasonWord, serverFailure, serverReasonWord)
import Haskoin.Wallet.Indexer.Answer (IndexerAnswer, indexerAnswerPairs, parseIndexerAnswer)
import Haskoin.Wallet.Keys (AccountKind, foreignKindName, foreignKindNamed)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..))
import qualified Haskoin.Wallet.Network as Network
import Haskoin.Wallet.Sync (ForeignFunds (..), SyncAfter (..), SyncRes (..), foreignPath)
import Haskoin.Wallet.Tags (ShownTag, Tag)
import Haskoin.Wallet.Tx.FeeRates (FeeRates)
import Haskoin.Wallet.Tx.Sweep (UnsweptCoin (..), UnsweptReason (..))
import Haskoin.Wallet.Util (hidingSecrets)
import Haskoin.Wallet.WalletFile (FileShown, ImportReport, fileShownPairs, parseFileShown, parseReport, reportPairs)
import Numeric.Natural (Natural)
import qualified Toml

-- | The secret newportfolio made and shows once: a mnemonic, or the shares
-- of a backup. hw keeps neither.
data NewSecret
  = -- | A new mnemonic: the source of its entropy, and its words
    NewMnemonic !Text ![Text]
  | -- | The shares of a new backup: the source of its entropy, the number
    -- of shares that rebuild the seed, and the words of each share
    NewShares !Text !Natural ![[Text]]
  deriving (Eq, Show)

-- | What showconfig says of the active portfolio, after the keys of the
-- configuration file. The active portfolio is in the database, not in
-- the file, so it is an answer of its own beside the keys.
data ActiveShown
  = -- | Nothing: the options asked for keys of the file alone
    ActiveNotAsked
  | -- | The active portfolio, named with its wallet, for --portfolio or
    -- for no option at all. Nothing when the database has no portfolio.
    ActivePortfolioShown !(Maybe PortfolioRef)
  | -- | The index of the wallet of the active portfolio, for --wallet
    -- without --portfolio. Nothing when the database has no portfolio.
    ActiveWalletShown !(Maybe Natural)
  deriving (Eq, Show)

-- | What setconfig changed about the journal hw keeps for ledger next to
-- the database, when --journal or --no-journal was given, or the answer
-- to its question. The answer names the file, since the user includes it
-- in a journal of their own by its path.
data JournalSwitch = JournalSwitch
  { -- | Whether hw keeps the journal from now on. hw removes the file
    -- when it stops keeping it.
    journalKept :: !Bool,
    -- | The file of the journal
    journalPath :: !FilePath
  }
  deriving (Eq, Show)

instance ToJSON JournalSwitch where
  toJSON switched = object ["kept" .= journalKept switched, "file" .= journalPath switched]

instance FromJSON JournalSwitch where
  parseJSON = withObject "JournalSwitch" $ \o -> JournalSwitch <$> o .: "kept" <*> o .: "file"

-- | The two files of a backup: the copy of the database, and its labels
-- as exportwallet writes them. hw makes them by itself in the
-- auto-backups directory before a command loses something, and the
-- answer of that command names them, so that the user knows where what
-- was lost still is.
data BackupFiles = BackupFiles
  { backupDatabase :: !FilePath,
    backupLabels :: !FilePath
  }
  deriving (Eq, Show)

instance ToJSON BackupFiles where
  toJSON files = object ["database" .= backupDatabase files, "labels" .= backupLabels files]

instance FromJSON BackupFiles where
  parseJSON = withObject "backup files" $ \o -> BackupFiles <$> o .: "database" <*> o .: "labels"

-- | An account of a group of a listing: its type, and how many addresses
-- it has on its receiving chain and on its change chain. The screen pads
-- the paths of a listing to the longest path these give, the same for
-- every page of it.
data AccountCounts = AccountCounts
  { countsKind :: !AccountKind,
    countsExternal :: !Natural,
    countsInternal :: !Natural
  }
  deriving (Eq, Show)

-- | The change addresses that followed an address tag or untag was given
-- with --with-change: those down the chain of its payments that took the
-- tags with it, or lost them ("Haskoin.Wallet.Database.ChangeChain"). The
-- answer names them, since the command changed addresses the user did not
-- type. There may be none, when no payment spent from the address, or
-- when the change of each stays as it is.
data ChangeFollowed = ChangeFollowed
  { -- | Whether they took tags or lost some
    followedRetag :: !Retag,
    -- | Each as it is now, with what hw knows of its funds (the type
    -- t'AddressFunds') and its tags, in the order of their paths
    followedRows :: ![(AddressView, AddressFunds, [ShownTag])],
    -- | Where the tags stopped on their way down, in the order of the
    -- paths. Tags taken off stop nowhere.
    followedStops :: ![ChangeStop]
  }
  deriving (Eq, Show)

-- | A change address where the tags of tag --with-change stopped, as an
-- answer gives it (the type t'Haskoin.Wallet.Database.ChangeChain.ChainStop'):
-- the coins of the tagged address reached it, and it took no tag,
-- because a payment also paid it with a coin from outside the group. The
-- answer names that payment and the address of that coin, which is the
-- address to tag for the tags to go further.
data ChangeStop = ChangeStop
  { -- | The change address, as it is now
    changeStopAt :: !(AddressView, AddressFunds, [ShownTag]),
    -- | The tags it did not take
    changeStopTags :: ![ShownTag],
    -- | The payment that pays it with a coin from outside the group, by
    -- the hash the listings show
    changeStopPayment :: !TxHash,
    -- | The address that payment spends from and that does not have the
    -- tags, as it is now. Nothing for a coin that is not of the
    -- portfolio.
    changeStopSource :: !(Maybe (AddressView, AddressFunds, [ShownTag]))
  }
  deriving (Eq, Show)

-- | The change addresses that followed, in the JSON of an answer about
-- an address: under "changetagged" when they took tags, and under
-- "changeuntagged" when they lost some, each as addresses gives an
-- address. An answer has one of the two keys at most, and neither
-- without --with-change. Beside "changetagged", "changenottagged" lists
-- where the tags stopped: the change address under "address", the tags
-- it did not take under "tags", the payment under "txid", and the
-- address the payment also spends from under "spentfrom", null for a
-- coin that is not of the portfolio.
changeFollowedPairs :: AnyNetwork -> ChangeFollowed -> [Pair]
changeFollowedPairs net followed =
  (changeFollowedKey followed.followedRetag .= map shown followed.followedRows)
    : ["changenottagged" .= map stopValue followed.followedStops | followed.followedRetag == AddTags]
  where
    shown (addr, funds, tags) = addressWithFunds net addr funds tags
    stopValue stop =
      object
        [ "address" .= shown stop.changeStopAt,
          "tags" .= stop.changeStopTags,
          "txid" .= stop.changeStopPayment,
          "spentfrom" .= (shown <$> stop.changeStopSource)
        ]

-- | The key of 'changeFollowedPairs' for what the command did
changeFollowedKey :: Retag -> Json.Key
changeFollowedKey = \case
  AddTags -> "changetagged"
  RemoveTags -> "changeuntagged"

-- | The change addresses that followed, as 'changeFollowedPairs' writes
-- them, or Nothing when the answer has neither key
parseChangeFollowed :: Object -> Parser (Maybe ChangeFollowed)
parseChangeFollowed o = do
  tagged <- rowsUnder AddTags
  untagged <- rowsUnder RemoveTags
  stops <- mapM parseStop =<< o .:? "changenottagged" .!= []
  return ((\rows -> ChangeFollowed AddTags rows stops) <$> tagged <|> (\rows -> ChangeFollowed RemoveTags rows []) <$> untagged)
  where
    rowsUnder retag = do
      rowsM <- o .:? changeFollowedKey retag
      forM rowsM (mapM parseAddressWithFunds)
    parseStop = withObject "ChangeStop" $ \stop ->
      ChangeStop
        <$> (parseAddressWithFunds =<< stop .: "address")
        <*> stop .: "tags"
        <*> stop .: "txid"
        <*> (mapM parseAddressWithFunds =<< stop .:? "spentfrom")

-- | What label, tag or untag changed on a transaction. Their answer names
-- the change in the sentence that names the other portfolios that hold
-- the transaction.
data TxEdit = TxLabelled | TxTagged | TxUntagged
  deriving (Eq, Show)

-- | A change of a transaction in JSON, by the command that made it
txEditText :: TxEdit -> Text
txEditText = \case
  TxLabelled -> "label"
  TxTagged -> "tag"
  TxUntagged -> "untag"

parseTxEdit :: Text -> Parser TxEdit
parseTxEdit = \case
  "label" -> pure TxLabelled
  "tag" -> pure TxTagged
  "untag" -> pure TxUntagged
  other -> fail ("Unknown change of a transaction: " <> show other)

-- | A group of a listing: the rows of a portfolio on one network. addresses
-- lists the addresses of one account in a group, and balances, coins and
-- txs what both accounts of the network hold together. The group says
-- where it is and which accounts it covers, then lists its rows.
--
-- Before the first sync of the portfolio on the network, hw has asked no
-- server what it holds there, and has no coin and no transaction of it.
-- A listing that showed nothing of the network would say that the
-- portfolio holds nothing there. So balances, coins and txs give such a
-- network a group without rows, where the portfolio has addresses, and
-- the listing says that the network is not synced.
data Group row = Group
  { groupPlace :: !Place,
    -- | The accounts the group covers, BIP44 first: one for a group of
    -- addresses, or for a listing narrowed to one type
    groupAccounts :: ![AccountCounts],
    -- | Whether a sync of the portfolio on the network ever finished
    -- ('Haskoin.Wallet.Database.BestBlock.poolEverSynced')
    groupSynced :: !Bool,
    groupRows :: ![row]
  }
  deriving (Eq, Show)

-- | The network of a group
groupNetwork :: Group row -> AnyNetwork
groupNetwork = placeNetwork . groupPlace

-- | The account of a group of addresses, which covers one
groupAccountRef :: Group row -> Maybe AccountRef
groupAccountRef g = case groupAccounts g of
  [only] -> Just (AccountRef (groupPlace g) (countsKind only))
  _ -> Nothing

-- | A group of a listing whose rows are values of its network:
-- transactions, coins. The network of its place is the one of the rows.
newtype GroupOf (f :: Net -> Type) (n :: Net) = GroupOf (Group (f n))

deriving instance (Eq (f n)) => Eq (GroupOf f n)

deriving instance (Show (f n)) => Show (GroupOf f n)

-- | A transaction just prepared in a portfolio, on its network
data Prepared n = Prepared
  { preparedPortfolio :: !PortfolioRef,
    preparedInfo :: !(TxInfo n),
    -- | The coins the payment leaves aside: worth less than their fee, or
    -- with tokens
    preparedLeft :: ![LeftCoin n]
  }
  deriving (Eq, Show)

-- | A sweep just prepared, on its network
data Swept n = Swept
  { -- | The portfolio that takes the funds. None when they go to
    -- addresses outside the wallet
    sweptPortfolio :: !(Maybe PortfolioRef),
    sweptInfo :: !(TxInfo n),
    -- | The addresses to sweep that hold nothing
    sweptEmpty :: ![Address n],
    -- | The coins left in place
    sweptLeft :: ![UnsweptCoin n]
  }
  deriving (Eq, Show)

-- | The answer of a command: what it did, or why it did nothing, with
-- where it is. Each answer reads back from its JSON.
data Response
  = -- | The command failed, and why: the failure as the command made it
    -- ("Haskoin.Wallet.Failure"), so that the answer has all of it
    ResponseError !Failure
  | -- | What newportfolio did: the secret it made, when it made one, the
    -- portfolio it created, and the active portfolio after it, which is
    -- the new one in a database that had none. Then the warning of
    -- newportfolio --existing, when the secret typed was of no wallet of
    -- a database that has wallets, so that it created one more: the user
    -- may have meant a wallet the database has, and mistyped the
    -- passphrase. Last, the sheet hw wrote to write the new secret on by
    -- hand, when it made a secret and could write the file.
    ResponseNewPortfolio !(Maybe NewSecret) !(Maybe Text) !PortfolioView !ActiveAfter !(Maybe Text) !(Maybe FilePath)
  | -- | A portfolio as it is now, after a command that changed it
    ResponsePortfolio !PortfolioView
  | -- | The portfolio switch made the active one
    ResponseSwitched !PortfolioView
  | -- | Whether a mnemonic matched a portfolio, what hw says of it, and
    -- the master private key of the wallet, when --show-master-key asked
    -- for it and the mnemonic matched
    ResponseChecked !PortfolioRef !Bool !Text !(Maybe Text)
  | -- | Something deleted, a portfolio or a wallet: what hw says of it,
    -- and the backup hw made of the database before it deleted, unless
    -- the configuration turns the copies of the database off
    ResponseDeleted !Text !(Maybe BackupFiles)
  | -- | The settings setconfig wrote to the configuration file: each key
    -- with its new value, and the file. Then what it changed about the
    -- journal hw keeps, when it turned it on or off.
    ResponseSetConfig ![(Text, Toml.Value)] !FilePath !(Maybe JournalSwitch)
  | -- | The settings showconfig read from the configuration file: each
    -- key asked for with its value, in one order whatever was asked,
    -- and the file. Then what it says of the active portfolio.
    ResponseShowConfig ![(Text, Toml.Value)] !FilePath !ActiveShown
  | -- | The file the command wrote
    ResponseFile !FilePath
  | -- | The two files of a backup in the user-backups directory: the copy
    -- of the database, and its labels as exportwallet writes them
    ResponseBackup !FilePath !FilePath
  | -- | What restoredatabase did: the copy it read, as the user named it,
    -- what the database holds now, which is what the copy held, and the
    -- backup hw made of the database it replaced. There is no backup
    -- when that database held no wallet, or when the configuration turns
    -- the copies of the database off.
    --
    -- A damaged database has no backup: hw cannot read it. The last
    -- field is then where restoredatabase moved its file
    -- ("Haskoin.Wallet.Database.Failure").
    ResponseRestored !FilePath !DatabaseShown !(Maybe BackupFiles) !(Maybe FilePath)
  | -- | The copies hw keeps, as showbackups shows them: how many of each
    -- kind, and the newest of each ("Haskoin.Wallet.Database.Backup")
    ResponseBackups !BackupsShown
  | -- | What a command of the indexer of hw did, or found
    -- ("Haskoin.Wallet.Indexer.Answer")
    ResponseIndexer !IndexerAnswer
  | -- | What importwallet did with a file: the wallets and the accounts it
    -- names, the labels and locks set, and what it could not place; then
    -- the active portfolio after it, if the database has one
    ResponseImport !ImportReport !(Maybe ActiveAfter)
  | -- | A file of a wallet as show shows it, before it is imported: the
    -- file, as the user named it, then each wallet and each account as
    -- importwallet would leave it, with its labels and locks, and the
    -- rest of the file. The database keeps nothing of it. The answer
    -- names the file so that the screen can say which file it shows, and
    -- of which kind: show also takes a database file, and a user with a
    -- backup of each must not take one for the other.
    ResponseWalletFile !FilePath !FileShown
  | -- | A database file as show shows it, before the user puts it in
    -- place of the database: the file, as the user named it, then its
    -- format version, its wallets and their portfolios
    -- ("Haskoin.Wallet.Database.File"). The file stays as it is.
    ResponseDatabaseFile !FilePath !DatabaseShown
  | -- | Portfolios, each with its figures on each network. The JSON gives
    -- each account with its output descriptor.
    ResponsePortfolios ![PortfolioView]
  | -- | An address of an account, with what hw knows of its funds: the
    -- totals of its coins, what they are worth and what it can spend
    -- now, or that its pool was never synced (the type t'AddressFunds').
    -- Then its tags, the contact of the address book at this address,
    -- if there is one ("Haskoin.Wallet.Contacts"), and the active
    -- portfolio, which may be another one. The answer of tag and of untag
    -- with --with-change also gives the change addresses that followed the
    -- address.
    ResponseAddress !AccountRef !AddressView !AddressFunds ![ShownTag] !(Maybe Contact) !(Maybe ChangeFollowed) !(Maybe PortfolioRef)
  | -- | Addresses, grouped by account, each with what hw knows of its
    -- funds (the type t'AddressFunds') and its tags
    ResponseAddresses ![Group (AddressView, AddressFunds, [ShownTag])]
  | -- | The addresses that hold coins, grouped by network, each with the
    -- balance of its coins. Each group comes with the total of its
    -- network, which the listing gives before the addresses. The total
    -- counts every coin the listing covers on the network, whatever part
    -- of them a page shows. Each address comes with its tags.
    ResponseBalances ![(Group (AddressView, CoinBalance, [ShownTag]), CoinBalance)]
  | -- | The address of an account at a path of one of its chains, derived
    -- from the key of the account, which the wallet does not hold: what
    -- show answers for such a path. The address is cut, its middle hidden
    -- ("Haskoin.Wallet.CutAddress"), in JSON too, so that no script pays
    -- it either. JSON gives it as "cutaddress", since it is no address.
    ResponseDerivedAddr !AccountRef !SoftPath !Text
  | -- | Transactions, grouped by network, as the portfolio sees them
    ResponseTxs ![On (GroupOf ListedTx)]
  | -- | The activity of the active portfolio month by month, on each
    -- network: what activity answers. A network where the portfolio
    -- never synced has no activity: hw asked no server what happened
    -- there, and states no figure for it.
    ResponseActivity ![(Place, Maybe Activity)]
  | -- | Pending transactions, each with where it is, and the active
    -- portfolio. The listing covers every portfolio, and the screen names
    -- the portfolio after the paths of a transaction of another one than
    -- the active one.
    ResponsePendingTxs !(Maybe PortfolioRef) ![On (Placed TxInfo)]
  | -- | A transaction of a portfolio on a network, and the active
    -- portfolio, which may be another one: a transfer between two
    -- portfolios is of the one that pays it
    ResponseTx !(On (Placed TxInfo)) !(Maybe PortfolioRef)
  | -- | A transaction just labelled, tagged or untagged, which says
    -- which, as each portfolio that holds it sees it: the portfolio of a
    -- pending one, or every portfolio whose history has it. Then the active
    -- portfolio, which may be none of them.
    ResponseLabelledTxs !TxEdit ![On (Placed TxInfo)] !(Maybe PortfolioRef)
  | -- | A transaction as each portfolio that holds it sees it, as show
    -- answers: the portfolio of a pending one, or every portfolio whose
    -- history has it, such as both ends of a payment between two
    -- portfolios. Then the active portfolio, which may be none of them.
    ResponseHeldTxs ![On (Placed TxInfo)] !(Maybe PortfolioRef)
  | -- | A transaction just prepared by preparetx, preparesendall or
    -- bumpfee, with the coins it leaves in the portfolio and why: the
    -- coins that coin control chose and could not spend, and for a
    -- send-all every coin it does not send. Then the active portfolio. A
    -- replacement is of the portfolio of the transaction it replaces,
    -- which may be another one.
    ResponsePrepared !(On Prepared) !(Maybe PortfolioRef)
  | -- | A sweep just prepared by preparesweep, on its network: of the
    -- portfolio it pays, if it pays one, with the active portfolio, which
    -- may be another one. Then the addresses given to sweep from that
    -- hold no coin, and the coins worth less than their fee that the sweep
    -- does not take. The sweep leaves them out, and the user who gave them
    -- would otherwise believe that they were swept.
    ResponseSweep !(On Swept) !(Maybe PortfolioRef)
  | -- | A transaction outside the wallet, a sweep between outside
    -- addresses, on its network
    ResponseOutsideTx !(On TxInfo)
  | -- | A pending transaction of the wallet as it was sent, where it
    -- was, and what the sync that follows a sending did. In JSON it is
    -- the answer of a transaction (the constructor 'ResponseTx'), with
    -- the fields of the sync added: a script that read the transaction
    -- of broadcast still reads it.
    ResponseSentPending !(On (Placed TxInfo)) !SyncAfter !(Maybe PortfolioRef)
  | -- | A transaction the wallet does not hold, sent on its network, and
    -- what the sync that follows a sending did. Such a transaction may
    -- still spend coins of a portfolio, as a payment prepared on another
    -- computer does.
    ResponseSentTx !AnyNetwork !TxHash !SyncAfter
  | -- | A pending transaction deleted, by its nosigHash and its id if it
    -- was signed, with the number of coins and of addresses it held
    ResponseDeleteTx !TxHash !(Maybe TxHash) !Natural !Natural
  | -- | Coins, grouped by network
    ResponseCoins ![On (GroupOf JsonCoin)]
  | -- | One coin with every detail, with the account that holds it, as
    -- show, lockcoin and unlockcoin answer, and the active portfolio,
    -- which may be another one: a coin tells where it is. It is an answer
    -- of its own, rather than a listing of one coin, so that it says its
    -- account, as the answer of an address does.
    ResponseCoin !AccountKind !(On (Placed JsonCoin)) !(Maybe PortfolioRef)
  | -- | A signed message, its signature in base64, and the address that
    -- signed it
    ResponseSignMsg !Text !Text !Text
  | -- | A message, a signature in base64, the address it is said to be
    -- signed from, and whether it is
    ResponseVerifyMsg !Text !Text !Text !Bool
  | -- | The sync of each portfolio on each network synced, the networks
    -- without a server, the networks not synced, each with the
    -- failure of its store, the contacts of the address book that a
    -- wallet of the database holds the address of, by network, each with
    -- that address of the wallet ("Haskoin.Wallet.Contacts"), and the
    -- wallets of the database with their portfolios, the active one
    -- marked. A sync covers every portfolio, and the answer shows each
    -- under the line of its wallet. txs, a step after it, lists the
    -- active portfolio alone, so new transactions in another portfolio
    -- need a switch first. pendingtxs lists every portfolio, so a pending
    -- transaction in conflict needs none.
    ResponseSync ![SyncRes] ![AnyNetwork] ![(AnyNetwork, Failure)] ![(AnyNetwork, [(Contact, Holder)])] ![WalletShown]
  | -- | What recover found of a seed. In order: the networks searched;
    -- the gap of portfolios the search ended on; the wallet of the seed
    -- with its portfolios, if it has one now; the indexes of the portfolios created; the sync
    -- of each portfolio of the wallet on each network searched; the funds
    -- of the seed at the
    -- accounts hw does not hold, each with its network; whether the bip44
    -- accounts of Bitcoin were left out on bch, whose server may not
    -- learn their addresses ('Haskoin.Wallet.Sync.recoverForeignKinds');
    -- the networks without a server; the networks left out, each with the failure
    -- of its store; the active portfolio after it, if the database has
    -- one; and what to check when nothing at all was found of a secret
    -- that takes a passphrase.
    ResponseRecover ![AnyNetwork] !Natural !(Maybe WalletShown) ![Natural] ![SyncRes] ![(AnyNetwork, ForeignFunds)] !Bool ![AnyNetwork] ![(AnyNetwork, Failure)] !(Maybe ActiveAfter) !(Maybe Text)
  | -- | The fee rates recent blocks paid, on the network asked
    ResponseFees !AnyNetwork !FeeRates
  | -- | Tags of the database, each with its colour and with how many
    -- addresses and transactions have it: what tags lists, and what tag
    -- answers when it only colours a tag
    ResponseTags ![TagUse]
  | -- | A tag renamed in the whole database: the name it had, and the
    -- tag as it is now, with its colour and with how many addresses,
    -- transactions and contacts have it
    ResponseTagRenamed !Tag !TagUse
  | -- | A tag merged into another one: the name of the tag that is gone,
    -- and the tag it was merged into, as it is now. It is an answer of its
    -- own, and not a renamed tag with a mark, so that a script tells the
    -- two apart by the type of the answer.
    ResponseTagMerged !Tag !TagUse
  | -- | A tag deleted from the whole database, as it was: with its colour,
    -- with how many addresses, transactions and contacts had it, and with
    -- whether it locked its coins. The answers of renametag give a tag the
    -- same way.
    ResponseTagDeleted !TagUse
  | -- | A contact of the address book on its network, as it is now: what
    -- newcontact answers, and label, tag, untag and show for an address
    -- of the address book
    ResponseContact !AnyNetwork !Contact
  | -- | The contacts of the address book, grouped by network, in the
    -- order contacts lists them, each with the address of the wallet it
    -- is, when a wallet of the database came to hold its address
    ResponseContacts ![(AnyNetwork, [(Contact, Maybe Holder)])]
  | -- | A contact deleted from the address book, as it was
    ResponseContactDeleted !AnyNetwork !Contact
  deriving (Eq, Show)

-- | Two answers of one listing as one: the groups of the second after
-- those of the first. A listing that covers a whole portfolio is read
-- group by group, and --json writes it as one answer. Any other pair
-- gives the first.
joinListings :: Response -> Response -> Response
joinListings (ResponseAddresses a) (ResponseAddresses b) = ResponseAddresses (a <> b)
joinListings (ResponseBalances a) (ResponseBalances b) = ResponseBalances (a <> b)
joinListings (ResponseTxs a) (ResponseTxs b) = ResponseTxs (a <> b)
joinListings (ResponseCoins a) (ResponseCoins b) = ResponseCoins (a <> b)
joinListings (ResponsePendingTxs active a) (ResponsePendingTxs _ b) = ResponsePendingTxs active (a <> b)
joinListings (ResponsePortfolios a) (ResponsePortfolios b) = ResponsePortfolios (a <> b)
joinListings (ResponseContacts a) (ResponseContacts b) = ResponseContacts (a <> b)
joinListings first _ = first

{- JSON -}

-- | An answer in JSON: an object naming its type, with its fields
typed :: Text -> [Pair] -> Value
typed kind fields = object (("type" .= kind) : fields)

-- | The keys of the configuration file in the JSON of setconfig and of
-- showconfig: an object for each key, with its value, in the order of
-- the answer
keyValues :: [(Text, Toml.Value)] -> [Value]
keyValues settings = [object ["key" .= key, "value" .= settingJson value] | (key, value) <- settings]

-- | A value of the configuration file in JSON, in the type its key has
-- in the file: a text, a boolean or a number. hw writes no other type of
-- TOML, which would be its text in the file.
settingJson :: Toml.Value -> Value
settingJson = \case
  Toml.Text name -> toJSON name
  Toml.Bool switch -> toJSON switch
  Toml.Integer number -> toJSON number
  value -> toJSON (tomlValue value)

-- | A value of the configuration file back from its JSON ('settingJson')
settingOfJson :: Value -> Parser Toml.Value
settingOfJson = \case
  String name -> return (Toml.Text name)
  Bool switch -> return (Toml.Bool switch)
  number -> Toml.Integer <$> parseJSON number

-- | What showconfig says of the active portfolio, back from its JSON. A
-- key that is there, even null, says what was asked for, so a key left
-- out reads apart from a key set to null ('.:!').
activeShown :: Object -> Parser ActiveShown
activeShown o = do
  portfolioM <- o .:! "activeportfolio"
  walletM <- o .:! "activewallet"
  return $ case (portfolioM, walletM) of
    (Just refM, _) -> ActivePortfolioShown refM
    (Nothing, Just indexM) -> ActiveWalletShown indexM
    (Nothing, Nothing) -> ActiveNotAsked

instance ToJSON NewSecret where
  toJSON = object . newSecretPairs

-- | The keys of a secret hw made
newSecretPairs :: NewSecret -> [Pair]
newSecretPairs = \case
  NewMnemonic source ws -> ["entropysource" .= source, "mnemonic" .= ws]
  NewShares source threshold shares -> ["entropysource" .= source, "threshold" .= threshold, "shares" .= shares]

instance FromJSON NewSecret where
  parseJSON = withObject "new secret" $ \o -> do
    sharesM <- o .:? "shares"
    case sharesM of
      Just shares -> NewShares <$> o .: "entropysource" <*> o .: "threshold" <*> return shares
      Nothing -> NewMnemonic <$> o .: "entropysource" <*> o .: "mnemonic"

-- | The secrets of an answer, all under its key "secret": the mnemonic or
-- the shares hw made, and the master private key that --show-master-key
-- asked for, under "masterkey". A script that keeps an answer then has
-- one key to take out of it. Null when the answer has no secret.
secretsJson :: Maybe NewSecret -> Maybe Text -> Value
secretsJson Nothing Nothing = Null
secretsJson secretM masterKeyM =
  object (maybe [] newSecretPairs secretM <> ["masterkey" .= key | Just key <- [masterKeyM]])

-- | The secrets of an answer back from its key "secret" ('secretsJson'),
-- which an answer without a secret may lack
parseSecrets :: Object -> Parser (Maybe NewSecret, Maybe Text)
parseSecrets o =
  o .:? "secret" >>= \case
    Nothing -> return (Nothing, Nothing)
    Just secrets -> do
      made <- secrets .:? "entropysource" :: Parser (Maybe Value)
      (,) <$> traverse (const (parseJSON (Object secrets))) made <*> secrets .:? "masterkey"

instance ToJSON AccountCounts where
  toJSON counts = object ["type" .= countsKind counts, "external" .= countsExternal counts, "internal" .= countsInternal counts]

instance FromJSON AccountCounts where
  parseJSON = withObject "account of a group" $ \o -> AccountCounts <$> o .: "type" <*> o .: "external" <*> o .: "internal"

-- | The keys of a group, without its rows: where it is, its accounts,
-- and whether the portfolio ever synced there, under "synced". A group
-- that never synced has no row, which says nothing of what the chain
-- holds: a script reads "synced" first.
groupPairs :: Group row -> [Pair]
groupPairs g = placePairs (groupPlace g) <> ["accounts" .= groupAccounts g, "synced" .= groupSynced g]

-- | A group back from its keys, with its rows read by the function given
-- its network
parseGroup :: (AnyNetwork -> Object -> Parser [row]) -> Object -> Parser (Group row)
parseGroup rowsOf o = do
  place <- parsePlace o
  Group place <$> o .: "accounts" <*> o .: "synced" <*> rowsOf (placeNetwork place) o

-- | The balance of the coins of a network back from the keys
-- 'coinBalancePairs' writes
parseCoinBalance :: Object -> Parser CoinBalance
parseCoinBalance o = CoinBalance <$> o .: "total" <*> o .: "spendable" <*> o .: "lockedbytx" <*> o .: "lockedbyuser" <*> o .: "lockedbytag" <*> o .: "lockedbytokens"

instance ToJSON Response where
  toJSON = \case
    -- No private key or mnemonic that the error quotes goes to a script
    ResponseError err -> typed "error" (("error" .= hidingSecrets (cs (failureText err))) : reasonPairs err <> serverPairs err)
    -- The master private key is beside the mnemonic under "secret", and
    -- only when it was asked for ('secretsJson'). The warning is a key
    -- only when there is one, and the sheet only when one was written.
    ResponseNewPortfolio secretM masterKeyM view active warningM sheetM ->
      typed
        "newportfolio"
        ( ["secret" .= secretsJson secretM masterKeyM, "portfolio" .= view, "activeportfolio" .= active]
            <> ["warning" .= warning | Just warning <- [warningM]]
            <> ["mnemonicsheet" .= sheet | Just sheet <- [sheetM]]
        )
    ResponsePortfolio view -> typed "portfolio" ["portfolio" .= view]
    ResponseSwitched view -> typed "switch" ["portfolio" .= view]
    ResponseChecked ref result text masterKeyM ->
      typed "checked" (portfolioRefPairs ref <> ["result" .= result, "text" .= text] <> ["secret" .= secretsJson Nothing masterKeyM | isJust masterKeyM])
    -- The backup is a key only when one was made
    ResponseDeleted text backupM -> typed "deleted" (("text" .= text) : ["backup" .= backup | Just backup <- [backupM]])
    -- The journal is a key only when the command turned it on or off
    ResponseSetConfig settings file journalM ->
      typed "setconfig" (["settings" .= keyValues settings, "file" .= file] <> ["journal" .= switched | Just switched <- [journalM]])
    -- The active portfolio and the active wallet are keys only when asked
    -- for. Each is null in a database without a portfolio.
    ResponseShowConfig settings file active ->
      typed "showconfig" (["settings" .= keyValues settings, "file" .= file] <> activePairs active)
      where
        activePairs = \case
          ActiveNotAsked -> []
          ActivePortfolioShown refM -> ["activeportfolio" .= refM]
          ActiveWalletShown walletM -> ["activewallet" .= walletM]
    ResponseFile file -> typed "file" ["file" .= file]
    ResponseBackup database labels -> typed "backup" ["database" .= database, "labels" .= labels]
    ResponseRestored file shown backupM damagedM ->
      typed "restored" $
        (("file" .= file) : databaseShownPairs shown)
          <> ["backup" .= backup | Just backup <- [backupM]]
          <> ["damaged" .= damaged | Just damaged <- [damagedM]]
    ResponseBackups shown -> typed "backups" (backupsShownPairs shown)
    ResponseIndexer answer -> typed "indexer" (indexerAnswerPairs answer)
    ResponseImport report active -> typed "import" (reportPairs report <> ["activeportfolio" .= active])
    ResponseWalletFile file shown -> typed "walletfile" (("file" .= file) : fileShownPairs shown)
    ResponseDatabaseFile file shown -> typed "databasefile" (("file" .= file) : databaseShownPairs shown)
    ResponsePortfolios views -> typed "portfolios" ["portfolios" .= views]
    ResponseAddress ref addr funds tags contactM followedM _ ->
      typed "address" $
        ["account" .= ref, "address" .= addressWithFunds (accountRefNetwork ref) addr funds tags]
          <> ["contact" .= contact | Just contact <- [contactM]]
          <> maybe [] (changeFollowedPairs (accountRefNetwork ref)) followedM
    ResponseAddresses groups ->
      typed
        "addresses"
        [ "groups"
            .= [ object (groupPairs g <> ["addresses" .= [addressWithFunds (groupNetwork g) addr funds tags | (addr, funds, tags) <- groupRows g]])
               | g <- groups
               ]
        ]
    ResponseBalances groups ->
      typed
        "balances"
        [ "groups"
            .= [ object (groupPairs g <> ["total" .= object (coinBalancePairs total), "addresses" .= [addressWithCoinBalance (groupNetwork g) addr balance tags | (addr, balance, tags) <- groupRows g]])
               | (g, total) <- groups
               ]
        ]
    ResponseDerivedAddr ref path cut ->
      typed "derivedaddr" ["account" .= ref, "derivation" .= path, "cutaddress" .= cut]
    ResponseTxs groups ->
      typed "txs" ["groups" .= [object (groupPairs g <> ["txs" .= groupRows g]) | On _ (GroupOf g) <- groups]]
    -- A group has no key "accounts": the figures are those of the whole
    -- portfolio on the network, whatever its accounts
    ResponseActivity groups ->
      typed "activity" ["groups" .= [object (placePairs place <> maybe notSyncedPairs activityPairs activity) | (place, activity) <- groups]]
    -- The active portfolio is left out, as in the answers about one thing
    ResponsePendingTxs _ held -> typed "pendingtxs" ["txs" .= (heldTxJson <$> held)]
    -- The active portfolio is left out of the answers about one thing:
    -- see the module header
    ResponseTx placed _ -> typed "tx" (placedTxPairs placed)
    ResponseSentPending placed after _ -> typed "tx" (placedTxPairs placed <> syncAfterPairs after)
    ResponseLabelledTxs edit held _ -> typed "labelledtxs" ["edit" .= txEditText edit, "txs" .= (heldTxJson <$> held)]
    ResponseHeldTxs held _ -> typed "heldtxs" ["txs" .= (heldTxJson <$> held)]
    ResponsePrepared (On net prepared) _ ->
      typed "prepared" (placePairs (Place prepared.preparedPortfolio (AnyNetwork net)) <> ["tx" .= prepared.preparedInfo, "left" .= prepared.preparedLeft])
    -- A sweep that pays no portfolio names its network alone
    ResponseSweep (On net swept) _ ->
      typed "sweep" $
        maybe ["network" .= net.name] (\ref -> placePairs (Place ref (AnyNetwork net))) swept.sweptPortfolio
          <> ["tx" .= swept.sweptInfo, "emptyaddrs" .= (addrToText <$> swept.sweptEmpty), "dustcoins" .= (unsweptJson <$> leftFor WorthLessThanItsFee swept.sweptLeft), "tokencoins" .= (unsweptJson <$> leftFor HoldsTokens swept.sweptLeft)]
    ResponseOutsideTx (On net info) -> typed "outsidetx" ["network" .= net.name, "tx" .= info]
    ResponseSentTx net txid after -> typed "senttx" (["network" .= net.name, "txid" .= txid] <> syncAfterPairs after)
    ResponseDeleteTx nosigH txidM coins addrs ->
      typed "deletetx" ["nosighash" .= nosigH, "txid" .= txidM, "freedcoins" .= coins, "freedaddrs" .= addrs]
    ResponseCoins groups ->
      typed "coins" ["groups" .= [object (groupPairs g <> ["coins" .= groupRows g]) | On _ (GroupOf g) <- groups]]
    ResponseCoin kind coin@(On _ placed) _ ->
      typed "coin" ["account" .= AccountRef (placedAt coin) kind, "coin" .= placed.placedValue]
    ResponseSignMsg message signature addr ->
      typed "signmsg" ["message" .= message, "signature" .= signature, "address" .= addr]
    ResponseVerifyMsg message signature addr valid ->
      typed "verifymsg" ["message" .= message, "signature" .= signature, "address" .= addr, "valid" .= valid]
    ResponseSync results notServed notSynced held wallets ->
      typed
        "sync"
        [ "syncres" .= (syncResJson <$> results),
          "notserved" .= ((.name) <$> notServed),
          "notsynced" .= (failedNetworkJson <$> notSynced),
          "contactsheld" .= [contactGroupJson (net, [(contact, Just holder) | (contact, holder) <- contacts]) | (net, contacts) <- held],
          "wallets" .= wallets
        ]
    ResponseRecover searched gap walletM created results elsewhere bitcoinLeftOut notServed notSearched active hintM ->
      typed
        "recover"
        ( [ "networks" .= ((.name) <$> searched),
            "portfoliogap" .= gap,
            "wallet" .= walletM,
            "portfolios" .= created,
            "syncres" .= (syncResJson <$> results),
            "unspendable" .= (uncurry foreignFundsJson <$> elsewhere),
            "bitcoinaccountsnotsearched" .= bitcoinLeftOut,
            "notserved" .= ((.name) <$> notServed),
            "notsearched" .= (failedNetworkJson <$> notSearched),
            "activeportfolio" .= active
          ]
            <> ["hint" .= hint | Just hint <- [hintM]]
        )
    ResponseFees net rates -> typed "fees" ["network" .= net.name, "feerates" .= rates]
    ResponseTags uses -> typed "tags" ["tags" .= uses]
    ResponseTagRenamed old use -> typed "tagrenamed" ["from" .= old, "tag" .= use]
    ResponseTagMerged old use -> typed "tagmerged" ["from" .= old, "tag" .= use]
    ResponseTagDeleted use -> typed "tagdeleted" ["tag" .= use]
    ResponseContact net contact -> typed "contact" ["network" .= net.name, "contact" .= contact]
    ResponseContacts groups -> typed "contacts" ["groups" .= (contactGroupJson <$> groups)]
    ResponseContactDeleted net contact -> typed "contactdeleted" ["network" .= net.name, "contact" .= contact]

instance FromJSON Response where
  parseJSON = withObject "response" $ \o -> do
    kind <- o .: "type"
    case kind :: Text of
      "error" -> ResponseError <$> parseFailure (o .: "network") o
      "newportfolio" -> uncurry ResponseNewPortfolio <$> parseSecrets o <*> o .: "portfolio" <*> o .: "activeportfolio" <*> o .:? "warning" <*> o .:? "mnemonicsheet"
      "portfolio" -> ResponsePortfolio <$> o .: "portfolio"
      "switch" -> ResponseSwitched <$> o .: "portfolio"
      "checked" -> ResponseChecked <$> parsePortfolioRef o <*> o .: "result" <*> o .: "text" <*> (snd <$> parseSecrets o)
      "deleted" -> ResponseDeleted <$> o .: "text" <*> o .:? "backup"
      "setconfig" -> ResponseSetConfig <$> (mapM keyValue =<< o .: "settings") <*> o .: "file" <*> o .:? "journal"
      "showconfig" -> ResponseShowConfig <$> (mapM keyValue =<< o .: "settings") <*> o .: "file" <*> activeShown o
      "file" -> ResponseFile <$> o .: "file"
      "backup" -> ResponseBackup <$> o .: "database" <*> o .: "labels"
      "restored" -> ResponseRestored <$> o .: "file" <*> parseDatabaseShown o <*> o .:? "backup" <*> o .:? "damaged"
      "backups" -> ResponseBackups <$> parseBackupsShown o
      "indexer" -> ResponseIndexer <$> parseIndexerAnswer o
      "import" -> ResponseImport <$> parseReport o <*> o .:? "activeportfolio"
      "walletfile" -> ResponseWalletFile <$> o .: "file" <*> parseFileShown o
      "databasefile" -> ResponseDatabaseFile <$> o .: "file" <*> parseDatabaseShown o
      "portfolios" -> ResponsePortfolios <$> o .: "portfolios"
      "address" -> do
        ref <- o .: "account"
        (addr, funds, tags) <- parseAddressWithFunds =<< o .: "address"
        contactM <- o .:? "contact"
        followedM <- parseChangeFollowed o
        return (ResponseAddress ref addr funds tags contactM followedM activeLeftOut)
      "addresses" -> ResponseAddresses <$> (mapM (withObject "group" (parseGroup (\_ g -> mapM parseAddressWithFunds =<< g .: "addresses"))) =<< o .: "groups")
      "balances" -> ResponseBalances <$> (mapM balanceGroup =<< o .: "groups")
      "derivedaddr" -> ResponseDerivedAddr <$> o .: "account" <*> o .: "derivation" <*> o .: "cutaddress"
      "txs" -> ResponseTxs <$> (mapM (groupOf "txs") =<< o .: "groups")
      "activity" -> ResponseActivity <$> (mapM (withObject "activity of a network" (\g -> (,) <$> parsePlace g <*> parseActivity g)) =<< o .: "groups")
      "tx" -> do
        placed <- placedTx o
        -- A transaction just sent comes with the sync that followed
        afterM <- parseSyncAfter o
        return $ case afterM of
          Just after -> ResponseSentPending placed after activeLeftOut
          Nothing -> ResponseTx placed activeLeftOut
      "pendingtxs" -> ResponsePendingTxs activeLeftOut <$> (mapM heldTx =<< o .: "txs")
      "labelledtxs" -> ResponseLabelledTxs <$> (parseTxEdit =<< o .: "edit") <*> (mapM heldTx =<< o .: "txs") <*> pure activeLeftOut
      "heldtxs" -> (`ResponseHeldTxs` activeLeftOut) <$> (mapM heldTx =<< o .: "txs")
      "prepared" -> do
        Place ref (AnyNetwork net) <- parsePlace o
        prepared <- Prepared ref <$> o .: "tx" <*> o .: "left"
        return (ResponsePrepared (On net prepared) activeLeftOut)
      "sweep" -> do
        AnyNetwork net <- namedNetwork o
        portfolioM <- o .:? "portfolio" :: Parser (Maybe Value)
        placeM <- traverse (const (parsePlace o)) portfolioM
        info <- o .: "tx"
        empty <- mapM (maybe (fail "Invalid address") return . textToAddr) =<< o .: "emptyaddrs"
        dust <- mapM (parseUnswept WorthLessThanItsFee) =<< o .: "dustcoins"
        withTokens <- mapM (parseUnswept HoldsTokens) =<< o .: "tokencoins"
        return (ResponseSweep (On net (Swept (placePortfolio <$> placeM) info empty (withTokens <> dust))) activeLeftOut)
      "outsidetx" -> do
        AnyNetwork net <- namedNetwork o
        ResponseOutsideTx . On net <$> o .: "tx"
      "senttx" -> ResponseSentTx <$> namedNetwork o <*> o .: "txid" <*> (maybe (fail "No sync after the sending") return =<< parseSyncAfter o)
      "deletetx" -> ResponseDeleteTx <$> o .: "nosighash" <*> o .:? "txid" <*> o .: "freedcoins" <*> o .: "freedaddrs"
      "coins" -> ResponseCoins <$> (mapM (groupOf "coins") =<< o .: "groups")
      "coin" -> do
        AccountRef (Place ref (AnyNetwork net)) ofKind <- o .: "account"
        coin <- o .: "coin"
        return (ResponseCoin ofKind (On net (Placed ref coin)) activeLeftOut)
      "signmsg" -> ResponseSignMsg <$> o .: "message" <*> o .: "signature" <*> o .: "address"
      "verifymsg" -> ResponseVerifyMsg <$> o .: "message" <*> o .: "signature" <*> o .: "address" <*> o .: "valid"
      "sync" ->
        ResponseSync
          <$> (mapM parseSyncRes =<< o .: "syncres")
          <*> (mapM networkNamed =<< o .: "notserved")
          <*> (mapM parseFailedNetwork =<< o .: "notsynced")
          <*> (mapM heldGroup =<< o .:? "contactsheld" .!= [])
          <*> o .: "wallets"
      "recover" ->
        ResponseRecover
          <$> (mapM networkNamed =<< o .: "networks")
          <*> o .: "portfoliogap"
          <*> o .:? "wallet"
          <*> o .: "portfolios"
          <*> (mapM parseSyncRes =<< o .: "syncres")
          <*> (mapM parseForeignFunds =<< o .: "unspendable")
          <*> o .: "bitcoinaccountsnotsearched"
          <*> (mapM networkNamed =<< o .: "notserved")
          <*> (mapM parseFailedNetwork =<< o .: "notsearched")
          <*> o .:? "activeportfolio"
          <*> o .:? "hint"
      "fees" -> ResponseFees <$> namedNetwork o <*> o .: "feerates"
      "tags" -> ResponseTags <$> o .: "tags"
      "tagrenamed" -> ResponseTagRenamed <$> o .: "from" <*> o .: "tag"
      "tagmerged" -> ResponseTagMerged <$> o .: "from" <*> o .: "tag"
      "tagdeleted" -> ResponseTagDeleted <$> o .: "tag"
      "contact" -> ResponseContact <$> namedNetwork o <*> o .: "contact"
      "contacts" -> ResponseContacts <$> (mapM parseContactGroup =<< o .: "groups")
      "contactdeleted" -> ResponseContactDeleted <$> namedNetwork o <*> o .: "contact"
      _ -> fail "Invalid JSON response type"
    where
      -- The JSON of an answer about one thing leaves out the active
      -- portfolio: see the module header
      activeLeftOut = Nothing
      namedNetwork o = networkNamed =<< o .: "network"
      -- The contacts of a network that the wallet holds: each has the
      -- address of the wallet it is
      heldGroup entry = do
        (net, contacts) <- parseContactGroup entry
        (,) net <$> mapM (\(contact, holderM) -> maybe (fail "A contact without the address of the wallet") (return . (,) contact) holderM) contacts
      keyValue :: Value -> Parser (Text, Toml.Value)
      keyValue = withObject "setting" $ \entry -> (,) <$> entry .: "key" <*> (settingOfJson =<< entry .: "value")
      -- A transaction with where it is, which names its network
      heldTx = withObject "transaction of a portfolio" placedTx
      balanceGroup = withObject "balances of a network" $ \entry ->
        (,)
          <$> parseGroup (\_ g -> mapM parseAddressWithCoinBalance =<< g .: "addresses") entry
          <*> (parseCoinBalance =<< entry .: "total")

-- | The contacts of a network in the JSON of an answer: the name of the
-- network, then each contact, with the address of the wallet it is under
-- the key ownaddress, when a wallet of the database holds its address
contactGroupJson :: (AnyNetwork, [(Contact, Maybe Holder)]) -> Value
contactGroupJson (net, contacts) = object ["network" .= net.name, "contacts" .= (listed <$> contacts)]
  where
    listed (contact, holderM) = case (toJSON contact, holderM) of
      (Object fields, Just holder) -> Object (KeyMap.insert "ownaddress" (toJSON holder) fields)
      (plain, _) -> plain

-- | The contacts of a network back from 'contactGroupJson'
parseContactGroup :: Value -> Parser (AnyNetwork, [(Contact, Maybe Holder)])
parseContactGroup = withObject "contacts of a network" $ \entry ->
  (,) <$> (networkNamed =<< entry .: "network") <*> (mapM listed =<< entry .: "contacts")
  where
    listed = withObject "contact" $ \fields -> (,) <$> parseJSON (Object fields) <*> fields .:? "ownaddress"

-- | The network of a name in JSON
networkNamed :: String -> Parser AnyNetwork
networkNamed = maybe (fail "Unknown network") return . Network.networkNamed

-- | A transaction with where it is in JSON, in a list of transactions of
-- several portfolios
heldTxJson :: On (Placed TxInfo) -> Value
heldTxJson = object . placedTxPairs

-- | The fields of a transaction of a portfolio: its place, and the
-- transaction under "tx"
placedTxPairs :: On (Placed TxInfo) -> [Pair]
placedTxPairs held@(On _ placed) = placePairs (placedAt held) <> ["tx" .= placed.placedValue]

-- | A transaction of a portfolio back from the fields 'placedTxPairs'
-- writes: the network of its place says how its addresses read
placedTx :: Object -> Parser (On (Placed TxInfo))
placedTx o = do
  Place ref (AnyNetwork net) <- parsePlace o
  On net . Placed ref <$> o .: "tx"

-- | A group of a listing back from its JSON, with its rows under the key:
-- the network of its place says how the rows read
groupOf :: (forall n. (HwNetwork n) => FromJSON (f n)) => Json.Key -> Value -> Parser (On (GroupOf f))
groupOf key = withObject "group of a listing" $ \g -> do
  place@(Place _ (AnyNetwork net)) <- parsePlace g
  group <- Group place <$> g .: "accounts" <*> g .: "synced" <*> g .: key
  return (On net (GroupOf group))

-- | A coin a sweep leaves in JSON, with the keys a coin of the wallet has
-- for them: its outpoint, its address in the text of the network, and its
-- value. Why the sweep leaves it is told by the list it is in: the dust
-- coins under "dustcoins", the coins that hold tokens under "tokencoins".
unsweptJson :: (HwNetwork n) => UnsweptCoin n -> Value
unsweptJson left =
  object ["outpoint" .= left.outpoint, "address" .= left.address, "value" .= left.value]

-- | The coins a sweep leaves for a reason, in their order
leftFor :: UnsweptReason -> [UnsweptCoin n] -> [UnsweptCoin n]
leftFor reason = filter ((== reason) . (.reason))

-- | Read a coin a sweep leaves for a reason back from 'unsweptJson'
parseUnswept :: (HwNetwork n) => UnsweptReason -> Value -> Parser (UnsweptCoin n)
parseUnswept reason =
  withObject "UnsweptCoin" $ \o ->
    UnsweptCoin <$> o .: "outpoint" <*> o .: "address" <*> o .: "value" <*> pure reason

-- | The sync that follows a sending in JSON: \"synced\", the sync of
-- each portfolio as sync writes one, and \"syncerror\", why the sync did
-- not go through, or null. The second key is not the \"notsynced\" of
-- sync, which lists networks.
syncAfterPairs :: SyncAfter -> [Pair]
syncAfterPairs after = ["synced" .= (syncResJson <$> after.syncedAfter), "syncerror" .= after.notSyncedAfter]

-- | The sync that follows a sending back from its JSON, as
-- 'syncAfterPairs' writes it: Nothing for an answer without one
parseSyncAfter :: Object -> Parser (Maybe SyncAfter)
parseSyncAfter o = do
  syncedM <- o .:? "synced"
  forM syncedM $ \synced -> SyncAfter <$> mapM parseSyncRes synced <*> o .:? "syncerror"

-- | The sync of a portfolio on a network in JSON, with what it holds and
-- can spend now
syncResJson :: SyncRes -> Value
syncResJson res =
  object $
    placePairs (syncResPlace res)
      <> [ "balance"
             .= object
               [ "confirmed" .= syncResConfirmed res,
                 "unconfirmed" .= syncResUnconfirmed res,
                 "coins" .= syncResCoins res,
                 "total" .= syncResTotal res,
                 "spendable" .= syncResSpendable res
               ],
           "bestblock" .= syncResBlockHash res,
           "bestheight" .= syncResBlockHeight res,
           "txupdates" .= syncResTxUpdates res,
           "coinupdates" .= syncResCoinUpdates res,
           "locksmoved" .= [object ["from" .= old, "to" .= heir] | (old, heir) <- syncResLocksMoved res],
           "tokencoins" .= syncResTokenCoins res,
           "rebroadcast" .= syncResRebroadcast res,
           "notpublished" .= (unsent <$> syncResNotPublished res),
           "notlisted" .= (unsent <$> syncResNotListed res),
           "conflicted" .= syncResConflicted res,
           "discovered" .= syncResNewAddrs res
         ]

parseSyncRes :: Value -> Parser SyncRes
parseSyncRes =
  withObject "syncres" $ \o -> do
    place <- parsePlace o
    balance <- o .: "balance"
    SyncRes place
      <$> balance .: "confirmed"
      <*> balance .: "unconfirmed"
      <*> balance .: "coins"
      <*> balance .: "total"
      <*> balance .: "spendable"
      <*> o .: "bestblock"
      <*> o .: "bestheight"
      <*> o .: "txupdates"
      <*> o .: "coinupdates"
      <*> (mapM lockMoved =<< o .: "locksmoved")
      <*> o .: "tokencoins"
      <*> o .: "rebroadcast"
      <*> (mapM notPublished =<< o .: "notpublished")
      <*> (mapM notPublished =<< o .: "notlisted")
      <*> o .: "conflicted"
      <*> o .: "discovered"

-- | A lock of the user that moved back from its JSON: the coin that is
-- gone, then the coin that took its lock, as 'syncResJson' writes them
lockMoved :: Value -> Parser (OutPoint, OutPoint)
lockMoved = withObject "lock moved" $ \o -> (,) <$> o .: "from" <*> o .: "to"

-- | A transaction that a sync sent again in vain, in JSON, with the
-- reason: what the store said when it did not publish it, or what hw
-- knows of one the store took and does not list
unsent :: (TxHash, String) -> Value
unsent (txid, why) = object ["txid" .= txid, "reason" .= why]

-- | Such a transaction back from its JSON, as 'unsent' writes it
notPublished :: Value -> Parser (TxHash, String)
notPublished = withObject "transaction not published" $ \o -> (,) <$> o .: "txid" <*> o .: "reason"

-- | A network that was left out in JSON, with the failure of its store:
-- its sentence, and its reason when it has one ('reasonPairs')
failedNetworkJson :: (AnyNetwork, Failure) -> Value
failedNetworkJson (net, failure) = object (["network" .= net.name, "error" .= failureText failure] <> reasonPairs failure)

-- | A network left out back from its JSON, as 'failedNetworkJson' writes
-- it. A reason about a server is about the server of that network.
parseFailedNetwork :: Value -> Parser (AnyNetwork, Failure)
parseFailedNetwork = withObject "network left out" $ \o -> do
  net <- networkNamed =<< o .: "network"
  (,) net <$> parseFailure (return net.name) o

-- | The reason of a failure in JSON: the key "reason", with the one word
-- of the reason, and no key for a failure without a reason. A program
-- that runs hw acts on the word, and never reads the sentence for it.
-- The word is beside "error" in the answer of a command that failed,
-- and in the row of a network that a sync or a recovery left out.
reasonPairs :: Failure -> [Pair]
reasonPairs failure = case failureKind failure of
  NoReason -> []
  Because reason -> ["reason" .= reasonWord reason]
  OfServer reason _ -> ["reason" .= serverReasonWord reason]

-- | The network of the server that failed in JSON, under "network", for
-- a failure with a reason about a server. It goes in the answer of a
-- command that failed: a command over several networks fails with the
-- failure of the first one, and its answer must say which. The row of a
-- network left out has the key already.
serverPairs :: Failure -> [Pair]
serverPairs failure = ["network" .= net.name | OfServer _ net <- [failureKind failure]]

-- | A failure back from the keys of its object: its sentence under
-- "error", and its reason under "reason", if it has one. A reason about
-- a server comes with the name of its network, which the parser given
-- reads: from the row of the network, or from the answer of a command
-- that failed. A word that is no reason of this hw is refused, as any
-- value hw does not write.
parseFailure :: Parser String -> Object -> Parser Failure
parseFailure serverNetwork o = do
  said <- o .: "error"
  word <- o .:? "reason"
  case word :: Maybe Text of
    Nothing -> return (failureSaying said)
    Just named
      | Just reason <- find ((== named) . reasonWord) [minBound ..] -> return (failureBecause reason said)
      | Just reason <- find ((== named) . serverReasonWord) [minBound ..] -> do
          net <- networkNamed =<< serverNetwork
          return (serverFailure net (Just reason) said)
      | otherwise -> fail "Unknown reason of a failure"

-- | The funds of a seed at an account hw does not hold, in JSON: the
-- network, the kind of the account, its path on the network and its
-- index, how many of its addresses were used, and what they hold in
-- satoshis. The network is needed to read the path: m\/44'\/0' is an
-- account of Bitcoin on Bitcoin Cash too.
foreignFundsJson :: AnyNetwork -> ForeignFunds -> Value
foreignFundsJson net funds =
  object
    [ "network" .= net.name,
      "type" .= foreignKindName (foreignKind funds),
      "path" .= pathToStr (foreignPath net funds),
      "index" .= foreignIndex funds,
      "addresses" .= foreignUsed funds,
      "balance" .= foreignBalance funds
    ]

-- | The funds back from their JSON, with their network: the path follows
-- from the network, the kind and the index, so it is not read
parseForeignFunds :: Value -> Parser (AnyNetwork, ForeignFunds)
parseForeignFunds =
  withObject "unspendable" $ \o -> do
    net <- networkNamed =<< o .: "network"
    kind <- maybe (fail "Unknown kind of account") return . foreignKindNamed =<< o .: "type"
    (,) net <$> (ForeignFunds kind <$> o .: "index" <*> o .: "addresses" <*> o .: "balance")

-- | Whether the answer is a failure, which hw exits with: an error, a
-- signature found not valid, a mnemonic that does not match the
-- portfolio, a sync that left a network out because its store is down, or
-- a recover that did, so that a script can tell from the exit code. A
-- network without a server is no failure.
--
-- A check that says no is a failure, as for verifymsg: `hw checkmnemonic
-- && …` must not go on with a mnemonic that would not spend the funds.
-- The answer still says what was checked, and --json still gives it.
--
-- hw has one exit code for every failure, so the code of a check does not
-- tell a no from a check that could not be made. A code for the no alone
-- was turned down. The two have no clean border: a signature with one
-- character changed is not valid, and the same signature with one
-- character missing is an error, though both are a proof that is no good
-- as received. A script that needs the reason reads the --json answer,
-- where a no is an answer of the command and a check not made an error.
responseFailed :: Response -> Bool
responseFailed (ResponseError _) = True
responseFailed (ResponseVerifyMsg _ _ _ valid) = not valid
responseFailed (ResponseChecked _ matched _ _) = not matched
responseFailed (ResponseSync _ _ notSynced _ _) = not (null notSynced)
responseFailed (ResponseRecover _ _ _ _ _ _ _ _ notSearched _ _) = not (null notSearched)
responseFailed _ = False

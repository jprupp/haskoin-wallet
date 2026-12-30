{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What the shell completes from the wallet: the indexes of the wallets
-- and of their portfolios, the hashes of the pending transactions at each
-- step from preparetx to broadcast, the transactions bumpfee replaces,
-- the coins, the addresses, what label labels, and what show shows.
-- Each command is offered what it takes, and only when few enough values
-- match what was typed: see 'offeredAtMost'. The shell runs hw at each
-- Tab, so a completion reads the database and changes nothing. It writes
-- no configuration file and creates no database. It migrates nothing,
-- writes nothing, and does not wait for another command. When it cannot
-- read the database, the shell offers nothing for the word.
--
-- Most values are offered from every portfolio: the commands that take
-- them find their portfolio by themselves. Coin control takes its coins
-- and addresses from the active portfolio alone, and refuses the others,
-- so --coin, --spend-from and --change-back are offered those of the
-- active portfolio ('Looked'). The options typed before the word narrow
-- what is offered (the type t'Typed'): --wallet the portfolios of switch,
-- --network and --type the accounts, and --contact what label, tag and
-- untag work on. The defaults of the configuration are not applied.
-- Without an option, every network hw shows counts, so that the shell
-- offers a value the user may still narrow down with an option typed after
-- it.
--
-- Nothing is offered from a hidden network: neither its name for
-- --network, nor an address, a coin or a transaction the wallet has on it
-- ("Haskoin.Wallet.Config"). The commands refuse them, and a Tab that
-- offered them would show what the user hid.
--
-- A hash is offered by its short id, a1075db5, until the word typed is
-- longer than a short id, and in full after that (@offeredHash@). A coin
-- is offered by the short id of its txid in the same way, a1075db5:1.
--
-- Otherwise a value is offered in the form typed, so that the word goes
-- on as the user started it: a coin by the short id of its txid after a
-- short id and a colon, and a Bitcoin Cash address with its prefix after
-- the prefix. bash then keeps the part up to the colon and inserts the
-- rest ("Haskoin.Wallet.Cli.Parser.Completion").
--
-- The contacts of the address book are offered where an address of
-- somebody else is typed: for the recipients of a payment
-- ('recipientContacts'), and for the commands that work on a contact.
-- They are of no portfolio, so the active one plays no part. --network
-- narrows them, as it narrows the accounts.
module Haskoin.Wallet.Cli.Completion
  ( offeredAtMost,
    walletIndexes,
    portfolioIndexes,
    shownNetworkNames,
    indexerNetworkNames,
    hashesToSign,
    idsToSend,
    pendingHashes,
    idsToBump,
    txidsToConfirm,
    listedTxids,
    coinsToLock,
    coinsToUnlock,
    coinsToSpend,
    listedCoins,
    labelTargets,
    tagTargets,
    untagTargets,
    tagNames,
    shownTargets,
    walletAddresses,
    activeAddresses,
    contactAddresses,
    RecipientForm (..),
    recipientContacts,
    addressesToSpendFrom,
    addressesWithCoins,
    Looked (..),
    Typed (..),
    optionsTyped,
    readForCompletion,
  )
where

import Control.Monad (forM)
import Control.Monad.Except (ExceptT, runExceptT)
import Data.Char (isDigit, isHexDigit, toLower)
import Data.Either (fromRight, rights)
import Data.Function (on)
import Data.List (isPrefixOf, nub, nubBy, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin (ChainFamily (..), OutPoint (..), Tx, TxHash, allNets, txHash, txHashToHex)
import Haskoin.Wallet.Cli.Parser.Completion (completionParts)
import Haskoin.Wallet.Config (Config (..), configAsItIs, databaseFile, isShown)
import Haskoin.Wallet.Database (DB, DBAccount, DBAccountId, Pool (..), readOnlyBusyTimeout, runDBReadOnly)
import Haskoin.Wallet.Database.Account (CoinTotals (..), accountKind, accountNetwork, accountPool, getAccounts)
import Haskoin.Wallet.Database.Address (AddrType (..), addressesStarting)
import Haskoin.Wallet.Database.Coin (CoinLock (..), JsonCoin (..), coinAddressesStarting, coinText, coinTotalsAtAddresses, coinsStarting, coinsWith, spendingOf, toJsonCoin)
import Haskoin.Wallet.Database.Contact (contactsLabelled, contactsStarting)
import Haskoin.Wallet.Database.Migration (StoredVersion (..), latestDatabaseVersion, storedVersion)
import Haskoin.Wallet.Database.PendingTx (PendingTx (..), fromRow, pendingHashesWith, pendingRows, pendingTxs, walletHashesWith)
import Haskoin.Wallet.Database.Portfolio (Portfolio (..), activePortfolioId, getAllPortfolios, portfolioIndex, walletIndex)
import Haskoin.Wallet.Database.RawTx (lookupRawTx)
import Haskoin.Wallet.Database.Tag (tagsStarting)
import Haskoin.Wallet.Database.TxInfo (mempoolSummaries, ownTransaction, txidsStarting)
import Haskoin.Wallet.Failure (Failure)
import Haskoin.Wallet.Indexer.Address (runsIndexer)
import Haskoin.Wallet.Keys (AccountKind, indexFits, kindNamed)
import Haskoin.Wallet.Network (AnyNetwork, HwNetwork, On (..), networkNamed, onNetwork, portfolioNetworks, withAnyNetwork)
import Haskoin.Wallet.ShortId (ShortId, pickCoin, pickHash, shortCoinText, shortHashText, shortIdDigits, shortIdOf, walletTxsNamed)
import Haskoin.Wallet.Tx.BumpFee (marksReplaceable)
import Haskoin.Wallet.Tx.SignData (TxSignData (..), isSigned, shownHash)
import Haskoin.Wallet.Util (readNatural)
import Numeric.Natural (Natural)
import qualified System.Directory as D
import System.Environment (getArgs)
import UnliftIO.Exception (handleAny)

{- How many -}

-- | How many values the shell is offered at most for a word. Among more,
-- the user would not pick one from the list, and types more of the value
-- instead, or copies it from a listing. The database is asked for one
-- more than this, to know when there are too many, and for no more: a Tab
-- costs a large wallet no more than a small one.
offeredAtMost :: Int
offeredAtMost = 20

-- | How many values the database is asked for: one more than are offered
askedFor :: Natural
askedFor = fromIntegral offeredAtMost + 1

-- | The values, when they are few enough to offer: none past
-- 'offeredAtMost'
fewEnough :: [a] -> [a]
fewEnough values
  | length (take (offeredAtMost + 1) values) > offeredAtMost = []
  | otherwise = values

{- Wallets and portfolios -}

-- | The indexes of the wallets, for the --wallet of switch and of
-- exportwallet, and for the argument of deletewallet
walletIndexes :: IO [String]
walletIndexes = readForCompletion $ \_ -> do
  portfolios <- getAllPortfolios
  return (nub [show (walletIndex p.portfolioWallet) | p <- portfolios])

-- | The indexes of the portfolios, for the argument and the --portfolio
-- of switch, the argument of deleteportfolio, and the --portfolio of
-- exportwallet:
-- those of the wallet --wallet names among the words typed, or else of
-- the wallet of the active portfolio, where the three look without
-- --wallet. A database without an active portfolio has no portfolio, and
-- nothing is offered.
portfolioIndexes :: IO [String]
portfolioIndexes = do
  typed <- typedOptions
  readForCompletion $ \_ -> do
    portfolios <- getAllPortfolios
    activeM <- activePortfolioId
    let activeWallet = [walletIndex p.portfolioWallet | p <- portfolios, Just p.portfolioId == activeM]
        wallet = maybe (listToMaybe activeWallet) Just typed.typedWallet
    return (nub [show (portfolioIndex p.portfolioRow) | p <- portfolios, Just (walletIndex p.portfolioWallet) == wallet])

-- | What the options typed before the word to complete say: the wallet of
-- switch or of exportwallet, and the network and the type of the accounts
-- a value is offered from, each when its option was typed, and whether
-- label, tag or untag was told to work on a contact
data Typed = Typed
  { typedWallet :: !(Maybe Natural),
    typedNetwork :: !(Maybe AnyNetwork),
    typedKind :: !(Maybe AccountKind),
    typedContact :: !Bool
  }
  deriving (Eq, Show)

-- | The options among the words typed before the one to complete. The
-- shell passes hw those words as its arguments.
typedOptions :: IO Typed
typedOptions = do
  (indexM, typed, _) <- completionParts <$> getArgs
  return $ case indexM of
    -- The words before the one to complete, without the name of hw
    Just index -> optionsTyped (drop 1 (take index typed))
    Nothing -> optionsTyped []

-- | What the words say with --wallet, --network, --type and --contact, as
-- optparse reads them: --wallet N or --wallet=N, and the short forms -n NET
-- and -t TYPE, with or without a space. --wallet and --contact have no
-- short form. A wallet is typed by its index or by its name, 2 or wallet2
-- (@typedIndex@). Words after -- are arguments.
-- bash breaks --wallet=N into words, which 'completionParts' joins again;
-- zsh and fish pass it whole. A value that does not read is as no option.
-- A network reads in capitals too, as the command reads it.
optionsTyped :: [String] -> Typed
optionsTyped typed =
  Typed
    { typedWallet = typedIndex "wallet" =<< valueOf "--wallet" Nothing,
      typedNetwork = networkNamed . map toLower =<< valueOf "--network" (Just "-n"),
      typedKind = kindNamed . cs =<< valueOf "--type" (Just "-t"),
      typedContact = "--contact" `elem` options
    }
  where
    options = takeWhile (/= "--") typed
    valueOf :: String -> Maybe String -> Maybe String
    valueOf long shortM = go options
      where
        isOption word = word == long || Just word == shortM
        go (option : value : _) | isOption option = Just value
        go (word : rest)
          | Just value <- stripPrefix (long <> "=") word = Just value
          | Just short <- shortM, Just value@(_ : _) <- stripPrefix short word, take 2 word /= "--" = Just value
          | otherwise = go rest
        go [] = Nothing

-- | The index of a wallet or of a portfolio as typed: a number, or the
-- name the listings show, such as 2 or portfolio2, as the command line
-- reads it (@indexOf@ of "Haskoin.Wallet.Cli.Parser.Options"). The first
-- argument is the word the name starts with. An index of 2^31 or more
-- names nothing, and the command line refuses it.
typedIndex :: String -> String -> Maybe Natural
typedIndex what word = do
  index <- readNatural (cs (fromMaybe word (stripPrefix what word)))
  if indexFits index then Just index else Nothing

-- | The portfolios a value is offered from: every one, for a command that
-- finds its portfolio by itself, or the active one alone, for coin
-- control, which refuses the coins and addresses of another
data Looked = EveryPortfolio | ActivePortfolioOnly
  deriving (Eq, Show)

-- | The accounts of the portfolios looked in that the options name, on
-- the networks hw shows: those of the network and the type typed, each
-- narrowing the choice, or every such account of those portfolios without
-- any option
accountsTyped :: Config -> Looked -> Typed -> DB IO [(DBAccountId, DBAccount)]
accountsTyped cfg looked typed = do
  accounts <- getAccounts
  activeM <- activePortfolioId
  return
    [ (accId, acc)
    | (p, accId, acc) <- accounts,
      isShown cfg (accountNetwork acc),
      looked == EveryPortfolio || Just p.portfolioId == activeM,
      maybe True (== accountNetwork acc) typed.typedNetwork,
      maybe True (== accountKind acc) typed.typedKind
    ]

{- The networks -}

-- | The networks hw shows, for --network: the commands refuse the others.
-- Without a configuration file, or with one that does not read, none.
shownNetworkNames :: IO [String]
shownNetworkNames = networkNamesWhere isShown

-- | The networks hw shows that the indexer of hw runs on, for the
-- --network of its commands: they refuse the others
indexerNetworkNames :: IO [String]
indexerNetworkNames = networkNamesWhere (\cfg net -> isShown cfg net && runsIndexer net)

-- | The names of the networks of a portfolio that pass the test of the
-- configuration, in their order. The configuration is read as it is: a
-- completion writes no file.
networkNamesWhere :: (Config -> AnyNetwork -> Bool) -> IO [String]
networkNamesWhere keep = handleAny (const (return [])) $ do
  dir <- D.getAppUserDataDirectory "hw"
  configM <- configAsItIs dir
  return [net.name | Just cfg <- [configM], net <- portfolioNetworks, keep cfg net]

-- | The pools of accounts, each once
poolsOf :: [(DBAccountId, DBAccount)] -> [On Pool]
poolsOf accounts = nub (accountPool . snd <$> accounts)

{- The pending transactions -}

-- | The nosigHashes of the pending transactions to sign, for signtx and
-- signsweep: those neither signed nor sent, as the two refuse the others
hashesToSign :: String -> IO [String]
hashesToSign = shownHashesOf (\p -> not (isSigned (txOf p)) && not p.pendingTxOnline)

-- | The ids of the pending transactions to send, for broadcast: those signed
-- and not sent yet. The sync sends one again should the network lose it.
-- One in conflict is left out: the network refuses it, and deletetx
-- frees its coins.
idsToSend :: String -> IO [String]
idsToSend = shownHashesOf (\p -> isSigned (txOf p) && not p.pendingTxOnline && not p.pendingTxConflicted)

-- | The hash of every pending transaction, for exporttx and deletetx
pendingHashes :: String -> IO [String]
pendingHashes = shownHashesOf (const True)

-- | The pending transactions that pass the test, by the hash pendingtxs
-- shows: the nosigHash until a transaction is signed, then its id. The
-- pending transactions are few, since the sync retires them, so they are
-- all read, and those that start with the word typed kept. A row that
-- does not read is left out. A hash goes by its short id or in full
-- (@offeredHash@), as the five commands look a short id up among the
-- pending transactions ('pendingLookup').
shownHashesOf :: (forall n. PendingTx n -> Bool) -> String -> IO [String]
shownHashesOf keep typed = readForCompletion $ \cfg -> do
  held <- shownPending cfg
  let found = [hash | On _ p <- held, keep p, let hash = shownHash (txOf p), typed `isPrefixOf` hexOf hash]
  mapM (offeredHash pendingLookup typed) (fewEnough found)

-- | The pending transactions of every portfolio on the networks hw shows,
-- as pendingtxs lists them. A row that does not read is left out.
shownPending :: Config -> DB IO [On PendingTx]
shownPending cfg = do
  held <- rights . map fromRow <$> pendingRows Nothing Nothing Nothing
  return [p | p <- held, isShown cfg (onNetwork p)]

-- | The transaction a pending transaction holds
txOf :: PendingTx n -> Tx n
txOf = txSignDataTx . pendingTxData

hexOf :: TxHash -> String
hexOf = cs . txHashToHex

{- The transactions to replace -}

-- | The ids of the transactions bumpfee replaces, for its TXID, as it
-- checks them: on a network that replaces transactions, those the
-- portfolio sent and that are still pending, and those of its history
-- that are in the mempool and its own payments. One replaced already is
-- left out, and one marked not replaceable when hw holds its bytes to
-- tell. They are few, since the network confirms or drops them: those of
-- every portfolio, as bumpfee finds the portfolio by the transaction, are
-- all read. One paid between two portfolios is found in both, and offered
-- once. A txid goes by its short id or in full (@offeredHash@), as
-- bumpfee looks a short id up among every transaction of the wallet.
idsToBump :: String -> IO [String]
idsToBump typed = do
  options <- typedOptions
  readForCompletion $ \cfg -> do
    accounts <- accountsTyped cfg EveryPortfolio options
    found <- forM [pool | pool@(On net _) <- poolsOf accounts, net.chain == Bitcoin] $ \(On _ pool) ->
      fromRight [] <$> runExceptT (replaceableOf pool)
    let matching = nub [tid | tid <- concat found, typed `isPrefixOf` hexOf tid]
    mapM (offeredHash walletLookup typed) (fewEnough matching)

-- | The transactions of the pool bumpfee replaces, by their ids
replaceableOf :: forall n. (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) [TxHash]
replaceableOf pool = do
  held <- pendingTxs pool
  let replaced = concatMap (txSignDataReplaces . pendingTxData) held
      sent = [tx | p <- held, p.pendingTxOnline, not p.pendingTxConflicted, let tx = txOf p, isSigned tx, marksReplaceable tx]
      sentIds = [txHash tx | tx <- sent, txHash tx `notElem` replaced]
  inMempool <- mempoolSummaries pool (Just askedFor)
  own <- forM [tid | (tid, summary) <- inMempool, ownTransaction summary, tid `notElem` replaced, tid `notElem` sentIds] $ \tid -> do
    rawM <- lookupRawTx tid :: ExceptT Failure (DB IO) (Maybe (Tx n))
    return [tid | maybe True marksReplaceable rawM]
  return (sentIds <> concat own)

{- The transactions to confirm -}

-- | The transactions report --payment writes a confirmation of, among
-- those that start with the word typed: the transactions of the history
-- of every portfolio, by their ids, as report finds the transaction
-- whichever portfolio is active. A word that is no hexadecimal number
-- starts no txid.
--
-- A transaction that is not in a block yet is offered too, though
-- report refuses it: telling them apart would read each one, and the
-- refusal says what to do.
txidsToConfirm :: String -> IO [String]
txidsToConfirm = txidsOfHistory EveryPortfolio (optionsTyped [])

-- | The transactions of the history of the active portfolio, for the
-- --after of txs, which lists them: on the network and of the type typed,
-- or on every shown network
listedTxids :: String -> IO [String]
listedTxids typed = do
  options <- typedOptions
  txidsOfHistory ActivePortfolioOnly options typed

-- | The transactions of the history of the accounts the options name in
-- the portfolios looked in, by their ids, among those that start with
-- the word typed
txidsOfHistory :: Looked -> Typed -> String -> IO [String]
txidsOfHistory looked options typed
  | not (all isHexDigit typed) = return []
  | otherwise = readForCompletion $ \cfg -> do
      accounts <- accountsTyped cfg looked options
      history <- concat <$> sequence [txidsStarting pool typed askedFor | On _ pool <- poolsOf accounts]
      mapM (offeredHash walletLookup typed) (fewEnough (nub history))

{- The coins -}

-- | The coins free to lock, for lockcoin: those neither a pending
-- transaction nor the user locks, as lockcoin refuses the others. A coin
-- a tag locks is among them: lockcoin holds it for a payment that names
-- the tag. A coin tells its portfolio, so every portfolio counts.
coinsToLock :: String -> IO [String]
coinsToLock = coinsWhere EveryPortfolio ((`elem` [Nothing, Just LockedByTag]) . jsonCoinLock)

-- | The coins the user locked, for unlockcoin, the only ones it frees
coinsToUnlock :: String -> IO [String]
coinsToUnlock = coinsWhere EveryPortfolio ((== Just LockedByUser) . jsonCoinLock)

-- | The coins of the active portfolio that can be spent now, for --coin.
-- Coin control refuses a coin of another portfolio, and a choice none of
-- whose coins can be spent.
coinsToSpend :: String -> IO [String]
coinsToSpend = coinsWhere ActivePortfolioOnly jsonCoinSpendable

-- | Every coin of the active portfolio, for the --after of coins, which
-- lists them, locked or not
listedCoins :: String -> IO [String]
listedCoins = coinsWhere ActivePortfolioOnly (const True)

-- | The coins of the portfolios looked in that start with the word typed
-- and pass the test, as the shell offers them ('offeredCoin'), each once.
-- Among more than 'offeredAtMost' that start with the word in all the
-- accounts looked in, locked or not, none. They are counted before the
-- test: the database gives some of the coins of an account that has
-- more, and counting what passes the test among those would offer a part
-- of the matches as if they were all.
coinsWhere :: Looked -> (forall n. JsonCoin n -> Bool) -> String -> IO [String]
coinsWhere looked keep typed = do
  options <- typedOptions
  readForCompletion $ \cfg -> do
    coins <- walletCoinsStarting cfg looked options typed
    let once = nubBy ((==) `on` fst) [(jsonCoinOutpoint coin, keep coin) | On _ coin <- coins]
    mapM (offeredCoin typed) [outpoint | (outpoint, True) <- fewEnough once]

-- | The coins of the accounts the options name in the portfolios looked
-- in, that start with the word typed, in the form typed ('coinAsTyped'):
-- the hexadecimal digits of the word are matched in the database, which
-- gives one more than 'offeredAtMost' of them at most from each account,
-- and a colon and an index after the digits are matched here, among
-- those. Whether a coin is locked, and whether it can be spent now, are
-- those of the listing. The caller counts the coins of all the accounts
-- against 'offeredAtMost'.
walletCoinsStarting :: Config -> Looked -> Typed -> String -> DB IO [On JsonCoin]
walletCoinsStarting cfg looked options typed = do
  accounts <- accountsTyped cfg looked options
  fmap concat . forM accounts $ \(accId, acc) -> case accountPool acc of
    On net pool -> do
      rows <- coinsStarting accId (takeWhile isHexDigit (take 64 typed)) askedFor
      listed <- fromRight [] <$> runExceptT (spendingOf net >>= \rules -> mapM (toJsonCoin rules pool) rows)
      return [On net coin | coin <- listed, typed `isPrefixOf` coinAsTyped typed (jsonCoinOutpoint coin)]

-- | A coin in the form of the word typed: by the short id typed when the
-- word starts with a short id and a colon, as in a1075db5:, so that the
-- word goes on as it was typed, and as coins lists it in full, TXID:INDEX,
-- otherwise. The commands take a coin either way. Offering the coin in
-- full after a1075db5: would not do: bash keeps the a1075db5: typed and
-- inserts only what follows it ("Haskoin.Wallet.Cli.Parser.Completion").
-- A word that is a part of a txid alone starts the coin in either form,
-- so the full form matches it as well as the short one.
coinAsTyped :: String -> OutPoint -> String
coinAsTyped typed outpoint = case break (== ':') typed of
  (short, ':' : _) | length short == shortIdDigits -> short <> ":" <> show outpoint.index
  _ -> coinText outpoint

-- | Whether the word typed may start a coin: hexadecimal digits, then, if
-- anything, a colon and the digits of an index
startsLikeCoin :: String -> Bool
startsLikeCoin typed = case break (== ':') typed of
  (digits, ':' : index) -> all isHexDigit digits && all isDigit index
  (digits, _) -> all isHexDigit digits

{- What label labels -}

-- | What label labels, for its first argument, among what starts with the
-- word typed: the receiving addresses, since a change address takes no
-- label; the pending transactions, by the hash pendingtxs shows; and the
-- transactions of the history, by their ids. An address and a transaction
-- tell their portfolio, so every portfolio counts. Among more than
-- 'offeredAtMost' of them all, none. A path is not offered, as for show:
-- it is short to type.
--
-- The words portfolio and wallet, which a description comes after, are
-- offered before these, however many the others are: they are two, and a
-- Tab on an empty word then shows them even in a large wallet.
--
-- After --contact, only the contacts are offered (@contactsOr@).
labelTargets :: String -> IO [String]
labelTargets typed =
  contactsOr ((describedWords <>) <$> addressesAndTxs [AddrExternal] typed) typed
  where
    describedWords = filter (typed `isPrefixOf`) ["portfolio", "wallet"]

-- | What the first argument of label, tag or untag may be, given what is
-- offered without --contact. After it, the command works on a contact and
-- nothing else, so only the contacts are offered.
contactsOr :: IO [String] -> String -> IO [String]
contactsOr others typed = do
  options <- typedOptions
  if options.typedContact then contactAddresses typed else others

-- | What untag takes tags off, for its first argument, among what starts
-- with the word typed: what label labels, with the change addresses,
-- which take tags too. After --contact, only the contacts are offered
-- (@contactsOr@).
untagTargets :: String -> IO [String]
untagTargets typed = contactsOr (addressesAndTxs [AddrExternal, AddrInternal] typed) typed

-- | What the first argument of tag may be, among what starts with the
-- word typed: what tag tags ('untagTargets'), and the tags of the
-- database, since the word is a tag when --color colours it. Among more
-- than 'offeredAtMost' of them all, none. After --contact, the word is
-- never a tag, and only the contacts are offered (@contactsOr@).
tagTargets :: String -> IO [String]
tagTargets typed = contactsOr targetsAndTags typed
  where
    targetsAndTags = do
      targets <- untagTargets typed
      tags <- tagNames typed
      return (fewEnough (targets <> tags))

-- | The tags of the database that start with the word typed, for every
-- option and argument that takes a tag. The word is matched in small
-- letters, as a tag is kept: a tag typed with a capital completes too.
-- Among more than 'offeredAtMost', none. The tags are of the whole
-- database, so the active portfolio and the options typed change
-- nothing.
tagNames :: String -> IO [String]
tagNames typed = readForCompletion $ \_ ->
  fewEnough . map cs <$> tagsStarting (Text.toLower (cs typed)) askedFor

-- | The addresses of the chains given and the transactions of the
-- wallet, among what starts with the word typed, as 'labelTargets' says,
-- and the contacts of the address book: label, tag and untag work on a
-- contact as on an address of the wallet
addressesAndTxs :: [AddrType] -> String -> IO [String]
addressesAndTxs chains typed = do
  options <- typedOptions
  readForCompletion $ \cfg -> offeredTargets typed =<< addressAndTxTargets cfg options chains typed

-- | The addresses of the chains given, of the accounts the options typed
-- name in every portfolio, the contacts of the address book on the
-- networks they name, and the transactions of those networks, pending or
-- in the history, that start with the word typed: what label, tag, untag
-- and show offer. --network and --type narrow them as they narrow the
-- values of the other commands; a transaction or a contact has a network
-- and no type.
addressAndTxTargets :: Config -> Typed -> [AddrType] -> String -> DB IO [Target]
addressAndTxTargets cfg options chains typed = do
  accounts <- accountsTyped cfg EveryPortfolio options
  addresses <- concat <$> sequence [addressesStarting accId chain (addressStart typed) askedFor | (accId, _) <- accounts, chain <- chains]
  contacts <- bookAddressesStarting cfg options typed
  held <- shownPending cfg
  let pending =
        [ hash
        | held'@(On _ p) <- held,
          maybe True (== onNetwork held') options.typedNetwork,
          let hash = shownHash (txOf p),
          typed `isPrefixOf` hexOf hash
        ]
  -- A word that is no hexadecimal number starts no txid
  history <-
    if all isHexDigit typed
      then concat <$> sequence [txidsStarting pool typed askedFor | On _ pool <- poolsOf accounts]
      else return []
  return (map TargetAddress (offeredAddresses typed (addresses <> contacts)) <> map TargetTx (pending <> history))

{- What show shows -}

-- | What show shows of the wallet, among what starts with the word typed:
-- the addresses of both chains, the contacts of the address book, the
-- pending transactions, by the hash
-- pendingtxs shows, the transactions of the history, by their ids, and the
-- coins, as coins lists them. Every portfolio counts, since an address, a
-- transaction and a coin tell where they are, and --network and --type
-- narrow them (@addressAndTxTargets@). Among more than 'offeredAtMost' of
-- them all, none. A path is not offered: it is short to type, as receive
-- shows it. The files show takes are offered beside these by the parser
-- of show, which knows what show reads as a file.
shownTargets :: String -> IO [String]
shownTargets typed = do
  options <- typedOptions
  readForCompletion $ \cfg -> do
    targets <- addressAndTxTargets cfg options [AddrExternal, AddrInternal] typed
    -- A word that is no hexadecimal number, or one with a colon and an
    -- index, starts no coin
    coins <-
      if startsLikeCoin typed
        then walletCoinsStarting cfg EveryPortfolio options typed
        else return []
    offeredTargets typed (targets <> [TargetCoin (jsonCoinOutpoint coin) | On _ coin <- coins])

-- | What label and show are offered, before it is written as the shell
-- offers it: an address, written already ('offeredAddresses'), a
-- transaction, pending or on the chain, by its hash, or a coin
data Target
  = TargetAddress String
  | TargetTx TxHash
  | TargetCoin OutPoint
  deriving (Eq)

-- | The targets found for the word typed, each once, as the shell offers
-- them: none among more than 'offeredAtMost'. A transaction found both
-- pending and on the chain, by its txid, counts once. label and show look
-- a short id up among every transaction of the wallet ('walletLookup').
offeredTargets :: String -> [Target] -> DB IO [String]
offeredTargets typed found = forM (fewEnough (nub found)) $ \case
  TargetAddress addr -> return addr
  TargetTx hash -> offeredHash walletLookup typed hash
  TargetCoin outpoint -> offeredCoin typed outpoint

{- Hashes by their short ids -}

-- | A hash as the shell offers it for the word typed: by its short id
-- while the word is no longer than a short id ('leavesFormToShell'), and
-- in full once it is longer.
--
-- The short id is easier to read in the list the shell shows: 8 digits
-- in place of 64, and every command takes it. Past 8 digits, the word
-- typed starts the full hash only, so the full hash is the one way to go
-- on. That is also the way to the full hash, for whoever wants it: type
-- one digit more than the short id.
--
-- A hash goes in full, too, when the command would refuse its short id:
-- when the short id names another hash as well, which the command takes
-- for a clash ('pickHash'). Both then go in full, and the shell completes
-- them up to where they differ. The short id is looked up as the command
-- looks it up, by the same lookup, so that a short id offered always
-- names that one hash for the command. Looking among the values found
-- alone would not do. The command looks further: in every portfolio, on
-- the hidden networks, and among what the shell leaves out, such as a
-- transaction signed already for signtx. The lookup runs for each value
-- offered, so 'offeredAtMost' times at most.
offeredHash :: ShortIdLookup -> String -> TxHash -> DB IO String
offeredHash lookupShortId typed hash
  | leavesFormToShell typed = do
      found <- lookupShortId short
      -- The message of the refusal plays no part, only whether the
      -- command picks this hash for the short id
      return $
        if pickHash "" walletTxsNamed short found == Right hash
          then shortHashText hash
          else hexOf hash
  | otherwise = return (hexOf hash)
  where
    short = shortIdOf hash

-- | A coin as the shell offers it for the word typed. A word that leaves
-- the form to the shell ('leavesFormToShell') gets the coin by the short
-- id of its txid, a1075db5:1, as @offeredHash@ gives a hash. The short id
-- is looked up as lockcoin, unlockcoin, --coin and show look it up: among
-- every coin of the wallet, at the index of the coin ('coinsWith',
-- 'pickCoin'). Two coins clash only when they share the short id and the
-- index, so the coins of one transaction never do. Any other word gets
-- the coin in the form typed ('coinAsTyped'). A short id typed with its
-- colon gets the coin by that short id even when it names two coins.
-- Nothing else goes on from the word, and the command names both in full.
offeredCoin :: String -> OutPoint -> DB IO String
offeredCoin typed outpoint
  | leavesFormToShell typed = do
      found <- coinsWith short outpoint.index
      return $
        if pickCoin "" short outpoint.index found == Right outpoint
          then shortCoinText outpoint
          else coinText outpoint
  | otherwise = return (coinAsTyped typed outpoint)
  where
    short = shortIdOf outpoint.hash

-- | Whether the word typed leaves the form of a hash to the shell: a word
-- of no more digits than a short id, and no colon. A longer word starts
-- the full hash alone, and a coin typed up to its colon has its form
-- already ('coinAsTyped').
leavesFormToShell :: String -> Bool
leavesFormToShell typed = length typed <= shortIdDigits && ':' `notElem` typed

-- | How a command finds the hashes a short id may name, among which it
-- picks the one ('pickHash')
type ShortIdLookup = ShortId -> DB IO [TxHash]

-- | The lookup of signtx, signsweep, broadcast, exporttx and deletetx:
-- among the hashes of every pending transaction ('pendingHashesWith'). A
-- lookup that fails finds nothing, and the hash goes in full.
pendingLookup :: ShortIdLookup
pendingLookup short = fromRight [] <$> runExceptT (pendingHashesWith short)

-- | The lookup of label, show and bumpfee: among every transaction of the
-- wallet, pending or on the chain ('walletHashesWith'). A lookup that
-- fails finds nothing, and the hash goes in full.
walletLookup :: ShortIdLookup
walletLookup short = fromRight [] <$> runExceptT (walletHashesWith short)

{- The addresses -}

-- | Every address of the wallet, for signmsg, which signs with the key of
-- any of them, and finds its portfolio by the address
walletAddresses :: String -> IO [String]
walletAddresses = addressesOf EveryPortfolio [AddrExternal, AddrInternal]

-- | Every address of the active portfolio, for --change-back, which
-- refuses an address of another portfolio
activeAddresses :: String -> IO [String]
activeAddresses = addressesOf ActivePortfolioOnly [AddrExternal, AddrInternal]

-- | The addresses of the chains given, of the accounts the options name
-- in the portfolios looked in, each once, that start with the word typed:
-- the database gives one more than 'offeredAtMost' of them at most from
-- each chain of each account
addressesOf :: Looked -> [AddrType] -> String -> IO [String]
addressesOf looked chains typed = do
  options <- typedOptions
  readForCompletion $ \cfg -> do
    accounts <- accountsTyped cfg looked options
    found <- concat <$> sequence [addressesStarting accId chain (addressStart typed) askedFor | (accId, _) <- accounts, chain <- chains]
    return $ fewEnough (nub (offeredAddresses typed found))

-- | The addresses of the active portfolio that hold coins that can be
-- spent now, for --spend-from, among the addresses that hold coins and
-- start with the word typed. Coin control refuses addresses of another
-- portfolio, and addresses that hold none. Among more than
-- 'offeredAtMost' addresses with coins in all the accounts, none: they
-- are counted before the coins that can be spent now, as for the coins
-- (@coinsWhere@).
addressesToSpendFrom :: String -> IO [String]
addressesToSpendFrom typed = do
  options <- typedOptions
  readForCompletion $ \cfg -> do
    accounts <- accountsTyped cfg ActivePortfolioOnly options
    candidates <- forM accounts $ \(accId, acc) -> (\addrs -> (accId, acc, addrs)) <$> coinAddressesStarting accId (addressStart typed) askedFor
    if length (concat [addrs | (_, _, addrs) <- candidates]) > offeredAtMost
      then return []
      else do
        found <- forM candidates $ \(accId, acc, addrs) -> do
          totals <- fromRight Map.empty <$> withAnyNetwork (accountNetwork acc) (\net -> runExceptT (coinTotalsAtAddresses net accId addrs))
          return (Map.keys (Map.filter ((> 0) . coinsSpendable) totals))
        return $ fewEnough (nub (offeredAddresses typed (concat found)))

-- | The addresses of the active portfolio that hold coins, for the
-- --after of balances, which lists those alone
addressesWithCoins :: String -> IO [String]
addressesWithCoins typed = do
  options <- typedOptions
  readForCompletion $ \cfg -> do
    accounts <- accountsTyped cfg ActivePortfolioOnly options
    found <- forM accounts $ \(accId, _) -> coinAddressesStarting accId (addressStart typed) askedFor
    return $ fewEnough (nub (offeredAddresses typed (concat found)))

{- The address book -}

-- | The addresses of the contacts of the address book that start with
-- the word typed, on the networks hw shows, or on the one --network
-- names: the database gives one more than 'offeredAtMost' of them at
-- most from each network
bookAddressesStarting :: Config -> Typed -> String -> DB IO [Text]
bookAddressesStarting cfg options typed =
  concat <$> forM (bookNetworks cfg options) (\net -> contactsStarting net (addressStart typed) askedFor)

-- | The networks the contacts are offered from: those hw shows, or the
-- one --network names among them
bookNetworks :: Config -> Typed -> [AnyNetwork]
bookNetworks cfg options = [net | net <- portfolioNetworks, isShown cfg net, maybe True (== net) options.typedNetwork]

-- | The contacts of the address book, for deletecontact, for label, tag
-- and untag with --contact, and for the --after of contacts, among those
-- whose address starts with the word typed
contactAddresses :: String -> IO [String]
contactAddresses typed = do
  options <- typedOptions
  readForCompletion $ \cfg -> do
    found <- bookAddressesStarting cfg options typed
    return $ fewEnough (nub (offeredAddresses typed found))

-- | How a command writes a recipient, which tells how a contact is
-- offered for it
data RecipientForm
  = -- | ADDRESS:AMOUNT, as preparetx and send take it. The contact is
    -- offered with the colon after it, ready for the amount.
    WithAmount
  | -- | ADDRESS, as preparesendall and sendall take the recipient of
    -- what remains. The contact is offered alone.
    AddressAlone
  deriving (Eq, Show)

-- | The contacts of the address book, for a recipient of a payment.
--
-- A word that starts the address of contacts is offered those
-- addresses, as every other address is completed.
--
-- A word that starts no address of the address book, but starts the
-- label of exactly one contact, is offered the address of that contact:
-- Ali and a Tab then write the address of Alice. This is how a user
-- pays a contact without copying its address. Capital and small letters
-- are alike there. Only bash writes the address in place of the name:
-- zsh and fish drop a value that does not start with the word typed.
--
-- A name that several contacts start with is offered nothing. bash would
-- put what their addresses have in common in place of the name, bc1q for
-- instance, and the name would be lost. The user types more of it.
--
-- The addresses and the labels are both looked up at each Tab. A word
-- that starts the address of a contact and the label of another contact
-- is offered nothing too: the user meant the label perhaps, as p for
-- Paul, and bash would write the address of the first contact in the
-- place of that name, where the user would not see it. The label of a
-- contact whose address starts with the word as well is no such clash:
-- the addresses are offered.
--
-- A recipient already at its amount, after the colon, is offered
-- nothing: an amount is the user's to type.
recipientContacts :: RecipientForm -> String -> IO [String]
recipientContacts form typed
  | atAmount = return []
  | otherwise = do
      options <- typedOptions
      readForCompletion $ \cfg -> do
        byAddress <- bookAddressesStarting cfg options typed
        named <- concat <$> forM (bookNetworks cfg options) (\net -> contactsLabelled net (cs typed))
        -- The contacts the word names by their label alone
        let byLabelAlone = filter (`notElem` byAddress) (nub named)
            found = case (byAddress, byLabelAlone) of
              ([], [only]) -> [only]
              (_, []) -> byAddress
              _ -> []
        return [address <> suffix | address <- fewEnough (nub (offeredAddresses typed found))]
  where
    suffix = case form of
      WithAmount -> ":"
      AddressAlone -> ""
    -- A colon after the address: the one of the prefix of a Bitcoin Cash
    -- address is part of the address
    atAmount = ':' `elem` maybe typed (\prefix -> drop (length prefix + 1) typed) (cashAddrPrefixOf typed)

-- | The start of an address the word typed gives, as the stored addresses
-- are matched on it ('addressesStarting'): after the prefix of a Bitcoin
-- Cash address, such as bitcoincash:, when the word starts with one,
-- since an address is matched after its prefix
addressStart :: String -> Text
addressStart typed = case cashAddrPrefixOf typed of
  Just prefix -> cs (drop (length prefix + 1) typed)
  Nothing -> cs typed

-- | The addresses found for the word typed, as the shell offers them, in
-- the form typed. A Bitcoin Cash address goes without its prefix, unless
-- the word starts with it: then it goes whole, and only an address with
-- that prefix is offered. hw finds the address written either way. bash
-- keeps the bitcoincash: of a word it broke at the colon, and inserts only
-- what follows ("Haskoin.Wallet.Cli.Parser.Completion").
offeredAddresses :: String -> [Text] -> [String]
offeredAddresses typed found = case cashAddrPrefixOf typed of
  Just _ -> [cs addr | addr <- found, cs typed `Text.isPrefixOf` addr]
  Nothing -> [cs (snd (Text.breakOnEnd ":" addr)) | addr <- found]

-- | The prefix of a Bitcoin Cash address the word typed starts with, before
-- its colon: bitcoincash, bchtest or bchreg
cashAddrPrefixOf :: String -> Maybe String
cashAddrPrefixOf typed = case break (== ':') typed of
  (prefix, ':' : _) | prefix `elem` prefixes -> Just prefix
  _ -> Nothing
  where
    prefixes = [cs prefix | net <- allNets, Just prefix <- [net.cashAddrPrefix]]

{- Reading the database -}

-- | Run a read of the wallet database for the shell, or give nothing. The
-- database is the one hw works on, ~\/.hw\/portfolios.sqlite. The read is
-- given the configuration, which says which networks hw shows. It gives
-- nothing when there is no database, when the database is of another
-- format version than this hw's, and on any failure.
readForCompletion :: (Config -> DB IO [a]) -> IO [a]
readForCompletion action = handleAny (const (return [])) $ do
  -- The directory of hw, without creating it
  dir <- D.getAppUserDataDirectory "hw"
  configM <- configAsItIs dir
  case configM of
    Nothing -> return []
    Just cfg -> do
      let file = databaseFile cfg
      exists <- D.doesFileExist file
      if exists then runDBReadOnly readOnlyBusyTimeout file (readCurrent cfg) else return []
  where
    -- A database of another version is refused by every command. Its
    -- tables may differ.
    readCurrent cfg = do
      stored <- storedVersion
      if stored == AtVersion latestDatabaseVersion then action cfg else return []

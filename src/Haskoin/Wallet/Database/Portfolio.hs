{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The wallets and their portfolios.
--
-- A wallet is the master key of one mnemonic. A portfolio holds every
-- account of a wallet at one account index, on every network and of
-- every kind. The commands work in the active portfolio, which the
-- database keeps, and never name an account: a command is told the
-- network and the type of address it works on, and the rest follows. The
-- user of one mnemonic works in portfolio 0 of wallet 0, which became
-- active as it was created.
--
-- Wallets and portfolios have no names of their own. Each is named by its
-- index, wallet0 and portfolio0, which the user cannot change, and each
-- has a description the user can ('setWalletDescription',
-- 'setPortfolioDescription'). A name the user picks would have to be
-- unique and typed on every command. An index is short, has a natural
-- default, and says where the portfolio is: portfolio 2 is the accounts
-- at the index 2' of their paths, in any wallet software.
--
-- A new wallet or portfolio takes the lowest free index ('lowestFree'). So
-- deleting wallet0 leaves wallet1 as it is, and the next wallet made is
-- wallet0 again.
--
-- This module holds the rows of the two tables, the active portfolio
-- ('switchTo'), where a command works, in the active portfolio or in the
-- one a program names ('workplace'), and how
-- the answers name a portfolio, a network of it, and an account of it (the
-- types t'PortfolioRef', t'Place' and t'AccountRef'), and the wallets of a
-- database with their portfolios as the views that list wallets show them
-- (the type t'WalletShown'). The accounts themselves are in
-- "Haskoin.Wallet.Database.Account".
module Haskoin.Wallet.Database.Portfolio where

import Conduit (MonadUnliftIO)
import Control.Monad (unless, when)
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Reader (MonadTrans (lift))
import Data.Bytewise.Json (FromJSON (..), Object, Pair, Parser, ToJSON (..), object, withObject, (.:), (.=))
import Data.Foldable (find)
import Data.Kind (Type)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import qualified Database.Persist as P
import Haskoin
import Haskoin.Wallet.Config (InPortfolio (..))
import Haskoin.Wallet.Database
import Haskoin.Wallet.Failure (Failure, failBecause, failWith, failureBecause, failureSaying)
import qualified Haskoin.Wallet.Failure as Reason (Reason (..))
import Haskoin.Wallet.Keys (AccountKind, accountDeriv, indexFits, kindName)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), networkNamed)
import Haskoin.Wallet.Util (jsonTime, liftMaybe)
import Numeric.Natural (Natural)

{- Names -}

-- | The name of a wallet, from its index: wallet0, wallet1 and so on
walletName :: Natural -> Text
walletName index = "wallet" <> cs (show index)

-- | The name of a portfolio, from its index: portfolio0, portfolio1 and
-- so on
portfolioName :: Natural -> Text
portfolioName index = "portfolio" <> cs (show index)

-- | The lowest number from 0 that is not among those taken: the index of
-- a new wallet, or of a new portfolio of a wallet. A wallet or a
-- portfolio that was deleted leaves its index free, and the next one made
-- takes it.
lowestFree :: [Natural] -> Natural
lowestFree taken = go 0
  where
    go index
      | index `elem` taken = go (index + 1)
      | otherwise = index

{- How the answers name a place -}

-- | A portfolio as the answers name it: by the index of its wallet and its
-- own. The rows of the database are named by their keys, which mean
-- nothing to the user and differ from one computer to the next.
data PortfolioRef = PortfolioRef
  { refWallet :: !Natural,
    refPortfolio :: !Natural
  }
  deriving (Eq, Ord, Show)

-- | A portfolio on a network, as the answers name it: where coins and
-- transactions are
data Place = Place
  { placePortfolio :: !PortfolioRef,
    placeNetwork :: !AnyNetwork
  }
  deriving (Eq, Show)

-- | A value of a portfolio that is typed by its network, such as the
-- summary of a transaction (@f@ is the type without its network): the
-- portfolio and the value. With its network, as an @On (Placed f)@, it is
-- a value at a t'Place': what a listing over several portfolios and
-- networks holds, with the network named once ('placedAt').
data Placed (f :: Net -> Type) (n :: Net) = Placed
  { placedPortfolio :: !PortfolioRef,
    placedValue :: !(f n)
  }

deriving instance (Eq (f n)) => Eq (Placed f n)

deriving instance (Show (f n)) => Show (Placed f n)

-- | The portfolio and the network of a value
placedAt :: On (Placed f) -> Place
placedAt (On net placed) = Place placed.placedPortfolio (AnyNetwork net)

-- | An account of a portfolio, as the answers name it: by the portfolio,
-- the network and the kind. Its path follows from the three
-- ('accountRefPath').
data AccountRef = AccountRef
  { accountRefPlace :: !Place,
    accountRefKind :: !AccountKind
  }
  deriving (Eq, Show)

-- | Whether a view names the wallet of each portfolio. A database of one
-- wallet has no other to tell it from, so its name would only take room:
-- "portfolio0" says it all, and the user of one mnemonic never reads
-- "wallet0". A database of several wallets names every one of them,
-- wallet0 too, as in "portfolio1 of wallet0".
--
-- Every view follows the same rule: the field and the title that name a
-- portfolio, a portfolio after a path, and the status line of a sync
-- ('portfolioRefName').
--
-- The rule that came first left wallet0 out in every database, and
-- named the other wallets. It read wrong as soon as another wallet was
-- in sight. In a view of portfolio0 of wallet1, "portfolio1" was meant as
-- that of wallet0, and read as that of wallet1.
--
-- The naming follows from the wallets of the database ('walletNaming'),
-- not from those an answer shows. With two wallets of which one alone
-- shows, its name still tells which.
data WalletNaming = WithWallets | WithoutWallets
  deriving (Eq, Show)

-- | How the views name the wallets, from how many wallets the database
-- has
walletNamingOf :: Int -> WalletNaming
walletNamingOf count
  | count > 1 = WithWallets
  | otherwise = WithoutWallets

-- | A portfolio as a view names it: "portfolio0", or "portfolio0 of
-- wallet1" where the views name the wallets ('WalletNaming'). A sentence
-- names both always ('portfolioText').
portfolioRefName :: WalletNaming -> PortfolioRef -> Text
portfolioRefName naming ref = case naming of
  WithWallets -> name <> " of " <> walletName (refWallet ref)
  WithoutWallets -> name
  where
    name = portfolioName (refPortfolio ref)

-- | The network of an account an answer names
accountRefNetwork :: AccountRef -> AnyNetwork
accountRefNetwork = placeNetwork . accountRefPlace

-- | The path of an account an answer names, m\/purpose'\/coin'\/index': the
-- purpose of its kind, the coin type of its network, and the index of
-- its portfolio
accountRefPath :: AccountRef -> HardPath
accountRefPath ref =
  accountDeriv (accountRefKind ref) (accountRefNetwork ref) (refPortfolio (placePortfolio (accountRefPlace ref)))

-- In JSON, a place is written flat among the keys of what it places: the
-- indexes of the wallet and of the portfolio, then the network, then the
-- type and the path of the account.

-- | The keys of a portfolio in the JSON of an answer: the indexes of its
-- wallet and of the portfolio
portfolioRefPairs :: PortfolioRef -> [Pair]
portfolioRefPairs ref = ["wallet" .= refWallet ref, "portfolio" .= refPortfolio ref]

-- | A portfolio back from the keys 'portfolioRefPairs' writes
parsePortfolioRef :: Object -> Parser PortfolioRef
parsePortfolioRef o = PortfolioRef <$> o .: "wallet" <*> o .: "portfolio"

-- | The keys of a place in the JSON of an answer: those of its portfolio,
-- and the name of its network
placePairs :: Place -> [Pair]
placePairs place = portfolioRefPairs (placePortfolio place) <> ["network" .= (placeNetwork place).name]

-- | A place back from the keys 'placePairs' writes. A network hw does not
-- know is refused.
parsePlace :: Object -> Parser Place
parsePlace o = do
  name <- o .: "network"
  net <- maybe (fail ("Unknown network " <> name)) return (networkNamed name)
  (`Place` net) <$> parsePortfolioRef o

-- | The keys of an account in the JSON of an answer: those of its place,
-- the type of its addresses and its derivation path, which a script reads
-- without working it out
accountRefPairs :: AccountRef -> [Pair]
accountRefPairs ref =
  placePairs (accountRefPlace ref)
    <> [ "type" .= kindName (accountRefKind ref),
         "derivation" .= pathToStr (accountRefPath ref)
       ]

-- | An account back from the keys 'accountRefPairs' writes. The path is
-- not read: it follows from the place and the type.
parseAccountRef :: Object -> Parser AccountRef
parseAccountRef o = AccountRef <$> parsePlace o <*> o .: "type"

instance ToJSON PortfolioRef where
  toJSON = object . portfolioRefPairs

instance FromJSON PortfolioRef where
  parseJSON = withObject "portfolio" parsePortfolioRef

instance ToJSON Place where
  toJSON = object . placePairs

instance FromJSON Place where
  parseJSON = withObject "portfolio on a network" parsePlace

instance ToJSON AccountRef where
  toJSON = object . accountRefPairs

instance FromJSON AccountRef where
  parseJSON = withObject "account" parseAccountRef

{- Wallets -}

-- | The index of a wallet
walletIndex :: DBWallet -> Natural
walletIndex = fromIntegral . dBWalletIndex

-- | The fingerprint of the master key of a wallet. Every wallet has one:
-- hw creates a wallet from its seed, or from a file of the wallet, which
-- names it. No two wallets have the same.
walletFingerprint :: DBWallet -> Fingerprint
walletFingerprint wallet =
  either (const (error "Invalid fingerprint in database")) id $
    textToFingerprint (dBWalletFingerprint wallet)

-- | Every wallet, in the order of their indexes
getWallets :: (MonadUnliftIO m) => DB m [(DBWalletId, DBWallet)]
getWallets = map entityPair <$> P.selectList [] [P.Asc DBWalletIndex]

-- | How the views name the wallets now, from the wallets of the database
-- ('WalletNaming')
walletNaming :: (MonadUnliftIO m) => DB m WalletNaming
walletNaming = walletNamingOf . length <$> getWallets

-- | A row with its key
entityPair :: P.Entity a -> (P.Key a, a)
entityPair e = (P.entityKey e, P.entityVal e)

-- | The wallet of an index, if there is one. An index of 2^31 or more
-- has none ('indexFits'): the database keeps an index as a number of 64
-- bits, and a larger one would wrap around to the index of another
-- wallet.
walletAt :: (MonadUnliftIO m) => Natural -> DB m (Maybe (DBWalletId, DBWallet))
walletAt index
  | not (indexFits index) = return Nothing
  | otherwise = fmap entityPair <$> P.getBy (UniqueWalletIndex (fromIntegral index))

-- | The wallet of a key
getWalletById :: (MonadUnliftIO m) => DBWalletId -> ExceptT Failure (DB m) DBWallet
getWalletById walletId = liftMaybe "Invalid wallet" =<< lift (P.get walletId)

-- | The wallet whose master key has the fingerprint, if there is one.
-- This is how hw finds the wallet of a seed, and of a file of a wallet.
walletWithFingerprint :: (MonadUnliftIO m) => Fingerprint -> DB m (Maybe (DBWalletId, DBWallet))
walletWithFingerprint fingerprint =
  fmap entityPair <$> P.getBy (UniqueWalletFingerprint (fingerprintToText fingerprint))

-- | A new wallet, at the lowest free index, with the fingerprint of its
-- master key, and no description. The caller has looked for a wallet of
-- the fingerprint first ('walletWithFingerprint'): the database refuses a
-- second one.
insertWallet :: (MonadUnliftIO m) => Fingerprint -> DB m (DBWalletId, DBWallet)
insertWallet fingerprint = do
  taken <- map (walletIndex . snd) <$> getWallets
  time <- liftIO getCurrentTime
  let wallet =
        DBWallet
          { dBWalletIndex = fromIntegral (lowestFree taken),
            dBWalletFingerprint = fingerprintToText fingerprint,
            dBWalletDescription = "",
            dBWalletCreated = time
          }
  walletId <- P.insert wallet
  return (walletId, wallet)

-- | Set the description of a wallet, in place of the one it had. An
-- empty one removes it. The text is kept as it is given: the rule of a
-- description is for one typed on the command line
-- ('Haskoin.Wallet.Util.checkTypedText'), and the file of another wallet
-- may hold one that breaks it.
setWalletDescription :: (MonadUnliftIO m) => DBWalletId -> Text -> DB m ()
setWalletDescription walletId description =
  P.update walletId [DBWalletDescription P.=. description]

{- Portfolios -}

-- | The index of a portfolio, which is the account index of its accounts
portfolioIndex :: DBPortfolio -> Natural
portfolioIndex = fromIntegral . dBPortfolioIndex

-- | The portfolios of a wallet, in the order of their indexes
getPortfolios :: (MonadUnliftIO m) => DBWalletId -> DB m [(DBPortfolioId, DBPortfolio)]
getPortfolios walletId = map entityPair <$> P.selectList [DBPortfolioWallet P.==. walletId] [P.Asc DBPortfolioIndex]

-- | The portfolio of a wallet at an index, if the wallet has it. An index
-- of 2^31 or more has none ('indexFits'): it is no account index, and as
-- a number of the database it would wrap around to the index of another
-- portfolio.
portfolioAt :: (MonadUnliftIO m) => DBWalletId -> Natural -> DB m (Maybe (DBPortfolioId, DBPortfolio))
portfolioAt walletId index
  | not (indexFits index) = return Nothing
  | otherwise = fmap entityPair <$> P.getBy (UniquePortfolio walletId (fromIntegral index))

-- | A new portfolio of a wallet at an index, which must be free and below
-- 2^31 ('indexFits'), with a description. It becomes the active portfolio
-- when the database has none ('activateIfNone'), as the first portfolio
-- of a database does, here where every portfolio row is written.
insertPortfolio :: (MonadUnliftIO m) => DBWalletId -> Natural -> Text -> ExceptT Failure (DB m) (DBPortfolioId, DBPortfolio)
insertPortfolio walletId index description = do
  unless (indexFits index) $ failWith (cs (portfolioName index) <> " cannot be: the index of a portfolio is below 2147483648, which is 2^31")
  taken <- lift $ portfolioAt walletId index
  when (isJust taken) $ failWith ("The wallet has " <> cs (portfolioName index) <> " already")
  time <- liftIO getCurrentTime
  let portfolio =
        DBPortfolio
          { dBPortfolioWallet = walletId,
            dBPortfolioIndex = fromIntegral index,
            dBPortfolioDescription = description,
            dBPortfolioCreated = time
          }
  key <- lift $ P.insert portfolio
  _ <- lift $ activateIfNone key
  return (key, portfolio)

-- | Set the description of a portfolio, in place of the one it had. An
-- empty one removes it. The text is kept as it is given, as
-- 'setWalletDescription' keeps it.
setPortfolioDescription :: (MonadUnliftIO m) => DBPortfolioId -> Text -> DB m ()
setPortfolioDescription key description =
  P.update key [DBPortfolioDescription P.=. description]

{- A portfolio with its wallet -}

-- | A portfolio as the commands hold it: its row and the row of its
-- wallet, each with its key. The wallet says the index that names it and
-- the fingerprint of its seed, which the accounts of the portfolio no
-- longer keep themselves.
data Portfolio = Portfolio
  { portfolioId :: !DBPortfolioId,
    portfolioRow :: !DBPortfolio,
    portfolioWalletId :: !DBWalletId,
    portfolioWallet :: !DBWallet
  }
  deriving (Eq, Show)

-- | How the answers name the portfolio
portfolioRef :: Portfolio -> PortfolioRef
portfolioRef portfolio = PortfolioRef (walletIndex portfolio.portfolioWallet) (portfolioIndex portfolio.portfolioRow)

-- | The fingerprint of the seed of the portfolio, that of its wallet
portfolioFingerprint :: Portfolio -> Fingerprint
portfolioFingerprint = walletFingerprint . (.portfolioWallet)

-- | What the portfolio holds on a network
portfolioPool :: Portfolio -> Network n -> Pool n
portfolioPool portfolio = Pool portfolio.portfolioId

-- | How the answers name what the portfolio holds on a network
portfolioPlace :: Portfolio -> AnyNetwork -> Place
portfolioPlace portfolio = Place (portfolioRef portfolio)

-- | The portfolio of a key, with its wallet
getPortfolio :: (MonadUnliftIO m) => DBPortfolioId -> ExceptT Failure (DB m) Portfolio
getPortfolio portfolioKey = do
  row <- liftMaybe "Invalid portfolio" =<< lift (P.get portfolioKey)
  wallet <- getWalletById (dBPortfolioWallet row)
  return (Portfolio portfolioKey row (dBPortfolioWallet row) wallet)

-- | Every portfolio, with its wallet, in the order of the wallets and of
-- the portfolios of each
getAllPortfolios :: (MonadUnliftIO m) => DB m [Portfolio]
getAllPortfolios = do
  wallets <- getWallets
  concat <$> mapM walletPortfolios wallets

-- | The portfolios of a wallet, each with the wallet, in the order of
-- their indexes
walletPortfolios :: (MonadUnliftIO m) => (DBWalletId, DBWallet) -> DB m [Portfolio]
walletPortfolios (walletId, wallet) =
  map (\(key, row) -> Portfolio key row walletId wallet) <$> getPortfolios walletId

-- | How the answers name the place of a pool
poolPlace :: (MonadUnliftIO m, HwNetwork n) => Pool n -> ExceptT Failure (DB m) Place
poolPlace pool = (`portfolioPlace` AnyNetwork pool.poolNetwork) <$> getPortfolio pool.poolPortfolio

{- The active portfolio -}

-- The commands work in one portfolio, the active one, which no option
-- names. The command switch makes another one active, and nothing else
-- does, but the creation of the first portfolio of a database, which
-- becomes active as it is created ('activateIfNone'). The choice is kept
-- in the database, in the one row of its table: a fact the user decides,
-- which the next command finds as the last one left it.
--
-- Options and keys of the configuration file with defaults did this job
-- before, --wallet and --portfolio on most commands, and the keys
-- default-wallet and default-portfolio. They were turned down for a state
-- that is easy to keep track of: one portfolio at a time, which
-- portfolios marks, rather than a default and options that override it
-- on each command. A command line names a portfolio only where it names
-- its target, and never takes it from the state: switch, deletewallet
-- and deleteportfolio. importwallet and show of a file of a wallet name
-- one portfolio of the file. exportwallet writes every portfolio of every
-- wallet, whichever one is active. Its --wallet and --portfolio narrow
-- what it writes.

-- | The key of the one row of the table of the active portfolio
activeSlot :: P.Key DBActivePortfolio
activeSlot = DBActivePortfolioKey 0

-- | The key of the active portfolio, if the database has one. A database
-- without any portfolio has none.
activePortfolioId :: (MonadUnliftIO m) => DB m (Maybe DBPortfolioId)
activePortfolioId = fmap dBActivePortfolioPortfolio <$> P.get activeSlot

-- | The active portfolio, with its wallet, if the database has one
activePortfolio :: (MonadUnliftIO m) => ExceptT Failure (DB m) (Maybe Portfolio)
activePortfolio = mapM getPortfolio =<< lift activePortfolioId

-- | The active portfolio, the one a command works in. A database without
-- any portfolio has none, and the command is refused ('noWallets').
requireActivePortfolio :: (MonadUnliftIO m) => ExceptT Failure (DB m) Portfolio
requireActivePortfolio = liftMaybe (failureSaying noWallets) =<< activePortfolio

-- | How the answers name the active portfolio, if the database has one
activePortfolioRef :: (MonadUnliftIO m) => ExceptT Failure (DB m) (Maybe PortfolioRef)
activePortfolioRef = fmap portfolioRef <$> activePortfolio

-- | The refusal of a command that needs a portfolio when the database has
-- none
noWallets :: String
noWallets = "There is no wallet yet: newportfolio makes one, and recover or importwallet bring one back"

-- | Make the portfolio of the key the active one, in place of the one
-- that was
setActivePortfolio :: (MonadUnliftIO m) => DBPortfolioId -> DB m ()
setActivePortfolio key = P.repsert activeSlot (DBActivePortfolio 0 key)

-- | Make the portfolio of the key the active one when the database has
-- none, and say whether it did. The first portfolio created in a
-- database, or after the last wallet was deleted, becomes active this
-- way. Once a portfolio is active, only switch changes it.
activateIfNone :: (MonadUnliftIO m) => DBPortfolioId -> DB m Bool
activateIfNone key = do
  current <- activePortfolioId
  case current of
    Just _ -> return False
    Nothing -> setActivePortfolio key >> return True

-- | The active portfolio after a command that may create portfolios:
-- newportfolio, recover and importwallet. The answer of such a command
-- says which portfolio is active, and whether the command made it so: a
-- user who adds a portfolio to a database that has one already keeps
-- working in the one that was active, and is told how to switch.
data ActiveAfter = ActiveAfter
  { activeAfterRef :: !PortfolioRef,
    -- | Whether the command made it active: it created the first
    -- portfolio of the database
    activeAfterActivated :: !Bool
  }
  deriving (Eq, Show)

-- | The keys of the active portfolio after a command in the JSON of its
-- answer: those of the portfolio, and whether the command activated it
instance ToJSON ActiveAfter where
  toJSON after = object (portfolioRefPairs after.activeAfterRef <> ["activated" .= after.activeAfterActivated])

instance FromJSON ActiveAfter where
  parseJSON = withObject "active portfolio" $ \o -> ActiveAfter <$> parsePortfolioRef o <*> o .: "activated"

-- | Run a command that may create portfolios, and give the active
-- portfolio after it, with whether the command activated it. Nothing when
-- the database has no portfolio after the command either.
withActiveAfter :: (MonadUnliftIO m) => ExceptT Failure (DB m) a -> ExceptT Failure (DB m) (a, Maybe ActiveAfter)
withActiveAfter action = do
  before <- lift activePortfolioId
  result <- action
  (,) result <$> activeAfterFrom before

-- | The active portfolio now, given the key of the one before a command
-- that may create portfolios: the command activated it when there was
-- none before
activeAfterFrom :: (MonadUnliftIO m) => Maybe DBPortfolioId -> ExceptT Failure (DB m) (Maybe ActiveAfter)
activeAfterFrom before = do
  after <- activePortfolioRef
  return ((\ref -> ActiveAfter ref (isNothing before)) <$> after)

{- Where a command works -}

-- A person at a terminal works in the active portfolio. A program that
-- runs hw names the portfolio of each command, with --in-wallet and
-- --in-portfolio, since a terminal may switch between two of its
-- commands. Both are one value for a command, its workplace: the command
-- asks for it once, with 'workplace', before any question, any secret
-- and any change, and never reads the active portfolio itself. So a
-- command cannot work in the active portfolio by an oversight when a
-- program named another one.

-- | Where a command works.
--
-- The two cases differ in more than the portfolio. Some commands find
-- their portfolio from what they are given: an address, a coin, a
-- transaction, the destinations of a sweep. In the active portfolio,
-- such a command works wherever the thing is, and the active portfolio
-- only settles a choice between several. With a portfolio named, the
-- command keeps to it: what is elsewhere is refused
-- ('Haskoin.Wallet.Failure.NotInPortfolio'), and nothing changes.
data Workplace
  = -- | The active portfolio, when the database has one: a command typed
    -- with no --in-wallet and no --in-portfolio
    AtActive !(Maybe Portfolio)
  | -- | The portfolio that --in-wallet and --in-portfolio name, which the
    -- command keeps to
    AtNamed !Portfolio
  deriving (Eq, Show)

-- | Where a command works, given the portfolio its command line names,
-- if any: that portfolio, or else the active one. It is the one place
-- where a command that works in a portfolio learns which one, and the
-- active portfolio is not read when one is named.
--
-- A portfolio named that the database does not have is refused, with a
-- reason of its own ('Haskoin.Wallet.Failure.UnknownPortfolio'): a terminal deleted its
-- wallet since the program listed the portfolios, or the wallet is of
-- another database. The index of a wallet is not asked: another wallet
-- may have taken it.
workplace :: (MonadUnliftIO m) => Maybe InPortfolio -> ExceptT Failure (DB m) Workplace
workplace = maybe (AtActive <$> activePortfolio) (fmap AtNamed . portfolioIn)

-- | The portfolio that a command line names by the fingerprint of its
-- wallet and its index, or the refusal that says which of the two the
-- database does not have
portfolioIn :: (MonadUnliftIO m) => InPortfolio -> ExceptT Failure (DB m) Portfolio
portfolioIn named = do
  held <- lift $ walletWithFingerprint named.inPortfolioWallet
  (walletId, wallet) <-
    liftMaybe (failureBecause Reason.UnknownPortfolio ("The database has no wallet with the fingerprint " <> fingerprint <> ": portfolios lists the wallets")) held
  found <- lift $ portfolioAt walletId named.inPortfolioIndex
  case found of
    Just (key, row) -> return (Portfolio key row walletId wallet)
    Nothing ->
      failBecause Reason.UnknownPortfolio $
        "The wallet " <> fingerprint <> ", " <> cs (walletName (walletIndex wallet)) <> ", has no " <> cs (portfolioName named.inPortfolioIndex) <> ": portfolios lists the portfolios"
  where
    fingerprint = cs (fingerprintToText named.inPortfolioWallet)

-- | The portfolio a command works in, if the database has one
workPortfolio :: Workplace -> Maybe Portfolio
workPortfolio work = case work of
  AtActive activeM -> activeM
  AtNamed named -> Just named

-- | The portfolio a command works in, the one that takes an address, a
-- label or a payment. A database without any portfolio has none, and the
-- command is refused ('noWallets').
requireWorkPortfolio :: (MonadError Failure m) => Workplace -> m Portfolio
requireWorkPortfolio = maybe (throwError (failureSaying noWallets)) return . workPortfolio

-- | The portfolio that a program named, which its command keeps to, or
-- Nothing for a command that works in the active portfolio
namedPortfolio :: Workplace -> Maybe Portfolio
namedPortfolio work = case work of
  AtActive _ -> Nothing
  AtNamed named -> Just named

-- | How the answers name the portfolio a command works in, for the
-- screen to say when a portfolio shown is another one
workRef :: Workplace -> Maybe PortfolioRef
workRef = fmap portfolioRef . workPortfolio

-- | The key of the portfolio a command works in: the one that settles
-- between several portfolios, and that a view marks as active
workId :: Workplace -> Maybe DBPortfolioId
workId = fmap (.portfolioId) . workPortfolio

-- | What a command works on among the candidates it found in several
-- portfolios ('chosenAt')
data Chosen a
  = -- | The one to work on
    ChosenOne !a
  | -- | None is of this portfolio, which a program named: the command
    -- refuses ('Haskoin.Wallet.Failure.NotInPortfolio')
    NotOfNamed !Portfolio
  | -- | They are of several portfolios, and the active portfolio is none
    -- of them: nothing says which one is meant
    Undecided

-- | What a command works on among the candidates it found for what the
-- user named, at least one, given the portfolio of each. In the active
-- portfolio, a lone candidate is taken wherever it is, and among several
-- the one of the active portfolio: the user who switched to a portfolio
-- means that one. With a portfolio named, only its candidate is taken,
-- and a candidate of another portfolio never is.
--
-- The candidates are on one network, which the caller settled first, so
-- a portfolio has one at most.
chosenAt :: Workplace -> (a -> DBPortfolioId) -> [a] -> Chosen a
chosenAt work portfolioOf candidates = case work of
  AtNamed named -> maybe (NotOfNamed named) ChosenOne (ofPortfolio named)
  AtActive activeM
    | [only] <- candidates -> ChosenOne only
    | Just one <- ofPortfolio =<< activeM -> ChosenOne one
    | otherwise -> Undecided
  where
    ofPortfolio portfolio = find ((== portfolio.portfolioId) . portfolioOf) candidates

{- Naming a wallet and a portfolio -}

-- | The wallet of an index the user typed, or a refusal that tells where
-- the wallets are listed, or how to make one in a database without any
-- ('noWallets')
walletNamed :: (MonadUnliftIO m) => Natural -> ExceptT Failure (DB m) (DBWalletId, DBWallet)
walletNamed index = do
  found <- lift $ walletAt index
  wallets <- lift getWallets
  case found of
    Just held -> return held
    Nothing
      | null wallets -> failWith noWallets
      | otherwise -> failWith ("There is no " <> cs (walletName index) <> ": portfolios lists the wallets")

-- | The portfolio of a wallet at an index the user typed, with the
-- wallet, or a refusal that tells where the portfolios are listed
portfolioNamed :: (MonadUnliftIO m) => (DBWalletId, DBWallet) -> Natural -> ExceptT Failure (DB m) Portfolio
portfolioNamed (walletId, wallet) index = do
  found <- lift $ portfolioAt walletId index
  case found of
    Just (key, row) -> return (Portfolio key row walletId wallet)
    Nothing -> failWith (cs (walletName (walletIndex wallet)) <> " has no " <> cs (portfolioName index) <> ": portfolios lists the portfolios")

-- | The wallet --wallet names, or the wallet of the active portfolio
-- without the option. switch and exportwallet --portfolio find the wallet
-- of their portfolio this way. A user of one mnemonic then types the
-- index of a portfolio alone. A database without any portfolio has no
-- wallet to give ('noWallets').
walletNamedOrActive :: (MonadUnliftIO m) => Maybe Natural -> ExceptT Failure (DB m) (DBWalletId, DBWallet)
walletNamedOrActive walletM = case walletM of
  Just index -> walletNamed index
  Nothing -> do
    active <- requireActivePortfolio
    return (active.portfolioWalletId, active.portfolioWallet)

-- | Make the portfolio --wallet and --portfolio name the active one, as
-- switch does, and give it. Without --wallet, the portfolio is one of the
-- wallet of the active portfolio: a user of one mnemonic types the index
-- of a portfolio alone. With --wallet and no portfolio, it is portfolio0
-- of that wallet. Every wallet has a portfolio0, so the user who moves to
-- another mnemonic need not remember which portfolios it has. A switch
-- given neither is refused, since hw does not guess where to go.
--
-- A wallet or a portfolio the database does not have is refused, and so
-- is any switch in a database without any portfolio ('noWallets').
switchTo :: (MonadUnliftIO m) => Maybe Natural -> Maybe Natural -> ExceptT Failure (DB m) Portfolio
switchTo walletM portfolioM = do
  index <- case (walletM, portfolioM) of
    (_, Just index) -> return index
    (Just _, Nothing) -> return 0
    (Nothing, Nothing) -> failWith switchNeedsTarget
  wallet <- walletNamedOrActive walletM
  portfolio <- portfolioNamed wallet index
  lift $ setActivePortfolio portfolio.portfolioId
  return portfolio

-- | The refusal of a switch given neither a portfolio nor a wallet
switchNeedsTarget :: String
switchNeedsTarget = "Name the portfolio to make active, such as switch 1, or its wallet, such as switch --wallet 1 for portfolio0 of wallet1"

-- | The command that makes a portfolio active, as a refusal or a next
-- step tells the user to run it: "switch 1 --wallet 0". It names the
-- wallet always, since the active portfolio may be of another wallet.
switchCommandText :: PortfolioRef -> String
switchCommandText ref = "switch " <> show (refPortfolio ref) <> " --wallet " <> show (refWallet ref)

-- | A portfolio as a sentence names it: "portfolio0 of wallet0"
portfolioText :: Portfolio -> String
portfolioText = portfolioRefText . portfolioRef

-- | A portfolio as a sentence names it, from how the answers name it
portfolioRefText :: PortfolioRef -> String
portfolioRefText ref = cs (portfolioName (refPortfolio ref)) <> " of " <> cs (walletName (refWallet ref))

{- The wallets as the views list them -}

-- | A wallet of a database as the views that list wallets show it: its
-- index, which names it there, the fingerprint of its seed, which names
-- it in any database, its description, and its portfolios in the order
-- of their indexes. show and restoredatabase read it from a database
-- file ("Haskoin.Wallet.Database.File"), sync and recover from the
-- database of hw, to put each portfolio synced under the line of its
-- wallet.
data WalletShown = WalletShown
  { walletShownIndex :: !Natural,
    walletShownFingerprint :: !Fingerprint,
    walletShownDescription :: !Text,
    walletShownPortfolios :: ![PortfolioShown]
  }
  deriving (Eq, Show)

-- | A portfolio of a wallet as the views that list wallets show it: its
-- index, whether it is the active portfolio of its database, its
-- description, and when it was created
data PortfolioShown = PortfolioShown
  { portfolioShownIndex :: !Natural,
    -- | Whether the commands work in it, or would once a database file
    -- shown is the database of hw
    portfolioShownActive :: !Bool,
    portfolioShownDescription :: !Text,
    portfolioShownCreated :: !UTCTime
  }
  deriving (Eq, Show)

-- | Every wallet of the database of the connection with its portfolios,
-- in the order of their indexes, the active portfolio marked
walletsShown :: (MonadUnliftIO m) => DB m [WalletShown]
walletsShown = do
  activeM <- activePortfolioId
  mapM (walletShown activeM) =<< getWallets

-- | A wallet of the database of the connection with its portfolios, given
-- the key of the active portfolio, if the database has one
walletShown :: (MonadUnliftIO m) => Maybe DBPortfolioId -> (DBWalletId, DBWallet) -> DB m WalletShown
walletShown activeM (walletId, wallet) = do
  portfolios <- getPortfolios walletId
  return
    WalletShown
      { walletShownIndex = walletIndex wallet,
        walletShownFingerprint = walletFingerprint wallet,
        walletShownDescription = dBWalletDescription wallet,
        walletShownPortfolios =
          [ PortfolioShown
              { portfolioShownIndex = portfolioIndex row,
                portfolioShownActive = activeM == Just key,
                portfolioShownDescription = dBPortfolioDescription row,
                portfolioShownCreated = dBPortfolioCreated row
              }
          | (key, row) <- portfolios
          ]
      }

-- | The active portfolio among the wallets shown, if one is
activePortfolioShown :: [WalletShown] -> Maybe PortfolioRef
activePortfolioShown wallets =
  listToMaybe
    [ PortfolioRef (walletShownIndex wallet) (portfolioShownIndex portfolio)
    | wallet <- wallets,
      portfolio <- walletShownPortfolios wallet,
      portfolioShownActive portfolio
    ]

instance ToJSON WalletShown where
  toJSON wallet =
    object
      [ "wallet" .= walletShownIndex wallet,
        "fingerprint" .= walletShownFingerprint wallet,
        "description" .= walletShownDescription wallet,
        "portfolios" .= walletShownPortfolios wallet
      ]

instance FromJSON WalletShown where
  parseJSON = withObject "wallet" $ \o ->
    WalletShown <$> o .: "wallet" <*> o .: "fingerprint" <*> o .: "description" <*> o .: "portfolios"

instance ToJSON PortfolioShown where
  toJSON portfolio =
    object
      [ "portfolio" .= portfolioShownIndex portfolio,
        "active" .= portfolioShownActive portfolio,
        "description" .= portfolioShownDescription portfolio,
        "created" .= jsonTime (portfolioShownCreated portfolio)
      ]

instance FromJSON PortfolioShown where
  parseJSON = withObject "portfolio" $ \o ->
    PortfolioShown <$> o .: "portfolio" <*> o .: "active" <*> o .: "description" <*> o .: "created"

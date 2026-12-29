{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Synchronising the portfolios with the store, and recovering the
-- portfolios of a seed. The store is asked through the t'Store' record of
-- "Haskoin.Wallet.Store".
--
-- A sync works on one pool at a time: what a portfolio holds on one
-- network, the accounts of both kinds together ('sync'). It watches the
-- gap of addresses of each account, reads the balances, makes the
-- summaries of the transactions against the addresses of every account of
-- the pool, so that a summary is relative to the portfolio, and brings the
-- coins, the raw transactions they come from and the pending transactions
-- up to date.
--
-- sync and recover go over every network, the test networks included. A
-- network without a server is left out and named, and a network
-- whose store is down is reported as a failure, while the others are
-- worked on ('syncPools', 'recoverSeed'). A store may also fail later, on
-- any question of a sync or a search. The work on its network ends there,
-- and what that work wrote is undone, while the other networks go on
-- ('storeFailureApart', 'syncEach'). A failure that is not the store's,
-- such as the user who answers no to a question, still stops the command.
--
-- The commands give this module the networks hw shows alone. A hidden
-- network has no server, and no command works on it
-- ("Haskoin.Wallet.Config").
module Haskoin.Wallet.Sync where

import Conduit (MonadUnliftIO)
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader (MonadIO (..), MonadTrans (lift))
import Data.Bifunctor (bimap, first)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (lefts, rights)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find, genericLength, nub, partition, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Data.Word (Word32, Word64)
import Haskoin
import qualified Haskoin.Store.Data as Store
import qualified Haskoin.Store.Data as StoreCoin (Unspent (..))
import qualified Haskoin.Store.Data as StoreTx (Transaction (..))
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.BestBlock
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.RawTx
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, Reason (Declined), ServerReason (ServerNotReady), failBecause, orFail, serverFailure)
import qualified Haskoin.Wallet.Failure as Reason (ServerReason (..))
import Haskoin.Wallet.Keys (AccountKind (..), ForeignKind (..), PoolPath, PublicSeed (..), accountDeriv, foreignAddress, foreignDeriv, keyAddress, kindName, networkForeignKinds, seedPortfolioKeys)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, NetworkRecord, On (..), onNetwork)
import Haskoin.Wallet.Store
import Haskoin.Wallet.Sync.Status
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Util
import Numeric.Natural (Natural)

{- The used addresses past the ones the account has -}

-- | The question a scan asks when it reaches 'scanLimit', and a search
-- over the accounts of a seed when it reaches 'accountLimit': told what
-- the store reports, whether to look further. The command puts it to the
-- user on the terminal, and --yes does not answer it: a sync nobody
-- watches must not believe a store that lies. A no stops the scan or the
-- search, which has written nothing.
type ScanQuestion m = ScanReport -> ExceptT Failure m Bool

-- | What a scan or a search reports at its limit, for the question of
-- whether to go on. A person reads the sentence. A program that puts
-- the question to its user (sync --events) also shows where the report
-- is from, and must not take the sentence apart for that: so the count
-- of the sentence and the chain are here as values too.
data ScanReport = ScanReport
  { -- | What the store reports, in a sentence
    reportSentence :: !String,
    -- | The count that the sentence gives: how far the used addresses
    -- that a scan found reach past the addresses the chain has, which is
    -- how many addresses the chain takes for them, or how many accounts
    -- or portfolios a search found paid
    reportCount :: !Natural,
    -- | The chain the scan is on, when it is a chain of an account of the
    -- wallet ('watchGap'). A search over a seed is of no account that the
    -- wallet has.
    reportChain :: !(Maybe ScannedChain)
  }
  deriving (Eq, Show)

-- | A chain of an account of the wallet that a sync scans: the account as
-- the answers name it, and its receiving or its change chain
data ScannedChain = ScannedChain
  { scannedAccount :: !AccountRef,
    scannedType :: !AddrType
  }
  deriving (Eq, Show)

-- | Who watches a sync or a search: the user on the terminal, a program
-- that reads events, or a test
data Watcher m = Watcher
  { -- | What decides at a limit
    question :: ScanQuestion m,
    -- | Where the steps go, for the line of "Haskoin.Wallet.Sync.Status"
    -- or for the events of "Haskoin.Wallet.Sync.Events"
    status :: Status
  }

-- | The watcher, told that the reports of a scan are of the chain given.
-- The scan itself knows its chain by a public key and a place in words
-- ('usedChainAddresses'), as it also scans the chains of a seed.
aboutChain :: ScannedChain -> Watcher m -> Watcher m
aboutChain chain watch = watch {question = \report -> watch.question report {reportChain = Just chain}}

-- | What the wallet knows of a chain before a scan asks the store about
-- it. A chain of a seed that has no account in the database is a
-- 'newChain'.
data ChainState = ChainState
  { -- | The index after the last address known used, 0 when none is: the
    -- scan starts there
    chainUsed :: !Natural,
    -- | How many addresses the chain has. The scan asks about each of them
    -- from 'chainUsed' on, whatever the gap: one may have been paid since
    -- the last sync.
    chainHeld :: !Natural
  }
  deriving (Eq, Show)

-- | A chain the wallet knows nothing of: no address, and none used
newChain :: ChainState
newChain = ChainState 0 0

-- | How many addresses a chain of the public key of an account of the kind
-- holds once scanned: as far as the last used address the scan found
-- ('usedChainAddresses'), and never fewer than it had. Where the chain
-- is, for the question of 'scanLimit', is given as the end of a sentence:
-- "on the receiving chain of the account main".
scanChain :: (MonadIO m, HwNetwork n) => Store n -> AccountKind -> XPubKey -> SoftPath -> Natural -> ChainState -> String -> Watcher m -> ExceptT Failure m Natural
scanChain store kind pub chain gap known place watch =
  (.chainHeld) . scannedTo known <$> usedChainAddresses store (keyAddress kind) pub chain gap known place watch

-- | A chain once scanned, given what the wallet knew of it before and the
-- used addresses that the scan found ('usedChainAddresses')
scannedTo :: ChainState -> [(Natural, a)] -> ChainState
scannedTo known found = ChainState (furthest known.chainUsed) (furthest known.chainHeld)
  where
    furthest before = maximum (before : [index + 1 | (index, _) <- found])

-- | The used addresses of a chain of a public key that the wallet does
-- not know used yet, each with its index and its balance at the store.
-- The address of a key is given by the function, for the accounts hw does
-- not hold.
--
-- The scan follows the rule of BIP44. It asks the store about the
-- addresses after the last used one, and ends at as many unused addresses
-- in a row as the gap. Each used address it finds moves the end of the
-- scan to the gap past that address, and the scan asks about the
-- addresses it has not asked about yet.
--
-- The gap is counted from the last used address, and not from the last
-- address the chain has. What the scan finds then depends on the chain
-- alone: two computers with the same seed and the same gap find the same
-- addresses, and so does a wallet restored from the seed. A scan in
-- windows of the gap from the last address the chain had looked up to
-- twice the gap past the last used address, depending on where that
-- address fell in its window: a wallet that had given out one address
-- missed a payment that a new wallet found.
--
-- The addresses the chain has are asked about as well, from the last one
-- known used, however many they are. One of them may have been paid since
-- the last sync, and the gap is then counted from it in the same scan,
-- not in the next one.
--
-- Every 'scanLimit' addresses the scan finds used past the ones the
-- chain has, the question is asked, and a no stops the scan.
usedChainAddresses :: (MonadIO m) => Store n -> (XPubKey -> Maybe (Address n)) -> XPubKey -> SoftPath -> Natural -> ChainState -> String -> Watcher m -> ExceptT Failure m [(Natural, Store.Balance n)]
usedChainAddresses store addressOf pub chain gap known place watch = go known.chainUsed known.chainUsed known.chainHeld
  where
    -- The used addresses from the first index not asked about yet, given
    -- the index after the last used address so far, and the one the
    -- question was last asked at
    go asked used questioned
      | asked >= end = return []
      | otherwise = do
          let addrs = chainAddressesBy addressOf pub chain asked (end - asked)
          bals <- fromStore $ storeBalances store (fst <$> addrs)
          let balanceOf = Map.fromList [(bal.address, bal) | bal <- bals, bal.txs /= 0]
              found = [(fromIntegral i, bal) | (addr, i) <- addrs, Just bal <- [Map.lookup addr balanceOf]]
              usedNow = maximum (used : [index + 1 | (index, _) <- found])
          questionedNow <- if usedNow >= questioned + scanLimit then usedNow <$ confirm usedNow else return questioned
          (found <>) <$> go end usedNow questionedNow
      where
        -- Every address the chain has, and the gap past the last used one
        end = max known.chainHeld (used + gap)
    -- The question of the limit, once the scan found used addresses up
    -- to the given index
    confirm used = do
      let far = used - known.chainHeld
          found = reportedUsed far place
      goOn <- watch.question (ScanReport found far Nothing)
      unless goOn $ failBecause Declined (stoppedAt "scan" found)

-- | The error of a scan or of a search that the user stopped with a no,
-- after the report of the store the question was about. It says that
-- nothing was kept, since a user may answer no to keep what was found.
-- A user whose wallet does have that many answers yes the next time. It
-- names no command to run again: a sending asks the question of its
-- sync once the transaction is sent.
stoppedAt :: String -> String -> String
stoppedAt what reported =
  reported <> " The " <> what <> " stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time."

-- | What the user reads between the report of the store and the question
-- of a scan or a search. With an honest store, a yes always ends: the
-- scan stops at the gap. So a no is for a report the user does not
-- believe, and what was found so far is that report: nothing of it is
-- kept.
--
-- 'scanQuestionWords' alone reads as "more, or is this enough?", and a
-- user who answered no to keep what was found lost it. So the question
-- comes after why it is asked, when a yes is right, and that a no keeps
-- nothing, a sentence a line.
scanNotice :: [String]
scanNotice =
  [ "A store that lies can report this without end.",
    "If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept."
  ]

-- | The question of a scan or a search at its limit, which comes after
-- the report of the store and 'scanNotice'
scanQuestionWords :: String
scanQuestionWords = "Keep looking?"

-- | What a scan reports when it reaches 'scanLimit': how far the store
-- reports used addresses, and where
reportedUsed :: Natural -> String -> String
reportedUsed far place = "The store reports used addresses as far as " <> show far <> " " <> place <> ", and more beyond."

-- | Generate the addresses of an account that were used without its
-- knowledge: each chain is asked about as far as the gap past its last
-- used address ('usedChainAddresses'), and a used address found past the
-- ones the chain has moves the chain up to and including it. Someone
-- paying the wallet from its public key, or another wallet of the same
-- seed, uses addresses this one has not generated yet. The account is
-- named for the question of the limit, as in "the bip84 account of
-- portfolio0 on btc" ('accountPlaceName'), and the watcher is told which
-- chain each question is about ('aboutChain').
watchGap :: (MonadUnliftIO m, HwNetwork n) => Config -> Store n -> WalletNaming -> Place -> DBAccountId -> Watcher (DB m) -> ExceptT Failure (DB m) (GapScan n)
watchGap cfg store naming place accId watch = do
  acc <- getAccountById accId
  let pub = accountXPubKey acc
      name = accountPlaceName naming place acc
      extend addrType = do
        used <- lift $ afterLastUsed accId addrType
        let have = fromIntegral $ dBAccountCount addrType acc
            -- Where the scan is, for the question of the limit
            placeWords
              | have == 0 = "on the " <> chainWord addrType <> " chain of " <> name
              | otherwise = "past the " <> show have <> " " <> chainWord addrType <> (if have == 1 then " address " else " addresses ") <> name <> " has"
            chain = ScannedChain (AccountRef place (accountKind acc)) addrType
            known = ChainState used have
        found <- usedChainAddresses store (keyAddress (accountKind acc)) pub (addrDeriv addrType) (configGap cfg) known placeWords (aboutChain chain watch)
        let now = scannedTo known found
            scanEnd = max now.chainHeld (now.chainUsed + configGap cfg)
        extendChainTo accId addrType now.chainHeld
        return $
          GapScan
            { newAddresses = now.chainHeld - have,
              unusedBeyond = fst <$> chainAddresses (accountKind acc) pub (addrDeriv addrType) now.chainHeld (scanEnd - now.chainHeld)
            }
  (<>) <$> extend AddrExternal <*> extend AddrInternal

-- | What the scan of the gap found, on a chain or on several added up
data GapScan n = GapScan
  { -- | How many addresses were generated, up to the last used one
    newAddresses :: !Natural,
    -- | The addresses past those of the chain that the store said were
    -- never used. The wallet has no row for them. They are derived again
    -- when a sync looks at them, which it does for a new transaction alone
    -- ('missedAddresses').
    unusedBeyond :: [Address n]
  }

instance Semigroup (GapScan n) where
  GapScan new unused <> GapScan new' unused' = GapScan (new + new') (unused <> unused')

instance Monoid (GapScan n) where
  mempty = GapScan 0 []

-- | The chain of an address type, as the questions name it
chainWord :: AddrType -> String
chainWord AddrExternal = "receiving"
chainWord AddrInternal = "change"

{- Recovering the portfolios of a seed -}

-- | How many portfolios, or accounts of a kind hw does not hold, a search
-- finds paid before it asks whether to go on: twenty. Few seeds have that
-- many, and the owner of one that does answers yes. A store that lies
-- reports a payment at every index, without end. With one used address
-- in each, no chain reaches 'scanLimit', so the search over the indexes
-- has a limit of its own.
accountLimit :: Natural
accountLimit = 20

-- | What a search finds at an index
data Looked a
  = -- | Nothing to look at, which counts neither way: an index whose
    -- child key is invalid, or a portfolio the wallet has whole already
    PassedOver
  | -- | An index that was never paid
    Unpaid
  | -- | An index that was paid, with what the search keeps of it
    Paid a

-- | The loop of a search over the indexes of a seed, as BIP44 describes
-- it: index after index from 0, until the given number of unpaid ones in
-- a row. The last argument looks at an index. The result is what it kept
-- of each paid index, in their order.
--
-- After every 'accountLimit' indexes found paid, the question is asked.
-- It is told what the store reports so far, which the third argument
-- words from how many were found and the index of the last one. A no
-- stops the search with an error, so the command writes nothing. The
-- second argument tells the status line each index the search looks at.
searchIndexes :: (MonadIO m) => Natural -> (Natural -> Natural -> IO ()) -> (Natural -> Natural -> String) -> Watcher m -> (Natural -> ExceptT Failure m (Looked a)) -> ExceptT Failure m [a]
searchIndexes gap tell reported watch look = go 0 0 0
  where
    -- The indexes from the given one on, after the given number of unpaid
    -- ones in a row, and of paid ones since the search began
    go index unpaid found
      | unpaid >= gap = return []
      | otherwise = do
          liftIO $ tell index found
          looked <- look index
          case looked of
            PassedOver -> go (index + 1) unpaid found
            Unpaid -> go (index + 1) (unpaid + 1) found
            Paid kept -> (kept :) <$> onward index (found + 1)
    -- The indexes after the paid one given, which is the given number of
    -- them found: at every multiple of the limit, the question decides
    onward index found = do
      when (found `mod` accountLimit == 0) $ do
        let said = reported found index
        goOn <- watch.question (ScanReport said found Nothing)
        unless goOn $ failBecause Declined (stoppedAt "search" said)
      go (index + 1) 0 found

-- | The loop of a search over the accounts of a seed of one kind on a
-- network ('searchIndexes'), which the funds at the accounts hw does not
-- hold are found with. The status line tells each account the search
-- looks at, with its network: a path alone does not tell the networks
-- apart, since m\/44'\/0' is an account of Bitcoin on both.
searchAccounts :: (MonadIO m, NetworkRecord net) => Natural -> net -> (Natural -> HardPath) -> Watcher m -> (Natural -> ExceptT Failure m (Looked a)) -> ExceptT Failure m [a]
searchAccounts accountGap net pathOf watch =
  searchIndexes
    accountGap
    (\index found -> tellSearch watch.status net (pathOf index) found)
    (\found index -> reportedPaid found net (pathOf index))
    watch

-- | What a search reports when it reaches 'accountLimit': how many
-- accounts the store reports paid, on which network, and the path of the
-- last one
reportedPaid :: (NetworkRecord net) => Natural -> net -> HardPath -> String
reportedPaid found net path =
  "The store reports payments to " <> show found <> " accounts of the seed on " <> net.name <> ", as far as the account " <> pathToStr path <> "."

-- | What the search of recover reports when it reaches 'accountLimit':
-- how many portfolios the store reports paid, and the last one
reportedPortfolios :: Natural -> Natural -> String
reportedPortfolios found index =
  "The store reports payments to " <> show found <> " portfolios of the seed, as far as " <> cs (portfolioName index) <> "."

-- | Whether a portfolio of a seed was ever paid, on any of the networks
-- given, in any of its accounts there: the receiving chain of each is
-- scanned for a used address within the gap, and the first one found
-- settles it. The keys are those of the portfolio, by network and kind.
--
-- A network whose store fails during a scan is not scanned any further,
-- and the others are: it comes back with the failure of its store
-- ('storeFailureApart'). A portfolio paid there alone is then not found.
portfolioPaid :: (MonadIO m) => Config -> Stores -> [AnyNetwork] -> Natural -> [(AnyNetwork, AccountKind, XPubKey)] -> Watcher m -> ExceptT Failure m (Bool, [(AnyNetwork, Failure)])
portfolioPaid cfg stores networks index keys watch = go [(net, kind, key) | (net, kind, key) <- keys, net `elem` networks] []
  where
    go [] failed = return (False, reverse failed)
    go ((net@(AnyNetwork typed), kind, key) : others) failed = do
      let place = seedAccountPlace net extDeriv (accountDeriv kind net index)
      scanned <- storeFailureApart (storeOn stores typed) $ \store -> scanChain store kind key extDeriv (configGap cfg) newChain place watch
      case scanned of
        Left failure -> go [other | other@(otherNet, _, _) <- others, otherNet /= net] ((net, failure) : failed)
        Right used
          | used > 0 -> return (True, reverse failed)
          | otherwise -> go others failed

-- | What recover did with a seed
data Recovered = Recovered
  { -- | The wallet of the seed, when it has one now
    recoveredWallet :: !(Maybe Natural),
    -- | The indexes of the portfolios recovered: those found paid that
    -- the wallet did not have, which were created. The portfolio 0 a new
    -- wallet gets though it was never paid is not among them.
    recoveredPortfolios :: ![Natural],
    -- | The sync of each pool of the wallet on the networks searched
    recoveredSyncs :: ![SyncRes],
    -- | The networks whose store failed during the search or the syncs,
    -- each with the failure of its store: the search there ended with
    -- it, and the syncs there were undone. The networks given that are
    -- not among them were searched in full.
    recoveredDown :: ![(AnyNetwork, Failure)]
  }
  deriving (Eq, Show)

-- | Recover the portfolios of a seed: those that were ever paid, on any of
-- the networks given, are created whole, and synced on those networks.
--
-- The search goes portfolio after portfolio from index 0, and ends after
-- the given number of portfolios in a row where nothing was found. A
-- portfolio is paid when any of its accounts was, of either kind, on any
-- network searched: it is then created with every account, on every
-- network, as newportfolio creates it. A portfolio the wallet has
-- already, whole as every portfolio is, is passed over without counting,
-- and so is an index whose child key is invalid. After every
-- 'accountLimit' portfolios found, the question is asked
-- ('searchIndexes').
--
-- The wallet of the seed is the one the database has with its
-- fingerprint ('seedWallet'), or a new one when a portfolio is found. A
-- new wallet gets its portfolio 0 whether that one was paid or not: a
-- wallet always has portfolio 0. A seed with no wallet and no paid
-- portfolio leaves the database as it was.
--
-- A network that is not searched, because its store is down or it has
-- no server, is not among those given: a portfolio that was paid
-- on that network alone is then not found. A network whose store fails
-- during the search is searched no further, and the search goes on with
-- the others. It is not synced, and the result names it with the failure
-- of its store ('recoveredDown'). So is a network whose store fails
-- during the syncs, whose syncs are undone ('syncEach').
recoverSeed :: (MonadUnliftIO m) => Config -> Stores -> [AnyNetwork] -> PublicSeed -> Natural -> Watcher (DB m) -> ExceptT Failure (DB m) Recovered
recoverSeed cfg stores networks seed portfolioGap watch = do
  -- The networks whose store failed so far in the search, with the failure
  failedRef <- liftIO $ newIORef []
  existing <- seedWallet seed
  held <- case existing of
    Nothing -> return []
    Just wallet -> lift $ walletPortfolios wallet
  let heldIndexes = portfolioIndex . (.portfolioRow) <$> held
  found <- searchIndexes portfolioGap (tellPortfolioSearch watch.status) reportedPortfolios watch $ \index ->
    if index `elem` heldIndexes
      then return PassedOver
      else do
        case seedPortfolioKeys seed index of
          Nothing -> return PassedOver
          Just keys -> do
            failedSoFar <- liftIO $ readIORef failedRef
            let up = [net | net <- networks, net `notElem` (fst <$> failedSoFar)]
            (paid, failed) <- portfolioPaid cfg stores up index keys watch
            liftIO $ modifyIORef' failedRef (<> failed)
            return $ if paid then Paid index else Unpaid
  failedInSearch <- liftIO $ readIORef failedRef
  let searchedUp = [net | net <- networks, net `notElem` (fst <$> failedInSearch)]
  if null found && isNothing existing
    then return (Recovered Nothing [] [] failedInSearch)
    else do
      wallet <- maybe (lift (insertWallet (seedFingerprint seed))) return existing
      -- The portfolios found that the wallet did not have. A seed whose
      -- portfolio 0 alone was paid has recovered that portfolio, though a
      -- new wallet would get it anyway.
      let created = [index | index <- found, index `notElem` heldIndexes]
          -- A new wallet gets its portfolio 0, paid or not
          creating = nub ([0 | isNothing existing] <> created)
      forM_ creating $ createPortfolio seed wallet
      portfolios <- lift $ walletPortfolios wallet
      let pools = [On net (portfolioPool portfolio net) | portfolio <- portfolios, AnyNetwork net <- searchedUp]
      (syncs, failedInSyncs) <- syncEach cfg stores pools Incremental watch
      return
        Recovered
          { recoveredWallet = Just (walletIndex (snd wallet)),
            recoveredPortfolios = created,
            recoveredSyncs = syncs,
            recoveredDown = failedInSearch <> failedInSyncs
          }

-- | Where a chain of an account of the seed is, for the question of
-- 'scanLimit': "on the receiving chain of the account \/44'\/0'\/0' of the
-- seed on btc". The network is named because the path does not tell it:
-- m\/44'\/0' is searched on Bitcoin Cash too.
seedAccountPlace :: (NetworkRecord net) => net -> SoftPath -> HardPath -> String
seedAccountPlace net chain path =
  "on the " <> (if chain == intDeriv then "change" else "receiving") <> " chain of the account " <> pathToStr path <> " of the seed on " <> net.name

{- The funds of a seed at accounts hw does not hold -}

-- | What a seed holds at an account of a foreign kind: an account recover
-- found paid, which hw cannot spend from and does not create
data ForeignFunds = ForeignFunds
  { foreignKind :: !ForeignKind,
    foreignIndex :: !Natural,
    -- | The addresses of the account with transactions, on both chains
    foreignUsed :: !Natural,
    -- | What those addresses hold, confirmed or not, in satoshis
    foreignBalance :: !Word64
  }
  deriving (Eq, Show)

-- | The path of the account the funds are at, on the network
foreignPath :: (NetworkRecord net) => net -> ForeignFunds -> HardPath
foreignPath net funds = foreignDeriv (foreignKind funds) net (foreignIndex funds)

-- | The funds of a seed at the accounts of a foreign kind on a network,
-- found as 'recoverSeed' finds the accounts hw holds: account
-- after account from index 0, each paid when a receiving address within
-- the gap was used, the search over after the gap of accounts in a row
-- without one, and the question asked after every 'accountLimit'
-- accounts found. The change chain of an account found is scanned too,
-- so that the balance is the whole of it.
foreignFundsOfKind :: (MonadIO m, HwNetwork n) => Config -> Store n -> ForeignKind -> Network n -> PublicSeed -> Natural -> Watcher m -> ExceptT Failure m [ForeignFunds]
foreignFundsOfKind cfg store kind net seed accountGap watch =
  searchAccounts accountGap net (foreignDeriv kind net) watch $ \index -> do
    case seedForeignKey seed kind net index of
      Nothing -> return PassedOver
      Just key -> do
        receiving <- usedOn index key extDeriv
        if null receiving
          then return Unpaid
          else do
            change <- usedOn index key intDeriv
            let bals = snd <$> receiving <> change
            return $ Paid (ForeignFunds kind index (genericLength bals) (sum [bal.confirmed.get + bal.unconfirmed.get | bal <- bals]))
  where
    usedOn index key chain =
      usedChainAddresses store (foreignAddress kind) key chain (configGap cfg) newChain (seedAccountPlace net chain (foreignDeriv kind net index)) watch

-- | The funds of a seed on a network at the accounts of the foreign kinds
-- given, in the order of the kinds and of their indices. recover gives
-- the kinds of 'recoverForeignKinds'.
foreignFunds :: (MonadIO m, HwNetwork n) => Config -> Store n -> [ForeignKind] -> Network n -> PublicSeed -> Natural -> Watcher m -> ExceptT Failure m [ForeignFunds]
foreignFunds cfg store kinds net seed accountGap watch =
  concat <$> forM kinds (\kind -> foreignFundsOfKind cfg store kind net seed accountGap watch)

-- | The foreign kinds of a network that recover searches, then those it
-- leaves out: every kind the network has ('networkForeignKinds'), but
-- the bip44 accounts of Bitcoin when the server of the network may not
-- learn the addresses of btc ('mayLearnAddressesOf'), unless the user
-- asks for them (the 'Bool', --bitcoin-accounts).
--
-- Their addresses are the Bitcoin addresses of the seed, the same key
-- hashes written for Bitcoin Cash. Each network has the server the user
-- chose for it. The server of bch, when it is not the server of btc,
-- would learn by the search what the user did not choose to tell it.
-- The other kinds are addresses of the network itself, which its server
-- may learn. The test networks of Bitcoin Cash have no such kind.
recoverForeignKinds :: (NetworkRecord net) => Config -> Bool -> net -> ([ForeignKind], [ForeignKind])
recoverForeignKinds cfg bitcoinAccounts net = partition searched (networkForeignKinds net)
  where
    searched kind = case kind of
      Bip44OfBitcoin -> bitcoinAccounts || mayLearnAddressesOf cfg net btc
      _ -> True

{- Synchronisation -}

-- | What the sync of a pool did, and what the pool holds once synced
data SyncRes = SyncRes
  { -- | The portfolio and the network synced
    syncResPlace :: !Place,
    -- | What the pool holds, the balances of its accounts added up
    syncResConfirmed :: !Word64,
    syncResUnconfirmed :: !Word64,
    -- | How many coins it holds
    syncResCoins :: !Word64,
    -- | What all its coins are worth once synced, and what those it can
    -- spend are worth ('coinTotals')
    syncResTotal :: !Word64,
    syncResSpendable :: !Word64,
    syncResBlockHash :: !BlockHash,
    syncResBlockHeight :: !BlockHeight,
    -- | How many summaries the sync stored, wrote again, marked dead or
    -- took out of the history. A transaction marked dead counts too, since
    -- txs then shows it dead, and so does a payment made pending again
    -- ('resumeDropped'), which txs no longer lists.
    syncResTxUpdates :: !Natural,
    -- | How many coins it stored, wrote again or deleted
    syncResCoinUpdates :: !Natural,
    -- | The locks of the user that moved, each as the coin that is gone,
    -- then the coin that took its lock: a payment the user had locked
    -- the coin of was replaced, and its new coin is locked
    -- ('lockHeirs'). The user is told, since
    -- the coin has another id for unlockcoin.
    syncResLocksMoved :: ![(OutPoint, OutPoint)],
    -- | The values, in satoshis, of the coins the sync stored that hold
    -- tokens of Bitcoin Cash ("Haskoin.Wallet.CashTokens"). The user is
    -- told when such a coin arrives: hw locks it for good, and only
    -- another wallet can move it.
    syncResTokenCoins :: ![Word64],
    -- | Transactions the user sent that the store had lost, sent again,
    -- and listed by the store since
    syncResRebroadcast :: !Natural,
    -- | Transactions the user sent that the store had lost, and that
    -- the store did not publish when they were sent again, each with
    -- what the store said ('Haskoin.Wallet.Store.NotPublished'). They
    -- stay pending.
    syncResNotPublished :: ![(TxHash, String)],
    -- | Transactions the user sent that the store had lost, took again,
    -- and does not list since, each with what hw knows of that
    -- ('Haskoin.Wallet.Store.notAccepted'). They stay pending too,
    -- and are apart from the others: the network may have these, so the
    -- sync does not say that they were not sent.
    syncResNotListed :: ![(TxHash, String)],
    -- | Pending transactions a coin of which was spent by another
    -- transaction, or is gone
    syncResConflicted :: !Natural,
    -- | Addresses found used past the ones the accounts had, and generated
    syncResNewAddrs :: !Natural
  }
  deriving (Eq, Show)

-- | What a sync over several networks did: the sync of each pool synced,
-- the networks without a server, and the networks whose store is down,
-- each with the failure of its store
data Synced = Synced
  { syncedPools :: ![SyncRes],
    syncedNotServed :: ![AnyNetwork],
    syncedDown :: ![(AnyNetwork, Failure)]
  }
  deriving (Eq, Show)

-- | What the sync that follows a sending did: the last step of send,
-- sendall, sweep and broadcast (@syncAfterSending@ of
-- "Haskoin.Wallet.Commands").
--
-- hw takes its coins and its history from the store alone. So until a
-- sync, a wallet that sent a payment still listed the coins the payment
-- spent, and not its change: the overview fell to nothing after a small
-- payment, and the next payment found no coin. The command that sends
-- now syncs the portfolios the transaction touches, at once, and answers
-- with what they hold.
--
-- The sending is done by then, and the sync may still fail. So a failure
-- is a part of the answer and never an error: the transaction is sent
-- whatever the sync did.
data SyncAfter = SyncAfter
  { -- | The sync of each portfolio the transaction touches that was
    -- synced: the one that pays first
    syncedAfter :: ![SyncRes],
    -- | Why the sync did not go through, when it did not. The user then
    -- runs sync.
    notSyncedAfter :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | No sync after a sending, since the transaction touches no portfolio
-- of the wallet
nothingToSyncAfter :: SyncAfter
nothingToSyncAfter = SyncAfter [] Nothing

-- | Sync the pools, each with the store of its network. The store of each
-- network is first asked whether it is up, which the line tells. Once a
-- server could not be reached, the stores of the other networks at that
-- server are not asked, and are down ('servedNetworks'). The pools of a
-- network without a server, or whose store is down, are not synced, and
-- the others are: one store out of service does not hold back the pools
-- of the other networks. A command that syncs every network cannot do
-- without this, since few users have a server for each. A store that fails later,
-- during the sync of a pool, leaves its network out from there: the sync
-- of that pool is undone, the other pools of the network are not synced,
-- and the syncs of the other networks stay ('syncEach'). Returns the
-- syncs, in the order of the pools, and the networks left out, by why: a
-- network whose store failed is named with its failure, after those that
-- failed the first question. When no network can be synced at all, the
-- sync fails ('requireSomeNetwork').
syncPools :: (MonadUnliftIO m) => Config -> Stores -> [On Pool] -> SyncMode -> Watcher (DB m) -> ExceptT Failure (DB m) Synced
syncPools cfg stores pools mode watch = do
  served <- liftIO $ servedNetworks (networkHost cfg) (checkingHealth (watch.status (wholeRun "sync")) stores) networks
  unless (null pools) $ liftEither $ requireSomeNetwork served
  (results, failed) <- syncEach cfg stores [pool | pool <- pools, onNetwork pool `elem` servedUp served] mode watch
  return (Synced results (servedNot served) (servedDown served <> failed))
  where
    -- Network has no Ord instance, so the networks are told apart by name
    networks = nubOrdOn (.name) (onNetwork <$> pools)

-- | Sync the pools in their order, each with the store of its network, and
-- each in a savepoint of its own ('undoneIfRefused'). When the store of a
-- network fails during the sync of a pool ('storeFailureApart'), the
-- sync of that pool is undone alone, and the other pools of the network
-- are not synced: the store is down. The syncs of the pools before stay,
-- and the other networks go on. Any other failure fails the whole sync,
-- as the user who answers no to a question means it to. Returns the
-- syncs, and each network whose store failed with the failure, in the
-- order they failed.
syncEach :: (MonadUnliftIO m) => Config -> Stores -> [On Pool] -> SyncMode -> Watcher (DB m) -> ExceptT Failure (DB m) ([SyncRes], [(AnyNetwork, Failure)])
syncEach cfg stores pools mode watch = go pools [] []
  where
    go [] done failed = return (reverse done, reverse failed)
    go (onPool@(On net pool) : rest) done failed
      | onNetwork onPool `elem` (fst <$> failed) = go rest done failed
      | otherwise = do
          outcome <- storeFailureApart (storeOn stores net) $ \store ->
            undoneIfRefused (sync cfg store pool mode watch)
          case outcome of
            Right result -> go rest (result : done) failed
            Left failure -> go rest done ((AnyNetwork net, failure) : failed)

-- | The label of a pool on the status line: its portfolio and its
-- network, as "portfolio0 btc". The portfolio is named as the views name
-- one ('portfolioRefName'): with its wallet when the database has
-- several, as "portfolio0 of wallet1 btc". A sync goes over the
-- portfolios of every wallet, and the line then tells which one it is at.
poolLabel :: WalletNaming -> Place -> Text
poolLabel naming place = portfolioRefName naming (placePortfolio place) <> " " <> cs (placeNetwork place).name

-- | An account of a pool as the question of a scan names it: "the bip84
-- account of portfolio0 on btc", the portfolio named as 'poolLabel' names
-- it
accountPlaceName :: WalletNaming -> Place -> DBAccount -> String
accountPlaceName naming place acc =
  "the " <> cs (kindName (accountKind acc)) <> " account of " <> cs (portfolioRefName naming (placePortfolio place)) <> " on " <> (placeNetwork place).name

-- | Bring a pool up to date with the store: the accounts of a portfolio
-- on one network, together.
--
-- Every sync first watches the gap of addresses past the last used one
-- of each chain of each account ('watchGap'): a used address found there
-- that the account does not have is generated, with the ones before it,
-- and synced like the others. An incremental sync then looks
-- only at the addresses whose balance changed since the last sync, and at
-- those its transactions in the mempool touch ('balancesToLookAt'). A new,
-- confirmed or dropped transaction changes the balance of every address
-- it touches. A replacement may leave one as it was, so the sync looks at
-- the addresses of every transaction that may still be replaced.
--
-- The summary of a transaction is made against the addresses of every
-- account of the pool. A payment from a BIP44 address of the portfolio to
-- a BIP84 one is then one internal transaction, and a payment that spends
-- coins of both types is one outgoing transaction.
--
-- The transactions to fetch are fetched a hundred at a time, and the
-- summaries of each hundred are stored before the next hundred is asked
-- ('storeFetched'): a decoded transaction takes far more memory than its
-- JSON, and a first sync may fetch thousands. A hundred whose answer is
-- too large is asked again in halves, each half stored before the next.
--
-- The sync also settles where txs lists each transaction (the type
-- t'Haskoin.Wallet.Database.TxInfo.Standing'). A summary is stored at the
-- position of its transaction in its block. Once the summaries are stored,
-- the transactions of each block that got one take their turns again
-- ('Haskoin.Wallet.Database.TxInfo.orderBlock'), since a block of Bitcoin
-- Cash may put a transaction before one it spends from. A transaction found
-- dead stays where txs listed it when the pool last saw it alive
-- ('lastSeenAlive').
--
-- A transaction that the store stopped listing is dead, with one
-- exception: a payment of the pool that no block held, when no other
-- transaction spent its coins. The node of the store may have dropped it
-- alone, and it may still be confirmed. The sync makes it pending again,
-- marked as sent, so that it holds its coins, and sends it again with the
-- other pending transactions ('resumeDropped', 'syncPending').
--
-- Before it does either, the sync reads the transactions again, between two
-- new reports of the health of the store ('stillGone'). A store may say
-- that its mempool lacks nothing up to a second after it began to lack
-- transactions, and a transaction that is missing for that moment must
-- not be taken for one that left the network. A store that fails this has
-- failed the sync of the pool, which is undone as for any other failure of
-- the store ('syncEach'): the pool stays as the last sync left it.
--
-- The sync first sets the chain of the store against the two blocks the
-- pool keeps of its last sync ('seenChain'). A store whose chain does not
-- hold the settled block of the pool is refused, unless the sync is told
-- to follow a new chain: it is far behind the wallet, or on another
-- chain, and its answers would mark dead the payments of the wallet.
-- When the chain may have moved under the pool ('chainMoved'), the sync
-- looks at every address, and also marks dead the summaries of
-- transactions the store no longer lists. It still fetches only the
-- transactions that moved: a reorganisation cannot change what a
-- transaction holds, and a test network has them often.
--
-- The same question tells whether the block that each other pool of the
-- network reached is still in the main chain of the store. Once the
-- sync is done, it says so in the rows of those pools
-- ('Haskoin.Wallet.Database.BestBlock.markOthers'): a pool that read
-- blocks which the chain replaced since is stale until its own sync, and
-- no statement and no figure of activity adds it to the pool that just
-- synced (the type t'Haskoin.Wallet.Database.BestBlock.Staleness').
--
-- The sync reads the history and the coins as of the block that it took
-- first ('storeAsOf'): a payment in a block that came during the sync is
-- unconfirmed until the next one. The last question of the sync is
-- whether the chain still holds that first block ('refuseChangedChain').
-- A chain that changed in between fails the sync of the pool, which is
-- undone. So nothing that a pool keeps as confirmed is above the block
-- that it reached, and the next sync sees any change below it.
--
-- The unconfirmed transactions can change between two answers too, with
-- no change of the chain: a payment comes, is replaced, or is dropped.
-- The sync sets each answer against those before it: the listings of the
-- addresses and their coins against the balances
-- ('refuseChangedBalances'), the transactions and the coins against the
-- listings ('returnedAsListed', 'coinsAsListed'), the addresses of the new
-- transactions against the balances and the scan that chose where to look
-- ('missedAddresses'), and the coins against what the live transactions
-- spend ('coinsUnspent'). It fails as for a chain that changed when they
-- do not agree ('agreedAnswers'), before it sends anything again.
--
-- A full sync, which the user asks for, is the way out of whatever went
-- wrong in the database. It goes by nothing the store said before: it
-- fetches every transaction listed and writes it again, it checks the raw
-- transactions the coins come from and replaces those that are damaged, and
-- a stored row that does not read cannot stop it. Only what the store
-- cannot tell stays: labels, the coins the
-- user locked, pending transactions, and the dead summaries kept for the
-- history, except those that do not read, which nothing can write again.
--
-- The store must answer about the addresses and the transactions it is
-- asked about, and no others: a store that lies gets no further than that,
-- and 'scanLimit' bounds what it can say of the addresses past the ones
-- the accounts have. Most steps reach the status line through the store
-- ("Haskoin.Wallet.Sync.Status").
sync :: (MonadUnliftIO m, HwNetwork n) => Config -> Store n -> Pool n -> SyncMode -> Watcher (DB m) -> ExceptT Failure (DB m) SyncRes
sync cfg plainStore pool mode watch = do
  let net = pool.poolNetwork
      full = mode /= Incremental
  place <- poolPlace pool
  naming <- lift walletNaming
  accounts <- lift $ poolAccounts pool
  -- The questions to these stores tell the steps of the sync
  let tell = watch.status (Subject (poolLabel naming place) (Just place))
      store = tellingStore tell plainStore
  scanStore <- liftIO $ scanningStore tell plainStore
  fromStore $ checkHealth store
  -- The best block is taken before anything else, and the history and the
  -- coins are read as of it: the next sync catches up with a block found
  -- during this one
  best <- fromStore $ storeBestBlock store
  seen <- seenChain cfg store pool mode best
  -- A full sync looks at everything anyway
  let everything = full || seen.chainMoved
  gap <- mconcat <$> forM accounts (\(accId, _) -> watchGap cfg scanStore naming place accId watch)
  -- The addresses of the pool with their stored balances, and those to
  -- look at: every one, or those the store reports changed and those a
  -- transaction in the mempool touches
  (addrPaths, addrBals) <- poolAddressesMap pool
  storeBals <- fromStore $ storeBalances store (Map.keys addrBals)
  refusedAnswer store $ answeredAbout (Map.keys addrBals) storeBals
  lookedAt <-
    if everything
      then return storeBals
      else (\inMempool -> balancesToLookAt inMempool storeBals addrBals) <$> mempoolAddresses pool
  -- Their transactions, and the summaries to store or to mark dead
  let stillCounted = refuseChangedBalances cfg plainStore pool best
  listings <- listTxs cfg (storeAsOf best store) tell stillCounted lookedAt
  let listed = concatMap snd listings
  (toFetch, live) <-
    if full
      then (,) (nubOrd ((.txid) <$> listed)) <$> liveTxids pool
      else do
        known <- txInfoBlockRefs pool
        return (transactionsToFetch known addrBals listings, Map.keysSet known)
  -- The plain store, since the batches tell the step themselves
  let missed = missedAddresses live (Set.fromList ((.address) <$> lookedAt)) (Set.fromList gap.unusedBeyond)
  fetched <- mconcat <$> countedBatches tell FetchingTransactions (storeFetched (storeAsOf best plainStore) pool addrPaths missed) toFetch
  -- A transaction that a listing just named and that is gone was
  -- replaced or dropped between the two answers
  agreedAnswers cfg plainStore pool best $ returnedAsListed listed toFetch fetched.fetchedAlive
  -- A new one that has an address counted without it came after the scan
  -- or after the balances
  stillCounted $ countedBefore storeBals fetched.fetchedMissed
  -- A payment of the pool that the store stopped listing is pending
  -- again, and every other transaction that is gone is dead. One that
  -- died in the mempool stands at the block the pool had reached when it
  -- was last seen alive, at the sync before this one.
  let gone = deadTransactions everything live toFetch fetched.fetchedAlive listed
  -- Before any of them is marked dead or made pending again, the store
  -- must lack them in a reading that misses nothing. A refusal ends the
  -- sync here, and what it wrote is undone ('syncEach').
  stillGone store addrPaths gone
  resumed <- resumeDropped store pool full gone
  let dead = filter (`notElem` resumed) gone
  lift $ forM_ dead $ markTxInfoDead pool seen.lastSeenAlive
  -- The transactions of each block that got one take their turns again,
  -- now that every summary of this sync is stored. The dead ones are
  -- marked first: a full sync has then written or marked dead every
  -- summary, so a live one that does not read cannot stop it here.
  forM_ (Set.toList fetched.fetchedHeights) $ orderBlock pool
  when full $ lift $ dropUnreadableDead pool
  -- The coins, and the balances they give the addresses of each account
  unspents <- listCoins (storeAsOf best store) stillCounted lookedAt
  spends <- mempoolSpends pool
  agreedAnswers cfg plainStore pool best $ coinsAsListed listings unspents >> coinsUnspent spends unspents
  refreshed <- syncCoins store pool full lookedAt unspents
  synced <- forM accounts $ \(accId, _) -> lift $ do
    updateAddressBalances accId (balancesFromCoins unspents lookedAt)
    updateAccountBalances accId
  -- The pending transactions and the raw transactions. What stands in the
  -- way of a payment is asked of the chain as it is now, later blocks
  -- included.
  resending <- syncPending store plainStore pool (Set.fromList $ (.txid) <$> listed)
  pruneRawTxs full refreshed resending.nowRetired
  -- The last question, so that it covers every answer above. The plain
  -- store, since it is no step of the status line or of the events.
  refuseChangedChain cfg plainStore pool best
  ended <- liftIO getCurrentTime
  lift $ do
    updateBest net (headerHash best.header) best.height best.header.timestamp
    updateSyncedBlock pool (asSynced best) best.header.timestamp seen.settledNow ended
    markOthers pool seen.staleElsewhere
  -- After the best block, which matures the coins of a coinbase
  totals <- coinTotals pool
  return
    SyncRes
      { syncResPlace = place,
        syncResConfirmed = sum (dBAccountBalanceConfirmed <$> synced),
        syncResUnconfirmed = sum (dBAccountBalanceUnconfirmed <$> synced),
        syncResCoins = sum (dBAccountBalanceCoins <$> synced),
        syncResTotal = totals.coinsTotal,
        syncResSpendable = totals.coinsSpendable,
        syncResBlockHash = headerHash best.header,
        syncResBlockHeight = fromIntegral best.height,
        syncResTxUpdates = fromIntegral $ fetched.fetchedUpdated + length gone,
        syncResCoinUpdates = fromIntegral refreshed.refreshedCount,
        syncResLocksMoved = refreshed.movedLocks,
        syncResTokenCoins = [dBCoinValue coin | coin <- refreshed.insertedCoins, dBCoinTokens coin],
        syncResRebroadcast = resending.listedAgain,
        syncResNotPublished = resending.refusedAgain,
        syncResNotListed = resending.takenNotListed,
        syncResConflicted = resending.nowInConflict,
        syncResNewAddrs = gap.newAddresses
      }

{- The chain of the store -}

-- | How a sync takes what the store says
data SyncMode
  = -- | Only what changed since the last sync
    Incremental
  | -- | Everything again, which the user asks for with --full: the way
    -- out of whatever went wrong in the database
    Full
  | -- | Everything again, from a store whose chain is not the one of the
    -- last sync, which the user asks for with --new-chain: the one sync
    -- that does not refuse such a store ('chainSeen'). A new chain leaves
    -- nothing of what the store said before to go by, so it is a full
    -- sync.
    NewChain
  deriving (Eq, Show)

-- | How the chain of a store stands to what a pool keeps of its last
-- sync, and to the blocks the other pools of its network reached
data ChainSeen = ChainSeen
  { -- | Whether the chain may have moved under the pool since its last
    -- sync: the block that sync reached is no longer in the main chain at
    -- its height. Balances alone do not show a reorganisation that leaves
    -- them unchanged while it moves transactions to other blocks, so the
    -- sync then looks at every address. Each pool asks about its own
    -- block: the first one to see a reorganisation moves the best block
    -- of the network past it. A pool with no block may have moved too. It
    -- was never synced, which makes every address new anyway. So may the
    -- chain under a pool that reached a block above the best block of this
    -- sync, as when two stores answer at one address and one is behind:
    -- what the pool keeps from the blocks between the two is read again as
    -- of the lower one ('storeAsOf').
    chainMoved :: !Bool,
    -- | The height at which a transaction this sync finds dead was last
    -- seen alive: the block the sync before this one reached. A
    -- transaction that died in the mempool stands there in txs
    -- ('Haskoin.Wallet.Database.TxInfo.DiedAt'). A pool that was never
    -- synced has no live transaction to find dead, and gets the height
    -- this sync reaches. So does a pool whose stored block does not
    -- read, which a full sync stores again ('seenChain').
    lastSeenAlive :: !BlockHeight,
    -- | The settled block of the chain as it is now, which the sync
    -- stores once it is done
    -- ('Haskoin.Wallet.Database.BestBlock.settledBlock')
    settledNow :: !SyncedBlock,
    -- | Of the blocks that the last syncs of the other pools of the
    -- network reached, those that the main chain of the store does not
    -- hold up to the best block of this sync: the pools that reached them
    -- are stale (the type t'Haskoin.Wallet.Database.BestBlock.Staleness'),
    -- and every other pool is not. The chain replaced such a block, or
    -- the block is above the best block of this sync: the sync then
    -- knows less than that pool read, and hw does not add the two up
    -- either.
    staleElsewhere :: ![SyncedBlock]
  }
  deriving (Eq, Show)

-- | Why a sync does not go by the chain of a store
data ChainRefusal
  = -- | The chain of the store ends below the settled block of the pool:
    -- the height the pool synced to, and the height of the store
    StoreBehind !BlockHeight !BlockHeight
  | -- | The store is as high as the settled block of the pool, and its
    -- main chain does not hold that block
    OtherChain !SyncedBlock
  | -- | The store has no block of its main chain at the height, which is
    -- below its best block: an answer that cannot be
    NoBlockBelowBest !BlockHeight
  | -- | The main chain of the store no longer holds the best block that
    -- the sync began with, at the height: the chain changed during the
    -- sync
    ChangedDuringSync !BlockHeight
  deriving (Eq, Show)

-- | How the chain of a store stands to the two blocks a pool keeps of
-- its last sync, the one it reached and its settled block, and to the
-- blocks that the other pools of its network reached, given the best
-- block of the store and the blocks it has at their heights and at the
-- height of its own settled block ('chainHeights').
--
-- The chain is refused when its main chain does not hold the settled
-- block of the pool. A reorganisation replaces the last few blocks of a
-- chain, and the sync follows one. It does not reach a hundred blocks
-- down. A store without that block is far behind the wallet, as a new
-- store that still reads the chain, or it is on another chain, as when
-- the configuration names another server. Following it would mark dead every
-- payment of the wallet that it does not list, with nothing lost on the
-- chain. A hostile store can do the same by answering that the block is
-- there, and listing nothing: the check is against a store that is wrong,
-- not against one that lies.
--
-- A pool that was never synced keeps no block, and takes any chain. So
-- does a sync told to follow a new chain.
--
-- A block that another pool reached is stale when the main chain of the
-- store has another block at its height, or none, and also when it is
-- above the best block that the sync began with, as for the block of the
-- pool itself ('chainMoved'). The store is asked for its best block, and
-- then about the heights. A store that went on in between has a block
-- above its first answer, which may well be the one the other pool
-- reached. The sync still ends at the lower block, and its last question
-- protects that block alone ('refuseChangedChain'): the chain could
-- replace the higher one with nothing here to tell. A pool taken for in
-- the chain would then count its confirmations, and a receipt its
-- payment, up to a block below what the pool holds.
--
-- A stale block refuses nothing here: the sync of this pool is sound,
-- and it is the other pool that a statement must not count with it.
chainSeen :: SyncMode -> Maybe SyncedBlock -> Maybe SyncedBlock -> [SyncedBlock] -> Store.BlockData n -> [Store.BlockData n] -> Either ChainRefusal ChainSeen
chainSeen mode reachedM settledM others best blocks = do
  unless (mode == NewChain) $
    forM_ settledM $ \settled ->
      unless (blocks `holdInMain` settled) $
        Left $
          if best.height < settled.syncedHeight
            then StoreBehind (maybe settled.syncedHeight (.syncedHeight) reachedM) best.height
            else OtherChain settled
  settled <- maybe (Left (NoBlockBelowBest settledHeight)) Right (find (\b -> b.main && b.height == settledHeight) blocks)
  return
    ChainSeen
      { chainMoved = maybe True (not . vouchedFor) reachedM,
        lastSeenAlive = maybe best.height (.syncedHeight) reachedM,
        settledNow = asSynced settled,
        staleElsewhere = filter (not . vouchedFor) others
      }
  where
    settledHeight = settledHeightBelow best.height
    -- The sync vouches for the chain up to its best block, and for no
    -- block above it, whatever the store has there by now
    vouchedFor block = block.syncedHeight <= best.height && blocks `holdInMain` block

-- | The heights 'chainSeen' needs the blocks of the store at, each once,
-- lowest first: those of the two blocks the pool keeps, those of the
-- blocks the other pools of its network reached, and that of the settled
-- block below the best block of the store
chainHeights :: Maybe SyncedBlock -> Maybe SyncedBlock -> [SyncedBlock] -> Store.BlockData n -> [BlockHeight]
chainHeights reachedM settledM others best =
  Set.toAscList . Set.fromList $ settledHeightBelow best.height : map (.syncedHeight) (catMaybes [reachedM, settledM] <> others)

-- | The sentences of a chain that is refused, for the store at the address
-- given, on the network. Those of a store that is behind or on another
-- chain end with the sync that follows the store all the same, on a line
-- of its own, to copy. It names that network alone: one command must not
-- take a new chain on every network at once. A chain that changed during
-- the sync needs a plain sync only.
chainRefusalMessage :: (NetworkRecord net) => Text -> net -> ChainRefusal -> String
chainRefusalMessage host net refusal = case refusal of
  StoreBehind synced reached ->
    theStore
      <> " has reached block "
      <> show reached
      <> " of "
      <> net.name
      <> " only, and the wallet synced as far as block "
      <> show synced
      <> ". A store that is new or still reads the chain is that far behind, and so is another server than the one of the last sync. "
      <> wayOn
  OtherChain settled ->
    theStore
      <> " is on another chain of "
      <> net.name
      <> " than the wallet synced with: it does not have the block "
      <> cs (blockHashToHex settled.syncedHash)
      <> " at height "
      <> show settled.syncedHeight
      <> ", which is too deep for a reorganization to replace. "
      <> wayOn
  NoBlockBelowBest height ->
    theStore <> " has no block of " <> net.name <> " at height " <> show height <> ", which is below its best block"
  ChangedDuringSync height ->
    "The chain of "
      <> net.name
      <> " changed during the sync: the store at "
      <> cs host
      <> " no longer has the block it had at height "
      <> show height
      <> ". What hw read could mix two states of the chain, so hw did not keep it. Run hw sync"
  where
    theStore = "The store at " <> cs host
    wayOn =
      "hw did not sync "
        <> net.name
        <> " with it. If the chain of this store is the right one, as after a test network was reset or when the server of the last sync was wrong, follow it with:\n  hw sync --network "
        <> net.name
        <> " --new-chain"

-- | The failure of a sync whose store has a chain that is refused, for
-- the store at the address given, on the network: the sentences of the
-- refusal ('chainRefusalMessage'), and its reason.
--
-- A store behind the wallet is not ready ('ServerNotReady'): a store
-- that is new or still reads the chain gets there by itself, and the
-- same sync then works. Its sentence still names --new-chain, for the
-- server that moved to a shorter chain for good. A store on another
-- chain has a reason of its own, since waiting does not help: the user
-- checks the server, or follows it. A block missing below the best block
-- has none: it is an answer that cannot be, and establishes neither. A
-- store whose chain changed during the sync is not ready either: the next
-- sync reads one state of the chain, and works.
chainRefused :: (HwNetwork n) => Text -> Network n -> ChainRefusal -> Failure
chainRefused host net refusal = serverFailure (AnyNetwork net) reason (chainRefusalMessage host net refusal)
  where
    reason = case refusal of
      StoreBehind _ _ -> Just ServerNotReady
      OtherChain _ -> Just Reason.OtherChain
      NoBlockBelowBest _ -> Nothing
      ChangedDuringSync _ -> Just ServerNotReady

-- | How the chain of the store stands to what the pool keeps of its last
-- sync, and to the blocks that the other pools of its network reached
-- ('chainSeen'), the store asked once about all the blocks that
-- takes. A chain that is refused is a failure of the store
-- ('chainRefused'): the sync of the pool ends there, and the other
-- networks go on ('syncEach').
--
-- The other pools are those of every portfolio of the database on the
-- network ('reachedByOthers'): the sync of one portfolio is the one
-- moment hw can tell that another was left on blocks the chain replaced.
--
-- A block of the pool that does not read stops an incremental sync, which
-- cannot tell without it whether the chain moved. A full sync goes by
-- nothing the database holds, and stores both blocks again: it takes such
-- a block for none.
seenChain :: (MonadUnliftIO m, HwNetwork n) => Config -> Store n -> Pool n -> SyncMode -> Store.BlockData n -> ExceptT Failure (DB m) ChainSeen
seenChain cfg store pool mode best = do
  reachedM <- kept (syncedBlock pool)
  settledM <- kept (settledBlock pool)
  others <- lift $ reachedByOthers pool
  blocks <- fromStore $ storeBlocksAtHeights store (chainHeights reachedM settledM others best)
  acceptedChain cfg store pool $ chainSeen mode reachedM settledM others best blocks
  where
    kept block
      | mode == Incremental = block
      | otherwise = either (const Nothing) id <$> lift (runExceptT block)

-- | The store as it was at the block given, for the history and the coins
-- of a sync that took this block as the best one: what the store says is
-- in a later block is not in a block yet.
--
-- A sync vouches for the chain up to its best block, and the pool keeps
-- that block to see at the next sync whether the chain moved
-- ('chainMoved'). A block can come while the sync reads. A payment kept as
-- confirmed in it would stand above what the pool can check: the chain
-- can replace that block and still hold the best block of this sync. The
-- next sync would then see no change, and never ask about the payment
-- again. An unconfirmed transaction is asked about at every sync, so the
-- next one confirms the payment, or finds it gone. A coin that the later
-- block mined is unconfirmed here too, and no payment can spend it: it is
-- immature at every count of confirmations under a hundred (@isImmature@
-- of "Haskoin.Wallet.Database.Coin").
--
-- Two other ways were rejected. A sync that refuses when a block comes
-- would fail for nothing: a block with a payment of the wallet is no
-- error. A sync that takes the later block as the one it reached would
-- claim a block that it did not ask the first addresses about.
--
-- A place in the mempool has a time, which orders the unconfirmed
-- transactions and coins in their listings and decides nothing else. A
-- transaction gets its own, that of its block. A listing and a coin come
-- without one, and get the time of the best block, which the later block
-- follows.
--
-- The balances are left as the store gives them, since they do not say
-- what is in which block: 'balancesFromCoins' splits them. What asks
-- where a transaction stands on the network now, as the check of the
-- pending transactions ('recordStanding') does, takes the store as it is.
storeAsOf :: Store.BlockData n -> Store n -> Store n
storeAsOf best store =
  store
    { storeAddressTxs = \addr count -> map refAsOf <$> storeAddressTxs store addr count,
      storeTransactions = \tids -> map txAsOf <$> storeTransactions store tids,
      storeUnspents = \addrs -> map coinAsOf <$> storeUnspents store addrs
    }
  where
    refAsOf (Store.TxRef block tid) = Store.TxRef (blockAsOf bestTime block) tid
    txAsOf tx = tx {StoreTx.block = blockAsOf tx.timestamp tx.block}
    coinAsOf coin = coin {StoreCoin.block = blockAsOf bestTime coin.block}
    bestTime = fromIntegral best.header.timestamp
    blockAsOf time block = case block of
      Store.BlockRef height _ | height > best.height -> Store.MemRef time
      _ -> block

-- | Refuse what the sync of a pool read when the main chain of the store
-- no longer holds the best block that the sync began with: the last
-- question of a sync to its store ('sync'). A sync whose answers do not
-- agree asks it earlier, and ends there ('agreedAnswers').
--
-- A sync asks many questions, and the chain may be reorganised between
-- two of them. The pool then held the transactions of the new branch
-- under a block of the old one, and no pool was found stale: a statement
-- added up a payment on one branch and the coin it spent on the other, a
-- balance that no chain ever had. A block still in the main chain has all
-- its ancestors there. So when the best block is still there after the
-- last answer, what 'seenChain' said of the other pools holds too. A chain
-- that only went on above the block is no change: this sync took nothing
-- of the new blocks for confirmed ('storeAsOf'), and the next one reads
-- them. A chain that changes and changes back before this question
-- is not seen.
--
-- hw does not start the sync again by itself: that could send the pending
-- transactions twice, and ask the user the questions of a scan twice. The
-- sync of the pool fails as for any failure of the store ('syncEach'), and
-- the user, or the program that runs hw, runs sync again.
refuseChangedChain :: (MonadIO m, HwNetwork n) => Config -> Store n -> Pool n -> Store.BlockData n -> ExceptT Failure m ()
refuseChangedChain cfg store pool best = do
  blocks <- fromStore $ storeBlocksAtHeights store [best.height]
  acceptedChain cfg store pool $ unless (blocks `holdInMain` asSynced best) $ Left (ChangedDuringSync best.height)

-- | What the check of the chain of the store gives, a chain that is
-- refused as a failure of the store ('chainRefused')
acceptedChain :: (MonadIO m, HwNetwork n) => Config -> Store n -> Pool n -> Either ChainRefusal a -> ExceptT Failure m a
acceptedChain = refusedAs chainRefused

-- | What a check of the answers of the store of a pool gives, a refusal
-- as a failure of the store ('answeredBy'), made by the function given
-- for the store at its address, on its network
refusedAs :: (MonadIO m, HwNetwork n) => (Text -> Network n -> refusal -> Failure) -> Config -> Store n -> Pool n -> Either refusal a -> ExceptT Failure m a
refusedAs failure cfg store pool =
  answeredBy store . liftEither . first (failure (fromMaybe noHostWord (networkHost cfg net)) net)
  where
    net = pool.poolNetwork

{- Answers that do not agree -}

-- | How two answers of a store to one sync do not agree: the
-- transactions of the addresses changed between them.
--
-- A sync reads the balances, then the listings of the addresses, then
-- the transactions, then the coins. A payment that its sender replaces
-- between two of these left a coin of the new payment under the history
-- of the old one, which the sync then found gone and marked dead. The
-- stored balance matched the store from then on and no live unconfirmed
-- summary pointed to the address, so no incremental sync looked at it
-- again ('balancesToLookAt'): the new payment stayed out of the history,
-- the journal and the statements until a full sync.
--
-- A check of the coins alone is not enough. A payment of the wallet with
-- no change, replaced the same way, leaves no coin to notice: so the
-- transactions are set against the listings too.
--
-- Nor are the transactions behind the coins. A payment of the wallet that
-- the network drops before the coins are read gives back the coin that it
-- spent, whose own transaction is listed: the coin was then spendable
-- beside the live payment that spends it, and the journal did not add up.
-- And a payment received that is replaced before the listings are read
-- leaves the amount of the old one in what the address received. So the
-- coins are set against the live transactions and against the balances.
--
-- All of these look at the addresses that the sync chose, by the scan and
-- by the balances. A payment that another copy of the wallet makes, or
-- whose fee it raises, after that choice can spend a coin at an address
-- that looked unchanged, and give its change to an address that the scan
-- found unused. The history then had the payment with its change paid to
-- somebody else, and the coin that it spends stayed spendable. So the
-- addresses of each new transaction are set against that choice
-- ('missedAddresses').
data AnswersDisagree
  = -- | A transaction that a listing of this sync names was asked for,
    -- and the store did not return it alive
    ListedNotReturned !TxHash
  | -- | A coin comes from a transaction that the listing of its address
    -- does not name
    CoinNotListed !OutPoint
  | -- | A coin is listed as unspent, and the unconfirmed transaction that
    -- the store returned before spends it
    CoinSpent !OutPoint !TxHash
  | -- | The balance of the address, as hw writes it, is another one than
    -- at the start of the sync
    BalanceChanged !Text
  deriving (Eq, Show)

-- | Refuse the transactions that the store returned when one that the
-- listings of this sync name, among those asked for, is not returned
-- alive: given the listings, the ids asked for, and the ids returned
-- alive ('aliveIds').
--
-- A transaction asked for that no listing names is no disagreement. It
-- is a live transaction of the pool that the store had lost before this
-- sync began, which the sync marks dead or makes pending again
-- ('deadTransactions').
returnedAsListed :: [Store.TxRef] -> [TxHash] -> Set TxHash -> Either AnswersDisagree ()
returnedAsListed listed asked alive =
  mapM_ (Left . ListedNotReturned) (find (\tid -> tid `Set.member` named && tid `Set.notMember` alive) asked)
  where
    named = Set.fromList ((.txid) <$> listed)

-- | Refuse the coins that the store listed when one comes from a
-- transaction that the listing of its address does not name: given the
-- listings of this sync, each with the balance of its address, and the
-- coins. A coin at no address is none of the pool, and the sync leaves
-- it out.
coinsAsListed :: [(Store.Balance n, [Store.TxRef])] -> [Store.Unspent n] -> Either AnswersDisagree ()
coinsAsListed listings unspents =
  mapM_ (Left . CoinNotListed . (.outpoint)) (find (not . listed) unspents)
  where
    namedAt = Map.fromList [(bal.address, Set.fromList ((.txid) <$> refs)) | (bal, refs) <- listings]
    listed coin = maybe True (\addr -> coin.outpoint.hash `Set.member` Map.findWithDefault Set.empty addr namedAt) coin.address

-- | Refuse the coins that the store listed as unspent when a live
-- transaction of the pool in the mempool spends one: given the coins that
-- those transactions spend, each with the transaction
-- ('Haskoin.Wallet.Database.TxInfo.mempoolSpends'), and the coins listed.
-- A transaction in a block needs no check here: it stays there as long as
-- the chain does not change, which the last question of the sync asks
-- ('refuseChangedChain').
coinsUnspent :: Map OutPoint TxHash -> [Store.Unspent n] -> Either AnswersDisagree ()
coinsUnspent spends unspents =
  mapM_ (Left . uncurry CoinSpent) (listToMaybe [(coin.outpoint, tid) | coin <- unspents, Just tid <- [Map.lookup coin.outpoint spends]])

-- | The addresses of the pool that a transaction has and that the sync
-- counted without it, given:
--
-- * the live transactions that the pool had before this sync
-- * the addresses that the sync looks at
-- * the addresses that its scan found unused ('unusedBeyond')
-- * the transaction and its summary
--
-- A new transaction changes the balance of each address that it touches,
-- and the sync looks at every address whose balance changed. So an
-- address of the pool that it does not look at had its balance read
-- before the transaction came. An address that the scan found unused, and
-- that the transaction pays, was asked about before too: the pool has no
-- row for it, and the summary counts it as an address of somebody else.
--
-- A transaction that the pool had already is left out. The sync may fetch
-- it again for one of its addresses alone ('transactionsToFetch'), and the
-- others did not change.
missedAddresses :: Set TxHash -> Set (Address n) -> Set (Address n) -> TxHash -> TxSummary n -> Set (Address n)
missedAddresses live lookedAt unused tid summary
  | tid `Set.member` live = Set.empty
  | otherwise = (Set.fromList (summaryAddresses summary) `Set.difference` lookedAt) <> (Map.keysSet (summaryOtherOutputs summary) `Set.intersection` unused)

-- | What the sync read of the addresses that it counted without a new
-- transaction ('missedAddresses'), given the balances of the addresses of
-- the pool: these balances, and nothing for the others, which the scan
-- found unused
countedBefore :: [Store.Balance n] -> Set (Address n) -> [Store.Balance n]
countedBefore storeBals missed = [bal | bal <- storeBals, bal.address `Set.member` missed] <> [Store.Balance addr mempty mempty 0 0 mempty | addr <- Set.toList (missed `Set.difference` withBalance)]
  where
    withBalance = Set.fromList ((.address) <$> storeBals)

-- | Refuse the balances that a sync began with when the store counts
-- something else for one of their addresses by now, given its answer
-- about them. An amount that went from unconfirmed to confirmed is no
-- change: a block came, and the sync reads as of the one before it
-- ('storeAsOf').
balancesUnchanged :: (HwNetwork n) => [Store.Balance n] -> [Store.Balance n] -> Either AnswersDisagree ()
balancesUnchanged before now =
  mapM_ (Left . BalanceChanged . addrToText . (.address)) (find changed before)
  where
    countedNow = Map.fromList [(bal.address, counted bal) | bal <- now]
    changed bal = Map.lookup bal.address countedNow /= Just (counted bal)
    counted bal = (bal.txs, bal.utxo, bal.received, heldAmount bal)

-- | The balances whose addresses do not hold the coins that the store
-- listed for them: another number of coins, or coins of another amount
heldOtherwise :: [Store.Unspent n] -> [Store.Balance n] -> [Store.Balance n]
heldOtherwise unspents = filter $ \bal ->
  let values = Map.findWithDefault [] bal.address held
   in (genericLength values, mconcat values) /= (bal.utxo, heldAmount bal)
  where
    held = Map.fromListWith (<>) [(addr, [coin.value]) | coin <- unspents, Just addr <- [coin.address]]

-- | What an address holds, confirmed or not
heldAmount :: Store.Balance n -> Satoshi
heldAmount bal = bal.confirmed <> bal.unconfirmed

-- | The sentences of answers that do not agree, for the store at the
-- address given, on the network. They end with the plain sync that
-- reads one state of the transactions, as those of a chain that changed
-- during the sync do ('chainRefusalMessage').
answersDisagreeMessage :: (NetworkRecord net) => Text -> net -> AnswersDisagree -> String
answersDisagreeMessage host net disagreement =
  "The unconfirmed transactions of "
    <> net.name
    <> " changed during the sync: the store at "
    <> cs host
    <> what
    <> ". What hw read could mix two states of these transactions, so hw did not keep it. Run hw sync"
  where
    what = case disagreement of
      ListedNotReturned tid -> " no longer has the transaction " <> cs (txHashToHex tid) <> " that it listed"
      CoinNotListed outpoint -> " lists the coin " <> coinText outpoint <> ", and did not list its transaction before"
      CoinSpent outpoint tid -> " lists the coin " <> coinText outpoint <> ", which the transaction " <> cs (txHashToHex tid) <> " that it gave before spends"
      BalanceChanged addr -> " no longer gives the address " <> cs addr <> " the balance that it gave before"

-- | The failure of a sync whose store gave answers that do not agree
-- ('answersDisagreeMessage'). The store is not ready, as one whose chain
-- changed during the sync ('chainRefused'): the next sync reads one state
-- of the transactions, and works.
answersRefused :: (HwNetwork n) => Text -> Network n -> AnswersDisagree -> Failure
answersRefused host net disagreement = serverFailure (AnyNetwork net) (Just ServerNotReady) (answersDisagreeMessage host net disagreement)

-- | Refuse what the sync of a pool read when two answers of its store do
-- not agree, as the check given says: a failure of the store, which
-- undoes the sync of the pool ('syncEach'). hw does not start the sync
-- again by itself, for the reasons 'refuseChangedChain' gives.
--
-- A chain that changed during the sync makes answers disagree as well: a
-- transaction of a block that the chain replaced is gone. The store is
-- then first asked the last question of a sync, so that the user reads
-- that the chain changed when it did. The sentence of the transactions
-- is true of what is left: the chain still holds the best block of the
-- sync, and what changed is above it, unconfirmed for this sync
-- ('storeAsOf').
agreedAnswers :: (MonadIO m, HwNetwork n) => Config -> Store n -> Pool n -> Store.BlockData n -> Either AnswersDisagree () -> ExceptT Failure m ()
agreedAnswers cfg store pool best check = case check of
  Right () -> return ()
  Left disagreement -> do
    refuseChangedChain cfg store pool best
    refusedAs answersRefused cfg store pool (Left disagreement)

-- | Refuse what the sync of a pool read when the store counts something
-- else now than at the start of the sync, for one of the balances given:
-- those that its later answers do not match. These are the listings and
-- the coins of an address, and the new transactions that have an address
-- counted without them ('countedBefore'). It is asked about these
-- addresses again, and not at all when everything matches, as in nearly
-- every sync.
--
-- The second answer tells two cases apart. The transactions of an address
-- changed between two answers of an honest store, and the next sync reads
-- one state of them ('agreedAnswers'). Or the store still counts what it
-- does not list, and the caller says what it makes of that: another sync
-- would meet the same.
refuseChangedBalances :: (MonadIO m, HwNetwork n) => Config -> Store n -> Pool n -> Store.BlockData n -> [Store.Balance n] -> ExceptT Failure m ()
refuseChangedBalances cfg store pool best unmatched =
  unless (null unmatched) $ do
    now <- fromStore $ storeBalances store ((.address) <$> unmatched)
    agreedAnswers cfg store pool best $ balancesUnchanged unmatched now

{- The balances -}

-- | Refuse an answer about other addresses than the ones asked, or about
-- fewer. A store that lies could otherwise reach the rows of another
-- account, or plant coins at an address of nobody's; one that answers
-- about fewer has lost some.
answeredAbout :: [Address n] -> [Store.Balance n] -> Either String ()
answeredAbout asked bals
  | sort ((.address) <$> bals) /= sort asked = Left "The store answered about other addresses than the ones asked"
  | otherwise = Right ()

-- | The balances of the addresses an incremental sync looks at. These are
-- the balances that differ from the stored ones. They are also the
-- balances of the addresses given, whatever those balances are. The
-- addresses given are those the transactions in the mempool touch
-- ('mempoolAddresses'). A balance of an address not stored counts as
-- changed.
--
-- The stored balance alone misses a replacement that leaves it as it was.
-- Such a replacement pays an address what the transaction it replaces
-- paid, or spends the same coin and nothing else from it. A fee bump of a
-- payment between two portfolios does this to the address paid. The sync
-- would mark the transaction replaced dead, and never see the
-- replacement. Looking at every address would catch it too, but would ask
-- the store about thousands of addresses on every sync. Only an
-- unconfirmed transaction can be replaced without a reorganisation, and a
-- reorganisation makes the sync look at every address anyway.
balancesToLookAt :: Set (Address n) -> [Store.Balance n] -> Map (Address n) AddressBalance -> [Store.Balance n]
balancesToLookAt inMempool sBals aMap = filter lookAt sBals
  where
    lookAt s = s.address `Set.member` inMempool || changed s
    changed s = case Map.lookup s.address aMap of
      Nothing -> True
      Just b ->
        s.txs /= addrBalanceTxs b
          || s.confirmed.get /= addrBalanceConfirmed b
          || s.unconfirmed.get /= addrBalanceUnconfirmed b
          || s.utxo /= addrBalanceCoins b

-- | The balances of the addresses, their confirmed and unconfirmed
-- amounts added up from the coins given, which are all the coins of these
-- addresses ('listCoins').
--
-- The store splits a balance the same way, by the blocks it has when it
-- answers: the sums of the unspent outputs in a block and in the mempool.
-- A coin in a block that came during the sync is confirmed there, and
-- unconfirmed for the sync ('storeAsOf'). Added up here, the balance of an
-- address agrees with its coins and with its history. The counts and the
-- amount received stay those of the store: they are the same either way.
balancesFromCoins :: [Store.Unspent n] -> [Store.Balance n] -> [Store.Balance n]
balancesFromCoins unspents bals =
  [ Store.Balance bal.address (heldBy bal confirmed) (heldBy bal unconfirmed) bal.utxo bal.txs bal.received
  | bal <- bals
  ]
  where
    (confirmed, unconfirmed) = both byAddress (partition (Store.confirmed . (.block)) unspents)
    byAddress coins = Map.fromListWith (<>) [(addr, coin.value) | coin <- coins, Just addr <- [coin.address]]
    heldBy bal = Map.findWithDefault mempty bal.address
    both f = bimap f f

-- | What a sync keeps of the transactions it fetched, once it stored
-- their summaries ('storeFetched'): what the rest of the sync needs, and
-- nothing of the transactions themselves. Each batch gives one, which
-- the sync adds up.
--
-- The fields are strict, and so are the sets: a value of this type
-- evaluated holds no part of the answer of the store. A lazy field would
-- keep the whole answer it was made from alive, and the sync would hold
-- every transaction it fetched until its end, as it did before.
data Fetched n = Fetched
  { -- | The transactions the store returned that it does not report
    -- deleted ('aliveIds'), for 'deadTransactions'
    fetchedAlive :: !(Set TxHash),
    -- | The heights of the blocks that got a summary, which take their
    -- turns again ('Haskoin.Wallet.Database.TxInfo.orderBlock')
    fetchedHeights :: !(Set BlockHeight),
    -- | How many summaries were written or changed
    fetchedUpdated :: !Int,
    -- | The addresses of the pool that the sync counted without one of
    -- the transactions ('missedAddresses')
    fetchedMissed :: !(Set (Address n))
  }

instance Semigroup (Fetched n) where
  Fetched alive heights updated missed <> Fetched alive' heights' updated' missed' =
    Fetched (alive <> alive') (heights <> heights') (updated + updated') (missed <> missed')

instance Monoid (Fetched n) where
  mempty = Fetched Set.empty Set.empty 0 Set.empty

-- | Fetch the transactions of a batch from the store, check them, and
-- store the summary of each one alive, before the next batch is asked.
--
-- A decoded transaction of the store takes some twenty times its JSON,
-- and the first sync of a wallet with a long history fetches thousands.
-- The sync held all of them before, and stored the first summary once
-- the last transaction came: a store that lies, or an honest one, made
-- the memory grow without a bound. Now it holds one answer at a time,
-- and keeps only what the type t'Fetched' holds, evaluated before the
-- next question.
--
-- A batch whose answer passes 'answerLimit' ('TxsTooLarge') is asked
-- again in two halves, each half the same way, down to one transaction,
-- whose answer too large fails the sync. A hundred honest transactions
-- of some 4000 outputs each pass the limit together. Each half is
-- checked and stored before the next half is asked, so a store that lies
-- and answers just under the limit for each transaction still makes hw
-- hold no more than one answer.
--
-- Every summary is written in the savepoint of the sync of the pool
-- ('syncEach'), so an answer refused for a later batch undoes the
-- summaries of the batches before it too.
--
-- The function given says which addresses the sync counted without a
-- transaction ('missedAddresses').
storeFetched :: (MonadUnliftIO m, HwNetwork n) => Store n -> Pool n -> Map (Address n) PoolPath -> (TxHash -> TxSummary n -> Set (Address n)) -> [TxHash] -> ExceptT Failure (DB m) (Fetched n)
storeFetched store pool addrPaths missed batch = do
  answer <- liftIO $ runExceptT (storeTransactions store batch)
  case answer of
    Left (TxsTooLarge _)
      | _ : _ : _ <- batch -> do
          let (front, back) = splitAt (length batch `div` 2) batch
          before <- storeFetched store pool addrPaths missed front
          after <- storeFetched store pool addrPaths missed back
          return $! before <> after
    Left failure -> throwError (txsFailed failure)
    Right txs -> storeAnswer store pool addrPaths missed batch txs

-- | Check the transactions the store gave for the ones asked, and store
-- the summary of each one alive ('storeFetched')
storeAnswer :: (MonadUnliftIO m, HwNetwork n) => Store n -> Pool n -> Map (Address n) PoolPath -> (TxHash -> TxSummary n -> Set (Address n)) -> [TxHash] -> [Store.Transaction n] -> ExceptT Failure (DB m) (Fetched n)
storeAnswer store pool addrPaths missed batch txs = do
  refusedAnswer store $ askedFor batch txs
  refusedAnswer store $ mapM_ possibleTransaction txs
  -- Each transaction with its summary and the raw transaction to keep
  let stored =
        [ (tx, summary, rawToKeep tx.block summary (Store.transactionData tx))
        | tx <- txs,
          not tx.deleted,
          let summary = storeSummary addrPaths tx
        ]
  refusedAnswer store $ sequence_ [hashedAs tx.txid raw | (tx, _, Just raw) <- stored]
  updated <- lift $ forM stored $ \(tx, summary, rawM) ->
    repsertSummary pool tx.txid tx.block (storeTime tx.timestamp) summary rawM
  return $!
    Fetched
      { fetchedAlive = aliveIds txs,
        fetchedHeights = Set.fromList [height | (tx, _, _) <- stored, Store.BlockRef height _ <- [tx.block]],
        fetchedUpdated = length (filter id updated),
        fetchedMissed = Set.unions [missed tx.txid summary | (tx, summary, _) <- stored]
      }

-- | The ids of the transactions the store returned that it does not
-- report deleted
aliveIds :: [Store.Transaction n] -> Set TxHash
aliveIds txs = Set.fromList [tx.txid | tx <- txs, not tx.deleted]

-- | Refuse a transaction the store returned without being asked for it:
-- it would enter the history of the account
askedFor :: [TxHash] -> [Store.Transaction n] -> Either String ()
askedFor asked txs =
  case [tx.txid | tx <- txs, tx.txid `Set.notMember` Set.fromList asked] of
    [] -> Right ()
    tid : _ -> Left ("The store returned a transaction it was not asked for: " <> cs (txHashToHex tid))

-- | Refuse a transaction the store reports with a figure that no
-- transaction has: a weight of 0, by which the fee rate of its summary
-- would divide, or a time past 4294967295 (2^32 - 1), the latest that a
-- block header can hold. The time of a transaction is that of its block,
-- or when the store saw it. hw keeps it, and the clock of the computer
-- cannot show a time as far as 2^63: every listing of the history would
-- fail on it.
possibleTransaction :: Store.Transaction n -> Either String ()
possibleTransaction tx
  | tx.weight == 0 = Left ("The store reports a weight of 0 for the transaction " <> named)
  | tx.timestamp > fromIntegral (maxBound :: Word32) = Left ("The store reports the time " <> show tx.timestamp <> " for the transaction " <> named <> ", later than any block can be mined")
  | otherwise = Right ()
  where
    named = cs (txHashToHex tx.txid)

-- | Refuse a raw transaction that does not hash to the id the store
-- lists it under. The sync keeps the raw transaction of an unconfirmed
-- payment of the pool as the store reports its inputs and outputs
-- ('rawToKeep'), and may send it again under that id ('resumeDropped').
-- The label and the tags of the payment then follow the id.
hashedAs :: TxHash -> Tx n -> Either String ()
hashedAs tid raw
  | txHash raw /= tid = Left ("The store reports inputs and outputs for the transaction " <> cs (txHashToHex tid) <> " that do not hash to that id")
  | otherwise = Right ()

-- | Every transaction the store lists for each address that has any: as
-- many as it counts in the balance, which a listing cut short would not
-- match. The addresses are not listed together in one request, because the
-- store would merge a transaction listed under two of them into one and
-- the counts could no longer be checked; the listings are asked in
-- parallel instead, as many at a time as the configuration allows. The
-- balances that do not match first go to the action given, which refuses
-- those that changed since ('refuseChangedBalances').
listTxs :: (MonadUnliftIO m, HwNetwork n) => Config -> Store n -> Tell -> ([Store.Balance n] -> ExceptT Failure (DB m) ()) -> [Store.Balance n] -> ExceptT Failure (DB m) [(Store.Balance n, [Store.TxRef])]
listTxs cfg store tell stillCounted bals = do
  let used = filter ((/= 0) . (.txs)) bals
  listings <- fromStore $ zip used <$> countedInParallel tell ListingTransactions (configParallelRequests cfg) [storeAddressTxs store bal.address (fromIntegral bal.txs) | bal <- used]
  let unmatched = [listing | listing@(bal, refs) <- listings, genericLength refs /= bal.txs]
  stillCounted (fst <$> unmatched)
  forM_ unmatched $ \(bal, refs) ->
    refusedAnswer store $
      Left ("The store counts " <> show bal.txs <> " transactions for " <> addrToString bal.address <> " but listed " <> show (length refs))
  return listings

{- The summaries -}

-- | What to fetch in full, from the summaries known with their blocks, the
-- stored balances and the listings of the addresses looked at: the listed
-- transactions that are new or whose block changed; the unconfirmed
-- summaries, whose transactions may have been confirmed, replaced or
-- dropped since the last sync; and every transaction of an address that
-- has transactions for the first time. A summary is built with the
-- addresses the wallet knows at the time, so a transaction that also paid
-- an address generated later, say a batch payout from someone deriving the
-- public key, shows that output as somebody else's until it is rebuilt.
transactionsToFetch :: Map TxHash Store.BlockRef -> Map (Address n) AddressBalance -> [(Store.Balance n, [Store.TxRef])] -> [TxHash]
transactionsToFetch known addrBals listings = nubOrd $ changed <> unconfirmed <> firstSeen
  where
    changed = [r.txid | (_, refs) <- listings, r <- refs, Map.lookup r.txid known /= Just r.block]
    unconfirmed = [tid | (tid, ref) <- Map.toList known, not (Store.confirmed ref)]
    storedCount bal = maybe 0 addrBalanceTxs $ Map.lookup bal.address addrBals
    firstSeen = [r.txid | (bal, refs) <- listings, storedCount bal == 0, r <- refs]

-- | The live transactions that are gone from the store: those fetched that
-- the store reports deleted or does not return, replaced, dropped from the
-- mempool or left out by a reorganisation; and, when the sync looked at
-- every address, those no address lists any more, since a reorganisation
-- may remove a confirmed transaction without a trace in the addresses it
-- touched. A payment of the pool among them that the network may still
-- take is made pending again ('resumeDropped'). The summaries of the
-- others are marked dead and kept, for the history, and are no longer
-- live: a transaction the store lists again later is fetched and comes back
-- to life. The transactions fetched are given by their ids, and those the
-- store returned alive by theirs ('aliveIds').
deadTransactions :: Bool -> Set TxHash -> [TxHash] -> Set TxHash -> [Store.TxRef] -> [TxHash]
deadTransactions everything live fetched alive listed = nubOrd $ gone <> vanished
  where
    gone = [tid | tid <- fetched, tid `Set.notMember` alive, tid `Set.member` live]
    stillListed = Set.fromList $ (.txid) <$> listed
    vanished = [tid | everything, tid <- Set.toList live, tid `Set.notMember` stillListed]

-- | Read again the live transactions that a sync found gone from the store
-- ('deadTransactions'), in a reading that misses nothing ('readSteadily'),
-- and refuse the store when it has one of them after all. The sync is about
-- to mark each of them dead, or to make it pending again
-- ('resumeDropped').
--
-- These are the transactions the sync goes by the silence of the store
-- for: the store does not return them, and the sync concludes that they
-- left the network. A store whose mempool is short for a moment is silent
-- about transactions that are still there, and it may have said that it
-- lacked nothing up to a second after it began to lack some. Marked dead,
-- such a transaction would show the coins it spends as unspent again,
-- until the next sync.
--
-- The reading takes a little over two seconds. A sync that finds nothing
-- gone concludes nothing from a silence: it asks nothing here, and takes no
-- more time. A transaction that a short mempool hides from it is new to the
-- wallet, and the next sync brings it.
--
-- A transaction that the store has, and that has no address of the pool,
-- does not refuse the store. Only a damaged row of the database makes the
-- wallet hold one, and a full sync must get past it.
--
-- Every sync that takes a transaction for gone comes through here: an
-- incremental sync, a full one, the sync that follows a sending, the syncs
-- of recover, and the sync that finds a payment replaced by another one.
stillGone :: (HwNetwork n, MonadUnliftIO m) => Store n -> Map (Address n) PoolPath -> [TxHash] -> ExceptT Failure (DB m) ()
stillGone store addrPaths gone =
  unless (null gone) $ do
    txs <- fromStore $ readSteadily store (transactionsOf store gone)
    refusedAnswer store $
      unless (Set.null (aliveIds (filter touchesPool txs))) $
        Left
          "The store did not have a transaction of the wallet, and a moment later it had it. \
          \Try again in a few minutes"
  where
    touchesPool tx = any (`Map.member` addrPaths) (mapMaybe (.address) tx.inputs <> mapMaybe (.address) tx.outputs)

-- | Make pending again, marked as sent, the payments of the pool among
-- the transactions the sync found gone from the store, and return their
-- ids. The sync marks the others dead.
--
-- The store mirrors the mempool of one node. A node drops an unconfirmed
-- transaction when its mempool is full, when the transaction is too old,
-- or when the node stops without saving its mempool. Other nodes may
-- still hold the transaction, and a miner may confirm it. Before, the
-- sync marked such a payment dead and freed its coins, and a user who
-- paid again from them could pay twice. Now the payment holds its coins
-- as any payment that was sent does, and 'syncPending' sends it again, in
-- this same sync.
--
-- A payment is made pending again when all of this holds. Any other
-- transaction is dead, as before.
--
-- * Its summary keeps its raw transaction ('droppedPayment'): it was
--   unconfirmed, and it spends a coin of the pool. A confirmed
--   transaction that a reorganisation left out is not sent again from
--   here: the store lists it again when the network still has it. A
--   payment received is the payer's to send again.
--
-- * The wallet holds no pending transaction with its nosigHash. A payment
--   that two portfolios pay is pending in the first one synced, and dead
--   in the other until the store lists it again.
--
-- * No other transaction spends its coins, neither one the store lists
--   nor one the wallet sent and still holds, and the wallet knows every
--   transaction it spends from ('droppedParents'). One that another
--   transaction replaced stays dead, and txs names what replaced it.
--
-- * It reads as a transaction of the pool, with valid signatures
--   ('pendingAgain').
--
-- The store is asked once, about the transactions all these payments
-- spend from, and not at all when there is no such payment. A payment
-- comes before one that spends its change ('spendersLast'), so that the
-- second finds the first among the pending transactions.
--
-- A summary that does not read stops an incremental sync, as any row
-- does. A full sync takes it for a summary without a raw transaction, by
-- the rule of 'seenChain': it must get through whatever the database
-- holds.
resumeDropped :: (MonadUnliftIO m, HwNetwork n) => Store n -> Pool n -> Bool -> [TxHash] -> ExceptT Failure (DB m) [TxHash]
resumeDropped store pool full gone = do
  dropped <- catMaybes <$> mapM (kept . droppedPayment pool) gone
  if null dropped
    then return []
    else do
      listed <- fromStore $ transactionsOf store $ nubOrd (concatMap spentBy dropped)
      map idOf <$> filterM (resume listed) (spendersLast idOf spentBy dropped)
  where
    idOf payment = txHash payment.droppedTx
    spentBy payment = parentIds payment.droppedTx
    kept row
      | full = either (const Nothing) id <$> lift (runExceptT row)
      | otherwise = row
    -- Each payment sees the rows of those made pending before it
    resume listed payment = do
      heldM <- lookupPendingTx (nosigHash payment.droppedTx)
      sent <- map txOf . filter (.pendingTxOnline) <$> pendingOn pool.poolNetwork
      case (heldM, droppedParents listed sent payment.droppedTx) of
        (Nothing, Just parents) -> pendingAgain pool payment parents
        _ -> return False

{- The coins and their raw transactions -}

-- | The coins of the addresses of a pool the sync looks at, all of them:
-- the store must list as many as it counts in their balances. The
-- balances of the addresses that hold other coins than the store counted
-- first go to the action given, which refuses those that changed since
-- ('refuseChangedBalances').
--
-- An address whose coins add up to another amount, while the store still
-- counts the same, does not fail the sync: the pool goes by the coins
-- ('balancesFromCoins').
listCoins :: (MonadIO m, HwNetwork n) => Store n -> ([Store.Balance n] -> ExceptT Failure m ()) -> [Store.Balance n] -> ExceptT Failure m [Store.Unspent n]
listCoins store stillCounted lookedAt = do
  let counted = sum $ (.utxo) <$> lookedAt
  unspents <- fromStore $ storeUnspents store ((.address) <$> lookedAt)
  stillCounted (heldOtherwise unspents lookedAt)
  when (fromIntegral (length unspents) /= counted) $
    refusedAnswer store $
      Left ("The store counts " <> show counted <> " coins for the addresses to update but listed " <> show (length unspents))
  return unspents

-- | Store the coins listed for the addresses of a pool the sync looks at
-- ('listCoins'), and the raw transactions they come from, which signing
-- needs. A raw transaction never changes, so the ones already stored are
-- not fetched again. A full sync checks them instead, and fetches those
-- that went wrong in the database. The raw
-- transactions are stored first, each the one asked for
-- ('rawTransactions'), so that every coin has its own. A coin its
-- transaction does not pay as the store reports it is refused before any
-- coin is stored ('checkListedCoins'): its value is what the views show
-- and what the builders count on. Each account of the pool then
-- takes the coins at its own addresses.
syncCoins :: (MonadUnliftIO m, HwNetwork n) => Store n -> Pool n -> Bool -> [Store.Balance n] -> [Store.Unspent n] -> ExceptT Failure (DB m) Refreshed
syncCoins store pool full lookedAt unspents = do
  let net = pool.poolNetwork
      lookedAtAddrs = (.address) <$> lookedAt
      parents = nubOrd $ (.outpoint.hash) <$> unspents
  wanted <- lift $ if full then unsoundRawTxs net parents else missingRawTxs parents
  rawTxs <- fromStore $ rawTransactions store wanted
  lift $ forM_ rawTxs insertRawTx
  refusedAnswer store =<< checkListedCoins unspents
  -- Each coin takes the time of the summary of its transaction, which the
  -- sync stored before. The store lists that transaction under the
  -- address of the coin, so the summary is there. A coin without one
  -- takes the time hw learns of it.
  times <- lift $ transactionTimes pool parents
  now <- liftIO getCurrentTime
  let timeOf tid = Map.findWithDefault now tid times
  accounts <- lift $ poolAccounts pool
  fmap mconcat . forM accounts $ \(accId, acc) -> do
    own <- lift $ storedAmong lookedAtAddrs (accId, acc)
    ownAddrs <- orFail $ mapM (textToAddrE net . dBAddressAddress) own
    -- A set, as a first sync looks at thousands of addresses
    let ownSet = Set.fromList ownAddrs
    refreshCoins net accId timeOf ownAddrs [coin | coin <- unspents, maybe False (`Set.member` ownSet) coin.address]

-- | Drop the raw transactions no coin needs any more. A raw transaction is
-- kept while a coin comes from it: the parents of the coins that are gone
-- and the transactions just retired are dropped, unless one of their
-- outputs is still a coin of the wallet, change for instance. A full sync
-- looks at every raw transaction instead, which also cleans up after the
-- versions of hw that kept them all.
pruneRawTxs :: (MonadUnliftIO m) => Bool -> Refreshed -> [TxHash] -> ExceptT Failure (DB m) ()
pruneRawTxs full refreshed retired
  | full = void dropOrphanRawTxs
  | otherwise = do
      goneParents <- orFail $ mapM (fmap (.hash) . coinOutpoint) refreshed.deletedCoins
      void $ lift $ dropRawTxsWithoutCoins $ nubOrd $ goneParents <> retired

{- The pending transactions -}

-- | What a sync did with the pending transactions of a pool
-- ('syncPending')
data Resending = Resending
  { -- | How many were sent again, and are listed by the store since
    listedAgain :: !Natural,
    -- | Those the store did not publish again, each with what it said
    refusedAgain :: ![(TxHash, String)],
    -- | Those the store took again and does not list, each with what hw
    -- knows of that
    takenNotListed :: ![(TxHash, String)],
    -- | How many are in conflict
    nowInConflict :: !Natural,
    -- | The ids of those retired: the network has them
    nowRetired :: ![TxHash]
  }

-- | The pending transactions of the pool after a sync, given the
-- transactions the store listed. A signed one the store lists has reached
-- the network and is retired, and so is one the history holds from an
-- earlier sync, and one the network has under another id
-- ('recordStanding'). An incremental sync lists only what changed, so a
-- transaction the history held before it became pending was never listed
-- again: importtx took the signed file of a payment the network had, and
-- the row stayed until a full sync. importtx now refuses such a file;
-- a row it took before stays retired here. Each takes its label to the id the network has it
-- under. The store is asked whether the others can still spend their
-- coins, and those that cannot are counted for the user. One the user sent
-- that the store does not list is sent again, unless it is in conflict,
-- which the network would refuse: nodes forget unconfirmed transactions,
-- and the store may never have accepted it. That goes for a payment the
-- sync just made pending again ('resumeDropped'), which is sent again in
-- the same sync. The transactions are sent in the order they spend from
-- each other ('spendersLast'): no node takes a payment before the one
-- whose change it spends. A signed one the user has not sent is left
-- alone.
--
-- The store may answer that it did not publish a transaction sent again
-- ('NotPublished'): the fee no longer passes, for instance. That is the
-- fate of one transaction and no failure of the store, so the sync goes
-- on and keeps what it read. The transaction stays pending, and the user
-- is told what the store said. A store that gives no such answer has
-- failed, as on any other question, whether it can have taken the
-- transaction or not ('PublishFailure'): the transaction is marked as
-- sent already, and the next sync looks for it.
--
-- A store that took a transaction lists it a moment later, once it
-- has heard of it from its node. So a transaction counts as sent again
-- only once the store lists it ('listedSoon'), as for broadcast. One the
-- store took and does not list in that time is told to the user apart,
-- as sent again and not listed ('notAccepted'): the network may have it.
-- All of them share one wait.
--
-- The first store tells the steps of the sync as it is asked, and the
-- second is the same store without that. The wait asks the second, so
-- that the status line goes on saying that a transaction is sent again:
-- asked through the first, it would say that transactions are fetched.
syncPending :: (MonadUnliftIO m, HwNetwork n) => Store n -> Store n -> Pool n -> Set TxHash -> ExceptT Failure (DB m) Resending
syncPending store plainStore pool seen = do
  held <- pendingTxs pool
  inHistory <- filterM (fmap isJust . liveSummary pool . txHash . txOf) (filter (isSigned . txOf) held)
  let known = seen <> Set.fromList (txHash . txOf <$> inHistory)
      reached p = isSigned (txOf p) && txHash (txOf p) `Set.member` known
      (listed, waiting) = partition reached held
  (elsewhere, conflicted) <- recordStanding store waiting
  let done = [(p, txHash (txOf p)) | p <- listed] <> elsewhere
      settled = Set.fromList (pendingTxKey <$> (fst <$> elsewhere) <> conflicted)
      -- A payment goes before one that spends its change, which no node
      -- takes without it
      resend = spendersLast txHash parentIds [txOf p | p <- waiting, p.pendingTxOnline, pendingTxKey p `Set.notMember` settled]
  lift $ forM_ done $ uncurry retirePendingTx
  handed <- forM resend sendAgain
  back <- fromStore $ listedSoon plainStore (rights handed)
  return
    Resending
      { listedAgain = fromIntegral (length back),
        refusedAgain = lefts handed,
        takenNotListed = [(txid, notAccepted) | txid <- rights handed, txid `notElem` back],
        nowInConflict = fromIntegral (length conflicted),
        nowRetired = txHash . txOf . fst <$> done
      }
  where
    -- The id of the transaction once the store took it, or the
    -- transaction with what the store said when it did not publish it
    sendAgain tx = do
      answer <- liftIO $ runExceptT (storePublish store tx)
      case answer of
        Right () -> return (Right (txHash tx))
        Left (NotPublished why) -> return (Left (txHash tx, why))
        Left failure -> throwError (publishFailed failure)

-- | Ask the store where the pending transactions stand: about the
-- transactions their coins come from, and, when another transaction spends
-- one of those coins, about that transaction too. One whose coins a
-- transaction with its nosigHash spends is on the network under another
-- id, its signatures changed: re-encoded by a miner, or made by another
-- signer, and sent from elsewhere. The others get their conflict recorded
-- ('conflictedInputs'), true or false every time: a transaction whose
-- rival has left the network, dropped or undone by a reorganisation, can
-- be sent again. Without pending transactions the store is not asked, and
-- without a rival it is asked once. Returns those on the network under
-- another id, each with that id, and those in conflict.
--
-- A pending transaction is also in conflict when a coin it spends comes
-- from a transaction that the store does not return and that the pool
-- holds dead ('deadAmong'). The store forgets a transaction that a
-- reorganisation replaced, so it reports nothing of it, and what it does
-- not report proves nothing by itself. The pool has the evidence: it had
-- the transaction from the store, and a sync saw it go. The sync marks the
-- dead summaries before it comes here, so the one that finds a transaction
-- gone also finds what was to spend its coins in conflict. The flag is
-- set again at every sync, and goes when the transaction is back.
recordStanding :: (MonadUnliftIO m) => Store n -> [PendingTx n] -> ExceptT Failure (DB m) ([(PendingTx n, TxHash)], [PendingTx n])
recordStanding _ [] = return ([], [])
recordStanding store held = do
  parents <- fromStore $ transactionsOf store $ nubOrd (concatMap (parentIds . txOf) held)
  let rivalsOf p = rivalSpenders parents (txOf p)
      rivals = nubOrd (concatMap rivalsOf held)
  rivalTxs <- if null rivals then return [] else fromStore (transactionsOf store rivals)
  let rivalNosigHashes = Map.fromList [(rival.txid, nosigHash (Store.transactionData rival)) | rival <- rivalTxs, not rival.deleted]
      -- The id of the rival that is this very transaction, signed otherwise
      anotherId p = find (\rival -> Map.lookup rival rivalNosigHashes == Just (nosigHash (txOf p))) (rivalsOf p)
      elsewhere = [(p, networkId) | p <- held, Just networkId <- [anotherId p]]
      others = [p | p <- held, isNothing (anotherId p)]
      -- A replacement spends the coins of the transactions it replaces, as
      -- long as those are not in a block
      unconfirmedRivals = Set.fromList [rival.txid | rival <- rivalTxs, not rival.deleted, not (Store.confirmed rival.block)]
      replacing p = Set.fromList p.pendingTxData.txSignDataReplaces `Set.intersection` unconfirmedRivals
      answered = Set.fromList ((.txid) <$> parents)
  conflicted <- flip filterM others $ \p -> do
    let unanswered = filter (`Set.notMember` answered) (parentIds (txOf p))
    gone <- lift $ deadAmong p.pendingTxPool unanswered
    let inConflict = not (null (conflictedInputs parents (replacing p) (txOf p))) || not (Set.null gone)
    lift $ setPendingTxConflicted p inConflict
    return inConflict
  return (elsewhere, conflicted)

-- | The transaction of a pending transaction
txOf :: PendingTx n -> Tx n
txOf p = p.pendingTxData.txSignDataTx

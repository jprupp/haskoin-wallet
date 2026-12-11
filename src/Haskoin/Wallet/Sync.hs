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
-- The networks the configuration hides are worked on as the others are.
-- Hiding a network keeps it out of the answers, not out of the work
-- ("Haskoin.Wallet.Config"). This module reports every network, hidden or
-- not, and the commands leave the hidden ones out of what they answer.
module Haskoin.Wallet.Sync where

import Conduit (MonadUnliftIO)
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader (MonadIO (..), MonadTrans (lift))
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (lefts, rights)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find, genericLength, nub, partition, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Data.Word (Word64)
import Haskoin
import qualified Haskoin.Store.Data as Store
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
import Haskoin.Wallet.Keys (AccountKind (..), ForeignKind, PublicSeed (..), accountDeriv, foreignAddress, foreignDeriv, keyAddress, kindName, networkForeignKinds, seedPortfolioKeys)
import Haskoin.Wallet.Store
import Haskoin.Wallet.Sync.Status
import Haskoin.Wallet.Ticks (switchHeight)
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
type ScanQuestion m = String -> ExceptT String m Bool

-- | Who watches a sync or a search: the user on the terminal, or a test
data Watcher m = Watcher
  { -- | What decides at a limit
    question :: ScanQuestion m,
    -- | Where the steps go, for the line of "Haskoin.Wallet.Sync.Status"
    status :: Status
  }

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
scanChain :: (MonadIO m) => Store -> AccountKind -> XPubKey -> SoftPath -> Natural -> ChainState -> String -> Watcher m -> ExceptT String m Natural
scanChain store kind pub chain gap known place watch = do
  used <- usedChainAddresses store (Just . keyAddress kind) pub chain gap known place watch
  return $ maximum (known.chainHeld : [index + 1 | (index, _) <- used])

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
usedChainAddresses :: (MonadIO m) => Store -> (XPubKey -> Maybe Address) -> XPubKey -> SoftPath -> Natural -> ChainState -> String -> Watcher m -> ExceptT String m [(Natural, Store.Balance)]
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
      let found = reportedUsed (used - known.chainHeld) place
      goOn <- watch.question found
      unless goOn $ throwError (stoppedAt "scan" found)

-- | The error of a scan or of a search that the user stopped with a no,
-- after the report of the store the question was about. It says that
-- nothing was kept, since a user may answer no to keep what was found.
-- A user whose wallet does have that many answers yes the next time. It
-- names no command to run again: a sending asks the question of its
-- sync once the transaction is sent.
stoppedAt :: String -> String -> String
stoppedAt what reported =
  reported <> " The " <> what <> " stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time."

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
-- portfolio0 on btc". Returns how many addresses were generated.
watchGap :: (MonadUnliftIO m) => Config -> Store -> String -> DBAccountId -> Watcher (DB m) -> ExceptT String (DB m) Natural
watchGap cfg store name accId watch = do
  acc <- getAccountById accId
  let pub = accountXPubKey acc
      extend addrType = do
        used <- lift $ afterLastUsed accId addrType
        let have = fromIntegral $ dBAccountCount addrType acc
            -- Where the scan is, for the question of the limit
            place
              | have == 0 = "on the " <> chainWord addrType <> " chain of " <> name
              | otherwise = "past the " <> show have <> " " <> chainWord addrType <> (if have == 1 then " address " else " addresses ") <> name <> " has"
        next <- scanChain store (accountKind acc) pub (addrDeriv addrType) (configGap cfg) (ChainState used have) place watch
        extendChainTo accId addrType next
        return (next - have)
  (+) <$> extend AddrExternal <*> extend AddrInternal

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
searchIndexes :: (MonadIO m) => Natural -> (Natural -> Natural -> IO ()) -> (Natural -> Natural -> String) -> Watcher m -> (Natural -> ExceptT String m (Looked a)) -> ExceptT String m [a]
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
        goOn <- watch.question said
        unless goOn $ throwError (stoppedAt "search" said)
      go (index + 1) 0 found

-- | The loop of a search over the accounts of a seed of one kind on a
-- network ('searchIndexes'), which the funds at the accounts hw does not
-- hold are found with. The status line tells each account the search
-- looks at, with its network: a path alone does not tell the networks
-- apart, since m\/44'\/0' is an account of Bitcoin on both.
searchAccounts :: (MonadIO m) => Natural -> Network -> (Natural -> HardPath) -> Watcher m -> (Natural -> ExceptT String m (Looked a)) -> ExceptT String m [a]
searchAccounts accountGap net pathOf watch =
  searchIndexes
    accountGap
    (\index found -> tellSearch watch.status net (pathOf index) found)
    (\found index -> reportedPaid found net (pathOf index))
    watch

-- | What a search reports when it reaches 'accountLimit': how many
-- accounts the store reports paid, on which network, and the path of the
-- last one
reportedPaid :: Natural -> Network -> HardPath -> String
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
portfolioPaid :: (MonadIO m) => Config -> (Network -> Store) -> [Network] -> Natural -> [(Network, AccountKind, XPubKey)] -> Watcher m -> ExceptT String m (Bool, [(Network, String)])
portfolioPaid cfg storeOn networks index keys watch = go [(net, kind, key) | (net, kind, key) <- keys, net `elem` networks] []
  where
    go [] failed = return (False, reverse failed)
    go ((net, kind, key) : others) failed = do
      let place = seedAccountPlace net extDeriv (accountDeriv kind net index)
      scanned <- storeFailureApart (storeOn net) $ \store -> scanChain store kind key extDeriv (configGap cfg) newChain place watch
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
    recoveredDown :: ![(Network, String)]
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
recoverSeed :: (MonadUnliftIO m) => Config -> (Network -> Store) -> [Network] -> PublicSeed -> Natural -> Watcher (DB m) -> ExceptT String (DB m) Recovered
recoverSeed cfg storeOn networks seed portfolioGap watch = do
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
            (paid, failed) <- portfolioPaid cfg storeOn up index keys watch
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
      let pools = [portfolioPool portfolio net | portfolio <- portfolios, net <- searchedUp]
      (syncs, failedInSyncs) <- syncEach cfg storeOn pools Incremental watch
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
seedAccountPlace :: Network -> SoftPath -> HardPath -> String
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
foreignPath :: Network -> ForeignFunds -> HardPath
foreignPath net funds = foreignDeriv (foreignKind funds) net (foreignIndex funds)

-- | The funds of a seed at the accounts of a foreign kind on a network,
-- found as 'recoverSeed' finds the accounts hw holds: account
-- after account from index 0, each paid when a receiving address within
-- the gap was used, the search over after the gap of accounts in a row
-- without one, and the question asked after every 'accountLimit'
-- accounts found. The change chain of an account found is scanned too,
-- so that the balance is the whole of it.
foreignFundsOfKind :: (MonadIO m) => Config -> Store -> ForeignKind -> Network -> PublicSeed -> Natural -> Watcher m -> ExceptT String m [ForeignFunds]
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
            return $ Paid (ForeignFunds kind index (genericLength bals) (sum [bal.confirmed + bal.unconfirmed | bal <- bals]))
  where
    usedOn index key chain =
      usedChainAddresses store (foreignAddress kind net) key chain (configGap cfg) newChain (seedAccountPlace net chain (foreignDeriv kind net index)) watch

-- | The funds of a seed on a network at the accounts of every foreign kind
-- the network has, in the order of the kinds and of their indices
foreignFunds :: (MonadIO m) => Config -> Store -> Network -> PublicSeed -> Natural -> Watcher m -> ExceptT String m [ForeignFunds]
foreignFunds cfg store net seed accountGap watch =
  concat <$> forM (networkForeignKinds net) (\kind -> foreignFundsOfKind cfg store kind net seed accountGap watch)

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
    -- | How many summaries the sync stored, wrote again or marked dead. A
    -- transaction marked dead counts too, since txs then shows it dead.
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
    -- ('Haskoin.Wallet.Store.notListedAgain'). They stay pending too,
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
    syncedNotServed :: ![Network],
    syncedDown :: ![(Network, String)]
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
syncPools :: (MonadUnliftIO m) => Config -> (Network -> Store) -> [Pool] -> SyncMode -> Watcher (DB m) -> ExceptT String (DB m) Synced
syncPools cfg storeOn pools mode watch = do
  served <- liftIO $ servedNetworks (networkHost cfg) (checkingHealth (watch.status "sync") storeOn) networks
  -- With no network to sync, the refusal names the networks hw shows
  unless (null pools) $ liftEither $ requireSomeNetwork served {servedNot = onShownNetworks cfg id (servedNot served)}
  (results, failed) <- syncEach cfg storeOn [pool | pool <- pools, pool.poolNetwork `elem` servedUp served] mode watch
  return (Synced results (servedNot served) (servedDown served <> failed))
  where
    -- Network has no Ord instance, so the networks are told apart by name
    networks = nubOrdOn (.name) ((.poolNetwork) <$> pools)

-- | Sync the pools in their order, each with the store of its network, and
-- each in a savepoint of its own ('undoneIfRefused'). When the store of a
-- network fails during the sync of a pool ('storeFailureApart'), the
-- sync of that pool is undone alone, and the other pools of the network
-- are not synced: the store is down. The syncs of the pools before stay,
-- and the other networks go on. Any other failure fails the whole sync,
-- as the user who answers no to a question means it to. Returns the
-- syncs, and each network whose store failed with the failure, in the
-- order they failed.
syncEach :: (MonadUnliftIO m) => Config -> (Network -> Store) -> [Pool] -> SyncMode -> Watcher (DB m) -> ExceptT String (DB m) ([SyncRes], [(Network, String)])
syncEach cfg storeOn pools mode watch = go pools [] []
  where
    go [] done failed = return (reverse done, reverse failed)
    go (pool : rest) done failed
      | pool.poolNetwork `elem` (fst <$> failed) = go rest done failed
      | otherwise = do
          outcome <- storeFailureApart (storeOn pool.poolNetwork) $ \store ->
            undoneIfRefused (sync cfg store pool mode watch)
          case outcome of
            Right result -> go rest (result : done) failed
            Left failure -> go rest done ((pool.poolNetwork, failure) : failed)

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
-- The sync also settles where txs lists each transaction (the type
-- t'Haskoin.Wallet.Database.TxInfo.Standing'). A summary is stored at the
-- position of its transaction in its block. Once the summaries are stored,
-- the transactions of each block that got one take their turns again
-- ('Haskoin.Wallet.Database.TxInfo.orderBlock'), since a block of Bitcoin
-- Cash may put a transaction before one it spends from. A transaction found
-- dead stays where txs listed it when the pool last saw it alive
-- ('lastSeenAlive').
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
sync :: (MonadUnliftIO m) => Config -> Store -> Pool -> SyncMode -> Watcher (DB m) -> ExceptT String (DB m) SyncRes
sync cfg plainStore pool mode watch = do
  let net = pool.poolNetwork
      full = mode /= Incremental
  place <- poolPlace pool
  naming <- lift walletNaming
  accounts <- lift $ poolAccounts pool
  -- The questions to these stores tell the steps of the sync
  let tell = watch.status (poolLabel naming place)
      store = tellingStore tell plainStore
  scanStore <- liftIO $ scanningStore tell plainStore
  fromStore $ checkHealth store
  -- The best block is taken before anything else, so that a block found
  -- during the sync is caught up with on the next one rather than missed
  best <- fromStore $ storeBestBlock store
  seen <- seenChain cfg store pool mode best
  -- A full sync looks at everything anyway
  let everything = full || seen.chainMoved
  found <- sum <$> forM accounts (\(accId, acc) -> watchGap cfg scanStore (accountPlaceName naming place acc) accId watch)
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
  -- Each account takes the balances of its own addresses
  synced <- forM accounts $ \(accId, _) -> do
    updateAddressBalances net accId lookedAt
    lift $ updateAccountBalances accId
  -- Their transactions, and the summaries to store or to mark dead
  listings <- listTxs cfg store net tell lookedAt
  let listed = concatMap snd listings
  (toFetch, live) <-
    if full
      then (,) (nubOrd ((.txid) <$> listed)) <$> liveTxids pool
      else do
        known <- txInfoBlockRefs pool
        return (transactionsToFetch known addrBals listings, Map.keysSet known)
  txs <- fromStore $ storeTransactions store toFetch
  refusedAnswer store $ askedFor toFetch txs
  refusedAnswer store $ mapM_ weighed txs
  let stored = filter (not . (.deleted)) txs
  updated <- lift $ forM stored $ \tx ->
    repsertSummary pool tx.txid tx.block (storeTime tx.timestamp) (storeSummary net addrPaths tx)
  -- A transaction that died in the mempool stands at the block the pool
  -- had reached when it was last seen alive, at the sync before this one
  let dead = deadTransactions everything live toFetch txs listed
  lift $ forM_ dead $ markTxInfoDead pool seen.lastSeenAlive
  -- The transactions of each block that got one take their turns again,
  -- now that every summary of this sync is stored. The dead ones are
  -- marked first: a full sync has then written or marked dead every
  -- summary, so a live one that does not read cannot stop it here.
  forM_ (nubOrd [height | Store.BlockRef height _ <- (.block) <$> stored]) $ orderBlock pool
  when full $ lift $ dropUnreadableDead pool
  -- The coins, the pending transactions and the raw transactions
  refreshed <- syncCoins store pool full lookedAt
  resending <- syncPending store plainStore pool (Set.fromList $ (.txid) <$> listed)
  pruneRawTxs full refreshed resending.nowRetired
  switch <- chainSwitch store net mode seen best
  lift $ do
    updateBest net (headerHash best.header) best.height best.header.timestamp switch
    updateSyncedBlock pool (SyncedBlock (headerHash best.header) best.height) seen.settledNow
  -- After the best block, which matures the coins of a coinbase (the
  -- switch to one-minute blocks, stored with it, tells how many blocks)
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
        syncResTxUpdates = fromIntegral $ length (filter id updated) + length dead,
        syncResCoinUpdates = fromIntegral refreshed.refreshedCount,
        syncResLocksMoved = refreshed.movedLocks,
        syncResTokenCoins = [dBCoinValue coin | coin <- refreshed.insertedCoins, dBCoinTokens coin],
        syncResRebroadcast = resending.listedAgain,
        syncResNotPublished = resending.refusedAgain,
        syncResNotListed = resending.takenNotListed,
        syncResConflicted = resending.nowInConflict,
        syncResNewAddrs = found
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
-- sync
data ChainSeen = ChainSeen
  { -- | Whether the chain may have moved under the pool since its last
    -- sync: the block that sync reached is no longer in the main chain at
    -- its height. Balances alone do not show a reorganisation that leaves
    -- them unchanged while it moves transactions to other blocks, so the
    -- sync then looks at every address. Each pool asks about its own
    -- block: the first one to see a reorganisation moves the best block
    -- of the network past it. A pool with no block may have moved too. It
    -- was never synced, which makes every address new anyway.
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
    settledNow :: !SyncedBlock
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
  deriving (Eq, Show)

-- | How the chain of a store stands to the two blocks a pool keeps of
-- its last sync, the one it reached and its settled block, given the
-- best block of the store and the blocks it has at their heights and at
-- the height of its own settled block ('chainHeights').
--
-- The chain is refused when its main chain does not hold the settled
-- block of the pool. A reorganisation replaces the last few blocks of a
-- chain, and the sync follows one. It does not reach a hundred blocks
-- down, on Bitcoin Cash even when its blocks are a minute apart: the
-- chain finalizes a block 6,000 ticks deep, a hundred of them. A store without that block is far behind the wallet, as a new
-- store that still reads the chain, or it is on another chain, as when
-- the configuration names another server. Following it would mark dead every
-- payment of the wallet that it does not list, with nothing lost on the
-- chain. A hostile store can do the same by answering that the block is
-- there, and listing nothing: the check is against a store that is wrong,
-- not against one that lies.
--
-- A pool that was never synced keeps no block, and takes any chain. So
-- does a sync told to follow a new chain.
chainSeen :: SyncMode -> Maybe SyncedBlock -> Maybe SyncedBlock -> Store.BlockData -> [Store.BlockData] -> Either ChainRefusal ChainSeen
chainSeen mode reachedM settledM best blocks = do
  unless (mode == NewChain) $
    forM_ settledM $ \settled ->
      unless (inMainChain settled) $
        Left $
          if best.height < settled.syncedHeight
            then StoreBehind (maybe settled.syncedHeight (.syncedHeight) reachedM) best.height
            else OtherChain settled
  settled <- maybe (Left (NoBlockBelowBest settledHeight)) Right (find ((== settledHeight) . (.height)) mainChain)
  return
    ChainSeen
      { chainMoved = maybe True (not . inMainChain) reachedM,
        lastSeenAlive = maybe best.height (.syncedHeight) reachedM,
        settledNow = SyncedBlock (headerHash settled.header) settledHeight
      }
  where
    settledHeight = settledHeightBelow best.height
    mainChain = filter (.main) blocks
    inMainChain block = any (\b -> b.height == block.syncedHeight && headerHash b.header == block.syncedHash) mainChain

-- | The heights 'chainSeen' needs the blocks of the store at, each once,
-- lowest first: those of the two blocks the pool keeps, and that of the
-- settled block below the best block of the store
chainHeights :: Maybe SyncedBlock -> Maybe SyncedBlock -> Store.BlockData -> [BlockHeight]
chainHeights reachedM settledM best =
  Set.toAscList . Set.fromList $ settledHeightBelow best.height : [block.syncedHeight | Just block <- [reachedM, settledM]]

-- | The sentences of a chain that is refused, for the store at the address
-- given, on the network. They end with the sync that follows the store all the
-- same, on a line of its own, to copy. It names that network alone: one
-- command must not take a new chain on every network at once.
chainRefusalMessage :: Text -> Network -> ChainRefusal -> String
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
  where
    theStore = "The store at " <> cs host
    wayOn =
      "hw did not sync "
        <> net.name
        <> " with it. If the chain of this store is the right one, as after a test network was reset, follow it with:\n  hw sync --network "
        <> net.name
        <> " --new-chain"

-- | How the chain of the store stands to what the pool keeps of its last
-- sync ('chainSeen'), the store asked once about all the blocks that
-- takes. A chain that is refused is a failure of the store: the sync of
-- the pool ends there, and the other networks go on ('syncEach').
--
-- A block of the pool that does not read stops an incremental sync, which
-- cannot tell without it whether the chain moved. A full sync goes by
-- nothing the database holds, and stores both blocks again: it takes such
-- a block for none.
seenChain :: (MonadUnliftIO m) => Config -> Store -> Pool -> SyncMode -> Store.BlockData -> ExceptT String (DB m) ChainSeen
seenChain cfg store pool mode best = do
  reachedM <- kept (syncedBlock pool)
  settledM <- kept (settledBlock pool)
  blocks <- fromStore $ storeBlocksAtHeights store (chainHeights reachedM settledM best)
  refusedAnswer store $
    either (Left . chainRefusalMessage (hostText (networkHost cfg pool.poolNetwork)) pool.poolNetwork) Right (chainSeen mode reachedM settledM best blocks)
  where
    kept block
      | mode == Incremental = block
      | otherwise = either (const Nothing) id <$> lift (runExceptT block)

-- | The height where the chain of the store switched to one-minute blocks
-- ("Haskoin.Wallet.Ticks"), as of its best block, which the sync stores
-- with it. The one the last sync stored stands as long as that height is
-- at or below the settled block of this sync: no reorganisation reaches
-- it, and the blocks that fix the height lie below it. A full sync, a sync
-- of a new chain and a wallet that never found the switch ask the store.
chainSwitch :: (MonadUnliftIO m) => Store -> Network -> SyncMode -> ChainSeen -> Store.BlockData -> ExceptT String (DB m) (Maybe BlockHeight)
chainSwitch store net mode seen best = do
  kept <- if mode == Incremental then lift (keptSwitch net) else return Nothing
  case kept of
    Just height | height <= seen.settledNow.syncedHeight -> return (Just height)
    _ -> fromStore $ switchHeight net store best

{- The balances -}

-- | Refuse an answer about other addresses than the ones asked, or about
-- fewer. A store that lies could otherwise reach the rows of another
-- account, or plant coins at an address of nobody's; one that answers
-- about fewer has lost some.
answeredAbout :: [Address] -> [Store.Balance] -> Either String ()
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
balancesToLookAt :: Set Address -> [Store.Balance] -> Map Address AddressBalance -> [Store.Balance]
balancesToLookAt inMempool sBals aMap = filter lookAt sBals
  where
    lookAt s = s.address `Set.member` inMempool || changed s
    changed s = case Map.lookup s.address aMap of
      Nothing -> True
      Just b ->
        s.txs /= addrBalanceTxs b
          || s.confirmed /= addrBalanceConfirmed b
          || s.unconfirmed /= addrBalanceUnconfirmed b
          || s.utxo /= addrBalanceCoins b

-- | Refuse a transaction the store returned without being asked for it:
-- it would enter the history of the account
askedFor :: [TxHash] -> [Store.Transaction] -> Either String ()
askedFor asked txs =
  case [tx.txid | tx <- txs, tx.txid `Set.notMember` Set.fromList asked] of
    [] -> Right ()
    tid : _ -> Left ("The store returned a transaction it was not asked for: " <> cs (txHashToHex tid))

-- | Refuse a transaction the store reports of weight 0: no transaction
-- weighs nothing, and the fee rate of its summary would divide by it
weighed :: Store.Transaction -> Either String ()
weighed tx
  | tx.weight == 0 = Left ("The store reports a weight of 0 for the transaction " <> cs (txHashToHex tx.txid))
  | otherwise = Right ()

-- | Every transaction the store lists for each address that has any: as
-- many as it counts in the balance, which a listing cut short would not
-- match. The addresses are not listed together in one request, because the
-- store would merge a transaction listed under two of them into one and
-- the counts could no longer be checked; the listings are asked in
-- parallel instead, as many at a time as the configuration allows.
listTxs :: (MonadUnliftIO m) => Config -> Store -> Network -> Tell -> [Store.Balance] -> ExceptT String (DB m) [(Store.Balance, [Store.TxRef])]
listTxs cfg store net tell bals = do
  let used = filter ((/= 0) . (.txs)) bals
  listings <- fromStore $ countedInParallel tell ListingTransactions (configParallelRequests cfg) [storeAddressTxs store bal.address (fromIntegral bal.txs) | bal <- used]
  forM (zip used listings) $ \(bal, refs) -> do
    when (fromIntegral (length refs) /= bal.txs) $
      refusedAnswer store $
        Left ("The store counts " <> show bal.txs <> " transactions for " <> addrToString net bal.address <> " but listed " <> show (length refs))
    return (bal, refs)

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
transactionsToFetch :: Map TxHash Store.BlockRef -> Map Address AddressBalance -> [(Store.Balance, [Store.TxRef])] -> [TxHash]
transactionsToFetch known addrBals listings = nubOrd $ changed <> unconfirmed <> firstSeen
  where
    changed = [r.txid | (_, refs) <- listings, r <- refs, Map.lookup r.txid known /= Just r.block]
    unconfirmed = [tid | (tid, ref) <- Map.toList known, not (Store.confirmed ref)]
    storedCount bal = maybe 0 addrBalanceTxs $ Map.lookup bal.address addrBals
    firstSeen = [r.txid | (bal, refs) <- listings, storedCount bal == 0, r <- refs]

-- | The live transactions that are dead: those fetched that the store
-- reports deleted or does not return, replaced, dropped from the mempool or
-- left out by a reorganisation; and, when the sync looked at every address,
-- those no address lists any more, since a reorganisation may remove a
-- confirmed transaction without a trace in the addresses it touched. Their
-- summaries are marked dead and kept, for the history, and are no longer
-- live: a transaction the store lists again later is fetched and comes back
-- to life.
deadTransactions :: Bool -> Set TxHash -> [TxHash] -> [Store.Transaction] -> [Store.TxRef] -> [TxHash]
deadTransactions everything live fetched txs listed = nubOrd $ gone <> vanished
  where
    alive = Set.fromList [t.txid | t <- txs, not t.deleted]
    gone = [tid | tid <- fetched, tid `Set.notMember` alive, tid `Set.member` live]
    stillListed = Set.fromList $ (.txid) <$> listed
    vanished = [tid | everything, tid <- Set.toList live, tid `Set.notMember` stillListed]

{- The coins and their raw transactions -}

-- | The coins of the addresses of a pool the sync looks at, all of them,
-- which the store must list as many of as it counts, and the raw
-- transactions they come from, which signing needs. A raw transaction
-- never changes, so the ones already stored are not fetched again. A full sync checks them
-- instead, and fetches those that went wrong in the database. The raw
-- transactions are stored first, and a coin they do not pay as the store
-- reports it is refused before any coin is stored ('checkListedCoins'):
-- its value is what the builders count on. Each account of the pool then
-- takes the coins at its own addresses.
syncCoins :: (MonadUnliftIO m) => Store -> Pool -> Bool -> [Store.Balance] -> ExceptT String (DB m) Refreshed
syncCoins store pool full lookedAt = do
  let net = pool.poolNetwork
      lookedAtAddrs = (.address) <$> lookedAt
      counted = sum $ (.utxo) <$> lookedAt
  unspents <- fromStore $ storeUnspents store lookedAtAddrs
  when (fromIntegral (length unspents) /= counted) $
    refusedAnswer store $
      Left ("The store counts " <> show counted <> " coins for the addresses to update but listed " <> show (length unspents))
  let parents = nubOrd $ (.outpoint.hash) <$> unspents
  wanted <- lift $ if full then unsoundRawTxs parents else missingRawTxs parents
  rawTxs <- answeredBy store $ fromStore $ rawTransactions store wanted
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
    ownAddrs <- liftEither $ mapM (textToAddrE net . dBAddressAddress) own
    -- A set, as a first sync looks at thousands of addresses
    let ownSet = Set.fromList ownAddrs
    refreshCoins net accId timeOf ownAddrs [coin | coin <- unspents, maybe False (`Set.member` ownSet) coin.address]

-- | Drop the raw transactions no coin needs any more. A raw transaction is
-- kept while a coin comes from it: the parents of the coins that are gone
-- and the transactions just retired are dropped, unless one of their
-- outputs is still a coin of the wallet, change for instance. A full sync
-- looks at every raw transaction instead, which also cleans up after the
-- versions of hw that kept them all.
pruneRawTxs :: (MonadUnliftIO m) => Bool -> Refreshed -> [TxHash] -> ExceptT String (DB m) ()
pruneRawTxs full refreshed retired
  | full = void dropOrphanRawTxs
  | otherwise = do
      goneParents <- liftEither $ mapM (fmap (.hash) . coinOutpoint) refreshed.deletedCoins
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
-- and the store may never have accepted it. A signed one the user has not
-- sent is left alone.
--
-- The store may answer that it did not publish a transaction sent again
-- ('NotPublished'): the fee no longer passes, for instance. That is the
-- fate of one transaction and no failure of the store, so the sync goes
-- on and keeps what it read. The transaction stays pending, and the user
-- is told what the store said. A store that does not answer has failed,
-- as on any other question.
--
-- A store that took a transaction has not said that the network keeps
-- it: a node of Bitcoin says nothing to a peer of a transaction it
-- refuses. So a transaction counts as sent again only once the store
-- lists it ('listedSoon'), as for broadcast. One the store took and does
-- not list in that time is told to the user apart, as sent again and not
-- listed ('notListedAgain'): the network may have it. All of them share
-- one wait.
--
-- The first store tells the steps of the sync as it is asked, and the
-- second is the same store without that. The wait asks the second, so
-- that the status line goes on saying that a transaction is sent again:
-- asked through the first, it would say that transactions are fetched.
syncPending :: (MonadUnliftIO m) => Store -> Store -> Pool -> Set TxHash -> ExceptT String (DB m) Resending
syncPending store plainStore pool seen = do
  held <- pendingTxs pool
  inHistory <- filterM (fmap isJust . liveSummary pool . txHash . txOf) (filter (isSigned . txOf) held)
  let known = seen <> Set.fromList (txHash . txOf <$> inHistory)
      reached p = isSigned (txOf p) && txHash (txOf p) `Set.member` known
      (listed, waiting) = partition reached held
  (elsewhere, conflicted) <- recordStanding store waiting
  let done = [(p, txHash (txOf p)) | p <- listed] <> elsewhere
      settled = Set.fromList (pendingTxKey <$> (fst <$> elsewhere) <> conflicted)
      resend = [txOf p | p <- waiting, p.pendingTxOnline, pendingTxKey p `Set.notMember` settled]
  lift $ forM_ done $ uncurry retirePendingTx
  handed <- forM resend sendAgain
  back <- fromStore $ listedSoon plainStore (rights handed)
  return
    Resending
      { listedAgain = fromIntegral (length back),
        refusedAgain = lefts handed,
        takenNotListed = [(txid, notListedAgain) | txid <- rights handed, txid `notElem` back],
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
        Left (PublishFailed why) -> throwError why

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
recordStanding :: (MonadUnliftIO m) => Store -> [PendingTx] -> ExceptT String (DB m) ([(PendingTx, TxHash)], [PendingTx])
recordStanding _ [] = return ([], [])
recordStanding store held = do
  parents <- fromStore $ storeTransactions store $ nubOrd [input.outpoint.hash | p <- held, input <- (txOf p).inputs]
  let rivalsOf p = rivalSpenders parents (txOf p)
      rivals = nubOrd (concatMap rivalsOf held)
  rivalTxs <- if null rivals then return [] else fromStore (storeTransactions store rivals)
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
    let unanswered = [hash | input <- (txOf p).inputs, let hash = input.outpoint.hash, hash `Set.notMember` answered]
    gone <- lift $ deadAmong p.pendingTxPool unanswered
    let inConflict = not (null (conflictedInputs parents (replacing p) (txOf p))) || not (Set.null gone)
    lift $ setPendingTxConflicted p inConflict
    return inConflict
  return (elsewhere, conflicted)

-- | The transaction of a pending transaction
txOf :: PendingTx -> Tx
txOf p = p.pendingTxData.txSignDataTx

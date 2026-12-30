{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | show: what a word names, as its shape tells. The word is an address of
-- the wallet or of the address book, a path, a coin, a transaction,
-- pending or on the chain, or a file: a transaction file, a file of a
-- wallet, or a database file. show changes nothing.
module Haskoin.Wallet.Commands.Show
  ( cmdShow,
  )
where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import qualified Data.ByteString as BS
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8')
import Haskoin
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Answer (addressAnswer, coinAnswer, txAnswer)
import Haskoin.Wallet.Commands.Contact (NamedAddress (..), namedAddress, notHeldToShow)
import Haskoin.Wallet.Commands.Run (readDBResponse, runDBResponse, runResponse)
import Haskoin.Wallet.Commands.Scope (workplaceOf)
import Haskoin.Wallet.Commands.ShortId (heldViews, walletCoinRowAt)
import Haskoin.Wallet.Commands.TxFile (TxFileRead (..), fileNetwork, txFileForm, txFileOfBytes)
import Haskoin.Wallet.Config
import Haskoin.Wallet.CutAddress (cutAddress)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.File (databaseShown, isDatabaseFile)
import Haskoin.Wallet.Database.PastGap (fillPastGap)
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.Rival (fillRivals)
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, failWith, orFail, reworded)
import Haskoin.Wallet.FileIO
import Haskoin.Wallet.Keys (pathStep)
import Haskoin.Wallet.Network (AnyNetwork (..), On (..))
import Haskoin.Wallet.ShortId
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Signing (parseOutsideTxSignData, parseTxFile)
import Haskoin.Wallet.Util
import Haskoin.Wallet.WalletFile (AccountImport (..), FileShown (..), ImportScope (..), fileShown, holdsAnything, readWalletFile, wholeFile)
import System.Directory (doesFileExist, doesPathExist)

-- | Show what the word names, as its shape tells ('Shown'), or without a
-- word the newest receiving address of the account. Nothing is generated
-- or stored.
--
-- A path and the newest address are of the account the options pick in
-- the portfolio the command works in, the active one unless a program
-- names another ('workplaceOf'), as for receive. A path that starts with its type,
-- as the views write it (bip84\/0\/3), names its account itself. An address
-- and a coin tell where they are too, so --type is refused with them, and
-- with such a path, rather than ignored: the user who typed it may have
-- meant another thing to show. --network then only tells apart an address
-- or a coin the wallet has on several networks, as the test networks share
-- their keys. A transaction is shown as each
-- portfolio that holds it sees it, whichever is active. A file of a
-- wallet is read as importwallet reads it, with --wallet and --portfolio,
-- which name one wallet and one portfolio of the file, and go with no
-- other word. A database file takes no option: show lists every wallet
-- and every portfolio of it (@shownDatabaseFile@).
--
-- A file is told first, before the database of hw is opened
-- (@shownFileKind@). A database file is read apart from that database:
-- the command holds no lock of it while it reads a copy, which may be
-- large, and it runs when the database of hw is damaged, to say what a
-- backup holds before it is restored ('Haskoin.Wallet.Commands.runsOnDamagedDatabase').
--
-- Any other file is read under the lock of the commands: a file of a
-- wallet is taken into the database, then undone ('fileShown'). What is
-- no file is only read, without that lock ('readDBResponse'), so show
-- answers while another command holds the database
-- ('Haskoin.Wallet.Cli.Command.onlyReads').
--
-- With a portfolio named by a program, an address and a coin are of that
-- portfolio, a transaction is shown as that portfolio alone sees it
-- (@shownTxs@), and the transaction of a file must be of that portfolio
-- ('transactionPool'). A file of a wallet and a database file are of no
-- portfolio of the database, and are refused (@notInOnePortfolio@): the
-- bytes of a file tell its kind, so the command line could not be
-- refused before.
cmdShow :: Config -> Target -> ImportScope -> Maybe Shown -> IO Response
cmdShow cfg target fileScope (Just (ShownFile file)) = do
  kind <- runExceptT (shownFileKind target file)
  case kind of
    Left refusal -> runResponse (throwError refusal)
    Right DatabaseFile -> runResponse (shownDatabaseFile cfg target fileScope file)
    Right OtherFile -> runDBResponse cfg (shownOtherFile cfg target fileScope file)
cmdShow cfg target fileScope shownM =
  readDBResponse cfg $ do
    work <- workplaceOf cfg
    when (fileScope /= wholeFile) $ failWith walletFileScopeOnly
    -- Every file is answered above
    case shownM of
      Nothing -> newestReceiving cfg work target
      Just (ShownPath Nothing addrType index) -> addressAtPath cfg work target addrType index
      Just (ShownPath (Just kind) addrType index) -> do
        refuseType "a path that starts with its type"
        addressAtPath cfg work (Target target.network (Just kind)) addrType index
      Just (ShownAddress typed) -> do
        refuseType "an address"
        named <- orFileNamed (Text.unpack typed) (namedAddress (notHeldToShow cfg target.network typed) cfg work target.network typed)
        case named of
          OwnAddress accId addr -> addressAnswer work accId addr
          BookAddress net contact -> return (ResponseContact net contact)
      Just (ShownTx named) -> do
        refuseType "a transaction"
        orFileNamed (hashRefText named) (shownTxs cfg work target named)
      Just (ShownCoin named) -> do
        refuseType "a coin"
        held <- orFileNamed (coinRefText named) (walletCoinRowAt cfg work target.network named)
        coinAnswer work held =<< shownCoin held
  where
    refuseType :: String -> ExceptT Failure (DB IO) ()
    refuseType what =
      when (isJust target.kind) $
        failWith ("show takes no --type with " <> what)

-- | Look up what a word names in the wallet, and when the wallet refuses
-- it while a file has the word as its name, say how to show the file. The
-- shape of the word decides what it names ('readShown'): a file named
-- like a short id goes with its directory, as .\/a1075db5. A user who
-- names a transaction file by the short id of its transaction meets this.
orFileNamed :: String -> ExceptT Failure (DB IO) a -> ExceptT Failure (DB IO) a
orFileNamed word action =
  action `catchError` \refusal -> do
    file <- liftIO $ doesFileExist word
    throwError $
      if file
        then reworded (<> ". A file has that name: to show it, run hw show ./" <> word) refusal
        else refusal

-- | The refusal of show --wallet or --portfolio with anything but a file
-- of a wallet. The two options name a wallet and a portfolio of such a
-- file, not where show looks.
walletFileScopeOnly :: String
walletFileScopeOnly =
  "show takes --wallet and --portfolio only with a file of a wallet, where they name one wallet and one portfolio of the file. The rest is shown in the active portfolio, or where it is"

-- | The newest receiving address of the account, the first one addresses
-- lists, to give out again
newestReceiving :: Config -> Workplace -> Target -> ExceptT Failure (DB IO) Response
newestReceiving cfg work target = do
  portfolio <- requireWorkPortfolio work
  (accId, _) <- chooseAccount cfg portfolio target.network target.kind
  newest <- lift $ addressesAfter accId AddrExternal Nothing (Just 1)
  case newest of
    addr : _ -> addressAnswer work accId addr
    [] -> failWith "The account has no receiving address yet: receive gives out the first one"

-- | The address of the account at an index of one of its chains, derived
-- from the public key of the account: what an offline computer shows to
-- check an address the online computer gave out. The address shown is
-- always the one the key derives. When the wallet holds it, it is shown
-- as receive shows one, with its label, its balance and its QR code. When
-- the wallet does not, it is shown cut, with its middle hidden and
-- without a code ("Haskoin.Wallet.CutAddress"). receive did not give it
-- out, and it may lie past the gap that a restored wallet looks at, so
-- nobody must be able to pay it. Its ends are enough to compare it with
-- the address the online computer shows.
addressAtPath :: Config -> Workplace -> Target -> AddrType -> KeyIndex -> ExceptT Failure (DB IO) Response
addressAtPath cfg work target addrType index = do
  portfolio <- requireWorkPortfolio work
  (accId, acc) <- chooseAccount cfg portfolio target.network target.kind
  let path = addrDeriv addrType :/ pathStep index
  On net addr <- derivedAddressAt acc addrType index
  -- The row is looked up by the address derived, not by its path, so that
  -- the answer shows what the key derives in either case
  held <- lift $ storedAmong [addr] (accId, acc)
  case held of
    row : _ -> addressAnswer work accId row
    [] -> ResponseDerivedAddr (accountRef portfolio acc) path <$> liftMaybe "An account derives no address of this kind" (cutAddress net addr)

-- | The kind of a file show names, as its first bytes tell
data FileKind = DatabaseFile | OtherFile

-- | A file: a database file, a transaction file or a file of a wallet,
-- as its bytes tell. The wallet keeps nothing of any of them. This tells
-- a database from the two others, and refuses what no file can be.
--
-- A database is told first, by the bytes every SQLite database starts
-- with ('isDatabaseFile'), read alone: a database may be large, and show
-- opens it rather than read it whole. Any other file is read whole
-- (@shownOtherFile@). The three kinds cannot be taken for each other: the
-- name of a file tells nothing, so a copy of the database and the file of
-- its labels are told apart even when the user swapped their names.
--
-- show takes for a file any word of no other shape ('readShown'). A word
-- with no slash that names no file may have been meant as something else,
-- a short id with a digit missing for instance. The answer then names the
-- five kinds show takes. A word with a slash is a file path, and gets the
-- answer of any command that reads a missing file.
shownFileKind :: Target -> FilePath -> ExceptT Failure IO FileKind
shownFileKind target file = do
  exists <- liftIO $ doesPathExist file
  unless (exists || '/' `elem` file) $
    failWith $
      file
        <> " is not a path, an address, a transaction or a coin, and no file has that name: show takes a path such as bip84/0/3,"
        <> " an address of the wallet, a txid or a nosigHash, a coin TXID:INDEX, or a file of a transaction, of a wallet or of a database,"
        <> " each hash in full or by its short id, its first 8 digits"
  when (isJust target.kind) $ failWith "show takes no --type with a file"
  database <- liftEitherIO $ isDatabaseFile file
  return (if database then DatabaseFile else OtherFile)

-- | A file that is no database: a transaction file when its bytes are in
-- one of its forms ('txFileForm'), or else a file of a wallet
shownOtherFile :: Config -> Target -> ImportScope -> FilePath -> ExceptT Failure (DB IO) Response
shownOtherFile cfg target fileScope file = do
  work <- workplaceOf cfg
  bytes <- liftEitherIO $ readFileBytes file
  case txFileForm bytes of
    Just _ -> do
      when (fileScope /= wholeFile) $ failWith walletFileScopeOnly
      shownTxFile cfg work target file bytes
    Nothing -> do
      when (isJust (namedPortfolio work)) $ failWith (notInOnePortfolio file "a file of a wallet")
      shownWalletFile cfg target fileScope file bytes

-- | The refusal of show for a file of a wallet or a database file when
-- a program named the portfolio of the command: such a file holds
-- wallets and portfolios of its own, and nothing of it is in the
-- portfolio named. The second text says what the file is.
notInOnePortfolio :: FilePath -> String -> String
notInOnePortfolio file kind =
  "show takes no --in-wallet and no --in-portfolio with " <> file <> ", which is " <> kind <> ": nothing of it is in a portfolio of this wallet"

-- | A database file: its wallets and their portfolios, read from the file
-- without changing it ("Haskoin.Wallet.Database.File"). It is what the
-- user looks at before putting a copy of the database in place of the
-- database. The file is read through a connection of its own, and the
-- database of hw is not opened at all.
--
-- No option narrows the view. A database holds few wallets and
-- portfolios, and the user wants to see all that comes back. So --network,
-- --wallet and --portfolio are refused rather than ignored, as show
-- refuses any option that does not go with its word. Each refusal says
-- that the file is an SQLite database: --wallet and --portfolio go with a
-- file of a wallet, and the user may have taken this file for one.
shownDatabaseFile :: Config -> Target -> ImportScope -> FilePath -> ExceptT Failure IO Response
shownDatabaseFile cfg target fileScope file = do
  when (isJust cfg.configInPortfolio) $ failWith (notInOnePortfolio file "an SQLite database")
  when (isJust target.network) $
    failWith (noOption "--network" <> ": its wallets and their portfolios are on every network")
  when (fileScope /= wholeFile) $
    failWith (noOption "--wallet and no --portfolio" <> ". They name one wallet and one portfolio of a BIP 329 file of a wallet. Every wallet and every portfolio of a database is shown")
  ResponseDatabaseFile file <$> ExceptT (databaseShown file)
  where
    noOption options = "show takes no " <> options <> " with " <> file <> ", which is an SQLite database"

-- | The transaction of a file, as the portfolio it involves sees it. One
-- that involves no portfolio is shown as outside the wallet, on the
-- network of --network or of the configuration when the file names none.
-- The labels shown are those the file carries, not those of this wallet,
-- since the file is what an offline computer has. hw finds the portfolio
-- ('transactionPool'): a transfer between two portfolios is shown as the
-- one that pays sees it. An address it pays that another portfolio of the
-- database holds is named so, and so is one of the address book
-- ('fillAddresses'): no file carries that. A pending transaction of the
-- wallet that holds a coin the file spends is named too ('fillRivals').
-- A transaction that the wallet holds as pending has the time the wallet
-- created it, as signtx shows it ('asHeldIn'): "from a file" stands where
-- the time goes for a transaction that the wallet does not hold.
--
-- With a portfolio named by a program, the transaction must be of that
-- portfolio as hw finds it here: the one that pays it, or one that it
-- pays when no portfolio pays it. A file is what signtx, importtx and
-- broadcast act on, so show keeps to the portfolio that they would work
-- in.
shownTxFile :: Config -> Workplace -> Target -> FilePath -> BS.ByteString -> ExceptT Failure (DB IO) Response
shownTxFile cfg work target file bytes = do
  On _ (TxFileRead asRead _) <- txFileOfBytes (commandNetwork cfg target.network) file bytes
  named <- fileNetwork target.network (AnyNetwork <$> txFileNetwork asRead)
  On net (PoolOfTx poolM completed) <- transactionPool cfg work PayerOrPayee named (txFileData asRead)
  txFile <- orFail $ txFileOnNetwork net asRead
  let tsd = txFileData txFile
  case poolM of
    Just pool -> do
      keys <- lift $ poolKeys pool
      info <- orFail (parseTxFile net keys txFile {txFileData = completed})
      txAnswer cfg work pool =<< fillRivals net poolM tsd =<< asHeldIn pool tsd =<< lift (fillAddresses pool info)
    Nothing ->
      ResponseOutsideTx . On net <$> (fillRivals net Nothing tsd =<< lift . fillContacts net =<< orFail (parseOutsideTxSignData net tsd))

-- | A file of a wallet, as importwallet reads it: each wallet and each
-- portfolio as importwallet would leave it, with the labels and locks of
-- its accounts ("Haskoin.Wallet.WalletFile"). The file is refused when it
-- holds nothing a file of a wallet holds. It is no database and no
-- transaction file either, so the refusal names the three kinds.
--
-- The accounts of the file on the networks hw hides are left out, with
-- their labels and locks, as every answer leaves those networks out.
-- importwallet still imports them: the file is the whole wallet. An
-- account importwallet would leave aside is shown whatever its network,
-- since that is a problem of the file to tell.
shownWalletFile :: Config -> Target -> ImportScope -> FilePath -> BS.ByteString -> ExceptT Failure (DB IO) Response
shownWalletFile cfg target fileScope file bytes = do
  when (isJust target.network) $
    failWith "show takes no --network with a file of a wallet: each of its records names its network"
  content <- either (const (failWith neither)) return (decodeUtf8' bytes)
  let walletFile = readWalletFile content
  unless (holdsAnything walletFile) $ failWith neither
  shown <- fileShown fileScope walletFile
  return $ ResponseWalletFile file shown {shownAccounts = filter (onShownNetwork . fst) (shownAccounts shown)}
  where
    onShownNetwork = \case
      AccountAdded ref -> isShown cfg (accountRefNetwork ref)
      AccountHeld ref -> isShown cfg (accountRefNetwork ref)
      AccountLeftAside _ _ -> True
    neither = couldNotRead file "Neither a transaction file, a PSBT in bytes or in base64 text or the hexadecimal of a transaction, nor a file of a wallet that importwallet reads, nor an SQLite database"

-- | A transaction of the wallet, pending or on the chain, as each
-- portfolio that holds it sees it, on the networks hw shows, or on the
-- --network when given. The short id is matched among the transactions of
-- every portfolio, as label matches it.
--
-- With a portfolio named by a program, the transaction is shown as that
-- portfolio alone sees it, in the same answer ('heldViews'): the
-- portfolio that receives a transfer shows its side of it, though it
-- cannot act on it.
shownTxs :: Config -> Workplace -> Target -> HashRef -> ExceptT Failure (DB IO) Response
shownTxs cfg work target named = do
  views <- snd <$> heldViews cfg work named
  -- A pending transaction says what a recovery would miss of it
  kept <-
    sequence
      [ On net . Placed (placePortfolio view.viewPlace) <$> fillPastGap (configGap cfg) view.viewPool view.viewInfo
      | On net view <- views,
        maybe True (== AnyNetwork net) target.network
      ]
  when (null kept) $
    failWith $
      "The transaction "
        <> hashRefText named
        <> " is not in the wallet"
        <> maybe "" ((" on " <>) . (.name)) target.network
  return (ResponseHeldTxs kept (workRef work))

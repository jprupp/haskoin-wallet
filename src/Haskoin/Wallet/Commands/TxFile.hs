{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | Transaction files, as the commands read and write them. A command reads
-- the file of --input, a PSBT in bytes or in base64 text, or a transaction
-- alone in hexadecimal ('readTxFileIn'), finds the network it is on
-- ('fileNetwork'), and writes a PSBT with the keys and the paths of the
-- accounts of its portfolio ('writeTxFile'). "Haskoin.Wallet.Tx.PsbtFile"
-- says what such a file holds. exporttx --raw writes a signed transaction
-- alone, in hexadecimal ('writeRawTx').
--
-- A command given a hash in place of a file works on the pending
-- transaction of the wallet as on a file ('heldTxRead'), so that signing
-- and sending have one way to go on from either.
module Haskoin.Wallet.Commands.TxFile
  ( notInWallet,
    poolFileAccounts,
    TxFileRead (..),
    heldTxRead,
    readTxFileIn,
    TxFileForm (..),
    txFileForm,
    txFileOfBytes,
    fileReadOn,
    fileNetwork,
    writeTxFile,
    writeRawTx,
    writeOutput,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (unless)
import Control.Monad.Except (ExceptT (..))
import Control.Monad.Trans.Class (lift)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Char (isHexDigit)
import Data.Either (isRight, rights)
import Data.Foldable (for_)
import Data.List (find, nub)
import Data.Maybe (fromMaybe)
import Data.String.Conversions (cs)
import Data.Text.Encoding (encodeUtf8)
import Haskoin
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, failWith, orFail)
import Haskoin.Wallet.FileIO
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), portfolioNetworks)
import Haskoin.Wallet.Tx.PsbtFile (FileAccount (..), psbtOnNetwork, psbtTxFile, txFilePsbt)
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Signing (labelledTxFile)
import Haskoin.Wallet.Util

-- | The refusal of a transaction that no portfolio of the wallet can keep
-- or sign. An offline computer that made one portfolio of a mnemonic gets
-- this for a file of another portfolio of it, so the refusal says how to
-- add the portfolio.
notInWallet :: String
notInWallet =
  "The transaction does not involve this wallet. It may be of a portfolio this database does not have yet: \
  \newportfolio --existing adds the next portfolio of a mnemonic, and importwallet the portfolios of a file"

-- | The keys of an account, as the derivation records of its files name
-- them: with its path in its portfolio, and the fingerprint of its
-- wallet
fileAccountOf :: Portfolio -> DBAccount -> FileAccount
fileAccountOf portfolio acc =
  FileAccount (accountXPubKey acc) (accountKind acc) (accountPath portfolio acc) (portfolioFingerprint portfolio) (accountNetwork acc)

-- | The keys of the accounts of a pool, as its files name them
poolFileAccounts :: Pool n -> ExceptT Failure (DB IO) [FileAccount]
poolFileAccounts pool = do
  portfolio <- getPortfolio pool.poolPortfolio
  map (fileAccountOf portfolio . snd) <$> lift (poolAccounts pool)

-- | A transaction file as read: the transaction file, and the PSBT it was
-- read from when it was one, for the signed transaction to be written
-- into it
data TxFileRead n = TxFileRead !(TxFile n) !(Maybe (Psbt n))

-- | The same file, as one of a transaction of the network given: the
-- network of the pool the wallet found for it, when the file names none
-- and was read on another one. It is refused when that network does not
-- read its transactions ('txFileOnNetwork', 'psbtOnNetwork').
fileReadOn :: (HwNetwork n, HwNetwork m) => Network m -> TxFileRead n -> Either String (TxFileRead m)
fileReadOn net (TxFileRead file sourceM) = TxFileRead <$> txFileOnNetwork net file <*> mapM psbtOnNetwork sourceM

-- | A pending transaction of the wallet, read as a file that names no
-- network and labels no address, and that comes from no PSBT: what a
-- command given a hash works on, in place of the file of a command given
-- --input
heldTxRead :: On PendingTx -> On TxFileRead
heldTxRead (On net held) = On net $ TxFileRead (plainTxFile Nothing held.pendingTxData) Nothing

-- | The transaction file at the path. A PSBT, in bytes or in base64 text,
-- is read with its paths relative to the portfolio of the wallet its
-- derivation records name (see "Haskoin.Wallet.Tx.PsbtFile"). A
-- transaction alone, in hexadecimal, as Bitcoin Core's finalizepsbt gives
-- it, is read with the signing data the wallet holds for it, which it
-- must. Anything else is refused.
--
-- The network given is the one of the command, from --network or from
-- the configuration. It says how the signatures another signer left in a
-- PSBT are verified when neither the file nor a portfolio of the wallet
-- names a network ('psbtTxFile').
readTxFileIn :: AnyNetwork -> FilePath -> ExceptT Failure (DB IO) (On TxFileRead)
readTxFileIn fallback file = do
  bytes <- liftEitherIO $ readFileBytes file
  txFileOfBytes fallback file bytes

-- | The forms a transaction file takes, as its first bytes tell them
data TxFileForm
  = -- | A PSBT in bytes, as BIP 174 writes it
    PsbtBytes
  | -- | A PSBT in base64 text
    PsbtText
  | -- | A transaction alone, in hexadecimal
    HexTransaction

-- | The form of a transaction file the bytes are in, if any. The spaces
-- and line breaks around a text do not count (@fileText@). A file of a
-- wallet is in none of these forms: it is JSON, which is not all
-- hexadecimal digits.
txFileForm :: BS.ByteString -> Maybe TxFileForm
txFileForm bytes
  | isPsbt bytes = Just PsbtBytes
  | base64Magic `BS.isPrefixOf` text = Just PsbtText
  | isHexText = Just HexTransaction
  | otherwise = Nothing
  where
    text = fileText bytes
    -- "psbt" and 0xff in base64: what the text of any PSBT starts with
    base64Magic = "cHNidP"
    isHexText = not (BS.null text) && even (BS.length text) && C8.all isHexDigit text

-- | The text of a transaction file in base64 or in hexadecimal, without
-- the spaces and line breaks around it, and without the byte order mark
-- that some editors of Windows write at the start of a file
-- ('withoutByteOrderMark')
fileText :: BS.ByteString -> BS.ByteString
fileText bytes = C8.strip (fromMaybe bytes (BS.stripPrefix (encodeUtf8 "\xFEFF") bytes))

-- | The transaction file of the bytes of a file, read as 'readTxFileIn'
-- reads it
--
-- The bytes of a PSBT name no network, and haskoin-core reads them as a
-- network has them: a previous transaction with witness data is none of
-- Bitcoin Cash. The PSBT is read on the network given first, and then
-- on the others, to find the network its file is on ('psbtTxFile'): the
-- one the file names, else that of the pool its records name, else the
-- one given. The PSBT kept is the bytes read on that network.
txFileOfBytes :: AnyNetwork -> FilePath -> BS.ByteString -> ExceptT Failure (DB IO) (On TxFileRead)
txFileOfBytes fallback file bytes =
  case txFileForm bytes of
    Just PsbtBytes -> fromPsbt (decodePsbt bytes)
    Just PsbtText -> fromPsbt (decodePsbtBase64 (fileText bytes))
    Just HexTransaction -> fromRawTx (fileText bytes)
    Nothing -> failWith (couldNotRead file "Not a PSBT, in bytes or in base64 text, nor the hexadecimal of a transaction")
  where
    refused :: Either String a -> ExceptT Failure (DB IO) a
    refused = orFail . first (couldNotRead file)
    -- The networks to read a PSBT on, the one given first
    readingNetworks = fallback : filter (/= fallback) portfolioNetworks
    fromPsbt :: (forall n. (HwNetwork n) => Either String (Psbt n)) -> ExceptT Failure (DB IO) (On TxFileRead)
    fromPsbt decoded = do
      -- The accounts of each pool together: a payment may spend the
      -- coins of both
      pools <- lift allAccountPools
      let fileOn :: AnyNetwork -> Either String (On TxFile)
          fileOn (AnyNetwork net) = psbtTxFile (Just fallback) pools =<< onNet net decoded
          onNet :: Network n -> Either String (Psbt n) -> Either String (Psbt n)
          onNet _ = id
          readsIt (AnyNetwork net) = isRight (onNet net decoded)
      -- The refusal is the one of the network given, when no network
      -- reads the bytes
      On net txFile <- refused . fileOn $ fromMaybe fallback (find readsIt readingNetworks)
      source <- refused (onNet net decoded)
      return $ On net (TxFileRead txFile (Just source))
    allAccountPools = do
      accounts <- getAccounts
      let poolsHeld = nub [accountPool acc | (_, _, acc) <- accounts]
      return [[fileAccountOf portfolio acc | (portfolio, _, acc) <- accounts, accountPool acc == pool] | pool <- poolsHeld]
    -- The transaction a hexadecimal text holds, which must be the whole
    -- text: haskoin-core's decodeTx refuses bytes after the transaction,
    -- as Bitcoin Core does. The words of the parser name its internals,
    -- so the refusal is hw's own.
    rawTransaction :: (HwNetwork n) => BS.ByteString -> Either String (Tx n)
    rawTransaction text =
      maybe (Left notOneTransaction) (first (const notOneTransaction) . decodeTx) (decodeHex (cs text))
    notOneTransaction = "The hexadecimal text is not one whole transaction"
    -- The transaction is read on the first network that reads it, to
    -- find the pending transaction it is, and then on the network of
    -- that one
    fromRawTx text = do
      pendingHash <- refused $ case rights [nosigHash <$> onNet' net (rawTransaction text) | AnyNetwork net <- readingNetworks] of
        read' : _ -> Right read'
        [] -> Left notOneTransaction
      heldM <- lookupPendingTx pendingHash
      On net held <- liftMaybe "The file holds a transaction alone, which the wallet does not hold as pending: hw needs the whole transaction each of its coins comes from, which a PSBT carries" heldM
      tx <- refused (rawTransaction text)
      let tsd = held.pendingTxData
      return $ On net (TxFileRead (plainTxFile Nothing tsd {txSignDataTx = tx}) Nothing)
    onNet' :: Network n -> Either String (Tx n) -> Either String (Tx n)
    onNet' _ = id

-- | The network a file is on, when something names it: the file itself,
-- or --network, which may only repeat what the file names
fileNetwork :: Maybe AnyNetwork -> Maybe AnyNetwork -> ExceptT Failure (DB IO) (Maybe AnyNetwork)
fileNetwork givenM fileM = case (givenM, fileM) of
  (Just given, Just named)
    | given /= named -> failWith $ "The file is on " <> named.name <> ", not on the --network " <> given.name
  _ -> return (fileM <|> givenM)

-- | Write a transaction file as a PSBT, with the keys of the accounts of
-- its pool when it has one, named by the fingerprint of the mnemonic and
-- their paths, at a path that must be free
writeTxFile :: Maybe (Pool n) -> FilePath -> TxFile n -> ExceptT Failure (DB IO) ()
writeTxFile poolM file txFile = do
  accounts <- maybe (return []) poolFileAccounts poolM
  psbt <- orFail $ txFilePsbt accounts txFile
  liftEitherIO $ writeFileBytes file (encodePsbt psbt)

-- | Write a signed transaction alone, in hexadecimal on one line, at a path
-- that must be free, for a node or a program that does not read the PSBTs
-- of 'writeTxFile'. Bitcoin Cash Node is one: its PSBT holds the output that
-- an input spends where BIP 174 has the whole transaction. A transaction
-- with an input that is not signed is refused, since hexadecimal has no
-- place for what a signer needs. The wallet verified the signatures of a
-- signed one when it took it.
writeRawTx :: (HwNetwork n) => FilePath -> Tx n -> ExceptT Failure (DB IO) ()
writeRawTx file tx = do
  unless (isSigned tx) $ failWith notSignedForRaw
  liftEitherIO $ writeTextFile file (encodeHex (encodeSerial tx) <> "\n")
  where
    notSignedForRaw =
      "The transaction is not fully signed, and --raw writes signed transactions only: \
      \sign it first, with signtx, or with signsweep if it is a sweep. \
      \Without --raw, exporttx writes it to a file for another signer"

-- | Write a transaction of the network to the --output file, when there is
-- one, with the labels of its addresses as its summary has them, and the
-- keys of its pool when it has one
writeOutput :: Maybe (Pool n) -> Network n -> Maybe FilePath -> TxInfo n -> TxSignData n -> ExceptT Failure (DB IO) ()
writeOutput poolM net output info tsd = for_ output $ \file -> writeTxFile poolM file (labelledTxFile net info tsd)

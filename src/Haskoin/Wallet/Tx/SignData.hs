{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | The signing data of a transaction: the transaction, the transactions it
-- spends from, which say what each input is worth, the paths of the
-- portfolio's own inputs and outputs, each with the kind of its account
-- (the type t'PoolPath'), since a payment may spend the coins of a BIP44
-- and of a BIP84 account of the portfolio together, the fee rate it was
-- built for, the fingerprint of the seed once it has been signed, and the
-- label the user gave it. The builders produce it, the signers sign it, and
-- the commands keep it among the pending transactions of the database, as
-- JSON, and write it to files, as PSBTs. Whether the transaction is signed
-- is read from the transaction itself. Before and after signing, the
-- database keys it by its 'nosigHash'. hw shows it by its 'shownHash'. A
-- file holds it with the network of the transaction and the labels of the
-- portfolio's addresses in it, by their paths, a t'TxFile'.
module Haskoin.Wallet.Tx.SignData where

import Control.Monad
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Bytewise.Json
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin
import Haskoin.Wallet.Keys (PoolPath)
import Haskoin.Wallet.Network (HwNetwork, sameNetwork)
import Numeric.Natural (Natural)

-- | A transaction with what the wallet needs to sign it, show it and keep
-- it: see the header of this module
data TxSignData n = TxSignData
  { -- | The transaction, signed or not
    txSignDataTx :: !(Tx n),
    -- | The transactions it spends from, which say what each input is worth
    txSignDataInputs :: ![Tx n],
    -- | The paths of the addresses of the portfolio the transaction
    -- spends from, each once
    txSignDataInputPaths :: ![PoolPath],
    -- | The paths of the addresses of the portfolio the transaction pays,
    -- each once
    txSignDataOutputPaths :: ![PoolPath],
    -- | The fee rate the transaction was built for, in satoshis per byte,
    -- when known: what the fee pays beyond that rate is change that was not
    -- worth an output
    txSignDataFeeRate :: !(Maybe Natural),
    -- | The fingerprint of the seed that signed the transaction, which the
    -- signer writes into the derivation records of the file
    txSignDataFingerprint :: !(Maybe Fingerprint),
    -- | The ids of the transactions of the portfolio it replaces, as bumpfee
    -- prepares it: a stuck transaction, and those that spend its change.
    -- None for any other transaction.
    txSignDataReplaces :: ![TxHash],
    -- | The label the user gave the transaction, or none. Nothing signs
    -- it: it is the user's note, which goes with the transaction to its
    -- file, and to the wallet's history once the network has it.
    txSignDataLabel :: !Text
  }

deriving instance Eq (TxSignData n)

deriving instance Show (TxSignData n)

-- | The label of a transaction the user has not labelled, as the builders
-- make it
noLabel :: Text
noLabel = Text.empty

{- JSON, as the database keeps it -}

instance (HwNetwork n) => FromJSON (TxSignData n) where
  parseJSON =
    withObject "txsigndata" $ \o -> do
      -- A transaction is its hex and nothing after it
      let f = eitherToMaybe . decodeTx <=< decodeHex
      t <- maybe mzero return . f =<< o .: "tx"
      i <- maybe mzero return . mapM f =<< o .: "txinputs"
      TxSignData t i
        <$> o .: "inputpaths"
        <*> o .: "outputpaths"
        <*> o .:? "feerate"
        <*> o .:? "fingerprint"
        <*> o .:? "replaces" .!= []
        <*> o .:? "label" .!= ""

-- The transactions replaced are written only for a replacement, and the
-- label only when there is one
instance ToJSON (TxSignData n) where
  toJSON (TxSignData t i oi op r f rs l) =
    object $
      [ "tx" .= encodeHex (encodeTx t),
        "txinputs" .= (encodeHex . encodeTx <$> i),
        "inputpaths" .= oi,
        "outputpaths" .= op,
        "feerate" .= r,
        "fingerprint" .= f
      ]
        <> ["replaces" .= rs | not (null rs)]
        <> ["label" .= l | not (Text.null l)]

{- Files -}

-- | The labels of the portfolio's addresses, by their paths in the
-- portfolio, such as \/0\/5 of its BIP84 account: the paths the signing data
-- gives for the portfolio's inputs and outputs. A label can only name a
-- path, so it can only land on an address the reader derives itself from
-- the key of an account, never on another wallet's. Only the addresses
-- that have a label are listed.
type PathLabels = Map PoolPath Text

-- | A transaction file, as preparetx, preparesweep, signtx, signsweep and
-- exporttx write it: the signing data, with the network of the transaction,
-- which the transaction itself does not tell, and the labels the wallet
-- that wrote the file had: those of the portfolio's addresses the
-- transaction spends from or pays, by their paths, and those the coins it
-- spends show, by the transaction that paid each (see
-- 'Haskoin.Wallet.Database.TxInfo.coinLabel'). An offline computer has no
-- labels of its own, so it shows those of the file. On disk, the file is a
-- PSBT: "Haskoin.Wallet.Tx.PsbtFile" writes it and reads it. A file of
-- another wallet names no network and carries no label.
--
-- The network of the file is the one in its type, and 'txFileNetwork'
-- says whether the file names it: a file that names none was read as one
-- of the network that its reader chose.
data TxFile n = TxFile
  { txFileNetwork :: !(Maybe (Network n)),
    txFileData :: !(TxSignData n),
    txFilePathLabels :: !PathLabels,
    txFileInputLabels :: !(Map TxHash Text)
  }

deriving instance Eq (TxFile n)

deriving instance Show (TxFile n)

-- | A file that carries no label, as a pending transaction given by its
-- hash is read
plainTxFile :: Maybe (Network n) -> TxSignData n -> TxFile n
plainTxFile netM tsd = TxFile netM tsd Map.empty Map.empty

{- A file that names no network -}

-- | The same transaction, as one of another network: its bytes, as
-- haskoin-core reads them on that network. A transaction's bytes name no
-- network, and a file may name none either: such a file is read on a
-- network first, and then tried with the pools of each network
-- ('Haskoin.Wallet.Database.PendingTx.transactionPool').
--
-- The copy goes through the reader of haskoin-core, and not through the
-- constructor, because a network has bytes that it does not read: a
-- transaction with a witness is none of Bitcoin Cash. A copy of the fields
-- alone would make one, which hw could keep and never read back. A
-- transaction with no inputs has its own reader in haskoin-core
-- (@decodeLegacyTx@), since 'decodeTx' takes its zero for the marker of a
-- witness: it reads on every network, and hw refuses it in its own words
-- later ("Haskoin.Wallet.Tx.Signing").
txOnNetwork :: (HwNetwork m) => Tx n -> Either String (Tx m)
txOnNetwork tx
  | null tx.inputs = decodeLegacyTx (encodeTx tx)
  | otherwise = decodeTx (encodeTx tx)

-- | The same signing data, as that of a transaction of another network. A
-- network that does not read the transaction, or one that it spends from,
-- is refused ('txOnNetwork'). A caller that tries the networks one after
-- the other leaves that network aside; a caller whose network is known, by
-- the file or by the user, gives the refusal.
signDataOnNetwork :: forall n m. (HwNetwork m) => TxSignData n -> Either String (TxSignData m)
signDataOnNetwork tsd = first notRead $ do
  tx <- txOnNetwork tsd.txSignDataTx
  parents <- mapM txOnNetwork tsd.txSignDataInputs
  return
    TxSignData
      { txSignDataTx = tx,
        txSignDataInputs = parents,
        txSignDataInputPaths = tsd.txSignDataInputPaths,
        txSignDataOutputPaths = tsd.txSignDataOutputPaths,
        txSignDataFeeRate = tsd.txSignDataFeeRate,
        txSignDataFingerprint = tsd.txSignDataFingerprint,
        txSignDataReplaces = tsd.txSignDataReplaces,
        txSignDataLabel = tsd.txSignDataLabel
      }
  where
    net = network @m
    notRead reason = "The transaction does not read as a transaction of " <> net.name <> ": " <> ownWords reason
    -- The one reason that a transaction of a network does not read on
    -- another, in the words of hw: the reader of haskoin-core gives it in
    -- the words of a parser
    ownWords reason
      | not net.segWit && any (not . null . (.witness)) (tsd.txSignDataTx : tsd.txSignDataInputs) =
          net.name <> " has no SegWit, and the transaction, or one that it spends from, has a witness"
      | otherwise = reason

-- | The same file, as one of a transaction of the network given, or the
-- refusal of 'signDataOnNetwork'. It names its network only when that is
-- the network given.
txFileOnNetwork :: (HwNetwork n, HwNetwork m) => Network m -> TxFile n -> Either String (TxFile m)
txFileOnNetwork net file = do
  tsd <- signDataOnNetwork file.txFileData
  return
    TxFile
      { txFileNetwork = net <$ (sameNetwork net =<< file.txFileNetwork),
        txFileData = tsd,
        txFilePathLabels = file.txFilePathLabels,
        txFileInputLabels = file.txFileInputLabels
      }

{- Signatures -}

-- | Whether every input of the transaction carries a signature: a script,
-- or witness data for a SegWit coin. Only their presence is checked here;
-- "Haskoin.Wallet.Tx.Signing" verifies the signatures themselves.
isSigned :: Tx n -> Bool
isSigned tx = not (null tx.inputs) && and (signedInputs tx)

-- | Whether each input of the transaction carries a signature, in the
-- order of the inputs: a script, or witness data for a SegWit coin, as
-- 'isSigned' looks at them
signedInputs :: Tx n -> [Bool]
signedInputs tx = zipWith signedInput tx.inputs witnesses
  where
    -- One witness stack per input, or none at all in a legacy transaction
    witnesses = tx.witness <> repeat []
    signedInput :: TxIn -> WitnessStack -> Bool
    signedInput input stack = not (BS.null input.script) || not (null stack)

-- | The hash of a transaction without its signatures: the input scripts
-- and the witnesses cleared, so it is the same before and after signing.
-- It identifies a pending transaction. This is haskoin-core's
-- nosigTxHash, which clears the witnesses too since haskoin-core 1.5.0.
nosigHash :: Tx n -> TxHash
nosigHash = nosigTxHash

-- | The hash hw shows for a transaction in preparation: its nosigHash until
-- it is signed, then its id, which the network and the explorers know. The
-- commands take either hash.
shownHash :: Tx n -> TxHash
shownHash tx = if isSigned tx then txHash tx else nosigHash tx

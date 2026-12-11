{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Analysis and signing of wallet transactions.
--
-- A transaction of the wallet is one of a pool: the accounts of a
-- portfolio on one network, a BIP44 one with P2PKH addresses and, where
-- the network has SegWit, a BIP84 one with P2WPKH addresses
-- ("Haskoin.Wallet.Keys".'keyAddress'). One transaction may spend coins of
-- both. A t'TxSignData' carries a transaction, the transactions it spends
-- from and the paths of the portfolio's own inputs and outputs, each with
-- the kind of its account. 'parseTxSignData' summarizes it against the
-- public keys of the accounts, for the commands that display or store it,
-- and 'signWalletTx' signs it with their private keys:
--
-- 1. finds the coin spent by every input in the dependent transactions;
-- 2. checks that the transaction has inputs and outputs and spends every
--    coin once, that the input and output paths are of the two chains of
--    an account, \/0\/n and \/1\/n, and derive exactly the portfolio's
--    addresses in the transaction, and computes the fee and the amount;
-- 3. checks that no output path lies beyond 'furthestIndex' of its chain
--    ('checkOutputReach'), as the reader of a file does once it knows the
--    portfolio;
-- 4. signs every input of the portfolio, which must be a coin of the kind
--    of the account its path names, with the key derived from that path
--    below the key of that account: a P2PKH coin with the legacy digest, a
--    P2WPKH coin with the digest of BIP 143, its signature in the witness.
--    An input that is not the portfolio's must already be signed;
-- 5. verifies every input of the signed transaction against the output
--    script of its coin, and that every signature has the sighash the
--    wallet signs with;
-- 6. reports the signed transaction with the t'TxInfo' of the signed bytes,
--    its size in virtual bytes.
--
-- A transaction file carries the labels of the portfolio's addresses in
-- the transaction, by their paths, and those of the transactions its
-- coins come from.
-- 'parseTxFile' reads a file with them, 'labelsFromFile' puts them on a
-- t'TxInfo', and 'labelledTxFile' writes them from one.
module Haskoin.Wallet.Tx.Signing
  ( furthestIndex,
    checkOutputReach,
    parseTxSignData,
    parseOutsideTxSignData,
    parseTxFile,
    labelsFromFile,
    labelledTxFile,
    signWalletTx,
    signInputs,
    outsideInputs,
    outsideUnsigned,
    verifySignedTx,
    SpentCoin (..),
    spentCoins,
    coinSigInput,
    walletSigHash,
    sigHashName,
    offChainPath,
  )
where

import Control.Monad (foldM, forM_, guard, unless, when)
import Data.Bits ((.&.))
import Data.Containers.ListUtils (nubOrd)
import Data.List (zip4)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import qualified Data.Text as Text
import Data.Word (Word32, Word64)
import Haskoin
import Haskoin.Wallet.CashTokens (holdsTokens, tokensRefusal)
import Haskoin.Wallet.Database.TxInfo
  ( MyInputs (..),
    MyOutputs (..),
    PendingStatus (..),
    TxInfo (..),
    TxStatus (..),
    TxSummary (..),
    TxType (..),
    noTxTags,
    paidByAddress,
    relabelPaths,
    spentTxids,
    txType,
  )
import Haskoin.Wallet.Keys (AccountKind, PoolPath (..), isChainPath, keyAddress, kindCoinName, kindName, poolPathText, spendsScript)
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Size (accountOutputKind, accountOutputSize, inputKind, inputVirtualSize, outputDustLimit, scriptOutputKind, signedTxSize, txSize)
import Haskoin.Wallet.Util (addrToString, safeSubtract)
import Numeric.Natural (Natural)

{- Entry points -}

-- | The transaction of the signing data as a pool sees it, given the kind
-- and the public key of each of its accounts: its summary, and its status
-- as a transaction in preparation, signed or not. Fails when the signing
-- data is not consistent, or when an input or output is at an address the
-- network cannot write. How far its output paths lie is not looked at
-- here: a reader finds the portfolio of a file by whether its summary
-- reads, and then checks them ('checkOutputReach').
parseTxSignData :: Network -> [(AccountKind, XPubKey)] -> TxSignData -> Either String TxInfo
parseTxSignData net accounts tsd = do
  coins <- spentCoins net tsd
  summary <- summarize net accounts tsd coins
  let tx = tsd.txSignDataTx
      txid = if isSigned tx then Just (txHash tx) else Nothing
  -- What only the database knows, the wallet's own state, is filled in
  -- for a transaction it holds
  return $ TxInfo summary (Pending (PendingStatus (nosigHash tx) txid False False Nothing tsd.txSignDataReplaces)) tsd.txSignDataLabel Map.empty Map.empty noTxTags Map.empty []

-- | The transaction of signing data that involves no portfolio of the
-- wallet, as a sweep between outside addresses: its summary, as
-- 'parseTxSignData' gives it, with every input and output another
-- wallet's. The paths it may have are those of an account the wallet does
-- not have.
parseOutsideTxSignData :: Network -> TxSignData -> Either String TxInfo
parseOutsideTxSignData net = parseTxSignData net []

{- Files -}

-- | The transaction of a file as the pool sees it, with its labels as
-- the file carries them, not as this wallet has them: an offline computer
-- has none of its own
parseTxFile :: Network -> [(AccountKind, XPubKey)] -> TxFile -> Either String TxInfo
parseTxFile net accounts file =
  labelsFromFile file <$> parseTxSignData net accounts (txFileData file)

-- | The transaction with its labels as a file carries them: those of the
-- portfolio's addresses, by their paths, and those the coins it spends show.
-- An address or a coin the file does not label has none. A label at a
-- path, or of a transaction, that the transaction does not touch is left
-- aside.
labelsFromFile :: TxFile -> TxInfo -> TxInfo
labelsFromFile file info =
  (relabelPaths labelOf info)
    { txInfoInputLabels = Map.restrictKeys (txFileInputLabels file) (Set.fromList (spentTxids (txInfoSummary info)))
    }
  where
    labelOf path = Map.findWithDefault "" path (txFilePathLabels file)

-- | The file of a transaction of the portfolio, with its labels as the
-- summary has them: those of its addresses that have one, by their paths,
-- and those the coins it spends show
labelledTxFile :: Network -> TxInfo -> TxSignData -> TxFile
labelledTxFile net info tsd = TxFile (Just net) tsd (Map.fromList labelled) (txInfoInputLabels info)
  where
    summary = txInfoSummary info
    mine =
      [(i.myInputsPath, i.myInputsLabel) | i <- Map.elems summary.summaryMyInputs]
        <> [(o.myOutputsPath, o.myOutputsLabel) | o <- Map.elems summary.summaryMyOutputs]
    labelled = [(path, label) | (path, label) <- mine, not (Text.null label)]

-- | Check that every input of a signed transaction carries a valid signature
-- for the coin it spends
verifySignedTx :: Network -> TxSignData -> Either String ()
verifySignedTx net tsd = do
  coins <- spentCoins net tsd
  verifyInputs net tsd.txSignDataTx coins

-- | Sign a transaction of a pool with the private keys of its accounts,
-- each with its kind. One call signs the inputs of every account, so a
-- payment that spends BIP44 and BIP84 coins together is signed at once.
-- An output path beyond 'furthestIndex' is refused first
-- ('checkOutputReach').
signWalletTx ::
  Network ->
  TxSignData ->
  [(AccountKind, XPrvKey)] ->
  Either String (TxSignData, TxInfo)
signWalletTx net tsd accountKeys = do
  when (isSigned tsd.txSignDataTx) $ Left "The transaction is already signed"
  let accountPubs = [(kind, deriveXPubKey key) | (kind, key) <- accountKeys]
  coins <- spentCoins net tsd
  summary <- summarize net accountPubs tsd coins
  checkOutputReach tsd
  -- The builder refuses a fee rate of zero; the signer checks the fee itself
  when (summary.summaryFee == 0) $ Left "The transaction pays no fee"
  signedTx <- signInputs net accountKeys summary.summaryMyInputs tsd.txSignDataTx coins
  verifyInputs net signedTx coins
  let signedData = tsd {txSignDataTx = signedTx}
  -- Summarized again: the signed transaction has its real size and its id
  info <- parseTxSignData net accountPubs signedData
  return (signedData, info)

{- Coins -}

-- | A coin spent by the transaction
data SpentCoin = SpentCoin
  { outpoint :: !OutPoint,
    value :: !Word64,
    -- | The output script of the coin, as found in the dependent transaction
    script :: !ScriptOutput,
    address :: !Address
  }

-- | The coin spent by every input, in the order of the inputs. hw names a
-- coin by its address, the one haskoin-core gives its script on the
-- network. A coin without one is refused as non-standard: one paid to a
-- public key itself (P2PK) has no address, and the P2PKH address of its
-- key would mislead, since it is not spent as a P2PKH coin.
--
-- A coin of Bitcoin Cash that holds tokens is refused by name
-- ("Haskoin.Wallet.CashTokens"). Every command that signs or sends a
-- transaction reads its coins here, so this is the last barrier between
-- hw and such a coin, whatever chose the coins of the transaction.
spentCoins :: Network -> TxSignData -> Either String [SpentCoin]
spentCoins net tsd = mapM spentCoin tsd.txSignDataTx.inputs
  where
    outputs =
      Map.fromList [(txHash tx, tx.outputs) | tx <- tsd.txSignDataInputs]
    spentCoin :: TxIn -> Either String SpentCoin
    spentCoin input = do
      let op = input.outpoint
      txOut <-
        maybe (Left "Referenced input transactions are missing") Right $
          nth op.index =<< Map.lookup op.hash outputs
      when (holdsTokens net txOut.script) $ Left tokensRefusal
      script <- either (const nonStandard) Right $ decodeSerial txOut.script
      address <- maybe nonStandard Right $ outputAddress net script
      return SpentCoin {outpoint = op, value = txOut.value, script, address}
    nonStandard = Left "There are non-standard inputs in the transaction"
    nth i xs = listToMaybe $ drop (fromIntegral i) xs

-- | The signing parameters of a coin: its output script and value, signed
-- with SIGHASH_ALL (with the FORKID flag on Bitcoin Cash networks). The
-- coin holds no tokens: hw never spends one that does
-- ('Haskoin.Wallet.CashTokens.tokensRefusal'), so the signature commits to
-- none.
coinSigInput :: Network -> SpentCoin -> SigInput
coinSigInput net coin =
  SigInput coin.script coin.value Nothing coin.outpoint (walletSigHash net) Nothing

-- | SIGHASH_ALL, with the FORKID flag on Bitcoin Cash networks
walletSigHash :: Network -> SigHash
walletSigHash net
  | isJust net.sigHashForkId = setForkIdFlag sigHashAll
  | otherwise = sigHashAll

-- | The name of a sighash, as Bitcoin Core shows it: ALL, NONE or SINGLE,
-- with ANYONECANPAY and FORKID after a bar when their flags are set, and
-- the number of one that is none of these
sigHashName :: SigHash -> String
sigHashName sh = base <> concat ["|ANYONECANPAY" | anyoneCanPay sh] <> concat ["|FORKID" | hasForkIdFlag sh]
  where
    base = case sh .&. 0x1f of
      1 -> "ALL"
      2 -> "NONE"
      3 -> "SINGLE"
      _ -> show (fromIntegral sh :: Word32)

{- Summary -}

-- | The summary of the transaction of the signing data: the inputs and
-- outputs that are the portfolio's, told by the paths and by the kind and
-- public key of each account of the pool, the fee, the amount and the
-- size in virtual bytes, that of the bytes once signed and an estimate
-- before. Without an account, no input or output is the portfolio's.
summarize :: Network -> [(AccountKind, XPubKey)] -> TxSignData -> [SpentCoin] -> Either String TxSummary
summarize net accounts tsd coins = do
  when (null coins) $ Left "The transaction has no inputs"
  when (null tx.outputs) $ Left "The transaction has no outputs"
  when (length (nubOrd outpoints) /= length coins) $
    Left "The transaction spends the same coin twice"
  forM_ (tsd.txSignDataInputPaths <> tsd.txSignDataOutputPaths) $ \path ->
    unless (isChainPath (pathInAccount path)) $ Left (offChainPath path)
  outputs <- mapM outputAddress' tx.outputs
  fee <-
    maybe (Left "Fee is negative") Right $
      sum (fromIntegral . (.value) <$> coins) `safeSubtract` sum (snd <$> outputs)
  inputPaths <-
    pathAddresses
      "Input derivations don't match the transaction inputs"
      tsd.txSignDataInputPaths
      ((.address) <$> coins)
  outputPaths <-
    pathAddresses
      "Output derivations don't match the transaction outputs"
      tsd.txSignDataOutputPaths
      (fst <$> outputs)
  -- The coins of each address in the order of the inputs: each new one
  -- goes in front, and the lists are turned around once at the end
  let inputsByAddress = Map.map reverse $ Map.fromListWith (<>) [(c.address, [c]) | c <- coins]
      (outputsByAddress, repeatedOutputs) = paidByAddress outputs
      myInputs =
        Map.intersectionWith
          (\spent path -> MyInputs (coinsValue spent) path "" ((.outpoint) <$> spent))
          inputsByAddress
          inputPaths
      otherInputs = Map.map coinsValue $ inputsByAddress `Map.difference` inputPaths
      myOutputs =
        Map.intersectionWith (\v path -> MyOutputs v path "") outputsByAddress outputPaths
      otherOutputs = outputsByAddress `Map.difference` outputPaths
      amount =
        toInteger (sum $ (.myOutputsValue) <$> myOutputs)
          - toInteger (sum $ (.myInputsValue) <$> myInputs)
      estimated = estimatedSize tsd.txSignDataFeeRate fee (Map.keysSet inputPaths) coins tx
      size
        | isSigned tx = signedTxSize tx
        | otherwise = estimated
      -- What the fee pays beyond the requested rate on the size the builder
      -- estimated, which signing does not change: the change that was not
      -- worth an output. Only a transaction of the wallet's own coins has
      -- change folded into its fee; one that spends other coins, a sweep,
      -- pays what its builder decided and has no change. The rate comes
      -- from the file, so the excess is change only while a change output
      -- could not have held it: what is left once that output is paid for
      -- at the rate is below its dust limit, as the builder drops it.
      -- Beyond that, the fee is shown as it is, with no word to explain it.
      -- The signing data does not say the type the change would have had,
      -- so the limit is that of the types of the coins spent, the higher
      -- one when they are of both.
      changeInFee = do
        guard (Map.null otherInputs)
        rate <- tsd.txSignDataFeeRate
        let excess = fee - min fee (rate * estimated)
            droppedBelow kind = outputDustLimit (accountOutputKind kind) + rate * fromIntegral (accountOutputSize kind)
            spentKinds = nubOrd [i.myInputsPath.pathKind | i <- Map.elems myInputs]
        guard (not (null spentKinds))
        guard (excess < maximum (droppedBelow <$> spentKinds))
        return excess
  return
    TxSummary
      { -- Without an address of the portfolio in it, the amount is 0,
        -- which says nothing of the transaction
        summaryType = if Map.null myInputs && Map.null myOutputs then TxExternal else txType (not (Map.null myOutputs)) amount fee,
        summaryAmount = amount,
        summaryFee = fee,
        summaryChangeInFee = changeInFee,
        summarySize = size,
        summaryLockTime = tx.locktime,
        summaryVersion = tx.version,
        summarySequences = (.sequence) <$> tx.inputs,
        summaryMyOutputs = myOutputs,
        summaryOtherOutputs = otherOutputs,
        summaryRepeatedOutputs = repeatedOutputs,
        summaryNonStdOutputs = [],
        summaryMyInputs = myInputs,
        summaryOtherInputs = otherInputs,
        summaryNonStdInputs = []
      }
  where
    tx = tsd.txSignDataTx
    outpoints = (.outpoint) <$> coins
    outputAddress' :: TxOut -> Either String (Address, Natural)
    outputAddress' txOut = do
      script <- either (const nonStandard) Right $ decodeSerial txOut.script
      address <- maybe nonStandard Right $ outputAddress net script
      return (address, fromIntegral txOut.value)
    nonStandard = Left "There are non-standard outputs in the transaction"
    coinsValue :: [SpentCoin] -> Natural
    coinsValue spent = sum $ fromIntegral . (.value) <$> spent
    -- The addresses of the portfolio at the paths, each of the kind of
    -- its account and derived from the key of that account, each path
    -- once, and all of them present in the transaction; none without an
    -- account. A path of a kind the pool has no account of is refused.
    pathAddresses :: String -> [PoolPath] -> [Address] -> Either String (Map Address PoolPath)
    pathAddresses err paths present
      | null accounts = return Map.empty
      | otherwise = do
          derived <- mapM addressAt paths
          let addresses = Map.fromList derived
          unless (Map.size addresses == length paths && all (`Set.member` Set.fromList present) (Map.keys addresses)) $
            Left err
          return addresses
    addressAt :: PoolPath -> Either String (Address, PoolPath)
    addressAt path = case lookup path.pathKind accounts of
      Just accountPub -> do
        key <- derivePubPath path.pathInAccount accountPub
        Right (keyAddress path.pathKind key, path)
      Nothing -> Left ("The path " <> cs (poolPathText path) <> " is of a " <> cs (kindName path.pathKind) <> " account, which the portfolio does not have on " <> net.name)

-- | The furthest index of a chain of an account that hw pays: an output
-- of the portfolio at \/0\/n or \/1\/n is refused when n is beyond it
-- ('checkOutputReach').
--
-- A file can name any index for its change, and no wallet looks for
-- funds at \/1\/2000000000: the limit keeps a file from stranding them
-- there. It is a fixed number because the signer has nothing to measure
-- an index against. An offline computer generates no address, so it does
-- not know how far the chains of the wallet go. The coins that the file
-- spends say nothing either: whoever can write an output at a far index
-- holds the public key of the account, and can first pay a coin to an
-- address just as far, for the file to spend. The limit was once a
-- thousand addresses past the addresses held and the coins spent, and
-- such a coin moved it.
--
-- The number is the one of the firmware of Trezor, which treats a change
-- output past it as a payment to somebody else. No wallet has a million
-- addresses on a chain, so the limit refuses no genuine file. Below it,
-- the signer cannot tell whether a recovery from the mnemonic would find
-- an output: a computer that syncs can, and its views say so
-- ("Haskoin.Wallet.Database.PastGap").
furthestIndex :: KeyIndex
furthestIndex = 1000000

-- | Refuse an output path of an account beyond 'furthestIndex' of its
-- chain. A path not of the two chains is refused apart ('isChainPath').
-- An input is not looked at: a coin is spent from where it is.
checkOutputReach :: TxSignData -> Either String ()
checkOutputReach tsd =
  forM_ tsd.txSignDataOutputPaths $ \path ->
    case pathToList path.pathInAccount of
      [_, index] | index > furthestIndex -> Left (farPath path)
      _ -> Right ()

-- | The refusal of an output path beyond 'furthestIndex'
-- ('checkOutputReach')
farPath :: PoolPath -> String
farPath path =
  "The path "
    <> cs (poolPathText path)
    <> " of an output is beyond the index "
    <> show furthestIndex
    <> ", the furthest that hw pays along a chain of an account"

-- | The refusal of a path at which an account has no address: a path
-- of a chain other than its two ('Haskoin.Wallet.Keys.isChainPath'). hw
-- neither shows nor signs a transaction with one, and writes none to a
-- file.
offChainPath :: PoolPath -> String
offChainPath path =
  "The path " <> cs (poolPathText path) <> " is of no address of the account: its addresses are at /0/n and /1/n"

-- | The size the builder estimated, which the fee was set on, from the
-- kinds of the coins and the scripts of the outputs.
--
-- The signing data does not say whether a P2PKH coin from outside the
-- portfolio belongs to an uncompressed key, whose input is 32 bytes
-- longer. The builder of a sweep counted each such coin as it knew its
-- key, or for an uncompressed key when it did not
-- ("Haskoin.Wallet.Tx.Sweep"), and a sweep has no change, so its fee is
-- its rate times that size. So the fee and the rate of the file tell how
-- many of the coins were counted longer. The view before signing then
-- shows the rate that was asked for, not one counted again on a smaller
-- size. A file without a rate, of another wallet, tells nothing: its
-- coins are counted for a compressed key, as most are. So are the coins of
-- the portfolio, whose keys are compressed, and a coin of a kind hw cannot
-- sign.
estimatedSize :: Maybe Natural -> Natural -> Set.Set Address -> [SpentCoin] -> Tx -> Natural
estimatedSize rateM fee own coins tx = smallest + longer * countedLonger
  where
    smallest =
      fromIntegral $
        txSize (fromMaybe InputPKHash . inputKind . (.script) <$> coins) (scriptOutputKind . (.script) <$> tx.outputs)
    -- The coins whose key may be uncompressed
    outside = fromIntegral $ length [() | SpentCoin {script = PayPKHash _, address} <- coins, address `Set.notMember` own]
    longer = fromIntegral (inputVirtualSize InputUncompressedPKHash - inputVirtualSize InputPKHash)
    countedLonger = case rateM of
      Just rate | rate > 0 -> min outside (fromMaybe 0 ((fee `div` rate) `safeSubtract` smallest) `div` longer)
      _ -> 0

{- Signing -}

-- | The inputs of a transaction that spend no coin of the portfolio of
-- the summary, each with its place among the inputs, its coin, and
-- whether it carries a signature already.
--
-- They tell which secret signs a transaction, before any is asked. The
-- mnemonic signs the coins of the portfolio, and leaves the other inputs
-- as they are ('signInputs'): with every input outside, it signs nothing.
-- The private keys of the coins sign the inputs outside, in a sweep
-- ("Haskoin.Wallet.Tx.Sweep"): with no input outside, the transaction is a
-- payment of the wallet, and the user holds no private key of its coins.
outsideInputs :: Network -> TxSummary -> TxSignData -> Either String [(Int, SpentCoin, Bool)]
outsideInputs net summary tsd = do
  coins <- spentCoins net tsd
  return
    [ outside
    | outside@(_, coin, _) <- zip3 [0 ..] coins (signedInputs tsd.txSignDataTx),
      coin.address `Map.notMember` summary.summaryMyInputs
    ]

-- | The refusal of an input that spends no coin of the wallet and that
-- nobody signed: the mnemonic cannot finish the transaction
outsideUnsigned :: Network -> Int -> SpentCoin -> String
outsideUnsigned net i coin =
  ("The coin of " <> describeInput net i coin <> " is not of this wallet, and the input is not signed yet: ")
    <> "hw signs the coins of the wallet once the other signers have signed theirs"

-- | Sign every input of the portfolio with the key derived from the path
-- of its address, below the private key of the account of its kind. An
-- account signs the coins of its kind alone: P2PKH coins for a BIP44
-- account, P2WPKH coins for a BIP84 one, with the digest of BIP 143 and
-- the signature in the witness, which haskoin-core's signer does by the
-- script of the coin. An input that is not the portfolio's is left as it
-- is: it must already be signed.
signInputs ::
  Network -> [(AccountKind, XPrvKey)] -> Map Address MyInputs -> Tx -> [SpentCoin] -> Either String Tx
signInputs net accountKeys myInputs tx coins =
  foldM signInput' tx (zip3 [0 ..] coins (signedInputs tx))
  where
    -- An input that is not the wallet's must already carry a signature, in
    -- its script or in its witness, as another signer finalized it
    signInput' :: Tx -> (Int, SpentCoin, Bool) -> Either String Tx
    signInput' partial (i, coin, signedAlready) =
      case Map.lookup coin.address myInputs of
        Just mine
          -- The summary refuses such a path before anything is signed; the
          -- one place a private key is derived from a path does not rely
          -- on that
          | not (isChainPath mine.myInputsPath.pathInAccount) ->
              Left (offChainPath mine.myInputsPath)
          | spendsScript kind coin.script -> do
              accountKey <-
                maybe (Left (describeInput net i coin <> " is of a " <> cs (kindName kind) <> " account, and no key of one was given")) Right $
                  lookup kind accountKeys
              key <- inputKey accountKey mine.myInputsPath.pathInAccount
              signInput net partial i (coinSigInput net coin) key
          | otherwise ->
              Left $ describeInput net i coin <> " is not a " <> kindCoinName kind <> " coin"
          where
            kind = mine.myInputsPath.pathKind
        Nothing
          | not signedAlready -> Left (outsideUnsigned net i coin)
          | otherwise -> return partial
    inputKey accountKey path = (\derived -> wrapSecKey True derived.key) <$> derivePath path accountKey

-- | Check every input of the signed transaction against the output script
-- of its coin, and that every signature in it has the sighash the wallet
-- signs with. Another signer can give a valid signature with another
-- sighash, which commits to less than the whole transaction: with NONE,
-- anyone could change where the coins go once the transaction is out.
--
-- The transaction is then verified as a whole, with haskoin-core's
-- verifyStdTx, which also refuses a coin spent twice and outputs that pay
-- more than the coins hold. The inputs are checked one by one first, to
-- name the input that fails.
verifyInputs :: Network -> Tx -> [SpentCoin] -> Either String ()
verifyInputs net tx coins = do
  forM_ (zip4 [0 ..] coins stacks tx.inputs) $ \(i, coin, stack, input) -> do
    unless (verifyStdInput net tx spent i) $
      Left $
        "Invalid signature for " <> describeInput net i coin
    forM_ (inputSigHashes net input stack) $ \sh ->
      unless (sh == walletSigHash net) $
        Left $
          "The signature of " <> describeInput net i coin <> " has the sighash " <> sigHashName sh <> ", not " <> sigHashName (walletSigHash net)
  unless (verifyStdTx net tx spent) $
    Left "The transaction does not verify: it spends a coin twice, or pays more than its coins hold"
  where
    stacks = tx.witness <> repeat []
    -- The coins as the verifier takes them: it finds the coin of an input
    -- by its outpoint, and none holds tokens ('coinSigInput')
    spent = [(coin.script, coin.value, Nothing, coin.outpoint) | coin <- coins]

-- | The sighash of every signature of an input: those of its script when
-- it is a standard one, and those of the items of its witness that are
-- signatures. A script or an item that is no signature has none; the
-- verification against the coin is what says whether the input is signed.
inputSigHashes :: Network -> TxIn -> WitnessStack -> [SigHash]
inputSigHashes net input stack = ofScript <> ofWitness
  where
    ofScript = maybe [] signaturesOf (eitherToMaybe (unmarshal net input.script))
    ofWitness = [sh | item <- stack, Just (TxSignature _ sh) <- [eitherToMaybe (decodeTxSig net item)]]
    signaturesOf :: ScriptInput -> [SigHash]
    signaturesOf scriptInput = case scriptInput of
      RegularInput simple -> ofSimple simple
      ScriptHashInput simple _ -> ofSimple simple
      -- The input of a P2SH-P2WPKH coin pushes its witness script alone:
      -- its signature is in the witness
      NestedWitnessInput _ -> []
    ofSimple simple = [sh | TxSignature _ sh <- case simple of SpendPK s -> [s]; SpendPKHash s _ -> [s]; SpendMulSig ss -> ss]

describeInput :: Network -> Int -> SpentCoin -> String
describeInput net i coin =
  "input " <> show i <> " (" <> addrToString net coin.address <> ")"

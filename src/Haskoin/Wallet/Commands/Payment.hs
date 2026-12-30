{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Preparing a payment: preparetx, preparesendall and fees. A payment is
-- built from the coins of the active portfolio on a network
-- ("Haskoin.Wallet.Tx.Building", "Haskoin.Wallet.Tx.SendAll") and kept
-- unsigned among the pending transactions, which locks its coins (the
-- type t'Prepared').
--
-- The questions before a payment are asked here: a fee rate that looks
-- like a typo ('confirmFeeRate'), a wallet that is behind the chain
-- ('confirmBehind'), coins of different tags spent together
-- ('confirmMixing'), and the dust coins of a payment of everything
-- ('coinsWithDust'). send and sendall start with the same steps
-- ('preparePayment', 'prepareSendAll'). bumpfee and the sweeps ask the
-- same questions, and keep what they prepare the same way
-- ('storePrepared').
module Haskoin.Wallet.Commands.Payment
  ( withLabel,
    storePrepared,
    confirmFeeRate,
    behindTheChain,
    confirmBehind,
    confirmMixing,
    chooseFeeRate,
    cmdFees,
    PreparedTx (..),
    preparedAnswer,
    cmdPrepareTx,
    preparePayment,
    cmdPrepareSendAll,
    prepareSendAll,
    dustOptions,
    coinsWithDust,
    namingContactLabel,
  )
where

import Control.Monad (filterM, forM, unless, void, when, (<=<))
import Control.Monad.Except (ExceptT (..), catchError, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List (intercalate, isPrefixOf, nub, partition)
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word64)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Amounts (AmountUnit (..), UnitChoice, amountWithUnit, paymentUnit, unitOn)
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Pager (showBeforeQuestion)
import Haskoin.Wallet.Cli.PrettyPrinter.Base (agoText)
import Haskoin.Wallet.Cli.PrettyPrinter.Payment (dustReportDoc, feeRatesDoc, mixingDoc)
import Haskoin.Wallet.Cli.Prompt
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Run (runDBResponse, runResponse)
import Haskoin.Wallet.Commands.Scope (notInNamed, shownAmong, unknownAt, workplaceOf)
import Haskoin.Wallet.Commands.ShortId (walletCoinAt)
import Haskoin.Wallet.Commands.TxFile (writeOutput)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.BestBlock (BestBlock (..), getBest, staleHeight)
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.Contact (contactLabels)
import Haskoin.Wallet.Database.PastGap (fillPastGap)
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.Tag
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, Reason (Declined), failBecause, failWith, failureSaying, failureText, orFail, reworded)
import Haskoin.Wallet.FileIO
import Haskoin.Wallet.Keys
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), onNetwork)
import Haskoin.Wallet.ShortId
import Haskoin.Wallet.Store
import Haskoin.Wallet.Tags (Tag, tagText)
import Haskoin.Wallet.Tx.Building (ChangeTo (..), CoinControl (..), PreparedPayment (..), buildTxSignData, candidateCoins)
import Haskoin.Wallet.Tx.CoinSelection (FeePayer (..), chosenDoNotCover, coinKind, coinsDoNotCover)
import Haskoin.Wallet.Tx.Dust (DustReport (dustCoins), SizedCoin (coin), dustQuestion, isDustCoin, spendingAmounts)
import Haskoin.Wallet.Tx.FeeRates
import Haskoin.Wallet.Tx.LockTime (isStale, lockTimeFor)
import Haskoin.Wallet.Tx.Mixing (SpentGroup (..), joinsOutsideTags, spentGroups)
import Haskoin.Wallet.Tx.Recipient (Share, checkChangeApart, checkPaidOnce, checkSharing, isNotCovered, labelNotAddress, readPayments, readRecipients, recipientByLabel)
import Haskoin.Wallet.Tx.SendAll (buildSendAllSignData, noCoinsToSend, sendAllDustReport, walletSized)
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Size (checkFeeRate, highFeeRate)
import Haskoin.Wallet.Util
import Numeric.Natural (Natural)
import System.Random (initStdGen)

-- | The signing data of a transaction just prepared, with the label of
-- --label, if given
withLabel :: Maybe Text -> TxSignData n -> TxSignData n
withLabel labelM tsd = tsd {txSignDataLabel = fromMaybe noLabel labelM}

-- | Keep a transaction of the pool just prepared, among its pending
-- transactions and in the --output file when there is one, and give its
-- summary. The address --change-back named, if any, may be
-- used or held by another pending transaction ('importPreparedTx'). The
-- tags are those the payment named with --spend-from-tag, whose locks it
-- opens.
--
-- The summary is the one of the transaction as the wallet now holds it
-- ('pendingSummary'), so that the answer shows the time it was created,
-- as pendingtxs and show do from then on. The signing data alone has no
-- time, and the answer started with "time unknown" before.
--
-- It also says which of its outputs a recovery from the mnemonic would
-- not find ('fillPastGap'), for the answer and for the view that send
-- shows before the mnemonic. A payment takes the next change address,
-- which a recovery finds, so this speaks of an address of the portfolio
-- that the user pays far along a chain.
storePrepared :: (HwNetwork n) => Config -> Pool n -> Maybe (Address n) -> [Tag] -> Maybe FilePath -> TxSignData n -> ExceptT Failure (DB IO) (TxInfo n)
storePrepared cfg pool changeBackM opened output tsd = do
  pendingHash <- importPreparedTx pool changeBackM opened tsd
  info <- fillPastGap (configGap cfg) pool =<< pendingSummary =<< requireInPool pool pendingHash
  writeOutput (Just pool) pool.poolNetwork output info tsd
  return info

-- | Ask before preparing a transaction at a fee rate above 'highFeeRate':
-- a rate that high is more often a typo than a choice. A fee rate no
-- transaction can be built with is refused first, without a question.
--
-- --yes answers the question for a rate that the user typed as a number,
-- and for no other. The rate of a level is a number of the store, which
-- hw cannot check, and with --yes nobody reads it before the transaction
-- is signed and sent: a store that lied, or one block with a transaction
-- that paid a fortune, had send --fee-rate high --yes pay 0.9 btc of fee
-- for a payment of 0.001. So a rate of the store above 'highFeeRate' is
-- refused with --yes, with the number to give to pay it all the same. A
-- script then stops, and its owner decides.
confirmFeeRate :: Bool -> ChosenRate -> ExceptT Failure (DB IO) ()
confirmFeeRate yes chosen = do
  orFail $ checkFeeRate feeByte
  when (feeByte > highFeeRate) $ case chosen of
    LevelRate level _ | yes -> failWith (levelAboveYes level feeByte)
    _ -> unless yes $ do
      accepted <-
        askYes terminal (ScriptOption "--yes") $
          "The fee rate of "
            <> perByte feeByte
            <> " is above "
            <> show highFeeRate
            <> ", the most hw takes without asking. Prepare the transaction anyway?"
      unless accepted $ failBecause Declined "The transaction was not prepared: give a lower --fee-rate"
  where
    feeByte = chosenRate chosen

-- | The refusal of the rate of a level above 'highFeeRate' with --yes,
-- with the option that pays it
levelAboveYes :: FeeLevel -> Natural -> String
levelAboveYes level rate =
  "The "
    <> cs (levelName level)
    <> " rate recent blocks paid, "
    <> perByte rate
    <> ", is above "
    <> show highFeeRate
    <> ", the most that --yes takes from the server. To pay it, give the number: --fee-rate "
    <> show rate

-- | Whether the pool that pays is behind the chain. The best block of its
-- network, as the last sync left it, was mined more than eight hours ago
-- ('isStale'), or at a time the wallet does not know. Or the best block is
-- recent, and the pool is stale ('staleHeight'): the sync that brought
-- that block was of another portfolio, and no longer found the block of
-- this one in the chain, so the coins of the pool may no longer exist.
-- Left what to tell the user then, since a sync may also find coins spent
-- or received since. A pool that is behind both ways is asked about once,
-- by the age of the best block: the answer and the way out are the same.
-- It is a sentence for each line of the screen: the fact, the block that
-- shows it, and what a sync may change. On one line they ran past the
-- width of a terminal, with the question after them.
-- Right the height of the best block otherwise, which the lock time of a
-- new transaction is drawn from ('lockTimeFor'), or none before the first
-- sync: a wallet that never synced has no coins to spend, and no height to
-- be behind.
behindTheChain :: (HwNetwork n) => Pool n -> ExceptT Failure (DB IO) (Either [String] (Maybe BlockHeight))
behindTheChain pool = do
  bestM <- getBest pool.poolNetwork
  staleM <- staleHeight pool
  now <- liftIO getCurrentTime
  return $ case bestM of
    Nothing -> Right Nothing
    Just best
      | Just time <- best.blockTime,
        not (isStale now (Just time)) ->
          maybe (Right (Just best.blockHeight)) (Left . replacedAt) staleM
      | Just time <- best.blockTime ->
          Left
            [ "The wallet is behind the chain.",
              "Its best block, " <> show best.blockHeight <> ", was mined " <> agoText now (posixSecondsToUTCTime (fromIntegral time)) <> ".",
              syncMayFind
            ]
      | otherwise ->
          Left
            [ "The wallet may be behind the chain.",
              "It does not know when its best block, " <> show best.blockHeight <> ", was mined.",
              syncMayFind
            ]
  where
    replacedAt height =
      [ "The portfolio may be behind the chain.",
        "The chain may have replaced block " <> show height <> ", where its last sync stopped.",
        syncMayFind
      ]
    syncMayFind = "A sync may find coins spent or received since."

-- | Ask whether to prepare a transaction while the wallet, or the
-- portfolio that pays, is behind the chain, told why, unless --yes. The
-- transaction then gets a lock time of 0, as Bitcoin Core and Electrum
-- give one then. A no stops the command: the alternative is to sync first.
--
-- Each sentence of the reason has a line of its own, and the question
-- comes on the last line, where the answer is typed. The dust coins of
-- sendall are told before their question in the same way.
confirmBehind :: Bool -> [String] -> ExceptT Failure (DB IO) ()
confirmBehind yes why =
  unless yes $ do
    liftIO $ mapM_ (tell terminal) why
    agreed <- askYes terminal (ScriptOption "--yes") "Prepare the transaction anyway, with a lock time of 0?"
    unless agreed $ failBecause Declined "The transaction was not prepared: run sync first"

-- | Ask before a transaction of the pool is kept that joins groups of
-- coins the user keeps apart with tags, unless --yes: the coins it spends
-- do not all have the same tags, as a kyc coin and a p2p coin
-- ("Haskoin.Wallet.Tx.Mixing"). The coin selection picks coins by their
-- value and knows nothing of tags, so the user learns it here, while the
-- coins can still be chosen otherwise.
--
-- The groups are told first, each on a line, then the question on the
-- last line, as given, with what the command fails with after a no. The
-- transaction is given as it was built, before anything is kept: a no
-- leaves no pending transaction, no change address taken and no --output
-- file. The command calls it after its other questions, since the coins
-- are only known once the transaction is built, which the answers to
-- those decide.
--
-- The rule given says whether the groups are asked about: 'joinsOutsideTags'
-- for a payment, and for a replacement whether the coins it adds bring a
-- group ('Haskoin.Wallet.Tx.Mixing.addsGroup').
--
-- --yes says nothing of the groups. The answer of the command shows the
-- tags under each address the transaction spends from, as it always does.
confirmMixing :: (HwNetwork n) => Config -> Bool -> AmountUnit -> Pool n -> ([SpentGroup] -> Bool) -> String -> String -> TxSignData n -> ExceptT Failure (DB IO) ()
confirmMixing cfg yes unit pool asksAbout asked declined tsd =
  unless yes $ do
    groups <- spentGroups <$> txInfoOf pool tsd
    when (asksAbout groups) $ do
      liftIO $ showBeforeQuestion (configNoPager cfg) (mixingDoc unit groups)
      agreed <- askYes terminal (ScriptOption "--yes") asked
      unless agreed $ failBecause Declined declined

-- | 'confirmMixing' for a payment just built, which preparetx, send,
-- preparesendall and sendall ask the same way. The tags are those the
-- payment named with --spend-from-tag: coins that all have them are the
-- group the user asked for ('joinsOutsideTags'). A no says how to choose
-- the coins of one group.
confirmPaymentMixing :: (HwNetwork n) => Config -> Bool -> AmountUnit -> Pool n -> [Tag] -> TxSignData n -> ExceptT Failure (DB IO) ()
confirmPaymentMixing cfg yes unit pool named =
  confirmMixing cfg yes unit pool (joinsOutsideTags named) "Prepare the transaction anyway?" $
    "The transaction was not prepared: --spend-from-tag, --spend-from and --coin choose the coins it spends"

-- | The height the lock time of a new transaction is drawn from, which
-- 'behindTheChain' gives for the pool that pays: none when it is behind
-- the chain and the user agrees to go on ('confirmBehind'), for a lock
-- time of 0
lockTimeHeight :: (HwNetwork n) => Bool -> Pool n -> ExceptT Failure (DB IO) (Maybe BlockHeight)
lockTimeHeight yes pool = do
  behind <- behindTheChain pool
  case behind of
    Left why -> confirmBehind yes why >> return Nothing
    Right heightM -> return heightM

-- | The fee rate of a transaction, in satoshis per virtual byte: the
-- number given, or one of the rates recent blocks paid, read from the
-- store, at the level given. Without either, hw shows those rates and
-- asks, taking a level or a number as --fee-rate does, the median by
-- default. A rate below the lowest the transaction can pay, which a
-- replacement has, is not offered, and a number below it is asked again.
-- The rates and the question go to stderr, to keep the --json answer
-- clean. hw never guesses a rate: without a --fee-rate, a store that
-- cannot be reached stops the command. The rate comes with who said the
-- number (the type t'ChosenRate'), for 'confirmFeeRate'.
chooseFeeRate :: (HwNetwork n) => Config -> Network n -> Store n -> Natural -> Maybe FeeRateChoice -> ExceptT Failure (DB IO) ChosenRate
chooseFeeRate _ _ _ _ (Just (FeeRateOf rate)) = return (TypedRate rate)
chooseFeeRate cfg net store lowest choice = do
  rates <- fromStore $ withExceptT (reworded (<> ". Give a --fee-rate to go on without the rates recent blocks paid")) $ recentFeeRates (configParallelRequests cfg) store
  case choice of
    Just (FeeLevelOf level) -> do
      let rate = rateAt level rates
      when (rate < lowest) $ failWith (levelTooLow level rate)
      liftIO . tell terminal $ "The " <> cs (levelName level) <> " rate recent blocks paid: " <> perByte rate
      return (LevelRate level rate)
    _ -> do
      now <- liftIO getCurrentTime
      liftIO $ showBeforeQuestion (configNoPager cfg) (feeRatesDoc (AnyNetwork net) now rates)
      askAnswer terminal (ScriptOption "--fee-rate") (feeRateQuestion lowest rates) (feeRateAnswer lowest rates)
  where
    levelTooLow level rate =
      "The "
        <> cs (levelName level)
        <> " rate recent blocks paid, "
        <> perByte rate
        <> ", is below "
        <> show lowest
        <> ": give a --fee-rate of at least "
        <> show lowest

-- | Show the fee rates recent blocks paid on the network, read from the
-- store. No wallet is needed.
cmdFees :: Config -> Maybe AnyNetwork -> IO Response
cmdFees cfg netM =
  runResponse $ do
    AnyNetwork net <- return (commandNetwork cfg netM)
    stores <- liftIO $ webStores cfg
    rates <- withExceptT (reworded goingOn) $ recentFeeRates (configParallelRequests cfg) (storeOn stores net)
    return $ ResponseFees (AnyNetwork net) rates
  where
    -- A payment needs no rates of the store: it takes a --fee-rate
    goingOn refusal
      | refusal == noFeesPaid = refusal <> ". A payment can still name its rate with --fee-rate"
      | otherwise = refusal

-- | A transaction just prepared, as the wallet keeps it: what preparetx,
-- preparesendall and bumpfee answer with, and what send and sendall go on
-- from
data PreparedTx n = PreparedTx
  { -- | The pool that pays it
    preparedPool :: !(Pool n),
    -- | Its nosigHash, which names it among the pending transactions
    -- until it is signed
    preparedHash :: !TxHash,
    -- | The transaction as the wallet holds it, with the coins it leaves
    -- in the portfolio, each as coins shows it, and why it stays
    preparedShown :: !(Prepared n)
  }

-- | Keep a transaction of the pool just prepared, as 'storePrepared' does,
-- with the coins it leaves in the portfolio. The tags are those the
-- payment named with --spend-from-tag ('storePrepared').
keepPreparedLeaving :: (HwNetwork n) => Config -> Pool n -> Maybe (Address n) -> [Tag] -> Maybe FilePath -> TxSignData n -> [(OutPoint, LeftReason)] -> ExceptT Failure (DB IO) (PreparedTx n)
keepPreparedLeaving cfg pool changeBackM opened output tsd leftOut = do
  left <- leftCoinsOf pool opened leftOut
  info <- storePrepared cfg pool changeBackM opened output tsd
  place <- poolPlace pool
  return (PreparedTx pool (nosigHash (txSignDataTx tsd)) (Prepared (placePortfolio place) info left))

-- | A transaction just prepared, with the tags of --tag put on it. This is
-- what the command tag does with the hash of the transaction afterwards,
-- done at the moment the user knows what the payment is for. A tag put
-- later is the step that is skipped.
--
-- The tags are kept under the nosigHash, as those of any pending
-- transaction, and go to its txid when a sync finds it on the network
-- ('retirePendingTx'). A tag that is not in the database yet is made, as
-- the command tag makes one. The command is one transaction of the
-- database, so a payment that fails after this leaves neither the tags nor
-- a new tag behind.
--
-- The summary is read again with its tags, since the answer shows them,
-- and send and sendall show the transaction from it before the mnemonic.
-- The --output file is written before, and holds no tag: a file carries
-- the label of a transaction alone.
taggedPrepared :: (HwNetwork n) => [Tag] -> PreparedTx n -> ExceptT Failure (DB IO) (PreparedTx n)
taggedPrepared [] prepared = return prepared
taggedPrepared tags prepared = lift $ do
  tagTx prepared.preparedPool prepared.preparedHash tags
  info <- fillTxInfoTags prepared.preparedPool prepared.preparedShown.preparedInfo
  return prepared {preparedShown = prepared.preparedShown {preparedInfo = info}}

-- | A transaction just prepared, with the tags of the group of its coins
-- on its new change address, when --tag-change asks for them
-- ("Haskoin.Wallet.Database.PendingTx".'changeTakesTags'). The summary is
-- read again with them, since the answer shows the tags of the change
-- under its address. A payment without change tags nothing. A change
-- that takes no tag, because the coins spent share none, is told on
-- stderr: the option was typed to keep the change in a group, and the
-- answer would otherwise look like that of any payment.
changeTaggedPrepared :: (HwNetwork n) => Bool -> PreparedTx n -> ExceptT Failure (DB IO) (PreparedTx n)
changeTaggedPrepared False prepared = return prepared
changeTaggedPrepared True prepared = do
  taken <- lift $ changeTakesTags prepared.preparedPool prepared.preparedShown.preparedInfo.txInfoSummary
  when (any (null . snd) taken) . liftIO $
    tell terminal "--tag-change put no tag on the change address: the coins the payment spends share no tag"
  info <- lift $ fillTxInfoTags prepared.preparedPool prepared.preparedShown.preparedInfo
  return prepared {preparedShown = prepared.preparedShown {preparedInfo = info}}

-- | The answer that shows a transaction just prepared, with the coins it
-- leaves in the portfolio
preparedResponse :: Workplace -> On PreparedTx -> Response
preparedResponse work (On net prepared) = ResponsePrepared (On net prepared.preparedShown) (workRef work)

-- | Keep a transaction of the pool just prepared, as 'storePrepared' does,
-- and answer with the coins it leaves in the portfolio, each as coins
-- shows it, and why it stays
preparedAnswer :: (HwNetwork n) => Config -> Workplace -> Pool n -> Maybe (Address n) -> Maybe FilePath -> TxSignData n -> [(OutPoint, LeftReason)] -> ExceptT Failure (DB IO) Response
preparedAnswer cfg work pool changeBackM output tsd leftOut =
  preparedResponse work . On pool.poolNetwork <$> keepPreparedLeaving cfg pool changeBackM [] output tsd leftOut

-- | What a payment spends from, on its network ('controlledPool'): the
-- pool, the addresses named with --spend-from, and those that have a tag
-- of --spend-from-tag
data PaidFrom n = PaidFrom !(Pool n) ![Address n] ![Address n]

-- | The pool a transaction is prepared from, with the addresses that coin
-- control chose, read on its network. The pool is that of the portfolio
-- the command works in, the active one unless a program named another,
-- on a network: the --network, or else the one the coins of
-- --coin and the addresses of --spend-from are on, or else the default
-- network. Those coins and addresses must be in that portfolio: one
-- in another portfolio is refused, with the portfolio that holds it and,
-- in the active portfolio, the switch to it (@networksAtWork@). A payment
-- from another portfolio than the one the
-- user works in would surprise. The test networks share their keys, so
-- the coins and addresses may be on several networks: --network or the
-- default network then names one ('paymentNetwork'). Each --spend-from
-- address must be one of the pool: the address counts, not its text, so a
-- Bitcoin Cash address is found without its prefix, or in its legacy
-- form.
--
-- A --spend-from path, such as bip44\/1\/0, is one of the active portfolio.
-- It tells the networks where the portfolio has an address at that path,
-- as an address tells the networks that hold it ('rowsAtPath'). The
-- address spent from is then the one at the path on the network of the
-- payment.
--
-- A --spend-from-tag tag chooses every address of the pool that has it,
-- as if each had its own --spend-from. It tells the networks where the
-- active portfolio has an address with the tag. A word that is no tag of
-- the database is refused ('requireTags'), and so is a tag that no
-- address of the active portfolio has, on the network of the payment:
-- the user means to spend something, and a payment built from other coins
-- would not be the one asked for.
--
-- Only the networks hw shows count. A coin or an address the wallet has
-- on hidden networks alone is refused, with the command that shows its
-- network ('shownAmong').
--
-- The addresses named and those of the tags come apart. --coin-type
-- refuses an address named that is of the other type, since the two
-- options disagree about it. A tag is a group, which may hold addresses
-- of both types, so --coin-type narrows it instead ('chosenAddresses').
--
-- With a portfolio named by a program, what the portfolio does not have
-- is refused with the reason 'Haskoin.Wallet.Failure.NotInPortfolio': an address of
-- another portfolio or of none, and a tag that none of its addresses
-- has.
controlledPool :: Config -> Workplace -> Maybe AnyNetwork -> [OutPoint] -> [AddressNamed] -> [Tag] -> ExceptT Failure (DB IO) (On PaidFrom)
controlledPool cfg work netM outpoints spendFrom spendFromTags = do
  portfolio <- requireWorkPortfolio work
  _ <- requireTags spendFromTags
  accounts <- onShownNetworks cfg (accountNetwork . snd) <$> lift (portfolioAccountRows portfolio.portfolioId)
  byTag <- forM spendFromTags $ \tag -> do
    tagged <- lift $ filterM (\(accId, _) -> not . null <$> taggedAddressRows accId [tag]) accounts
    when (null tagged) . throwError $
      unknownAt work $
        "No address of "
          <> portfolioText portfolio
          <> " has the tag "
          <> cs (tagText tag)
          -- A program lists the addresses of the portfolio it named
          <> maybe (": hw addresses --tag " <> cs (tagText tag) <> " lists those of the active portfolio") (const "") (namedPortfolio work)
    return (nub (accountNetwork . snd <$> tagged))
  byCoin <- forM outpoints $ \outpoint -> do
    let what = "The coin " <> shortCoinText outpoint
    holders <- shownAmong cfg what onNetwork . map (accountPool . snd) =<< coinHolders [outpoint]
    networksAtWork work what portfolio holders
  byAddress <- forM spendFrom $ \case
    NamedByAddress typed -> do
      let what = "The address " <> cs typed
      holders <- shownAmong cfg what onNetwork . map (\(_, _, acc) -> accountPool acc) =<< accountsHolding (\_ -> maybeToList (textToAddr typed))
      networksAtWork work what portfolio holders
    NamedByPath kind addrType index -> onShownNetworks cfg id . map snd <$> lift (rowsAtPath cfg portfolio (Just kind) addrType index)
  AnyNetwork net <- orFail $ paymentNetwork cfg netM (nub (concat (byCoin <> byAddress <> byTag)))
  let pool = portfolioPool portfolio net
      place = portfolioPlace portfolio (AnyNetwork net)
  addrs <- forM spendFrom $ \named -> do
    addrM <- poolAddressNamed pool named
    case (addrM, named) of
      (Just addr, _) -> return addr
      (Nothing, NamedByAddress typed) -> throwError (unknownAt work ("The address " <> cs typed <> " is not in " <> placeText place))
      (Nothing, NamedByPath {}) -> failWith (placeText place <> " has no address at " <> addressNamedText named)
  tagged <- forM spendFromTags $ \tag -> do
    held <- map fst <$> taggedPoolAddresses pool tag
    when (null held) $
      throwError (unknownAt work ("No address of " <> placeText place <> " has the tag " <> cs (tagText tag)))
    return held
  return (On net (PaidFrom pool addrs (nub (concat tagged))))

-- | The addresses coin control spends from: those named with
-- --spend-from, and those of the tags of --spend-from-tag that --coin-type
-- keeps. An address of a tag that is of the other type is left out
-- without a word, as a filter leaves out a coin of every coin of the
-- portfolio: --spend-from-tag kyc --coin-type bip44 spends the bip44
-- coins of the tag. An address named is kept whatever its type, and its
-- coins are refused later when the filter leaves them out
-- ('refuseOtherType').
chosenAddresses :: Maybe AccountKind -> [Address n] -> [Address n] -> [Address n]
chosenAddresses coinTypeM named tagged =
  nub (named <> [addr | addr <- tagged, maybe True ((== addressKind addr) . Just) coinTypeM])

-- | The addresses of a pool that have a tag, each with its path in the
-- pool, in the order of the accounts and of their paths: what
-- --spend-from-tag spends from
taggedPoolAddresses :: (HwNetwork n) => Pool n -> Tag -> ExceptT Failure (DB IO) [(Address n, PoolPath)]
taggedPoolAddresses pool tag = do
  accounts <- lift $ poolAccounts pool
  fmap concat . forM accounts $ \(accId, acc) -> do
    rows <- lift $ taggedAddressRows accId [tag]
    forM rows $ \(internal, index, text) -> do
      addr <- orFail $ textToAddrE pool.poolNetwork text
      return (addr, PoolPath (accountKind acc) (chainPath internal index))

-- | The networks of the portfolio a payment is made from that hold a
-- coin or an address the user gave, among the pools that hold it, or the
-- refusal of one that only another portfolio holds: with the switch to
-- that portfolio, for the user of the active portfolio, and with the
-- reason of what the portfolio does not have, for a program that named
-- it ('notInNamed'). The text names what was given, as in "The coin
-- a1075db5:1". Nothing at all holds a coin the wallet does not have,
-- which coin control refuses later, with the reason.
networksAtWork :: Workplace -> String -> Portfolio -> [On Pool] -> ExceptT Failure (DB IO) [AnyNetwork]
networksAtWork work what portfolio holders =
  case ([AnyNetwork net | On net pool <- holders, pool.poolPortfolio == portfolio.portfolioId], holders) of
    ([], On _ holder : _) -> do
      other <- getPortfolio holder.poolPortfolio
      throwError $ case namedPortfolio work of
        Just named -> notInNamed named what (Just ("it is in " <> portfolioText other))
        Nothing -> failureSaying (what <> " is in " <> portfolioText other <> ", not in the active portfolio: run " <> switchCommandText (portfolioRef other) <> " first")
    (networks, _) -> return networks

-- | The network of a payment: the --network, or else the one the coins
-- and addresses of coin control are on, given as the networks that hold
-- them, or else the default network. When they are on several, as the
-- test networks share their keys, the default network is taken if it is
-- one of them. A --network that holds none of them is refused: the coins
-- would not be found there.
paymentNetwork :: Config -> Maybe AnyNetwork -> [AnyNetwork] -> Either String AnyNetwork
paymentNetwork cfg netM held = case (netM, held) of
  (Just net, _)
    | null held || net `elem` held -> Right net
    | otherwise -> Left ("The coins, addresses or tags given are on " <> networksText held <> ", not on the --network " <> net.name)
  (Nothing, []) -> Right (configDefaultNetwork cfg)
  (Nothing, [only]) -> Right only
  (Nothing, several)
    | configDefaultNetwork cfg `elem` several -> Right (configDefaultNetwork cfg)
    | otherwise -> Left ("The coins, addresses or tags given are on " <> networksText several <> ": give the --network")

-- | A refusal of the recipients of a payment, which names the network of
-- the payment when the coins of coin control chose it over the default
-- network. Nothing the user typed names that network, and "The address
-- ... is not valid on bch" blamed an address of the default network that
-- was right there.
onChosenNetwork :: Config -> Maybe AnyNetwork -> Bool -> AnyNetwork -> String -> String
onChosenNetwork cfg netM controlled net refusal
  | isNothing netM && controlled && net /= configDefaultNetwork cfg =
      refusal <> ". The payment is on " <> net.name <> ", the network of the coins, addresses or tags given"
  | otherwise = refusal

-- | Read the recipients typed, and when they are refused and one of them
-- is the label of a contact, say that instead: the reading called the
-- label an address that is not valid
-- ('Haskoin.Wallet.Tx.Recipient.recipientByLabel'). The address book is
-- read after a refusal alone, so a payment that reads costs no query.
namingContactLabel :: [Text] -> ExceptT Failure (DB IO) a -> ExceptT Failure (DB IO) a
namingContactLabel typed reading =
  reading `catchError` \refusal -> do
    labels <- lift contactLabels
    throwError (maybe refusal (\label -> reworded (const (labelNotAddress label)) refusal) (recipientByLabel labels typed))

-- | Refuse the tags of --spend-from-tag whose coins --coin-type all
-- left out, when no address chosen holds a coin. The user knows that the
-- tags have coins, and read "The addresses chosen [...] hold no coins" as
-- false: the refusal says which filter left the coins out, and how many.
refuseEmptiedByType ::
  forall n.
  Maybe AccountKind ->
  -- | The tags of --spend-from-tag
  [Tag] ->
  -- | The addresses chosen ('chosenAddresses')
  [Address n] ->
  -- | The addresses of the tags, of either type
  [Address n] ->
  -- | Every coin of the pool
  [Store.Unspent n] ->
  Either String ()
refuseEmptiedByType kindM tags chosen tagged coins =
  for_ kindM $ \kind ->
    case filter (heldBy tagged) coins of
      left@(coin : _)
        | not (any (heldBy chosen) coins) ->
            Left $
              (theTags <> " no " <> cs (kindName kind) <> " coin: --coin-type " <> cs (kindName kind))
                <> (" left out " <> show (length left) <> " " <> cs (kindName (coinKind coin)) <> (if length left == 1 then " coin" else " coins"))
                <> (" of the " <> if single then "tag" else "tags")
      _ -> Right ()
  where
    heldBy :: [Address n] -> Store.Unspent n -> Bool
    heldBy addrs coin = maybe False (`elem` addrs) coin.address
    single = length tags == 1
    theTags = (if single then "The tag " else "The tags ") <> intercalateAnd (cs . tagText <$> tags) <> (if single then " has" else " have")

-- | Refuse the coins chosen with --coin or --spend-from that --coin-type
-- leaves out. The filter never adds a coin to those the choosers chose.
-- It only narrows them, and a chosen coin it would drop means the two
-- options disagree. Dropping the coin without a word would hide that.
refuseOtherType :: Maybe AccountKind -> [Store.Unspent n] -> ExceptT Failure (DB IO) ()
refuseOtherType kindM chosen =
  for_ kindM $ \kind ->
    for_ (filter ((/= kind) . coinKind) chosen) $ \coin ->
      failWith $
        "The coin " <> shortCoinText coin.outpoint <> " is a " <> cs (kindName (coinKind coin)) <> " coin, and --coin-type " <> cs (kindName kind) <> " spends " <> cs (kindName kind) <> " coins only"

-- | Prepare a payment from the portfolio the command works in, the
-- active one unless a program names another ('workplaceOf'), on a
-- network, unsigned,
-- and answer with it: 'preparePayment', which send starts with too, says
-- how the options are read.
cmdPrepareTx :: Config -> UnitChoice -> PrepareTx -> IO Response
cmdPrepareTx cfg choice opts =
  runDBResponse cfg $ do
    work <- workplaceOf cfg
    stores <- liftIO $ webStores cfg
    preparedResponse work <$> preparePayment cfg work stores choice opts

-- | Build the payment the options ask for, and keep it as a pending
-- transaction of the active portfolio, unsigned, which locks its coins.
-- It may spend the coins of both types of address together. This is all
-- that preparetx does but its answer, and what send starts with. The two
-- commands share it, so they make the same transaction of the same
-- options, with the same questions and the same refusals. The stores are
-- those of the command. The fee rates of recent blocks are read from one
-- when the options give no rate.
--
-- Coin control has choosers and filters. The choosers, --coin,
-- --spend-from and --spend-from-tag, add up: the coins chosen are those
-- of every --coin, those at every --spend-from address, and those at
-- every address that has a --spend-from-tag tag. The payment spends all of those
-- that can be spent, and only them. With --select, the strategy selects
-- among them instead, as it does among every coin of the pool without a
-- chooser. The filters, --min-conf and --coin-type, narrow the coins down:
-- every coin of the pool, or the coins chosen. They never add a coin, so
-- --coin-type with a --spend-from of the same type spends the coins at
-- that address alone. The answer lists the coins chosen that cannot be
-- spent, and why. The chosen coins --select does not need are not listed,
-- like the coins a selection leaves without a chooser.
--
-- The tags of --spend-from-tag are also the keys of the payment: they
-- open the lock of each of them that locks its coins
-- ("Haskoin.Wallet.Database.Coin".'spendableCoinsOpening'). The coins of
-- every other tag that locks stay unspendable, for the strategy and for
-- --coin and --spend-from alike, and the pending transaction is kept
-- with the same tags opened (@keepPreparedLeaving@).
--
-- The change goes to a new change address of the portfolio, of the type
-- the builder works out ('Haskoin.Wallet.Tx.Building.changeKindRule').
-- --change-back sends it back to an address of the portfolio on the
-- network of the payment instead: the one it names, by itself or by its
-- path, or with largest that of the largest coin the payment spends, of
-- the type of the change, or with smallest that of the smallest one.
--
-- --tag-change gives the new change address the tags every coin the
-- payment spends has, once the transaction is kept (@changeTaggedPrepared@).
-- So --spend-from-tag with it keeps the change in the group it spends
-- from. Without it the change address takes no tag. It is refused with
-- --change-back: the address the change goes back to keeps its own tags.
--
-- The coins of the payment are known once it is built. When they do not
-- all have the same tags, the user is asked before anything is kept
-- (@confirmPaymentMixing@): the selection knows nothing of tags, and one
-- transaction joins for good the groups the tags keep apart.
--
-- --label and --tag say what the payment is for. The label goes into the
-- signing data, and with it to the --output file. The tags are put on the
-- pending transaction (@taggedPrepared@).
--
-- The amounts are read in the unit of the command, which must be a unit
-- of the network of the payment: --unit bch is refused on a network of
-- Bitcoin, and --unit btc on one of Bitcoin Cash ('paymentUnit').
preparePayment :: Config -> Workplace -> Stores -> UnitChoice -> PrepareTx -> ExceptT Failure (DB IO) (On PreparedTx)
preparePayment cfg work stores choice opts = do
  coins <- mapM (walletCoinAt cfg work) opts.coins
  On net (PaidFrom pool namedAddrs taggedAddrs) <- controlledPool cfg work opts.network coins opts.spendFrom opts.spendFromTags
  let spendFrom = chosenAddresses opts.coinType namedAddrs taggedAddrs
      controlled = not (null coins && null namedAddrs && null opts.spendFromTags)
  unit <- orFail (paymentUnit net choice)
  when (opts.select && not controlled) $
    failWith "--select needs coins to select among: give --coin, --spend-from or --spend-from-tag"
  when (opts.tagChange && isJust opts.changeBack) $
    failWith "--tag-change tags a new change address, and --change-back sends the change to an address that keeps its tags: give one of them"
  -- An address named has a type of its own. largest and smallest pick a
  -- coin of the type of the change, which --change-type may set.
  case (opts.changeBack, opts.changeType) of
    (Just (BackToNamed _), Just _) ->
      failWith "--change-back ADDRESS names the address of the change, which has a type: it takes no --change-type. --change-back largest and smallest do."
    _ -> return ()
  -- A type the network does not have is refused before anything is asked
  for_ opts.coinType $ orFail . checkKindOnNetwork net
  for_ opts.changeType $ \kind -> do
    orFail $ checkKindOnNetwork net kind
    void $ poolAccountOf pool kind
  changeTo <- case opts.changeBack of
    Nothing -> return (NewChangeAddress opts.changeType)
    Just BackToLargestCoin -> return (ChangeToLargestCoin opts.changeType)
    Just BackToSmallestCoin -> return (ChangeToSmallestCoin opts.changeType)
    Just (BackToNamed named) -> do
      addrM <- poolAddressNamed pool named
      place <- poolPlace pool
      let refused = "The change can only go back to an address of " <> placeText place <> ", and "
      case (addrM, named) of
        (Just addr, _) -> return (ChangeBackTo addr)
        (Nothing, NamedByAddress typed) -> throwError (unknownAt work (refused <> cs typed <> " is not one"))
        (Nothing, NamedByPath {}) -> failWith (refused <> "it has none at " <> addressNamedText named)
  -- Before the transaction is built, not after
  for_ opts.output checkFileToWrite
  recipients <- namingContactLabel opts.recipients . withExceptT (reworded (onChosenNetwork cfg opts.network controlled (AnyNetwork net))) . orFail $ readPayments net unit opts.recipients
  orFail $ checkPaidOnce opts.repeatAddress recipients
  heightM <- lockTimeHeight opts.yes pool
  rateChosen <- chooseFeeRate cfg net (storeOn stores net) 1 opts.feeRate
  confirmFeeRate opts.yes rateChosen
  let feeByte = chosenRate rateChosen
  -- The chosen coins it may not spend, with why, as a refusal lists them
  (control, left, heldM) <-
    if not controlled
      then return (NoCoinControl, [], Nothing)
      else do
        spendable <- spendableCoinsOpening opts.spendFromTags pool opts.minConf
        unspendable <- unspendableCoinsOpening opts.spendFromTags pool opts.minConf
        named <- lockNames opts.spendFromTags net
        when (null coins) . orFail $ refuseEmptiedByType opts.coinType opts.spendFromTags spendFrom taggedAddrs (spendable <> (fst <$> unspendable))
        (chosen, held) <- orFail $ chosenCoins coins spendFrom named spendable unspendable
        refuseOtherType opts.coinType (chosen <> (fst <$> held))
        let outpoints = (.outpoint) <$> chosen
        return
          ( if opts.select then SelectAmongChosen outpoints else SpendChosen outpoints,
            leftOutpoints [] held [],
            if null held then Nothing else Just (heldCoinsText named held)
          )
  gen <- liftIO initStdGen
  let (lockTime, buildGen) = lockTimeFor heightM gen
      -- What the payment sends and what the coins it may spend hold,
      -- then the coins chosen that it may not spend
      withWhatCoinsHold :: Failure -> ExceptT Failure (DB IO) Failure
      withWhatCoinsHold failure
        | failureText failure == chosenDoNotCover =
            reworded (<> maybe "" (". Other chosen coins cannot be spent now: " <>) heldM) <$> notCovered failure "chosen coins"
        | failureText failure == coinsDoNotCover = notCovered failure "coins"
        | otherwise = return failure
      -- The coins the payment may spend: those of the type of
      -- --coin-type among the spendable ones, and of coin control
      notCovered :: Failure -> String -> ExceptT Failure (DB IO) Failure
      notCovered failure coinsNamed = do
        spendable <- spendableCoinsOpening opts.spendFromTags pool opts.minConf
        mayPay <- orFail (candidateCoins (filter (\coin -> maybe True (== coinKind coin) opts.coinType) spendable) control)
        return (reworded (\sentence -> notCoveredRefusal sentence coinsNamed unit opts.feePayer (sum (snd <$> recipients)) (sum (fromIntegral . (.value.get) <$> mayPay))) failure)
  prepared <-
    buildTxSignData cfg buildGen opts.strategy pool opts.coinType recipients feeByte lockTime opts.feePayer opts.minConf opts.spendFromTags control changeTo
      `catchError` (tellingHeldBack unit pool opts.minConf opts.spendFromTags (coinsDoNotCover `isPrefixOf`) <=< withWhatCoinsHold)
  -- The change has its address only now, and nothing is kept yet
  orFail $ checkChangeApart opts.repeatAddress recipients prepared.changePaid
  confirmPaymentMixing cfg opts.yes unit pool opts.spendFromTags prepared.signData
  fmap (On net) $
    taggedPrepared opts.tags
      =<< changeTaggedPrepared opts.tagChange
      =<< keepPreparedLeaving cfg pool prepared.changeChosen opts.spendFromTags opts.output (withLabel opts.label prepared.signData) left

-- | The refusal of a payment that the coins it may spend do not cover,
-- with what it sends and what those coins hold. The user sees there what
-- hw understood: ADDRESS:1000 asks for 1000 coins, not 1000 satoshis.
-- When the coins hold the amount, the fee is what they miss, and the
-- refusal gives the two ways to pay it from the amount.
--
-- The refusal starts with the failure of the builder, and names the coins
-- as that failure does: "coins", or "chosen coins" under coin control,
-- where the user named them and reads the amounts the same way.
notCoveredRefusal :: String -> String -> AmountUnit -> FeePayer -> Natural -> Natural -> String
notCoveredRefusal failure coinsNamed unit payer sent held =
  failure <> ": the payment sends " <> amountWithUnit unit sent <> holding <> feeFromAmount
  where
    holding
      | held == 0 = ", and it may spend no coin"
      | otherwise = ", and the " <> coinsNamed <> " it may spend hold " <> amountWithUnit unit held
    feeFromAmount
      | payer == SenderPays && held > 0 && sent <= held = ". To take the fee out of the amount, give --recipients-pay, or send everything with sendall"
      | otherwise = ""

-- | Fail as a payment failed, and, when it failed for want of coins, as
-- the test given says, say what the portfolio holds on the network that
-- it cannot spend now.
--
-- "The coins do not cover the amount and the fee" was all the user read
-- when the portfolio held enough: a payment of somebody else that waits
-- for its block, a coinbase under a hundred blocks, coins locked by a
-- pending transaction, by the user or by a tag the payment did not name
-- (the tags given are those it named). The balance said one thing and the refusal
-- another. The sentence added gives the amount and points to coins, which
-- says why each coin waits.
--
-- The coins that only --min-conf leaves out have a sentence of their
-- own, which names the option ('belowMinConfSentence'): coins shows them
-- as spendable, and says nothing of an option of the payment. The coins
-- that a transaction already sent took have one too, which points to
-- sync ('takenSentence').
tellingHeldBack :: (HwNetwork n) => AmountUnit -> Pool n -> Natural -> [Tag] -> (String -> Bool) -> Failure -> ExceptT Failure (DB IO) a
tellingHeldBack unit pool minConf opened forWantOfCoins failure
  | not (forWantOfCoins (failureText failure)) = throwError failure
  | otherwise = do
      held <- notSpendableNow opened pool minConf
      let net = AnyNetwork pool.poolNetwork
          withHeldBack sentence =
            intercalate ". " $
              sentence
                : maybeToList (heldBackSentence unit net <$> held.waitingCoins)
                  <> maybeToList (belowMinConfSentence unit net (isJust held.waitingCoins) <$> held.belowMinConf)
                  <> maybeToList (takenSentence unit net <$> held.takenBySent)
      throwError (reworded withHeldBack failure)

-- | What a portfolio holds on a network and cannot spend now, with the
-- command that says why
heldBackSentence :: AmountUnit -> AnyNetwork -> HeldBack -> String
heldBackSentence unit net back =
  "The portfolio holds " <> coinsWorth unit back.heldBackValue <> " more on " <> net.name <> ", in " <> coinCount back <> " it cannot spend now: hw coins says why"

-- | What a portfolio holds on a network in coins that only --min-conf
-- leaves out. After the sentence about the coins that wait, as the test
-- given says, it goes on from it, and names neither the portfolio nor
-- the network again.
belowMinConfSentence :: AmountUnit -> AnyNetwork -> Bool -> HeldBack -> String
belowMinConfSentence unit net afterWaiting back =
  (if afterWaiting then "It holds " <> worth else "The portfolio holds " <> worth <> " more on " <> net.name <> ",")
    <> (" in " <> coinCount back <> " with fewer confirmations than --min-conf asks for")
  where
    worth = coinsWorth unit back.heldBackValue

-- | What the transactions already sent took of a portfolio on a network,
-- with the command that brings what they left.
--
-- hw learns the change of a payment from the next sync, so a second
-- payment right after the first found no coin, and read only that the
-- portfolio held a coin it could not spend. The coin was spent, and a
-- sync was all it took. The change is promised only when one of the
-- transactions pays the portfolio.
takenSentence :: AmountUnit -> AnyNetwork -> TakenBySent -> String
takenSentence unit net taken =
  (if one then "A transaction" else show taken.takenBy <> " transactions")
    <> (" sent from this wallet took " <> coinsWorth unit taken.takenCoins.heldBackValue <> " of the portfolio on " <> net.name)
    <> (", in " <> coinCount taken.takenCoins <> ": run hw sync to " <> next)
  where
    one = taken.takenBy == 1
    next
      | not taken.takenPaysBack = "bring the coins up to date"
      | one = "get its change"
      | otherwise = "get their change"

-- | An amount of satoshis with its unit, as a refusal writes it
coinsWorth :: AmountUnit -> Word64 -> String
coinsWorth unit value = amountWithUnit unit (fromIntegral value)

-- | How many coins were counted: \"1 coin\", \"3 coins\"
coinCount :: HeldBack -> String
coinCount back = if back.heldBackCoins == 1 then "1 coin" else show back.heldBackCoins <> " coins"

-- | Prepare a payment of all the coins of the portfolio the command
-- works in, on a
-- network, unsigned, and answer with it: 'prepareSendAll', which sendall
-- starts with too, says which coins are sent and how the options are
-- read.
cmdPrepareSendAll :: Config -> UnitChoice -> PrepareSendAll -> IO Response
cmdPrepareSendAll cfg choice opts =
  runDBResponse cfg $ do
    work <- workplaceOf cfg
    stores <- liftIO $ webStores cfg
    preparedResponse work <$> prepareSendAll cfg work stores choice opts

-- | Build a transaction sending the coins of the portfolio on a network
-- to the recipients, with no change, and keep it as a pending transaction
-- of the active portfolio, unsigned, which locks its coins. This is all
-- that preparesendall does but its answer, and what sendall starts with.
-- The two commands share it, as preparetx and send share
-- 'preparePayment', so they make the same transaction of the same
-- options, with the same questions and the same refusals. The stores are
-- those of the command. The fee rates of recent blocks are read from one
-- when the options give no rate.
--
-- The coins sent are all those the portfolio can spend now, of both
-- types, or those that the choosers of coin control chose, as for
-- preparetx. The filters narrow them down as for preparetx: --coin-type
-- sends the coins of one type. Without a chooser, the coins
-- worth less than their fee are spent or left as the user answers, or as
-- --spend-dust or --leave-dust says. The transaction prepared lists every
-- coin left in the portfolio on the network, and why. See
-- "Haskoin.Wallet.Tx.SendAll".
--
-- The user is asked before coins that do not all have the same tags are
-- sent together, as for preparetx (@confirmPaymentMixing@).
--
-- --label and --tag say what the transaction is for, as for preparetx
-- (@taggedPrepared@).
--
-- The fixed amounts are read in the unit of the command, which must be a
-- unit of the network, as for preparetx ('paymentUnit').
prepareSendAll :: Config -> Workplace -> Stores -> UnitChoice -> PrepareSendAll -> ExceptT Failure (DB IO) (On PreparedTx)
prepareSendAll cfg work stores choice opts = do
  coins <- mapM (walletCoinAt cfg work) opts.coins
  On net (PaidFrom pool namedAddrs taggedAddrs) <- controlledPool cfg work opts.network coins opts.spendFrom opts.spendFromTags
  let spendFrom = chosenAddresses opts.coinType namedAddrs taggedAddrs
      controlled = not (null coins && null namedAddrs && null opts.spendFromTags)
  unit <- orFail (paymentUnit net choice)
  for_ opts.coinType $ orFail . checkKindOnNetwork net
  -- Before the transaction is built, not after
  for_ opts.output checkFileToWrite
  recipients <- namingContactLabel opts.recipients . withExceptT (reworded (onChosenNetwork cfg opts.network controlled (AnyNetwork net))) . orFail $ readRecipients net unit opts.recipients
  orFail $ checkSharing recipients
  orFail $ checkPaidOnce opts.repeatAddress recipients
  when (controlled && isJust opts.dustCoins) $
    failWith "The coins chosen with --coin, --spend-from or --spend-from-tag are all sent: give --spend-dust or --leave-dust without them"
  heightM <- lockTimeHeight opts.yes pool
  rateChosen <- chooseFeeRate cfg net (storeOn stores net) 1 opts.feeRate
  confirmFeeRate opts.yes rateChosen
  let feeByte = chosenRate rateChosen
  spendable <- spendableCoinsOpening opts.spendFromTags pool opts.minConf
  unspendable <- unspendableCoinsOpening opts.spendFromTags pool opts.minConf
  (sent, left) <-
    if controlled
      then do
        named <- lockNames opts.spendFromTags net
        when (null coins) . orFail $ refuseEmptiedByType opts.coinType opts.spendFromTags spendFrom taggedAddrs (spendable <> (fst <$> unspendable))
        (sent, held) <- orFail $ chosenCoins coins spendFrom named spendable unspendable
        refuseOtherType opts.coinType (sent <> (fst <$> held))
        return (sent, leftOutpoints [] unspendable (notSent sent spendable))
      else do
        -- The coins of the other type stay, whatever they are worth
        let (ofType, others) = partition (\coin -> maybe True (== coinKind coin) opts.coinType) spendable
        sent <- coinsWithDust opts.dustCoins feeByte recipients walletSized (askAboutDust pool feeByte recipients (not (null unspendable && null others))) ofType
        return (sent, leftOutpoints (notSent sent ofType) unspendable [] <> leftOfOtherType others)
  gen <- liftIO initStdGen
  let (lockTime, buildGen) = lockTimeFor heightM gen
  tsd <-
    buildSendAllSignData unit buildGen pool sent recipients feeByte lockTime
      `catchError` tellingHeldBack unit pool opts.minConf opts.spendFromTags (\failure -> failure == noCoinsToSend || isNotCovered failure)
  confirmPaymentMixing cfg opts.yes unit pool opts.spendFromTags tsd
  fmap (On net) $ taggedPrepared opts.tags =<< keepPreparedLeaving cfg pool Nothing opts.spendFromTags opts.output (withLabel opts.label tsd) left
  where
    -- The spendable coins the transaction does not send
    notSent sent = filter (`notElem` sent)
    -- The report on the dust coins of the portfolio and the question, on
    -- stderr, to keep the --json answer clean. Each coin is shown as coins
    -- shows it.
    askAboutDust :: (HwNetwork n) => Pool n -> Natural -> [(Address n, Share)] -> Bool -> [Store.Unspent n] -> [Store.Unspent n] -> ExceptT Failure (DB IO) Bool
    askAboutDust pool feeByte recipients othersStay worth dust = do
      let report = sendAllDustReport feeByte recipients worth dust othersStay
      views <- poolCoinViews pool ((.coin.outpoint) <$> report.dustCoins)
      liftIO $ showBeforeQuestion (configNoPager cfg) =<< dustReportDoc (unitOn pool.poolNetwork choice) views report
      askYes terminal dustOptions (dustQuestion report)

-- | The options that answer the question about the dust coins in a
-- script
dustOptions :: ScriptAnswer
dustOptions = ScriptOption "--spend-dust or --leave-dust"

-- | The coins that a command spends among those it would spend in full,
-- preparesendall or preparesweep: all of them, or all but the dust coins
-- ("Haskoin.Wallet.Tx.Dust"). --spend-dust and --leave-dust say which, and
-- the user is asked otherwise, once and for every dust coin: the command
-- gives what shows the report and asks, from the coins worth spending and
-- the dust coins, and any answer but yes leaves them. Nothing is asked
-- when no coin is dust, and when every coin is: the builder then tells that
-- the coins do not pay their fee. The dust coins are left without a
-- question when spending them too would leave too little for the
-- recipients, and when the other coins cannot pay the recipients either,
-- which the builder then tells. Each command sizes its coins its own way.
coinsWithDust ::
  (Monad m) =>
  -- | The answer of --spend-dust or --leave-dust
  Maybe DustCoins ->
  -- | The fee rate
  Natural ->
  [(Address n, Share)] ->
  -- | A coin with the input that spends it
  (coin -> SizedCoin n) ->
  -- | Show the report on the coins worth spending and the dust coins, and
  -- ask whether to spend the dust coins too
  ([coin] -> [coin] -> m Bool) ->
  [coin] ->
  m [coin]
coinsWithDust choice feeByte recipients sized ask coins
  | null dust || null worth = return coins
  | otherwise =
      case choice of
        Just SpendDust -> return coins
        Just LeaveDust -> return worth
        Nothing
          | isLeft (paying coins) || isLeft (paying worth) -> return worth
          | otherwise -> do
              spending <- ask worth dust
              return $ if spending then coins else worth
  where
    (dust, worth) = partition (isDustCoin feeByte . sized) coins
    -- Only whether the coins pay the recipients counts, not the words of
    -- a refusal, so the unit is any
    paying sending = spendingAmounts UnitSatoshi feeByte (sized <$> sending) recipients

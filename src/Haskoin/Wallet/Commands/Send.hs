{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Sending a transaction: broadcast, and send and sendall, which prepare,
-- sign and send in one command. The two take the steps of preparetx or
-- preparesendall, of signtx and of broadcast, so that a payment made in
-- one command is the payment the three commands would make. Every command
-- that sends ends the same way ('sendTxRead'), with a sync of the
-- portfolios the transaction touches.
module Haskoin.Wallet.Commands.Send
  ( cmdBroadcast,
    Agreement (..),
    sendTxRead,
    cmdSend,
    cmdSendAll,
    sendJustSigned,
  )
where

import Control.Monad (filterM, forM_, unless)
import Control.Monad.Except (ExceptT (..), runExceptT, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Maybe (isJust, listToMaybe, maybeToList)
import Data.String.Conversions (cs)
import Haskoin
import Haskoin.Wallet.Amounts (UnitChoice)
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Pager (showBeforeQuestion)
import Haskoin.Wallet.Cli.PrettyPrinter.Payment (preparedDoc)
import Haskoin.Wallet.Cli.PrettyPrinter.Transaction (standaloneWarnings, txAnswerDoc)
import Haskoin.Wallet.Cli.Prompt
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Answer (seenFromPlace)
import Haskoin.Wallet.Commands.Payment (PreparedTx (..), preparePayment, prepareSendAll)
import Haskoin.Wallet.Commands.Run (keepSoFar, runDBResponse)
import Haskoin.Wallet.Commands.Scope (heldAt, shownAmong, workplaceOf)
import Haskoin.Wallet.Commands.ShortId (pendingTxNamedOr)
import Haskoin.Wallet.Commands.Signing (signWalletTx)
import Haskoin.Wallet.Commands.Sync (terminalWatcher)
import Haskoin.Wallet.Commands.TxFile (TxFileRead (..), fileNetwork, heldTxRead, readTxFileIn)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Coin
import Haskoin.Wallet.Database.PastGap (fillPastGap)
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.Rival (fillRivals)
import Haskoin.Wallet.Database.TxInfo (allPools, liveSummary)
import Haskoin.Wallet.Failure (Failure, Reason (Declined), failBecause, failWith, failureText, orFail, reworded)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), onNetwork)
import Haskoin.Wallet.ShortId
import Haskoin.Wallet.Store
import Haskoin.Wallet.Sync
import Haskoin.Wallet.Sync.Status (StatusLine (..), withStatusLine)
import Haskoin.Wallet.Tx.SignData
import UnliftIO (withRunInIO)

-- | Send a signed transaction: a pending one of the wallet, by its id or
-- its nosigHash, or the one of a file. One the wallet holds goes on the
-- network of its portfolio, which the file or --network may only name; one
-- it does not hold goes on the network its file names, or on that of
-- --network or of the configuration when the file names none. See
-- 'sendSigned'. The user sees the transaction and says whether to send
-- it, unless --yes. The screen shows the transaction once: above the
-- question, or as the answer of --yes ('txShownOf').
--
-- With a portfolio named by a program, the command sends for that
-- portfolio alone: a pending transaction that it holds, or the
-- transaction of a file that it pays ('pendingTxNamedOr', 'sendSigned').
-- Anything else is refused before the wallet changes and before a server
-- is asked.
cmdBroadcast :: Config -> UnitChoice -> Maybe HashRef -> Maybe FilePath -> Bool -> Maybe AnyNetwork -> IO Response
cmdBroadcast cfg choice namedM fileM yes givenM =
  case (namedM, fileM) of
    (Just named, Nothing) -> sending (\work -> heldTxRead <$> pendingTxNamedOr (sentAlready named) cfg work named)
    (Nothing, Just file) -> sending (\work -> notSeenYet work =<< readTxFileIn (commandNetwork cfg givenM) file)
    (Nothing, Nothing) -> return $ ResponseError "Give the TXID of a pending transaction or an --input file"
    (Just _, Just _) -> return $ ResponseError "Can not specify both a TXID and an --input file"
  where
    -- A file of a transaction that a sync has seen on the network gets
    -- the answer of its txid, by its short id. The store takes such a
    -- transaction again and says nothing, so "Sent" would tell a user who
    -- is not sure the payment left that it left now.
    --
    -- A payment that the network dropped since is out of the history:
    -- the sync made it pending again ('pendingAgain'), and its file is
    -- sent as the file of any pending transaction is. A transaction that
    -- the history keeps as dead is sent too: the wallet does not hold it
    -- as pending, and its file is the one way to send it again.
    --
    -- A program that named a portfolio gets this answer for a
    -- transaction of the history of that portfolio. One of the history
    -- of another portfolio alone is not in the portfolio named ('heldAt').
    notSeenYet :: Workplace -> On TxFileRead -> ExceptT Failure (DB IO) (On TxFileRead)
    notSeenYet work fileRead@(On _ (TxFileRead (TxFile _ tsd _ _) _)) = do
      let txid = txHash (txSignDataTx tsd)
          named = ShortHash (shortIdOf txid)
      pools <- lift allPools
      holders <- filterM (\(On _ pool) -> isJust <$> liveSummary pool txid) pools
      unless (null holders) $ do
        places <- mapM (\(On _ pool) -> poolPlace pool) holders
        _ <- heldAt work ("The transaction " <> hashRefText named) placePortfolio places
        failWith (sentAlready named)
      return fileRead
    -- A hash of a transaction of the history: a sync has seen it on the
    -- network and took it off the pending ones. The user of a payment
    -- that stays unconfirmed learns what to do next.
    sentAlready named =
      "The transaction "
        <> hashRefText named
        <> " is not pending: it was sent, and a sync has seen it on the network, so there is nothing to send."
        <> " txs shows where it stands. A payment of Bitcoin that stays unconfirmed is replaced with bumpfee"
    -- Send the transaction that the action reads, given where the
    -- command works
    sending :: (Workplace -> ExceptT Failure (DB IO) (On TxFileRead)) -> IO Response
    sending readTx =
      runDBResponse cfg $ do
        work <- workplaceOf cfg
        stores <- liftIO $ webStores cfg
        On _ fileRead <- readTx work
        sendTxRead cfg work stores choice (if yes then AgreedByOption else AsksFirst) givenM fileRead

-- | How the user agrees to a sending, which says what the command does
-- before the transaction leaves and what a failure of the sending says
data Agreement
  = -- | With a yes to the question of broadcast, which shows the
    -- transaction first
    AsksFirst
  | -- | With --yes of broadcast: nothing is shown or asked
    AgreedByOption
  | -- | Before the secret was typed: send, sendall and sweep showed the
    -- transaction then. The command saved what it keeps already, so
    -- every failure from here on says what that is.
    AgreedBeforeSecret
  deriving (Eq, Show)

-- | Send a signed transaction, read from the wallet or from a file, and
-- answer with it as sent: all that broadcast does once it has read its
-- transaction, and the last step of send and of sendall. See 'sendSigned'
-- for what is sent where. The user sees the transaction and says whether
-- to send it, unless the command says not to ask (the type t'Agreement').
-- broadcast says so with --yes. send and sendall always do: they showed
-- the transaction before they asked for the mnemonic, and typing the
-- mnemonic was the answer.
--
-- A sending fails in two ways. The transaction cannot have left: the
-- store was not reached, or said that it did not publish it
-- ('Haskoin.Wallet.Store.handOver'). It stays as it was, signed and not
-- sent. Or the store took it, or may have taken it when the request went
-- and no answer came back, and does not list it within the wait
-- ('Haskoin.Wallet.Store.NotListed'): the network may have it, so the
-- wallet keeps it marked as sent, and the failure says that it may still
-- be confirmed (@mayStillConfirm@). A user who read \"not sent\" there
-- paid again from other coins.
--
-- Once the user agreed to broadcast, what the wallet holds of the
-- transaction is saved ('keepSoFar'), and a sending that fails says what
-- that is, as send does (@whatIsLeft@). The signed version of a file,
-- which took the place of the unsigned one the wallet held, then stays:
-- the user wanted it sent, and broadcast by its id sends it again
-- without the file. Undone, as it was before, the wallet held the
-- unsigned version, and the failure could not say that the transaction
-- stays signed. A refusal before the agreement, and a no to the
-- question, still undo it and add nothing.
--
-- The labels of a file are left aside: the transaction is shown as the
-- wallet holds it.
sendTxRead ::
  (HwNetwork n) =>
  Config ->
  -- | Where the command works: a portfolio named by a program sends for
  -- itself alone
  Workplace ->
  -- | The stores of the command
  Stores ->
  UnitChoice ->
  -- | How the user agrees to the sending
  Agreement ->
  -- | The --network of the command, for a file that names none
  Maybe AnyNetwork ->
  TxFileRead n ->
  ExceptT Failure (DB IO) Response
sendTxRead cfg work stores choice agreement givenM (TxFileRead (TxFile netM tsd _ _) _) = do
  heldM <- lookupPendingTx (nosigHash signedTx)
  let held = isJust heldM
  (sent, listing) <- sayingWhatIsLeft held $ do
    named <- fileNetwork givenM (AnyNetwork <$> netM)
    -- A file of a hidden network, or of a transaction pending on one, is
    -- refused, as the pending transaction named by its hash is
    _ <- shownAmong cfg "The transaction" id (maybeToList named <> map onNetwork (maybeToList heldM))
    sendSigned cfg stores (beforeSending held) work named tsd
  case (listing, sent) of
    -- The network may have the transaction, and the command cannot say
    -- that it has: a failure, after which the wallet keeps what it
    -- recorded of the sending
    (NotListed why, _) -> keepSoFar >> failWith (why `followedBy` mayStillConfirm sent)
    (Listed, SentPending placed) -> do
      after <- syncAfterSending cfg stores (onNetwork placed) signedTx
      return (ResponseSentPending placed after (workRef work))
    (Listed, SentOutside net txid) -> ResponseSentTx net txid <$> syncAfterSending cfg stores net signedTx
  where
    signedTx = txSignDataTx tsd
    -- On stderr, with the question, to keep the --json answer clean
    beforeSending :: Bool -> BeforeSending IO
    beforeSending held net poolM info = do
      naming <- lift walletNaming
      -- With the pending transactions that hold a coin it spends, and
      -- what a recovery would miss of it, which the user reads before the
      -- transaction leaves. A user who agreed before the secret read the
      -- second in the view shown then.
      onNet <- orFail $ signDataOnNetwork tsd
      rivalled <- fillRivals net (fst <$> poolM) onNet info
      shown <- case poolM of
        Just (pool, _) | agreement /= AgreedBeforeSecret -> fillPastGap (configGap cfg) pool rivalled
        _ -> return rivalled
      if agreement == AsksFirst
        then do
          let seenM = seenFromPlace work . snd <$> poolM
          liftIO $ showBeforeQuestion (configNoPager cfg) =<< txAnswerDoc naming net seenM choice shown
          confirmed <- askYes terminal (ScriptOption "--yes") "Send this transaction to the network? This cannot be undone."
          unless confirmed $ failBecause Declined "The transaction was not sent"
        else -- No view comes before this sending: the warnings stand alone
          forM_ (standaloneWarnings naming shown) $ \warning ->
            liftIO $ tell terminal ("Warning: " <> warning)
      if agreement == AgreedBeforeSecret
        then return id
        else (`followedBy` whatIsLeft held) <$ keepSoFar
    -- A command whose user agreed before the secret kept the signed
    -- transaction by then, and gave the secret: every failure, whichever
    -- step failed, says that the signature is not lost. After a question
    -- of broadcast, only a failure that follows the yes does
    -- (@beforeSending@).
    sayingWhatIsLeft :: Bool -> ExceptT Failure (DB IO) a -> ExceptT Failure (DB IO) a
    sayingWhatIsLeft held
      | agreement == AgreedBeforeSecret = withExceptT (reworded (`followedBy` whatIsLeft held))
      | otherwise = id
    -- What a sending that cannot have left the computer leaves, after
    -- the user agreed to it. A transaction the wallet does not hold is of
    -- a file, but for the sweep of the command sweep, which has none.
    whatIsLeft held
      | held = keptNote signedTx
      | agreement == AgreedBeforeSecret = sweepNotKept
      | otherwise = ". " <> fileUnchanged
    -- What the user must know of a transaction that the store took, or
    -- may have taken, and does not list, and what the wallet holds of it.
    -- One of the wallet must not be paid a second time from other coins.
    -- One from outside spends no coin of the wallet, and a sweep that is
    -- built again spends the same coins.
    mayStillConfirm = \case
      SentPending _ -> ". It may still be confirmed, so do not pay again" <> sentNote signedTx
      SentOutside _ _
        | agreement == AgreedBeforeSecret -> ". It may still be confirmed" <> sweepNotKept
        | otherwise -> ". It may still be confirmed, so do not pay again. " <> fileUnchanged
    fileUnchanged = "The wallet does not hold this transaction, and its file is not changed: broadcast --input sends it again"

-- | What a failure of a sending adds about a signed transaction the
-- wallet holds as pending, when the store did not take it: that the
-- signature is not lost, and the two commands that take it from there.
-- The transaction is named by the short id of its txid, as the next steps
-- name one.
keptNote :: Tx n -> String
keptNote signedTx =
  ". The transaction is signed and stays pending: broadcast "
    <> short
    <> " sends it again, and deletetx "
    <> short
    <> " deletes it and frees its coins"
  where
    short = shortHashText (txHash signedTx)

-- | What a sending adds about a transaction that the store took, or may
-- have taken, and does not list, which the wallet holds as pending and
-- sent: the sync follows it from here, and deletetx gives it up, after a
-- question that says what that may cost
-- ('Haskoin.Wallet.Commands.Deletion.deleteTxNotice')
sentNote :: Tx n -> String
sentNote signedTx =
  ". The transaction stays pending as sent: sync looks for it and sends it again, and deletetx "
    <> shortHashText (txHash signedTx)
    <> " gives it up"

-- | What a sending adds about a sweep that pays no portfolio, of the
-- command sweep: nothing of it is kept, and the command builds it again
-- from the keys
sweepNotKept :: String
sweepNotKept = ". The wallet keeps nothing of a sweep that pays none of its portfolios: run sweep again to send it"

-- | Sync the portfolios that a transaction just sent touches, on its
-- network ('touchedPools'): the last step of every command that sends.
-- The type t'SyncAfter' says why.
--
-- The store lists the transaction by now, which is what the sending
-- waited for. A haskoin-store writes a transaction with the coins and
-- the balances it changes in one step, so this sync finds the change.
-- That was checked on the regtest chains before this was built: at the
-- moment the store first listed a payment, it gave its change as a coin
-- and no longer gave the coin spent, for 40 payments of 40 on Bitcoin
-- and as many on Bitcoin Cash.
--
-- What the wallet recorded of the sending is saved first ('keepSoFar'):
-- the transaction left the computer, so it stays marked as sent
-- whatever comes of the sync. A sync that fails is undone alone, and its
-- failure is a part of the answer. The command does not fail for it,
-- since it did what it was asked: the payment is sent, and a failure
-- here would tell a script, and the user, that it is not.
syncAfterSending :: Config -> Stores -> AnyNetwork -> Tx n -> ExceptT Failure (DB IO) SyncAfter
syncAfterSending cfg stores (AnyNetwork net) tx = do
  keepSoFar
  outcome <- lift . runExceptT . undoneIfRefused $ do
    pools <- touchedPools net =<< orFail (txOnNetwork tx)
    if null pools then return Nothing else Just <$> onStatusLine (syncPools cfg stores (On net <$> pools) Incremental . terminalWatcher)
  return $ case outcome of
    Left failure -> SyncAfter [] (Just (cs (failureText failure)))
    Right Nothing -> nothingToSyncAfter
    Right (Just synced) -> SyncAfter (syncedPools synced) (cs . failureText . snd <$> listToMaybe (syncedDown synced))

-- | Run a sync with the status line of the terminal, which is gone once
-- the sync ends ('withStatusLine')
onStatusLine :: (StatusLine -> ExceptT Failure (DB IO) a) -> ExceptT Failure (DB IO) a
onStatusLine action = ExceptT $ withRunInIO (\run -> withStatusLine (\line -> run (runExceptT (action line))))

-- | What send and sendall tell the user after the transaction and before
-- the mnemonic. signtx signs and stops, and broadcast asks before it
-- sends. send and sendall ask nothing after the mnemonic, so the user must
-- know by then that typing it sends the payment.
sendNotice :: String
sendNotice = "Typing the mnemonic signs this transaction and sends it to the network. This cannot be undone."

-- | Make a payment in one command: prepare it as preparetx does, sign it
-- as signtx does, and send it as broadcast does (@prepareSignSend@). The
-- first step is that of preparetx ('preparePayment'), so the payment is
-- the one the three commands make of the same options. The command takes
-- the options of preparetx, without an --output file.
cmdSend :: Config -> UnitChoice -> PrepareTx -> IO Response
cmdSend cfg choice opts =
  prepareSignSend cfg choice ChosenNotSpent $ \work stores -> preparePayment cfg work stores choice opts

-- | Send all the coins of the portfolio the command works in, in one
-- command: prepare
-- the transaction as preparesendall does, sign it as signtx does, and
-- send it as broadcast does (@prepareSignSend@). The first step is that
-- of preparesendall ('prepareSendAll'), so the coins sent and what each
-- recipient gets are those the three commands make of the same options.
-- The command takes the options of preparesendall, without an --output
-- file. It is to preparesendall what send is to preparetx, and differs
-- from send in nothing but the transaction it prepares.
cmdSendAll :: Config -> UnitChoice -> PrepareSendAll -> IO Response
cmdSendAll cfg choice opts =
  prepareSignSend cfg choice LeftInPortfolio $ \work stores -> prepareSendAll cfg work stores choice opts

-- | Prepare a transaction, sign it as signtx does and send it as broadcast
-- does, in one command: all that send and sendall do. They differ only in
-- how they prepare the transaction, which is the action given: that of
-- preparetx for send, and that of preparesendall for sendall. The action
-- is handed the stores of the command, and leaves the transaction pending
-- and unsigned, as its command does. The other two steps are those of
-- signtx and broadcast ('signWalletTx' and 'sendJustSigned'), so the
-- transaction and what the wallet holds of it afterwards are the same as
-- with the three commands run one after the other.
--
-- Such a command is for a wallet whose mnemonic is typed on the online
-- computer anyway. It asks for the mnemonic and needs the store, so it
-- cannot keep the mnemonic offline. The three commands stay for that.
--
-- The transaction is shown once, before the mnemonic is asked, as the
-- command that prepares it answers with it: with the coins it leaves in
-- the portfolio. Nothing of it changes between then and the sending, so
-- it is not shown again, and the answer on the screen is its txid alone.
-- Typing the mnemonic is the confirmation. broadcast asks whether to
-- send, and these commands do not: the user saw the transaction, was told
-- that the mnemonic sends it ('sendNotice'), and typed it.
--
-- What a failure leaves depends on whether the transaction was signed:
--
-- * Before the signature, nothing is kept. A refusal, a no to a question
--   and a mnemonic not typed all undo the pending transaction. The user
--   did not confirm the payment, and an unsigned transaction left behind
--   would lock its coins until a deletetx.
--
-- * After the signature, the signed transaction is kept, as signtx leaves
--   it ('sendJustSigned'). It is in the wallet before it is handed to the
--   network. A sending that fails, or that is interrupted while the store
--   waits for its nodes, may have reached the network all the same. The
--   coins must then stay locked, and broadcast must be able to send the
--   transaction again. The failure says so, and names the transaction.
--
-- The store is asked whether it is well before the mnemonic is asked, so
-- that a store that is down does not cost the user a mnemonic typed for
-- nothing.
prepareSignSend ::
  Config ->
  UnitChoice ->
  -- | Which coins the command lists below the transaction, as the
  -- command that prepares it does
  CoinsListed ->
  -- | Prepare the transaction, where the command works and with its
  -- stores
  (Workplace -> Stores -> ExceptT Failure (DB IO) (On PreparedTx)) ->
  IO Response
prepareSignSend cfg choice listed prepare =
  runDBResponse cfg $ do
    work <- workplaceOf cfg
    stores <- liftIO $ webStores cfg
    -- As preparetx or preparesendall: the transaction is pending, and its
    -- coins are locked
    On net prepared <- prepare work stores
    -- A store that is down stops the command here, before the mnemonic
    fromStore $ checkHealth (storeOn stores net)
    -- As signtx NOSIGHASH
    _ <- signWalletTx cfg work (signingPending prepared.preparedHash) $ \_ _ -> showBeforeMnemonic work (On net prepared)
    -- As broadcast TXID --yes
    sendJustSigned cfg work stores choice prepared.preparedHash
  where
    -- The transaction as the command that prepares it answers with it,
    -- then, after a blank line, what typing the mnemonic does. On stderr,
    -- as the questions, to keep the --json answer clean.
    showBeforeMnemonic :: Workplace -> On PreparedTx -> ExceptT Failure (DB IO) ()
    showBeforeMnemonic work (On net prepared) = do
      let shown = prepared.preparedShown
      naming <- lift walletNaming
      liftIO $ showBeforeQuestion (configNoPager cfg) =<< preparedDoc naming choice listed net shown (workRef work)
      liftIO $ tell terminal ("\n" <> sendNotice)

-- | Send a pending transaction that the command just signed, as broadcast
-- TXID --yes does: the last step of send, of sendall, and of a sweep that
-- pays a portfolio. The user agreed to the sending before the signature,
-- so nothing is shown or asked here.
--
-- The signed transaction is saved first ('keepSoFar'): it is in the
-- wallet from here on, whatever comes of the sending. A sending that
-- fails says why, then what the wallet holds and what to do with it
-- ('sendTxRead').
sendJustSigned :: Config -> Workplace -> Stores -> UnitChoice -> TxHash -> ExceptT Failure (DB IO) Response
sendJustSigned cfg work stores choice pendingHash = do
  keepSoFar
  On _ signed <- heldTxRead <$> requirePendingTx pendingHash
  sendTxRead cfg work stores choice AgreedBeforeSecret Nothing signed

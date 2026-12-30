{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The transactions of the wallet: the listings txs and pendingtxs, and
-- importtx, exporttx and deletetx, which bring a pending transaction in
-- from a file, write one to a file, and delete one. A payment is prepared
-- in "Haskoin.Wallet.Commands.Payment", signed in
-- "Haskoin.Wallet.Commands.Signing" and sent in
-- "Haskoin.Wallet.Commands.Send".
module Haskoin.Wallet.Commands.Transaction
  ( txsListing,
    pendingTxsListing,
    cmdImportTx,
    cmdExportTx,
    cmdDeleteTx,
  )
where

import Control.Monad (forM, forM_, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.List (genericTake, sortOn)
import qualified Data.Map.Strict as Map
import Haskoin
import Haskoin.Wallet.Cli.Listing
import Haskoin.Wallet.Cli.Prompt
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Answer (SectionSync (..), groupOf, grouped, sectionSync, txAnswer)
import Haskoin.Wallet.Commands.Deletion (confirmDeletion, deleteTxNotice)
import Haskoin.Wallet.Commands.Run (runDBResponse)
import Haskoin.Wallet.Commands.Scope (listedPools, workplaceOf)
import Haskoin.Wallet.Commands.ShortId (chainTxidOf, namingPending, noLongerPending, pendingHashOf, pendingTxNamed)
import Haskoin.Wallet.Commands.TxFile (TxFileRead (..), notInWallet, readTxFileIn, writeRawTx, writeTxFile)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Contacts (Contact (..))
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.Tag
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (Failure, failWith, failureSaying)
import Haskoin.Wallet.FileIO
import Haskoin.Wallet.Keys
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..), onNetwork)
import Haskoin.Wallet.ShortId
import Haskoin.Wallet.Store
import Haskoin.Wallet.Tags (ShownTag (..))
import Haskoin.Wallet.Tx.SignData
import Haskoin.Wallet.Tx.Signing (labelledTxFile)
import Haskoin.Wallet.Util (liftMaybe)

-- | The transactions of a portfolio on the chain, a section for each
-- network hw shows, or for the one --network keeps, in the order txs
-- lists them, each with the balance after it on its network. A
-- transaction names the
-- one to go on after, with where it stands in txs ('Standing') and the
-- balance so far, so that a chunk adds up nothing. Only --after adds up the transactions above it.
-- With --reverse each section starts with the oldest transaction, and
-- each transaction keeps the balance it has in the usual order.
-- The listing starts in the section of the first network that has the
-- transaction.
--
-- With a filter of tags, the listing keeps the transactions that have
-- one of the tags asked for, and those at an address that has one of the
-- tags of addresses asked for, an address of the portfolio or a contact
-- of the address book, and those left to sort when asked for
-- ('keptTxsAfter'). A filter only leaves transactions out: each one left
-- shows the balance it shows in the whole listing, that of the portfolio
-- after it.
--
-- The section of a network where the portfolio never synced says so
-- (the type t'SectionSync').
txsListing :: Config -> Portfolio -> Maybe AnyNetwork -> TxTagFilter -> Paging HashRef -> ExceptT Failure (DB IO) Sections
txsListing cfg portfolio netM kept paging = do
  _ <- requireTags (kept.keptTxTags <> kept.keptAddressTags)
  pools <- listedPools cfg portfolio netM
  sections <- forM pools $ \(On net pool) -> do
    accounts <- lift $ poolAccounts pool
    state <- sectionSync portfolio net accounts
    return $ \startM ->
      Listing
        { listingStart = startM,
          listingRows = keptTxsAfter (listedOrder paging) pool kept,
          listingCursor = Right . snd,
          listingAnswer = grouped state ResponseTxs (On net . GroupOf . groupOf portfolio (AnyNetwork net) accounts state) . map fst,
          listingWhole = False,
          listingShownEmpty = state.sectionShownNotSynced
        }
  (from, startM) <- case paging.pagingAfter of
    Nothing -> return (sections, Nothing)
    Just named -> do
      txid <- chainTxidOf named
      cursors <- forM pools $ \(On _ pool) -> lift (runExceptT (txsCursorAt (listedOrder paging) pool txid))
      case [(i, cursor) | (i, Right cursor) <- zip [0 :: Int ..] cursors] of
        (i, cursor) : _ -> return (drop i sections, Just cursor)
        [] -> failWith ("The transaction " <> hashRefText named <> " is not among those listed")
  return $ Sections paging.pagingMax (zipWith ($) from (startM : repeat Nothing))

-- | The pending transactions of every portfolio of every wallet, or of
-- the one portfolio that a program names for the command
-- ('workplaceOf'), on
-- every network hw shows, or on the --network alone (@pendingListing@).
-- Unlike the other listings, pendingtxs does not keep to the active
-- portfolio. A pending transaction waits for the user: to be signed, sent
-- or deleted. One left in another portfolio would be forgotten, and the
-- coins it spends stay locked until then. There are few of them, so one
-- list of them all stays short. The commands that take one find its
-- portfolio by themselves, so the user acts on it without a switch.
--
-- A program that named a portfolio lists the pending transactions of
-- that portfolio alone: it shows one portfolio at a time, and the
-- commands it runs act on the transactions of that portfolio only. The
-- portfolio narrows the pools before anything is counted, so --max and
-- --after page through its transactions alone.
--
-- pendingtxs keeps to the shown networks, as the other listings do. A
-- transaction pending on a hidden network locks coins of that network
-- alone, which no listing shows either.
--
-- With a filter of tags, the listing keeps the pending transactions the
-- filter keeps, as txs does (@pendingListing@).
pendingTxsListing :: Config -> Maybe AnyNetwork -> TxTagFilter -> Paging HashRef -> ExceptT Failure (DB IO) Sections
pendingTxsListing cfg netM kept paging = do
  work <- workplaceOf cfg
  _ <- requireTags (kept.keptTxTags <> kept.keptAddressTags)
  pools <- onShownNetworks cfg onNetwork <$> lift (maybe allPools (portfolioPools . (.portfolioId)) (namedPortfolio work))
  pendingListing work (Just [pool | pool <- pools, maybe True (== onNetwork pool) netM]) kept paging

-- | The pending transactions of the pools, or of every pool, in one list
-- rather than in sections: by wallet, by portfolio and by network, in the
-- order of the networks of a portfolio, and the newest first on each, or
-- the oldest first with --reverse. The places keep their order, as the
-- sections of the other listings do. Each says where it is. The answer
-- carries the portfolio the command works in, for the
-- screen to name the portfolio after the paths of a transaction of
-- another one. The one to go on after is named by either of its
-- hashes. There are few of them, so the listing is read whole, and its
-- table sizes its columns to all of them. pendingtxs and exportsheet list
-- the pools on the networks hw shows, and pendingtxs those of one network
-- with --network.
--
-- A filter of tags keeps the transactions that have one of its tags, or
-- that spend from or pay an address of their portfolio that has one of its
-- tags of addresses, or a contact of the address book that has one, or that
-- are left to sort when those are asked for (the type
-- t'Haskoin.Wallet.Database.Tag.TxTagFilter'). The listing is read whole,
-- so the filter is applied to the transactions once read, each with its
-- tags. Each one kept is told the tags of addresses the listing keeps, for
-- its short views to show them (the type t'TxTags').
pendingListing :: Workplace -> Maybe [On Pool] -> TxTagFilter -> Paging HashRef -> ExceptT Failure (DB IO) Sections
pendingListing work poolsM kept paging = do
  start <- forM paging.pagingAfter $ \named ->
    -- The refusals name the hash as typed, as those of txs --after do
    let notListed = "The pending transaction " <> hashRefText named <> " is not among those listed"
     in namingPending (noLongerPending named) notListed named (snd <$> (pendingCursor poolsM =<< pendingHashOf named))
  let activeM = workRef work
  return . oneSection paging.pagingMax $
    Listing
      { listingStart = start,
        listingRows = \afterM countM -> do
          everyPending <- pendingAfter poolsM Nothing Nothing
          let newestFirst = [On net (Placed ref (toldKept info)) | On net (Placed ref info) <- everyPending, keeps info]
              held = sortOn placeOrder $ case listedOrder paging of
                UsualOrder -> newestFirst
                ReverseOrder -> reverse newestFirst
          let following = case afterM of
                Nothing -> held
                Just cursor -> drop 1 $ dropWhile ((/= Just cursor) . pendingHashOfRow) held
          return $ maybe id genericTake countM following,
        listingCursor = maybe (Left "pendingtxs lists the transactions the wallet holds only") Right . pendingHashOfRow,
        listingAnswer = ResponsePendingTxs activeM,
        listingWhole = True,
        listingShownEmpty = False
      }
  where
    -- By wallet, portfolio and network: the sort is stable, so it keeps
    -- the order of the transactions in each
    placeOrder :: On (Placed TxInfo) -> (PortfolioRef, Int)
    placeOrder row = let place = placedAt row in (placePortfolio place, networkRank (placeNetwork place))
    pendingHashOfRow :: On (Placed TxInfo) -> Maybe TxHash
    pendingHashOfRow (On _ (Placed _ info)) = case txInfoStatus info of
      Pending pending -> Just (pendingNosigHash pending)
      OnChain _ -> Nothing
    -- Whether the filter keeps a transaction, from the tags it shows
    keeps :: TxInfo n -> Bool
    keeps info
      | not (isTxFiltered kept) = True
      | otherwise =
          let tags = txInfoTags info
              named shown = shownTag <$> shown
              tagsOfContacts = contactTags <$> Map.elems (txInfoContacts info)
           in any (`elem` kept.keptTxTags) (named (txOwnTags tags))
                || any (any (`elem` kept.keptAddressTags) . named) (Map.elems (txAddressTags tags))
                -- The contacts it pays or was paid from count as its
                -- addresses do
                || any (any (`elem` kept.keptAddressTags) . named) tagsOfContacts
                -- Left to sort: no tag of its own, and none of a contact
                || (kept.keptUntaggedTxs && null (txOwnTags tags) && all null tagsOfContacts)
    toldKept :: TxInfo n -> TxInfo n
    toldKept info = info {txInfoTags = (txInfoTags info) {txKeptAddressTags = kept.keptAddressTags}}

-- | Add the transaction of a file to the pending transactions of its
-- portfolio, and show it as the wallet holds it from now on: with the
-- labels of the wallet, not those of the file. hw finds the portfolio by
-- itself: the one that pays, when the transaction moves funds between
-- two, or the active one among several it cannot tell apart
-- ('transactionPool'). With a portfolio named by a program, that
-- portfolio must pay the transaction ('Payer'), or the file is refused.
--
-- A file of a transaction the wallet holds already, in the same version
-- or signed where the file is not, changes nothing. The command says so
-- on stderr and answers with the transaction as the wallet holds it, as
-- any import does: importing a file twice is no mistake.
--
-- A transaction the history holds is refused (@refuseListedAlready@).
cmdImportTx :: Config -> FilePath -> IO Response
cmdImportTx cfg file =
  runDBResponse cfg $ do
    work <- workplaceOf cfg
    On net (TxFileRead file' _) <- readTxFileIn (configDefaultNetwork cfg) file
    On _ (PoolOfTx poolM completed) <- transactionPool cfg work Payer (AnyNetwork net <$ file'.txFileNetwork) file'.txFileData
    pool <- liftMaybe (failureSaying (notInWallet <> ". " <> sweepStaysInFile)) poolM
    refuseListedAlready pool completed
    (pendingHash, did) <- importedTx pool completed
    On _ held <- requirePendingTx pendingHash
    when (did == HeldAlready) $ liftIO $ tell terminal (heldAlreadyNotice held)
    txAnswer cfg work held.pendingTxPool =<< pendingSummary held
  where
    sweepStaysInFile =
      "A sweep that pays no address of the wallet stays in its file: \
      \hw signsweep --input signs it there, and hw broadcast --input sends it"

-- | Refuse the file of a transaction the history of the pool holds: the
-- network has it already ('inHistoryRefusal'). As a pending transaction it
-- would wait for a sync with nothing new to list. A payment that spends
-- coins of the wallet was refused so before, for its coins; one that
-- pays the wallet from outside, as the signed file of a payment the payer
-- sent, was taken.
refuseListedAlready :: (HwNetwork n) => Pool n -> TxSignData n -> ExceptT Failure (DB IO) ()
refuseListedAlready pool tsd = do
  let txid = txHash (txSignDataTx tsd)
  listed <- liveSummary pool txid
  forM_ listed $ \_ -> failWith =<< inHistoryRefusal pool txid

-- | What importtx says of a file that brings nothing new: the wallet
-- holds the transaction, and how far along it is there
heldAlreadyNotice :: PendingTx n -> String
heldAlreadyNotice held = "The wallet holds this transaction already, " <> state <> ": nothing was changed."
  where
    state
      | held.pendingTxOnline = "sent"
      | isSigned (txSignDataTx held.pendingTxData) = "signed and not sent"
      | otherwise = "not signed"

-- | Write a pending transaction to a file, with the labels of its
-- addresses as the wallet has them now. With a portfolio named by a
-- program, the transaction is one of that portfolio ('pendingTxNamed').
-- With --raw, the file holds the signed transaction alone ('writeRawTx').
cmdExportTx ::
  Config ->
  HashRef ->
  FilePath ->
  -- | Whether --raw asks for the signed transaction alone
  Bool ->
  IO Response
cmdExportTx cfg named file raw =
  runDBResponse cfg $ do
    work <- workplaceOf cfg
    On _ held <- pendingTxNamed cfg work named
    checkFileToWrite file
    if raw
      then writeRawTx file (txSignDataTx held.pendingTxData)
      else do
        let pool = held.pendingTxPool
        info <- txInfoOf pool held.pendingTxData
        writeTxFile (Just pool) file (labelledTxFile pool.poolNetwork info held.pendingTxData)
    return $ ResponseFile file

-- | Delete a pending transaction, named by either of its hashes. The
-- answer gives both, whichever the user typed.
--
-- The user is asked first, unless --yes, and told where the transaction
-- stands ('confirmDeletion', 'deleteTxNotice'). The question comes after
-- the store was asked: a transaction the server still knows is refused
-- without a question ('deleteTxAfter').
--
-- With a portfolio named by a program, the transaction is one of that
-- portfolio ('pendingTxNamed'): another one is refused before the store
-- is asked.
cmdDeleteTx :: Config -> HashRef -> Bool -> IO Response
cmdDeleteTx cfg named yes =
  runDBResponse cfg $ do
    work <- workplaceOf cfg
    On _ held <- pendingTxNamed cfg work named
    let tx = txSignDataTx held.pendingTxData
        txidM = if isSigned tx then Just (txHash tx) else Nothing
        asking :: PendingTx n -> ExceptT Failure (DB IO) ()
        asking found = confirmDeletion yes (deleteTxNotice found) "Delete the pending transaction?"
    stores <- liftIO $ webStores cfg
    (coins, addrs) <- deleteTxAfter stores asking (nosigHash tx)
    return $ ResponseDeleteTx (nosigHash tx) txidM coins addrs

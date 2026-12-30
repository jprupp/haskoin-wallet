{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The listings as files for a spreadsheet: --csv, which writes one
-- listing to a CSV file, and exportsheet, which writes every listing of
-- every portfolio to an OpenDocument spreadsheet. Both write the sheet of
-- a listing ("Haskoin.Wallet.Export.Sheet"), so that the rows of one file fit
-- the other.
module Haskoin.Wallet.Commands.Export
  ( cmdCsv,
    cmdExportSheet,
  )
where

import Control.Monad (forM, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Time (getCurrentTime)
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Listing
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Address (addressesListing, balancesListing)
import Haskoin.Wallet.Commands.Coin (coinsListing)
import Haskoin.Wallet.Commands.Contact (contactsListing)
import Haskoin.Wallet.Commands.LastSync (refuseBeforeSync, refuseHalfRead, sharedAmong)
import Haskoin.Wallet.Commands.Portfolio (portfoliosListing)
import Haskoin.Wallet.Commands.Run (runDBResponse)
import Haskoin.Wallet.Commands.Scope (listedPools)
import Haskoin.Wallet.Commands.Transaction (pendingTxsListing, txsListing)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.Tag
import Haskoin.Wallet.Database.TxInfo (wholeHistory)
import Haskoin.Wallet.Export.Csv (sheetCsv)
import Haskoin.Wallet.Export.Ods (workbookOds)
import Haskoin.Wallet.Export.Sheet (PortfolioSheets (..), Sheet, TxSheets, localListingSheet, localTxSheets, stacked, walletSheets)
import Haskoin.Wallet.Failure (Failure, failWith, failureSaying)
import Haskoin.Wallet.FileIO
import Haskoin.Wallet.Network (On (..))
import Haskoin.Wallet.Util

-- | Write every row of a listing to a new CSV file, for a spreadsheet,
-- and answer with the file ("Haskoin.Wallet.Export.Csv"). The listing is
-- read whole, in one transaction, as --json reads it, then written: the
-- file is either whole or not there. A path that is taken is refused
-- before the listing is read. The file holds the sheet of the listing
-- ('localListingSheet'), the one exportsheet writes to the tab of the
-- listing, so that the rows of one file fit the other.
cmdCsv :: Config -> FilePath -> ExceptT Failure (DB IO) Sections -> IO Response
cmdCsv cfg file listing = do
  free <- runExceptT (checkFileToWrite file)
  case free of
    Left err -> return (ResponseError err)
    Right () -> do
      answer <- readListing cfg listing
      sheetM <- localListingSheet answer
      case sheetM of
        -- The listing failed, and its answer says why
        Nothing -> return answer
        Just sheet -> either (ResponseError . failureSaying) (const (ResponseFile file)) <$> writeFileBytes file (sheetCsv sheet)

-- | Write every listing of every portfolio to a new OpenDocument
-- spreadsheet, a tab each ("Haskoin.Wallet.Export.Ods"), and answer with the
-- file. The tab of a listing holds its sheet, the one --csv writes, for
-- every portfolio ('walletSheets'). So the rows of a CSV file fit under
-- the headings of its tab. Two more tabs hold the addresses of the
-- transactions and of the pending transactions, a row for each address.
-- The last tab holds the address book, on the networks hw shows.
-- Each listing is read in its usual order ('everyRow'): a spreadsheet
-- sorts its rows as the reader likes.
--
-- The listings are read in one transaction, so that the tabs agree with
-- each other: the balances with the coins, the coins with the
-- transactions, and the addresses with their transactions. The
-- spreadsheet is the record of the whole wallet, so the active portfolio
-- does not narrow it. It holds what the listings show: the networks the
-- configuration hides are left out of it, as they are of each listing.
--
-- With --tag or --untagged, each tab holds what its listing gives with
-- the same options: the addresses of a tag with their balances and
-- their coins, and the transactions and the contacts of that tag
-- ('txFilterOfRows'). The tab of the portfolios has no tags and stays
-- whole. A word that is no tag of the database is refused before
-- anything is read.
--
-- A spreadsheet is refused while a portfolio must sync first, whatever
-- the tags ('refuseBeforeSync', 'refuseHalfRead'): it goes to a reader who
-- cannot see that a transaction is missing. A listing written with --csv is
-- not refused: it is what the listing shows.
cmdExportSheet :: Config -> FilePath -> TagFilter -> IO Response
cmdExportSheet cfg file kept =
  runDBResponse cfg $ do
    checkFileToWrite file
    _ <- requireTags kept.keptTags
    portfolios <- lift getAllPortfolios
    when (null portfolios) $ failWith noWallets
    refuseBeforeSync cfg "spreadsheet" portfolios
    summary <- sheetOf (portfoliosListing cfg)
    (held, shared) <- unzip <$> mapM portfolioSheets portfolios
    refuseHalfRead "spreadsheet" (concat shared)
    -- The pending transactions of every portfolio in one tab, and their
    -- addresses in another
    pending <- txSheetsOf (pendingTxsListing cfg Nothing keptTxs everyRow)
    -- The address book, which is of no portfolio, in a tab of its own
    contacts <- sheetOf (contactsListing cfg Nothing kept everyRow)
    now <- liftIO getCurrentTime
    liftEitherIO $ writeFileBytes file (workbookOds now (walletSheets summary held pending contacts))
    return $ ResponseFile file
  where
    -- The transactions the tabs of transactions keep
    keptTxs = txFilterOfRows kept
    -- The listings of one portfolio, over every network hw shows: its
    -- receiving addresses then its change addresses, its balances, all
    -- its coins, and its transactions with their addresses. With them come
    -- the transactions that are not of this portfolio alone
    -- ('sharedAmong').
    portfolioSheets portfolio = do
      let whole = Target Nothing Nothing
      receiving <- sheetOf (addressesListing cfg portfolio whole False kept everyRow)
      change <- sheetOf (addressesListing cfg portfolio whole True kept everyRow)
      balances <- sheetOf (balancesListing cfg portfolio whole kept everyRow)
      coins <- sheetOf (coinsListing cfg portfolio whole False kept everyRow)
      listed <- wholeListing (txsListing cfg portfolio Nothing keptTxs everyRow)
      shared <- sharedOf portfolio listed
      transactions <- madeFrom localTxSheets listed
      return (PortfolioSheets (stacked [receiving, change]) balances coins transactions, shared)
    -- The listing of the transactions has the whole history, which is then
    -- not read again. With a filter it does not, and the refusal goes by
    -- every transaction, whatever the tags.
    sharedOf portfolio listed
      | isTxFiltered keptTxs = do
          pools <- listedPools cfg portfolio Nothing
          concat <$> forM pools (\(On _ pool) -> sharedAmong portfolio pool =<< wholeHistory pool)
      | otherwise = case listed of
          ResponseTxs groups -> concat <$> forM groups (\(On net (GroupOf group)) -> sharedAmong portfolio (portfolioPool portfolio net) group.groupRows)
          -- The listing answers with nothing else: that would be a bug
          _ -> failWith "The listing has no transactions"

-- | The sheet of a listing, read whole in the transaction the caller
-- runs, its local times on the clock of this computer
sheetOf :: ExceptT Failure (DB IO) Sections -> ExceptT Failure (DB IO) Sheet
sheetOf = sheetsOf localListingSheet

-- | The two sheets of a listing of transactions, read once: its
-- transactions and their addresses. Both come from one reading, so that
-- every address is of a transaction of the other sheet.
txSheetsOf :: ExceptT Failure (DB IO) Sections -> ExceptT Failure (DB IO) TxSheets
txSheetsOf = sheetsOf localTxSheets

-- | What the function given makes of the answer of a listing, read whole
-- in the transaction the caller runs: its sheet, or its sheets
sheetsOf :: (Response -> IO (Maybe sheets)) -> ExceptT Failure (DB IO) Sections -> ExceptT Failure (DB IO) sheets
sheetsOf sheetsFrom listing = madeFrom sheetsFrom =<< wholeListing listing

-- | What the function given makes of an answer: its sheet, or its sheets
madeFrom :: (Response -> IO (Maybe sheets)) -> Response -> ExceptT Failure (DB IO) sheets
madeFrom sheetsFrom answer = do
  made <- liftIO (sheetsFrom answer)
  -- Every listing has a sheet: an answer without one would be a bug
  maybe (failWith "The listing has no sheet") return made

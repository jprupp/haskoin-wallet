{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

-- | A listing as a sheet of a spreadsheet. A sheet is a row of headings,
-- then a row for each element. --csv writes the sheet of a listing to a
-- file ("Haskoin.Wallet.Export.Csv"). exportsheet writes the sheets of the
-- six listings of the wallet and of the address book to one spreadsheet,
-- a tab each ("Haskoin.Wallet.Export.Ods").
--
-- A sheet is not the table of the screen, which --tabular shows. The
-- screen has 80 columns or so. A table there gives up what does not fit,
-- such as the fee and the hashes in full. A spreadsheet has room, and it
-- is where the user sorts, filters and sums. So a sheet gives every
-- figure hw has of an element, each in a column of its own. It gives
-- every identifier the commands take, every amount, the label of the
-- address apart from that of the transaction, and the addresses of a
-- transaction. It gives no colours and no paddings, and cuts nothing.
--
-- Each hash comes in full, then by its short id, the first 8 digits,
-- which the screen shows ("Haskoin.Wallet.ShortId"). The short id finds a
-- row of the sheet on the screen. The full hash finds it anywhere else.
--
-- Each cell has a kind ('Cell'), such as text, an amount in satoshis, a
-- count or a time. A CSV file holds text alone, so its writer decides
-- how each kind is written. An OpenDocument spreadsheet keeps each kind.
--
-- = One format for both files
--
-- The sheet of a listing is the same in its CSV file and in its tab of
-- the spreadsheet. Both have the same columns, in the same order, filled
-- the same way. Rows copied from one paste under the headings of the
-- other.
--
-- So the CSV file of a listing names the wallet and the portfolio on
-- every row. The listing covers one portfolio, and every row says the
-- same. The other choice was to leave them out of the CSV file, as hw
-- did before. The columns of the two files were then two apart, and no
-- row of one fitted the other.
--
-- The spreadsheet has two more tabs, which hold the addresses of the
-- transactions ('txAddressSheet'). No listing lists those, so --csv has
-- no file for them.
--
-- = The order of the columns
--
-- The columns follow four rules. A user who knows one sheet then finds
-- their way in the others.
--
-- 1. Every sheet starts with the account of the row. Its columns are
--    Wallet, Portfolio, Network and Type. A row of several accounts names
--    each type, as in "bip44, bip84". Such a row is a transaction between
--    the two accounts of a portfolio, or a portfolio on a network where
--    it has both. In a sheet of the addresses of transactions, Type is
--    the type of the account that holds the address of the row.
--
--    The sheet of the address book is the exception. A contact is of no
--    wallet, no portfolio and no account, so its sheet starts with its
--    network alone (@contactColumns@).
--
-- 2. Then comes what the listing is about, the most telling first. The
--    sheet of the coins goes on with the coin, in full and by its short
--    id. The sheet of the transactions goes on with the txid.
--
-- 3. A heading means one thing. Two sheets give the columns they share
--    in the same order. So the label of an address is Address label in
--    every sheet, that of a transaction is Transaction label, and that of
--    a contact of the address book is Contact label. The tags follow the
--    same rule. Those of an address are Address tags, right after its
--    label, those of a transaction are Transaction tags, right after its
--    label, and those of a contact Contact tags. A cell holds the tags
--    of its row with a space between them, which a tag never has, so a
--    filter of the spreadsheet that looks for a word finds the rows of a
--    tag. The screen calls Incoming, Outgoing and Internal the type of a
--    transaction. A sheet keeps Type for the type of the account, and
--    names that column Direction.
--
-- 4. The date the wallet created the element comes last, when it has
--    one. A portfolio, an address and a pending transaction have one. The
--    time of a transaction, or of the transaction that paid a coin, is
--    not such a date. A history is sorted by it, so it comes right after
--    the identifier.
--
-- The columns of a sheet are fixed, whatever the rows. A script, or a
-- sheet that refers to the columns of another, finds each column where it
-- was. A value unknown, or one that does not apply, leaves its cell
-- empty. The block of an unconfirmed transaction is one.
--
-- = Times
--
-- Each time takes three columns (@timeColumns@).
--
-- The first gives it in UTC. One zone for every row sorts them right
-- across the changes of the clocks. It is also the time a block explorer
-- shows.
--
-- The second gives it on the clock of the computer, as the screen of hw
-- does.
--
-- The third says how far that clock was from UTC, as in UTC+01:00. The
-- offset is that of the day of the time, not of the day of the export. A
-- time of the summer is in summer time. Without this column, a local
-- time would not say which of the two hours it means when the clocks go
-- back.
--
-- The zone of each time comes from the computer, which is an action. The
-- columns take it as a function instead ('ZoneAt'). They stay pure, and
-- a test gives the zone it wants. 'localListingSheet' reads the zones of
-- the computer.
--
-- = The addresses of a transaction
--
-- A transaction spends from any number of addresses and pays any number.
-- A sheet has a fixed number of columns. No number of columns holds
-- every address of every transaction. So the addresses are given twice.
--
-- The row of a transaction names three of them (@mainAddressColumns@):
-- the address it spends the most from, the one it pays the most, and its
-- change. A contact of the address book comes first under From and To,
-- since it says who paid or who was paid. Each address comes with its
-- value, and with its path and its label, or with the label of its
-- contact. The row counts the others in one column. Three addresses tell
-- an ordinary payment at a glance. More of them would widen every row for
-- the few transactions that have more.
--
-- A sheet of its own then has a row for each address of each transaction
-- ('txAddressSheet'). It leaves none out, whatever their number. A
-- spreadsheet works well on such rows. Its user filters on an address,
-- sums by label, and finds every payment to one address, even where that
-- address was not paid the most. The txid matches each row with the row
-- of its transaction.
--
-- = The spreadsheet of the wallet
--
-- exportsheet writes the six listings for every portfolio at once, and
-- the addresses of their transactions ('walletSheets'). The rows of each
-- portfolio follow those of the one before in each tab.
module Haskoin.Wallet.Export.Sheet
  ( Cell (..),
    Sheet (..),
    listingSheet,
    txAddressSheet,
    localListingSheet,
    localTxSheets,
    sheetTimes,
    TxSheets (..),
    PortfolioSheets (..),
    walletSheets,
    stacked,
  )
where

import Control.Monad (mfilter, (<=<))
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Ord (Down (..))
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (LocalTime, UTCTime, getTimeZone, utc, utcToLocalTime)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Cli.Response (Group (..), GroupOf (..), Response (..))
import Haskoin.Wallet.Contacts (Contact (..), inFours)
import Haskoin.Wallet.Database.Account (AccountKeys (..), CoinTotals (..), NetworkView (..), PortfolioView (..))
import Haskoin.Wallet.Database.Address (AddressBalance (..), AddressFunds (..), AddressView (..), CoinBalance (..), addressViewPoolPath, coinBalanceNotSpendableYet, isIntPath)
import Haskoin.Wallet.Database.Coin (JsonCoin (..), LockWords (..), coinStateText, coinText)
import Haskoin.Wallet.Database.Portfolio (Place (..), Placed (..), PortfolioRef (..), placedAt, portfolioName, walletName)
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Keys (AccountKind, PoolPath (..), kindName, poolPathText)
import Haskoin.Wallet.Network (AnyNetwork, HwNetwork, On (..))
import Haskoin.Wallet.ShortId (shortCoinText, shortHashText)
import Haskoin.Wallet.Tags (ShownTag, shownTagsText)
import Haskoin.Wallet.Tx.Addresses (HeldAddress (..), TxAddress (..), eachOutput, paidTo, spentFrom)
import Haskoin.Wallet.Tx.Size (PaidRate)
import Haskoin.Wallet.Util (ZoneAt, offsetText)
import Numeric.Natural (Natural)

-- | A cell of a sheet, with the kind of what it holds. A spreadsheet
-- treats each kind its own way: it keeps text as it is, sums numbers and
-- sorts times.
data Cell
  = -- | Text: a name, a label, an address, a hash or a word of state. It
    -- is never a number, nor a formula, whatever it starts with.
    TextCell !Text
  | -- | An amount in satoshis, below zero for what leaves the account.
    -- Satoshis are whole numbers: a spreadsheet holds every amount
    -- exactly, all 21 million bitcoins included, and no locale reads its
    -- decimal point the wrong way.
    SatoshiCell !Integer
  | -- | A whole number that counts something: confirmations, coins,
    -- addresses, a block height, virtual bytes
    CountCell !Natural
  | -- | The fee rate a transaction pays, in satoshis per virtual byte: the
    -- one number of the sheets with a decimal, as the screen shows it.
    -- A whole number would read 0 for a rate below 1. The spreadsheet
    -- file holds the number itself. The CSV file writes it with a point,
    -- which a program set to a language that writes a comma there may
    -- take for text.
    RateCell !PaidRate
  | -- | A time in UTC
    TimeCell !UTCTime
  | -- | A time as a clock read it, in the zone the column beside it
    -- names. A spreadsheet has no time zones, so the cell holds the
    -- reading of the clock alone.
    LocalTimeCell !LocalTime
  | -- | Nothing: a value hw does not know, or one that does not apply
    EmptyCell
  deriving (Eq, Show)

-- | A sheet: the heading of each column, then the cells of each row, one
-- for each column
data Sheet = Sheet
  { sheetHeadings :: ![Text],
    sheetRows :: ![[Cell]]
  }
  deriving (Eq, Show)

-- | A column of the sheet of a listing: its heading, and its cell in the
-- row of an element. A heading goes with its cell, so that the two cannot
-- drift apart.
data Column element = Column !Text !(element -> Cell)

-- | The sheet of the elements, a row for each, under the columns given
sheetOf :: [Column element] -> [element] -> Sheet
sheetOf columns elements =
  Sheet
    { sheetHeadings = [heading | Column heading _ <- columns],
      sheetRows = [[cell element | Column _ cell <- columns] | element <- elements]
    }

-- | The sheet of elements that may be of several networks, a row for each,
-- under the columns of its network. The headings name no network, so those
-- of one network are those of all.
sheetOn :: (forall n. (HwNetwork n) => [Column (f n)]) -> [On f] -> Sheet
sheetOn columns elements =
  Sheet
    { sheetHeadings = sheetHeadings (sheetOf (columns @'Btc) []),
      sheetRows = [cells | On _ element <- elements, cells <- sheetRows (sheetOf columns [element])]
    }

-- | The columns of the elements that hold what the columns given read:
-- columns shared by two listings whose elements differ
through :: (element -> part) -> [Column part] -> [Column element]
through part columns = [Column heading (cell . part) | Column heading cell <- columns]

-- | The columns of the elements that may hold what the columns given
-- read, empty for an element that does not, as an address of a
-- transaction that is not in the address book
throughMaybe :: (element -> Maybe part) -> [Column part] -> [Column element]
throughMaybe part columns = [Column heading (maybe EmptyCell cell . part) | Column heading cell <- columns]

-- | The sheet of the answer of a listing, which is one of portfolios,
-- addresses, balances, coins, txs, pendingtxs and contacts. Nothing for any other
-- answer, an error included. The rows of the groups of an answer follow
-- each other, each with the portfolio and the network of its group. The
-- function gives the zone each time is read in for its local columns.
listingSheet :: ZoneAt -> Response -> Maybe Sheet
listingSheet zoneAt = \case
  ResponsePortfolios portfolios -> Just (sheetOf (portfolioColumns zoneAt) (concatMap portfolioRows portfolios))
  ResponseAddresses groups -> Just (sheetOf (addressColumns zoneAt) (concatMap inPlace groups))
  ResponseBalances groups -> Just (sheetOf (balanceColumns zoneAt) (concatMap (inPlace . fst) groups))
  ResponseCoins groups -> Just (sheetOn (coinColumns zoneAt) (concatMap placedRows groups))
  ResponseTxs groups -> Just (sheetOn (txColumns zoneAt) (concatMap placedRows groups))
  ResponsePendingTxs _ held -> Just (sheetOn (pendingColumns zoneAt) held)
  ResponseContacts groups -> Just (sheetOf (contactColumns zoneAt) [(net, contact) | (net, contacts) <- groups, (contact, _) <- contacts])
  _ -> Nothing

-- | The sheet of the addresses of the transactions of an answer of txs or
-- of pendingtxs. It has a row for each address each transaction spends
-- from or pays (@txAddressRows@), in the order of the transactions.
-- Nothing for any other answer. The function gives the zone each time is
-- read in for its local columns.
txAddressSheet :: ZoneAt -> Response -> Maybe Sheet
txAddressSheet zoneAt = \case
  ResponseTxs groups -> Just (sheetOn (txAddressRowColumns zoneAt) [On net row | On net listed <- concatMap placedRows groups, row <- txAddressRows (placedInfo listed)])
  ResponsePendingTxs _ held -> Just (sheetOn (pendingAddressRowColumns zoneAt) [On net row | On net placed <- held, row <- txAddressRows placed])
  _ -> Nothing

-- | The rows of a group of an answer, each with the portfolio and the
-- network of the group
inPlace :: Group row -> [(Place, row)]
inPlace g = (groupPlace g,) <$> groupRows g

-- | The rows of a group whose rows are values of its network, each with
-- its portfolio
placedRows :: On (GroupOf f) -> [On (Placed f)]
placedRows (On net (GroupOf g)) = On net . Placed (placePortfolio (groupPlace g)) <$> groupRows g

-- | The portfolio and the network of a row, which its type names
placeOfRow :: forall f n. (HwNetwork n) => Placed f n -> Place
placeOfRow placed = placedAt (On (network @n) placed)

-- | A transaction of txs without the balance after it, as the columns that
-- txs and pendingtxs share read it
placedInfo :: Placed ListedTx n -> Placed TxInfo n
placedInfo (Placed ref listed) = Placed ref (listedTxInfo listed)

-- | A sheet of an answer, its local times on the clock of this computer.
-- The function given makes the sheet with the zones it is given.
--
-- The zone of a time is read from the computer, and a sheet takes the
-- zones as a function. So the sheet is made twice. The first one, all in
-- UTC, tells which times the sheet holds. The second one has the zone of
-- each. A zone changes no time in UTC, so the times of the first sheet
-- are those of the second, and none is left without its zone.
withLocalZones :: (ZoneAt -> Response -> Maybe Sheet) -> Response -> IO (Maybe Sheet)
withLocalZones sheetWith answer = case sheetWith (const utc) answer of
  Nothing -> return Nothing
  Just inUtc -> do
    zones <- Map.fromList <$> mapM (\time -> (time,) <$> getTimeZone time) (nubOrd (sheetTimes inUtc))
    return $ sheetWith (\time -> Map.findWithDefault utc time zones) answer

-- | The sheet of the answer of a listing, its local times on the clock of
-- this computer ('listingSheet')
localListingSheet :: Response -> IO (Maybe Sheet)
localListingSheet = withLocalZones listingSheet

-- | The two sheets of an answer of txs or of pendingtxs, their local
-- times on the clock of this computer: the transactions ('listingSheet'),
-- and the addresses of each ('txAddressSheet'). Nothing for any other
-- answer.
localTxSheets :: Response -> IO (Maybe TxSheets)
localTxSheets answer = do
  transactions <- withLocalZones listingSheet answer
  addresses <- withLocalZones txAddressSheet answer
  return (TxSheets <$> transactions <*> addresses)

-- | Every time a sheet gives in UTC, in the order of its rows
sheetTimes :: Sheet -> [UTCTime]
sheetTimes sheet = [time | TimeCell time <- concat (sheetRows sheet)]

{- Cells -}

-- | Text in a cell, or an empty cell for no text, as a missing label
textCell :: Text -> Cell
textCell t
  | Text.null t = EmptyCell
  | otherwise = TextCell t

-- | An amount in satoshis in a cell
satoshiCell :: (Integral a) => a -> Cell
satoshiCell = SatoshiCell . toInteger

-- | A count in a cell
countCell :: (Integral a) => a -> Cell
countCell = CountCell . fromIntegral

-- | The path of an address in a cell, as every view writes it, with the
-- type of its account in front: bip84\/0\/3.
--
-- The sheets have a column for the type, and wrote the path without it,
-- as \/0\/3. That did not name an address in the row of a transaction
-- that involves both accounts of a portfolio, whose type is "bip44,
-- bip84", and the cell could not be pasted into show or label. One
-- form everywhere costs five letters, and a path read in any sheet is
-- one that every command takes. The column of the type stays, for a
-- filter.
pathCell :: PoolPath -> Cell
pathCell = TextCell . poolPathText

-- | An address in full in a cell, as the network writes it
addressCell :: (HwNetwork n) => Address n -> Cell
addressCell = TextCell . addrToText

-- | A hash in a cell, in hexadecimal, as the commands take it
hashCell :: TxHash -> Cell
hashCell = TextCell . txHashToHex

-- | The short id of a hash in a cell, its first 8 digits, as the screen
-- shows it and the commands take it too
shortHashCell :: TxHash -> Cell
shortHashCell = TextCell . cs . shortHashText

-- | Hashes in one cell, each in full, apart by a comma and a space. An
-- empty cell for none.
hashesCell :: [TxHash] -> Cell
hashesCell = textCell . Text.intercalate ", " . map txHashToHex

-- | The height of the block of a transaction in a cell, or an empty cell
-- for one in no block yet
blockCell :: Store.BlockRef -> Cell
blockCell = \case
  Store.BlockRef height _ -> countCell height
  Store.MemRef _ -> EmptyCell

{- Columns that several sheets share -}

-- | The first three columns of every sheet. They say where a row is, by
-- its wallet, its portfolio and its network. The type of the account
-- follows them ('typeColumn').
placeColumns :: [Column Place]
placeColumns =
  [ Column "Wallet" (TextCell . walletName . refWallet . placePortfolio),
    Column "Portfolio" (TextCell . portfolioName . refPortfolio . placePortfolio),
    Column "Network" (\place -> TextCell (cs (placeNetwork place).name))
  ]

-- | The fourth column of every sheet. It gives the type of the account
-- of a row, bip44 or bip84. A row of several accounts names each type,
-- apart by a comma and a space. The cell is empty for a row that has
-- none.
typeColumn :: (element -> [AccountKind]) -> Column element
typeColumn kinds = Column "Type" (textCell . Text.intercalate ", " . map kindName . kinds)

-- | The column of the chain of an address. It says receiving for an
-- address the user hands out, and change for one the wallet pays its
-- change to. The path tells it too, by its first number. A word is what
-- a filter of the spreadsheet picks.
chainColumn :: (element -> Bool) -> Column element
chainColumn isChange = Column "Chain" (TextCell . chainWord . isChange)

-- | The word for the chain of an address, given whether it is a change
-- address
chainWord :: Bool -> Text
chainWord isChange = if isChange then "change" else "receiving"

-- | The three columns of a time, under the name given. They give the
-- time in UTC, then on the clock of the computer, then how far that clock
-- was from UTC then ('offsetText'). All three are empty for a time hw
-- does not know.
timeColumns :: ZoneAt -> Text -> (element -> Maybe UTCTime) -> [Column element]
timeColumns zoneAt name timeOf =
  [ Column (name <> " (UTC)") (maybe EmptyCell TimeCell . timeOf),
    Column (name <> " (local)") (maybe EmptyCell (\time -> LocalTimeCell (utcToLocalTime (zoneAt time) time)) . timeOf),
    Column (name <> " (offset)") (maybe EmptyCell (TextCell . offsetText . zoneAt) . timeOf)
  ]

{- Portfolios -}

-- | The rows of a portfolio in the sheet of portfolios, one for each of
-- its networks
portfolioRows :: PortfolioView -> [(PortfolioView, NetworkView)]
portfolioRows portfolio = (portfolio,) <$> viewNetworks portfolio

-- | The columns of the portfolios, a row for each network of each. They
-- give where the portfolio is and the types of its accounts there,
-- whether it is the active one, its description and that of its wallet,
-- the paths of its accounts, what its coins are worth there and what it
-- can spend of them now, the balances the store gave, its coins and its
-- addresses, and when it was created.
--
-- A network where the portfolio never synced leaves its amounts and its
-- coins empty: hw asked no server about it, and a zero in a sheet would
-- be added up as what the portfolio holds.
--
-- The column Active says yes or no. A filter of the spreadsheet picks
-- those words. It could not pick the * of the screen and an empty cell.
--
-- The sheet gives what the verbose view gives, but the keys of the
-- accounts and the fingerprint of the mnemonic. A key in a spreadsheet
-- would let anyone it reaches see every address and every payment of the
-- account. A fingerprint has 8 hexadecimal digits, and about one in 40
-- has no letter. A spreadsheet would read such a one as a number, and
-- drop its leading zeros, without a word. The verbose view of portfolios
-- gives both.
portfolioColumns :: ZoneAt -> [Column (PortfolioView, NetworkView)]
portfolioColumns zoneAt =
  through placeOf placeColumns
    <> [ typeColumn (map keysKind . networkViewAccounts . snd),
         Column "Active" $ \(portfolio, _) -> TextCell (if viewActive portfolio then "yes" else "no"),
         Column "Description" $ \(portfolio, _) -> textCell (viewDescription portfolio),
         Column "Wallet description" $ \(portfolio, _) -> textCell (viewWalletDescription portfolio),
         Column "Account paths" $ onNetwork (textCell . Text.intercalate ", " . map (cs . pathToStr . keysPath) . networkViewAccounts),
         Column "Total (sats)" $ onceSynced (satoshiCell . networkViewTotal),
         Column "Spendable (sats)" $ onceSynced (satoshiCell . networkViewSpendable),
         Column "Confirmed (sats)" $ onceSynced (satoshiCell . networkViewConfirmed),
         Column "Unconfirmed (sats)" $ onceSynced (satoshiCell . networkViewUnconfirmed),
         Column "Coins" $ onceSynced (countCell . networkViewCoins),
         Column "Addresses" $ onNetwork (countCell . networkViewAddresses)
       ]
    <> timeColumns zoneAt "Created" (Just . viewCreated . fst)
  where
    placeOf (portfolio, net) = Place (viewRef portfolio) (networkViewNetwork net)
    onNetwork cell (_, net) = cell net
    -- A cell hw can fill only once the portfolio synced on the network
    onceSynced cell (_, net)
      | networkViewSynced net = cell net
      | otherwise = EmptyCell

{- Addresses and balances -}

-- | The columns that name an address of a portfolio. They give where it
-- is, the type of its account, the address, its path there, its chain
-- and its label. addresses and balances start with them. The address
-- comes before its path. It is what another wallet or a block explorer
-- shows, and what every other sheet names it by. The path alone does not
-- name an address, since each account of the portfolio has one at
-- \/0\/3. The tags of the address come right after its label
-- ('tagsCell').
addressNameColumns :: [Column (Place, AddressView, [ShownTag])]
addressNameColumns =
  through (\(place, _, _) -> place) placeColumns
    <> [ typeColumn (\(place, addr, _) -> maybe [] (pure . pathKind) (addressViewPoolPath (placeNetwork place) addr)),
         Column "Address" (\(_, addr, _) -> TextCell (addressViewAddress addr)),
         Column "Path" (\(place, addr, _) -> maybe EmptyCell pathCell (addressViewPoolPath (placeNetwork place) addr)),
         chainColumn (\(_, addr, _) -> addressViewInternal addr),
         Column "Address label" (\(_, addr, _) -> textCell (addressViewLabel addr)),
         Column "Address tags" (\(_, _, tags) -> tagsCell tags)
       ]

-- | Tags in a cell: a space between them, without their colours, in the
-- order of the alphabet. An empty cell for no tag. One cell holds every
-- tag of a row: a column for each tag would change the columns of a
-- sheet with the tags of the wallet, and the columns of a sheet are
-- fixed.
tagsCell :: [ShownTag] -> Cell
tagsCell = textCell . shownTagsText

-- | The columns of what the store counts at an address. addresses and
-- balances end with them. They give its confirmed and unconfirmed
-- balances, all it ever received, its coins and its transactions. Then
-- come the columns of when the wallet created the address.
addressStoreColumns :: ZoneAt -> [Column AddressView]
addressStoreColumns zoneAt = addressCountColumns <> addressCreatedColumns zoneAt

-- | The first of the 'addressStoreColumns': what the store counts at an
-- address
addressCountColumns :: [Column AddressView]
addressCountColumns =
  [ Column "Confirmed (sats)" (satoshiCell . addrBalanceConfirmed . addressViewBalance),
    Column "Unconfirmed (sats)" (satoshiCell . addrBalanceUnconfirmed . addressViewBalance),
    Column "Received (sats)" (satoshiCell . addrBalanceReceived . addressViewBalance),
    Column "Coins" (countCell . addrBalanceCoins . addressViewBalance),
    Column "Transactions" (countCell . addrBalanceTxs . addressViewBalance)
  ]

-- | The last of the 'addressStoreColumns': when the wallet created the
-- address
addressCreatedColumns :: ZoneAt -> [Column AddressView]
addressCreatedColumns zoneAt = timeColumns zoneAt "Created" (Just . addressViewCreated)

-- | The columns of the addresses, each with what its coins are worth and
-- what it can spend of them now. They give what the verbose view gives.
--
-- An address of a pool that never synced leaves every amount and every
-- count empty, as the views of the screen leave them out (the type
-- t'AddressFunds'): hw asked no server about it, and a zero in a sheet
-- reads as a fact.
addressColumns :: ZoneAt -> [Column (Place, (AddressView, AddressFunds, [ShownTag]))]
addressColumns zoneAt =
  through (\(place, (addr, _, tags)) -> (place, addr, tags)) addressNameColumns
    <> onceSynced
      ( through
          snd
          [ Column "Total (sats)" (satoshiCell . coinsTotal),
            Column "Spendable (sats)" (satoshiCell . coinsSpendable)
          ]
          <> through fst addressCountColumns
      )
    <> through (\(_, (addr, _, _)) -> addr) (addressCreatedColumns zoneAt)
  where
    -- Columns of an address and the totals of its coins, empty for an
    -- address whose totals are not known
    onceSynced columns =
      [ Column heading $ \(_, (addr, funds, _)) -> case funds of
          NotSynced -> EmptyCell
          Holds totals -> cell (addr, totals)
      | Column heading cell <- columns
      ]

-- | The columns of the addresses that hold coins, each with the balance
-- of its coins. They give what the verbose view gives, with the value
-- the wallet cannot spend in its four parts. Then come the columns of
-- the store that the sheet of the addresses has too. The two sheets
-- split the same coins two ways, by what the wallet can spend and by what
-- is confirmed. This one alone gives the parts of what it cannot spend.
balanceColumns :: ZoneAt -> [Column (Place, (AddressView, CoinBalance, [ShownTag]))]
balanceColumns zoneAt =
  through (\(place, (addr, _, tags)) -> (place, addr, tags)) addressNameColumns
    <> through
      (\(_, (_, balance, _)) -> balance)
      [ Column "Total (sats)" (satoshiCell . coinBalanceTotal),
        Column "Spendable (sats)" (satoshiCell . coinBalanceSpendable),
        Column "Locked by tx (sats)" (satoshiCell . coinBalanceLockedByTx),
        Column "Locked by you (sats)" (satoshiCell . coinBalanceLockedByUser),
        Column "Locked by tag (sats)" (satoshiCell . coinBalanceLockedByTag),
        Column "Locked by tokens (sats)" (satoshiCell . coinBalanceLockedByTokens),
        Column "Not spendable yet (sats)" (satoshiCell . coinBalanceNotSpendableYet)
      ]
    <> through (\(_, (addr, _, _)) -> addr) (addressStoreColumns zoneAt)

{- Coins -}

-- | The columns of the coins. They give where the coin is and the type
-- of its account. Then the coin, in full and by its short id, as
-- lockcoin and --coin take it. Then the transaction that paid it, in
-- full and by its short id, and the index of its output there. Then the
-- time of that transaction, the value of the coin, its state, its
-- confirmations and its block. Then the address that holds it, with its
-- path, its chain, its label and its tags, and the label of the
-- transaction.
--
-- The txid is in the name of the coin already. It has columns of its own
-- so that a coin is matched with its row in the sheet of the
-- transactions. That sheet names each transaction by its txid.
coinColumns :: (HwNetwork n) => ZoneAt -> [Column (Placed JsonCoin n)]
coinColumns zoneAt =
  through placeOfRow placeColumns
    <> through
      placedValue
      ( [ typeColumn (maybe [] (pure . pathKind) . jsonCoinPath),
          Column "Coin" (TextCell . cs . coinText . jsonCoinOutpoint),
          Column "Short coin" (TextCell . cs . shortCoinText . jsonCoinOutpoint),
          Column "Txid" (\coin -> hashCell (jsonCoinOutpoint coin).hash),
          Column "Short txid" (\coin -> shortHashCell (jsonCoinOutpoint coin).hash),
          Column "Output index" (\coin -> countCell (jsonCoinOutpoint coin).index)
        ]
          <> timeColumns zoneAt "Time" jsonCoinTime
          <> [ Column "Value (sats)" (satoshiCell . jsonCoinValue),
               Column "State" (TextCell . cs . coinStateText FullLockWords),
               -- The pending transaction that holds the coin, by the hash
               -- pendingtxs shows for it: its nosigHash until it is
               -- signed, then its txid. Each is a column of the sheet of
               -- the pending transactions, where the hash finds its row.
               Column "Locked by" (maybe EmptyCell hashCell . jsonCoinLockedBy),
               Column "Confirmations" (countCell . jsonCoinConfirmations),
               Column "Block" (blockCell . jsonCoinBlock),
               Column "Address" (addressCell . jsonCoinAddress),
               Column "Path" (maybe EmptyCell pathCell . jsonCoinPath),
               chainColumn jsonCoinChange,
               Column "Address label" (textCell . jsonCoinAddressLabel),
               Column "Address tags" (tagsCell . jsonCoinAddressTags),
               Column "Transaction label" (textCell . jsonCoinTxLabel)
             ]
      )

{- Transactions -}

-- The sheets of txs and of pendingtxs are made of the same columns, in
-- the same order. Each adds its own between them. txs adds the time of
-- the transaction, the balance after it and where it stands on the
-- chain. pendingtxs adds the nosigHash, what the transaction replaces
-- and when the wallet started holding it.

-- | The columns of the transactions of the portfolio, each with the
-- balance after it on its network. They give where the transaction is
-- and the types of the accounts it involves, its txid in full and by its
-- short id, its time, its direction, what it adds or takes, its fee, the
-- balance, where it stands, what replaced it, its label, its addresses
-- and its lock time.
txColumns :: forall n. (HwNetwork n) => ZoneAt -> [Column (Placed ListedTx n)]
txColumns zoneAt =
  through placedInfo (txAccountColumns <> txidColumns)
    <> timeColumns zoneAt "Time" (txTime . listedTxInfo . placedValue)
    <> through placedInfo amountColumns
    <> [Column "Balance (sats)" (maybe EmptyCell SatoshiCell . listedTxBalance . placedValue)]
    <> through
      placedInfo
      ( [ statusColumn,
          Column "Confirmations" $ ofChain (countCell . chainConfirmations),
          Column "Block" $ ofChain (blockCell . chainBlock),
          Column "Replaced by" $ ofChain (hashesCell . chainReplacedBy),
          txLabelColumn,
          txTagsColumn
        ]
          <> mainAddressColumns
          <> [lockTimeColumn]
      )
  where
    -- A cell of what the chain says of a transaction. txs lists no
    -- transaction in preparation, whose cell would be empty.
    ofChain :: (ChainStatus -> Cell) -> Placed TxInfo n -> Cell
    ofChain cell (Placed _ info) = case txInfoStatus info of
      OnChain status -> cell status
      Pending _ -> EmptyCell

-- | The columns of the pending transactions. They give where the
-- transaction is and the types of the accounts it involves, both its
-- hashes, each in full and by its short id, its direction, what it adds
-- or takes, its fee, how far it got, what it replaces, its label, its
-- addresses, its lock time, and when the wallet started holding it. The
-- nosigHash comes first. It names the transaction before and after it is
-- signed, and the txid is empty until then.
pendingColumns :: (HwNetwork n) => ZoneAt -> [Column (Placed TxInfo n)]
pendingColumns zoneAt =
  txAccountColumns
    <> nosigHashColumns
    <> txidColumns
    <> amountColumns
    <> [ Column "Change in fee (sats)" $ \(Placed _ info) -> maybe EmptyCell satoshiCell (summaryChangeInFee (txInfoSummary info)),
         statusColumn,
         Column "Replaces" $ inPreparation (hashesCell . pendingReplaces),
         txLabelColumn,
         txTagsColumn
       ]
    <> mainAddressColumns
    <> [lockTimeColumn]
    <> timeColumns zoneAt "Created" (txTime . placedValue)

-- | A cell of what the wallet keeps of a transaction in preparation.
-- pendingtxs lists no other, whose cell would be empty.
inPreparation :: (PendingStatus -> Cell) -> Placed TxInfo n -> Cell
inPreparation cell (Placed _ info) = case txInfoStatus info of
  Pending status -> cell status
  OnChain _ -> EmptyCell

-- | The columns of the nosigHash of a transaction in preparation, in
-- full then by its short id
nosigHashColumns :: [Column (Placed TxInfo n)]
nosigHashColumns =
  [ Column "Nosighash" $ inPreparation (hashCell . pendingNosigHash),
    Column "Short nosighash" $ inPreparation (shortHashCell . pendingNosigHash)
  ]

-- | The first four columns of a sheet of transactions. They give where
-- the transaction is, and the types of the accounts of the portfolio it
-- involves, those it spends from and those it pays.
txAccountColumns :: (HwNetwork n) => [Column (Placed TxInfo n)]
txAccountColumns = through placeOfRow placeColumns <> [typeColumn (summaryKinds . txInfoSummary . placedValue)]

-- | The columns of the txid of a transaction, in full then by its short
-- id, both empty for one in preparation not signed yet
txidColumns :: [Column (Placed TxInfo n)]
txidColumns =
  [ Column "Txid" $ \(Placed _ info) -> maybe EmptyCell hashCell (txInfoHash info),
    Column "Short txid" $ \(Placed _ info) -> maybe EmptyCell shortHashCell (txInfoHash info)
  ]

-- | The columns of what a transaction adds to the portfolio or takes
-- from it. They give its direction, its amount, fee included, its fee,
-- its fee rate and its size. The rate is counted on that size. The fee
-- of a payment received is the fee its payer paid.
amountColumns :: [Column (Placed TxInfo n)]
amountColumns =
  directionColumn
    : through
      (txInfoSummary . placedValue)
      [ Column "Amount (sats)" (SatoshiCell . summaryAmount),
        Column "Fee (sats)" (satoshiCell . summaryFee),
        Column "Fee rate (sat/vB)" (RateCell . summaryFeeRate),
        Column "Size (vB)" (countCell . summarySize)
      ]

-- | The column of the direction of a transaction: Incoming, Outgoing or
-- Internal, as the screen names its type
directionColumn :: Column (Placed TxInfo n)
directionColumn = Column "Direction" $ \(Placed _ info) -> TextCell (cs (typeWord (summaryType (txInfoSummary info))))

-- | The column of where a transaction stands ('statusText')
statusColumn :: Column (Placed TxInfo n)
statusColumn = Column "Status" $ \(Placed _ info) -> TextCell (statusText (txInfoStatus info))

-- | Where a transaction stands, in words. One on the chain is confirmed,
-- unconfirmed, or dead. A dead one was replaced or dropped, and never
-- confirms. One in preparation is as far as it got, which is one of not
-- signed, signed, sent and conflicted ('pendingStatusText').
statusText :: TxStatus -> Text
statusText = \case
  OnChain status
    | chainDead status -> "dead"
    | chainConfirmations status == 0 -> "unconfirmed"
    | otherwise -> "confirmed"
  Pending status -> cs (pendingStatusText status)

-- | The column of the label of a transaction
txLabelColumn :: Column (Placed TxInfo n)
txLabelColumn = Column "Transaction label" $ \(Placed _ info) -> textCell (txInfoLabel info)

-- | The column of the tags of a transaction, right after its label
txTagsColumn :: Column (Placed TxInfo n)
txTagsColumn = Column "Transaction tags" $ \(Placed _ info) -> tagsCell (txOwnTags (txInfoTags info))

-- | The column of the lock time of a transaction, as the transaction
-- holds it. It is the block the transaction waits for, or a Unix time
-- from 500,000,000 up. The cell is empty for a transaction that has
-- none. The lock time says the least of a transaction, so it comes after
-- its addresses.
lockTimeColumn :: Column (Placed TxInfo n)
lockTimeColumn = Column "Lock time" $ \(Placed _ info) -> case summaryLockTime (txInfoSummary info) of
  0 -> EmptyCell
  lockTime -> countCell lockTime

{- The addresses of a transaction -}

-- | The addresses of a transaction, by what it does with them, as its
-- verbose view lists them under From, To and Change. In each list the
-- address of the largest value comes first.
data TxAddresses n = TxAddresses
  { -- | The addresses it spends from
    spentAddresses :: ![TxAddress n],
    -- | The addresses it pays
    paidAddresses :: ![TxAddress n],
    -- | The addresses it sends its change to
    changeAddresses :: ![TxAddress n]
  }

-- | The addresses of a transaction ('spentFrom', 'paidTo'), under each
-- role the contacts of the address book first, then the largest value
-- first. An address whose value hw does not know, one another wallet
-- spends from, comes after those it knows.
--
-- A contact comes first because the row of a transaction names the first
-- address of each role, and a contact tells whom the transaction paid, or
-- who paid it. The screen names a contact before a stranger too, whatever
-- each is paid. A payment of 0.01 to the landlord and of 0.05 to a
-- stranger then names the landlord in the file as it does on the screen,
-- and counts the stranger.
--
-- What tells change from a payment is what tells it in the verbose view
-- ('paidTo'). The change of a payment the portfolio makes is at a change
-- address, or back to an address the payment spends from. Another
-- address of the portfolio it pays is paid, as a recipient. A
-- transaction between the addresses of the portfolio has its change by
-- the same rule. A payment the portfolio receives has no change here,
-- since the change of the payer is nothing to the portfolio.
txAddresses :: TxInfo n -> TxAddresses n
txAddresses info = TxAddresses (ranked (spentFrom info)) (ranked to) (ranked change)
  where
    (to, change) = paidTo info
    -- The sort keeps the order of addresses of the same rank, so that the
    -- same transaction always gives the same order
    ranked = sortOn (\address -> (isNothing (txAddressContact address), Down (txAddressValue address)))

-- | The columns of the addresses the row of a transaction names. They
-- give the address it spends the most from, the one it pays the most,
-- its change, and the count of the addresses those leave out. A contact
-- comes before the others under its role ('txAddresses'). The sheet
-- of the addresses has a row for each of them all ('txAddressSheet').
mainAddressColumns :: (HwNetwork n) => [Column (Placed TxInfo n)]
mainAddressColumns =
  mainAddressOf "From" True spentAddresses
    <> mainAddressOf "To" True paidAddresses
    -- A change address has no label, and is no contact. It may have tags.
    <> mainAddressOf "Change" False changeAddresses
    <> [Column "Other addresses" $ \(Placed _ info) -> countCell (unnamedAddresses (txAddresses info))]

-- | How many addresses of a transaction its row does not name: all of
-- each role but the first
unnamedAddresses :: TxAddresses n -> Int
unnamedAddresses addresses = sum [length (drop 1 (role addresses)) | role <- [spentAddresses, paidAddresses, changeAddresses]]

-- | The columns of the first address of a role, under the name given,
-- in the order of the sheet of the addresses. They give the address in
-- full, its path, its label, its tags, the label and the tags of its
-- contact, and what the transaction spends from it or pays it. The flag
-- says whether the role names somebody: the address a transaction spends
-- from or pays may have a label, of the wallet or of a contact. Its
-- change has neither, and so no column for them.
--
-- An address of the portfolio comes with its path and its label. An
-- address of another portfolio comes without them. The row has no column
-- for the portfolio of a path, and a path alone would read as one of the
-- portfolio of the row. The sheet of the addresses names that portfolio.
-- The value is empty for an address another wallet spends from, since
-- its coins are nothing to this one.
--
-- The label and the tags of a contact have columns of their own, as in
-- the sheet of the addresses ('contactNameColumns'). In the columns of
-- the label and the tags of an address of the portfolio, a contact would
-- read as an address of the wallet.
mainAddressOf :: forall n. (HwNetwork n) => Text -> Bool -> (TxAddresses n -> [TxAddress n]) -> [Column (Placed TxInfo n)]
mainAddressOf name labelled role =
  [ Column (name <> " address") $ \(Placed _ info) -> maybe EmptyCell (addressCell . txAddress) (mainOf info),
    Column (name <> " path") $ \(Placed _ info) -> maybe EmptyCell (pathCell . heldPath) (ownOf info)
  ]
    <> [Column (name <> " label") $ \(Placed _ info) -> maybe EmptyCell (textCell . heldLabel) (ownOf info) | labelled]
    <> [Column (name <> " tags") $ \(Placed _ info) -> maybe EmptyCell (tagsCell . txAddressShownTags) (mainOf info)]
    <> (if labelled then ofRole (throughMaybe (txAddressContact <=< mainOf . placedValue) contactNameColumns) else [])
    <> [Column (name <> " value (sats)") $ \(Placed _ info) -> maybe EmptyCell satoshiCell (txAddressValue =<< mainOf info)]
  where
    mainOf :: TxInfo n -> Maybe (TxAddress n)
    mainOf = listToMaybe . role . txAddresses
    -- Where the address is, when it is of the portfolio of the
    -- transaction
    ownOf :: TxInfo n -> Maybe HeldAddress
    ownOf info = mfilter (isNothing . heldIn) (txAddressHeld =<< mainOf info)
    -- Columns of the role, by the name of the role: Contact label is
    -- From contact label in the columns of From
    ofRole columns = [Column (name <> " " <> Text.toLower heading) cell | Column heading cell <- columns]

{- The sheet of the addresses of transactions -}

-- | An address of a transaction, as a row of the sheet of the addresses
-- of transactions
data TxAddressRow n = TxAddressRow
  { -- | The transaction, with its portfolio, as the columns of a
    -- transaction read it
    rowTx :: !(Placed TxInfo n),
    -- | What the transaction does with the address: from, to or change
    rowRole :: !Text,
    rowAddress :: !(TxAddress n)
  }

-- | The rows of a transaction in the sheet of the addresses: one for each
-- address it spends from, then for each it pays, then for each it sends
-- change to. Under each role, a contact comes first, then the largest
-- value ('txAddresses'). So the first row of a role is the address the
-- row of the transaction names. An address that several outputs pay has a
-- row for each output, one after the other, with what that output pays
-- ('eachOutput'), as the verbose view has a line for each. An input or an
-- output that has no address, such as a note in the chain, has no row.
txAddressRows :: Placed TxInfo n -> [TxAddressRow n]
txAddressRows placed =
  [ TxAddressRow placed role address
  | (role, addresses) <-
      [ ("from", spentAddresses found),
        ("to", concatMap (eachOutput info) (paidAddresses found)),
        ("change", concatMap (eachOutput info) (changeAddresses found))
      ],
    address <- addresses
  ]
  where
    info = placedValue placed
    found = txAddresses info

-- | Where the address of a row is in the wallet, when the wallet holds it
rowHeld :: TxAddressRow n -> Maybe HeldAddress
rowHeld = txAddressHeld . rowAddress

-- | The first four columns of a sheet of the addresses of transactions.
-- The first three say where the transaction is. Type is the type of the
-- account that holds the address, as in the sheet of the addresses. It
-- goes with the path of the row. It is empty for an address of another
-- wallet.
txAddressAccountColumns :: (HwNetwork n) => [Column (TxAddressRow n)]
txAddressAccountColumns = through (placeOfRow . rowTx) placeColumns <> [typeColumn (maybe [] (pure . pathKind . heldPath) . rowHeld)]

-- | The columns of the address of a row: what the transaction does with
-- it, its value there, the address in full, then its path, its chain,
-- its label and its tags, the wallet and the portfolio that hold it, and
-- the label and the tags of its contact.
--
-- The value comes before the address, as in the sheet of the coins. The
-- role and the value then stand side by side, and read as "from 50000".
--
-- The path, the chain and the label are those of an address the wallet
-- holds. They are empty for an address of another wallet. The last two
-- columns name the portfolio that holds the address. For most rows it is
-- the portfolio of the transaction, and they repeat the first columns.
-- For a payment between two portfolios it is the other one. The row of a
-- transaction leaves the path of such an address out, since nothing
-- there says whose path it is. Here the two columns say it.
--
-- The last two columns are those of an address of the address book, as
-- its own sheet names them ('contactNameColumns'). They say whom the
-- transaction paid, or who paid it, so that its user finds the payments
-- to or from a contact, or the contacts of a tag, without looking each
-- address up in the sheet of the address book. They are empty for an
-- address of the wallet, which the address book never names.
txAddressOwnColumns :: (HwNetwork n) => [Column (TxAddressRow n)]
txAddressOwnColumns =
  [ Column "Role" (TextCell . rowRole),
    Column "Value (sats)" (maybe EmptyCell satoshiCell . txAddressValue . rowAddress),
    Column "Address" (addressCell . txAddress . rowAddress),
    Column "Path" (maybe EmptyCell (pathCell . heldPath) . rowHeld),
    Column "Chain" (maybe EmptyCell (TextCell . chainWord . isIntPath . pathInAccount . heldPath) . rowHeld),
    Column "Address label" (maybe EmptyCell (textCell . heldLabel) . rowHeld),
    Column "Address tags" (tagsCell . txAddressShownTags . rowAddress),
    Column "Held by wallet" (maybe EmptyCell (TextCell . walletName . refWallet) . holder),
    Column "Held by portfolio" (maybe EmptyCell (TextCell . portfolioName . refPortfolio) . holder)
  ]
    <> throughMaybe (txAddressContact . rowAddress) contactNameColumns
  where
    -- The portfolio that holds the address: another one when the address
    -- says so, or else the portfolio of the transaction
    holder row = fromMaybe (placedPortfolio (rowTx row)) . heldIn <$> rowHeld row

-- | The columns of the addresses of the transactions of txs. Each row
-- starts as the row of its transaction does, so that the two are
-- matched: where it is, the txid in full and by its short id, the time,
-- the direction and the status. Then come the columns of the address
-- ('txAddressOwnColumns'), and the label of the transaction.
--
-- The row repeats the time, the direction and the status of its
-- transaction. A spreadsheet joins two sheets poorly, and its user
-- filters these rows by date, or leaves the dead transactions out,
-- without looking anything up.
txAddressRowColumns :: (HwNetwork n) => ZoneAt -> [Column (TxAddressRow n)]
txAddressRowColumns zoneAt =
  txAddressAccountColumns
    <> through rowTx txidColumns
    <> timeColumns zoneAt "Time" (txTime . placedValue . rowTx)
    <> through rowTx [directionColumn, statusColumn]
    <> txAddressOwnColumns
    <> through rowTx [txLabelColumn, txTagsColumn]

-- | The columns of the addresses of the pending transactions: those of
-- 'txAddressRowColumns' that apply, in the same order. The nosigHash
-- comes before the txid, as in the sheet of the pending transactions. A
-- pending transaction has no time on the chain, and when the wallet
-- started holding it comes last.
pendingAddressRowColumns :: (HwNetwork n) => ZoneAt -> [Column (TxAddressRow n)]
pendingAddressRowColumns zoneAt =
  txAddressAccountColumns
    <> through rowTx (nosigHashColumns <> txidColumns <> [directionColumn, statusColumn])
    <> txAddressOwnColumns
    <> through rowTx [txLabelColumn, txTagsColumn]
    <> timeColumns zoneAt "Created" (txTime . placedValue . rowTx)

{- The address book -}

-- | The columns of the contacts of the address book
-- ("Haskoin.Wallet.Contacts"): the network of each, its address, the
-- address in groups of four characters, its label and its tags, then
-- when it was added.
--
-- The sheet starts with the network, and has no Wallet, Portfolio or
-- Type column: a contact is of the whole database, and of no account.
--
-- The address comes twice, as on the screen. The first column holds it in
-- one piece, which is what a formula matches with the address columns of
-- the sheets of transactions. The second holds it in fours, for the eye.
--
-- The label and the tags are under Contact label and Contact tags
-- ('contactNameColumns').
contactColumns :: ZoneAt -> [Column (AnyNetwork, Contact)]
contactColumns zoneAt =
  [ Column "Network" (\(net, _) -> TextCell (cs net.name)),
    Column "Address" (TextCell . contactAddress . snd),
    Column "Address in fours" (TextCell . inFours . contactAddress . snd)
  ]
    <> through snd contactNameColumns
    <> timeColumns zoneAt "Created" (Just . contactCreated . snd)

-- | The columns of the label and the tags of a contact: Contact label and
-- Contact tags. The sheet of the address book has them, and so do the
-- sheets of transactions, for an address that is a contact. A heading
-- means one thing in every sheet, and Address label is the label of an
-- address of the wallet.
contactNameColumns :: [Column Contact]
contactNameColumns =
  [ Column "Contact label" (textCell . contactLabel),
    Column "Contact tags" (tagsCell . contactTags)
  ]

{- The spreadsheet of the wallet -}

-- | The two sheets of a listing of transactions: the transactions, a row
-- each, and their addresses, a row for each address of each
data TxSheets = TxSheets
  { transactionsSheet :: !Sheet,
    txAddressesSheet :: !Sheet
  }
  deriving (Eq, Show)

-- | The sheets of the listings of one portfolio that exportsheet writes:
-- its addresses, of both chains, the balances of those that hold coins,
-- its coins, locked or not, and its transactions with their addresses,
-- each over every network
data PortfolioSheets = PortfolioSheets
  { addressesSheet :: !Sheet,
    balancesSheet :: !Sheet,
    coinsSheet :: !Sheet,
    txsSheets :: !TxSheets
  }
  deriving (Eq, Show)

-- | The sheets of the spreadsheet of exportsheet, each with the name of
-- its tab, in the order of the help. They are the portfolios, then the
-- addresses, the balances, the coins and the transactions of each
-- portfolio given, then the pending transactions, and last the address
-- book, which is of no portfolio. Each of these seven tabs
-- is the sheet of its listing as --csv writes it, and the rows of the
-- portfolios follow each other ('stacked'). The tab of the addresses of
-- the transactions comes right after that of the transactions, and
-- likewise for the pending ones. The longest name has 29 characters.
-- Excel takes 31 at most.
--
-- One sheet holds all the portfolios, rather than a tab for each. It
-- sorts and sums across the wallet, since every row names its wallet and
-- its portfolio. Amounts of Bitcoin and of Bitcoin Cash then share a
-- column, and the network tells them apart.
walletSheets :: Sheet -> [PortfolioSheets] -> TxSheets -> Sheet -> [(Text, Sheet)]
walletSheets portfolios held pending contacts =
  [ ("Portfolios", portfolios),
    ("Addresses", ofEach addressesSheet),
    ("Balances", ofEach balancesSheet),
    ("Coins", ofEach coinsSheet),
    ("Transactions", ofEach (transactionsSheet . txsSheets)),
    ("Transaction addresses", ofEach (txAddressesSheet . txsSheets)),
    ("Pending transactions", transactionsSheet pending),
    ("Pending transaction addresses", txAddressesSheet pending),
    ("Address book", contacts)
  ]
  where
    ofEach part = stacked (part <$> held)

-- | Sheets of the same columns as one: the headings of the first, then
-- the rows of each, one sheet after the other. None makes a sheet of no
-- column.
stacked :: [Sheet] -> Sheet
stacked sheets =
  Sheet
    { sheetHeadings = concat (take 1 (sheetHeadings <$> sheets)),
      sheetRows = concatMap sheetRows sheets
    }

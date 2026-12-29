{-# LANGUAGE ExistentialQuantification #-}

-- | A listing of hw: portfolios, addresses, balances, coins, txs,
-- pendingtxs and contacts. On the screen, its rows come from the database
-- in chunks. Each chunk is read in a transaction of its own, and holds the
-- rows after the last row of the chunk before. A long listing starts to
-- show at once this way, and no transaction stays open while the user
-- reads. A chunk starts after a cursor: what orders the listing, taken
-- from the row before it.
-- A script reads a listing the same way with --after and --max, which
-- name the row to start after and how many rows to read. --reverse reads
-- the rows of each section in the reverse order, with a cursor that goes
-- the other way.
--
-- A listing over a portfolio comes in sections (the type t'Sections'): one
-- for each network, or for each account for the addresses. Each section is
-- a listing of its own (the type t'Listing'), with its own rows and its own
-- cursor, and they are read one after the other. Merging the sections into
-- one order was rejected: the rows of two networks have nothing to be
-- ordered by together, and a query over several accounts could not use the
-- index that makes a chunk fast. A section without rows shows nothing,
-- unless it has something to say of its own ('listingShownEmpty'). A
-- section that shows says where it is in a title above its rows, in a
-- listing narrowed to one section too: the command line never names the
-- portfolio, and names the network and the type of an account only when
-- the user gives both. A title that came and went with the number of
-- sections gave one command two layouts, by what the wallet holds.
-- --max counts the rows of all the sections together, and --after starts in
-- the section that holds the row it names, which the code that builds the
-- listing finds.
--
-- A listing of few rows, which reads all of them for any chunk anyway, is
-- read whole instead, in one chunk ('listingWhole'). Its table can then
-- size a column to its widest cell, which a listing in chunks cannot: a
-- later chunk would not line up with the first. portfolios and pendingtxs
-- are read so.
--
-- A listing only reads the database, and every reading of it passes
-- through 'readOnce', which takes no lock of the commands. So a listing
-- answers while another command holds the database, a sync for instance,
-- with what was last committed. A listing in chunks may then show rows
-- from before a command and rows from after it, as it did when a command
-- ran between two chunks.
module Haskoin.Wallet.Cli.Listing
  ( Paging (..),
    ListingOrder (..),
    everyRow,
    listedOrder,
    orderUnasked,
    configListingOrder,
    Listing (..),
    Sections (..),
    KeptTags (..),
    keptTagsWords,
    keptTagsText,
    ChunkAt (..),
    oneSection,
    chunkRows,
    readListing,
    streamListing,
    wholeListing,
    readOnce,
  )
where

import Control.Monad (join)
import Control.Monad.Except (ExceptT, runExceptT)
import Data.Containers.ListUtils (nubOrd)
import Data.List (intercalate, intersperse)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.Response (Response (..), joinListings)
import Haskoin.Wallet.Config (Config (..))
import Haskoin.Wallet.Database (DB, ListingOrder (..), runDBRead)
import Haskoin.Wallet.Database.Failure (Busy (..), catchDatabaseFailure)
import Haskoin.Wallet.Failure (Failure, failWith, failureSaying)
import Haskoin.Wallet.Tags (ShownTag (..), tagText)
import Numeric.Natural (Natural)

-- | What the command line asks of a listing: the rows after the one it
-- names, or the first ones, how many at most, or all of them, and in
-- which order. The row is named as the listing shows it: by its address,
-- its coin, its transaction id or its nosigHash.
--
-- --reverse turns the order of the rows around ('ListingOrder'), inside
-- each section. The sections keep their order: the networks of a
-- portfolio have no order that a reader would want turned, and the
-- default network stays first. --after and --max work on the listing as
-- it is shown, so with --reverse the rows after a row are those below it
-- in the reverse order.
--
-- The order is the one --reverse or --no-reverse asks for. Without
-- either, it depends on where the rows go ('orderUnasked'). On the
-- screen it is that of the key listing-reverse of the configuration
-- ('configListingOrder'). In JSON and in a CSV file it is the usual one,
-- whatever the key says: a script that pages through a listing must get
-- the same rows whoever runs it, as it gets satoshis whatever the unit.
data Paging after = Paging
  { pagingAfter :: !(Maybe after),
    pagingMax :: !(Maybe Natural),
    -- | The order the command line asks for, if it asks for one
    pagingOrder :: !(Maybe ListingOrder)
  }
  deriving (Eq, Show)

-- | Every row of a listing, in its usual order: what exportsheet and
-- exportjournal read
everyRow :: Paging after
everyRow = Paging Nothing Nothing Nothing

-- | The order of a listing: the one its options ask for, or the usual
-- one. What runs a command decides the order of a listing that asks for
-- none before it builds the listing ('orderUnasked').
listedOrder :: Paging after -> ListingOrder
listedOrder paging = fromMaybe UsualOrder (pagingOrder paging)

-- | The options of a listing, with the order given when they ask for
-- none
orderUnasked :: ListingOrder -> Paging after -> Paging after
orderUnasked unasked paging = paging {pagingOrder = Just (fromMaybe unasked (pagingOrder paging))}

-- | The order the configuration gives a listing on the screen: the
-- reverse one when the key listing-reverse is on
configListingOrder :: Config -> ListingOrder
configListingOrder cfg = if configListingReverse cfg then ReverseOrder else UsualOrder

-- | The tags a listing keeps the rows of, as its first line on the
-- screen names them ('Haskoin.Wallet.Cli.PrettyPrinter.Listing.keptTagsDoc'),
-- each with its colour, and whether it keeps the rows without a tag. A
-- listing asked for neither has none of these, and no such line.
--
-- The line is for the reader of the screen, who may scroll far from the
-- command line and must still know that rows are left out. --json and
-- --csv have no such line: a script wrote the options itself.
data KeptTags = KeptTags
  { -- | What the listing lists, as the line starts: \"Addresses\",
    -- \"Coins\", \"Transactions\"
    keptNoun :: !String,
    -- | The tags of the rows themselves the listing keeps: those of the
    -- addresses for addresses and balances, those of the transactions
    -- for txs and pendingtxs
    keptRowTags :: ![ShownTag],
    -- | The tags of the addresses of the rows the listing keeps: those of
    -- the address of a coin, and of the addresses of a transaction
    keptAtAddressTags :: ![ShownTag],
    -- | The rows without a tag the listing keeps (--untagged), in the
    -- words that follow what it lists, as in "without a tag", or Nothing
    -- for a listing not asked for them. The words differ with what has
    -- the tags: a coin has those of its address, and a transaction
    -- counts those of its contacts.
    keptWithoutTag :: !(Maybe String)
  }
  deriving (Eq, Show)

-- | What the rows a listing keeps have in common, in the words that
-- follow what it lists: "tagged kyc or cold", "tagged rent, or at
-- addresses tagged kyc", "without a tag", or after the tags it keeps too,
-- "tagged kyc, or without a tag". The word between the tags is "or": a
-- row needs one of them, not all. A comma ends each part that another
-- follows.
--
-- The functions given write a plain word and a tag. The screen writes a
-- tag in its colour ('Haskoin.Wallet.Cli.PrettyPrinter.Listing.keptTagsDoc'),
-- and a file writes it plain ('keptTagsText'). Both then say the same of
-- one filter, since the words are put together here alone.
keptTagsWords :: (Semigroup word) => (String -> word) -> (ShownTag -> word) -> KeptTags -> [word]
keptTagsWords plain tagWord kept = intercalate [plain "or"] (commaBetween parts)
  where
    own = [plain "tagged" : orTags (keptRowTags kept) | not (null (keptRowTags kept))]
    atAddresses = [map plain ["at", "addresses", "tagged"] <> orTags (keptAtAddressTags kept) | not (null (keptAtAddressTags kept))]
    untagged = [plain <$> words said | Just said <- [keptWithoutTag kept]]
    parts = own <> atAddresses <> untagged
    commaBetween several = case reverse several of
      [] -> []
      lastPart : before -> reverse (lastPart : map withComma before)
    withComma part = case reverse part of
      [] -> []
      lastWord : before -> reverse ((lastWord <> plain ",") : before)
    -- A tag asked for twice is named once
    orTags tags = intersperse (plain "or") (tagWord <$> nubOrd tags)

-- | What the rows a listing keeps have in common, as plain text, for a
-- file that says what it holds: a statement of report or a journal
-- narrowed down by tags ("Haskoin.Wallet.Export.TxSelection")
keptTagsText :: KeptTags -> Text
keptTagsText = Text.unwords . keptTagsWords cs (tagText . shownTag)

-- | A section of a listing, with rows and a cursor of its own kind, which
-- the code that reads it does not see
data Listing
  = forall cursor row.
  Listing
  { -- | Where to start: after the row --after names, or at the first row
    listingStart :: Maybe cursor,
    -- | The rows after the cursor, or the first ones, up to the count, or
    -- all of them, in one query
    listingRows :: Maybe cursor -> Maybe Natural -> ExceptT Failure (DB IO) [row],
    -- | The cursor of a row, after which the next chunk starts, or why
    -- the row has none
    listingCursor :: row -> Either String cursor,
    -- | The rows as the answer of the command: every row for --json, a
    -- chunk of them for the screen. No row gives an answer that lists
    -- nothing, without a group for the section.
    listingAnswer :: [row] -> Response,
    -- | Whether the screen reads every row in one chunk, as the first one
    listingWhole :: Bool,
    -- | Whether the section shows on the screen without a row. Its answer
    -- for no row then has a group, which says something of the section:
    -- balances, coins and txs say so that a network never synced, where a
    -- section left out would say that the portfolio holds nothing there.
    listingShownEmpty :: Bool
  }

-- | A listing, as the sections it is read in, in their order
data Sections = Sections
  { -- | How many rows at most, over all the sections, or all of them
    sectionsMax :: Maybe Natural,
    -- | The sections, the first of which starts after the row --after
    -- names, if any. There is at least one.
    sectionsListings :: [Listing]
  }

-- | A listing of one section: the rows at most, and the section
oneSection :: Maybe Natural -> Listing -> Sections
oneSection most listing = Sections most [listing]

-- | Where a chunk is in the listing the screen reads, which tells what
-- comes above its rows
data ChunkAt = ChunkAt
  { -- | Whether it is the first chunk the listing shows: nothing is above
    -- it. The chunk of a listing without rows is its first.
    chunkFirst :: !Bool,
    -- | Whether it is the first chunk of its section, which starts with
    -- the title and the header of the section
    chunkStartsSection :: !Bool,
    -- | Whether the listing reads several sections. The lines above the
    -- rows of its first section are then not above every row, and the
    -- pager must not keep them on the screen.
    chunkAmongSeveral :: !Bool
  }
  deriving (Eq, Show)

-- | How many rows a chunk of the screen holds: more than a screen shows,
-- few enough to read in an instant
chunkRows :: Natural
chunkRows = 100

-- | Read the listing whole, in one transaction, as the answer --json
-- writes: every row --max allows, after the row --after names
readListing :: Config -> ExceptT Failure (DB IO) Sections -> IO Response
readListing cfg build = either ResponseError id <$> readOnce cfg (wholeListing build)

-- | Every row --max allows, after the row --after names, as the answer of
-- the command, read in the transaction the caller runs: exportsheet reads
-- its listings in one, so that they agree with each other. The answers of
-- the sections are joined into one, in their order.
wholeListing :: ExceptT Failure (DB IO) Sections -> ExceptT Failure (DB IO) Response
wholeListing build = do
  Sections most listings <- build
  answers <- sectionAnswers most listings
  case answers of
    [] -> failWith "The listing has no section"
    first : others -> return (foldl joinListings first others)
  where
    sectionAnswers _ [] = return []
    sectionAnswers left (Listing start rows _ answer _ _ : others)
      -- The first section answers even when --max is 0, so that the
      -- listing has an answer
      | left == Just 0 = (: []) . answer <$> rows start left
      | otherwise = do
          found <- rows start left
          let left' = subtract (fromIntegral (length found)) <$> left
          if left' == Just 0
            then return [answer found]
            else (answer found :) <$> sectionAnswers left' others

-- | What reading a section came to: the reader is gone or --max rows were
-- read, so the listing ends, or the section ran out of rows, and the next
-- one starts. The second says whether the listing has still shown nothing,
-- and how many rows --max leaves.
data SectionEnd = ListingEnds | SectionRanOut !Bool !(Maybe Natural)

-- | Read the listing section by section and chunk by chunk, each chunk in
-- a transaction of its own, and pass each one to the action as an answer,
-- with where it is in the listing. The reading stops when the rows of the
-- last section run out, when --max rows were read, or when the action
-- answers False, as it does once the pager is closed. A chunk without
-- rows is not passed on, so a section without rows shows nothing. The
-- one exception is a section that shows without a row
-- ('listingShownEmpty'): its answer for no row is passed on, as the one
-- chunk of the section. When nothing was passed on, the action is passed
-- one answer without rows, as the first chunk: an empty listing says so.
-- A section read whole is passed on as one chunk, however many rows it
-- has.
streamListing :: Config -> ExceptT Failure (DB IO) Sections -> (ChunkAt -> Response -> IO Bool) -> IO (Either Failure ())
streamListing cfg build onChunk = do
  built <- readOnce cfg build
  case built of
    Left err -> return (Left err)
    Right (Sections most listings) -> do
      let several = length listings > 1
      ended <- through several True most listings
      case (ended, listings) of
        (Left err, _) -> return (Left err)
        -- No section had a row: the listing says so once
        (Right True, Listing _ _ _ answer _ _ : _) -> Right () <$ onChunk (ChunkAt True True several) (answer [])
        _ -> return (Right ())
  where
    -- Read the sections left. Answers whether the listing has still
    -- shown nothing.
    through :: Bool -> Bool -> Maybe Natural -> [Listing] -> IO (Either Failure Bool)
    through _ nothingYet _ [] = return (Right nothingYet)
    through several nothingYet left (listing : others) = do
      ended <- section several nothingYet left listing
      case ended of
        Left err -> return (Left err)
        Right ListingEnds -> return (Right False)
        Right (SectionRanOut nothingYet' left') -> through several nothingYet' left' others
    section :: Bool -> Bool -> Maybe Natural -> Listing -> IO (Either Failure SectionEnd)
    section several nothingYet left (Listing start rows _ answer True shownEmpty) = do
      whole <- readOnce cfg (rows start left)
      case whole of
        Left err -> return (Left err)
        Right [] -> withoutRows shownEmpty several nothingYet left (answer [])
        Right found -> do
          continue <- onChunk (ChunkAt nothingYet True several) (answer found)
          let left' = subtract (fromIntegral (length found)) <$> left
          return . Right $ if not continue || left' == Just 0 then ListingEnds else SectionRanOut False left'
    section several nothingYet left (Listing start rows cursorOf answer False shownEmpty) =
      let chunk startsSection nothing cursor remaining = do
            let count = maybe chunkRows (min chunkRows) remaining
            got <- readOnce cfg (rows cursor (Just count))
            case got of
              Left err -> return (Left err)
              -- Only a section with no row at all shows without one
              Right [] -> withoutRows (shownEmpty && startsSection) several nothing remaining (answer [])
              Right (found : more) -> do
                continue <- onChunk (ChunkAt nothing startsSection several) (answer (found : more))
                let taken = fromIntegral (length (found : more))
                    remaining' = subtract taken <$> remaining
                if not continue || remaining' == Just 0
                  then return (Right ListingEnds)
                  else
                    if taken < count
                      then return (Right (SectionRanOut False remaining'))
                      else case cursorOf (NonEmpty.last (found NonEmpty.:| more)) of
                        Left err -> return (Left (failureSaying err))
                        Right next -> chunk False False (Just next) remaining'
       in chunk True nothingYet start left
    -- A section ran out of rows before its first one. One that shows
    -- without a row passes its answer on, as its one chunk.
    withoutRows :: Bool -> Bool -> Bool -> Maybe Natural -> Response -> IO (Either Failure SectionEnd)
    withoutRows False _ nothingYet left _ = return (Right (SectionRanOut nothingYet left))
    withoutRows True several nothingYet left empty = do
      continue <- onChunk (ChunkAt nothingYet True several) empty
      return . Right $ if continue then SectionRanOut False left else ListingEnds

-- | Run a reading of the database in one transaction that changes
-- nothing and takes no lock ('runDBRead'): its answer, its failure, or
-- what hw says of a failure of SQLite. It does not wait for a command
-- that holds the database, and reads what was last committed. Every
-- command that only reads the database reads through it
-- ('Haskoin.Wallet.Cli.Command.onlyReads').
readOnce :: Config -> ExceptT Failure (DB IO) a -> IO (Either Failure a)
readOnce cfg action = join <$> catchDatabaseFailure BusyToRead cfg (runDBRead cfg (runExceptT action))

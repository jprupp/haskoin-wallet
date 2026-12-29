{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | Helpers shared by the test modules. The QuickCheck generators are in
-- "Haskoin.Wallet.Arbitrary".
module Haskoin.Wallet.TestUtils where

import Conduit (runConduit, sinkList, (.|))
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Exception (bracket, finally)
import Control.Monad (forM, unless, void)
import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.Reader (local)
import Control.Monad.Trans (lift, liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Bytewise.Json (FromJSON (..), eitherDecodeFileStrict, encode, object, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Bytewise.Json as Json
import qualified Data.Bytewise.Json.KeyMap as KeyMap
import Data.Default (def)
import Data.Either (fromRight)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (find, genericTake, isSuffixOf, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (LocalTime (..), TimeOfDay (..), TimeZone (..), UTCTime (UTCTime), ZonedTime, fromGregorian, utcToZonedTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Type.Equality ((:~:) (..))
import Data.Word (Word32, Word64, Word8)
import qualified Database.Persist as P
import Database.Persist.Sql (Migration, PersistValue, Single (..), rawQuery, rawSql, runMigrationQuiet, toSqlKey)
import Database.Persist.SqlBackend (emptySqlBackendHooks, setConnHooks)
import Database.Persist.SqlBackend.Internal (SqlBackendHooks (..))
import Database.Persist.Sqlite (runSqlite)
import qualified Database.Sqlite as Sqlite
import Haskoin
import Haskoin.Crypto.Keys.Slip39 (EncryptedMasterSecret (..))
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Cli.Parser (Command, namedInPortfolio, program)
import Haskoin.Wallet.Cli.Parser.Refusal (refusalSentence)
import Haskoin.Wallet.Cli.Parser.Run (Parsed (..), parseArguments, refusalOfArguments)
import Haskoin.Wallet.Cli.Response (AccountCounts (..), BackupFiles (..), Group (..), GroupOf (..), Prepared (..), Response (..))
import Haskoin.Wallet.Cli.Style (Output (..), Style, putDoc, renderPlain, renderWithin)
import Haskoin.Wallet.Config (Config (..), InPortfolio, NetworkHost (..), Server (..), configOfText)
import Haskoin.Wallet.Contacts (Contact (..))
import Haskoin.Wallet.Database (DB, DBAccount (..), DBAccountId, DBPendingTx (..), DBSyncedBlock, DBVersion (..), DBWallet (..), DBWalletId, EntityField (DBSyncedBlockStale), Key (DBSyncedBlockKey), Pool (..), hashBytes, migrateAll, poolNetworkName, runDBWith)
import Haskoin.Wallet.Database.Account (AccountKeys (..), NetworkView (..), PortfolioView (..), createPortfolio, nextPortfolioIndex, poolAccountOf, seedWallet)
import Haskoin.Wallet.Database.Address (AddressBalance (..), AddressView (..))
import Haskoin.Wallet.Database.BestBlock (LastSync (..), Staleness (..), SyncedBlock (..), updateBest, updateSyncedBlock)
import Haskoin.Wallet.Database.Coin (JsonCoin (..), LeftCoin)
import Haskoin.Wallet.Database.CommandLock (LockWait (..), holdingCommandLock, lockFileOf)
import Haskoin.Wallet.Database.Portfolio (AccountRef (..), Place (..), Placed (..), Portfolio (..), PortfolioRef (..), PortfolioShown (..), WalletShown (..), getWallets, insertWallet, placedAt, portfolioAt, portfolioPool, walletIndex)
import Haskoin.Wallet.Database.TxInfo (ChainStatus (..), HeldElsewhere (..), MyInputs (..), MyOutputs (..), PendingStatus (..), TxInfo (..), TxStatus (..), TxSummary (..), TxTags (..), TxType (..), noTxTags, pendingSigned, summaryFeeRate)
import Haskoin.Wallet.Export.Sheet (Cell (..), Sheet (..))
import Haskoin.Wallet.Failure (Failure, ServerReason (..), failWith, failureSaying, failureText)
import Haskoin.Wallet.Keys (AccountKind (..), ForeignKind (..), MnemonicPass (..), PoolPath (..), PublicSeed (..), SeedSecret (..), foreignAddress, keyAddress, kindNamed, legacyPath, pathStep, seedOf, signingKey)
import Haskoin.Wallet.Keys.Entropy (Sources (..), systemEntropy)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, NetworkRecord, On (..), networkNamed, portfolioNetworks, sameNetwork)
import Haskoin.Wallet.Report.Statement (SyncedTo (..))
import Haskoin.Wallet.ShortId (ShortId, readShortId)
import Haskoin.Wallet.Store
import Haskoin.Wallet.Sync (ScanReport (..), SyncRes (..), Watcher (Watcher))
import Haskoin.Wallet.Sync.Status (Status, Step, Subject (..), Tell, noStatus)
import Haskoin.Wallet.Tags (Tag, readTag)
import Haskoin.Wallet.Tx.SignData (TxSignData (..), noLabel, nosigHash)
import Haskoin.Wallet.Tx.Signing (signWalletTx)
import Haskoin.Wallet.Tx.Size (paidRateText)
import Numeric (readHex)
import Numeric.Natural (Natural)
import Prettyprinter (Doc)
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.INotify (EventVariety (Open), addWatch, withINotify)
import qualified System.IO as IO
import System.Timeout (timeout)
import Test.Hspec
import UnliftIO.Async (race, wait, withAsync)
import UnliftIO.Temporary (withSystemTempDirectory)

{- Either -}

forceRight :: Either a b -> b
forceRight = fromRight (error "fromRight")

-- | The Right value, or a test failure showing the error
expectRight :: (HasCallStack) => Either String a -> IO a
expectRight = either (\err -> expectationFailure err >> fail err) return

{- Databases -}

-- A test runs its database actions on a new in-memory database, which is
-- gone when the test ends. The wallet's tables are created unless the test
-- creates its own, as the migration tests do from old schemas.

-- | Run an action on a new in-memory database, without any table
inMemory :: DB IO a -> IO a
inMemory = runSqlite ":memory:"

-- | Run an action on a new in-memory database with the wallet's tables
inDatabase :: DB IO a -> IO a
inDatabase action = inMemory $ createTables migrateAll >> action

-- | Like 'inDatabase', and the action must succeed: an error fails the test
-- with its message
inDatabaseE :: ExceptT Failure (DB IO) a -> IO ()
inDatabaseE action = inDatabase $ do
  result <- runExceptT action
  liftIO $ void $ expectRight (first failureText result)

-- | Run an action on a database file, created if missing
inDatabaseFile :: FilePath -> DB IO a -> IO a
inDatabaseFile path = runSqlite (cs path)

-- | A database action with the number of statements it runs, each run
-- of a statement counted once. A read that asks the database about each
-- of its rows shows as a number that grows with the rows.
countingStatements :: DB IO a -> DB IO (a, Int)
countingStatements action = do
  counter <- liftIO (newIORef 0)
  let counted = emptySqlBackendHooks {hookGetStatement = \_ _ statement -> statement <$ modifyIORef counter (+ 1)}
  result <- local (setConnHooks counted) action
  (,) result <$> liftIO (readIORef counter)

-- | A database file with the tables of hw, prepared by the action, which
-- must succeed
preparedDatabase :: FilePath -> ExceptT Failure (DB IO) a -> IO ()
preparedDatabase database prepare =
  inDatabaseFile database $ do
    createTables migrateAll
    _ <- liftIO . expectRight . first failureText =<< runExceptT prepare
    return ()

-- | A wallet in a data directory, prepared by the action, and the
-- configuration that points hw at that directory, for the tests of the
-- commands. The database is portfolios.sqlite in the directory, as in
-- ~/.hw, and the copies hw makes go next to it.
walletInDirectory :: FilePath -> ExceptT Failure (DB IO) a -> IO Config
walletInDirectory dir prepare = do
  preparedDatabase (dir </> "portfolios.sqlite") prepare
  return (configIn dir)

-- | A wallet in a data directory, as 'walletInDirectory' makes it, whose
-- database gives its format version, 5, as the database hw creates
-- does. restoredatabase reads the version of the database it replaces,
-- so its tests need it.
versionedWalletIn :: FilePath -> ExceptT Failure (DB IO) a -> IO Config
versionedWalletIn dir prepare = walletInDirectory dir (lift (P.insert_ (DBVersion 5)) >> prepare)

-- | The wallets of the database, each by its index and its fingerprint
walletsHeld :: ExceptT Failure (DB IO) [(Natural, Text)]
walletsHeld = map (\(_, wallet) -> (walletIndex wallet, dBWalletFingerprint wallet)) <$> lift getWallets

-- | The configuration of an hw whose data directory is the one given,
-- with btc and bch shown, as the setup checks them first, without a
-- server ('newConfig')
configIn :: FilePath -> Config
configIn dir = newConfig {configDataDirectory = dir}

-- | The configuration a setup gives where the user kept btc and bch and
-- named no server: the two networks shown, offline, the six others
-- hidden, and the defaults of hw for everything else. The defaults alone
-- ('def') show no network, as an empty file does.
newConfig :: Config
newConfig = def {configHosts = [(net, if net `elem` [AnyNetwork btc, AnyNetwork bch] then OfflineNetwork else HiddenNetwork) | net <- portfolioNetworks]}

-- | The configuration with every network of a portfolio shown, where a
-- new configuration shows btc and bch alone: for the tests that work on
-- a test network. A test of the hidden networks sets the networks it
-- shows itself ('showingNetworks').
showingEveryNetwork :: Config -> Config
showingEveryNetwork = showingNetworks portfolioNetworks

-- | The configuration with these networks shown alone, and the others
-- hidden. A network shown keeps its server, and a hidden one is shown
-- offline.
showingNetworks :: [AnyNetwork] -> Config -> Config
showingNetworks shown cfg = cfg {configHosts = [(net, shownAs net host) | (net, host) <- configHosts cfg]}
  where
    shownAs net host
      | net `notElem` shown = HiddenNetwork
      | host == HiddenNetwork = OfflineNetwork
      | otherwise = host

-- | What deleteportfolio or deletewallet says it deleted. The backup hw
-- made first is left out: its name carries the time it was made.
deletedOf :: Response -> Either String Text
deletedOf (ResponseDeleted text _) = Right text
deletedOf other = Left (show other)

-- | The two files of the backup hw made before a command lost what the
-- database held, the copy of the database first: none when hw made none
backupMadeBy :: Response -> Either String (Maybe (FilePath, FilePath))
backupMadeBy response = case response of
  ResponseDeleted _ backupM -> Right (files <$> backupM)
  ResponseRestored _ _ backupM _ -> Right (files <$> backupM)
  other -> Left (show other)
  where
    files backup = (backupDatabase backup, backupLabels backup)

-- | Create the tables of a schema: the wallet's ('migrateAll') or an old one
createTables :: Migration -> DB IO ()
createTables = void . runMigrationQuiet

-- | The configuration a file with this text alone gives, as hw reads
-- it: every key the text leaves out keeps its default. The text is
-- written as the file writes it, so that a test of a default names its
-- key.
configWith :: Text -> Config
configWith text = either (error . ("configWith: " <>)) fst (configOfText text)

-- | The default configuration, with the store of every network at the one
-- address given, which shows every network: for a server of the tests
-- that answers every request the same way, whatever the network
storesAt :: Text -> Config
storesAt address = def {configHosts = [(net, ServedBy (ServerAt address)) | net <- portfolioNetworks]}

-- | The creation time of the rows the tests write
fixtureTime :: UTCTime
fixtureTime = UTCTime (fromGregorian 2023 11 1) 0

-- | The time the test stores give their transactions, 1700000000 seconds
-- after 1970: 14 Nov 2023 22:13:20 UTC
seenTime :: UTCTime
seenTime = UTCTime (fromGregorian 2023 11 14) (22 * 3600 + 13 * 60 + 20)

-- | Noon in UTC on a day, given as its year, its month and its day: 13:00
-- on a clock of Central Europe in winter
noonOf :: Integer -> Int -> Int -> UTCTime
noonOf year month day = UTCTime (fromGregorian year month day) (12 * 3600)

-- | The zone of a clock of Central Europe in winter, an hour ahead of UTC
cet :: TimeZone
cet = TimeZone 60 False "CET"

-- | 'seenTime' on a clock of Central Europe, an hour ahead of UTC in
-- November: 14 Nov 2023 23:13:20 CET
seenTimeInCet :: ZonedTime
seenTimeInCet = utcToZonedTime cet seenTime

-- | What a clock of Central Europe reads at 'seenTime': 22:13:20 UTC + 1
-- hour = 23:13:20
seenLocalInCet :: LocalTime
seenLocalInCet = LocalTime (fromGregorian 2023 11 14) (TimeOfDay 23 13 20)

-- | The three cells a sheet gives 'seenTime' on that clock: the time in
-- UTC, as the clock reads it, and how far the clock is from UTC
seenTimeCells :: [Cell]
seenTimeCells = [TimeCell seenTime, LocalTimeCell seenLocalInCet, TextCell "UTC+01:00"]

-- | The texts a PDF file of hw shows, in the order it draws them: what
-- a test of a report reads.
--
-- hw writes the content of a page plain, a line for each text. The line
-- names its font, F1 or F2, and gives the text as the numbers of its
-- glyphs in that font, four hexadecimal digits each. The file also has
-- a table for each font, named after it, with the character of each
-- glyph. The texts are read back through those tables, as a PDF reader
-- reads them to search or to copy.
pdfTexts :: BS.ByteString -> [Text]
pdfTexts file =
  [ Text.pack [Map.findWithDefault '?' (font, glyph) characters | glyph <- numbers glyphs]
  | line <- fileLines,
    " Tj ET" `BS.isSuffixOf` line,
    "BT /F" `BS.isPrefixOf` line,
    let font = BS.take 3 (BS.drop 3 line)
        glyphs = BS.takeWhile (/= 0x3E) (BS.drop 1 (snd (BS.breakSubstring "<" line)))
  ]
  where
    fileLines = C8.lines file
    -- The numbers of a run of hexadecimal digits, four digits each
    numbers :: BS.ByteString -> [Int]
    numbers digits = case readHex (C8.unpack (BS.take 4 digits)) of
      [(number, "")] | BS.length digits >= 4 -> number : numbers (BS.drop 4 digits)
      _ -> []
    -- The character of each glyph of each font: the lines of the blocks
    -- of the tables, each a glyph and a character between angle brackets,
    -- under the name of the table of their font
    characters :: Map.Map (BS.ByteString, Int) Char
    characters = Map.fromList (tableLines "" False fileLines)
    tableLines _ _ [] = []
    tableLines font inBlock (line : rest)
      | "/CMapName /F" `BS.isPrefixOf` line = tableLines (BS.take 3 (BS.drop 10 line)) False rest
      | " beginbfchar" `BS.isSuffixOf` line = tableLines font True rest
      | line == "endbfchar" = tableLines font False rest
      | inBlock, [glyph, char] <- numbers (BS.filter (`BS.elem` "0123456789ABCDEF") line) = ((font, glyph), toEnum char) : tableLines font True rest
      | otherwise = tableLines font inBlock rest

-- | The cells of each row of a sheet under the headings given, in the
-- order given: what a test of a wide sheet looks at. A heading the sheet
-- does not have fails the test.
cellsUnder :: [Text] -> Sheet -> [[Cell]]
cellsUnder headings sheet = [[row !! column heading | heading <- headings] | row <- sheetRows sheet]
  where
    column heading = case lookup heading (zip (sheetHeadings sheet) [0 ..]) of
      Just index -> index
      Nothing -> error ("The sheet has no column " <> show heading)

-- | The lines of a document of hw, without its colours
renderedLines :: Doc Style -> [String]
renderedLines = lines . renderPlain

-- | The lines of a document of hw, without its colours, as hw lays it
-- out on a terminal of the columns given
linesOnScreen :: Int -> Doc Style -> [String]
linesOnScreen columns = lines . renderWithin (Just columns)

-- | The lines of a document of hw, without its colours, as hw lays it
-- out off a terminal, in a file or a pipe
linesInFile :: Doc Style -> [String]
linesInFile = lines . renderWithin Nothing

-- | What hw prints for a document on a terminal, with the codes of its
-- styles, laid out as for a file
styledOutput :: Doc Style -> IO String
styledOutput doc =
  inScratchDirectory $ \dir -> do
    let file = dir </> "styled.txt"
    IO.withFile file IO.WriteMode $ \h -> putDoc h Styled doc
    IO.readFile' file

-- | Run a test in a fresh directory under the temporary directory, removed
-- afterwards, for the tests that need database files. The directory has
-- a name of its own each time. With one fixed name, two runs of the tests
-- at once would empty the directory of each other, and haskell-dev runs
-- the tests as several processes.
inScratchDirectory :: (FilePath -> IO a) -> IO a
inScratchDirectory = withSystemTempDirectory "hw-database-test"

{- A database that another command holds -}

-- | Run a test while another hw command holds a database file, as a
-- command that may change the wallet does: it has the lock of the
-- commands, and is a writer that ran the writes given and has not
-- committed them. The writer commits once the test is done, so what
-- follows reads its writes. A holder that fails, fails the test.
whileHeld :: FilePath -> DB IO () -> IO a -> IO a
whileHeld database writes = whileHolding $ \hold ->
  lockedOrFail database (runDBWith 100 database (writes >> liftIO hold))

-- | Run a test while a program that is not hw holds a database file: a
-- writer that takes its lock through SQLite itself, and writes nothing.
-- It does not take the lock of the commands, which only hw knows. It
-- leaves the journal mode of the file as it is, where a connection of
-- persistent would first turn a file that keeps a rollback journal to
-- WAL mode.
whileHeldInItsJournalMode :: FilePath -> IO a -> IO a
whileHeldInItsJournalMode database = whileHolding $ \hold ->
  bracket (Sqlite.open (cs database)) Sqlite.close $ \connection -> do
    let run sql = bracket (Sqlite.prepare connection sql) Sqlite.finalize Sqlite.step
    _ <- run "BEGIN IMMEDIATE"
    hold
    void (run "ROLLBACK")

-- | Run a test while another hw command holds the lock of the commands
-- of a database file, and nothing of SQLite: a command between two of
-- its transactions, where the lock of SQLite keeps nobody out. The
-- holder lets go once the test is done. The file is the real one, not a
-- link to it.
whileLockHeld :: FilePath -> IO a -> IO a
whileLockHeld database = whileHolding (lockedOrFail database)

-- | Run a test as 'whileLockHeld' does, and give it a wait: until a hw
-- asks for the lock. That hw has read its configuration, and tries the
-- lock until the test is done. It asks by opening the lock file, which
-- the kernel reports (inotify): a hw shows nothing of the files it has
-- open to other programs. A wait of five minutes fails the test.
whileLockHeldFrom :: FilePath -> (IO () -> IO a) -> IO a
whileLockHeldFrom database test =
  whileLockHeld database . withINotify $ \inotify -> do
    asked <- newEmptyMVar
    _ <- addWatch inotify [Open] (cs (lockFileOf database)) (const (void (tryPutMVar asked ())))
    test $ unlessHung (readMVar asked) >>= maybe (fail "No hw asked for the lock within five minutes") return

-- | Whether the lock of the commands of a database file is free now:
-- whether a command that may change the wallet would start at once. The
-- lock is taken for no longer than it takes to answer.
lockFree :: FilePath -> IO Bool
lockFree database = either (const False) (const True) <$> holdingCommandLock TryOnce database (return ())

-- | Run an action under the lock of the commands of a database file,
-- taken at once, or fail the test: its holder is the only one there
lockedOrFail :: FilePath -> IO () -> IO ()
lockedOrFail database action =
  holdingCommandLock TryOnce database action >>= either (fail . ("The lock of the commands was not taken: " <>) . show) return

-- | Run an action that ends by itself, unless it hangs: nothing when it
-- did not end within five minutes. The limit only keeps a hang from
-- holding up the suite, and no test may come near it, however busy the
-- computer is.
unlessHung :: IO a -> IO (Maybe a)
unlessHung = timeout 300000000

-- | Run a test while a holder runs beside it. The holder is given the
-- action that keeps it where it is until the test is done, and must run
-- it once it holds what it holds: the test starts then.
whileHolding :: (IO () -> IO ()) -> IO a -> IO a
whileHolding holder test = do
  held <- newEmptyMVar
  release <- newEmptyMVar
  withAsync (holder (putMVar held () >> takeMVar release)) $ \holding -> do
    started <- race (wait holding) (takeMVar held)
    case started of
      Left () -> fail "The holder ended before it held anything"
      Right () -> do
        result <- test `finally` putMVar release ()
        result <$ wait holding

{- Checks inside a database action -}

-- | The result of a database action must be the expected value
dbShouldBe :: (HasCallStack, Eq a, Show a) => DB IO a -> a -> DB IO ()
dbShouldBe action expected = do
  actual <- action
  liftIO $ actual `shouldBe` expected

-- | The result of a database action must satisfy the condition
dbShouldSatisfy :: (HasCallStack, Show a) => DB IO a -> (a -> Bool) -> DB IO ()
dbShouldSatisfy action condition = do
  actual <- action
  liftIO $ actual `shouldSatisfy` condition

-- | The result of a database action that can fail must be the expected value
dbShouldBeE :: (HasCallStack, Eq a, Show a) => ExceptT Failure (DB IO) a -> a -> ExceptT Failure (DB IO) ()
dbShouldBeE action expected = do
  actual <- action
  liftIO $ actual `shouldBe` expected

-- | The database action must fail with the given message
dbShouldFailWith :: (HasCallStack, Eq a, Show a) => String -> ExceptT Failure (DB IO) a -> DB IO ()
dbShouldFailWith message action = do
  result <- runExceptT action
  liftIO $ first failureText result `shouldBe` Left message

{- Raw views of a database -}

-- | The rows of a query, as raw values, in a fixed order
queryRows :: Text -> DB IO [[PersistValue]]
queryRows query = sort <$> runConduit (rawQuery query [] .| sinkList)

-- | All the rows of a table
tableRows :: Text -> DB IO [[PersistValue]]
tableRows table = queryRows $ "select * from " <> table

-- | All the rows of several tables
tablesRows :: [Text] -> DB IO [[[PersistValue]]]
tablesRows = mapM tableRows

-- | What the version table holds, each value with its SQLite storage class
storedVersions :: DB IO [(PersistValue, Text)]
storedVersions = do
  rows <- rawSql "select version, typeof(version) from d_b_version" []
  return [(value, storageClass) | (Single value, Single storageClass) <- rows]

-- | What the command line reads from the words typed after hw: the
-- command, with its options, or why the words are refused, as hw prints
-- it after "Error: "
parsedLine :: [String] -> Either String Command
parsedLine typed = case parseArguments program typed of
  Parsed (command, _) -> Right command
  Unparsed said -> Left (refusalSentence (refusalOfArguments program typed said))
  Completion _ -> Left "A request of the shell"
  HelpAsked -> Left "A request for help"

-- | The portfolio that the words typed after hw name for the command to
-- work in, with --in-wallet and --in-portfolio: none without them. A line
-- that hw refuses gives the refusal, as 'parsedLine' does.
namedOnLine :: [String] -> Either String (Maybe InPortfolio)
namedOnLine typed = case parseArguments program typed of
  Parsed (_, globals) -> Right (namedInPortfolio globals)
  _ -> Nothing <$ parsedLine typed

-- | Portfolio 0 of a seed, whole, as newportfolio creates it, with the
-- wallet of the seed: both are created when the database does not have
-- them, so a test asks for the portfolio wherever it needs it
portfolioOf :: MnemonicPass -> ExceptT Failure (DB IO) Portfolio
portfolioOf mnem = do
  let seed = forceRight $ seedOf mnem
  held <- walletOfSeed seed
  found <- lift $ portfolioAt (fst held) 0
  case found of
    Just (key, row) -> return (Portfolio key row (fst held) (snd held))
    Nothing -> createPortfolio seed held 0

-- | The next portfolio of a seed, whole, at the lowest free index of its
-- wallet, as newportfolio --existing creates it: portfolio 0 first, then
-- portfolio 1
nextPortfolioOf :: MnemonicPass -> ExceptT Failure (DB IO) Portfolio
nextPortfolioOf mnem = do
  let seed = forceRight $ seedOf mnem
  held <- walletOfSeed seed
  index <- lift $ nextPortfolioIndex seed (fst held)
  createPortfolio seed held index

-- | The wallet of a seed in the database, the one with its fingerprint,
-- created when the database has none
walletOfSeed :: PublicSeed -> ExceptT Failure (DB IO) (DBWalletId, DBWallet)
walletOfSeed seed =
  maybe (lift (insertWallet (seedFingerprint seed))) return =<< seedWallet seed

-- | The account of a kind of a portfolio on a network
accountOf :: (HwNetwork n) => Portfolio -> Network n -> AccountKind -> ExceptT Failure (DB IO) (DBAccountId, DBAccount)
accountOf portfolio net = poolAccountOf (portfolioPool portfolio net)

-- | The BIP44 account of portfolio 0 of a seed on a network, the portfolio
-- created when missing
newAccountOf :: (HwNetwork n) => MnemonicPass -> Network n -> ExceptT Failure (DB IO) (DBAccountId, DBAccount)
newAccountOf = newAccountOfKind Bip44

-- | The account of a kind of portfolio 0 of a seed on a network, the
-- portfolio created when missing
newAccountOfKind :: (HwNetwork n) => AccountKind -> MnemonicPass -> Network n -> ExceptT Failure (DB IO) (DBAccountId, DBAccount)
newAccountOfKind kind mnem net = do
  portfolio <- portfolioOf mnem
  accountOf portfolio net kind

-- | The public side of the two test seeds
testSeed, testSeed2 :: PublicSeed
testSeed = forceRight $ seedOf testMnemonic
testSeed2 = forceRight $ seedOf testMnemonic2

-- | The test seed as if the child key of its account 1 were invalid. No
-- seed with such an index is known, the odds being one in 2^127.
seedWithoutIndex1 :: PublicSeed
seedWithoutIndex1 =
  testSeed {seedAccountKey = \kind net index -> if index == 1 then Nothing else seedAccountKey testSeed kind net index}

-- | The test wallet with the passphrase "café", its é composed as a keyboard
-- types it, which NFKD splits into e and an accent: the fingerprint of the
-- seed BIP39 derives, and the first receiving address of its account 0 on
-- Bitcoin, derived by haskoin-core alone and by the Python tool of the
-- message-signing vectors, which agree.
cafePassphrase :: Text
cafePassphrase = "caf\233"

cafeFingerprint :: Text
cafeFingerprint = "a3a04db1"

cafeAddr :: Address 'Btc
cafeAddr = testAddress "1MNgmi8rv8tie1QdPowAu1ywKiNAbL2RPj"

-- | The first receiving address of accounts 1 and 2 of the test seed on
-- Bitcoin; that of account 0 is externalAddr 0
account1Addr, account2Addr :: Address 'Btc
account1Addr = testAddress "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo"
account2Addr = testAddress "1CtzLtfkTFgv6tHN4zBHWHtrtCeBdD1KNt"

-- | The first receiving address, /0/0, of each of the first bip44 accounts
-- of the test seed on Bitcoin, as many as asked, from account 0 on. The
-- first three are externalAddr 0, account1Addr and account2Addr. They are
-- derived, since they are too many to write out: a store or a chain that
-- pays them has more paid accounts than a search finds before it asks
-- whether to go on.
firstAddrsOfAccounts :: Natural -> [Address 'Btc]
firstAddrsOfAccounts = firstAddrsBy (seedAccountKey testSeed Bip44 btc) (keyAddress Bip44)

-- | The same for the bip49 accounts of the test seed, which hw does not
-- hold. The first two are wrappedExternalAddr 0 and wrappedAccount1Addr.
firstAddrsOfWrappedAccounts :: Natural -> [Address 'Btc]
firstAddrsOfWrappedAccounts = firstAddrsBy (seedForeignKey testSeed Bip49 btc) (foreignAddress Bip49)

-- | The key a derivation gives: these tests derive from keys and paths that
-- are valid, so a refusal is a bug of the test, and fails by its reason
derived :: String -> Either String a -> a
derived what = either (\reason -> error (what <> ": " <> reason)) id

-- | The public key at a soft path below a public key
pubAt :: SoftPath -> XPubKey -> XPubKey
pubAt path = derived "pubAt" . derivePubPath path

-- | The private key at a path below a private key
prvAt :: DerivPathI t -> XPrvKey -> XPrvKey
prvAt path = derived "prvAt" . derivePath path

-- | The master key of a seed of valid length
masterOf :: BS.ByteString -> XPrvKey
masterOf = derived "masterOf" . makeXPrvKey

-- | The address at /0/0 of each of the first accounts, as many as asked,
-- the key of an account and the address of a key given by the functions
firstAddrsBy :: (Natural -> Maybe XPubKey) -> (XPubKey -> Maybe (Address 'Btc)) -> Natural -> [Address 'Btc]
firstAddrsBy keyOfAccount addressOf count =
  [ fromMaybe (error "firstAddrsBy: no address for the key") (addressOf =<< eitherToMaybe (derivePubPath (Deriv :/ idx 0 :/ idx 0 :: SoftPath) key))
  | index <- genericTake count [0 ..],
    let key = fromMaybe (error "firstAddrsBy: no key at the index") (keyOfAccount index)
  ]

-- | Portfolio 0 of the test wallet in the database, whole, created when
-- missing
testPortfolio :: ExceptT Failure (DB IO) Portfolio
testPortfolio = portfolioOf testMnemonic

-- | What portfolio 0 of the test wallet holds on Bitcoin: its pool there
testPool :: ExceptT Failure (DB IO) (Pool 'Btc)
testPool = (`portfolioPool` btc) <$> testPortfolio

-- | Store what a sync of a pool leaves when it ends at the block given,
-- which has a time: the block as the best one of the network, with that
-- time, and as the block the pool reached, with that time too, which is
-- its settled block. The sync ended at that time by the clock as well. A
-- sync of another pool of the network that ends at a later block leaves
-- this pool behind it, with its own time.
poolSyncedTo :: SyncedTo -> Pool n -> ExceptT Failure (DB IO) ()
poolSyncedTo to pool = lift $ do
  updateBest pool.poolNetwork (syncedToHash to) (syncedToHeight to) time
  updateSyncedBlock pool reached time reached (syncedToTime to)
  where
    reached = SyncedBlock (syncedToHash to) (syncedToHeight to)
    time = floor (utcTimeToPOSIXSeconds (syncedToTime to))

-- | Store what a later sync of another pool of the network leaves in the
-- row of a pool whose block it no longer found in the chain: the block
-- that the last sync of the pool reached is stale
-- (the type t'Haskoin.Wallet.Database.BestBlock.Staleness'). The pool has a
-- last sync ('poolSyncedTo').
poolStale :: Pool n -> ExceptT Failure (DB IO) ()
poolStale pool = lift $ P.update (DBSyncedBlockKey pool.poolPortfolio (poolNetworkName pool)) [DBSyncedBlockStale P.=. True]

-- | The BIP44 account of portfolio 0 of the test wallet on Bitcoin,
-- m/44'/0'/0', the portfolio created when missing
testNewAcc :: ExceptT Failure (DB IO) (DBAccountId, DBAccount)
testNewAcc = newAccountOf testMnemonic btc

-- | The same account of the second test wallet
testNewAcc2 :: ExceptT Failure (DB IO) (DBAccountId, DBAccount)
testNewAcc2 = newAccountOf testMnemonic2 btc

-- | The account of portfolio 0 of the test wallet on Bitcoin Cash,
-- m/44'/145'/0'
testNewAccBch :: ExceptT Failure (DB IO) (DBAccountId, DBAccount)
testNewAccBch = newAccountOf testMnemonic bch

-- | The BIP84 account of portfolio 0 of the test wallet on Bitcoin,
-- m/84'/0'/0'
testNewSegwitAcc :: ExceptT Failure (DB IO) (DBAccountId, DBAccount)
testNewSegwitAcc = newAccountOfKind Bip84 testMnemonic btc

{- Rows of the wallet -}

-- | The BIP44 account of portfolio 0 of the test wallet on Bitcoin as its
-- row holds it: m/44'/0'/0' of the test mnemonic, in the portfolio of key
-- 1, with 12 receiving and 3 change addresses, 0.05 btc confirmed and
-- 0.001 btc unconfirmed in 3 coins, created at 'seenTime'
mainAccountRow :: DBAccount
mainAccountRow = DBAccount (toSqlKey 1) "btc" 44 12 3 testAccountXPub 5000000 100000 3 seenTime

-- | The BIP84 account of the same portfolio on Bitcoin as its row holds
-- it: m/84'/0'/0' of the test mnemonic, with 2 receiving addresses handed
-- out, no change address and nothing received, created at 'seenTime'
segwitAccountRow :: DBAccount
segwitAccountRow = DBAccount (toSqlKey 1) "btc" 84 2 0 testSegwitAccountXPub 0 0 0 seenTime

-- | How the answers name portfolio 0 of wallet 0, and what it holds on
-- Bitcoin
mainPortfolioRef :: PortfolioRef
mainPortfolioRef = PortfolioRef 0 0

mainPlace :: Place
mainPlace = Place mainPortfolioRef (AnyNetwork btc)

-- | How the answers name the two accounts of that place
mainAccountRef, segwitAccountRef :: AccountRef
mainAccountRef = AccountRef mainPlace Bip44
segwitAccountRef = AccountRef mainPlace Bip84

-- | Rows of the BIP44 account of that place, as a listing groups them: a
-- group of 'mainPlace' that covers the account of 'mainAccountRow', with
-- its 12 receiving and 3 change addresses
mainGroup :: [row] -> Group row
mainGroup = Group mainPlace [AccountCounts Bip44 12 3] True

-- | The group of 'mainPlace' in a listing of what the portfolio holds
-- there, before its first sync: it covers the same account, with its
-- addresses, and has no row
notSyncedGroup :: Group row
notSyncedGroup = Group mainPlace [AccountCounts Bip44 12 3] False []

-- | A group of transactions or of coins on Bitcoin, as the answers of
-- listings hold it: with the network that types its rows
onBtc :: Group (f 'Btc) -> On (GroupOf f)
onBtc = On btc . GroupOf

-- | A transaction or a coin that portfolio 0 holds on Bitcoin, at
-- 'mainPlace', as the answers hold it
atMainPlace :: f 'Btc -> On (Placed f)
atMainPlace = On btc . Placed mainPortfolioRef

-- | A payment just prepared in portfolio 0 on Bitcoin, with the coins it
-- leaves aside, as its answer holds it
preparedAtMainPlace :: TxInfo 'Btc -> [LeftCoin 'Btc] -> On Prepared
preparedAtMainPlace info left = On btc (Prepared mainPortfolioRef info left)

-- | Portfolio 0 of wallet 0 as portfolios shows it, with the two accounts
-- above on Bitcoin and no other: the active portfolio, described as
-- "savings", in a wallet
-- without a description whose fingerprint is that of the test mnemonic,
-- created at 'seenTime'. On Bitcoin it holds 0.05 btc confirmed and
-- 0.001 btc unconfirmed in 3 coins, 0.051 btc in all, can spend 0.049 btc
-- now, and has 17 addresses, 12 + 3 of the BIP44 account and 2 of the
-- BIP84 one. Its last sync there is 'januarySync'. A
-- portfolio has every network: the view leaves the others out, as the
-- printers show only the networks a view gives them.
mainPortfolioView :: PortfolioView
mainPortfolioView =
  PortfolioView
    { viewRef = mainPortfolioRef,
      viewActive = True,
      viewDescription = "savings",
      viewWalletDescription = "",
      viewFingerprint = testFingerprint,
      viewCreated = seenTime,
      viewNetworks =
        [ NetworkView
            { networkViewNetwork = AnyNetwork btc,
              networkViewLastSync = Just januarySync,
              networkViewConfirmed = 5000000,
              networkViewUnconfirmed = 100000,
              networkViewTotal = 5100000,
              networkViewSpendable = 4900000,
              networkViewCoins = 3,
              networkViewAddresses = 17,
              networkViewAccounts = []
            }
        ],
      viewUsedOnHidden = False
    }

-- | A last sync that ended on 2 Jan 2024 at 12:30:00 UTC, and reached the
-- block 800002, mined half an hour before, at 12:00:00
januarySync :: LastSync
januarySync = LastSync (UTCTime (fromGregorian 2024 1 2) (12 * 3600 + 30 * 60)) "0000000000000000000000000000000000000000000000000000000000000002" 800002 (noonOf 2024 1 2) InMainChain

-- | The keys of the two accounts of portfolio 0 on btc, as portfolios
-- --verbose gives them. The checksums of the descriptors were computed
-- apart from hw, and Bitcoin Core 32.1 gives the same
-- (test/data/descriptors). The SLIP-132 key of a bip44 account is its
-- xpub, and that of a bip84 account its zpub.
legacyKeys, segwitKeys :: AccountKeys
legacyKeys = AccountKeys Bip44 (Deriv :| idx 44 :| idx 0 :| idx 0) testAccountXPub ("pkh([bc560f95/44h/0h/0h]" <> testAccountXPub <> "/<0;1>/*)#vq597j87") (Just testAccountXPub)
segwitKeys = AccountKeys Bip84 (Deriv :| idx 84 :| idx 0 :| idx 0) testSegwitAccountXPub ("wpkh([bc560f95/84h/0h/0h]" <> testSegwitAccountXPub <> "/<0;1>/*)#5nktextl") (Just testSegwitAccountZPub)

-- | The first receiving address of that account as an answer gives
-- it, labelled "Invoice 42": paid 50000 in one transaction, which it still
-- holds in one coin, created at 'seenTime'
paidAddressRow :: AddressView
paidAddressRow = AddressView False 0 (externalAddrsText !! 0) "Invoice 42" (AddressBalance 50000 0 1 1 50000) seenTime

-- | Its second receiving address, which nothing has paid
unusedAddressRow :: AddressView
unusedAddressRow = AddressView False 1 (externalAddrsText !! 1) "" (AddressBalance 0 0 0 0 0) seenTime

-- | The coin of 50000 at the first receiving address, /0/0, as coins
-- lists it: in block 800000, 3 confirmations deep, free and spendable,
-- paid by a transaction the store saw at 'seenTime'
spendableCoinRow :: JsonCoin 'Btc
spendableCoinRow = JsonCoin (OutPoint (fakeTxHash 1) 0) (externalAddr 0) 50000 (Store.BlockRef 800000 1) 3 Nothing Nothing True False "" "" [] False (Just (legacyPath (Deriv :/ idx 0 :/ idx 0))) (Just seenTime)

-- | A coin of the store as coins lists it, at the path given: 3
-- confirmations deep, free and spendable, without labels. Its time is
-- unknown, so that the clock of the computer plays no part in its views.
coinViewAt :: PoolPath -> Store.Unspent 'Btc -> JsonCoin 'Btc
coinViewAt path coin =
  JsonCoin coin.outpoint (fromMaybe (error "coinViewAt: a coin without an address") coin.address) coin.value.get coin.block 3 Nothing Nothing True False "" "" [] False (Just path) Nothing

-- | A sync of portfolio 0 on Bitcoin that found nothing new, at block
-- 800002: it holds 0.05 btc confirmed and 0.001 btc unconfirmed in 3
-- coins, 0.051 btc in all, and can spend 0.049 btc now
quietSync :: SyncRes
quietSync = SyncRes mainPlace 5000000 100000 3 5100000 4900000 (fakeBlockHash 2) 800002 0 0 [] [] 0 [] [] 0 0

-- | Wallet 0, as the views that list wallets show it, with the
-- fingerprint of the test wallet and no description, and the portfolios
-- given
shownWallet :: [PortfolioShown] -> WalletShown
shownWallet = WalletShown 0 testFingerprint ""

-- | Portfolio 0 of a wallet as the views that list wallets show it, the
-- active one, without a description, created at 'seenTime'
shownPortfolio :: PortfolioShown
shownPortfolio = PortfolioShown 0 True "" seenTime

{- Transaction summaries -}

-- The story of these summaries is that of TxInfoSpec: a payment of 50000
-- received at the first receiving address of the test account, then spent:
-- 40000 to an outside address, 9000 of change to its first change
-- address, and 1000 of fee.

-- | The fee rate of a summary, as every view writes the number: "10" for
-- a whole rate, "8.6" for 8.61
feeRateText :: TxSummary 'Btc -> String
feeRateText = paidRateText . summaryFeeRate

-- | What the payment means to the account: 226 bytes, so 4.4 satoshis per
-- byte of fee (1000 / 226 = 4.42). It is in version 1 with a final input,
-- as 'spendingTx' and 'storeTx' write a transaction.
paymentSummary :: TxSummary 'Btc
paymentSummary =
  TxSummary
    { summaryType = TxIncoming,
      summaryAmount = 50000,
      summaryFee = 1000,
      summaryChangeInFee = Nothing,
      summarySize = 226,
      summaryLockTime = 0,
      summaryVersion = 1,
      summarySequences = [0xffffffff],
      summaryMyOutputs = Map.fromList [(externalAddr 0, MyOutputs 50000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")],
      summaryOtherOutputs = Map.empty,
      summaryRepeatedOutputs = Map.empty,
      summaryNonStdOutputs = [],
      summaryMyInputs = Map.empty,
      summaryOtherInputs = Map.fromList [(otherAddr 0, 51000)],
      summaryNonStdInputs = []
    }

-- | What spending it means to the account: the 40000 and the fee leave
spendSummary :: TxSummary 'Btc
spendSummary =
  TxSummary
    { summaryType = TxOutgoing,
      summaryAmount = -41000,
      summaryFee = 1000,
      summaryChangeInFee = Nothing,
      summarySize = 226,
      summaryLockTime = 0,
      summaryVersion = 1,
      summarySequences = [0xffffffff],
      summaryMyOutputs = Map.fromList [(internalAddr 0, MyOutputs 9000 (legacyPath (Deriv :/ idx 1 :/ idx 0)) "")],
      summaryOtherOutputs = Map.fromList [(otherAddr 0, 40000)],
      summaryRepeatedOutputs = Map.empty,
      summaryNonStdOutputs = [],
      summaryMyInputs = Map.fromList [(externalAddr 0, MyInputs 50000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "" [OutPoint (fakeTxHash 1) 0])],
      summaryOtherInputs = Map.empty,
      summaryNonStdInputs = []
    }

-- | The spending, with its 40000 paid to
-- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU in two outputs: 25000, then 15000
twoOutputsSummary :: TxSummary 'Btc
twoOutputsSummary = spendSummary {summaryRepeatedOutputs = Map.fromList [(otherAddr 0, [25000, 15000])]}

-- | A payment that pays the portfolio a part of what it spends, as a sweep
-- with two destinations does: of the 51000 at
-- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, 20000 go to /0/0 of the portfolio,
-- 30000 to 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ of another wallet and 1000
-- to the fee
splitSummary :: TxSummary 'Btc
splitSummary =
  paymentSummary
    { summaryAmount = 20000,
      summaryMyOutputs = Map.fromList [(externalAddr 0, MyOutputs 20000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "")],
      summaryOtherOutputs = Map.fromList [(otherAddr 1, 30000)]
    }

-- | A transaction between addresses of other wallets, as a sweep that
-- pays no portfolio is: the 51000 at 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU
-- pay 50000 to 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ and 1000 of fee
externalSummary :: TxSummary 'Btc
externalSummary =
  paymentSummary
    { summaryType = TxExternal,
      summaryAmount = 0,
      summaryMyOutputs = Map.empty,
      summaryOtherOutputs = Map.fromList [(otherAddr 1, 50000)]
    }

-- | A transaction in preparation, not signed, with the nosigHash
-- 00…07: one the wallet holds since 'seenTime', or one read from a file,
-- which has no time
txHeldPending, txOfFile :: TxSummary 'Btc -> TxInfo 'Btc
txHeldPending summary = TxInfo summary (Pending (PendingStatus (fakeTxHash 7) Nothing False False (Just seenTime) [])) "" Map.empty Map.empty noTxTags Map.empty [] []
txOfFile summary = TxInfo summary (Pending (PendingStatus (fakeTxHash 7) Nothing False False Nothing [])) "" Map.empty Map.empty noTxTags Map.empty [] []

-- | The tags of the tests: kyc and cold for addresses, rent for a
-- payment made and salary for a payment received
kycTag, coldTag, rentTag, salaryTag :: Tag
kycTag = forceRight (readTag "kyc")
coldTag = forceRight (readTag "cold")
rentTag = forceRight (readTag "rent")
salaryTag = forceRight (readTag "salary")

-- | The summaries once the receiving address is labelled "Rent"
paymentToRent, spendFromRent :: TxSummary 'Btc
paymentToRent = paymentSummary {summaryMyOutputs = Map.fromList [(externalAddr 0, MyOutputs 50000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "Rent")]}
spendFromRent = spendSummary {summaryMyInputs = Map.fromList [(externalAddr 0, MyInputs 50000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "Rent" [OutPoint (fakeTxHash 1) 0])]}

-- | A transaction on the chain: its summary, the last byte of its txid,
-- its block, its confirmations, whether it is dead, and its label
txOnChain :: TxSummary n -> Word8 -> Store.BlockRef -> Natural -> Bool -> Text -> TxInfo n
txOnChain summary txid block confirmations dead label =
  TxInfo summary (OnChain (ChainStatus (fakeTxHash txid) block (Just seenTime) confirmations dead [])) label Map.empty Map.empty noTxTags Map.empty [] []

-- | A payment to two addresses of another wallet from three coins: 50000,
-- 30000 and 20000 at /0/0, /0/1 and /0/2 pay 60000 to
-- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU and 30000 to
-- 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ, with 9000 of change to /1/0. 100000
-- - 60000 - 30000 - 9000 = 1000 of fee, so 91000 leave the portfolio.
batchSummary :: TxSummary 'Btc
batchSummary =
  spendSummary
    { summaryAmount = -91000,
      summaryMyInputs =
        Map.fromList
          [ (externalAddr 0, MyInputs 50000 (legacyPath (Deriv :/ idx 0 :/ idx 0)) "" [OutPoint (fakeTxHash 1) 0]),
            (externalAddr 1, MyInputs 30000 (legacyPath (Deriv :/ idx 0 :/ idx 1)) "" [OutPoint (fakeTxHash 3) 0]),
            (externalAddr 2, MyInputs 20000 (legacyPath (Deriv :/ idx 0 :/ idx 2)) "" [OutPoint (fakeTxHash 4) 0])
          ],
      summaryOtherOutputs = Map.fromList [(otherAddr 0, 60000), (otherAddr 1, 30000)]
    }

-- | The spending, which pays the portfolio too: of the 50000 at /0/0,
-- 10000 go to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU of another wallet, 30000
-- to /0/1 of the portfolio, a receiving address the user named as a
-- recipient, and 9000 of change to /1/0. 50000 - 10000 - 30000 - 9000 =
-- 1000 of fee, so 10000 + 1000 = 11000 leave the portfolio.
selfPaidSummary :: TxSummary 'Btc
selfPaidSummary =
  spendSummary
    { summaryAmount = -11000,
      summaryMyOutputs = Map.fromList [(externalAddr 1, MyOutputs 30000 (legacyPath (Deriv :/ idx 0 :/ idx 1)) ""), (internalAddr 0, MyOutputs 9000 (legacyPath (Deriv :/ idx 1 :/ idx 0)) "")],
      summaryOtherOutputs = Map.fromList [(otherAddr 0, 10000)]
    }

-- | A transaction between the addresses of the portfolio: /0/0 pays 40000
-- to /0/1 and 9000 to /1/0, and the portfolio loses the fee of 1000
internalSummary :: TxSummary 'Btc
internalSummary =
  spendSummary
    { summaryType = TxInternal,
      summaryAmount = -1000,
      summaryOtherOutputs = Map.empty,
      summaryMyOutputs = Map.fromList [(externalAddr 1, MyOutputs 40000 (legacyPath (Deriv :/ idx 0 :/ idx 1)) ""), (internalAddr 0, MyOutputs 9000 (legacyPath (Deriv :/ idx 1 :/ idx 0)) "")]
    }

-- | The payment of 'spendSummary', confirmed, whose 40000 go to an address
-- of portfolio1 of the same wallet: /0/4 of its bip44 account, labelled
-- "Holidays" there
paidToPortfolio1 :: TxInfo 'Btc
paidToPortfolio1 =
  TxInfo spendSummary (OnChain (ChainStatus (fakeTxHash 2) (Store.BlockRef 800001 1) (Just seenTime) 2 False [])) "" Map.empty (Map.fromList [(otherAddr 0, HeldElsewhere (PortfolioRef 0 1) (legacyPath (Deriv :/ idx 0 :/ idx 4)) "Holidays")]) noTxTags Map.empty [] []

-- | The contact of the landlord: 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, the
-- address of another wallet that the spending of the shared story pays
-- 40000 to, and that the payment received was paid from. It was added at
-- 'seenTime'.
landlordContact :: Contact
landlordContact = Contact "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" "Landlord" [] seenTime

-- | A transaction whose addresses of others include the contact given,
-- at the address of the landlord
withContact :: Contact -> TxInfo 'Btc -> TxInfo 'Btc
withContact contact info = info {txInfoContacts = Map.fromList [(otherAddr 0, contact)]}

-- | The contact of the dentist, at 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ,
-- the address the batch payment pays 30000 to
dentistContact :: Contact
dentistContact = Contact "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ" "Dentist" [] seenTime

-- | The batch payment, which pays 60000 to the address of the landlord
-- and 30000 to the address of the dentist, with the contacts given
batchWith :: [Contact] -> TxInfo 'Btc
batchWith contacts =
  (txOnChain batchSummary 2 (Store.BlockRef 800001 1) 2 False "")
    { txInfoContacts = Map.fromList [(testAddress (contactAddress contact), contact) | contact <- contacts]
    }

-- | The payment of 'spendSummary' as portfolio1 of the same wallet sees
-- it, when its 40000 go to the address /0/4 of the bip44 account of
-- portfolio1: portfolio1 gains 40000. The coin spent and the change of
-- 9000 are of portfolio0, so they are of others to portfolio1.
spendSeenByPortfolio1 :: TxSummary 'Btc
spendSeenByPortfolio1 =
  paymentSummary
    { summaryAmount = 40000,
      summaryMyOutputs = Map.fromList [(otherAddr 0, MyOutputs 40000 (legacyPath (Deriv :/ idx 0 :/ idx 4)) "")],
      summaryOtherOutputs = Map.fromList [(internalAddr 0, 9000)],
      summaryOtherInputs = Map.fromList [(externalAddr 0, 50000)]
    }

-- | The payment of 'batchSummary' as portfolio1 of the same wallet sees
-- it, when its 60000 go to the address /0/4 of the bip44 account of
-- portfolio1: portfolio1 gains 60000. The 30000 go to another wallet,
-- and the three coins spent and the change of 9000 are of portfolio0.
batchSeenByPortfolio1 :: TxSummary 'Btc
batchSeenByPortfolio1 =
  spendSeenByPortfolio1
    { summaryAmount = 60000,
      summaryMyOutputs = Map.fromList [(otherAddr 0, MyOutputs 60000 (legacyPath (Deriv :/ idx 0 :/ idx 4)) "")],
      summaryOtherOutputs = Map.fromList [(otherAddr 1, 30000), (internalAddr 0, 9000)],
      summaryOtherInputs = Map.fromList [(externalAddr 0, 50000), (externalAddr 1, 30000), (externalAddr 2, 20000)]
    }

-- | The state of a transaction in preparation: its nosigHash, and whether
-- it is signed, sent and in conflict. Nothing for a transaction on the chain.
pendingFlags :: TxInfo n -> Maybe (TxHash, Bool, Bool, Bool)
pendingFlags info =
  case txInfoStatus info of
    Pending p -> Just (pendingNosigHash p, pendingSigned p, pendingOnline p, pendingConflicted p)
    OnChain _ -> Nothing

-- | The chain status of a listed transaction, which is always on the chain
chainOf :: TxInfo n -> ChainStatus
chainOf info =
  case txInfoStatus info of
    OnChain status -> status
    Pending _ -> error "A listed transaction is on the chain"

-- | A transaction as an answer shows it, on another network: the same but
-- for its addresses, each made one of that network by the function given
infoWithAddresses :: (Address a -> Address b) -> TxInfo a -> TxInfo b
infoWithAddresses there info =
  TxInfo
    { txInfoSummary = summaryWithAddresses there (txInfoSummary info),
      txInfoStatus = txInfoStatus info,
      txInfoLabel = txInfoLabel info,
      txInfoInputLabels = txInfoInputLabels info,
      txInfoElsewhere = Map.mapKeys there (txInfoElsewhere info),
      txInfoTags = tags {txAddressTags = Map.mapKeys there (txAddressTags tags)},
      txInfoContacts = Map.mapKeys there (txInfoContacts info),
      txInfoPastGap = txInfoPastGap info,
      txInfoRivals = txInfoRivals info
    }
  where
    tags = txInfoTags info

-- | The summary of a transaction on another network, as
-- 'infoWithAddresses'
summaryWithAddresses :: (Address a -> Address b) -> TxSummary a -> TxSummary b
summaryWithAddresses there summary =
  TxSummary
    { summaryType = summaryType summary,
      summaryAmount = summaryAmount summary,
      summaryFee = summaryFee summary,
      summaryChangeInFee = summaryChangeInFee summary,
      summarySize = summarySize summary,
      summaryLockTime = summaryLockTime summary,
      summaryVersion = summaryVersion summary,
      summarySequences = summarySequences summary,
      summaryMyOutputs = Map.mapKeys there (summaryMyOutputs summary),
      summaryOtherOutputs = Map.mapKeys there (summaryOtherOutputs summary),
      summaryRepeatedOutputs = Map.mapKeys there (summaryRepeatedOutputs summary),
      summaryNonStdOutputs = [Store.StoreOutput value script spender (there <$> addrM) | Store.StoreOutput value script spender addrM <- summaryNonStdOutputs summary],
      summaryMyInputs = Map.mapKeys there (summaryMyInputs summary),
      summaryOtherInputs = Map.mapKeys there (summaryOtherInputs summary),
      summaryNonStdInputs = [Store.StoreInput coin sequenceNo script spent value witness (there <$> addrM) | Store.StoreInput coin sequenceNo script spent value witness addrM <- summaryNonStdInputs summary]
    }

-- | A summary with P2PKH addresses alone, on another network with the same
-- key hashes: for the tests that show one story on Bitcoin and on Bitcoin
-- Cash
summaryOn :: TxSummary a -> TxSummary b
summaryOn = summaryWithAddresses keyHashOn

-- | A transaction with P2PKH addresses alone, on another network, as
-- 'summaryOn'
infoOn :: TxInfo a -> TxInfo b
infoOn = infoWithAddresses keyHashOn

{- The change in the JSON of an answer -}

-- | The addresses of the portfolio that each transaction of a JSON value
-- pays: for each \"myoutputs\" the value holds, in its order, each
-- address with what it receives in all and what its key \"change\" says,
-- in the order of the addresses as text. An address without a true or a
-- false under that key has none.
--
-- A transaction is found by its key, wherever the value holds it: under
-- \"tx\", in the rows of a listing, or the value itself. So the answer of
-- any command reads the same way, and a new one needs no reader.
ownOutputsIn :: Json.Value -> [[(Text, Natural, Maybe Bool)]]
ownOutputsIn = \case
  Json.Object fields ->
    [ownOutputs paid | Just (Json.Object paid) <- [KeyMap.lookup "myoutputs" fields]]
      <> concatMap ownOutputsIn (KeyMap.elems (KeyMap.delete "myoutputs" fields))
  Json.Array items -> concatMap ownOutputsIn items
  _ -> []
  where
    ownOutputs paid = [(addr, received output, saidOfChange output) | (addr, Json.Object output) <- KeyMap.toAscList paid]
    received output = either (error . ("ownOutputsIn: " <>)) id (Json.parseEither (.: "value") output)
    saidOfChange output = case KeyMap.lookup "change" output of
      Just (Json.Bool said) -> Just said
      _ -> Nothing

{- Test vector files -}

-- Test vectors are stored as JSON files in a directory under test/data (see
-- test/data/message-signing for an example). Each test module defines the
-- type of its files, loads them with 'loadVectorFiles' and checks each file
-- with 'vectorFileSpec'.

-- | Load every .json file of a directory, in alphabetical order. A file that
-- can not be parsed is returned as Left, so that the test reports it.
loadVectorFiles :: (FromJSON a) => FilePath -> IO [(FilePath, Either String a)]
loadVectorFiles dir = do
  files <- sort . filter (".json" `isSuffixOf`) <$> listDirectory dir
  forM files $ \f -> (f,) <$> eitherDecodeFileStrict (dir <> "/" <> f)

-- | One check per vector file. It passes only if every vector of the file
-- passes. Otherwise it reports every problem, not only the first one. The
-- caller gives the number of vectors in a file and the problems found in it.
vectorFileSpec :: (a -> Int) -> (a -> Problems) -> (FilePath, Either String a) -> Spec
vectorFileSpec _ _ (file, Left err) =
  it file $ expectationFailure $ "Could not parse the file: " <> err
vectorFileSpec vectorCount fileProblems (file, Right doc) =
  it (file <> " (" <> show (vectorCount doc) <> " vectors)") $
    unless (null problems) $
      expectationFailure $
        show (length problems)
          <> (if length problems == 1 then " failure:\n" else " failures:\n")
          <> unlines problems
  where
    problems = fileProblems doc

-- | The vector files of a directory hold the vectors expected, file by
-- file, as counted apart from hw. A file deleted, or a list of vectors
-- renamed, which the reader takes for an empty one, fails this test
-- rather than passing over its vectors.
vectorCountsSpec :: (a -> Int) -> [(FilePath, Int)] -> [(FilePath, Either String a)] -> Spec
vectorCountsSpec count expected files =
  it ("holds " <> show (sum (snd <$> expected)) <> " vectors in " <> show (length expected) <> " files") $
    [(file, either (const 0) count doc) | (file, doc) <- files] `shouldBe` expected

{- Collecting problems -}

-- | The problems found in a test vector, as readable messages. An empty list
-- means that the vector passed. Assertions like 'shouldBe' stop at the first
-- failure; collecting problems instead lets a test report every failing
-- vector of a file at once.
type Problems = [String]

-- | A problem if the actual value differs from the expected one
check :: (Eq a, Show a) => String -> a -> a -> Problems
check label expected actual =
  [ label <> ": expected " <> show expected <> ", got " <> show actual
  | expected /= actual
  ]

-- | A problem if the condition does not hold
require :: String -> Bool -> Problems
require label ok = ["failed: " <> label | not ok]

-- | Prefix the problems of a vector with its name
named :: Text -> Problems -> Problems
named name = map (\p -> "  " <> Text.unpack name <> ": " <> p)

prefixError :: String -> Either String a -> Either String a
prefixError p = either (Left . ((p <> ": ") <>)) Right

-- | The checks of a vector first read its data (a key, a signature, an
-- address...), which can fail (Left). Such a setup error is reported as the
-- only problem of the vector. Otherwise (Right), the problems found by the
-- checks are returned.
reportSetupError :: Either String Problems -> Problems
reportSetupError (Left setupError) = [setupError]
reportSetupError (Right problems) = problems

{- Networks and keys in test vectors -}

-- | Read a network by its haskoin name (btc, btctest, bch, bchtest3...)
parseNetwork :: (MonadFail m) => String -> m AnyNetwork
parseNetwork name =
  maybe (fail $ "Unknown network: " <> name) return (networkNamed name)

-- | A value that the test knows to be on the network, such as the pool of
-- an account of that network
valueOn :: (HwNetwork n) => Network n -> On f -> f n
valueOn net (On other value) = case sameNetwork net other of
  Just Refl -> value
  Nothing -> error ("The value is on " <> other.name <> ", not on " <> net.name)

-- | A value of a portfolio on Bitcoin, with its place
placedOnBtc :: On (Placed f) -> (Place, f 'Btc)
placedOnBtc value = (placedAt value, placedValue (valueOn btc value))

-- | The address of a text on the network of a vector, where nothing else
-- names it
addressOn :: (HwNetwork n) => Network n -> Text -> Maybe (Address n)
addressOn _ = textToAddr

-- | How a private key is specified in a test vector. In JSON, one of:
--
-- * {"wif": ...}: WIF private key, compressed or uncompressed
-- * {"secretHex": ...}: 32-byte secret in hex
-- * {"mnemonic", "passphrase", "path"}: BIP-39 mnemonic and any BIP-32 path
-- * {"mnemonic", "passphrase", "account", "chain", "index"}: derived like hw
--   does, with 'signingKey' for the account key m/44'/coin'/account'
data KeySpec
  = KeyWif !Text
  | KeySecret !Text
  | -- | Mnemonic, passphrase and any BIP-32 path
    KeyPath !Text !Text !Text
  | -- | Mnemonic, passphrase, account, chain and index, derived like hw does
    KeyAccount !Text !Text !Natural !Natural !Natural

instance FromJSON KeySpec where
  parseJSON =
    withObject "KeySpec" $ \o -> do
      wifM <- o .:? "wif"
      secretM <- o .:? "secretHex"
      mnemonicM <- o .:? "mnemonic"
      pathM <- o .:? "path"
      pass <- o .:? "passphrase" .!= ""
      case (wifM, secretM, mnemonicM, pathM) of
        (Just wif, _, _, _) -> return $ KeyWif wif
        (_, Just secret, _, _) -> return $ KeySecret secret
        (_, _, Just mnem, Just path) -> return $ KeyPath mnem pass path
        (_, _, Just mnem, Nothing) ->
          KeyAccount mnem pass
            <$> o .: "account"
            <*> o .: "chain"
            <*> o .: "index"
        _ -> fail "Invalid key specification"

-- | The private key of a key specification
vectorKey :: Network n -> KeySpec -> Either String SecKey
vectorKey net =
  \case
    KeyWif wif -> (.key) <$> maybeToEither "Invalid WIF" (fromWif net wif)
    KeySecret secret ->
      maybeToEither "Invalid secret" $ secKey =<< decodeHex secret
    KeyPath mnem pass path -> do
      seed <- mnemonicToSeed pass mnem
      parsed <- maybeToEither "Invalid path" $ parsePath (Text.unpack path)
      (.key) <$> (derivePath parsed.get =<< makeXPrvKey seed)
    KeyAccount mnem pass acc chain index -> do
      accKey <- accountSigningKey net (AccountSpec Bip44 mnem pass acc)
      let path = Deriv :/ pathStep chain :/ pathStep index :: SoftPath
      (.key) <$> derivePath path accKey

-- | An account of a BIP-39 mnemonic, derived like hw does: the account key is
-- m/44'/coin'/account', or m/84'/coin'/account' for a bip84 account. In
-- JSON: {"mnemonic", "passphrase", "account", "type"}, where the passphrase
-- is optional and the type is bip44 unless given.
data AccountSpec = AccountSpec !AccountKind !Text !Text !Natural

instance FromJSON AccountSpec where
  parseJSON =
    withObject "AccountSpec" $ \o ->
      AccountSpec
        <$> (kindOf =<< o .:? "type" .!= "bip44")
        <*> o .: "mnemonic"
        <*> o .:? "passphrase" .!= ""
        <*> o .: "account"
    where
      kindOf name = maybe (fail ("Unknown account type " <> Text.unpack name)) return (kindNamed name)

-- | The kind of the account of a specification
accountSpecKind :: AccountSpec -> AccountKind
accountSpecKind (AccountSpec kind _ _ _) = kind

-- | The account private key of an account specification
accountSigningKey :: (NetworkRecord net) => net -> AccountSpec -> Either String XPrvKey
accountSigningKey net (AccountSpec kind mnem pass acc) =
  signingKey kind net (MnemonicPass mnem pass) acc

{- Synthetic transactions and coins -}

-- The transactions of the tests exist on no blockchain: a funding transaction
-- spends a fake outpoint and pays the addresses a test needs, and the test
-- then spends the coins of that funding transaction.

-- | A transaction id as the user types it, in hexadecimal
typedTxid :: Text -> TxHash
typedTxid = fromMaybe (error "typedTxid") . hexToTxHash

-- | A short id as the user types it: 8 hexadecimal digits
typedShortId :: Text -> ShortId
typedShortId = fromMaybe (error "typedShortId") . readShortId

-- | Two txids that share the short id a1075db5, their first 8 digits, and
-- one of the short id b2d4f6a8. The ids of 'fakeTxHash' all start with
-- 00000000, so tests that tell two short ids apart take these.
a1075db5First, a1075db5Second, b2d4f6a8Txid :: TxHash
a1075db5First = typedTxid "a1075db5c0ffee00000000000000000000000000000000000000000000000001"
a1075db5Second = typedTxid "a1075db5c0ffee00000000000000000000000000000000000000000000000002"
b2d4f6a8Txid = typedTxid "b2d4f6a8c0ffee00000000000000000000000000000000000000000000000001"

-- | A transaction hash that exists nowhere: one byte, then zeros
fakeTxHash :: Word8 -> TxHash
fakeTxHash w =
  either (error "fakeTxHash") id $ decodeSerial $ w `BS.cons` BS.replicate 31 0x00

-- | A block hash that exists nowhere: one byte, then zeros
fakeBlockHash :: Word8 -> BlockHash
fakeBlockHash w =
  either (error "fakeBlockHash") id $ decodeSerial $ w `BS.cons` BS.replicate 31 0x00

-- | An unsigned transaction spending the given outputs and paying the given
-- amounts to the given addresses (version 1, final sequence, no lock time)
spendingTx :: [(TxHash, Word32)] -> [(Address n, Natural)] -> Tx n
spendingTx spent paid =
  Tx 1 [TxIn (OutPoint h i) BS.empty finalSequence | (h, i) <- spent] (payment <$> paid) [] noLockTime
  where
    payment (addr, amount) = TxOut (Satoshi (fromIntegral amount)) (addressScript addr)

-- | A transaction as hw builds it on Bitcoin, spending the outpoints and
-- paying the addresses: as 'spendingTx', in version 2, with the lock time
-- given and every input marked replaceable by the sequence 0xfffffffd of
-- BIP 125 (see "Haskoin.Wallet.Tx.LockTime")
builtTx :: Word32 -> [(TxHash, Word32)] -> [(Address n, Natural)] -> Tx n
builtTx lockTime spent paid =
  Tx 2 [TxIn (OutPoint h i) BS.empty (Sequence 0xfffffffd) | (h, i) <- spent] (payment <$> paid) [] (LockTime lockTime)
  where
    payment (addr, amount) = TxOut (Satoshi (fromIntegral amount)) (addressScript addr)

-- | The same transaction on another network, with its bytes and its id.
-- The chain of the fake store holds the transactions of every network as
-- those of one ("Haskoin.Wallet.HwTestUtils").
retypedTx :: Tx a -> Tx b
retypedTx (Tx version inputs outputs witness locktime) = Tx version inputs outputs witness locktime

-- | A transaction funded by a fake outpoint, paying the given addresses
fundingTx :: Word8 -> [(Address n, Natural)] -> Tx n
fundingTx w = spendingTx [(fakeTxHash w, 0)]

-- | The token prefix of an output of Bitcoin Cash that holds 100 fungible
-- tokens of the category 11…11, as it stands before the locking script:
-- the byte 0xef, the 32 bytes of the category, the byte 0x10 for a
-- fungible amount, then the amount, 0x64
tokenPrefix :: BS.ByteString
tokenPrefix = BS.concat [BS.singleton 0xef, BS.replicate 32 0x11, BS.pack [0x10, 0x64]]

-- | A transaction with those tokens on the output of the given index
holdingTokens :: Int -> Tx n -> Tx n
holdingTokens n tx = Tx tx.version tx.inputs (zipWith withPrefix [0 ..] tx.outputs) tx.witness tx.locktime
  where
    withPrefix i out = if i == n then TxOut out.value (tokenPrefix <> out.script) else out

-- | A transaction from another wallet that pays the first address of the
-- test portfolio on Bitcoin Cash twice: 50000 satoshis in output 0, and
-- 30000 satoshis that hold tokens in output 1
tokenFunding :: Tx 'Bch
tokenFunding = holdingTokens 1 $ fundingTx 8 [(bchExternalAddr, 50000), (bchExternalAddr, 30000)]

-- | A payment of 30000 satoshis to externalAddr 0 from another wallet,
-- which spends a coin of that wallet and gives 69000 back to it. While no
-- block holds it, its sender can replace it.
unsettledPayment :: Tx 'Btc
unsettledPayment = fundingTx 9 [(externalAddr 0, 30000), (otherAddr 0, 69000)]

-- | That payment as its sender replaces it to raise the fee: it spends
-- the same coin and pays externalAddr 0 the same 30000, and the sender
-- takes 1000 less back. It has another txid.
raisedFeePayment :: Tx 'Btc
raisedFeePayment = fundingTx 9 [(externalAddr 0, 30000), (otherAddr 0, 68000)]

-- | A pending transaction of a pool as its row holds it: unsigned,
-- without derivation paths or label, holding the coins its inputs spend
pendingRow :: Pool n -> Tx n -> DBPendingTx
pendingRow pool tx =
  DBPendingTx
    { dBPendingTxPortfolio = pool.poolPortfolio,
      dBPendingTxNetwork = poolNetworkName pool,
      dBPendingTxNosigHash = hashBytes (nosigHash tx),
      dBPendingTxBlob = BS.toStrict $ encode $ TxSignData tx [] [] [] Nothing Nothing [] noLabel,
      dBPendingTxOnline = False,
      dBPendingTxConflicted = False,
      dBPendingTxCreated = fixtureTime,
      dBPendingTxOpenedTags = ""
    }

-- | A coin as the store reports it: at the given block height, or unconfirmed
storeCoin :: (TxHash, Word32) -> Maybe Natural -> Address n -> Natural -> Store.Unspent n
storeCoin (h, i) heightM addr amount =
  Store.Unspent
    { Store.block = maybe (Store.MemRef 0) (\height -> Store.BlockRef (fromIntegral height) 0) heightM,
      Store.outpoint = OutPoint h i,
      Store.value = Satoshi (fromIntegral amount),
      Store.script = addressScript addr,
      Store.address = Just addr
    }

-- | A coin of Bitcoin Cash that holds tokens, as haskoin-store 2.0.0
-- reports it: at the address of its locking script, with the token prefix
-- still before that script
storeTokenCoin :: (TxHash, Word32) -> Maybe Natural -> Address n -> Natural -> Store.Unspent n
storeTokenCoin (h, i) heightM addr amount =
  Store.Unspent
    { Store.block = maybe (Store.MemRef 0) (\height -> Store.BlockRef (fromIntegral height) 0) heightM,
      Store.outpoint = OutPoint h i,
      Store.value = Satoshi (fromIntegral amount),
      Store.script = tokenPrefix <> addressScript addr,
      Store.address = Just addr
    }

-- | The two coins of 'tokenFunding', at the first address of the test
-- portfolio on Bitcoin Cash, as the store reports them at height 800000:
-- 50000 satoshis in output 0, and 30000 satoshis that hold tokens in
-- output 1
plainCashCoin, tokenCoin :: Store.Unspent 'Bch
plainCashCoin = storeCoin (txHash tokenFunding, 0) (Just 800000) bchExternalAddr 50000
tokenCoin = storeTokenCoin (txHash tokenFunding, 1) (Just 800000) bchExternalAddr 30000

-- | All the coins of a transaction, unconfirmed, as the store reports them.
-- The address of each is read on the network of the transaction.
coinsOf :: (HwNetwork n) => Tx n -> [Store.Unspent n]
coinsOf tx =
  [ Store.Unspent
      { Store.block = Store.MemRef 0,
        Store.outpoint = OutPoint (txHash tx) i,
        Store.value = out.value,
        Store.script = out.script,
        Store.address = either (const Nothing) Just (scriptToAddressBS out.script)
      }
  | (i, out) <- zip [0 ..] tx.outputs
  ]

-- | The transaction funding coins worth the given amounts, on the external
-- addresses /0/0, /0/1, ... of the test wallet
fundingWorth :: [Natural] -> Tx 'Btc
fundingWorth values = fundingTx 1 $ zip (externalAddr <$> [0 ..]) values

-- | The coins of 'fundingWorth', as the store reports them
coinsWorth :: [Natural] -> [Store.Unspent 'Btc]
coinsWorth = coinsOf . fundingWorth

-- | The transaction funding coins worth the given amounts, on the receiving
-- addresses /0/0, /0/1, ... of the BIP84 account of the test wallet: what
-- 'fundingWorth' is for its BIP44 account
segwitFundingWorth :: [Natural] -> Tx 'Btc
segwitFundingWorth values = fundingTx 2 $ zip (segwitExternalAddr <$> [0 ..]) values

-- | The coins of 'segwitFundingWorth', as the store reports them: P2WPKH
-- coins, where those of 'coinsWorth' are P2PKH
segwitCoinsWorth :: [Natural] -> [Store.Unspent 'Btc]
segwitCoinsWorth = coinsOf . segwitFundingWorth

-- | The output script paying an address
addressScript :: Address n -> BS.ByteString
addressScript addr =
  maybe (error "addressScript: unsupported address") encodeSerial (addressToOutput addr)

-- | The transaction with its outputs sorted by amount: the builders shuffle
-- them and the tests do not pin that order
sortedOutputs :: Tx n -> Tx n
sortedOutputs (Tx version inputs outputs witness locktime) =
  Tx version inputs (sortOn (.value) outputs) witness locktime

{- The test wallet -}

-- The tests share one wallet, written out in full so that any deviation in a
-- derivation is caught: a mnemonic with a passphrase, the fingerprint of the
-- wallet, the keys of its first Bitcoin account (m/44'/0'/0') and the first
-- ten addresses of the account's external and internal chains. A second
-- wallet and ten addresses of other wallets complete the set.

testMnemonic :: MnemonicPass
testMnemonic =
  MnemonicPass
    "snow senior nerve virus fabric now fringe clip marble interest analyst can"
    "correct horse battery staple"

-- | The fingerprint of the seed of the test wallet: that of its master key
testFingerprintText :: Text
testFingerprintText = "bc560f95"

testFingerprint :: Fingerprint
testFingerprint = forceRight $ textToFingerprint testFingerprintText

-- | The keys of account 0 of the test wallet, m/44'/0'/0'
testAccountXPrv, testAccountXPub :: Text
testAccountXPrv = "xprv9yHxeaLAZvxXb9VtJNesqk8avfN8misGAW9DUW9eacZJNqsfZxqKLmK5jfmvFideQqGesviJeagzSQYCuQySjgvt7TdfowKja5aJqbgyuNh"
testAccountXPub = "xpub6CHK45s4QJWpodaMQQBtCt5KUhCdBBb7Xj4pGtZG8x6HFeCp7W9ZtZdZaxA34YtFAhuebiKqLqHLYoB8HDadGutW8kEH4HeMdeS1KJz8Uah"

-- | The master private key of the test wallet as BIP32 writes it, and the
-- same key as a tool set to a test network writes it. Both were computed
-- apart from hw, with Python's hashlib and hmac: the PBKDF2 of BIP39 over
-- the words and the passphrase of the test wallet, then the HMAC of BIP32
-- under "Bitcoin seed". The same script gives the master key of the
-- official BIP39 vector "abandon … about" with "TREZOR".
testMasterXPrv, testMasterTPrv :: Text
testMasterXPrv = "xprv9s21ZrQH143K4PVwc7FKujfAkFhbjYRar1ht5iBN6kk8Ycr93yc7dgT8Q31MJge3xAsja5oVberk2gSvrWJ9Ft1pnUNoFuGNmQMuhxAL14R"
testMasterTPrv = "tprv8ZgxMBicQKsPfCjUGg6q5PHA4P7oy4TbBZczx8bpajEcLDbE3Lws9RpaKDB1K42NKcQWaBRFm1SYVXzfyie64wHRK7b6vFzRgW7L9cLAjjD"

-- | The master private key of the test wallet with its last character
-- mistyped, S for R: its checksum does not hold
testMasterXPrvTypo :: Text
testMasterXPrvTypo = "xprv9s21ZrQH143K4PVwc7FKujfAkFhbjYRar1ht5iBN6kk8Ycr93yc7dgT8Q31MJge3xAsja5oVberk2gSvrWJ9Ft1pnUNoFuGNmQMuhxAL14S"

-- | The master private key of another wallet: that of the mnemonic of the
-- entropy of zeros, "abandon … about", with no passphrase, from the same
-- script
otherMasterXPrv :: Text
otherMasterXPrv = "xprv9s21ZrQH143K3GJpoapnV8SFfukcVBSfeCficPSGfubmSFDxo1kuHnLisriDvSnRRuL2Qrg5ggqHKNVpxR86QEC8w35uxmGoggxtQTPvfUu"

-- | The master key of the test wallet, read from its text, for a test
-- that takes it as the user gave it
testMasterKey :: XPrvKey
testMasterKey = fromMaybe (error "testMasterKey") (xPrvImport btc testMasterXPrv)

-- | The public key of account 1 of the test wallet, m/44'/0'/1': the
-- next account of the seed
testAccountXPub1 :: Text
testAccountXPub1 = "xpub6CHK45s4QJWpt9C5kpAnypsE5ratNMWRGE3pZNQgGnxHTvZ1y6E65mSKMmz7V5ZUnVq5JMgq1Qros98GhLMCK7eoDaNo8kjqNdJzD8otqLW"

-- | The public key of the BIP84 account 1 of the test wallet, m/84'/0'/1':
-- the bip84 account of its portfolio 1 on Bitcoin. It was derived apart
-- from hw, with the Python tool of the message-signing vectors and a
-- serialization of BIP32 written for it, which gave back the keys of
-- portfolio 0 and 'testAccountXPub1' first.
testSegwitAccountXPub1 :: Text
testSegwitAccountXPub1 = "xpub6CQF8An9YzRXqxfmHLF5ffeqd5vqfyHz9swNS5zjqMYLi3pwH43TAnCq8fERvv3qMUUsTwBEaT6jXudbsdaZZps2CGhucwM61PoTFpBvDX5"

-- | The keys of the BIP84 account 0 of the test wallet, m/84'/0'/0', and
-- the first ten addresses of its two chains. The public key and the first
-- address are those the Coldcard file of test/data/descriptors gives for
-- the seed; all of them were derived apart from hw with the Python tool
-- of the message-signing vectors.
testSegwitAccountXPrv, testSegwitAccountXPub :: Text
testSegwitAccountXPrv = "xprv9yQtifFFicsEcWj4uDMZ1Y3aRXTSf6cT2kqnW1fkTxNkDLiTBFnqSFMDXC3Jy1XFREhqmya5GnmuSMYVbmos2HDchLqJGZiTJtdKjPp6qDT"
testSegwitAccountXPub = "xpub6CQF8An9YzRXpzoY1EtZNfzJyZHw4ZLJPymPJQ5N2Huj693bio75z3fhNUq6unam47GaZQanRezUbkhMZosNyZBrGT9NExM1fa8uwdaWnoV"

-- | The public key of the BIP84 account with the zpub prefix of SLIP-132,
-- as Electrum and a Coldcard write it: the same key, its four version
-- bytes swapped, computed apart from hw
testSegwitAccountZPub :: Text
testSegwitAccountZPub = "zpub6r4mjW7yrMWVXbBmfxTonrBKKVapwoKJECopsBs8nJfVCLg4E7SDEAyyQtkGubtbsPWC4MmuLyhaNKvV1ChQa2Z418YDQmyzD2GCiogfbAh"

testSegwitAccountKey :: XPrvKey
testSegwitAccountKey = fromMaybe (error "testSegwitAccountKey") $ xPrvImport btc testSegwitAccountXPrv

testSegwitAccountPub :: XPubKey
testSegwitAccountPub = fromMaybe (error "testSegwitAccountPub") $ xPubImport btc testSegwitAccountXPub

-- | The receiving addresses /0/0 to /0/9 of the BIP84 account
segwitExternalAddrsText :: [Text]
segwitExternalAddrsText =
  [ "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc",
    "bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2",
    "bc1qrtmkfqwtavl80tm65mpwrrzt7pamm0syaageg2",
    "bc1q30arh9afqsymrypvya7lr68305lgv0cmfwr48w",
    "bc1q74rr85p6g48nxuzsh9cc6q0m4jqfuyg0wxjaar",
    "bc1qg83sxnghnw6du9rn2yx0a74q300y2l22zmsjm0",
    "bc1qvu4fzlulavum5ttxml7t2rdgnd6e4l9ls6ep9j",
    "bc1qj5e9ycrm73a38wen2t2a625amd4gek2f7v6xr6",
    "bc1q886qqrsms0ggsez6elckxfn4mpttyh3x9pgqqc",
    "bc1qhrdz0l0tzrcdeltuavsu8kn5tjj29m0m7wgdm4"
  ]

-- | The change addresses /1/0 to /1/9 of the BIP84 account
segwitInternalAddrsText :: [Text]
segwitInternalAddrsText =
  [ "bc1ql5j70a05srlvee3ugweyqukdfwwaph4pwaup74",
    "bc1q2uprg958790vg0w8k5zjkntjh46mf3yc7vc782",
    "bc1qnx0y3ap8f90px8ykvzt6vhzjpfcadnuvns3qpp",
    "bc1qm2l6zjex86aea8cepuhghwnk0sdly2lvzz23uf",
    "bc1quyj4p259snvcujp0a5ntzeyzzs4p6yzmae325h",
    "bc1qs8d4wdld3rvcaz4ynr263wzl40c6u0awla8x6f",
    "bc1q90u76d4knj3mgp3mc07lwryn0r9jaf73ytfzzp",
    "bc1qd205vvtzfkty6e6jsv0f3ul88mm6n7pm7kgjvc",
    "bc1qknv3fy496fhy5nrs95jch9d2rq5a5dwx8qmsf4",
    "bc1qetesxsjf99fje2q696gkl7xam5cv0lran49a8k"
  ]

-- | A path of the BIP84 account of a pool, as 'legacyPath' is one of its
-- BIP44 account
segwitPath :: SoftPath -> PoolPath
segwitPath = PoolPath Bip84

-- | The receiving address /0/i and the change address /1/i of the BIP84
-- account
segwitExternalAddr, segwitInternalAddr :: Int -> Address 'Btc
segwitExternalAddr i = testAddress (segwitExternalAddrsText !! i)
segwitInternalAddr i = testAddress (segwitInternalAddrsText !! i)

-- | The key of the BIP84 account 0 of the test wallet on the test networks,
-- m/84'/1'/0', the same text on each of them
testSegwitAccountXPubTest :: Text
testSegwitAccountXPubTest = "tpubDDRUQfT52zY83AN2e4818hHNGVa4EgPmXHDUKFn6ba4fcBhjfq9dcSv5M44a2bGWsy6Y9JYPyBPPFf8qsFb2tdpL9LJNbk9epnUyF9Yobtg"

-- | The same key with the vpub prefix of SLIP-132, computed apart from hw
testSegwitAccountVPub :: Text
testSegwitAccountVPub = "vpub5ZPKH6HZ2MVi4mnwX9ZfWbkzbSBWN3ui9RajPuwBVeZ1khQa6HyRDsvy4c4cWH1SGnL22mqQWkrEnuR72zumQizqM4ADkPrShNmGi1jtzXq"

-- | The accounts of the test wallet of the kinds hw does not hold, which
-- recover looks for: the key of the BIP49 account 0, m/49'/0'/0', and
-- the first five addresses of its two chains, P2SH-P2WPKH; the first
-- receiving address of the BIP49 account 1; and the same of the BIP86
-- account 0, m/86'/0'/0', whose addresses are P2TR. All derived apart
-- from hw with the Python tool of the message-signing vectors, whose
-- derivation was checked against the vectors of BIP 49, BIP 84 and
-- BIP 86 first.
testWrappedAccountXPub :: Text
testWrappedAccountXPub = "xpub6DSJPn1DECFaHqjX5bfs9oKY4vR2xWHYgD9FyuKvhwdXUe9uxxzddLUMvQjJSBiXHM5YXPVD1mqq9ReUUC7BcwhXhMR4XA3T4Rmn31uhQm3"

testWrappedAccountPub :: XPubKey
testWrappedAccountPub = fromMaybe (error "testWrappedAccountPub") $ xPubImport btc testWrappedAccountXPub

wrappedExternalAddrsText :: [Text]
wrappedExternalAddrsText =
  [ "3F2meb7rc8H1iij4Z4h7ZW4skSxFvyX6Ks",
    "3Gj5qxN37hKXjuHjY6PtjvQXVkRj8Q2hQo",
    "3GCbzjo6c6BhwJpCg7mhjkVLoTscid2SRz",
    "3JYW348M8gnbw53gBvPjdsrMP95qi6ehfF",
    "3BpdjM8ZH31QTfy3eCFmyX8DRLRbJ2noHV"
  ]

wrappedInternalAddrsText :: [Text]
wrappedInternalAddrsText =
  [ "3PtUnPBhySzjMG996ZRgeHebs5PCd7qEHJ",
    "32Dv272CRJhd2aTL2RZbXnoaMMd7uiaGy4",
    "32Z1RJE2EezPo7ujVR2maYeM9tw4vJoZQT",
    "3G24PqZkVabv23Qhc3MYikT4d1h8cU1Wux",
    "34CLC4QRPL8fGb4whN3xn8Mh5f9qqkoXbp"
  ]

-- | The receiving address /0/i and the change address /1/i of the BIP49
-- account 0
wrappedExternalAddr, wrappedInternalAddr :: Int -> Address 'Btc
wrappedExternalAddr i = testAddress (wrappedExternalAddrsText !! i)
wrappedInternalAddr i = testAddress (wrappedInternalAddrsText !! i)

-- | The first receiving address of the BIP49 account 1, m/49'/0'/1'/0/0
wrappedAccount1Addr :: Address 'Btc
wrappedAccount1Addr = testAddress "3FQUvWTfeMUcqxfNTxGqL2aJsNBadyhd3Q"

testTaprootAccountXPub :: Text
testTaprootAccountXPub = "xpub6C2p6JewFDCzaAxWktknQQxjHuqWgsXkH1ikanD6jrjuUWKyjoifhNSMj1tYaMfsKW7YZzMu5Pzw2t9rYGHi5jf1DrSNwpu6YYvrj9ZmG1C"

testTaprootAccountPub :: XPubKey
testTaprootAccountPub = fromMaybe (error "testTaprootAccountPub") $ xPubImport btc testTaprootAccountXPub

taprootExternalAddrsText :: [Text]
taprootExternalAddrsText =
  [ "bc1p8zl0j9e73592k9n6ftz4keyq24dq8djqd3rkcrepu2fw6zeryyjs8zz3ev",
    "bc1p8xcqvkxy92yp73jdyx2np4gc9n5pua72mfy6tpj00q7vqwhca25qk0dy72",
    "bc1pykh5mycshgvcg3lq94yfjvgtaf0g3e76x4yqasukxkh6j9a3pcssycy0af",
    "bc1pfw0wclq6cj8plp0e0glkgdmdal27txhdc3lrsat5cfdyq6mj7unq33j4yh",
    "bc1ptu6lg68933utqcazhztenpsxnqf3d2pts70u9fvhqgt7c89avzlsjt3fwl"
  ]

taprootInternalAddrsText :: [Text]
taprootInternalAddrsText =
  [ "bc1pwgkx9jl5zns4twes524kls50zlxc45k4hcu9sxhga8g28sr9cchszuaxef",
    "bc1pasgt6r0jwcm3qltj9hnehpj3u32hhf2593xq7efm4eva6ycen7aspcpj6r",
    "bc1pak9cr67qx6549ftakl59jj8dcsx7gdeeqf6w4kgtp3jqs58e84lqytlvyh",
    "bc1pu0nxupen84t3aqwhfqxtj9yuta8x7r6ch7uvq06lzfe4vyxpzcaqktlza0",
    "bc1p9h27gzw2aptrh8fdvgrcj6rwt8jjvntw9xwcnj7rzc9pls9lfalslhutnf"
  ]

-- | The receiving address /0/i and the change address /1/i of the BIP86
-- account 0
taprootExternalAddr, taprootInternalAddr :: Int -> Address 'Btc
taprootExternalAddr i = testAddress (taprootExternalAddrsText !! i)
taprootInternalAddr i = testAddress (taprootInternalAddrsText !! i)

-- | The key of 'taprootExternalAddr' 0, m\/86'\/0'\/0'\/0\/0 of the test
-- wallet: the internal key of that Taproot output. hw holds no account of
-- this kind, so its owner is another signer.
taprootInternalKey :: SecKey
taprootInternalKey = (prvAt ("m/86'/0'/0'/0/0" :: DerivPath) testMasterKey).key

-- | The transaction with its input signed as the owner of
-- 'taprootExternalAddr' 0 signs the coin there: by the key path, with
-- the sighash given, the signature alone in the witness of the input.
-- The outputs spent are those of every input, in order.
signedByTaprootKey :: [TxOut] -> Int -> SigHash -> Tx 'Btc -> Tx 'Btc
signedByTaprootKey spent i sighash tx = forceRight $ do
  outputKey <- maybe (Left "signedByTaprootKey: no output key") Right (taprootOutputSecKey taprootInternalKey Nothing)
  signTaprootInput tx spent i sighash outputKey

testAccountKey :: XPrvKey
testAccountKey = fromMaybe (error "testAccountKey") $ xPrvImport btc testAccountXPrv

-- | The signing data signed with the account keys of the test wallet, for
-- the fixtures that need a transaction with real signatures
signedByWallet :: TxSignData 'Btc -> TxSignData 'Btc
signedByWallet tsd = fst $ forceRight $ signWalletTx btc tsd testPoolPrvKeys

testAccountPub :: XPubKey
testAccountPub = fromMaybe (error "testAccountPub") $ xPubImport btc testAccountXPub

-- | The private keys of the two accounts of portfolio 0 of the test wallet
-- on Bitcoin, each with its kind, as the signer takes them: m/44'/0'/0'
-- and m/84'/0'/0'
testPoolPrvKeys :: [(AccountKind, XPrvKey)]
testPoolPrvKeys = [(Bip44, testAccountKey), (Bip84, testSegwitAccountKey)]

-- | Their public keys, as a transaction is read against them
testPoolPubKeys :: [(AccountKind, XPubKey)]
testPoolPubKeys = [(Bip44, testAccountPub), (Bip84, testSegwitAccountPub)]

-- | The QR code of the first receiving address of the test wallet, as a
-- terminal draws it. It holds bitcoin:1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj.
-- Two decoders read this drawing, zxing-cpp and OpenCV, and segno encodes
-- the same modules with the same mask.
p2pkhAddressCode :: [Text]
p2pkhAddressCode =
  [ "                                     ",
    "                                     ",
    "    █▀▀▀▀▀█  ▀▄ ▄ ▀█▀█▄ █ █▀▀▀▀▀█    ",
    "    █ ███ █ █▄▄▄█ ▄ ▀▄▀ ▀ █ ███ █    ",
    "    █ ▀▀▀ █ █▀ ▄ ▀▄▄▀▀▄▀▀ █ ▀▀▀ █    ",
    "    ▀▀▀▀▀▀▀ █▄▀ █ █▄█ ▀ █ ▀▀▀▀▀▀▀    ",
    "    ▀ ██▀█▀  ▄▄  █▀▄▄▀▀▀▄ █▀█▀▀▄▄    ",
    "     ▄▀   ▀▄▄▄▄   █▀   ▄▀ ▄▄ █▀▄     ",
    "    █ █▄▀▄▀ █ █ ▀▀██▄█▀ ▄▄▄▄▄▄█ ▄    ",
    "    ▀▀▀█▀▀▀▀▄█ ▄█▀ ▀  ▀▄▀█████▀      ",
    "    █ ▄▀ █▀ █▄▀▀ ▄▀▄▄▀▄▀▄▄ ▄█ ███    ",
    "    █ ██ ▀▀█ ▄█▄▄ ▀▀  ▄▄█  ▀ █ ▄▄    ",
    "    ▀ ▀▀▀ ▀▀█ ▀▄ █▀███▄▄█▀▀▀█▄██▄    ",
    "    █▀▀▀▀▀█ ▄▀▄▄▄▀ █▀▀▀▀█ ▀ █ ▀▄▄    ",
    "    █ ███ █ ██▄█▄  ▀█▀▄▄▀▀▀▀█▀███    ",
    "    █ ▀▀▀ █ ▀▄▄▀▄▄ ██ ▀ ▄▄▄██ ▀█     ",
    "    ▀▀▀▀▀▀▀ ▀     ▀▀▀▀▀▀ ▀  ▀▀▀      ",
    "                                     ",
    "                                     "
  ]

-- | The QR code of the first receiving address of the BIP84 test account.
-- It holds BITCOIN:BC1QYNNYWXCVS9DWUQK8H53XZN9KPEYPRGQEACXWTC, in the
-- alphanumeric mode, and was checked as 'p2pkhAddressCode' was.
p2wpkhAddressCode :: [Text]
p2wpkhAddressCode =
  [ "                                     ",
    "                                     ",
    "    █▀▀▀▀▀█ ▀▄█▄ ▀▀█ █▀   █▀▀▀▀▀█    ",
    "    █ ███ █ ▀▀▀▀█▀ ▄ ▄▄▀▄ █ ███ █    ",
    "    █ ▀▀▀ █ ▄█ █▄▄▄▀▀█▀▀  █ ▀▀▀ █    ",
    "    ▀▀▀▀▀▀▀ ▀ █▄▀▄▀ ▀ █ ▀ ▀▀▀▀▀▀▀    ",
    "    ▀▄█▄▄▄▀▀ █▀█▄▀ ▀▄▀▄ ▀▄ ▀  ▀▄▀    ",
    "    █▄▄  ▀▀  ▄███▀██▀ █▀█ ▀██▀▄██    ",
    "    ▀▄▀▀ ▄▀▀ ▀██▀██▀▄██ ▀▄█▄█▀ ▀     ",
    "     ▄█ ▀█▀ ▀▀ ▄ ▄ ▄██   ▄██  █ █    ",
    "    ▀█ ▄▀ ▀▀▀ ▀▀▀▀ █▄ ▄█▄██ ▀ ▄█     ",
    "    ▀▀█▄▄█▀▄█▀▄█▄▀█▄▀█▀▀▀▄ █ ▄█▀▀    ",
    "    ▀▀▀▀  ▀▀█ ▄▀▀██▄ ██▀█▀▀▀█ ▄▀█    ",
    "    █▀▀▀▀▀█ ▀█▄█ ▄ █▄█ ▄█ ▀ █  █▀    ",
    "    █ ███ █  ▄▀██▀ ▀▀█ █▀█▀▀▀▀██     ",
    "    █ ▀▀▀ █ ▀▀▀█▀  ▀█▄▄   ▀ ▀██▀█    ",
    "    ▀▀▀▀▀▀▀ ▀ ▀ ▀ ▀▀ ▀▀ ▀  ▀   ▀▀    ",
    "                                     ",
    "                                     "
  ]

-- | The external (receiving) addresses /0/0 to /0/9 of the test account
externalAddrsText :: [Text]
externalAddrsText =
  [ "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
    "1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg",
    "1Dg6Kg7kQuyiZz41HRWXKUWKRu6ZyEf1Nr",
    "1yQZuJjA6w7hXpc3C2LRiCv22rKCas7F1",
    "1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx",
    "1MZuimSXigp8oqxkVUvZofqHNtVjdcdAqc",
    "1JReTkpFnsrMqhSEJwUNZXPAyeTo2HQfnE",
    "1Hx9xWAHhcjea5uJnyADktCfcLbuBnRnwA",
    "1HXJhfiD7JFCGMFZnhKRsZxoPF7xDTqWXP",
    "1MZpAt1FofY69B6fzooFxZqe6SdrVrC3Yw"
  ]

-- | The internal (change) addresses /1/0 to /1/9 of the test account
internalAddrsText :: [Text]
internalAddrsText =
  [ "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn",
    "1NqNFsuS7K3dfF8RnAVr9YYCMvJuF9GCn6",
    "1MZNPWwFwy2CqVgWBq6unPWBWrZTQ7WTnr",
    "19XbPiR98wmoJQZ42K8pVMzdCwSXZBh7iz",
    "1Gkn7EsphiaYuv6XXvG4Kyg3LSfqFMeXHX",
    "14VkCGcLkNqUwRMVjpLEyodAhXvzUWLqPM",
    "1PkyVUxPMGTLzUWNFNraMagACA1x3eD4CF",
    "1M2mmDhWTjEuqPfUdaQH6XPsr5i29gx581",
    "184JdZjasQUmNo2AimkbKAW2sxXMF9BAvK",
    "13b1QVnWFRwCrjvhthj4JabpnJ4nyxbBqm"
  ]

externalAddrs, internalAddrs :: [Address 'Btc]
externalAddrs = testAddress <$> externalAddrsText
internalAddrs = testAddress <$> internalAddrsText

-- | Addresses of other wallets
otherAddrs :: [Address 'Btc]
otherAddrs =
  testAddress
    <$> [ "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
          "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ",
          "191J7K3FaXXyM7C9ceSMRsJNF6aWCvvf1Q",
          "1FVnYNLRdR5vQkynApupUez6ZfcDqsLHdj",
          "1PmNJHnbk7Kct5FMqbEVRxqqR2mXVQKK5P",
          "18CaQNcVwzUkE9KvwmMd6a5UWNgqJFEAh1",
          "1M2Cv69B7LRud8su2wdd7HV2i6MrXqzdKP",
          "19xYPmoJ2XV1vJnSkzsrXUJXCgKvPE3ri4",
          "1N2JAKWVFAoKFEUci3tY3kvrGFY6poRgvm",
          "15EANoYyJoo1J51ERdQzNwZCyhEtPfcP8g"
        ]

-- | The external address /0/i, the internal address /1/i, and the i-th
-- address of another wallet
externalAddr, internalAddr, otherAddr :: Int -> Address 'Btc
externalAddr i = externalAddrs !! i
internalAddr i = internalAddrs !! i
otherAddr i = otherAddrs !! i

-- | The address of the same key hash on another network: externalAddr 0,
-- for instance, as a P2PKH address of Bitcoin Cash. The tests that hold
-- the funds of one key on several networks take it.
keyHashOn :: Address a -> Address b
keyHashOn (PubKeyAddress hash) = PubKeyAddress hash
keyHashOn _ = error "keyHashOn: not a P2PKH address"

-- | The address of Bitcoin with the same hash as an address of any
-- network. The specs of whole commands compare the addresses of an answer
-- on any network with those of the test wallet, which are of Bitcoin.
asBitcoin :: Address n -> Address 'Btc
asBitcoin = \case
  PubKeyAddress hash -> PubKeyAddress hash
  ScriptAddress hash -> ScriptAddress hash
  WitnessPubKeyAddress hash -> WitnessPubKeyAddress hash
  WitnessScriptAddress hash -> WitnessScriptAddress hash
  WitnessAddress version bytes | Just addr <- witnessAddress version bytes -> addr
  _ -> error "asBitcoin: an address that Bitcoin Cash alone has"

testAddress :: Text -> Address 'Btc
testAddress = fromMaybe (error "testAddress") . textToAddr

-- | A SegWit address, which Bitcoin writes and Bitcoin Cash cannot: the
-- P2WPKH example of BIP 173
segwitAddr :: Address 'Btc
segwitAddr = testAddress "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"

-- | The key of the first account of the test wallet at /2/7, and its
-- P2PKH address: a path below the account where it has no address, since
-- its addresses are at /0/n and /1/n. A crafted transaction file could
-- pay funds of the account there, where the wallet would never see them.
-- Both were derived with haskoin-core, apart from hw's code.
keyAt27 :: PublicKey
keyAt27 = forceRight (decodeSerial (hexBytes "0355d0e6bcc6e5ebd257b97ea27942a1676b3ac61dedb4e2ce20adb8b84afd4160"))

addrAt27 :: Address 'Btc
addrAt27 = testAddress "1K7GH8Bg5VrS8boE37csWFPKjbvG9GCiaK"

-- | A second wallet, with its fingerprint and the keys of its account 0
testMnemonic2 :: MnemonicPass
testMnemonic2 =
  MnemonicPass
    "boring auction demand filter frog accuse company exchange rely slogan trim typical"
    "correct horse battery staple"

testFingerprintText2 :: Text
testFingerprintText2 = "4435aa1c"

testFingerprint2 :: Fingerprint
testFingerprint2 = forceRight $ textToFingerprint testFingerprintText2

testAccountXPrv2, testAccountXPub2 :: Text
testAccountXPrv2 = "xprv9yXnZpEVdonEtT3strknsAgso5qq1cwRooo6susmzVmB5E2vvNw1KKRBgvwvNLxXdBHnkEN5R5uXi2QDs3tpkoBbL61NE6bnSbcrvH6keGa"
testAccountXPub2 = "xpub6CX8yKmPUBLY6w8LztHoEJdcM7gKR5fHB2ihgJHPYqJ9x2N5TvFFs7jfYCX6So9oYyu6eLDTG5dbQWPncv1PYJtXLJ4cwymhoCpeTEmnZFZ"

-- | The first external address of account 0 of the second wallet, /0/0
externalAddr2Text :: Text
externalAddr2Text = "1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2"

-- | The signature of the message "hello" by the address /0/0 of the test
-- wallet, as signmsg gives it, checked apart from hw with the pure-Python
-- verifier of the message-signing vectors
-- (test/data/message-signing/tools/btc.py): it recovers the key of the
-- address from it
helloSignature :: Text
helloSignature = "IJ6CSrFWDRjgP/CfS+0UTM6ziJ2pil12tGj0xLBzPTEGeN2FipE7Y/tWxGnLliGzRObBxkgxKXQEZEgCmoeWeMo="

-- | The lines of a signed message as signmsg prints it, with the message
-- given and 'helloSignature': the address is the first one of the test
-- wallet, 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, whose key signed "hello".
-- So the block is valid for "hello" alone.
helloSignedBlock :: Text -> [Text]
helloSignedBlock message =
  [ "-----BEGIN BITCOIN SIGNED MESSAGE-----",
    message,
    "-----BEGIN BITCOIN SIGNATURE-----",
    "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
    helloSignature,
    "-----END BITCOIN SIGNATURE-----"
  ]

externalAddr2 :: Address 'Btc
externalAddr2 = testAddress externalAddr2Text

-- | The test wallet on Bitcoin Cash: the public key of its account 0,
-- m/44'/145'/0', and the first external address of that account
testAccountXPubBch :: Text
testAccountXPubBch = "xpub6DXWb36CzdZvWbtSrYQkbxtapXciSuuQYJhtg4ysKAcppi5bjxxHPBNgZRyabXmF1WLotb4wVoqzGB7beYL1SLoHTd4xPCQnFRkXXt2NXTB"

-- | The key of account 0 of the test wallet on the test networks: Bitcoin
-- testnet, Bitcoin Cash testnet and the regtests all use coin type 1 and
-- the tpub prefix, so the text is the same on each of them
testAccountXPubTest :: Text
testAccountXPubTest = "tpubDCEeDpHvZZ49SMZ4VkifyjwqyJjKVFkbJHzhxZJiQgcMa2vnQnMhyXcu1ZZcReuwrprnxVnJsJGro7xdrEABAtK4AGZGqv2r4H7WytWLbPm"

-- | The first receiving address of the bip44 account of portfolio 0 of the
-- test wallet on a test network of Bitcoin, m/44'/1'/0'/0/0. The text is
-- the same on btctest, btctest4 and btcreg: they share the coin type 1,
-- so the key, and the form of their P2PKH addresses. Derived apart from
-- hw with the Python tool of the message-signing vectors.
testnetExternalAddrText :: Text
testnetExternalAddrText = "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"

testnetExternalAddr :: Address 'BtcTest
testnetExternalAddr = fromMaybe (error "testnetExternalAddr") (textToAddr testnetExternalAddrText)

bchExternalAddrText :: Text
bchExternalAddrText = "bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u"

bchExternalAddr :: Address 'Bch
bchExternalAddr = fromMaybe (error "bchExternalAddr") (textToAddr bchExternalAddrText)

-- | A P2PKH address of Bitcoin Cash testnet, whose prefix bchtest is
-- shorter than bitcoincash: the receiving address /0/0 of m/44'/1'/0' of
-- the seed "abandon ... about" with the passphrase TREZOR, from the
-- vectors of test/data/message-signing
bchTestAddr :: Address 'BchTest3
bchTestAddr = fromMaybe (error "bchTestAddr") (textToAddr bchTestAddrText)

-- | The text of 'bchTestAddr'. It reads on bchtest3 and on bchtest4, which
-- share the prefix bchtest, and on no other network.
bchTestAddrText :: Text
bchTestAddrText = "bchtest:qztv0mmm3yscxcvfr93hq3wn63xk50merq7wl5gp3m"

-- | A message signed by the key of 'bchTestAddr', and its signature: the
-- vector hw/bchtest-abandon-trezor/0-0 of
-- test/data/message-signing/hw-regression.json, checked apart from hw
-- with Bitcoin Core and the pure-Python verifier of the vectors
bchTestMessage, bchTestSignature :: Text
bchTestMessage = "The Times 03/Jan/2009 Chancellor on brink of second bailout for banks"
bchTestSignature = "ILNWjYXGHOixt5iBiawVAHWUXQ2QcXjm8XeaiYF+FrzsRV9EPsyYx0xqXG1eBHzu4P7xp79PgHDnp9G+d1c2Oy8="

{- Who watches a sync -}

-- | A watcher with the answers given to what the store reports, in a
-- sentence, and no status line
answeringWith :: (String -> ExceptT Failure m Bool) -> Watcher m
answeringWith answer = Watcher (answer . reportSentence) noStatus

-- | The answers to the question of a scan that reaches its limit: none
-- expected, which fails the scan, or yes, or no
noQuestion, keepLooking, stopLooking :: (Monad m) => Watcher m
noQuestion = answeringWith $ \found -> failWith ("The scan asked a question: " <> found)
keepLooking = answeringWith $ \_ -> return True
stopLooking = answeringWith $ \_ -> return False

-- | Where the steps of what the label names go: each is noted with the
-- label, in the order told
notingSteps :: IORef [(Text, Step)] -> Text -> Tell
notingSteps steps name step = modifyIORef steps (<> [(name, step)])

-- | A status that notes each step with the label of what it is of, in the
-- order told
notingStepsOf :: IORef [(Text, Step)] -> Status
notingStepsOf steps = notingSteps steps . subjectLabel

{- The scripted store -}

-- A store the sync and the commands can be played against without a
-- network, filled with the answers it gives

-- | What the store answers: every list is complete, as the real store's
-- are when asked for everything
data FakeStore n = FakeStore
  { fakeBest :: Store.BlockData n,
    -- | The blocks at each height, for the reorganisation check. Below
    -- the lowest of them, and below the best block, the chain has one
    -- block at each height, the same in every store ('deepBlock').
    fakeBlocks :: [Store.BlockData n],
    -- | The latest blocks, newest first, for the fee rates
    fakeLatestBlocks :: [Store.BlockData n],
    -- | The transactions of the latest blocks, by block hash
    fakeBlockTxs :: [(BlockHash, [Store.Transaction n])],
    -- | Addresses not listed have an empty balance
    fakeBalances :: [Store.Balance n],
    -- | The transactions of each address, newest first
    fakeTxRefs :: [(Address n, [Store.TxRef])],
    fakeTransactions :: [Store.Transaction n],
    fakeUnspents :: [Store.Unspent n],
    -- | Raw transactions by the id the store knows them under. Most stores
    -- here list their payments under made-up ids rather than the hashes
    -- of these raw transactions, which the sync only notices when it
    -- checks which raw transactions it has: 'realPaymentStore' is the one
    -- to use for that.
    fakeRawTransactions :: [(TxHash, Tx n)]
  }

toStore :: FakeStore n -> Store n
toStore fake =
  Store
    { storeHealth = return (),
      storeHealthAgain = return (MempoolGeneration []),
      storeNewsPause = 0,
      storeBestBlock = return fake.fakeBest,
      storeBlocksAtHeights = \heights ->
        return $ concat [if height < lowest then [deepBlock height] else filter ((== height) . (.height)) fake.fakeBlocks | height <- heights],
      storeLatestBlocks = return fake.fakeLatestBlocks,
      storeBlockTransactions = \hash -> return $ fromMaybe [] (lookup hash fake.fakeBlockTxs),
      storeBalances = \addrs ->
        return [fromMaybe (Store.Balance a (Satoshi 0) (Satoshi 0) 0 0 mempty) (find ((== a) . (.address)) fake.fakeBalances) | a <- addrs],
      storeAddressTxs = \addr count ->
        return $ take (fromIntegral count) $ fromMaybe [] $ lookup addr fake.fakeTxRefs,
      storeTransactions = \tids ->
        return $ filter ((`elem` tids) . (.txid)) fake.fakeTransactions,
      storeUnspents = \addrs ->
        return $ filter ((`elem` (Just <$> addrs)) . (.address)) fake.fakeUnspents,
      storeRawTransactions = \tids ->
        return [tx | (tid, tx) <- fake.fakeRawTransactions, tid `elem` tids],
      storePublish = \_ -> return (),
      storeListingPause = 0,
      storeFailed = \_ -> return ()
    }
  where
    lowest = minimum (fake.fakeBest.height : ((.height) <$> fake.fakeBlocks))

-- | The stores of hw, where the network of the store given has it and
-- every other network has the one of the stores given: a command reaches
-- its store through its network
storeAmong :: (HwNetwork a) => Network a -> Store a -> Stores -> Stores
storeAmong at store others = Stores $ \net -> case sameNetwork net at of
  Just Refl -> store
  Nothing -> storeOn others net

-- | The stores of hw, the same fake one on every network: it holds nothing
-- typed by a network, as 'emptyStore'
sameStores :: (forall n. (HwNetwork n) => Store n) -> Stores
sameStores store = Stores (const store)

-- | The stores of hw for a test on one network: the store given there, and
-- an empty one on every other
storesOf :: (HwNetwork n) => Network n -> FakeStore n -> Stores
storesOf net fake = storeAmong net (toStore fake) (sameStores (toStore emptyStore))

-- | The stores of hw for a test on Bitcoin: the store given there, and an
-- empty one on every other network
btcStores :: Store 'Btc -> Stores
btcStores store = storeAmong btc store (sameStores (toStore emptyStore))

-- | The block every fake store has at a height below the blocks it
-- lists: the chain all of them share, far below their best block
deepBlock :: BlockHeight -> Store.BlockData n
deepBlock height = blockAt height 0

-- | A store with nothing in it: no transactions, no coins, no balances
emptyStore :: FakeStore n
emptyStore =
  FakeStore
    { fakeBest = blockAt 800002 1,
      fakeBlocks = [blockAt 800002 1],
      fakeLatestBlocks = [],
      fakeBlockTxs = [],
      fakeBalances = [],
      fakeTxRefs = [],
      fakeTransactions = [],
      fakeUnspents = [],
      fakeRawTransactions = []
    }

{- Health reports of Haskoin Store 4 -}

-- | The health report of a store that is well, on a network named by its
-- code: the checks that a store of a fleet's keeper makes, each passing.
-- Its node answers and sends its messages, its index is at the best header
-- of the node, which came a minute ago, and its mempool holds its node's.
wellReport :: Text -> Store.Health
wellReport net = storeReport net nodeWell blocksWell mempoolWell fleetWell

-- | The health report of a store that is well but for its mempool, which a
-- reorganisation of the chain took transactions out of that it has not
-- had back: @restoring@ of its check @mempool@
restoringReport :: Text -> Store.Health
restoringReport net = storeReport net nodeWell blocksWell (mempoolWith True True True False 0 0 0 60) fleetWell

-- | The health report of a store that is well but for the mempool its
-- fleet shares, which fills again after it was emptied: @rebuilding@ of
-- its check @fleet@
rebuildingReport :: Text -> Store.Health
rebuildingReport net = storeReport net nodeWell blocksWell mempoolWell (fleetWith True False)

-- | The health report of a store that is well, and whose fleet gives the
-- word given for the generation of its mempool, or none
generationReport :: Maybe Text -> Text -> Store.Health
generationReport word net =
  storeReport net nodeWell blocksWell mempoolWell (Store.FleetHealth False True False False word)

-- | The health report of a store whose four checks are as given, with the
-- check of its service in front, in the order a store makes them
storeReport :: Text -> Store.NodeHealth -> Store.BlocksHealth -> Store.MempoolHealth -> Store.FleetHealth -> Store.Health
storeReport net node blocks mempool fleet =
  Store.healthOf
    [ Store.serviceCheck (Store.ServiceHealth "4.0.0" net 1700000000),
      Store.nodeCheck node,
      Store.blocksCheck blocks,
      Store.mempoolCheck mempool,
      Store.fleetCheck fleet
    ]

-- | The node answers its RPC, its messages arrive, it has the chain of the
-- network, and the store follows it
nodeWell :: Store.NodeHealth
nodeWell = Store.NodeHealth True True True Nothing Nothing False

-- | The index at the best header, at height 800000, which is a minute old,
-- where 3 blocks of lag and 4 hours are allowed
blocksWell :: Store.BlocksHealth
blocksWell = Store.BlocksHealth (Just 800000) 800000 3 60 (Just 14400)

-- | The shared mempool holds the node's, has held it once, and nothing is
-- on its way
mempoolWell :: Store.MempoolHealth
mempoolWell = Store.MempoolHealth True True False False 0 0 0 10000 60 1800

-- | The keeper of its fleet, with a mempool that is not filling again, and
-- a node that agrees with the fleet
fleetWell :: Store.FleetHealth
fleetWell = Store.FleetHealth False True False False (Just "5d1f0c8e27ab9346")

-- | The check of the node of a store, with its RPC and its messages as
-- given, which a test makes fail
nodeWith :: Bool -> Bool -> Store.NodeHealth
nodeWith rpc zmq = Store.NodeHealth rpc zmq True Nothing Nothing False

-- | The blocks of a store whose best header is at the given height and
-- the given seconds old, with its index at 800000
blocksWith :: BlockHeight -> Int64 -> Store.BlocksHealth
blocksWith headers age = Store.BlocksHealth (Just headers) 800000 3 age (Just 14400)

-- | The mempool of a store: synced, primed, restoring, dirty, the
-- transactions known, held and waiting, and the seconds since the latest
-- news
mempoolWith :: Bool -> Bool -> Bool -> Bool -> Word32 -> Word32 -> Word32 -> Int64 -> Store.MempoolHealth
mempoolWith synced primed restoring dirty known held waiting age = Store.MempoolHealth synced primed restoring dirty known held waiting 10000 age 1800

-- | The fleet of a store that keeps it: its mempool filling again, and its
-- node in conflict with the fleet's
fleetWith :: Bool -> Bool -> Store.FleetHealth
fleetWith rebuilding conflict = Store.FleetHealth rebuilding True conflict False (Just "5d1f0c8e27ab9346")

{- Health reports of the indexer of hw -}

-- | The health report of the indexer of hw: the check of its service, the
-- checks given, then the check of its wallet, with the count of the
-- addresses it refuses, the height of the index (none before its first
-- block), and, while the index reads blocks that its node has, the node's
-- best block. As the indexer does, the @first-sync@ height is then 0
-- before the first block.
indexerReport :: [Store.Check] -> Integer -> Maybe BlockHeight -> Maybe BlockHeight -> Store.Health
indexerReport checks refused indexed reading =
  Store.healthOf ([Store.serviceCheck (Store.ServiceHealth "1.0.0" "btc" 1700000000)] <> checks <> [wallet])
  where
    wallet = Store.Check Store.Passing "The wallet index answers for every address that it watches." (Store.OtherDetail "wallet" walletData)
    walletData =
      object
        [ "refused-addresses" .= refused,
          "height" .= indexed,
          "first-sync" .= fmap (\node -> object ["height" .= fromMaybe 0 indexed, "node-height" .= node]) reading
        ]

-- | The check of the preparation of the indexer of hw in a first sync,
-- which fails until the sync ends: its node answers, and has given the
-- height of its best header, if it has
firstSyncAt :: Maybe BlockHeight -> Store.Check
firstSyncAt headers = Store.preparationCheck (Store.PreparationHealth Store.PrepareBootstrap True True headers Nothing Nothing Nothing Nothing Nothing)

-- | The answer of a store to its health check, as it goes over the wire
healthAnswer :: Store.Health -> Text
healthAnswer = cs . encode

-- | The store, failing its health check: it is there, and down, as a
-- store that says that it is not ready
unhealthy :: Store n -> Store n
unhealthy store = store {storeHealth = throwError (Unhealthy (Just ServerNotReady) "The store is down")}

-- | The store of a network without a server: its health check says so,
-- which is no failure
withoutServer :: Store n -> Store n
withoutServer store = store {storeHealth = throwError (NoServer "The network has no server")}

-- | The store of bch at the public server, which hw could not reach: its
-- health check says so, as the check of every other network at that
-- server would
unreachableHost :: Store n -> Store n
unreachableHost store = store {storeHealth = throwError (Unreachable (Just ServerDown) "https://api.haskoin.com/bch/" "the connection timed out")}

-- | The store, answering that it did not publish any transaction handed to
-- it, with the message given: what a haskoin-store answers when it can
-- tell that no node will take one
refusingToPublish :: String -> Store n -> Store n
refusingToPublish message store = store {storePublish = \_ -> throwError (NotPublished message)}

-- | The store, never handed the transaction, with the message given: a
-- store that hw could not reach, for instance
failingToPublish :: String -> Store n -> Store n
failingToPublish message store = store {storePublish = \_ -> throwError (PublishFailed (failureSaying message))}

-- | The store, which may have taken a transaction handed to it and gave
-- no answer that says so, with the message given: a store that did not
-- answer in time, for instance
maybePublishing :: String -> Store n -> Store n
maybePublishing message store = store {storePublish = \_ -> throwError (MaybePublished (failureSaying message))}

-- | The store, noting every transaction handed to it for the network
notingPublished :: IORef [Tx n] -> Store n -> Store n
notingPublished published store =
  store
    { storePublish = \tx -> do
        liftIO $ modifyIORef published (<> [tx])
        storePublish store tx
    }

-- | The store, taking every transaction handed to it for the network: it
-- notes each one, as 'notingPublished' does, and lists it from then on, in
-- its mempool, as a store does once its node took a transaction. Without
-- this, a store of the tests says that it took a transaction and never
-- lists it, as a store does when its node refused the transaction in
-- silence.
takingPublished :: IORef [Tx n] -> Store n -> Store n
takingPublished published store =
  (notingPublished published store)
    { storeTransactions = \tids -> do
        listed <- storeTransactions store tids
        taken <- liftIO $ readIORef published
        return $ listed <> [storeTx (txHash tx) (Store.MemRef 0) [] [] 0 | tx <- taken, txHash tx `elem` tids, txHash tx `notElem` map (.txid) listed]
    }

-- | A store whose chain changes while a command asks it: it answers as
-- the first store until the moment of the change, and as the second one
-- from then on. The moment is a question that the function gives, which
-- gets the action that makes the change: 'whenAskedForBalances',
-- 'whenAskedForListings', 'whenAskedForTransactions' or
-- 'whenAskedForCoins'. The change comes just before that question is
-- answered.
changingChain :: forall n. (IO () -> Store n -> Store n) -> Store n -> Store n -> IO (Store n)
changingChain moment old new = do
  changed <- newIORef False
  let now :: ExceptT e IO (Store n)
      now = (\isChanged -> if isChanged then new else old) <$> liftIO (readIORef changed)
  return . moment (writeIORef changed True) $
    old
      { storeHealth = now >>= storeHealth,
        storeHealthAgain = now >>= storeHealthAgain,
        storeBestBlock = now >>= storeBestBlock,
        storeBlocksAtHeights = \heights -> now >>= \store -> storeBlocksAtHeights store heights,
        storeLatestBlocks = now >>= storeLatestBlocks,
        storeBlockTransactions = \hash -> now >>= \store -> storeBlockTransactions store hash,
        storeBalances = \addrs -> now >>= \store -> storeBalances store addrs,
        storeAddressTxs = \addr count -> now >>= \store -> storeAddressTxs store addr count,
        storeTransactions = \tids -> now >>= \store -> storeTransactions store tids,
        storeUnspents = \addrs -> now >>= \store -> storeUnspents store addrs,
        storeRawTransactions = \tids -> now >>= \store -> storeRawTransactions store tids,
        storePublish = \tx -> now >>= \store -> storePublish store tx
      }

-- | The store, with an action run each time it is asked for the balances
-- of addresses, before it answers: the first thing a sync reads of a pool
-- once it checked the chain
whenAskedForBalances :: IO () -> Store n -> Store n
whenAskedForBalances action store = store {storeBalances = \addrs -> liftIO action >> storeBalances store addrs}

-- | The store, with an action run each time it is asked for the
-- transactions of an address, before it answers: a sync asks for them
-- after the balances, for each address that has any
whenAskedForListings :: IO () -> Store n -> Store n
whenAskedForListings action store = store {storeAddressTxs = \addr count -> liftIO action >> storeAddressTxs store addr count}

-- | The store, with an action run each time it is asked for
-- transactions, before it answers: a sync asks for them after the
-- listings of the addresses, and before the coins
whenAskedForTransactions :: IO () -> Store n -> Store n
whenAskedForTransactions action store = store {storeTransactions = \tids -> liftIO action >> storeTransactions store tids}

-- | The store, with an action run each time it is asked for the coins of
-- addresses, before it answers: a sync asks for them after the
-- transactions
whenAskedForCoins :: IO () -> Store n -> Store n
whenAskedForCoins action store = store {storeUnspents = \addrs -> liftIO action >> storeUnspents store addrs}

-- | The store, noting every list of raw transactions it is asked for
notingRawRequests :: IORef [[TxHash]] -> Store n -> Store n
notingRawRequests asked store =
  store
    { storeRawTransactions = \tids -> do
        liftIO $ modifyIORef asked (<> [tids])
        storeRawTransactions store tids
    }

-- | The store, noting every list of transactions it is asked for
notingTxRequests :: IORef [[TxHash]] -> Store n -> Store n
notingTxRequests asked store =
  store
    { storeTransactions = \tids -> do
        liftIO $ modifyIORef asked (<> [tids])
        storeTransactions store tids
    }

-- | The store, noting every list of addresses whose coins it is asked for
notingUnspentRequests :: IORef [[Address n]] -> Store n -> Store n
notingUnspentRequests asked store =
  store
    { storeUnspents = \addrs -> do
        liftIO $ modifyIORef asked (<> [addrs])
        storeUnspents store addrs
    }

-- | The store, noting the heights of every question about its blocks
notingBlockRequests :: IORef [[BlockHeight]] -> Store n -> Store n
notingBlockRequests asked store =
  store
    { storeBlocksAtHeights = \heights -> do
        liftIO $ modifyIORef asked (<> [heights])
        storeBlocksAtHeights store heights
    }

-- | The store, noting every list of addresses whose balances it is asked for
notingBalanceRequests :: IORef [[Address n]] -> Store n -> Store n
notingBalanceRequests asked store =
  store
    { storeBalances = \addrs -> do
        liftIO $ modifyIORef asked (<> [addrs])
        storeBalances store addrs
    }

-- | A block of the main chain, whose hash depends on the nonce
blockAt :: BlockHeight -> Word32 -> Store.BlockData n
blockAt height nonce = blockMinedAt height nonce 1700000000 0

-- | A block of the main chain, whose hash depends on the nonce, mined at
-- the Unix time, holding transactions paying the fees in all
blockMinedAt :: BlockHeight -> Word32 -> Word32 -> Word64 -> Store.BlockData n
blockMinedAt height nonce time fees =
  Store.BlockData
    height
    True
    0
    (BlockHeader 1 (fakeBlockHash 0) (fakeTxHash 0).get time 0x1d00ffff nonce)
    1000
    4000
    []
    (Satoshi 0)
    (Satoshi fees)
    (Satoshi 0)

-- | The balance of an address paid once, holding the amount in one
-- confirmed coin
paidOnce :: Address n -> Word64 -> Store.Balance n
paidOnce addr amount = Store.Balance addr (Satoshi amount) (Satoshi 0) 1 1 (Satoshi amount)

-- | The balance of an address paid once, by a transaction still in the
-- mempool
paidInMempool :: Address n -> Word64 -> Store.Balance n
paidInMempool addr amount = Store.Balance addr (Satoshi 0) (Satoshi amount) 1 1 (Satoshi amount)

-- | The balance of an address that received the amount once and spent it
-- all: two transactions, nothing left
emptied :: Address n -> Word64 -> Store.Balance n
emptied addr amount = Store.Balance addr (Satoshi 0) (Satoshi 0) 0 2 (Satoshi amount)

-- | A transaction of the store paying an amount to one of our addresses,
-- funded by somebody else, with a fee of 1000
incomingTx :: TxHash -> Store.BlockRef -> Address n -> Word64 -> Store.Transaction n
incomingTx tid block addr amount = payoutTx tid block [(addr, amount)]

-- | A transaction of the store paying several addresses, funded by somebody
-- else, with a fee of 1000
payoutTx :: TxHash -> Store.BlockRef -> [(Address n, Word64)] -> Store.Transaction n
payoutTx tid block paid =
  storeTx tid block [inputFrom (fakeTxHash 0xee, 0) (keyHashOn (otherAddr 0)) (sum (snd <$> paid) + 1000)] (uncurry outputTo <$> paid) 1000

-- | A transaction of the store spending one coin of ours, paying the given
-- addresses with a fee of 1000
spendingStoreTx :: TxHash -> Store.BlockRef -> (TxHash, Word32) -> Address n -> [(Address n, Word64)] -> Store.Transaction n
spendingStoreTx tid block spent from paid =
  storeTx tid block [inputFrom spent from (sum (snd <$> paid) + 1000)] (uncurry outputTo <$> paid) 1000

-- | A transaction of the store with the given inputs, outputs and fee,
-- 226 bytes long, at the given block, with no lock time, in version 1 as
-- 'spendingTx' is
storeTx :: TxHash -> Store.BlockRef -> [Store.StoreInput n] -> [Store.StoreOutput n] -> Word64 -> Store.Transaction n
storeTx = storeTxLockedAt 0

-- | 'storeTx', with the lock time given
storeTxLockedAt :: Word32 -> TxHash -> Store.BlockRef -> [Store.StoreInput n] -> [Store.StoreOutput n] -> Word64 -> Store.Transaction n
storeTxLockedAt lockTime tid block inputs outputs fee =
  Store.Transaction
    { Store.block = block,
      Store.version = 1,
      Store.locktime = LockTime lockTime,
      Store.inputs = inputs,
      Store.outputs = outputs,
      Store.deleted = False,
      Store.rbf = False,
      Store.timestamp = 1700000000,
      Store.txid = tid,
      Store.size = 226,
      Store.weight = 904,
      Store.fee = Satoshi fee
    }

-- | An input of the store spending the coin of an address, worth the
-- amount, with the final sequence, as 'spendingTx' writes it
inputFrom :: (TxHash, Word32) -> Address n -> Word64 -> Store.StoreInput n
inputFrom (spentHash, spentIndex) from amount =
  Store.StoreInput (OutPoint spentHash spentIndex) finalSequence BS.empty (addressScript from) (Satoshi amount) [] (Just from)

-- | An output of the store paying an address
outputTo :: Address n -> Word64 -> Store.StoreOutput n
outputTo to amount = Store.StoreOutput (Satoshi amount) (addressScript to) Nothing (Just to)

-- | The same transaction with another time, in seconds since 1970: the
-- store first saw it then, or took it from a block of that time. The
-- transactions above all have the time 1700000000, 'seenTime'.
seenAt :: Word64 -> Store.Transaction n -> Store.Transaction n
seenAt time (Store.Transaction b v l i o d r _ x s w f) =
  Store.Transaction b v l i o d r time x s w f

-- | The same transaction, replaced or dropped: the store keeps it, marked
-- as deleted
replaced :: Store.Transaction n -> Store.Transaction n
replaced (Store.Transaction b v l i o _ r t x s w f) =
  Store.Transaction b v l i o True r t x s w f

-- | The same transaction with one of its outputs spent, as the store
-- reports it: by the given input of another transaction
withSpender :: Word32 -> (TxHash, Word32) -> Store.Transaction n -> Store.Transaction n
withSpender index (spender, input) (Store.Transaction b v l i outputs d r t x s w f) =
  Store.Transaction b v l i (zipWith mark [0 ..] outputs) d r t x s w f
  where
    mark n (Store.StoreOutput value script spent addr)
      | n == index = Store.StoreOutput value script (Just (Store.Spender spender input)) addr
      | otherwise = Store.StoreOutput value script spent addr

{- Bytes -}

-- | The bytes a hexadecimal literal writes
hexBytes :: Text -> BS.ByteString
hexBytes text = fromMaybe (error ("Not hex: " <> cs text)) (decodeHex text)

-- | The signed transaction of the Trezor vector trezor/testnet/one-two-fee
-- of test/data/tx-signing: one P2PKH input, two P2PKH outputs
trezorLegacyTx :: Text
trezorLegacyTx = "0100000001cd3b93f5b24ae190ce5141235091cd93fbb2908e24e5b9ff6776aec11b0e04e5000000006b483045022100eba3bbcbb82ab1ebac88a394e8fb53b0263dadbb3e8072f0a21ee62818c911060220686a9b7f306d028b54a228b5c47cc6c27b1d01a3b0770440bcc64d55d8bace2c0121030e669acac1f280d1ddf441cd2ba5e97417bf2689e4bbec86df4f831bf9f7ffd0ffffffff021023cb01000000001976a91485eb47fe98f349065d6f044e27a4ac541af79ee288aca0bb0d00000000001976a9143d3cca567e00a04819742b21a696a67da796498b88ac00000000"

-- | The signed transaction of the Trezor vector trezor/testnet/native of
-- test/data/tx-signing: one P2WPKH input, a P2SH and a P2WPKH output
trezorNativeTx :: Text
trezorNativeTx = "010000000001019e2123e595e20d6aa2c8d227b2b98c781b8b41fda635756eca0768b8ce8067b30000000000ffffffff02409c00000000000017a9147a55d61848e77ca266e79a39bfc85c580a6426c98750c3000000000000160014cd4ee15090b177f15ed0760d85956d93b5990d5f0247304402200c734ed16a9226162a29133c14fad3565332c60346050ceb9246e73a2fc8485002203463d40cf78eb5cc9718d6617d9f251b987e96cb58525795a507acb9b91696c7012103f60fc56bf7b5326537c7e86e0a63b6cd008eeb87d39af324cee5bcc3424bf4d000000000"

-- | The fingerprint a hexadecimal literal writes
fingerprintOf :: Text -> Fingerprint
fingerprintOf = forceRight . textToFingerprint

-- | The file Bitcoin Core prepared for the test account
-- (test/data/psbt/core/core-prepared.psbt), signed by the test wallet into
-- that file, in base64: the file Bitcoin Core's analyzepsbt finds
-- complete, and whose transaction its testmempoolaccept accepts on the
-- regtest chain the coin is on. Its signed input carries its final
-- script, no derivation record, as a finalizer leaves it, and the path
-- /0/0 of its address in the field of hw. That record was cleared and
-- that field added apart from hw, in the file checked on the chain, and
-- Bitcoin Core 32.1 extracts the same transaction from both. This holds
-- for the two files below as well. See test/data/psbt/README.md.
corePreparedSignedText :: BS.ByteString
corePreparedSignedText = "cHNidP8BAHcCAAAAAZzolVrP9CarlPjUSHujJgVmsHiFB+Mm+Bafv63Mct7+AAAAAAD9////AgDh9QUAAAAAGXapFKvIhl67bbYllWAxY5ddm6o2RjLKiKw2CBAkAQAAABl2qRRFWqUMJmMUF3HrrCCW43gzkRIn1oisAAAAAAX8Amh3AANidGMAAQCHAgAAAAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAP////8DAWYA/////wIA8gUqAQAAABl2qRTIDVUiPi8QYTY63Sp7A2PChb8pjYisAAAAAAAAAAAmaiSqIant4vYcP3HR3v0/qZnfo2lTdVxpBol5mWK0i+vYNpdOjPkAAAAAAQdqRzBEAiAt4w5OLHA+pvdD8Ech2/HZRoxlJ5EQEddAV3jzEPe6tAIgGhnWoPRPsXAT4lNaosniGeLccnAzo++kwH50AovU9p4BIQMvZDcCIlbIVOAJDn1si2XpZgbvf0BTmeDwGHyTCXrA+QX8Amh3AggAAAAAAAAAAAAAIgIDdvLnBkWN11Zzuhm479hC793ZvArkHjEznf/PkXtttusYvFYPlSwAAIAAAACAAAAAgAEAAAAAAAAAAA=="

-- | The file Bitcoin Core prepared for the bip84 account of the test
-- wallet (test/data/psbt/core/core-prepared-segwit.psbt), signed by the
-- test wallet into that file, in base64: the file Bitcoin Core 32.1's
-- analyzepsbt finds complete, and whose transaction its testmempoolaccept
-- accepts on the regtest chain the coin is on, 144 virtual bytes for a
-- fee of 1440. See test/data/psbt/README.md.
coreSegwitPreparedSignedText :: BS.ByteString
coreSegwitPreparedSignedText = "cHNidP8BAHQCAAAAAWc1xfZ0yPv0PUM5wdsglkTvSrW2RVXDC/aJc1pkR9gIAAAAAAD9////AgDh9QUAAAAAGXapFC0S+z6YrxZ3BWxVA/Hx0aMiQAbZiKxgCxAkAQAAABYAFP0l5/X0gP7M5jxDskByzUud0N6hAAAAAAX8Amh3AANidGMAAQCDAgAAAAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAP////8CUQD+////AgDyBSoBAAAAFgAUJOZHGwyBWu4Cx70iYUy2DkgRoBkAAAAAAAAAACZqJKohqe3i9hw/cdHe/T+pmd+jaVN1XGkGiXmZYrSL69g2l06M+QAAAAABAR8A8gUqAQAAABYAFCTmRxsMgVruAse9ImFMtg5IEaAZAQhsAkgwRQIhAOextS4gCOX8iHiGEXf4bEqQo2OlixpAsJf1zIGkwO7mAiA0MlumEVMEGQx8IT9NPcwcRR4Wk4SBnQPmTTWVcH8q4AEhAnZS3vvAmDIdpIXaYXXei4ePQz8NiTNDVSYlyc1Qkz9TBfwCaHcCCAAAAAAAAAAAAAAiAgMSvuVMTQzd0oxq2bXlbxXHLisLmALO0zcJZKa9BYoOChi8Vg+VVAAAgAAAAIAAAACAAQAAAAAAAAAA"

-- | The same, signed into the version 2 file Core writes by default
-- (test/data/psbt/core/core-prepared-v2.psbt): the file above with the
-- fields of version 2, converted apart from hw. Bitcoin Core 32.1's
-- analyzepsbt finds it complete, its finalizepsbt extracts the transaction
-- of the file above, and its testmempoolaccept accepts it.
corePreparedSignedV2Text :: BS.ByteString
corePreparedSignedV2Text = "cHNidP8BAgQCAAAAAQMEAAAAAAEEAQEBBQECAfsEAgAAAAX8Amh3AANidGMAAQCHAgAAAAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAP////8DAWYA/////wIA8gUqAQAAABl2qRTIDVUiPi8QYTY63Sp7A2PChb8pjYisAAAAAAAAAAAmaiSqIant4vYcP3HR3v0/qZnfo2lTdVxpBol5mWK0i+vYNpdOjPkAAAAAAQdqRzBEAiAt4w5OLHA+pvdD8Ech2/HZRoxlJ5EQEddAV3jzEPe6tAIgGhnWoPRPsXAT4lNaosniGeLccnAzo++kwH50AovU9p4BIQMvZDcCIlbIVOAJDn1si2XpZgbvf0BTmeDwGHyTCXrA+QEOIJzolVrP9CarlPjUSHujJgVmsHiFB+Mm+Bafv63Mct7+AQ8EAAAAAAEQBP3///8F/AJodwIIAAAAAAAAAAAAAQMIAOH1BQAAAAABBBl2qRSryIZeu222JZVgMWOXXZuqNkYyyoisACICA3by5wZFjddWc7oZuO/YQu/d2bwK5B4xM53/z5F7bbbrGLxWD5UsAACAAAAAgAAAAIABAAAAAAAAAAEDCDYIECQBAAAAAQQZdqkURVqlDCZjFBdx66wgluN4M5ESJ9aIrAA="

{- Signatures at the edge of the curve -}

-- | Order n of the secp256k1 curve, for the tests that build a signature
-- with r or s outside 1 to n−1, which recovers no key
secp256k1Order :: Integer
secp256k1Order = 0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFEBAAEDCE6AF48A03BBFD25E8CD0364141

-- | A scalar as a signature carries it: 32 bytes, big-endian
toBytes32 :: Integer -> BS.ByteString
toBytes32 i = BS.replicate (32 - BS.length bs) 0 <> bs
  where
    bs = integerToBS (fromInteger i)

{- A backup in shares -}

-- | Three shares of a backup of six, any three of which rebuild it, and its
-- passphrase: a set of the device tests of Trezor's firmware
-- (MNEMONIC_SLIP39_BASIC_20_3of6 in tests/common.py), whose
-- test_passphrase_slip39_basic.py gives the master key and the first
-- testnet address of the seed. The other keys and addresses below were
-- derived from that seed apart from hw, with the SLIP-39 verifier of
-- haskoin-core and the Python tools of test/data/message-signing/tools,
-- which gave back that master key and that address first.
testShares :: [Text]
testShares =
  [ "extra extend academic bishop cricket bundle tofu goat apart victim enlarge program behavior permit course armed jerky faint language modern",
    "extra extend academic acne away best indicate impact square oasis prospect painting voting guest either argue username racism enemy eclipse",
    "extra extend academic arcade born dive legal hush gross briefing talent drug much home firefly toxic analysis idea umbrella slice"
  ]

testSharesPassphrase :: Text
testSharesPassphrase = "TREZOR"

-- | The backup the shares rebuild, which the passphrase decrypts: its
-- bytes are MNEMONIC_SLIP39_BASIC_20_3of6_SECRET of those tests, and the
-- shares carry the identifier 10282, no extendable flag and the iteration
-- exponent 0
testSharesBackup :: EncryptedMasterSecret
testSharesBackup = EncryptedMasterSecret 10282 False 0 (fromMaybe (error "testSharesBackup") (decodeHex "491b795b80fc21ccdf466c0fbc98c8fc"))

-- | The secret of the seed of the shares with their passphrase
testSharesSecret :: SeedSecret
testSharesSecret = SharesSecret testSharesBackup testSharesPassphrase

-- | The master key of the seed of the shares with their passphrase, as the
-- device tests give it, and the fingerprint of the seed
testSharesMasterKey, testSharesFingerprintText :: Text
testSharesMasterKey = "xprv9s21ZrQH143K2pMWi8jrTawHaj16uKk4CSbvo4Zt61tcrmuUDMx2o1Byzcr3saXNGNvHP8zZgXVdJHsXVdzYFPavxvCyaGyGr1WkAYG83ce"
testSharesFingerprintText = "5596eb4d"

-- | The keys of the bip44 account 0 of that seed on Bitcoin's testnet,
-- m/44'/1'/0', and its first two receiving addresses: the first is the
-- address the device tests give
testSharesTestnetXPrv, testSharesTestnetXPub :: Text
testSharesTestnetXPrv = "tprv8fo2vdaeWiGHxEvp1STwjxywEooz5kMp2GJGANWqtqdUqHamGg2boUJktFZGxAbgkz4jEqsrPgHTYC4VwKwgGUrsRdAq8WZtCgjS4PEYnP2"
testSharesTestnetXPub = "tpubDCV553ctf5wxqhxbu68Y9Ne3oqKvF5YibZu3StZ9K7RsfmqXu4rByxvd4MoWSykTqqvgbUEZBHJw9iXfitPge7Mwxg873BUE3as7yF6iWSr"

testSharesTestnetAddrs :: [Text]
testSharesTestnetAddrs = ["mi4HXfRJAqCDyEdet5veunBvXLTKSxpuim", "mzDSttNhCtvkJExSAiz6xksdyEQUuxuDVc"]

-- | The public key of the bip44 account 0 of that seed on Bitcoin,
-- m/44'/0'/0', and its first receiving address
testSharesXPub, testSharesAddr :: Text
testSharesXPub = "xpub6CDgeTHt97zmW24XoYdjH9PVFMUj6qcYAe9SZXMKRKJbvTNeZhutNkQqajLyZrQ9DCqdnGenKhBD6UTrT1nHnoLCfFHkdeX8hDsZx1je6b2"
testSharesAddr = "1NomKAUNnbASwbPuGHmkSVmnrJS5tZeVce"

-- | Shares of a backup of several groups, of the same device tests
-- (MNEMONIC_SLIP39_ADVANCED_20): two groups of four rebuild it. The first
-- share is its group alone; the three others are three of the five shares
-- of another group, which needs three. With the passphrase "TREZOR" the
-- tests give the master key and the first testnet address below.
testGroupShares :: [Text]
testGroupShares =
  [ "eraser senior beard romp adorn nuclear spill corner cradle style ancient family general leader ambition exchange unusual garlic promise voice",
    "eraser senior ceramic snake clay various huge numb argue hesitate auction category timber browser greatest hanger petition script leaf pickup",
    "eraser senior ceramic shaft dynamic become junior wrist silver peasant force math alto coal amazing segment yelp velvet image paces",
    "eraser senior ceramic round column hawk trust auction smug shame alive greatest sheriff living perfect corner chest sled fumes adequate"
  ]

testGroupSharesMasterKey, testGroupSharesTestnetAddr :: Text
testGroupSharesMasterKey = "xprv9s21ZrQH143K3dzDLfeY3cMp23u5vDeFYftu5RPYZPucKc99mNEddU4w99GxdgUGcSfMpVDxhnR1XpJzZNXRN1m6xNgnzFS5MwMP6QyBRKV"
testGroupSharesTestnetAddr = "mkKDUMRR1CcK8eLAzCZAjKnNbCquPoWPxN"

{- Sources of entropy -}

-- | Random bytes, read from /dev/random once, on 2026-10-26: the 64 bytes
-- of a sample of a sound source
goodSample :: BS.ByteString
goodSample =
  BS.pack
    [ 0x5d,
      0x51,
      0x10,
      0x86,
      0xbe,
      0x8b,
      0xbf,
      0x2f,
      0xa3,
      0x2c,
      0xdf,
      0x3d,
      0x16,
      0x77,
      0x94,
      0x68,
      0xa6,
      0x1a,
      0x1b,
      0x48,
      0x20,
      0x21,
      0x40,
      0x18,
      0xc8,
      0x8f,
      0x8e,
      0xa3,
      0x19,
      0xd1,
      0xe5,
      0x5d,
      0xda,
      0x22,
      0x2e,
      0xd6,
      0x6a,
      0xd1,
      0xe3,
      0x98,
      0xe3,
      0x41,
      0xef,
      0xd1,
      0x9b,
      0x01,
      0x6a,
      0xbe,
      0x6d,
      0xc8,
      0x9e,
      0x49,
      0x83,
      0xf4,
      0xe0,
      0xec,
      0xcc,
      0xc9,
      0x6a,
      0x4d,
      0x1c,
      0xd6,
      0x83,
      0x4f
    ]

-- | What hw says before it reads the system
readingSystemMessage :: String
readingSystemMessage = "Reading the entropy of the system, which can take a moment while the system gathers it"

-- | The sources of hw: the entropy of the system, no dice, nothing said
systemSources :: Sources IO
systemSources = Sources {readSystem = systemEntropy, askDice = Nothing, say = \_ -> return ()}

-- | Sources that give out the given entropies in order, named "fixed", with
-- the given dice; what they say and do is noted in the log, a read as
-- "system" and the dice as "dice", each with the number of bytes asked
fixedSources :: IORef [String] -> [BS.ByteString] -> Maybe BS.ByteString -> IO (Sources IO)
fixedSources logged entropies diceM = do
  left <- newIORef entropies
  return
    Sources
      { readSystem = \bytes -> do
          liftIO $ modifyIORef logged (<> ["system " <> show bytes])
          rest <- liftIO $ readIORef left
          case rest of
            [] -> throwError "The fixed entropies ran out"
            entropy : more -> liftIO (writeIORef left more) >> return ("fixed", entropy),
        askDice = fmap (\dice bytes -> liftIO (modifyIORef logged (<> ["dice " <> show bytes])) >> return dice) diceM,
        say = \message -> modifyIORef logged (<> [message])
      }

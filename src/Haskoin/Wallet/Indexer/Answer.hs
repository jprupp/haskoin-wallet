{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | What the commands of the indexer answer: startindexer, stopindexer,
-- indexerstatus, resyncindexer and deleteindexer
-- ("Haskoin.Wallet.Commands.Indexer"). The screen shows it
-- ("Haskoin.Wallet.Cli.PrettyPrinter.Indexer"), and --json writes it, as
-- every answer ("Haskoin.Wallet.Cli.Response").
module Haskoin.Wallet.Indexer.Answer
  ( IndexerAnswer (..),
    Runner (..),
    IndexerStatus (..),
    IndexShown (..),
    ServiceShown (..),
    SyncShown (..),
    indexerAnswerPairs,
    parseIndexerAnswer,
    megabytes,
    gigabytes,
  )
where

import Data.Bytewise.Json (Object, Pair, Parser, Value, object, withObject, (.:), (.=))
import Data.Text (Text)
import Haskoin (BlockHeight)
import Haskoin.Wallet.Config (NetworkHost, hostOfText, hostText)
import Haskoin.Wallet.Network (AnyNetwork, networkNamed)

-- | How the indexer of a network runs on this computer
data Runner
  = -- | as a service of the systemd of the user, which starts it at login
    AsService
  | -- | by the user, who runs this command line in their own way: the
    -- computer has no systemd of the user
    ByHand ![Text]
  deriving (Eq, Show)

-- | The answer of a command of the indexer
data IndexerAnswer
  = -- | What startindexer did on a network: whether it set the index up
    -- now, how the indexer runs, and the key of the network in the
    -- configuration: the server that hw asks about it, or offline
    IndexerStarted !AnyNetwork !Bool !Runner !NetworkHost
  | -- | stopindexer stopped the service of the indexer of the network
    IndexerStopped !AnyNetwork
  | -- | resyncindexer asked for a new first sync, which the start of the
    -- indexer begins, and how the indexer runs: its service started
    -- again, or the user starts it again
    IndexerResync !AnyNetwork !Runner
  | -- | deleteindexer deleted the indexer of the network: the folder and
    -- the bytes it held, and whether hw still asks the indexer about the
    -- network, which now answers nothing
    IndexerDeleted !AnyNetwork !FilePath !Integer !Bool
  | -- | What indexerstatus found, a network after the other
    IndexerStatuses ![IndexerStatus]
  deriving (Eq, Show)

-- | What the folder of an index holds
data IndexShown
  = -- | an index of the accounts, set up
    IndexReady
  | -- | no index: startindexer sets one up
    IndexMissing
  | -- | an index hw cannot run, in the words of the indexer: a whole
    -- index, one of another format, a damaged one
    IndexUnusable !Text
  deriving (Eq, Show)

-- | What runs the indexer of a network
data ServiceShown
  = -- | the computer has no systemd of the user
    NoManager
  | -- | the unit of the indexer is there, but this shell does not reach
    -- the systemd of the user, as a shell of sudo does not
    UnitUnreached
  | -- | systemd has no unit of the indexer
    NoUnit
  | -- | the state of the service, as systemctl is-active says it:
    -- active, activating, deactivating, inactive
    UnitIs !Text
  | -- | the service failed, with its last lines, which say why
    UnitFailed ![Text]
  deriving (Eq, Show)

-- | How far the index has read the chain, as the health check of the
-- indexer says it ("Haskoin.Wallet.Indexer.Health")
data SyncShown
  = -- | A sync runs, the first one or one after a stop: the height of
    -- the newest block that the index has read, none before the first,
    -- and the height of the node's best header, when a check gives it
    SyncRuns !(Maybe BlockHeight) !(Maybe BlockHeight)
  | -- | The index has the node's chain, up to the block of this height,
    -- and follows the node
    SyncEnded !BlockHeight
  deriving (Eq, Show)

-- | The state of the indexer of a network
data IndexerStatus = IndexerStatus
  { network :: !AnyNetwork,
    -- | the folder of its index
    folder :: !FilePath,
    index :: !IndexShown,
    service :: !ServiceShown,
    -- | the key of the network in the configuration: the server that hw
    -- asks about it, this indexer or another, or offline
    asked :: !NetworkHost,
    -- | what its health check says: why it does not answer, or the text
    -- of each check that fails or is degraded, none when it follows the
    -- chain
    health :: !(Either Text [Text]),
    -- | how far its sync is, when it answers with the height of its index
    sync :: !(Maybe SyncShown),
    -- | the addresses it refuses until a new first sync
    refused :: !Integer
  }
  deriving (Eq, Show)

-- | A size on the drive, for the user, in megabytes
megabytes :: Integer -> String
megabytes bytes
  | bytes < 1000000 = "less than 1 MB"
  | otherwise = show (bytes `div` 1000000) <> " MB"

-- | The room an indexer needs on the drive, for the user, in gigabytes
gigabytes :: (Integral a, Show a) => a -> String
gigabytes bytes
  | bytes < 1000000000 = "less than 1 GB"
  | otherwise = show (bytes `div` 1000000000) <> " GB"

-- | The fields of the JSON of an answer
indexerAnswerPairs :: IndexerAnswer -> [Pair]
indexerAnswerPairs = \case
  IndexerStarted net setUp runner askedM ->
    ["action" .= ("started" :: Text), "network" .= net.name, "set-up" .= setUp, "asked" .= hostText askedM] <> runnerPairs runner
  IndexerStopped net -> ["action" .= ("stopped" :: Text), "network" .= net.name]
  IndexerResync net runner -> ["action" .= ("resync" :: Text), "network" .= net.name] <> runnerPairs runner
  IndexerDeleted net dir bytes askedLocal ->
    ["action" .= ("deleted" :: Text), "network" .= net.name, "folder" .= dir, "bytes" .= bytes, "local" .= askedLocal]
  IndexerStatuses statuses -> ["action" .= ("status" :: Text), "indexers" .= (object . statusPairs <$> statuses)]
  where
    runnerPairs :: Runner -> [Pair]
    runnerPairs = \case
      AsService -> ["service" .= True]
      ByHand command -> ["service" .= False, "command" .= command]
    statusPairs :: IndexerStatus -> [Pair]
    statusPairs status =
      [ "network" .= status.network.name,
        "folder" .= status.folder,
        "asked" .= hostText status.asked,
        "refused" .= status.refused
      ]
        <> indexPairs status.index
        <> servicePairs status.service
        <> either (\why -> ["answers" .= False, "why" .= why]) (\failing -> ["answers" .= True, "failing" .= failing]) status.health
        <> ["sync" .= fmap syncValue status.sync]
    syncValue :: SyncShown -> Value
    syncValue = \case
      SyncRuns height chain -> object ["synced" .= False, "height" .= height, "chain" .= chain]
      SyncEnded height -> object ["synced" .= True, "height" .= height]
    indexPairs :: IndexShown -> [Pair]
    indexPairs = \case
      IndexReady -> ["index" .= ("ready" :: Text)]
      IndexMissing -> ["index" .= ("none" :: Text)]
      IndexUnusable why -> ["index" .= ("unusable" :: Text), "index-why" .= why]
    servicePairs :: ServiceShown -> [Pair]
    servicePairs = \case
      NoManager -> ["service" .= ("no-systemd" :: Text)]
      UnitUnreached -> ["service" .= ("unreachable" :: Text)]
      NoUnit -> ["service" .= ("none" :: Text)]
      UnitIs word -> ["service" .= word]
      UnitFailed lines' -> ["service" .= ("failed" :: Text), "last-lines" .= lines']

-- | An answer from the fields of its JSON
parseIndexerAnswer :: Object -> Parser IndexerAnswer
parseIndexerAnswer o =
  o .: "action" >>= \case
    "started" -> IndexerStarted <$> network o <*> o .: "set-up" <*> runner <*> asked o
    "stopped" -> IndexerStopped <$> network o
    "resync" -> IndexerResync <$> network o <*> runner
    "deleted" -> IndexerDeleted <$> network o <*> o .: "folder" <*> o .: "bytes" <*> o .: "local"
    "status" -> IndexerStatuses <$> (mapM (withObject "indexer" status) =<< o .: "indexers")
    other -> fail ("not an answer of the indexer: " <> other)
  where
    runner =
      o .: "service" >>= \case
        True -> return AsService
        False -> ByHand <$> o .: "command"
    status s = do
      shownIndex <-
        (s .: "index" :: Parser Text) >>= \case
          "ready" -> return IndexReady
          "none" -> return IndexMissing
          _ -> IndexUnusable <$> s .: "index-why"
      shownService <-
        (s .: "service" :: Parser Text) >>= \case
          "no-systemd" -> return NoManager
          "unreachable" -> return UnitUnreached
          "none" -> return NoUnit
          "failed" -> UnitFailed <$> s .: "last-lines"
          word -> return (UnitIs word)
      answers <- s .: "answers"
      shownHealth <- if answers then Right <$> s .: "failing" else Left <$> s .: "why"
      shownSync <- traverse syncOf =<< s .: "sync"
      IndexerStatus
        <$> network s
        <*> s .: "folder"
        <*> pure shownIndex
        <*> pure shownService
        <*> asked s
        <*> pure shownHealth
        <*> pure shownSync
        <*> s .: "refused"
    syncOf = withObject "sync" $ \s ->
      s .: "synced" >>= \case
        True -> SyncEnded <$> s .: "height"
        False -> SyncRuns <$> s .: "height" <*> s .: "chain"
    network obj = obj .: "network" >>= maybe (fail "not a network") return . networkNamed
    -- The server in the words of the configuration
    asked obj = obj .: "asked" >>= maybe (fail "not a server") return . hostOfText

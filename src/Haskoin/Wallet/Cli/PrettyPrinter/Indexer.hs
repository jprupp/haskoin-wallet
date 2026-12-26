{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the commands of the indexer answer, for a person: startindexer,
-- stopindexer, indexerstatus, resyncindexer and deleteindexer
-- ("Haskoin.Wallet.Commands.Indexer"). Each answer ends with the next
-- step the user takes, if any, as a command to copy: the indexer runs
-- apart from hw, and hw asks it only once the configuration says so.
module Haskoin.Wallet.Cli.PrettyPrinter.Indexer
  ( indexerAnswerDoc,
  )
where

import Data.List (intersperse)
import Data.String.Conversions (cs)
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.Layout (columns, prose, proseIn, spaced)
import Haskoin.Wallet.Cli.PrettyPrinter.Base (field, styled, text)
import Haskoin.Wallet.Cli.PrettyPrinter.CommandLine (hwLine, metavarWord, optionWord, shellWord)
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Config (NetworkHost (..), Server (..), localHostWord)
import Haskoin.Wallet.Indexer.Answer
import Haskoin.Wallet.Network (AnyNetwork)
import Prettyprinter (Doc, align, annotate, hsep, indent, vcat)

-- | The answer of a command of the indexer
indexerAnswerDoc :: IndexerAnswer -> Doc Style
indexerAnswerDoc = \case
  IndexerStarted net setUp runner asked ->
    paragraphs $
      [proseIn Good ("The indexer of " <> net.name <> " is set up.") | setUp]
        <> [runnerDoc net runner]
        <> [switchDoc net asked | asked /= ServedBy LocalIndexer]
  IndexerStopped net ->
    proseIn Good ("The indexer of " <> net.name <> " stopped. hw startindexer starts it again.")
  IndexerResync net runner ->
    paragraphs
      [ proseIn Good ("The indexer of " <> net.name <> " reads the whole chain again from its next start."),
        runnerDoc net runner
      ]
  IndexerDeleted net folder bytes askedLocal ->
    paragraphs $
      proseIn Good ("Deleted " <> folder <> ", " <> megabytes bytes <> ".")
        : [ vcat
              [ prose ("hw still asks the indexer about " <> net.name <> ", which no longer runs. To give the network a server:"),
                indent 2 (hwLine "setconfig" [optionWord "--host", metavarWord (net.name <> "=URL")])
              ]
          | askedLocal
          ]
  IndexerStatuses [] ->
    vcat
      [ prose "No network has an indexer of hw. To set one up:",
        indent 2 (hwLine "startindexer" [optionWord "--network", metavarWord "NETWORK"])
      ]
  IndexerStatuses statuses -> paragraphs (statusDoc <$> statuses)

-- | How the indexer runs, once started: the service, or the command line
-- the user runs where no systemd of the user is
runnerDoc :: AnyNetwork -> Runner -> Doc Style
runnerDoc net = \case
  AsService ->
    vcat
      [ prose ("The indexer of " <> net.name <> " runs in the background, as a service of systemd. Its first sync takes hours, or days. To see how far it is:"),
        indent 2 (hwLine "indexerstatus" [optionWord "--network", text net.name])
      ]
  ByHand command ->
    vcat
      [ prose "This computer has no systemd of the user. Run the indexer with this command, in your own way, and keep it running:",
        indent 2 (hsep (styled Command . shellWord . cs <$> command))
      ]

-- | How hw comes to ask the indexer about the network, given the key of
-- the network now: another server, or none
switchDoc :: AnyNetwork -> NetworkHost -> Doc Style
switchDoc net asked =
  vcat
    [ prose $ case asked of
        ServedBy (ServerAt address) -> "hw asks " <> cs address <> " about " <> net.name <> " until you switch to the indexer, best once its first sync ends:"
        _ -> "hw asks no server about " <> net.name <> " until you switch to the indexer, best once its first sync ends:",
      indent 2 (hwLine "setconfig" [optionWord "--host", text (net.name <> "=" <> cs localHostWord)])
    ]

-- | The state of the indexer of a network
statusDoc :: IndexerStatus -> Doc Style
statusDoc status =
  vcat $
    styled Heading ("Indexer of " <> status.network.name)
      : ( indent 2
            <$> [ row "Folder" (styled UserText status.folder),
                  row "Index" (indexDoc status.index),
                  row "Service" (serviceDoc status.service)
                ]
              <> lastLinesDoc status.service
              <> [ row "Sync" (syncDoc status.sync),
                   row "Health" healthDoc,
                   row "Asked" askedDoc
                 ]
              <> [row "Refused" (proseIn Waiting (show status.refused <> " addresses, until hw resyncindexer reads the chain again")) | status.refused > 0]
        )
  where
    -- A value that wraps goes on under its first line
    row name doc = field 8 name <> align doc
    healthDoc = case status.health of
      Left why -> proseIn Failure ("no answer: " <> cs why)
      Right [] -> proseIn Good "follows the chain"
      Right failing -> vcat (proseIn Waiting . cs <$> failing)
    askedDoc = case status.asked of
      ServedBy LocalIndexer -> text "hw asks this indexer"
      ServedBy (ServerAt address) -> prose ("hw asks " <> cs address <> ", not this indexer")
      _ -> prose ("no server, so hw does not sync " <> status.network.name)

-- | How far the sync of the index is: a bar in the colour of its state,
-- then the state in words. Red when no sync runs that hw can see: the
-- indexer does not answer, or has read no block yet. Yellow while a sync
-- runs, with the share of the chain read when the indexer gives the
-- height of the chain. Green once the index has the node's chain and
-- follows it.
syncDoc :: Maybe SyncShown -> Doc Style
syncDoc = \case
  Nothing -> barLine Failure 0 "no answer" ""
  Just (SyncEnded height) -> barLine Good barHalves "synced," ("block " <> show height)
  Just (SyncRuns Nothing _) -> barLine Failure 0 "not started" ""
  Just (SyncRuns (Just height) (Just chain)) ->
    let tenths = shareOf height chain 1000
     in barLine Waiting (shareOf height chain barHalves) (show (tenths `div` 10) <> "." <> show (tenths `mod` 10) <> "%,") ("block " <> show height <> " of " <> show chain)
  Just (SyncRuns (Just height) Nothing) -> barLine Waiting 0 "runs," ("block " <> show height)
  where
    -- On a narrow screen, the words go under the bar, then the state
    -- above the heights
    barLine tone halves state rest =
      columns [progressBar tone halves, spaced (styled tone state : [text rest | not (null rest)])]

-- | The share of the chain read, in the parts given: rounded down, and
-- one part short of the whole while the sync runs, so that a sync that
-- has not ended never shows a full bar or 100%
shareOf :: (Integral a) => a -> a -> Int -> Int
shareOf height chain parts
  | chain <= 0 = 0
  | otherwise = min (parts - 1) (fromIntegral ((toInteger height * toInteger parts) `div` toInteger chain))

-- | The halves of a cell in a whole bar: a cell may be half full
barHalves :: Int
barHalves = 2 * barCells

-- | The width of the bar, in columns. It is one piece of its line, which
-- never breaks: on a screen too narrow for it beside the name of its
-- row, it goes on the line below, as any value of a row.
barCells :: Int
barCells = 30

-- | A bar in the colour given, with as many halves of a cell full as
-- given, out of 'barHalves'. A full cell is a heavy line, a half one the
-- left half of it, and the rest a light line: the bar reads the same
-- without colours. Styled, the rest is faint, as an empty square of the
-- logo of the help, but for a bar with nothing full, which is in the
-- colour of its state.
progressBar :: Style -> Int -> Doc Style
progressBar tone halves =
  annotate tone (text (replicate full '━' <> replicate half '╸') <> empty)
  where
    (full, half) = halves `divMod` 2
    empty = (if halves == 0 then id else annotate Muted) (text (replicate (barCells - full - half) '─'))

indexDoc :: IndexShown -> Doc Style
indexDoc = \case
  IndexReady -> text "set up"
  IndexMissing -> proseIn Failure "none: hw startindexer sets one up"
  IndexUnusable why -> proseIn Failure (cs why)

serviceDoc :: ServiceShown -> Doc Style
serviceDoc = \case
  NoManager -> prose "none: this computer has no systemd of the user, so hw runindexer runs it"
  UnitUnreached -> prose "a service of the systemd of the user, which this shell cannot reach"
  NoUnit -> prose "none: hw startindexer starts it"
  UnitIs word
    | word == "active" -> proseIn Good "runs"
    | otherwise -> text (cs word)
  UnitFailed _ -> proseIn Failure "failed, with these last lines:"

-- | The last lines of a service that failed, which say why, under the
-- value of its row
lastLinesDoc :: ServiceShown -> [Doc Style]
lastLinesDoc = \case
  UnitFailed lines' -> [indent 10 (styled UserText (cs line)) | line <- lines', not (Text.null line)]
  _ -> []

-- | Paragraphs, a blank line between two
paragraphs :: [Doc Style] -> Doc Style
paragraphs = vcat . intersperse mempty

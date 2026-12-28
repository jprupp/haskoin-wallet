{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A sync as the events of sync --events
-- ("Haskoin.Wallet.Cli.Events"): each step of
-- "Haskoin.Wallet.Sync.Status" as a progress event, and the question of
-- a scan at its limit as a question event.
--
-- The events say what the status line and the question say on a
-- terminal, in keys a program reads. A pool is named as a row of the
-- answer of sync names it, by its wallet, its portfolio and its network,
-- so that a program sets a step beside the result of its pool. A step
-- and a kind of question are each one word, which stays when the
-- sentences of the terminal change.
--
-- This module is pure. "Haskoin.Wallet.Commands.Sync" watches a sync
-- with it.
module Haskoin.Wallet.Sync.Events
  ( syncProgress,
    scanLimitQuestion,
  )
where

import Data.Bytewise.Json (Pair, (.=))
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.Events (Progress (..), Question (..))
import Haskoin.Wallet.Database.Address (isInternal)
import Haskoin.Wallet.Database.Portfolio (accountRefPairs, placePairs)
import Haskoin.Wallet.Sync (ScanReport (..), ScannedChain (..), scanNotice, scanQuestionWords)
import Haskoin.Wallet.Sync.Status (Step (..), Subject (..), Task (..))

-- | A step of a sync as a progress event, with the pool it is the work
-- of. A first health check is of no pool: it is the work of its network.
--
-- A step of the searches of recover has no event: recover does not take
-- --events, and the type of the steps is the one of both commands.
syncProgress :: Subject -> Step -> Maybe Progress
syncProgress subject = \case
  CheckingHealth net -> Just (Progress "sync" ["network" .= net.name] "checkinghealth" [] False)
  CheckingStore -> Just (ofPool "checkingstore" [] False)
  LookingForAddresses found -> Just (ofPool "lookingforaddresses" ["found" .= found] False)
  Counted task done total -> Just (ofPool (taskWord task) ["done" .= done, "total" .= total] (done == total))
  SendingAgain -> Just (ofPool "sendingagain" [] False)
  LookingAtAccount _ _ -> Nothing
  LookingAtPortfolio _ _ -> Nothing
  where
    ofPool = Progress "sync" (foldMap placePairs subject.subjectPool)

-- | The word of a task in a progress event. It is written out, and not
-- made from the name the status line shows: that name may change, and
-- the word must not.
taskWord :: Task -> Text
taskWord = \case
  ReadingBalances -> "readingbalances"
  ListingTransactions -> "listingtransactions"
  FetchingTransactions -> "fetchingtransactions"
  ReadingCoins -> "readingcoins"
  FetchingRawTransactions -> "fetchingrawtransactions"

-- | The question of a scan that reaches
-- 'Haskoin.Wallet.Database.Address.scanLimit', as a question event: what
-- a person reads before the answer on a terminal, a sentence an item
-- (the report of the store, then 'scanNotice'), and the question.
--
-- Beside the sentences, it names the chain the report is about as the
-- answers name an account, with @internal@ as an address has it, true
-- for the change chain, and under @discovered@ the count of the report:
-- how far the used addresses reach past the addresses the chain has. It
-- is no count of the used ones, since unused addresses may lie between
-- them. It is how many addresses a yes has the sync add so far, used or
-- not, which the answer of sync counts under the same key.
--
-- An empty line is a no on a terminal, so no is the default: the answer
-- that keeps nothing of a report nobody read.
scanLimitQuestion :: ScanReport -> Question
scanLimitQuestion report =
  Question
    { kind = "scanlimit",
      context = Text.pack <$> report.reportSentence : scanNotice,
      question = Text.pack scanQuestionWords,
      answers = ["yes", "no"],
      defaultAnswer = "no",
      about = foldMap chainPairs report.reportChain <> ["discovered" .= report.reportCount]
    }
  where
    chainPairs :: ScannedChain -> [Pair]
    chainPairs chain = accountRefPairs chain.scannedAccount <> ["internal" .= isInternal chain.scannedType]

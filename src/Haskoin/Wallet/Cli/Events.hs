{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | What hw sync --json --events says to the program that runs it, and
-- what the program answers: the events as values, their JSON, the
-- reading of a reply, and how often a count is written.
--
-- A program that runs hw as a child process reads one answer on stdout,
-- at the end. A sync takes a while, and may ask one question, so such a
-- program had nothing to show meanwhile, and no way to put the question
-- to its user: the status line and the question are texts for a person
-- at a terminal. With --events, hw writes on stderr what a person would
-- see there, as lines a program reads: one JSON object a line, whose key
-- @event@ names the kind (the type t'Event'). The program answers a
-- question with one line of JSON on stdin ('replyAnswer'). stdout stays
-- as it is, so the reader of answers does not change.
--
-- A reply that does not read, that names another question, or that gives
-- an answer the question does not list ends the command. The three
-- attempts of a question on a terminal are for a person who mistypes: a
-- program that writes a wrong reply has a fault that a second attempt
-- does not fix. A reply that contradicts itself, with two answers, does
-- not read either ('replyAnswer'). Such an error has no reason, which
-- tells it from a question that the user left
-- ('Haskoin.Wallet.Failure.Cancelled') or answered no to
-- ('Haskoin.Wallet.Failure.Declined').
--
-- This module is pure. "Haskoin.Wallet.Cli.Events.Channel" writes the
-- events and reads the replies, and "Haskoin.Wallet.Sync.Events" makes
-- the events of a sync.
module Haskoin.Wallet.Cli.Events
  ( -- * Events
    Event (..),
    Progress (..),
    Question (..),
    eventLine,

    -- * Replies
    replyAnswer,

    -- * How often a count is written
    Pace,
    startPace,
    paced,
  )
where

import qualified Data.ByteString as BS
import Data.Bytewise.Json (FromJSON (..), Pair, decodeStrict, withObject, (.:), (.=))
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word64)
import Haskoin.Wallet.Failure (Failure, failureSaying)
import Haskoin.Wallet.Keys.MessageSigning (writtenKeys)
import Haskoin.Wallet.Util (encodeJsonLine, quotedText)
import Numeric.Natural (Natural)

{- Events -}

-- | One line of stderr
data Event
  = -- | What the command is doing
    ProgressEvent Progress
  | -- | A sentence that hw writes on stderr for a person, without
    -- --events: a warning of the configuration, or the announcement of a
    -- backup of the database. A program shows it or drops it.
    NoticeEvent Text
  | -- | A question, with its number in the run, from 1: the reply names
    -- it
    QuestionEvent Natural Question
  deriving (Eq, Show)

-- | A step of a command, with how far it is. A command learns its work as
-- it goes, so there is no figure for the whole of it: a percentage would
-- jump backwards.
data Progress = Progress
  { -- | The command, as @sync@
    operation :: Text,
    -- | What the step is the work of, by the keys the answers name it
    -- with: the wallet, the portfolio and the network of a pool, or a
    -- network alone. None for a step of the whole command.
    scope :: [Pair],
    -- | The step, in one word that does not change
    step :: Text,
    -- | What the step counts: how much is done and the total, or how
    -- many were found so far
    figures :: [Pair],
    -- | Whether it is the last count of its step: all is done. It is
    -- written whatever the pace ('paced'), so that a program never shows
    -- a step short of its end.
    closing :: Bool
  }
  deriving (Eq, Show)

-- | A question that a person must answer, which the program puts to its
-- user in its own words or in these
data Question = Question
  { -- | What is asked, in one word that does not change, as @scanlimit@
    kind :: Text,
    -- | What a person reads before the answer, a sentence an item: the
    -- words hw prints before the question on a terminal
    context :: [Text],
    -- | The question, as hw asks it on a terminal
    question :: Text,
    -- | Every answer that a reply may give
    answers :: [Text],
    -- | The answer that an empty line gives on a terminal: the safe one.
    -- A reply must still name its answer.
    defaultAnswer :: Text,
    -- | What the question is about, by the keys the answers name it with
    about :: [Pair]
  }
  deriving (Eq, Show)

-- | An event as the bytes of its line, with the new line: a JSON object
-- whose first key, @event@, names its kind
eventLine :: Event -> BS.ByteString
eventLine = encodeJsonLine . eventFields

-- | The keys of an event, in the order they are written
eventFields :: Event -> [Pair]
eventFields = \case
  ProgressEvent progress ->
    named "progress" <> ["operation" .= progress.operation] <> progress.scope <> ["step" .= progress.step] <> progress.figures
  NoticeEvent text -> named "notice" <> ["text" .= text]
  QuestionEvent number asked ->
    named "question"
      <> [ "id" .= number,
           "kind" .= asked.kind,
           "context" .= asked.context,
           "question" .= asked.question,
           "answers" .= asked.answers,
           "default" .= asked.defaultAnswer
         ]
      <> asked.about
  where
    named :: Text -> [Pair]
    named word = ["event" .= word]

{- Replies -}

-- | A line of stdin, read as the reply to a question
data Reply = Reply
  { -- | The number of the question it answers
    id :: Natural,
    answer :: Text
  }

instance FromJSON Reply where
  parseJSON = withObject "reply" $ \o -> Reply <$> o .: "id" <*> o .: "answer"

-- | The answer that a line of stdin gives to the question with the
-- number, or why the command ends there: the line is no reply, it names
-- another question, or its answer is not one of the question's. An empty
-- answer is none of them: the default of a question is for a person who
-- presses Enter, and a program states its answer.
--
-- A line that gives one of the two keys twice does not read. The decoder
-- keeps one of the values without a word, so a reply that says yes and
-- then no would be taken as a yes. A key that hw does not read may come
-- as often as the program likes.
replyAnswer :: Natural -> Question -> BS.ByteString -> Either Failure Text
replyAnswer number asked line = case decodeStrict line :: Maybe Reply of
  Nothing -> Left (notRead "")
  Just reply
    | Just key <- givenTwice -> Left . notRead $ ", and this one has the key \"" <> key <> "\" more than once"
    | reply.id /= number -> Left . failureSaying $ "The reply is to " <> named reply.id <> ", and the question asked is " <> named number
    | reply.answer `notElem` asked.answers ->
        Left . failureSaying $ "The reply to " <> named number <> " gives the answer " <> Text.unpack (quotedText reply.answer) <> ", and the question takes one of: " <> Text.unpack (Text.intercalate ", " asked.answers)
    | otherwise -> Right reply.answer
  where
    -- The first of the two keys that the line gives more than once
    givenTwice = find (\key -> length (filter (== Text.pack key) (writtenKeys line)) > 1) ["id", "answer"]
    notRead :: String -> Failure
    notRead why = failureSaying $ "The reply to " <> named number <> " could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\"" <> why
    named :: Natural -> String
    named n = "question " <> show n

{- How often a count is written -}

-- | What the bound on the counts of a step goes by: the step that is
-- under way, none before the first event and after a last count, and when
-- a progress event was last written, in whole milliseconds of a clock
-- that never goes back. Whole numbers keep the bound exact: in floating
-- point, 5.1 less 5.0 is below 0.1.
data Pace = Pace
  { underWay :: Maybe (Text, [Pair], Text),
    written :: Word64
  }
  deriving (Eq, Show)

-- | The pace of a run that has told nothing yet
startPace :: Pace
startPace = Pace Nothing 0

-- | Whether a progress event told at the time given, in milliseconds, is
-- written, and the pace after it.
--
-- A step that counts tells every count: a sync of ten thousand addresses
-- tells some hundred a second. A program draws each one, so a count that
-- repeats its step is written when 100 milliseconds have passed since
-- the last event written, ten a second at most. The first event of a
-- step is always written, and so is its last count: the program shows
-- each step that starts, and no step that ended as short of its end. A
-- count left out is lost, which is right: the next one says more.
--
-- A last count ends its step, so the event after it is a first one, of
-- the same step too: a sync that fetches transactions twice in a row
-- starts the second time from 0.
paced :: Word64 -> Progress -> Pace -> (Bool, Pace)
paced now progress pace
  | progress.closing = (True, Pace Nothing now)
  | pace.underWay /= Just stepTold || now - pace.written >= interval = (True, Pace (Just stepTold) now)
  | otherwise = (False, pace)
  where
    stepTold = (progress.operation, progress.scope, progress.step)
    -- In milliseconds: ten counts a second
    interval = 100

{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Writing the events of "Haskoin.Wallet.Cli.Events" on stderr, and
-- reading the reply to a question on stdin: the small part of sync
-- --events that touches the streams.
--
-- An event is written in one piece and at once: the program that reads
-- the lines shows each as it comes, and never finds a part of one. The
-- steps of a sync are told by several threads, so the events of a run
-- pass one at a time (the type t'Channel'): they are written in the order
-- they are told, and the count of a step never goes back.
--
-- A progress event or a notice that cannot be written is dropped, as
-- the status line of a terminal that went away is
-- ("Haskoin.Wallet.Sync.Status"): the sync is one transaction of the
-- database, and a failure here would undo it for the sake of a line that
-- nobody reads. A question that cannot be written fails the command: its
-- answer decides how the sync goes on, and nobody was asked.
module Haskoin.Wallet.Cli.Events.Channel
  ( Channel,
    newChannel,
    tellProgress,
    ask,
    writeNotice,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (IOException, displayException, try)
import Control.Monad (void, when)
import Control.Monad.Except (ExceptT, liftEither, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.Text as Text
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Haskoin.Wallet.Cli.Events (Event (..), Pace, Progress, Question, eventLine, paced, replyAnswer, startPace)
import Haskoin.Wallet.Cli.Prompt (ScriptAnswer, cancelledIn)
import Haskoin.Wallet.Failure (Failure, failWith)
import Numeric.Natural (Natural)
import System.IO (hFlush, stderr, stdin)
import System.IO.Error (isEOFError)

-- | The events of one run, which pass one at a time: what the bound on
-- the counts of a step goes by, and how many questions were asked
newtype Channel = Channel (MVar Told)

-- | What a channel remembers of the events it was told
data Told = Told
  { pace :: Pace,
    questions :: Natural
  }

-- | The channel of a run that has told nothing yet
newChannel :: IO Channel
newChannel = Channel <$> newMVar (Told startPace 0)

-- | Tell a step of the command: it is written at once, unless it repeats
-- the count of its step too soon ('paced')
tellProgress :: Channel -> Progress -> IO ()
tellProgress (Channel told) progress = modifyMVar_ told $ \before -> do
  (due, after) <- (\now -> paced now progress before.pace) <$> milliseconds
  when due $ void (written (ProgressEvent progress))
  return before {pace = after}

-- | The time that the pace goes by ('paced'): whole milliseconds of a
-- clock that never goes back
milliseconds :: IO Word64
milliseconds = (`div` 1000000) <$> getMonotonicTimeNSec

-- | Put a question to the program on stderr, and read its reply, one line
-- of stdin: the answer it gives, one of those the question lists. The
-- question takes the next number of the run, from 1, and one question is
-- open at a time: the command waits here.
--
-- An input that ended cancels the command, as at a question on a
-- terminal, with how the question is answered ('cancelledIn'). A reply
-- that is not one fails the command ('replyAnswer'): there is no second
-- attempt. So does an input that cannot be read, as a directory: thrown
-- on, its error would be a line on stderr that is no event.
ask :: (MonadIO m) => Channel -> ScriptAnswer -> Question -> ExceptT Failure m Text.Text
ask (Channel told) inScript question = do
  (number, asked) <- liftIO . modifyMVar told $ \before -> do
    let number = before.questions + 1
    asked <- written (QuestionEvent number question)
    return (before {questions = number}, (number, asked))
  either (\failure -> failWith ("The question could not be written on stderr. " <> displayException failure)) return asked
  line <- liftIO (try (C8.hGetLine stdin))
  case line of
    Right reply -> liftEither (replyAnswer number question reply)
    Left failure
      | isEOFError failure -> throwError (cancelledIn inScript)
      | otherwise -> failWith ("The reply could not be read on stdin. " <> displayException failure)

-- | Write a sentence for a person as a notice. It goes by no channel: a
-- notice counts for no pace and takes no number, and a line written in
-- one piece never mixes with another. So the warnings of hw become
-- notices from before the configuration is read, when no sync has
-- started yet ('Haskoin.Wallet.Cli.Wrap.warningsThrough').
writeNotice :: String -> IO ()
writeNotice = void . written . NoticeEvent . Text.pack

-- | Write an event on stderr, whole and at once, or why it could not be
-- written
written :: Event -> IO (Either IOException ())
written event = try (BS.hPut stderr (eventLine event) >> hFlush stderr)

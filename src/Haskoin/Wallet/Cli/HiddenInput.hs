{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The terminal of the user while hw reads a secret from it: a mnemonic,
-- a passphrase, the shares of a backup, dice rolls, the private keys of a
-- sweep. Nothing typed or pasted there may show on the screen, answer a
-- later question, or reach the shell once hw has ended. The questions
-- themselves are in "Haskoin.Wallet.Cli.Prompt".
--
-- The terminal is the one of the process, its standard input, and so is
-- what this module keeps about it: nothing else in hw is kept so.
--
-- The echo stays off from the first secret that hw asks for until hw
-- asks a question whose answer is shown, starts a pager, or ends
-- ('hideInput', 'showInput'). hw once turned the echo off for one line
-- at a time. A terminal decides whether to show a byte when it takes the
-- byte in, and it takes in at most 4096 bytes ahead of the program that
-- reads them. So a pasted list of private keys was shown in part: the
-- keys that the terminal took in between two lines, when the echo was
-- back for a moment.
--
-- A terminal keeps what is typed before a program reads it, and gives
-- what hw did not read to the shell when hw ends: the shell shows it,
-- runs it as a command and keeps it in its history. A secret pasted with
-- a line too many would end there. So hw forgets what was typed ahead
-- when it ends, once it has asked for a secret ('forgetTypedSecrets').
--
-- Forgetting is done at one moment, and a long paste is not all there at
-- that moment: the program of the terminal writes it in pieces, and what
-- comes later was shown, answered the next question, or reached the
-- shell. A terminal cannot say that it has nothing more to write. It can
-- say where a paste starts and where it ends: with a bracketed paste,
-- which nearly every terminal of today has, and which shells and editors
-- use. hw asks for it while the input is hidden. The terminal then puts
-- a mark before a paste and one after it ('pasteStart', 'pasteEnd'). hw
-- takes the marks off the lines it reads ('unmarked'), and when it has
-- what it wanted of a paste, it reads the rest up to the mark of the end
-- and drops it (@dropPaste@), where it only discarded what had come.
--
-- A terminal without a bracketed paste ignores the request, and hw does
-- for it what it did before: one discard. The rejected alternatives: to
-- wait until the terminal is silent for a while, which is a guess and a
-- delay for every command that asks for a secret; and to read every key
-- pressed, with a line editor of hw's own in place of the terminal's.
module Haskoin.Wallet.Cli.HiddenInput
  ( hideInput,
    showInput,
    unmarked,
    forgetTypedAhead,
    forgetTypedSecrets,
    pasteStart,
    pasteEnd,
    withoutPasteMarks,
  )
where

import Control.Exception (IOException, bracket_, catch)
import Control.Monad (forM_, unless, when)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import System.Environment (lookupEnv)
import qualified System.IO as IO
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.IO (fdReadBuf, stdError, stdInput)
import System.Posix.Terminal
  ( QueueSelector (InputQueue),
    TerminalMode (EnableEcho, ProcessInput),
    TerminalState (Immediately),
    discardData,
    getTerminalAttributes,
    queryTerminal,
    setTerminalAttributes,
    withMinInput,
    withTime,
    withoutMode,
  )

-- | What hw changed on the terminal to hide what is typed there, and
-- puts back when it shows the input again
data Hidden = Hidden
  { -- | Whether the terminal echoed what was typed before hw hid it
    echoBefore :: !Bool,
    -- | Whether hw asked the terminal to mark its pastes
    pastesMarked :: !Bool,
    -- | Whether the terminal marked the start of a paste, and not yet
    -- its end: more of the paste is to come, or waits to be read
    pasteOpen :: !Bool
  }

-- | How the input of the terminal is hidden now, if it is
hidden :: IORef (Maybe Hidden)
hidden = unsafePerformIO (newIORef Nothing)
{-# NOINLINE hidden #-}

-- | Whether hw asked for a secret on the terminal of the user
secretAsked :: IORef Bool
secretAsked = unsafePerformIO (newIORef False)
{-# NOINLINE secretAsked #-}

-- | Hide what is typed on the terminal from now on: before hw asks for a
-- secret. The echo goes off, and the terminal is asked to mark its
-- pastes. It notes that a secret was asked for, so that hw forgets what
-- was typed ahead when it ends. An input that is no terminal echoes
-- nothing, and is left alone.
hideInput :: IO ()
hideInput = do
  writeIORef secretAsked True
  already <- readIORef hidden
  onTerminal <- queryTerminal stdInput
  when (isNothing already && onTerminal) $ do
    echo <- IO.hGetEcho IO.stdin
    IO.hSetEcho IO.stdin False
    marked <- takesPasteMarks
    when marked $ toTerminal "\ESC[?2004h"
    writeIORef hidden (Just (Hidden echo marked False))

-- | Show what is typed on the terminal again, as it was shown before hw
-- hid it: before a question whose answer the user must see, before a
-- pager, which reads keys, and when hw ends. What is left of a paste is
-- dropped first, with the echo still off, and the terminal is then told
-- to mark its pastes no longer: an answer that is pasted comes as it is.
showInput :: IO ()
showInput = do
  dropPaste
  state <- readIORef hidden
  forM_ state $ \was -> do
    when was.pastesMarked $ toTerminal "\ESC[?2004l"
    IO.hSetEcho IO.stdin was.echoBefore
    writeIORef hidden Nothing

-- | Forget what was typed ahead on the terminal of the user, and that
-- nothing has read yet: once hw has the secret it asked for. The lines of
-- a pasted list that hw does not read would answer its next question. It
-- is the rest of a paste that the terminal marked, up to its end, then
-- what the terminal holds at this moment.
forgetTypedAhead :: IO ()
forgetTypedAhead = dropPaste >> discardTyped

{- A paste that the terminal marks -}

-- | Whether hw asks the terminal to mark its pastes: when it can write
-- the request to it, and the terminal is not one that shows a request it
-- does not know. The request goes to stderr, where the prompts go. A
-- terminal named dumb, or not named, shows every byte, and shells do not
-- ask it either.
takesPasteMarks :: IO Bool
takesPasteMarks = do
  written <- queryTerminal stdError
  name <- lookupEnv "TERM"
  return (written && name `notElem` [Nothing, Just "", Just "dumb"])

-- | Write a request to the terminal, at once. A terminal that is gone,
-- as after a hangup, takes none: hw is ending then, and its end must not
-- fail on it.
toTerminal :: String -> IO ()
toTerminal request = (IO.hPutStr IO.stderr request >> IO.hFlush IO.stderr) `catch` \(_ :: IOException) -> return ()

-- | The mark that a terminal puts before a paste, and the one it puts
-- after it, once a program asked for them
pasteStart, pasteEnd :: BS.ByteString
pasteStart = "\ESC[200~"
pasteEnd = "\ESC[201~"

-- | A line read from a terminal that marks its pastes, without the
-- marks, and whether a paste is open after it, given whether one was
-- before it. A mark is anywhere in a line: a mnemonic pasted on a line
-- has one at each end, and the end of a paste whose last line is whole
-- comes at the start of the next line typed.
withoutPasteMarks :: Bool -> BS.ByteString -> (BS.ByteString, Bool)
withoutPasteMarks open line = case BS.breakSubstring "\ESC[20" line of
  (_, rest) | BS.null rest -> (line, open)
  (before, rest)
    | Just after <- BS.stripPrefix pasteStart rest -> first (before <>) (withoutPasteMarks True after)
    | Just after <- BS.stripPrefix pasteEnd rest -> first (before <>) (withoutPasteMarks False after)
    | otherwise -> first ((before <> BS.take 1 rest) <>) (withoutPasteMarks open (BS.drop 1 rest))

-- | A line that hw read from the terminal while its input was hidden,
-- without the marks of a paste, when hw asked the terminal for them. It
-- notes whether the paste goes on after the line.
unmarked :: BS.ByteString -> IO BS.ByteString
unmarked line = do
  state <- readIORef hidden
  case state of
    Just was | was.pastesMarked -> do
      let (text, open) = withoutPasteMarks was.pasteOpen line
      writeIORef hidden (Just was {pasteOpen = open})
      return text
    _ -> return line

-- | Read what is left of a paste that the terminal marked, up to the mark
-- of its end, and drop it. Nothing is done when no paste is open.
--
-- The terminal gives its input a line at a time, and the mark of the end
-- may be on a line that the user has not ended. So the bytes are read as
-- they come, for this moment only, and the terminal reads lines again
-- afterwards. What came right behind the mark, in the same piece, goes
-- with the paste: it was typed ahead, which hw forgets at these moments.
--
-- hw stops waiting when nothing came for 'quietTenths' tenths of a
-- second. Between two pieces of a paste a terminal takes milliseconds,
-- and one that marked a start marks the end. The limit is for a mark
-- that never comes: an Escape and its five characters typed by hand, or
-- a terminal that failed. hw then does what it does without the marks. A
-- terminal that is gone has nothing left to read.
dropPaste :: IO ()
dropPaste = do
  state <- readIORef hidden
  forM_ state $ \was -> when was.pasteOpen $ do
    readToEnd `catch` \(_ :: IOException) -> return ()
    modifyIORef hidden (fmap (\now -> now {pasteOpen = False}))
  where
    readToEnd = do
      lines' <- getTerminalAttributes stdInput
      let bytes = withTime (withMinInput (lines' `withoutMode` ProcessInput `withoutMode` EnableEcho) 0) 1
      bracket_ (setTerminalAttributes stdInput bytes Immediately) (setTerminalAttributes stdInput lines' Immediately) $
        allocaBytes pieceSize (\piece -> toEnd piece BS.empty quietTenths)
    pieceSize = 4096
    -- The end of what came so far, where a mark cut in two would be
    toEnd :: Ptr () -> BS.ByteString -> Int -> IO ()
    toEnd piece before quiet = when (quiet > 0) $ do
      -- A read of a tenth of a second at most; a terminal that is gone
      -- fails it, which ends the wait as silence does
      count <- fdReadBuf stdInput (castPtr piece) (fromIntegral pieceSize) `catch` \(_ :: IOException) -> return 0
      if count == 0
        then toEnd piece before (quiet - 1)
        else do
          came <- BS.packCStringLen (castPtr piece, fromIntegral count)
          let seen = before <> came
          unless (pasteEnd `BS.isInfixOf` seen) $
            toEnd piece (BS.takeEnd (BS.length pasteEnd - 1) seen) quietTenths

-- | How long hw waits for more of a paste when nothing comes, in tenths
-- of a second: two seconds
quietTenths :: Int
quietTenths = 20

-- | Forget what was typed ahead on the terminal of the user, when hw asked
-- for a secret there, and show its input again: hw runs this as it ends,
-- whether it failed or not. A command that asked for no secret leaves
-- what was typed ahead to the shell, as a user who types the next command
-- while hw works expects.
forgetTypedSecrets :: IO ()
forgetTypedSecrets = do
  asked <- readIORef secretAsked
  -- While the echo is still off: what comes in between the two steps is
  -- then not shown
  when asked forgetTypedAhead
  showInput

-- | Discard the input that the terminal of the user holds and that
-- nothing has read yet. An input that is no terminal is left alone: a
-- pipe holds what a script wrote for hw.
discardTyped :: IO ()
discardTyped = do
  onTerminal <- queryTerminal stdInput
  when onTerminal $ discardData stdInput InputQueue

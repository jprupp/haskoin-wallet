{-# LANGUAGE OverloadedRecordDot #-}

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
module Haskoin.Wallet.Cli.HiddenInput
  ( hideInput,
    showInput,
    forgetTypedAhead,
    forgetTypedSecrets,
  )
where

import Control.Monad (forM_, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import qualified System.IO as IO
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.IO (stdInput)
import System.Posix.Terminal (QueueSelector (InputQueue), discardData, queryTerminal)

-- | What hw changed on the terminal to hide what is typed there, and
-- puts back when it shows the input again
newtype Hidden = Hidden
  { -- | Whether the terminal echoed what was typed before hw hid it
    echoBefore :: Bool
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
-- secret. It notes that a secret was asked for, so that hw forgets what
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
    writeIORef hidden (Just (Hidden echo))

-- | Show what is typed on the terminal again, as it was shown before hw
-- hid it: before a question whose answer the user must see, before a
-- pager, which reads keys, and when hw ends.
showInput :: IO ()
showInput = do
  state <- readIORef hidden
  forM_ state $ \was -> do
    IO.hSetEcho IO.stdin was.echoBefore
    writeIORef hidden Nothing

-- | Forget what was typed ahead on the terminal of the user, and that
-- nothing has read yet: once hw has the secret it asked for. The lines of
-- a pasted list that hw does not read would answer its next question.
forgetTypedAhead :: IO ()
forgetTypedAhead = discardTyped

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
  when asked discardTyped
  showInput

-- | Discard the input that the terminal of the user holds and that
-- nothing has read yet. An input that is no terminal is left alone: a
-- pipe holds what a script wrote for hw.
discardTyped :: IO ()
discardTyped = do
  onTerminal <- queryTerminal stdInput
  when onTerminal $ discardData stdInput InputQueue

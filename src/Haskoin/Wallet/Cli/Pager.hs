{-# LANGUAGE ScopedTypeVariables #-}

-- | The pager a listing or a help goes through on a terminal, as git
-- shows a log: less, unless HW_PAGER or PAGER names another one. The environment
-- names the pager, as it does for git and for man, and the configuration
-- file has no key for it: a user who wants another pager for hw alone
-- sets HW_PAGER where the shell starts. less quits by itself when the listing fits on the screen,
-- shows the colours and leaves the listing on the screen when it quits
-- (-F, -R and -X). The options of a LESS that the user set come after
-- those of hw, and still apply ('lessWith'). It keeps each
-- row of a table on one line of the screen (-S), and a table of one
-- section taller than the screen also keeps its title and its header on
-- the screen. The lines of the other views wrap: hw laid
-- them out for the width of the screen ('lessOptions'). A listing goes
-- out as it is when stdout is not a terminal, with --no-pager, and when
-- the pager named is empty or cat.
--
-- The pager reads a pipe, which has no width. hw lays the listing out
-- for the width of the terminal the pager shows it on ('withPager').
--
-- A help goes through the pager for the same reason as a listing. The
-- help of a command such as preparetx is several screens long, and
-- without a pager the terminal shows its end first. A help that fits on
-- the screen is printed as it is, since less then quits by itself. The
-- lines of a help wrap ('lessOptions'). A help shown as a failure, that
-- of a command typed without its arguments, is printed on stderr. The
-- pager then prints on stderr too ('pagedOn').
--
-- The pager starts with the first chunk of the listing, not before it: how
-- less shows a table depends on how tall the table is ('tableShown').
--
-- A view that a command shows before it asks for a secret or an answer,
-- as the transaction send is about to sign, goes through the pager too
-- when it is taller than the terminal ('showBeforeQuestion'). A payment
-- that spends 60 coins is 70 lines, and the question came below them
-- with the amount, the fee and the first addresses scrolled away: the
-- user answered about a transaction no longer on the screen. In the
-- pager, the view opens at its first line, and the question comes when
-- the user quits it.
module Haskoin.Wallet.Cli.Pager
  ( Paged (..),
    Shown (..),
    lessOptions,
    lessWith,
    pagedBeforeQuestion,
    showBeforeQuestion,
    pagerCommand,
    pagerNamed,
    readLessVersion,
    tableShown,
    withPager,
    writeDoc,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, catch, finally, throwIO, try)
import Control.Monad (void)
import Data.Char (isDigit, isSpace)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import GHC.IO.Exception (IOErrorType (ResourceVanished))
import Haskoin.Wallet.Cli.HiddenInput (showInput)
import Haskoin.Wallet.Cli.Style (Output, Style, outputOf, putDocWithin, renderWithin)
import Haskoin.Wallet.Cli.Wrap (screenRowsOf, screenWidthOf, warn)
import Numeric.Natural (Natural)
import Prettyprinter (Doc)
import System.Directory (findExecutable)
import System.Environment (getEnvironment, lookupEnv)
import System.FilePath (takeFileName)
import System.IO (Handle, hClose, hFlush, hIsTerminalDevice, stderr, stdin, stdout)
import System.IO.Error (ioeGetErrorType)
import System.Posix.Signals (Handler (Ignore), installHandler, sigINT)
import System.Process (CreateProcess (env, std_in, std_out), ProcessHandle, StdStream (CreatePipe, Inherit, UseHandle), createProcess, readProcess, shell, waitForProcess)
import Text.Read (readMaybe)

-- | What goes through the pager: the stream hw would print it on, and
-- what to call it in a message, such as "listing" or "help". The pager
-- prints on that stream in its turn. A listing goes to stdout. A help
-- goes to stdout when the user asked for it, and to stderr when it is
-- shown as a failure.
data Paged = Paged
  { pagedOn :: !Handle,
    pagedName :: !String,
    -- | Whether less runs with LESSSECURE, which turns off its commands
    -- that run a shell, open an editor or write a file. It is on for a
    -- view shown before a secret: keys typed too early, such as a
    -- mnemonic pasted while the pager is still open, are commands to
    -- less, and must do no more than move the view.
    pagedSecure :: !Bool
  }

-- | The pager to pipe what is printed on the stream through, or none:
-- with --no-pager, when the stream is not a terminal, or when the pager
-- named is none
pagerCommand :: Handle -> Bool -> IO (Maybe String)
pagerCommand stream noPager = do
  terminal <- hIsTerminalDevice stream
  hwPager <- lookupEnv "HW_PAGER"
  pager <- lookupEnv "PAGER"
  return $
    if noPager || not terminal
      then Nothing
      else pagerNamed hwPager pager

-- | The pager named by HW_PAGER or PAGER, the first of them set, or less
-- when none is. None when the name is empty or cat.
pagerNamed :: Maybe String -> Maybe String -> Maybe String
pagerNamed hwPager pager =
  case words named of
    [] -> Nothing
    ["cat"] -> Nothing
    _ -> Just named
  where
    named = fromMaybe "less" (hwPager <|> pager)

-- | What a listing shows, which tells less how to show it: the rows of a
-- table that fits on the screen, or of several sections, which scroll
-- together; the rows of a table taller than the screen, which the user
-- scrolls under its first lines, as many as given: the title of its
-- section and its header; or lines that wrap at the edge of the screen,
-- those of a compact or a verbose view
-- ('Haskoin.Wallet.Cli.Command.wrapsLines') and those of a help
data Shown = Lines | TallTable !Int | WrappedLines
  deriving (Eq, Show)

-- | How less shows a table of the lines given, the first of which, as
-- many as given, are its title and its header, on a screen of the rows
-- given if known. less keeps the last row of the screen for its prompt,
-- so a table of as many lines as the screen has rows is taller than the
-- screen. A screen of unknown height counts as tall enough: the header
-- then scrolls with the rows, but a short table still closes by itself.
tableShown :: Maybe Int -> Int -> Int -> Shown
tableShown screenRows tableLines headLines
  | maybe False (tableLines >=) screenRows = TallTable headLines
  | otherwise = Lines

-- | Run the action with a function that writes a document of the listing
-- or of the help where the terminal takes it, and tells whether the
-- reader still reads ('writeDoc'): on the input of the pager, or on the
-- stream of what is paged when there is none. The pager starts at the
-- first document, with the options for what the function given says it
-- shows, and is waited for after the action, as long as the user reads.
-- Ctrl-C then goes to the pager, which handles it; hw ignores it
-- meanwhile. A pager that is not installed is reported on stderr, and the
-- listing or the help is printed without one. So is a pager that cannot
-- be looked for, in an environment without PATH (@pagerProgram@).
withPager :: Paged -> Maybe String -> (Doc Style -> IO Shown) -> ((Doc Style -> IO Bool) -> IO a) -> IO a
withPager paged pagerM shownOf action = do
  let stream = pagedOn paged
  output <- outputOf stream
  -- The screen is that of the stream, with a pager too: the pager prints
  -- on it what hw lays out
  width <- screenWidthOf stream
  case pagerM of
    Nothing -> action (writeDoc width stream output)
    Just command -> do
      installed <- case words command of
        program : _ -> pagerProgram program
        [] -> return Nothing
      case installed of
        Nothing -> do
          warn $ "The pager " <> command <> " was not found. The " <> pagedName paged <> " is printed without one."
          action (writeDoc width stream output)
        Just _ -> pipedThrough paged command shownOf width output action

-- | Show on stderr a view that a command prints before it asks for a
-- secret or an answer: through the pager when the view is taller than
-- the terminal and a person answers ('pagedBeforeQuestion'), unless
-- --no-pager was given, as the argument says. Otherwise it is printed as
-- it is, as before: a script, a pipe and a test see no pager. On stderr,
-- as the question, to keep the answer of --json clean.
--
-- The lines wrap, as those of a verbose view of a listing do.
showBeforeQuestion :: Bool -> Doc Style -> IO ()
showBeforeQuestion noPager doc = do
  typed <- hIsTerminalDevice stdin
  rows <- screenRowsOf stderr
  width <- screenWidthOf stderr
  pager <- pagerCommand stderr noPager
  let viewLines = length (lines (renderWithin width doc))
      through = if pagedBeforeQuestion typed rows viewLines then pager else Nothing
  void $ withPager (Paged stderr "view" True) through (const (return WrappedLines)) ($ doc)

-- | Whether a view shown before a question goes through the pager, given
-- whether the answer is typed on a terminal, the rows of the screen if
-- known, and the lines of the view.
--
-- It does when the view takes as many lines as the screen has rows: the
-- question comes below it, so its first line is then off the screen. A
-- view that fits is printed as it is: starting a pager before every
-- secret, for less to quit at once, would add a program to the most
-- sensitive step for nothing. So is a view on a screen of unknown
-- height. When the answers come from a pipe or a file, nobody reads the
-- view before they are given, and a pager would wait for a key that a
-- script never presses.
pagedBeforeQuestion :: Bool -> Maybe Int -> Int -> Bool
pagedBeforeQuestion typed screenRows viewLines = typed && maybe False (viewLines >=) screenRows

-- | The program of a pager command, found on the PATH as the shell finds
-- it, or none. findExecutable fails when the environment has no PATH, as
-- env -i leaves it: the pager then counts as not found, and the listing is
-- still shown, rather than lost to the failure.
pagerProgram :: String -> IO (Maybe FilePath)
pagerProgram program = do
  found <- try (findExecutable program) :: IO (Either IOException (Maybe FilePath))
  return (either (const Nothing) id found)

-- | A pager running: its input, its process, and what hw did on Ctrl-C
-- before it started
data Running = Running !Handle !ProcessHandle !Handler

-- | Run the action with a function that writes on the input of the pager
-- command, which starts at the first document written and prints on the
-- stream, then wait for the pager
pipedThrough :: Paged -> String -> (Doc Style -> IO Shown) -> Maybe Int -> Output -> ((Doc Style -> IO Bool) -> IO a) -> IO a
pipedThrough paged command shownOf width output action = do
  started <- newIORef Nothing
  let write doc = do
        running <- readIORef started
        Running input _ _ <- case running of
          Just pager -> return pager
          Nothing -> do
            pager <- startPager paged command =<< shownOf doc
            writeIORef started (Just pager)
            return pager
        writeDoc width input output doc
  action write `finally` (mapM_ stopPager =<< readIORef started)

-- | Start the pager command, which the shell runs, with the options of
-- less for what the listing shows, in LESS ('lessWith').
--
-- The pager prints on the stream given, the one hw would print on
-- without it. A pager prints on its stdout, which it gets from hw. For a
-- help shown as a failure, the stream is stderr, so the pager gets stderr
-- as its stdout. The help would otherwise land in the file of
-- hw preparetx > file, where stdout goes.
--
-- The pager reads the keys of the user. When hw hid the input of the
-- terminal for a secret asked before, it shows it again first
-- ("Haskoin.Wallet.Cli.HiddenInput").
startPager :: Paged -> String -> Shown -> IO Running
startPager paged command shown = do
  showInput
  let stream = pagedOn paged
  environment <- securedFor paged <$> getEnvironment
  -- Only a tall table asks, and only less: --header depends on its
  -- version
  version <- case shown of
    TallTable _ -> lessVersion command
    _ -> return Nothing
  let withLess = ("LESS", lessWith (lookup "LESS" environment) (lessOptions shown version)) : filter ((/= "LESS") . fst) environment
  let pagerOutput = if stream == stdout then Inherit else UseHandle stream
  (inputM, _, _, pager) <- createProcess (shell command) {std_in = CreatePipe, std_out = pagerOutput, env = Just withLess}
  input <- maybe (ioError (userError "The pager has no input")) return inputM
  previous <- installHandler sigINT Ignore Nothing
  return (Running input pager previous)

-- | The environment of the pager: as it is, or with LESSSECURE set for
-- what is paged before a secret ('pagedSecure')
securedFor :: Paged -> [(String, String)] -> [(String, String)]
securedFor paged environment
  | pagedSecure paged = ("LESSSECURE", "1") : filter ((/= "LESSSECURE") . fst) environment
  | otherwise = environment

-- | Close the input of the pager and wait for the user to quit it
stopPager :: Running -> IO ()
stopPager (Running input pager previous) = do
  -- The pager may be gone already, with its input closed
  hClose input `catch` \(_ :: IOException) -> return ()
  _ <- waitForProcess pager
  void (installHandler sigINT previous Nothing)

-- | What hw sets LESS to: the options of the user, if LESS is set, after
-- those of hw given second. less reads LESS from left to right, so every
-- option of the user still applies, and one that the user turns off, as
-- -+S does, wins over the same option of hw.
--
-- hw once left a LESS of the user as it was, as git does. A LESS without
-- R, such as -i for a search that ignores case, then showed every colour
-- as its escape code, and one without F kept a listing of four lines on
-- the screen until q. The options go in LESS and not on the command line
-- of the pager: the pager may be another program than less, which would
-- refuse them.
lessWith :: Maybe String -> String -> String
lessWith user own = case user of
  Just options | not (all isSpace options) -> own <> " " <> options
  _ -> own

-- | The options hw gives less in LESS, given the version of less if
-- known. The first three are those git gives it: quit when the listing
-- fits on the screen (-F), show the colours (-R), and leave the listing
-- on the screen when less quits (-X).
--
-- A table also keeps each row on one line of the screen, cut at its
-- edge, the arrow keys scrolling it sideways (-S). Its rows are under a
-- header, and a row that wrapped would go on at the first column of the
-- screen and break the columns. A table is often wider than the screen.
-- less marks a row it cut with a > at the edge of the screen, and then
-- stays open, so that the user can scroll to the rest of it. git once
-- gave -S too, and dropped it as a matter of taste: a line it cuts, such
-- as a long line of a diff, hides text until the user scrolls.
--
-- The lines of a compact or a verbose view wrap (no -S). hw lays these
-- views out for the width of the screen
-- ("Haskoin.Wallet.Cli.PrettyPrinter.Base"), so a line wider than the
-- screen holds one piece wider than it: an address on a narrow screen, a
-- long label, the output descriptor of an account, 111 columns or more,
-- which the user copies into another wallet. Cut at the edge of the
-- screen, such a piece could not be read or copied, and less would stay
-- open on every such listing, however short. Without -S, less leaves the
-- wrapping to the terminal, which then copies the line whole, and quits
-- by itself when the listing fits.
--
-- The lines of a help wrap too. A help is sentences, which hw wraps at
-- the width of the screen, and command lines to copy, which stay whole.
--
-- From less 608 on, the first lines of a table taller than the screen
-- stay at the top of the screen as the rows scroll: the line of headings
-- and the line under it (--header=2), below the title of the section
-- when it has one (--header=3). A table that fits gets no --header: with it,
-- less never quits by itself, even with -F, and the user would have to
-- quit every short table. An older less would refuse --header with a
-- warning above the table, and so would one whose version hw cannot tell.
lessOptions :: Shown -> Maybe Natural -> String
lessOptions Lines _ = "FRXS"
lessOptions WrappedLines _ = "FRX"
lessOptions (TallTable headLines) version
  | maybe False (>= 608) version = "FRXS --header=" <> show headLines
  | otherwise = "FRXS"

-- | The version of less, as the first line of less --version gives it:
-- 668 for "less 668 (GNU regular expressions)". None for what another
-- program prints.
readLessVersion :: String -> Maybe Natural
readLessVersion printed = case words printed of
  "less" : number : _ -> readMaybe (takeWhile isDigit number)
  _ -> Nothing

-- | The version of the less a pager command runs, by asking it. None when
-- the command runs another program, or when less does not answer.
lessVersion :: String -> IO (Maybe Natural)
lessVersion command = case words command of
  program : _ | takeFileName program == "less" -> do
    printed <- try (readProcess program ["--version"] "") :: IO (Either IOException String)
    return (either (const Nothing) readLessVersion printed)
  _ -> return Nothing

-- | Write the document on the handle, laid out for a screen of the width
-- given, or for no screen, styled or plain, and send it on to the reader. False once the reader is gone: the pager when the user quits
-- it before the end of the listing, or the command the listing is piped
-- to when it stops reading. There is nothing left to write for.
writeDoc :: Maybe Int -> Handle -> Output -> Doc Style -> IO Bool
writeDoc width h output doc = do
  written <- try (putDocWithin width h output doc >> hFlush h) :: IO (Either IOException ())
  case written of
    Right () -> return True
    Left e
      | ioeGetErrorType e == ResourceVanished -> return False
      | otherwise -> throwIO e

{-# LANGUAGE OverloadedRecordDot #-}

-- | Running the command line of a program: show its help when asked, or
-- have optparse-applicative parse the arguments, and report what is wrong
-- with them. The help is shown before anything is parsed. -h or --help
-- anywhere before a -- shows the help of the command named first, or of
-- the program when none is. A command line without arguments shows the
-- help of the program too: whoever types the name alone asks what the
-- program does, and makes no mistake, so that help is an answer, on the
-- output and with success, as the one --help asks for. --version before
-- a -- shows the version of the program, when no command is named.
--
-- On a terminal, a help goes through the pager, as a listing does
-- ("Haskoin.Wallet.Cli.Pager"). Some helps are several screens long, and
-- the pager shows them from their first line. This holds for every help:
-- the one --help asks for, and the one shown as a failure when a command
-- is typed without its arguments. The option that turns the pager off
-- does so for a help too ('pagerOff'). The version and the report of a
-- command line that cannot be parsed are a few lines, and are printed as
-- they are.
module Haskoin.Wallet.Cli.Parser.Run
  ( runProgram,
    Request (..),
    requestOf,
    pagerOff,
    commandWord,
    commandNamed,
    optionsAlone,
  )
where

import Control.Applicative (empty, (<|>))
import Data.Char (isAlpha, isSpace)
import Data.List (find, isPrefixOf, isSuffixOf, nubBy, stripPrefix)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Haskoin.Wallet.Cli.Pager (Paged (..), Shown (..), pagerCommand, withPager)
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Completion
import Haskoin.Wallet.Cli.Parser.Help
import Haskoin.Wallet.Cli.Style (Output, Style, outputOf, putDoc)
import qualified Options.Applicative as O
import Options.Applicative.Help (stringChunk)
import Prettyprinter (Doc, pretty)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.IO (Handle, stderr, stdout)

-- | Parse the command line of the program: the command, and the options
-- that go with any command. A request for help or for the version, a
-- command typed alone that needs arguments, and a command line that
-- cannot be parsed print what they have to, and leave.
--
-- A help asked for a word that names no command is parsed instead, so
-- the word is refused as without --help: hw nosuch --help printed the
-- help of the program, and exited with success.
runProgram :: Program cmd opts -> IO (cmd, opts)
runProgram program = do
  args <- getArgs
  case requestOf (programValueOptions program) args of
    HelpOf (Just word) | isNothing (commandNamed program word) -> parse args
    HelpOf word -> leaveWithHelp args stdout ExitSuccess (helpOf word)
    Version -> leave stdout ExitSuccess (const (pretty program.version))
    BashScript name -> putStr (bashScript program.name name) >> exitSuccess
    FishScript name -> putStr (fishScript program.name name) >> exitSuccess
    Parse -> parse args
  where
    helpOf word output = case word >>= commandNamed program of
      Just c -> commandHelp program c
      Nothing -> programHelp output program

    parse args =
      case O.execParserPure parserPrefs (programInfo program) parsedArgs of
        O.Success result -> return result
        -- The shell asked what completes a word, or for the script of zsh
        -- or fish: optparse-applicative answers, and hw leaves
        O.CompletionInvoked completion -> do
          answer <- O.execCompletion completion =<< getProgName
          putStr (if scriptRequest then answer else unlines (map offered (offeredOnce (lines answer))))
          exitSuccess
        O.Failure failure -> do
          let (parserHelp, code, _) = O.execFailure failure program.name
              command = commandWord (programValueOptions program) args >>= commandNamed program
          case command of
            -- As optparse-applicative did: a command typed alone that
            -- needs arguments gets its help, as a failure. A command
            -- typed alone that fails for another reason, as the value of
            -- an option before it, gets that reason: hw --unit eur txs
            -- printed the help of txs, with no word of the unit.
            Just c | typedAlone c args && lacksArguments parserHelp -> leaveWithHelp args stderr code (const (commandHelp program c))
            _ -> leave stderr code (const (usageError (explained args command parserHelp) program command))
      where
        (parsedArgs, valueOption) = completionRequest program args
        scriptRequest = any ("-completion-script" `isSuffixOf`) args
        -- A word offered, as the shell inserts it: escaped for bash, and
        -- after the short option when the value was typed against it,
        -- since the word replaces the option and the value both. bash
        -- keeps a word up to a colon it broke it at, so the word offered
        -- leaves that part out.
        offered word = valueOption <> (if enrichedRequest args then word else escapedForBash (afterKept word))
        kept = keptByBash args
        afterKept word = fromMaybe word (stripPrefix kept word)

    -- What the parser says, with what it leaves out. --version goes
    -- alone, and no parser of optparse-applicative knows it. After a
    -- command, it refuses the option by its name. Before the command, it
    -- names the command as the invalid argument instead, a command the
    -- user typed right: hw names the option there too.
    --
    -- An argument that starts with a dash, as a message to sign, is
    -- refused as an invalid option. When no option can be the word, the
    -- refusal says how to give it: after --, which ends the options.
    --
    -- A --version after the command is left to the parser, which names
    -- the first option it refuses: hw txs --bogus --version is refused
    -- for --bogus.
    explained :: [String] -> Maybe (CommandSpec cmd) -> O.ParserHelp -> O.ParserHelp
    explained args command parserHelp
      | "--version" `elem` beforeCommand = parserHelp {O.helpError = stringChunk "Invalid option `--version'"}
      | any refusedAsOption (filter noOptionCanBe options) = parserHelp {O.helpError = O.helpError parserHelp <> stringChunk dashedArgument}
      | otherwise = parserHelp
      where
        options = takeWhile (/= "--") args
        beforeCommand = maybe [] (\c -> takeWhile (/= c.name) options) command
        -- Not a value that its option refuses, as the -1 of --max -1:
        -- that value is read, and -- is no way to give it
        refusedAsOption word = parserErrorText parserHelp == "Invalid option `" <> word <> "'"

    -- The parser failed for the arguments that the command needs
    lacksArguments = ("Missing:" `isPrefixOf`) . parserErrorText

    dashedArgument = ". To give an argument that starts with a dash, put -- before it, and the options before --"

    -- The command is the last word, and only options of the program come
    -- before it: hw --version txs failed for its --version, and got the
    -- help of txs with no word of the option
    typedAlone :: CommandSpec cmd -> [String] -> Bool
    typedAlone c args = case break (== c.name) args of
      (before, [_]) -> programOptionsOnly program before
      _ -> False

    -- Show a help on the handle and leave with the code. On a terminal,
    -- the help goes through the pager, unless the arguments turn it off.
    -- The pager wraps the lines of a help rather than cut them. hw leaves
    -- once the user quits the pager, with the same code as without one.
    leaveWithHelp :: [String] -> Handle -> ExitCode -> (Output -> Doc Style) -> IO a
    leaveWithHelp args h code doc = do
      output <- outputOf h
      pager <- pagerCommand h (pagerOff program.noPagerName args)
      _ <- withPager (Paged h "help") pager (const (return WrappedLines)) (\write -> write (doc output))
      exitWith code

-- | The lines of words offered to the shell, each word once, in the order
-- optparse-applicative gives them. A command may have an option of the
-- same long name as an option of every command, as showconfig has a
-- --unit switch beside the --unit UNIT of every command. Both complete
-- after the command, and the shell would list the word twice. A line may
-- carry a description after a tab, so a line counts by its word alone.
offeredOnce :: [String] -> [String]
offeredOnce = nubBy (\one other -> wordOf one == wordOf other)
  where
    wordOf = takeWhile (/= '\t')

-- | Print the document on the handle, styled or plain as the handle
-- takes it, and leave with the code. The document may differ between the
-- two, as the list of commands does.
leave :: Handle -> ExitCode -> (Output -> Doc Style) -> IO a
leave h code doc = do
  output <- outputOf h
  putDoc h output (doc output)
  exitWith code

-- | What the arguments ask for, before they are parsed
data Request
  = -- | The help of the command named, or of the program when none is
    HelpOf (Maybe String)
  | -- | The version of the program
    Version
  | -- | The script that has bash complete the program, which runs the
    -- program by the name given
    BashScript String
  | -- | The script that has fish complete the program, which runs the
    -- program by the name given
    FishScript String
  | -- | A run: the arguments are parsed
    Parse
  deriving (Eq, Show)

-- | What the arguments ask for. -h or --help before a -- asks for help,
-- and so does a command line without arguments, for the help of the
-- program. --version before a -- asks for the version, when no command is
-- named.
-- It is an option of the program, and no command takes it. The first
-- argument takes the value of the options that take one, to tell the
-- command named from such a value.
requestOf :: [String] -> [String] -> Request
requestOf valueOptions args
  | null args = HelpOf Nothing
  | Just name <- bashScriptName args = BashScript name
  | Just name <- fishScriptName args = FishScript name
  -- The shell completes the words typed so far, --help among them maybe
  | any isCompletion args = Parse
  | typed ["-h", "--help"] = HelpOf command
  | typed ["--version"] && isNothing command = Version
  | otherwise = Parse
  where
    typed names = any (`elem` names) (takeWhile (/= "--") args)
    command = commandWord valueOptions args

-- | Whether the arguments turn the pager off: the option of the long name
-- given is among them, before a --. A help is shown before the options
-- are parsed, so it finds the option here. After a --, the word is an
-- argument of the command, as --help is there.
pagerOff :: String -> [String] -> Bool
pagerOff longName args = ("--" <> longName) `elem` takeWhile (/= "--") args

-- | Whether the argument is one the completion script of
-- optparse-applicative passes
isCompletion :: String -> Bool
isCompletion arg = "--bash-completion-" `isPrefixOf` arg || "-completion-script" `isSuffixOf` arg

-- | The arguments optparse-applicative gets for a shell completion, with
-- the words as 'completionParts' reads them, and the short option to put
-- back before each word it offers. The arguments of anything else are left
-- as they are.
completionRequest :: Program cmd opts -> [String] -> ([String], String)
completionRequest program args = fromMaybe (args, "") $ do
  index <- indexM
  let (words', index', valueOption) = splitAttachedValue program index typed
  return (others <> completionArgs index' words', valueOption)
  where
    (indexM, typed, others) = completionParts args

-- | The words typed, with a value typed against its option made a word of
-- its own: -nbt becomes -n and bt, and --network=bt becomes --network
-- and bt, as zsh and fish keep that word whole. optparse-applicative
-- completes a value only as a word of its own. Also the index of the word
-- to complete among them, and what to put back before each word offered,
-- since the word offered replaces the whole word typed: -n or --network=,
-- or nothing when no value was split.
splitAttachedValue :: Program cmd opts -> Int -> [String] -> ([String], Int, String)
splitAttachedValue program index typed = fromMaybe (typed, index, "") $ do
  word <- listToMaybe (drop index typed)
  -- The command named before the word, without the name of the program
  let command = commandWord (programValueOptions program) (drop 1 (take index typed)) >>= commandNamed program
  (optionWord, typedValue, before) <- attachedValue (valueNames program command) word
  let split = take index typed <> [optionWord, typedValue] <> drop (index + 1) typed
  return (split, index + 1, before)

-- | The option and the value typed against it that the word holds, when
-- the option is one of those that take a value, with what to put back
-- before each value offered: -nbt is -n, bt and -n; --network=bt is
-- --network, bt and --network=. A short option alone is a word to
-- complete among the options, not a value.
attachedValue :: [Name] -> String -> Maybe (String, String, String)
attachedValue names word = case word of
  '-' : '-' : rest
    | (longName, '=' : typedValue) <- break (== '=') rest,
      Long longName `elem` names ->
        Just ("--" <> longName, typedValue, "--" <> longName <> "=")
  '-' : letter : typedValue@(_ : _)
    | Short letter `elem` names ->
        Just (['-', letter], typedValue, ['-', letter])
  _ -> Nothing

-- | The names of the options that take a value: those of the options of
-- the program, and those of the command, when one is named
valueNames :: Program cmd opts -> Maybe (CommandSpec cmd) -> [Name]
valueNames program command = [name | row <- rows, Just _ <- [row.valueName], name <- row.names]
  where
    rows = program.globals.rows <> maybe [] (.args.rows) command

-- | The command named by the arguments: the first word before -- that is
-- neither an option nor the value of one of the options that take one
commandWord :: [String] -> [String] -> Maybe String
commandWord valueOptions = go . takeWhile (/= "--")
  where
    go (opt : _ : rest) | opt `elem` valueOptions = go rest
    go (word : rest)
      | "-" `isPrefixOf` word = go rest
      | otherwise = Just word
    go [] = Nothing

-- | The command of the program with the name
commandNamed :: Program cmd opts -> String -> Maybe (CommandSpec cmd)
commandNamed program word = find ((== word) . (.name)) (concatMap (.commands) program.groups)

-- | The options of the program that take a value: the word after them
programValueOptions :: Program cmd opts -> [String]
programValueOptions program = [nameText n | row <- program.globals.rows, Just _ <- [row.valueName], n <- row.names]

-- | Whether a word starts with a dash and no option can be it: every
-- option is a dash and a letter, or two dashes and a letter, and a word
-- that holds a space is a value. So "-1 btc to Bob" and "- I agree" are
-- values, but "-hello" could be the option -h with its value.
noOptionCanBe :: String -> Bool
noOptionCanBe word = case word of
  '-' : '-' : c : _ -> not (isAlpha c) || hasSpaceBeforeValue
  '-' : c : _ -> not (isAlpha c) || any isSpace word
  _ -> False
  where
    -- --label=two words is an option and its value
    hasSpaceBeforeValue = any isSpace (takeWhile (/= '=') word)

-- | Whether the words are options that go with any command, each with its
-- value when it takes one, typed apart or against it, and nothing else:
-- what may come before a command typed alone
programOptionsOnly :: Program cmd opts -> [String] -> Bool
programOptionsOnly program = go
  where
    valueOptions = programValueOptions program
    switches = [nameText n | row <- program.globals.rows, Nothing <- [row.valueName], n <- row.names]
    go (opt : _ : rest) | opt `elem` valueOptions = go rest
    go (word : rest) | word `elem` switches || isJust (attachedValue (valueNames program Nothing) word) = go rest
    go [] = True
    go _ = False

-- | Whether the arguments are options that go with any command, with
-- their values, and nothing else, as in hw --json: no command, and no
-- request for a help, the version or a script of a shell. Plain hw, with
-- no argument, is a request for the help.
optionsAlone :: Program cmd opts -> [String] -> Bool
optionsAlone program args =
  requestOf valueOptions args == Parse && isNothing (commandWord valueOptions args)
  where
    valueOptions = programValueOptions program

-- | How optparse-applicative parses. After the command, it reads the
-- options of the command and the options that go with any command
-- together. The shell then completes both kinds there. A command that
-- misses an argument also says so when such an option follows it.
parserPrefs :: O.ParserPrefs
parserPrefs = O.prefs O.subparserInline

-- | The parser optparse-applicative runs: the command, by its name, and
-- the options that go with any command, before or after it.
--
-- It also knows -h, --help and --version, only so that the shell
-- completes them. 'requestOf' finds them before anything is parsed. They
-- are hidden, so that no error of the parser names them.
programInfo :: Program cmd opts -> O.ParserInfo (cmd, opts)
programInfo program = O.info (run <|> versionAlone) mempty
  where
    run = (,) <$> commands <*> program.globals.parser <* helpFlag
    commands =
      O.subparser $
        mconcat [O.command c.name (O.info c.args.parser mempty) | group <- program.groups, c <- group.commands]
          <> O.metavar program.commandUsage
    -- Never read: -h and --help before -- are found first, and after --
    -- they are arguments
    helpFlag = O.switch (O.short 'h' <> O.long "help" <> O.hidden)
    -- An alternative to the command and the other options. The parser
    -- drops it once one of them is typed, so the shell completes
    -- --version only right after hw. The parser reads it only before a
    -- command, and then fails.
    versionAlone = O.flag' () (O.long "version" <> O.hidden) *> empty

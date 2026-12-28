{-# LANGUAGE OverloadedRecordDot #-}

-- | Running the command line of a program: show its help when asked, or
-- have optparse-applicative parse the arguments, and report what is wrong
-- with them. The parser says only which word it cannot place, and hw
-- says why in its own words ("Haskoin.Wallet.Cli.Parser.Refusal"). The
-- help is shown before anything is parsed. -h or --help
-- anywhere before a -- shows the help of the command named first, or of
-- the program when none is, unless it is the value of an option
-- ('requestOf'). A command line without arguments shows the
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
    Parsed (..),
    parseArguments,
    refusalOfArguments,
    pagerOff,
    commandWord,
    commandNamed,
    optionsAlone,
  )
where

import Control.Applicative (empty, (<|>))
import Data.List (find, isPrefixOf, isSuffixOf, nubBy, stripPrefix)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Haskoin.Wallet.Cli.Pager (Paged (..), Shown (..), pagerCommand, withPager)
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Completion
import Haskoin.Wallet.Cli.Parser.Help
import Haskoin.Wallet.Cli.Parser.Refusal (ParserSaid (..), Refusal, refusalOf)
import Haskoin.Wallet.Cli.Style (Output, Style, outputOf, putDoc)
import qualified Options.Applicative as O
import qualified Options.Applicative.BashCompletion as O (bashCompletionParser)
import qualified Options.Applicative.Common as O (runParserInfo)
import qualified Options.Applicative.Internal as O (runP)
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
  case requestOf program args of
    HelpOf (Just word) | isNothing (commandNamed program word) -> parse args
    HelpOf word -> leaveWithHelp args stdout ExitSuccess (helpOf word)
    Version -> leave stdout ExitSuccess (const (pretty program.version))
    BashScript name -> putStr (bashScript program.name name) >> exitSuccess
    FishScript name -> putStr (fishScript program.name name) >> exitSuccess
    -- The name zsh registers the program under is the one hw runs by
    ZshScript name -> getProgName >>= \runName -> putStr (zshScript runName name) >> exitSuccess
    Parse -> parse args
  where
    helpOf word output = case word >>= commandNamed program of
      Just c -> commandHelp program c
      Nothing -> programHelp output program

    parse args =
      case parseArguments program parsedArgs of
        Parsed result -> return result
        HelpAsked -> leaveWithHelp args stdout ExitSuccess (helpOf (commandWord (programValueOptions program) args))
        -- The shell asked what completes a word: optparse-applicative
        -- answers, and hw leaves. No command line makes it print a script:
        -- 'requestOf' finds each script option before the parser sees it.
        -- Anywhere else, one is the value of an option, an argument after
        -- --, or an option the command does not have, which is refused.
        Completion completion -> do
          answer <- O.execCompletion completion =<< getProgName
          putStr (unlines (map offered (filter completes (offeredOnce (lines answer)))))
          exitSuccess
        Unparsed said -> case (said, namedCommand program args) of
          -- As optparse-applicative did: a command typed alone that
          -- needs arguments gets its help, as a failure. A command
          -- typed alone that fails for another reason, as the value of
          -- an option before it, gets that reason: hw --unit eur txs
          -- printed the help of txs, with no word of the unit.
          (Missing _, Just c) | typedAlone c args -> leaveWithHelp args stderr (ExitFailure 1) (const (commandHelp program c))
          (_, command) -> leave stderr (ExitFailure 1) (const (usageError (refusalOf program command args said) program command))
      where
        (parsedArgs, valueOption) = completionRequest program args
        -- A word offered, as the shell inserts it: escaped for bash, and
        -- after the short option when the value was typed against it,
        -- since the word replaces the option and the value both. bash
        -- keeps a word up to a colon it broke it at, so the word offered
        -- leaves that part out. After a quote the user left open, bash
        -- inserts the word between the quotes.
        offered word
          | enrichedRequest args = valueOption <> word
          | otherwise = valueOption <> maybe escapedForBash quotedForBash (quoteLeftOpen args) (afterKept word)
        -- A path from the home completes no word whose ~ the shell does
        -- not expand
        completes word = not (tildeKeptAsTyped args && "~/" `isPrefixOf` word)
        kept = keptByBash args
        afterKept word = fromMaybe word (stripPrefix kept word)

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
      pager <- pagerCommand h (pagerOff program args)
      _ <- withPager (Paged {pagedOn = h, pagedName = "help", pagedSecure = False, pagedAgain = False}) pager (const (return WrappedLines)) (\write -> write (doc output))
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

-- | What optparse-applicative makes of the arguments
data Parsed a
  = -- | What the arguments say
    Parsed a
  | -- | A request for help that 'requestOf' does not see: -h among flags
    -- typed as one word, as -vh
    HelpAsked
  | -- | A request of the shell for what completes a word
    Completion O.CompletionResult
  | -- | A command line it cannot parse, or one that the program refuses
    -- once it is read ('optionLacking'), and what is said of it
    Unparsed ParserSaid

-- | Have optparse-applicative parse the arguments of the program: pure,
-- so that a test reads a command line as hw does.
--
-- It is @execParserPure@ of the library, which gives a failure as a text
-- laid out. Here the failure is kept as the parser holds it, so that the
-- refusal of hw rests on which word the parser could not place, and not
-- on the wording of a text of the library.
parseArguments :: Program cmd opts -> [String] -> Parsed (cmd, opts)
parseArguments program args =
  case O.runP (O.runParserInfo withCompletion args) parserPrefs of
    (Right (Right (helpTyped, result)), _)
      | helpTyped -> HelpAsked
      -- The program refuses a line that the parser reads
      | Just (typed, other) <- uncurry program.optionLacking result -> Unparsed (Lacks typed other)
      | otherwise -> Parsed result
    (Right (Left completion), _) -> Completion completion
    (Left failure, context) -> Unparsed (said failure context)
  where
    info = programInfo program
    withCompletion = info {O.infoParser = (Left <$> O.bashCompletionParser info parserPrefs) <|> (Right <$> O.infoParser info)}
    said failure context = case failure of
      O.UnexpectedError word _
        | "-" `isPrefixOf` word, word /= "-", refusedBeforeDashes -> UnexpectedOption word
        | otherwise -> UnexpectedArgument word
      O.ExpectsArgError typed -> LacksValue typed
      O.MissingError _ _ -> Missing text
      _ -> Said text
      where
        -- What the parser lists as missing, and what the reader of a
        -- value refuses, are laid out by the library alone
        (parserHelp, _, _) = O.execFailure (O.parserFailure parserPrefs info failure context) program.name
        text = parserErrorText parserHelp
    -- After --, a word is an argument, whatever it starts with. The
    -- parser stops at the first word it cannot place. So the word is
    -- before the -- when the words before it are refused for a word too.
    refusedBeforeDashes = case break (== "--") args of
      (_, []) -> True
      (before, _) -> case O.runP (O.runParserInfo withCompletion before) parserPrefs of
        (Left (O.UnexpectedError _ _), _) -> True
        _ -> False

-- | Why hw refuses the arguments, from what the parser says of them
refusalOfArguments :: Program cmd opts -> [String] -> ParserSaid -> Refusal
refusalOfArguments program args = refusalOf program (namedCommand program args) args

-- | The command the arguments name, when they name one
namedCommand :: Program cmd opts -> [String] -> Maybe (CommandSpec cmd)
namedCommand program args = commandWord (programValueOptions program) args >>= commandNamed program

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
  | -- | The script that has zsh complete the program, which runs the
    -- program by the name given
    ZshScript String
  | -- | A run: the arguments are parsed
    Parse
  deriving (Eq, Show)

-- | What the arguments ask for. -h or --help before a -- asks for help,
-- and so does a command line without arguments, for the help of the
-- program. --version before a -- asks for the version, when no command is
-- named: it is an option of the program, and no command takes it.
--
-- A word that is the value of an option asks for nothing, whatever it
-- starts with, since the parser reads it as that value: verifymsg
-- --message-file --help names a file. So a script that gives a value of
-- someone else after its option, or after --, gets the command it ran.
-- A help ends with success, and the exit code of verifymsg says whether
-- a signature is valid.
--
-- A script of a shell is asked for before the command and before --,
-- as the version is, with the name to run hw by as the next word or
-- typed against the option: --bash-completion-script=hw. After them the
-- word is an argument: verifymsg -- ADDRESS --bash-completion-script x
-- checks a signature. A script option that is the value of an option is
-- that value too: hw --unit --bash-completion-script=x txs names a unit,
-- which the parser refuses.
requestOf :: Program cmd opts -> [String] -> Request
requestOf program args
  | null args = HelpOf Nothing
  | Just request <- scriptRequest (splitAtCommand (map fst scriptRequests <> globals) args).optionsBefore = request
  -- The shell completes the words typed so far, --help among them maybe.
  -- Its script passes the index of the word first.
  | any isCompletion options = Parse
  | typed ["-h", "--help"] = HelpOf command
  | typed ["--version"] && isNothing command = Version
  | otherwise = Parse
  where
    options = optionWords program args
    typed names = any (`elem` names) options
    command = commandWord globals args
    globals = programValueOptions program

-- | The options that ask for the script of a shell, each with its request
scriptRequests :: [(String, String -> Request)]
scriptRequests =
  [ ("--bash-completion-script", BashScript),
    ("--fish-completion-script", FishScript),
    ("--zsh-completion-script", ZshScript)
  ]

-- | The script of a shell that options ask for, each with the word it
-- takes for its value: the first script option among them, with the name
-- after it or typed against it, as in --bash-completion-script=hw. The
-- parser reads them in this order, and takes the word after the first
-- for its name, whatever it starts with.
scriptRequest :: [(String, Maybe String)] -> Maybe Request
scriptRequest options = listToMaybe [request | (word, taken) <- options, Just request <- [requested word taken]]
  where
    requested word taken = case break (== '=') word of
      (named, '=' : name) -> ($ name) <$> lookup named scriptRequests
      _ -> lookup word scriptRequests <*> taken

-- | Whether the arguments turn the pager off: the option of the program
-- that does is among the words the parser may read as options
-- (@optionWords@). A help is shown before the options are parsed, so it
-- finds the option here. After a --, the word is an argument of the
-- command, as --help is there, and so is the value of an option.
pagerOff :: Program cmd opts -> [String] -> Bool
pagerOff program args = ("--" <> program.noPagerName) `elem` optionWords program args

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
-- the program, and those of the command, when one is named. A switch of
-- the command hides the option of the program with its name, as it does
-- for the parser: after showconfig, --unit takes no value.
valueNames :: Program cmd opts -> Maybe (CommandSpec cmd) -> [Name]
valueNames program command =
  [name | row <- program.globals.rows <> ofCommand, Just _ <- [row.valueName], name <- row.names, name `notElem` switches]
  where
    ofCommand = maybe [] (.args.rows) command
    switches = [name | row <- ofCommand, Nothing <- [row.valueName], name <- row.names]

-- | The command named by the arguments: the first word that is neither an
-- option nor the value of one of the options that take one. After --, no
-- word is an option, so the first one is the command, as for the parser.
commandWord :: [String] -> [String] -> Maybe String
commandWord valueOptions = listToMaybe . (.fromCommand) . splitAtCommand valueOptions

-- | The arguments apart at the command named ('commandWord'), as the
-- parser reads them
data AtCommand = AtCommand
  { -- | The options before the command, each with the word it takes
    -- for its value when it takes one
    optionsBefore :: [(String, Maybe String)],
    -- | Whether the separator -- ends the options. A -- that is the value
    -- of an option ends nothing.
    separated :: Bool,
    -- | The command, and the words after it
    fromCommand :: [String]
  }

-- | The arguments apart at the command named, with the options that take
-- the next word for their value
splitAtCommand :: [String] -> [String] -> AtCommand
splitAtCommand valueOptions = go
  where
    go ("--" : rest) = AtCommand [] True rest
    go (word : rest)
      | valueNext valueOptions word = withOption (word, listToMaybe rest) (go (drop 1 rest))
      | "-" `isPrefixOf` word = withOption (word, Nothing) (go rest)
    go rest = AtCommand [] False rest
    withOption typed split = split {optionsBefore = typed : split.optionsBefore}

-- | Whether the word is an option that takes the next word for its value,
-- as the parser reads it: --unit, -u, or -ju, a switch and -u typed as
-- one word. In -uj, j is the value of -u, typed against it.
valueNext :: [String] -> String -> Bool
valueNext valueOptions word = case word of
  '-' : '-' : _ -> word `elem` valueOptions
  '-' : letters -> case dropWhile (\c -> ['-', c] `notElem` valueOptions) letters of
    [_] -> True
    _ -> False
  _ -> False

-- | The words before a -- that the parser may read as options: all but
-- the command and the value of an option that takes one. Before the
-- command, the options that take a value are those of the program, and
-- after it those of the command too.
optionWords :: Program cmd opts -> [String] -> [String]
optionWords program args = map fst split.optionsBefore <> afterCommand
  where
    split = splitAtCommand (programValueOptions program) args
    afterCommand = case split.fromCommand of
      word : after | not split.separated -> optionsIn (ofCommand word) after
      _ -> []
    ofCommand word = map nameText (valueNames program (commandNamed program word))
    optionsIn valueOptions = go
      where
        go ("--" : _) = []
        go (word : rest) = word : go (if valueNext valueOptions word then drop 1 rest else rest)
        go [] = []

-- | The command of the program with the name
commandNamed :: Program cmd opts -> String -> Maybe (CommandSpec cmd)
commandNamed program word = find ((== word) . (.name)) (concatMap (.commands) program.groups)

-- | The options of the program that take a value: the word after them
programValueOptions :: Program cmd opts -> [String]
programValueOptions program = [nameText n | row <- program.globals.rows, Just _ <- [row.valueName], n <- row.names]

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
  requestOf program args == Parse && isNothing (commandWord (programValueOptions program) args)

-- | How optparse-applicative parses. After the command, it reads the
-- options of the command and the options that go with any command
-- together. The shell then completes both kinds there. A command that
-- misses an argument also says so when such an option follows it.
parserPrefs :: O.ParserPrefs
parserPrefs = O.prefs O.subparserInline

-- | The parser optparse-applicative runs: the command, by its name, and
-- the options that go with any command, before or after it.
--
-- It also knows -h, --help and --version, so that the shell completes
-- them. 'requestOf' finds them before anything is parsed. They are
-- hidden, so that no error of the parser names them. The result says
-- first whether the parser read -h all the same.
programInfo :: Program cmd opts -> O.ParserInfo (Bool, (cmd, opts))
programInfo program = O.info (run <|> versionAlone) mempty
  where
    run = (\command options helpTyped -> (helpTyped, (command, options))) <$> commands <*> program.globals.parser <*> helpFlag
    commands =
      O.subparser $
        mconcat [O.command c.name (O.info c.args.parser mempty) | group <- program.groups, c <- group.commands]
          <> O.metavar program.commandUsage
    -- -h and --help before -- are found first, and after -- they are
    -- arguments. What is left is -h among flags typed as one word, as in
    -- hw txs -vh, which ran txs and showed no help.
    helpFlag = O.switch (O.short 'h' <> O.long "help" <> O.hidden)
    -- An alternative to the command and the other options. The parser
    -- drops it once one of them is typed, so the shell completes
    -- --version only right after hw. The parser reads it only before a
    -- command, and then fails.
    versionAlone = O.flag' () (O.long "version" <> O.hidden) *> empty

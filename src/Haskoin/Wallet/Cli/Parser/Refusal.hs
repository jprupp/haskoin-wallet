{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Why a command line cannot be parsed, in the words of hw.
--
-- optparse-applicative parses, and says of a command line it refuses only
-- which word it could not place. Its own report calls that word an
-- "Invalid option" whatever the reason: an option the command does not
-- have, an option given twice, or one of two options of which the
-- command takes a single one. The last two are options the help lists, so
-- the report told the user that a documented option does not exist. Its
-- suggestions for a mistyped command mixed the options with the commands,
-- ranked the opposite command before the one meant (newcontact for
-- delcontact), and it had none for a mistyped option.
--
-- hw knows more than the word: the specification of the command line
-- ("Haskoin.Wallet.Cli.Parser.Args") says which options a command has,
-- which of them may be repeated, and which are alternatives. So hw takes
-- from the parser the word and the kind of its failure (the type
-- t'ParserSaid'), looks at the words typed, and states the reason (the
-- type t'Refusal'). Every reason is exact: it follows from the
-- specification, and none is a guess from the shape of a word.
--
-- This module is pure. "Haskoin.Wallet.Cli.Parser.Run" asks the parser,
-- and "Haskoin.Wallet.Cli.Parser.Help" lays the refusal out.
module Haskoin.Wallet.Cli.Parser.Refusal
  ( ParserSaid (..),
    Refusal (..),
    Excess (..),
    refusalOf,
    refusalSentence,
    refusalSuggestions,
    closestNames,
  )
where

import Data.Char (isAlpha, isSpace, toLower)
import Data.Function (on)
import Data.List (find, inits, intercalate, isPrefixOf, isSuffixOf, nub, nubBy, sortOn, tails)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Haskoin.Wallet.Cli.Parser.Args (Args (..), CommandGroup (..), CommandSpec (..), LineFault (..), Name (..), OptDoc (..), Program (..), Usage (..), nameText)
import Options.Applicative.Help.Levenshtein (editDistance)

-- | What the parse says of a command line that is refused:
-- optparse-applicative of one that it cannot parse, or the program of one
-- that reads and still cannot run ('Unfit')
data ParserSaid
  = -- | A word it reads as an option and cannot place. For letters typed
    -- as one word, as -vt, it is what is left of the word: -t.
    UnexpectedOption String
  | -- | A word it reads as an argument and cannot place: one without a
    -- dash before it, or any word after --
    UnexpectedArgument String
  | -- | An option typed last, without the value it takes
    LacksValue String
  | -- | What the command needs and did not get, as the parser lists it
    Missing String
  | -- | What the program says of a line that the parser reads: an option
    -- typed without the one it goes with, or with a command that does
    -- not take it ('Haskoin.Wallet.Cli.Parser.Args.lineFault')
    Unfit LineFault
  | -- | Anything else, in its words: what the reader of a value refuses.
    -- Empty when it says nothing.
    Said String
  deriving (Eq, Show)

-- | Why hw refuses a command line. An option is held as it was typed,
-- with its dashes and without its value. A program or a command is held
-- as the user calls it: hw, or hw sync.
data Refusal
  = -- | The word in the place of the command names none, with the
    -- closest things to type
    NoSuchCommand String String [String]
  | -- | The program or the command has no such option, with its closest
    -- options
    NoSuchOption String String [String]
  | -- | The word starts with a dash and no option can be it, as a message
    -- to sign: it is an argument, to give after --
    DashedArgument String
  | -- | --version with a command: it goes alone
    VersionNotAlone String
  | -- | An option of the command, which is named as the user calls it,
    -- typed before the command
    BeforeCommand String String
  | -- | An option that only commands have, typed where the program finds
    -- no command to give it to
    NotOfProgram String String
  | -- | A flag typed with a value, as --full=1
    TakesNoValue String
  | -- | An option that is taken once, given twice, by the names typed
    GivenTwice String String
  | -- | Two options of which the command takes one, in the order typed
    NotTogether String String
  | -- | An option that takes the place of arguments, typed after them
    NotWithArguments String [String]
  | -- | An argument more than the command takes
    TooManyArguments String Excess
  | -- | An option that takes a value, typed without one, and the name of
    -- that value
    NeedsValue String (Maybe String)
  | -- | An option that goes only with another, typed without it, then
    -- that other option
    GoesOnlyWith String String
  | -- | Options of the program that the command does not take as it was
    -- typed, after the command as the user calls it, and before the
    -- reason
    NotTakenBy String [String] String
  | -- | An option of the command that the parser refuses for a reason hw
    -- does not find
    NotHere String
  | -- | What the parser says, as it says it
    AsParserSays String
  deriving (Eq, Show)

-- | Why an argument is one too many
data Excess
  = -- | The command, named as the user calls it, takes no argument. The
    -- word may come right after the value of an option, as from in
    -- --label rent from Bob: that option is then held.
    NoArgumentTaken String (Maybe String)
  | -- | An option typed takes the place of these arguments
    ReplacedBy String [String]
  | -- | The command got every argument it takes
    EveryArgumentGiven
  deriving (Eq, Show)

-- | The sentence of a refusal, as hw prints it after "Error:". A word the
-- user typed as an argument is in quotes, which also show an empty one.
refusalSentence :: Refusal -> String
refusalSentence = \case
  NoSuchCommand program word _ -> quoted word <> " is not a command of " <> program
  NoSuchOption owner option _ -> option <> " is not an option of " <> owner
  DashedArgument word -> quoted word <> " starts with a dash, so it is read as an option. To give an argument that starts with a dash, put -- before it, and the options before --"
  VersionNotAlone program -> "--version goes alone, without a command: " <> program <> " --version"
  BeforeCommand owner option -> option <> " is an option of " <> owner <> ": type it after the command"
  NotOfProgram program option -> option <> " is not an option of " <> program <> " itself: an option of a command goes after the command"
  TakesNoValue option -> option <> " takes no value"
  GivenTwice one other
    | one == other -> one <> " was given twice"
    | otherwise -> one <> " and " <> other <> " are the same option, given twice"
  NotTogether one other -> one <> " and " <> other <> " cannot go together"
  NotWithArguments option arguments -> option <> " and the " <> argumentsNamed arguments <> " cannot go together"
  TooManyArguments word excess -> quoted word <> " is one argument too many" <> excessText excess
  NeedsValue option valueName -> option <> " needs a value" <> maybe "" (\v -> ": " <> option <> " " <> v) valueName
  GoesOnlyWith option other -> option <> " goes only with " <> other
  NotTakenBy owner options reason -> owner <> " does not take " <> listed options <> ": " <> reason
  NotHere option -> option <> " cannot be used here"
  AsParserSays text -> text
  where
    quoted word = "\"" <> word <> "\""
    excessText = \case
      NoArgumentTaken owner valueBefore ->
        ": " <> owner <> " takes no argument" <> maybe "" (\option -> ". If it belongs to the value of " <> option <> ", put that value between quotes") valueBefore
      ReplacedBy option arguments -> ": " <> option <> " takes the place of " <> listed arguments
      EveryArgumentGiven -> ". A value of several words goes between quotes"
    argumentsNamed [one] = "argument " <> one
    argumentsNamed several = "arguments " <> listed several

-- | Words in a sentence: A, B and C
listed :: [String] -> String
listed = \case
  [] -> ""
  [one] -> one
  several -> intercalate ", " (init several) <> " and " <> last several

-- | What the user may have meant, best first: nothing for most refusals
refusalSuggestions :: Refusal -> [String]
refusalSuggestions = \case
  NoSuchCommand _ _ suggestions -> suggestions
  NoSuchOption _ _ suggestions -> suggestions
  _ -> []

-- | Why hw refuses the arguments, from what the parser says of them. The
-- command is the one the arguments name, when they name one.
refusalOf :: Program cmd opts -> Maybe (CommandSpec cmd) -> [String] -> ParserSaid -> Refusal
refusalOf program command args said
  -- The parser knows no --version, and names the command after it as the
  -- word it cannot place, a command the user typed right
  | isJust command, any (\t -> t.name == Long "version" && t.beforeCommand) typed = VersionNotAlone program.name
  | otherwise = case said of
      UnexpectedOption word -> optionRefusal word
      UnexpectedArgument word
        | isJust command -> TooManyArguments word (excess word)
        | otherwise -> NoSuchCommand program.name word (commandSuggestions word)
      LacksValue word -> valueRefusal word
      Unfit (Lacks option other) -> GoesOnlyWith option other
      Unfit (Excludes one other) -> NotTogether one other
      Unfit (NotTaken options reason) -> NotTakenBy owner options reason
      Missing text -> AsParserSays text
      Said text -> AsParserSays text
  where
    globalItems = items program.globals.usage
    commandItems = maybe [] (items . (.args.usage)) command
    scopeItems = commandItems <> globalItems
    -- The options of the program and those of the command are given
    -- together: no option of one excludes an option of the other
    usage = Sequence program.globals.usage (maybe NoUsage (.args.usage) command)
    owner = unwords (program.name : [c.name | Just c <- [command]])
    typed = typedOptions globalItems commandItems ((.name) <$> command) args
    typedAs item = [t | t <- typed, t.item == Just item]

    optionRefusal word = case optionName word of
      Just name | not (noOptionCanBe word) -> namedRefusal word name
      -- A message to sign, or a negative number: an argument, when the
      -- command takes one
      _
        | any isArgument commandItems -> DashedArgument word
        | otherwise -> NoSuchOption owner word []

    -- A word that an option can be, by the name it starts with
    namedRefusal word name
      | name == Long "version" = VersionNotAlone program.name
      | Just item <- typedItem, isNothing item.valueName, '=' `elem` word = TakesNoValue (nameText name)
      | Just item <- typedItem = knownOption name item
      | inGroup = NoSuchOption owner (nameText name <> " (typed in " <> typedWord <> ")") []
      | isNothing command, any (named name) everyCommandItem = NotOfProgram program.name (nameText name)
      | otherwise = NoSuchOption owner asTyped (optionSuggestions word)
      where
        typedItem = listToMaybe [i | t <- typed, t.name == name, Just i <- [t.item]]
        -- The parser names what is left of letters typed as one word:
        -- -t for -vt, and -ello for -hello, whose -h it reads. The word
        -- typed is the one that ends as it does.
        typedWord
          | word `elem` beforeDashes = word
          | otherwise = fromMaybe word (find (\w -> isLetterGroup w && drop 1 word `isSuffixOf` w) beforeDashes)
        inGroup = typedWord /= word
        isLetterGroup w = case w of
          '-' : c : _ : _ -> c /= '-'
          _ -> False
        -- An option that is unknown, without its value. One dash and
        -- several letters stay whole: -full is more likely --full than
        -- -f with a value, and the letter alone would not show what was
        -- typed.
        asTyped = case name of
          Long _ -> nameText name
          Short _ -> word

    -- An option that the program or the command has, and that the parser
    -- refuses all the same. An option of the command may share its name
    -- with an option of the program, as --unit of showconfig: the two
    -- count as one option given twice.
    knownOption name item
      | isJust command, item `notElem` globalItems, any (.beforeCommand) (typedAs item) = BeforeCommand owner option
      | (one : other : _) <- sameName, not (repeatable usage item) = GivenTwice (nameText one.name) (nameText other.name)
      | (other : _) <- [t | t <- typed, Just i <- [t.item], excludes usage i item] =
          case nubBy ((==) `on` (.item)) [t | t <- typed, t.item `elem` [Just item, other.item]] of
            [first, second] -> NotTogether (nameText first.name) (nameText second.name)
            _ -> NotHere option
      | closed@(_ : _) <- closedBy item = NotWithArguments option closed
      | otherwise = NotHere option
      where
        option = nameText name
        sameName = [t | t <- typed, Just i <- [t.item], any (`elem` item.names) i.names]

    -- The option at the end of the line takes a value. showconfig has a
    -- switch named as an option of every command that takes a value: the
    -- parser reads the first --unit as the switch and the second as that
    -- option, which then lacks its value. The user gave one option twice.
    valueRefusal word = case optionName word of
      Just name
        | (one : other : _) <- [t | t <- typed, t.name == name, Just i <- [t.item], isNothing i.valueName] ->
            GivenTwice (nameText one.name) (nameText other.name)
        | otherwise -> NeedsValue (nameText name) (find (named name) (filter (isJust . (.valueName)) scopeItems) >>= (.valueName))
      Nothing -> NeedsValue word Nothing

    -- An argument the command cannot place: it takes none, or an option
    -- typed stands for the argument, or it has them all
    excess word
      | null (filter isArgument commandItems) = NoArgumentTaken owner (optionOfValueBefore word)
      | ((option, closed) : _) <- [(nameText t.name, closed) | t <- typed, Just i <- [t.item], closed@(_ : _) <- [closedBy i]] = ReplacedBy option closed
      | otherwise = EveryArgumentGiven

    -- The option whose value comes right before the word, when that value
    -- is a word of its own: --label for from in --label rent from
    optionOfValueBefore word =
      listToMaybe
        [ nameText name
        | (typedOption, _, next) <- zip3 beforeDashes (drop 1 beforeDashes) (drop 2 beforeDashes),
          next == word,
          Just name <- [optionName typedOption],
          typedOption == nameText name,
          any (isJust . (.valueName)) (find (named name) scopeItems)
        ]
    beforeDashes = takeWhile (/= "--") args

    -- The arguments that an option takes the place of, by their names
    closedBy item = [v | a <- nub (filter isArgument commandItems), excludes usage a item, Just v <- [a.valueName]]

    everyCommandItem = [i | g <- program.groups, c <- g.commands, i <- items c.args.usage]

    -- The commands, and --help or --version for one who typed the word
    -- without its dashes: what the program does without a command
    commandSuggestions word =
      [option | option <- ["--help", "--version"], option == "--" <> word]
        <> closestNames [c.name | g <- program.groups, c <- g.commands] word

    -- The options by their long names, since any letter is close to any
    -- other. --help is an option of every command.
    optionSuggestions word
      | [_, _] <- word = []
      | otherwise = map ("--" <>) (closestNames ([long | i <- scopeItems, Long long <- i.names] <> ["help"]) (takeWhile (/= '=') (dropWhile (== '-') word)))

-- | Whether the option, flag or argument has the name
named :: Name -> OptDoc -> Bool
named name item = name `elem` item.names

-- | Whether it is an argument: it is typed by no name
isArgument :: OptDoc -> Bool
isArgument item = null item.names

{- The words typed -}

-- | An option as it was typed: the name used, the option of the program or
-- of the command it is, when it is one, and whether it comes before the
-- command. Without a command, every option comes before it.
data TypedOption = TypedOption
  { name :: Name,
    item :: Maybe OptDoc,
    beforeCommand :: Bool
  }

-- | The options typed before a --, in their order, from the options of the
-- program, those of the command, and the name of the command. The value
-- of an option is no option, whatever it looks like. Flags typed as one
-- word, as -vj, are each an option.
--
-- The parser reads only the options of the program before the command,
-- and all of them after it. An option of the command typed before it is
-- still found, so that its refusal can say where it goes. After the
-- command, a name that an option of the command shares with an option of
-- the program is that of the command, as for the parser.
typedOptions :: [OptDoc] -> [OptDoc] -> Maybe String -> [String] -> [TypedOption]
typedOptions globalItems commandItems commandName = go True . takeWhile (/= "--")
  where
    go _ [] = []
    go before (word : rest)
      | before, Just word == commandName = go False rest
      | otherwise =
          let (found, valueNext) = optionsOf before word
           in found <> go before (if valueNext then drop 1 rest else rest)

    -- The options a word holds, and whether the next word is the value of
    -- the last of them
    optionsOf before word = case word of
      '-' : '-' : long@(_ : _) ->
        let (longName, attached) = break (== '=') long
         in ([option before (Long longName)], takesValue before (Long longName) && null attached)
      '-' : letters@(c : _) | c /= '-' -> flags before letters
      _ -> ([], False)

    -- -vj is -v and -j, and -nbtc is -n with its value. A letter that is
    -- no option ends the word: what follows it cannot be told.
    flags _ [] = ([], False)
    flags before (c : rest)
      | takesValue before (Short c) = ([here], null rest)
      | isNothing here.item = ([here], False)
      | otherwise = let (others, valueNext) = flags before rest in (here : others, valueNext)
      where
        here = option before (Short c)

    option before optionName' = TypedOption optionName' (find (named optionName') (known before)) before
    known before = if before then globalItems <> commandItems else commandItems <> globalItems
    -- What the parser reads at that place
    read' before = if before then globalItems else commandItems <> globalItems
    takesValue before optionName' = maybe False (isJust . (.valueName)) (find (named optionName') (read' before))

-- | The name of the option a word starts with: --max of --max=5, and -n of
-- -nbtc
optionName :: String -> Maybe Name
optionName = \case
  '-' : '-' : long@(_ : _) -> Just (Long (takeWhile (/= '=') long))
  '-' : c : _ | c /= '-' -> Just (Short c)
  _ -> Nothing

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

{- What the specification says of the options -}

-- | The options, flags and arguments of a usage
items :: Usage -> [OptDoc]
items = \case
  NoUsage -> []
  Item item -> [item]
  Sequence a b -> items a <> items b
  Choice a b -> items a <> items b
  Optional a -> items a
  Repeated a -> items a

-- | Whether the option may be given several times
repeatable :: Usage -> OptDoc -> Bool
repeatable usage item = case usage of
  Repeated a -> item `elem` items a
  Sequence a b -> repeatable a item || repeatable b item
  Choice a b -> repeatable a item || repeatable b item
  Optional a -> repeatable a item
  _ -> False

-- | Whether one command line can hold both: they are not alternatives
together :: Usage -> OptDoc -> OptDoc -> Bool
together usage one other = case usage of
  Sequence a b -> together a one other || together b one other || (holds a one && holds b other) || (holds a other && holds b one)
  Choice a b -> together a one other || together b one other
  Optional a -> together a one other
  -- What is repeated may take another alternative each time
  Repeated a -> holds a one && holds a other
  _ -> False
  where
    holds part item = item `elem` items part

-- | Whether the command takes one or the other, and never both
excludes :: Usage -> OptDoc -> OptDoc -> Bool
excludes usage one other = one /= other && all (`elem` items usage) [one, other] && not (together usage one other)

{- Suggestions -}

-- | The names closest to the word typed, best first: those the word is
-- with letters left out in one place, as delcontact for deletecontact
-- and exp for exporttx, then those a few changes away, the nearest first.
-- Names as close as each other keep their order. Capitals count as small
-- letters.
--
-- A name that only differs by two letters may be the opposite of what
-- was meant, as newcontact for delcontact, where a name that starts and
-- ends as the word does rarely is. Three letters at least count as a
-- shortened name: fewer would match most names.
--
-- A few changes are two at most, as optparse-applicative has it, and no
-- more than half the letters typed: tag is two changes away from tx, and
-- shares one letter with it.
closestNames :: [String] -> String -> [String]
closestNames names typed = map snd (sortOn fst [(rank, name) | name <- nub names, Just rank <- [closeness name]])
  where
    closeness :: String -> Maybe (Int, Int)
    closeness name
      | shortened name = Just (0, distance name)
      | distance name <= min 2 (length word `div` 2) = Just (1, distance name)
      | otherwise = Nothing
    -- Every name is in small letters
    word = map toLower typed
    distance = editDistance word
    shortened name =
      length word >= 3
        && length word < length name
        && or [start `isPrefixOf` name && end `isSuffixOf` name | (start@(_ : _), end) <- zip (inits word) (tails word)]

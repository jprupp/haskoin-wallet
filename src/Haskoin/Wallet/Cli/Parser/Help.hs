{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The help of the program and of its commands, and the report of a
-- command line that cannot be parsed, laid out from the specifications of
-- "Haskoin.Wallet.Cli.Parser.Args" and styled with "Haskoin.Wallet.Cli.Style".
-- "Haskoin.Wallet.Cli.Parser.Refusal" says why a command line is refused.
--
-- Each thing the user may type has one look wherever it appears: a
-- command, an option, a metavar. The help finds them in its own text too,
-- so that a paragraph that names signtx shows it as the list of commands
-- does. A command that asks for a mnemonic or private keys has a colour
-- of its own: one when it can run on an offline computer, and another
-- when it needs the server (the type t'SecretUse'). Printed plain, the list
-- of commands marks the first with ! and the second with !! instead. The
-- marks stay out of a styled help, where the colours say the same.
--
-- The help of the program starts with its logo ('logo'). The help of a
-- command does not: it is a page one looks something up in, and it
-- starts with what the command does.
module Haskoin.Wallet.Cli.Parser.Help
  ( programHelp,
    commandHelp,
    logo,
    usageError,
    parserErrorText,
    usageParts,
    mentionedCommands,
    commandName,
  )
where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.List (isPrefixOf, isSuffixOf, nub)
import Data.List.Split (splitWhen)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.Layout (prose, sentence)
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Refusal (Refusal, refusalSentence, refusalSuggestions)
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Logo (nameBits)
import qualified Options.Applicative.Help.Chunk as O
import qualified Options.Applicative.Help.Types as O
import Prettyprinter
import qualified Prettyprinter.Render.String as String

{- The layout -}

-- | The columns the names of an option are padded to. With the indent of
-- the rows and two spaces, its help starts at column 28.
nameWidth :: Int
nameWidth = 24

-- | The row of -h, --help, which every help lists
helpRow :: OptDoc
helpRow =
  OptDoc
    { names = [Short 'h', Long "help"],
      valueName = Nothing,
      helpText = Just "Show this help text",
      defaultShown = Nothing,
      subheading = Nothing
    }

-- | The row of --version, which the help of the program lists
versionRow :: String -> OptDoc
versionRow programName =
  OptDoc
    { names = [Long "version"],
      valueName = Nothing,
      helpText = Just ("Show the version of " <> programName),
      defaultShown = Nothing,
      subheading = Nothing
    }

{- The help -}

-- | The help of the program: its logo, what it does, its usage, its
-- options, its commands by group, and its details. A blank line comes
-- before the logo, which sets it apart from the command line above it.
programHelp :: Output -> Program cmd opts -> Doc Style
programHelp output program =
  sections $
    [ Just (hardline <> logo output program.name),
      Just (sentence (proseWords known program.intro <> secretLegend output)),
      Just (programUsage program),
      Just (optionsSection known [helpRow, versionRow program.name] program.globals.rows)
    ]
      <> map (Just . groupRows) program.groups
      <> [paragraphs known program.details]
  where
    known = knownWords program
    groupRows :: CommandGroup cmd -> Doc Style
    groupRows commandGroup = titled (pretty commandGroup.title) (map (commandRow output) commandGroup.commands)

-- | The help of a command: what it does, whether it asks for a mnemonic
-- or private keys and on which computer, its usage, its arguments and
-- options, its details, and the commands they name
commandHelp :: Program cmd opts -> CommandSpec cmd -> Doc Style
commandHelp program command =
  sections
    [ Just (vcat (annotate Title (paragraph command.summary) : secretNote)),
      Just (commandUsage program command),
      titledIfAny "Arguments:" (map (optionRow known) arguments),
      Just (optionsSection known [helpRow] options),
      paragraphs known command.details,
      seeAlso (commandNamed program) (filter (/= command.name) (mentionedCommands program command.details))
    ]
  where
    known = knownWords program
    (arguments, options) = partitionRows command.args.rows
    -- A sentence or two on each line, rather than one wrapped
    -- mid-sentence. The details of a command that needs the server say
    -- how to keep the secret offline, under the options.
    secretNote = case command.secretUse of
      NoSecret -> []
      SecretOffline ->
        [ annotate OfflineNote . vcat $
            [ prose "This command asks for a mnemonic or private keys.",
              prose "Run it on an offline computer if you can."
            ]
        ]
      SecretOnline ->
        [ annotate OnlineSecretNote . vcat $
            [ prose "This command asks for a mnemonic or private keys, and it needs the server.",
              prose "So it runs on an online computer. Read below how to keep the secret offline."
            ]
        ]

-- | The report of a command line that cannot be parsed: why hw refuses
-- it, what the user may have meant, the usage of the command named, or of
-- the program when none was, and where to read more
usageError :: Refusal -> Program cmd opts -> Maybe (CommandSpec cmd) -> Doc Style
usageError refusal program command =
  sections
    [ errorDoc (Text.pack why) <$ guard (not (null why)),
      suggested known (refusalSuggestions refusal),
      Just (maybe (programUsage program) (commandUsage program) command),
      Just (annotate Muted (sentence (map pretty (words "Type") <> [typed] <> map pretty (words readMore))))
    ]
  where
    known = knownWords program
    why = refusalSentence refusal
    typed = case command of
      Just c -> pretty program.name <+> commandName c <+> annotate Option "--help"
      Nothing -> pretty program.name <+> annotate Option "--help"
    readMore = case command of
      Just c -> "for the help of " <> c.name <> "."
      Nothing -> "for the list of commands."

-- | What the user may have meant, each on a line of its own, styled as
-- the help styles a command or an option. Nothing without a suggestion.
suggested :: KnownWords -> [String] -> Maybe (Doc Style)
suggested known = \case
  [] -> Nothing
  [one] -> Just (vcat ["Did you mean this?", offered one])
  several -> Just (vcat ("Did you mean one of these?" : map offered several))
  where
    offered = indent 4 . styledWord known

-- | What optparse-applicative says is wrong with a command line it could
-- not parse, as one line of plain text: empty when it says nothing
parserErrorText :: O.ParserHelp -> String
parserErrorText = maybe "" plainText . O.unChunk . O.helpError

-- | A document of optparse-applicative as plain text on one line: its
-- documents have its own styles
plainText :: Doc ann -> String
plainText = String.renderString . layoutPretty (LayoutOptions Unbounded) . unAnnotate

-- | The logo of a program: the bits of each letter of its name as a row
-- of squares, and the name after the last row ("Haskoin.Wallet.Logo").
--
-- A square is the lower half block, which is as wide as it is high in
-- the cell of a terminal. With a space between two squares, and the
-- empty upper half of the next line, the gaps are as wide as the
-- squares.
--
-- Styled, a set bit and a clear bit are the same square, strong and
-- faint. Printed plain, nothing would tell them apart, and the bits
-- would be lost. So a clear bit is then a low line, which also reads as
-- an empty place. The rest is the same in both: the rows, and the name
-- at the same place.
logo :: Output -> String -> Doc Style
logo output name = vcat (zipWith withName [1 ..] rows)
  where
    rows = map (hsep . map square) (nameBits name)
    -- The name goes after the last row
    withName :: Int -> Doc Style -> Doc Style
    withName number squares
      | number == length rows = squares <> "  " <> annotate LogoName (pretty name)
      | otherwise = squares
    square :: Bool -> Doc Style
    square True = annotate LogoSetBit "▄"
    square False = case output of
      Styled -> annotate LogoClearBit "▄"
      Plain -> "▁"

-- | The legend of the colours of the commands that ask for a mnemonic or
-- private keys, or of the marks they have when the help is plain
secretLegend :: Output -> [Doc Style]
secretLegend output =
  theCommands SecretOffline offlineColourName
    <> text "ask for a mnemonic or private keys. Run them on an offline computer if you can."
    <> theCommands SecretOnline onlineSecretColourName
    <> text "ask for them too, and need the server, so they run on an online computer. Their help says how to keep the secret offline."
  where
    text = map pretty . words
    theCommands :: SecretUse -> String -> [Doc Style]
    theCommands use colour = case output of
      Styled -> text "The commands in" <> [annotate (commandStyle use) (pretty colour)]
      Plain -> text ("The commands marked " <> plainMark use)

programUsage :: Program cmd opts -> Doc Style
programUsage program =
  vcat
    [ usageLine (pretty program.name) (annotate Metavar (pretty program.commandUsage) : usageParts program.globals.usage),
      -- Under the first, as other ways to call the program
      indent 7 (pretty program.name <+> annotate Metavar (pretty program.commandUsage) <+> annotate Option "--help"),
      indent 7 (pretty program.name <+> annotate Option "--version")
    ]

commandUsage :: Program cmd opts -> CommandSpec cmd -> Doc Style
commandUsage program command =
  usageLine (pretty program.name <+> commandName command) (usageParts command.args.usage)

-- | "Usage: hw preparetx", then the parts of the usage, wrapped under the
-- first of them. On a narrow screen ('besideColumns'), that would leave
-- the parts half of the screen or less: they go on under the usage, two
-- columns in.
usageLine :: Doc Style -> [Doc Style] -> Doc Style
usageLine command [] = annotate Heading "Usage:" <+> command
usageLine command parts =
  pageWidth $ \page ->
    if narrow page
      then hang 2 (sentence (annotate Heading "Usage:" : command : parts))
      else annotate Heading "Usage:" <+> command <+> align (sentence parts)

-- | A heading, and its rows under it
titled :: Doc Style -> [Doc Style] -> Doc Style
titled heading rows = vcat (annotate Heading heading : rows)

-- | A heading and its rows, or nothing without rows
titledIfAny :: Doc Style -> [Doc Style] -> Maybe (Doc Style)
titledIfAny _ [] = Nothing
titledIfAny heading rows = Just (titled heading rows)

-- | The rows of the arguments, which have no name, and those of the
-- options
partitionRows :: [OptDoc] -> ([OptDoc], [OptDoc])
partitionRows rows = (filter (null . (.names)) rows, filter (not . null . (.names)) rows)

-- | The options: those without a subheading, then the rows of the options
-- the runner answers itself (-h, --help, and --version for the program),
-- then each subheading with its options under it. The subheadings come in
-- the order of their first option.
optionsSection :: KnownWords -> [OptDoc] -> [OptDoc] -> Doc Style
optionsSection known runnerRows options =
  sections (Just general : map (Just . subsection) subheadings)
  where
    general = titled "Options:" (map (optionRow known) (filter (isNothing . (.subheading)) options <> runnerRows))
    subheadings = nub (mapMaybe (.subheading) options)
    subsection title =
      vcat $
        indent 2 (annotate Subheading (pretty title))
          : map (optionRow known) (filter ((== Just title) . (.subheading)) options)

-- | A row of the help: the names of an option, or of a command, padded to
-- 'nameWidth', then its help, wrapped under itself. Names too wide for the
-- padding put the help on the next line. Two spaces part the names from the
-- help, so that the help never runs into a metavar.
--
-- On a narrow screen ('besideColumns'), the help goes below the names,
-- eight columns in, past the start of a long name, and takes the rest of
-- the screen. Beside the names, it would be a column of a word or two on
-- each line.
row :: Doc Style -> Doc Style -> Doc Style
row names description =
  pageWidth $ \page ->
    if narrow page
      then indent 2 (vcat [names, indent 8 description])
      else indent 2 (fillBreak nameWidth names <> "  " <> align description)

-- | Whether the document is laid out for a screen too narrow to show a
-- help beside what it is the help of ('besideColumns')
narrow :: PageWidth -> Bool
narrow page = maybe False (< besideColumns) (screenOf page)

-- | The narrowest screen that shows the help of a row beside its names.
-- The help starts at column 28, so it has 32 columns there, and a
-- sentence still reads.
besideColumns :: Int
besideColumns = 60

optionRow :: KnownWords -> OptDoc -> Doc Style
optionRow known doc = row (rowNames doc) (sentence (proseWords known (fromMaybe "" doc.helpText) <> defaultShown))
  where
    -- The default is kept on one line
    defaultShown = [annotate Muted (parens ("default:" <+> pretty v)) | Just v <- [doc.defaultShown]]

-- | The names of an option in its row, -p, --portfolio INT, or the metavar
-- of an argument. A long name without a short one is indented as if it
-- had one, so that the long names line up.
rowNames :: OptDoc -> Doc Style
rowNames doc = hsep (namesPart <> metavarPart)
  where
    shorts = [n | n@(Short _) <- doc.names]
    longs = [n | n@(Long _) <- doc.names]
    styledNames = map (annotate Option . pretty . nameText) (shorts <> longs)
    namesPart
      | null doc.names = []
      | null shorts = [indent 4 (hcat styledNames)]
      | otherwise = [hcat (punctuate ", " styledNames)]
    metavarPart = [annotate Metavar (pretty v) | Just v <- [doc.valueName]]

-- | A command in the list of the program: its name, then its summary.
-- Printed plain, the summary of a command that asks for a mnemonic or
-- private keys starts with its mark ('plainMark'). Styled, the colour of
-- the name says it, and a mark would say it twice.
commandRow :: Output -> CommandSpec a -> Doc Style
commandRow output command = row (commandName command) (hsep (mark <> [paragraph command.summary]))
  where
    mark = [pretty (plainMark command.secretUse) | output == Plain, command.secretUse /= NoSecret]

-- | What stands for the colour of a command in a plain help. The command
-- that puts the secret on an online computer has the stronger mark.
plainMark :: SecretUse -> String
plainMark = \case
  NoSecret -> ""
  SecretOffline -> "!"
  SecretOnline -> "!!"

-- | The name of a command, in the colour of its kind
commandName :: CommandSpec a -> Doc Style
commandName command = annotate (commandStyle command.secretUse) (pretty command.name)

commandStyle :: SecretUse -> Style
commandStyle = \case
  NoSecret -> Command
  SecretOffline -> OfflineCommand
  SecretOnline -> OnlineSecretCommand

-- | The commands the details of a command name, as "See also:"
seeAlso :: (String -> Maybe (CommandSpec cmd)) -> [String] -> Maybe (Doc Style)
seeAlso commandOf names = case mapMaybe commandOf names of
  [] -> Nothing
  commands -> Just (annotate Heading "See also:" <+> align (sentence (punctuate "," (map commandName commands))))

commandNamed :: Program cmd opts -> String -> Maybe (CommandSpec cmd)
commandNamed program word = Map.lookup word (commandMap program)

commandMap :: Program cmd opts -> Map.Map String (CommandSpec cmd)
commandMap program = Map.fromList [(c.name, c) | g <- program.groups, c <- g.commands]

{- The words of the text -}

-- | What the help recognizes in its text, to style it: the commands, by
-- name, with whether each one asks for a secret, those of them named by
-- an everyday word, the options of every command, and the metavars
data KnownWords = KnownWords
  { commands :: Map.Map String SecretUse,
    everyday :: Set.Set String,
    options :: Set.Set String,
    metavars :: Set.Set String
  }

knownWords :: Program cmd opts -> KnownWords
knownWords program =
  KnownWords
    { commands = Map.map (.secretUse) (commandMap program),
      everyday = Set.fromList program.everydayNames,
      options = Set.fromList [nameText n | r <- allRows, n <- r.names],
      metavars = Set.fromList (program.commandUsage : [v | r <- allRows, Just v <- [r.valueName]])
    }
  where
    allRows = helpRow : program.globals.rows <> [r | g <- program.groups, c <- g.commands, r <- c.args.rows]

-- | What a word of the text is, once the punctuation around it is set
-- aside
data WordKind = CommandWord SecretUse | OptionWord | MetavarWord | PlainWord

-- | A word of the text, without the punctuation around it, and what it is.
-- A word in backticks loses them: it is a command, or else a plain word.
classify :: KnownWords -> String -> (String, String, WordKind, String)
classify known word = (lead, core, kind, trail)
  where
    (lead, rest) = span (`elem` ("(\"" :: String)) word
    (trailRev, coreRev) = span (`elem` (".,;:)\"" :: String)) (reverse rest)
    body = reverse coreRev
    trail = reverse trailRev
    quoted = "`" `isPrefixOf` body && "`" `isSuffixOf` body && length body > 2
    core = if quoted then drop 1 (init body) else body
    kind
      | quoted = maybe PlainWord CommandWord (Map.lookup core known.commands)
      | Just use <- Map.lookup core known.commands, not (Set.member core known.everyday) = CommandWord use
      | Set.member core known.options = OptionWord
      | Set.member core known.metavars = MetavarWord
      | otherwise = PlainWord

-- | A word of the text, styled for what it is
styledWord :: KnownWords -> String -> Doc Style
styledWord known word = pretty lead <> styled <> pretty trail
  where
    (lead, core, kind, trail) = classify known word
    styled = case kind of
      CommandWord use -> annotate (commandStyle use) (pretty core)
      OptionWord -> annotate Option (pretty core)
      MetavarWord -> annotate Metavar (pretty core)
      PlainWord -> pretty core

-- | The words of a text, each styled
proseWords :: KnownWords -> String -> [Doc Style]
proseWords known = map (styledWord known) . words

-- | The commands a text names, each once, in the order it names them
mentionedCommands :: Program cmd opts -> String -> [String]
mentionedCommands program text = nub [core | w <- words text, (_, core, CommandWord _, _) <- [classify known w]]
  where
    known = knownWords program

-- | A line kept as written, its words styled and its spaces kept
literalLine :: KnownWords -> String -> Doc Style
literalLine known = hcat . map piece . spansOf
  where
    piece s
      | all isSpace s = pretty s
      | otherwise = styledWord known s
    spansOf [] = []
    spansOf s@(c : _) = let (a, b) = span ((== isSpace c) . isSpace) s in a : spansOf b

{- Paragraphs -}

-- | Words wrapped as a sentence, unstyled
paragraph :: String -> Doc Style
paragraph = sentence . map pretty . words

-- | Paragraphs separated by blank lines, each reflowed, except one whose
-- lines all start with a space, such as a list or an example, kept as
-- written. Their words are styled. Nothing when there is no text.
paragraphs :: KnownWords -> String -> Maybe (Doc Style)
paragraphs known text
  | null blocks = Nothing
  | otherwise = Just (sections (map (Just . block) blocks))
  where
    blocks = filter (not . null) (splitWhen (all isSpace) (lines text))
    block ls
      | all (" " `isPrefixOf`) ls = vcat (map (literalLine known) ls)
      | otherwise = sentence (proseWords known (unwords ls))

-- | The sections of a help, separated by blank lines. A section may be
-- missing.
sections :: [Maybe (Doc Style)] -> Doc Style
sections = concatWith (\a b -> a <> hardline <> hardline <> b) . catMaybes

{- The usage line -}

-- | The parts of a usage line, one for each option in a row. An optional
-- one is in brackets. A choice is in parentheses, its alternatives
-- separated by bars, as is a required option with several names. What may
-- be given several times is followed by ...
usageParts :: Usage -> [Doc Style]
usageParts = \case
  NoUsage -> []
  Sequence a b -> usageParts a <> usageParts b
  Optional NoUsage -> []
  usage -> [required usage]

-- | A usage that has to be typed, as a part of the line
required :: Usage -> Doc Style
required usage = case usage of
  Item doc | length doc.names > 1 -> parenthesized (bare usage)
  Choice _ _ -> parenthesized (bare usage)
  _ -> bare usage
  where
    parenthesized d = "(" <> d <> ")"

-- | A usage without the parentheses around it
bare :: Usage -> Doc Style
bare = \case
  NoUsage -> mempty
  Item doc -> itemDoc doc
  Sequence a b -> hsep (usageParts (Sequence a b))
  Choice a b -> concatWith (\x y -> x <+> "|" <+> y) (map required (alternatives (Choice a b)))
  -- [-c|--coin TXID:INDEX]..., rather than [-c|--coin TXID:INDEX...]
  Optional (Repeated inner) -> "[" <> bare inner <> "]..."
  Optional inner -> "[" <> bare inner <> "]"
  Repeated inner -> required inner <> "..."

alternatives :: Usage -> [Usage]
alternatives (Choice a b) = alternatives a <> alternatives b
alternatives usage = [usage]

-- | An option in the usage line, -p|--portfolio INT, or the metavar of an
-- argument
itemDoc :: OptDoc -> Doc Style
itemDoc doc = hsep (namesPart <> metavarPart)
  where
    namesPart
      | null doc.names = []
      | otherwise = [concatWith (\a b -> a <> "|" <> b) (map (annotate Option . pretty . nameText) doc.names)]
    metavarPart = [annotate Metavar (pretty v) | Just v <- [doc.valueName]]

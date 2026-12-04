{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The setup of hw: the questions plain hw asks the first time it is run,
-- when the data directory has no configuration file, and the file it
-- writes from the answers.
--
-- hw needs a few choices that it cannot make well for its user. Three
-- are the networks to show, the default network and the default type of
-- address ("Haskoin.Wallet.Config"). hw used to write a file of defaults
-- the first time any command ran. A user then found out about these
-- settings only by reading the documentation, often after receiving on a
-- type of address they did not want. So the setup asks, and explains each
-- choice in a few sentences before it does. Every other setting keeps its
-- default, and stays in the file as a comment. setconfig without an
-- option asks about them all later ("Haskoin.Wallet.Cli.SetConfig").
--
-- A fourth question asks whether hw keeps a journal for ledger, the
-- accounting program ('journalQuestion'). hw could go without asking:
-- no journal is a sound default, and it stays the default answer. The
-- question is there because the journal is a feature a user does not go
-- looking for. A user who keeps accounts learns here that hw can feed
-- them, and one who does not presses Enter. The question says what
-- ledger is, since most users of a wallet have never met it.
--
-- Only plain hw runs the setup. A command run before it is refused, and
-- told to run plain hw ('Haskoin.Wallet.Config.notSetUp'). A command does
-- not start the setup by itself: the questions would come in the middle
-- of what the user asked for, and a script would stop on them.
--
-- The questions are menus on a terminal, and lines to type elsewhere
-- ("Haskoin.Wallet.Cli.Question"). A script answers them on the input, a
-- line for each. A script may also write the configuration file itself,
-- since a file that is there means hw is set up.
--
-- = After the setup
--
-- A user who has just set hw up has no wallet yet, and may not know
-- which command makes one. So the setup ends with the commands to run
-- next ('nextSteps'): newportfolio, for a new mnemonic or for one the
-- user has already.
--
-- = The server of each network
--
-- The last questions ask for the server of each network the user chose
-- to work with ('Haskoin.Wallet.Cli.Question.Settings.hostEntry'). A
-- server sees the addresses hw asks it about, so which server hw asks is
-- the choice of the user, and hw has no default for it: a network that
-- the configuration file does not give a server has none
-- ("Haskoin.Wallet.Config"). The setup is where hw proposes the public
-- server, for the networks it has: Enter takes it, and the setup writes
-- the address in the file, where the user can see which server hw asks.
-- A network the user did not choose is not asked about, and has no
-- server.
--
-- So the number of questions follows the networks chosen: four, and one
-- for each network. A script knows that number, since it answers the
-- first question.
--
-- With one network chosen, the default network is not asked: it can only
-- be that network. The setup says so in place of the second question,
-- and writes the network as the default in the file, as it writes every
-- answer ('Haskoin.Wallet.Cli.Question.askOneIfSeveral'). A script then
-- types three lines and the server of its one network.
--
-- A chosen network may end without a server: one the public server does
-- not have, a regtest chain for instance, when the user pressed Enter.
-- hw then asks no server about it, and the user would learn it at the
-- first sync. So the steps then name the command that gives the network
-- its server.
module Haskoin.Wallet.Cli.Setup
  ( -- * Running the setup
    needsSetup,
    setupMain,
    askChoices,

    -- * What the user chose
    Choices (..),
    choiceKeys,
    choiceRows,
    doneDoc,
    nextSteps,
    journalNote,
  )
where

import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Default (def)
import Control.Monad (zipWithM)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin (Network)
import Haskoin.Wallet.Cli.Layout (flow, sentence, wordsOf)
import Haskoin.Wallet.Cli.PrettyPrinter.CommandLine (hwLine, metavarWord, optionWord)
import Haskoin.Wallet.Cli.PrettyPrinter.Config (keyRowsDoc)
import Haskoin.Wallet.Cli.PrettyPrinter.NextSteps (stepsPrinter)
import Haskoin.Wallet.Cli.Question (Asking, askEntry, askOne, askOneIfSeveral, askSeveral, askingHere, say)
import Haskoin.Wallet.Cli.Question.Settings (defaultNetworkQuestion, defaultTypeQuestion, hostEntry, journalQuestion, networksQuestion, onlyNetworkShown)
import Haskoin.Wallet.Cli.Style (Style (..), outputOf, putDoc)
import Haskoin.Wallet.Cli.Wrap (dieWith)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Config.TomlEdit (tomlValue)
import Haskoin.Wallet.Keys (AccountKind, kindName)
import Prettyprinter
import System.Environment (getArgs)
import System.IO (stdout)
import qualified Toml

{- Running the setup -}

-- | Whether this run of hw is the setup: hw was typed alone, and its data
-- directory has no configuration file. With a file, plain hw shows its
-- help, as --help does.
needsSetup :: IO Bool
needsSetup = do
  args <- getArgs
  if null args then not <$> (hasConfigFile =<< hwDataDirectory) else return False

-- | Run the setup: ask the questions, write the configuration file
-- of ~\/.hw from the answers, and say where it is and how to change it
-- later. A setup that is cancelled, or that fails, writes nothing and
-- ends hw as a failure.
--
-- The setup writes the configuration file and nothing else. A journal
-- the user asked for is written by the next command
-- ('Haskoin.Wallet.Commands.journalBeforeCommand'), and the setup says so
-- ('journalNote'). The journal is read from the database, which the
-- setup does not open: a database of an earlier hw may be there, and
-- the command that meets it says what to do.
--
-- What the setup cannot write is refused before the first question, so
-- that the user does not answer for nothing ('checkSetupCanWrite'): a
-- ~\/.hw that links to a directory that is not there, whose drive is not
-- mounted, or that cannot be created, and a configuration file that
-- cannot be written.
setupMain :: IO ()
setupMain = do
  dir <- hwDataDirectory
  done <- runExceptT $ do
    checkSetupCanWrite dir
    asking <- liftIO (askingHere "The setup")
    choices <- askChoices asking
    file <- writeFirstConfig dir (choiceKeys choices)
    return (file, choices)
  case done of
    Left problem -> dieWith problem
    Right (file, choices) -> do
      output <- outputOf stdout
      putDoc stdout output (doneDoc file (journalFile def {configDataDirectory = dir}) choices)

-- | Ask the questions, in the way given, and give what the user chose.
-- The default network is asked among the networks just chosen, since it
-- must be one hw shows. It is not asked when one network was chosen,
-- which is then the default. The server of each network chosen is asked last,
-- in the order of the networks. Its question starts on the public
-- server of the network, which Enter takes, or on no server for a
-- network the public server does not have.
askChoices :: Asking -> ExceptT String IO Choices
askChoices asking = do
  say asking introDoc
  shown <- askSeveral asking 1 networksQuestion
  defaultNetwork <- askOneIfSeveral asking 2 onlyNetworkShown (defaultNetworkQuestion shown)
  defaultType <- askOne asking 3 defaultTypeQuestion
  journal <- askOne asking 4 journalQuestion
  hosts <- zipWithM (\number net -> (,) net <$> askEntry asking number (hostEntry net (publicHost net))) [5 ..] shown
  -- A line between the last answer and what the setup wrote
  say asking mempty
  return (Choices shown defaultNetwork defaultType journal hosts)

-- | What the setup says before its first question
introDoc :: Doc Style
introDoc =
  vsep
    [ annotate Title "Welcome to hw.",
      sentence (pretty <$> Text.words "hw has no configuration file yet. A few questions set it up, and you can change every answer later.")
    ]

{- What the user chose -}

-- | What the user chose in the setup
data Choices = Choices
  { -- | The networks hw shows, in the order of the networks of a
    -- portfolio
    chosenShown :: ![Network],
    -- | The default network, one of those shown
    chosenNetwork :: !Network,
    -- | The default type of address
    chosenType :: !AccountKind,
    -- | Whether hw keeps a journal for ledger
    chosenJournal :: !Bool,
    -- | The server of each network shown, in their order: its address,
    -- or Nothing for a network the user gave no server
    chosenHosts :: ![(Network, Maybe Text)]
  }
  deriving (Eq, Show)

-- | The keys of the configuration file the choices set, with their
-- values, in the order the file shows them. Every answer is written, the
-- one that is the default of hw too: no journal, and no server for a
-- network. The file then says what the user answered.
choiceKeys :: Choices -> [(Text, Toml.Value)]
choiceKeys choices =
  [(hostKey net, Toml.Text (hostText host)) | (net, host) <- choices.chosenHosts]
    <> [ (defaultNetworkKey, Toml.Text (networkName choices.chosenNetwork)),
         (shownNetworksKey, Toml.List (Toml.Text . networkName <$> choices.chosenShown)),
         (defaultTypeKey, Toml.Text (kindName choices.chosenType)),
         (journalKey, Toml.Bool choices.chosenJournal)
       ]

-- | The choices as the setup shows them once they are written: each key
-- of the file with its value, as setconfig and showconfig show them
choiceRows :: Choices -> [(Text, Text)]
choiceRows choices =
  [ (shownNetworksKey, Text.intercalate ", " (networkName <$> choices.chosenShown)),
    (defaultNetworkKey, networkName choices.chosenNetwork),
    (defaultTypeKey, kindName choices.chosenType),
    (journalKey, tomlValue (Toml.Bool choices.chosenJournal))
  ]
    <> [(hostKey net, hostText host) | (net, host) <- choices.chosenHosts]

-- | What the setup says once the file is written: where it is, what it
-- sets, where the journal will be when the user asked for one
-- ('journalNote'), the two ways to change the settings later, and the
-- commands to run next ('nextSteps'). setconfig is in the colour of a
-- command, so that it stands out as what to type.
--
-- The first path is the configuration file, and the second the journal
-- hw keeps ('Haskoin.Wallet.Config.journalFile').
--
-- The steps come last, apart from the rest. They are what the user does
-- now, so they are the last lines on the screen. The settings above them
-- are for later.
doneDoc :: FilePath -> FilePath -> Choices -> Doc Style
doneDoc file journal choices =
  vsep $
    [flow (wordsOf "hw is set up. Your settings were written to" <> [annotate UserText (pretty file)])]
      <> keyRowsDoc (choiceRows choices)
      <> [journalNote journal | choices.chosenJournal]
      <> [ mempty,
           sentence $
             plain "To change them later, run"
               <> [annotate Command "hw setconfig" <> ","]
               <> plain "or edit that file. It lists every setting of hw, with its default.",
           mempty
         ]
      <> maybeToList (stepsPrinter (nextSteps [net | (net, Nothing) <- choices.chosenHosts]))
  where
    -- The words of a sentence, which the line breaks between
    plain :: Text -> [Doc Style]
    plain = map pretty . Text.words

-- | What the setup says of the journal the user asked for: where the
-- file will be, for the user to include it in a journal of their own,
-- and that the next command writes it. The setup writes no journal
-- itself ('setupMain'), so it does not say that the file is there.
journalNote :: FilePath -> Doc Style
journalNote journal =
  flow (wordsOf "Your next command writes the journal for ledger to" <> [annotate UserText (pretty journal)])

-- | What to run once hw is set up, for a user who chose to see the
-- networks given and gave them no server: each step with what it does
-- and its command, as the commands of a payment show their next steps.
--
-- A new user has no wallet, and no command but newportfolio works
-- without one. So the setup names it, in its two forms: a new mnemonic,
-- or a mnemonic the user has already. The help comes last, for the
-- rest. These steps do not look at the database: the setup runs before
-- hw opens it.
--
-- Between the two comes a step for each network shown that has no
-- server. The user chose to work with such a network, and hw asks no
-- server about it until it has one. The address is for the user to fill
-- in: URL stands for it. A user who gave each network a server, as most
-- do with Enter, has no such step.
nextSteps :: [Network] -> [(String, Doc Style)]
nextSteps withoutServer =
  [ ("Next, create a wallet, with a new mnemonic to write down", hwLine "newportfolio" []),
    ("Or create the wallet of a mnemonic you have already", hwLine "newportfolio" [optionWord "--existing"])
  ]
    <> [ ( name <> " has no server. To sync it, name its haskoin-store",
           hwLine "setconfig" [optionWord "--host", pretty name <> "=" <> metavarWord "URL"]
         )
         | net <- withoutServer,
           let name = Text.unpack (networkName net)
       ]
    <> [("To see what else hw does", hsep ["hw", optionWord "--help"])]

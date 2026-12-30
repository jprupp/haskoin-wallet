{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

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
-- A server sees the addresses hw asks it about, so which server hw asks
-- is the choice of the user, and hw has no default for it: a network that
-- the configuration file does not give a server has none
-- ("Haskoin.Wallet.Config"). The fifth question asks where hw learns
-- about the chain ('Haskoin.Wallet.Cli.Question.Settings.serverSourceQuestion'):
-- from an indexer that hw runs on this computer, which Enter takes, or
-- from servers that the user names. No other server sees the addresses of
-- a wallet that its own indexer serves, so it comes first. The answer
-- writes the word local for each network chosen that the indexer runs
-- on. The setup starts no indexer: it writes the file and nothing else,
-- and an indexer needs the accounts of a wallet, which the user makes
-- next. So the steps name startindexer, after newportfolio.
--
-- With servers, and for a network the indexer does not run on, the last
-- questions ask for the server of each network the user chose to work
-- with ('Haskoin.Wallet.Cli.Question.Settings.hostEntry'). The setup is
-- where hw proposes the public server, for the networks it has: Enter
-- takes it, and the setup writes the address in the file, where the user
-- can see which server hw asks. The word offline shows the network
-- without a server, as on a computer that signs offline. A network the
-- user did not choose is not asked about, and gets no key: it is hidden.
--
-- So the number of questions follows the networks chosen: five, and one
-- for each network asked about. A script knows that number, since it
-- answers the first and the fifth question. When no network chosen has
-- the indexer, the fifth question is not asked.
--
-- With one network chosen, the default network is not asked: it can only
-- be that network. The setup says so in place of the second question,
-- and writes the network as the default in the file, as it writes every
-- answer ('Haskoin.Wallet.Cli.Question.askOneIfSeveral').
--
-- A chosen network may end without a server, offline: one the public
-- server does not have, a regtest chain for instance, when the user
-- pressed Enter. hw then asks no server about it, and the user would
-- learn it at the first sync. So the steps then name the command that
-- gives the network its server.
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

import Control.Monad (zipWithM)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Default (def)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.Layout (flow, sentence, wordsOf)
import Haskoin.Wallet.Cli.PrettyPrinter.CommandLine (hwLine, metavarWord, optionWord)
import Haskoin.Wallet.Cli.PrettyPrinter.Config (keyRowsDoc)
import Haskoin.Wallet.Cli.PrettyPrinter.NextSteps (stepsPrinter)
import Haskoin.Wallet.Cli.Question (Asking, askEntry, askOne, askOneIfSeveral, askSeveral, askingHere, say)
import Haskoin.Wallet.Cli.Question.Settings (ServerSource (..), defaultNetworkQuestion, defaultTypeQuestion, hostEntry, journalQuestion, networksQuestion, onlyNetworkShown, serverSourceQuestion)
import Haskoin.Wallet.Cli.Style (Style (..), outputOf, putDoc)
import Haskoin.Wallet.Cli.Wrap (dieWith, warn)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Config.TomlEdit (tomlValue)
import Haskoin.Wallet.Failure (Failure, failureText)
import Haskoin.Wallet.Indexer.Address (runsIndexer)
import Haskoin.Wallet.Keys (AccountKind, kindName)
import Haskoin.Wallet.Network (AnyNetwork)
import Prettyprinter
import System.Environment (getArgs)
import System.IO (stdout)
import qualified Toml

{- Running the setup -}

-- | Whether this run of hw goes to the setup: hw was typed alone, and it
-- finds no configuration file in its data directory. With a file, plain
-- hw shows its help, as --help does. A configuration that hw cannot reach
-- goes there too, for its refusal: the setup says why before it asks
-- anything ('checkSetupCanWrite').
needsSetup :: IO Bool
needsSetup = do
  args <- getArgs
  if null args then (/= ConfigFileThere) <$> (configPresence =<< hwDataDirectory) else return False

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
-- mounted, or that cannot be created, a configuration that may be there
-- and that hw cannot reach, a configuration file or a
-- database that links to a file that is not there, and a configuration
-- file that cannot be written.
--
-- A ~\/.hw that was there already keeps its mode. When other users may
-- open it, the setup warns after its last output, as every command does
-- ('directoryModeWarning'). The ~\/.hw the setup creates is its owner's
-- alone.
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
    Left problem -> dieWith (failureText problem)
    Right (file, choices) -> do
      output <- outputOf stdout
      putDoc stdout output (doneDoc file (journalFile def {configDataDirectory = dir}) choices)
      mapM_ warn =<< directoryModeWarning dir

-- | Ask the questions, in the way given, and give what the user chose.
-- The default network is asked among the networks just chosen, since it
-- must be one hw shows. It is not asked when one network was chosen,
-- which is then the default. Then comes where hw learns about the chain,
-- when a network chosen has the indexer of hw: the indexer takes every
-- network it runs on. The server of each other network chosen is asked
-- last, in the order of the networks. Its question starts on the public
-- server of the network, which Enter takes, or on offline for a network
-- the public server does not have.
askChoices :: Asking -> ExceptT Failure IO Choices
askChoices asking = do
  say asking introDoc
  shown <- askSeveral asking 1 networksQuestion
  defaultNetwork <- askOneIfSeveral asking 2 onlyNetworkShown (defaultNetworkQuestion shown)
  defaultType <- askOne asking 3 defaultTypeQuestion
  journal <- askOne asking 4 journalQuestion
  -- The sizes of the question are those of the default network, or of
  -- the first network chosen that has the indexer
  (source, firstServer) <- case filter runsIndexer (defaultNetwork : shown) of
    [] -> return (ServersNamed, 5)
    sized : _ -> (,6) <$> askOne asking 5 (serverSourceQuestion sized)
  let local = [net | source == IndexerHere, net <- shown, runsIndexer net]
      asked = filter (`notElem` local) shown
  named <- zipWithM (\number net -> (,) net <$> askEntry asking number (hostEntry net (maybe OfflineNetwork (ServedBy . ServerAt) (publicHost net)))) [firstServer ..] asked
  -- A line between the last answer and what the setup wrote
  say asking mempty
  let hosts = [(net, if net `elem` local then ServedBy LocalIndexer else fromMaybe OfflineNetwork (lookup net named)) | net <- shown]
  return (Choices defaultNetwork defaultType journal hosts)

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
  { -- | The default network, one of those shown
    chosenNetwork :: !AnyNetwork,
    -- | The default type of address
    chosenType :: !AccountKind,
    -- | Whether hw keeps a journal for ledger
    chosenJournal :: !Bool,
    -- | The key of each network the user chose to show, in the order of
    -- the networks of a portfolio: the address of its server, the indexer
    -- of hw, or offline for a network the user gave no server
    chosenHosts :: ![(AnyNetwork, NetworkHost)]
  }
  deriving (Eq, Show)

-- | The keys of the configuration file the choices set, with their
-- values, in the order the file shows them. Every answer is written, the
-- one that is the default of hw too: no journal. The file then says what
-- the user answered. A network the user did not choose gets no key, which
-- hides it.
choiceKeys :: Choices -> [(Text, Toml.Value)]
choiceKeys choices =
  [(hostKey net, Toml.Text (hostText host)) | (net, host) <- choices.chosenHosts]
    <> [ (defaultNetworkKey, Toml.Text (networkName choices.chosenNetwork)),
         (defaultTypeKey, Toml.Text (kindName choices.chosenType)),
         (journalKey, Toml.Bool choices.chosenJournal)
       ]

-- | The choices as the setup shows them once they are written: each key
-- of the file with its value, as setconfig and showconfig show them
choiceRows :: Choices -> [(Text, Text)]
choiceRows choices =
  [ (defaultNetworkKey, networkName choices.chosenNetwork),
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
      <> maybeToList (stepsPrinter (nextSteps [net | (net, ServedBy LocalIndexer) <- choices.chosenHosts] [net | (net, OfflineNetwork) <- choices.chosenHosts]))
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
-- networks given: the first with the indexer of hw, the second with no
-- server. Each step comes with what it does and its command, as the
-- commands of a payment show their next steps.
--
-- A new user has no wallet, and no command but newportfolio works
-- without one. So the setup names it, in its two forms: a new mnemonic,
-- or a mnemonic the user has already. The help comes last, for the
-- rest. These steps do not look at the database: the setup runs before
-- hw opens it.
--
-- Between the two comes a step for each network the indexer of hw
-- serves: the setup starts no indexer, and an indexer needs the accounts
-- of the wallet, so it comes after newportfolio. Then a step for each
-- network shown that has no server. The user chose to work with such a
-- network, and hw asks no server about it until it has one. The address
-- is for the user to fill in: URL stands for it. A user who gave each
-- network a server, as most do with Enter, has no such step.
nextSteps :: [AnyNetwork] -> [AnyNetwork] -> [(String, Doc Style)]
nextSteps withIndexer withoutServer =
  [ ("Next, create a wallet, with a new mnemonic to write down", hwLine "newportfolio" []),
    ("Or create the wallet of a mnemonic you have already", hwLine "newportfolio" [optionWord "--existing"])
  ]
    <> [ ( "Then start the indexer of " <> name <> ", which downloads its chain",
           hwLine "startindexer" [optionWord "--network", pretty name]
         )
       | net <- withIndexer,
         let name = Text.unpack (networkName net)
       ]
    <> [ ( name <> " has no server. To sync it, name its haskoin-store",
           hwLine "setconfig" [optionWord "--host", pretty name <> "=" <> metavarWord "URL"]
         )
       | net <- withoutServer,
         let name = Text.unpack (networkName net)
       ]
    <> [("To see what else hw does", hsep ["hw", optionWord "--help"])]

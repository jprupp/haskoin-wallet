{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The command line of hw: its commands, each with its options and its
-- help, and the options that go with any command. A command is a
-- t'CommandSpec'. Each of its options is made once, as the row of the help
-- that describes it and the parser that reads it, with the builders of
-- "Haskoin.Wallet.Cli.Parser.Args". "Haskoin.Wallet.Cli.Parser.Run" runs the
-- command line, "Haskoin.Wallet.Cli.Parser.Help" lays out the help, and
-- "Haskoin.Wallet.Cli.Parser.Refusal" says why a command line is refused.
--
-- This module is the way in. 'program' lists every command, in the groups
-- of the help, and 'parserMain' reads the command line into a 'Command'
-- and the t'GlobalOptions'. The types a command line is read into are in
-- "Haskoin.Wallet.Cli.Command", which this module exports again.
--
-- The commands are in the modules below this one. Each has the name of the
-- module of "Haskoin.Wallet.Commands" that runs its commands:
--
-- * "Haskoin.Wallet.Cli.Parser.Portfolio": newportfolio, recover,
--   checkmnemonic, mnemonicsheet, portfolios, switch, deleteportfolio and
--   deletewallet
-- * "Haskoin.Wallet.Cli.Parser.WalletFile": exportwallet and importwallet
-- * "Haskoin.Wallet.Cli.Parser.Config": setconfig and showconfig
-- * "Haskoin.Wallet.Cli.Parser.Address": receive, addresses and balances
-- * "Haskoin.Wallet.Cli.Parser.Show": show
-- * "Haskoin.Wallet.Cli.Parser.Label": label
-- * "Haskoin.Wallet.Cli.Parser.Tag": tag, untag, tags, renametag and
--   deletetag
-- * "Haskoin.Wallet.Cli.Parser.Contact": newcontact, contacts and
--   deletecontact
-- * "Haskoin.Wallet.Cli.Parser.Coin": coins, lockcoin and unlockcoin
-- * "Haskoin.Wallet.Cli.Parser.Transaction": txs, pendingtxs, exporttx,
--   importtx and deletetx
-- * "Haskoin.Wallet.Cli.Parser.Activity": activity
-- * "Haskoin.Wallet.Cli.Parser.Payment": preparetx, preparesendall and fees
-- * "Haskoin.Wallet.Cli.Parser.Signing": signtx
-- * "Haskoin.Wallet.Cli.Parser.Send": send, sendall and broadcast
-- * "Haskoin.Wallet.Cli.Parser.BumpFee": bumpfee
-- * "Haskoin.Wallet.Cli.Parser.Sweep": sweep, preparesweep and signsweep
-- * "Haskoin.Wallet.Cli.Parser.Sync": sync
-- * "Haskoin.Wallet.Cli.Parser.MessageSigning": signmsg and verifymsg
-- * "Haskoin.Wallet.Cli.Parser.Backup": backup, showbackups and
--   restoredatabase
-- * "Haskoin.Wallet.Cli.Parser.Export": exportsheet
-- * "Haskoin.Wallet.Cli.Parser.Journal": exportjournal
-- * "Haskoin.Wallet.Cli.Parser.Report": report
-- * "Haskoin.Wallet.Cli.Parser.Indexer": startindexer, stopindexer,
--   indexerstatus, resyncindexer, deleteindexer and runindexer
--
-- The options that the commands of several of these modules take are in
-- "Haskoin.Wallet.Cli.Parser.Options".
module Haskoin.Wallet.Cli.Parser
  ( -- * The command line
    GlobalOptions (..),
    namedInPortfolio,
    parserMain,
    generalOptionsAlone,
    program,

    -- * What a command line is read into
    module Haskoin.Wallet.Cli.Command,
  )
where

import Control.Applicative (optional, (<|>))
import Data.Bifunctor (first)
import Data.List (intercalate)
import Data.String.Conversions (cs)
import Data.Version (showVersion)
import Haskoin (Fingerprint, textToFingerprint)
import Haskoin.Wallet.Amounts (AmountUnit, readUnit)
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Parser.Activity (activityCommand)
import Haskoin.Wallet.Cli.Parser.Address (addressesCommand, balancesCommand, receiveCommand)
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Backup (backupCommand, restoreDatabaseCommand, showBackupsCommand)
import Haskoin.Wallet.Cli.Parser.BumpFee (bumpFeeCommand)
import Haskoin.Wallet.Cli.Parser.Coin (coinsCommand, lockCoinCommand, unlockCoinCommand)
import Haskoin.Wallet.Cli.Parser.Config (setConfigCommand, showConfigCommand)
import Haskoin.Wallet.Cli.Parser.Contact (contactsCommand, deleteContactCommand, newContactCommand)
import Haskoin.Wallet.Cli.Parser.Export (exportSheetCommand)
import Haskoin.Wallet.Cli.Parser.Indexer (deleteIndexerCommand, indexerStatusCommand, resyncIndexerCommand, runIndexerCommand, startIndexerCommand, stopIndexerCommand)
import Haskoin.Wallet.Cli.Parser.Journal (exportJournalCommand)
import Haskoin.Wallet.Cli.Parser.Label (labelCommand)
import Haskoin.Wallet.Cli.Parser.MessageSigning (signMsgCommand, verifyMsgCommand)
import Haskoin.Wallet.Cli.Parser.Options (indexNamed)
import Haskoin.Wallet.Cli.Parser.Payment (feesCommand, prepareSendAllCommand, prepareTxCommand)
import Haskoin.Wallet.Cli.Parser.Portfolio (checkMnemonicCommand, deletePortfolioCommand, deleteWalletCommand, mnemonicSheetCommand, newPortfolioCommand, portfoliosCommand, recoverCommand, switchCommand)
import Haskoin.Wallet.Cli.Parser.Report (reportCommand)
import Haskoin.Wallet.Cli.Parser.Run (optionsAlone, runProgram)
import Haskoin.Wallet.Cli.Parser.Send (broadcastCommand, sendAllCommand, sendCommand)
import Haskoin.Wallet.Cli.Parser.Show (showCommand)
import Haskoin.Wallet.Cli.Parser.Signing (signTxCommand)
import Haskoin.Wallet.Cli.Parser.Sweep (prepareSweepCommand, signSweepCommand, sweepCommand)
import Haskoin.Wallet.Cli.Parser.Sync (syncCommand)
import Haskoin.Wallet.Cli.Parser.Tag (deleteTagCommand, renameTagCommand, tagCommand, tagsCommand, untagCommand)
import Haskoin.Wallet.Cli.Parser.Transaction (deleteTxCommand, exportTxCommand, importTxCommand, pendingTxsCommand, txsCommand)
import Haskoin.Wallet.Cli.Parser.WalletFile (exportWalletCommand, importWalletCommand)
import Haskoin.Wallet.Config (InPortfolio (InPortfolio))
import Haskoin.Wallet.Database.Migration (latestDatabaseVersion)
import Numeric.Natural (Natural)
import qualified Paths_haskoin_wallet as Paths
import Text.RawString.QQ (r)

-- | The options that go with any command
data GlobalOptions = GlobalOptions
  { -- | The unit of the amounts shown and typed, when --unit is given.
    -- Without it, the unit is that of the configuration file, which is
    -- read after the command line.
    globalUnit :: !(Maybe AmountUnit),
    -- | Answer in JSON
    globalJson :: !Bool,
    -- | Print a listing as it is, through no pager. A help obeys the
    -- same option, but it is shown before the options are parsed
    -- ("Haskoin.Wallet.Cli.Parser.Run").
    globalNoPager :: !Bool,
    -- | The wallet of the portfolio that a program names for its command
    -- (--in-wallet). A command line that the parser gives has it with
    -- 'globalInPortfolio' or not at all ('lineFault').
    globalInWallet :: !(Maybe Fingerprint),
    -- | The index of that portfolio in its wallet (--in-portfolio)
    globalInPortfolio :: !(Maybe Natural)
  }
  deriving (Eq, Show)

-- | The command typed, with the options that go with any command. A
-- request for help, and a command line that cannot be parsed, print what
-- they have to and leave.
parserMain :: IO (Command, GlobalOptions)
parserMain = withUnitToSet <$> runProgram program

-- | The portfolio that the command line names with --in-wallet and
-- --in-portfolio, if it names one: the two go together
namedInPortfolio :: GlobalOptions -> Maybe InPortfolio
namedInPortfolio globals = InPortfolio <$> globals.globalInWallet <*> globals.globalInPortfolio

-- | Whether a command line holds options that go with any command and
-- nothing else, as hw --json: it names no command
generalOptionsAlone :: [String] -> Bool
generalOptionsAlone = optionsAlone program

-- | setconfig writes the unit that --unit names. --unit is one of the
-- options of every command, which the parser of a command does not see. A
-- second --unit of setconfig alone would clash with it. So the unit is
-- handed to setconfig here, after both are parsed. Every other command
-- keeps the options as they are.
withUnitToSet :: (Command, GlobalOptions) -> (Command, GlobalOptions)
withUnitToSet (CommandSetConfig opts, globals) =
  (CommandSetConfig opts {unit = globals.globalUnit}, globals)
withUnitToSet parsed = parsed

-- | hw: its commands by group, the options every command takes, and the
-- help of the program
program :: Program Command GlobalOptions
program =
  Program
    { name = "hw",
      -- The database has the format of this hw: every command refuses one
      -- of another version first
      version =
        intercalate
          "\n"
          [ "Software version: " <> showVersion Paths.version,
            "Database version: " <> show latestDatabaseVersion
          ],
      commandUsage = "COMMAND",
      -- The help adds which commands ask for a mnemonic or private keys,
      -- and on which computer
      intro =
        [r|
hw is a BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash. It stores
public keys only.
|],
      everydayNames = ["newportfolio", "recover", "portfolios", "sync", "receive", "show", "addresses", "balances", "label", "tag", "tags", "contacts", "coins", "fees", "send", "sweep", "backup"],
      details =
        [r|
To start, run hw alone, without a command. It asks which networks to show,
the default network, the default type of address, whether to keep a journal
for ledger, and which server to ask about each network you chose. It writes
~/.hw/config.toml from your answers. hw refuses every command until that file
is there. Then create a
wallet and receive a payment:

  hw newportfolio                make a mnemonic and its wallet
  hw receive                     get an address to give to the payer
  hw sync                        update the portfolios from the network

A payment takes three steps:

  hw preparetx ADDRESS:AMOUNT    prepare it, without any key
  hw signtx NOSIGHASH            sign it with the mnemonic
  hw broadcast TXID              send it to the network

preparetx shows the nosigHash of the new transaction. A nosigHash is a hash
of the transaction without its signatures. It names the transaction until it
is signed. signtx shows its txid, the id the network knows it by.

`send` does the three steps in one command, on an online computer where you
type the mnemonic. sendall does the same for a payment of every coin:

  hw send ADDRESS:AMOUNT         prepare it, sign it and send it
  hw sendall ADDRESS             the same, for all the coins

To sign on an offline computer, create the portfolio there with
`newportfolio`. Copy it to the online computer with exportwallet and
importwallet. Then carry each transaction between the two computers with
preparetx --output, signtx --input and broadcast --input.

preparesweep is not marked, since it asks for private keys only with
--key-file. It needs the server, so it then reads them on an online computer.
Its help says how to keep them offline.

A command that takes a hash, or a coin TXID:INDEX, also takes its short id:
the first 8 digits of the hash, such as a1075db5, or a1075db5:1 for a coin.
The listings show the short id. When two transactions of the wallet share
those 8 digits, hw names both and asks for the full hash.

hw keeps a wallet for each mnemonic, and portfolios in each wallet. A portfolio
holds all the accounts of the wallet that have the same account index:
portfolio0 holds the accounts at index 0, on every network and for both types
of address. You never pick an account. You only say the network and the type
of address you want.

The commands work in one portfolio, the active portfolio. The first portfolio
you create becomes active. So with one mnemonic you work in portfolio0 of
wallet0 and never name it. `portfolios` marks the active portfolio with a *.
switch makes another portfolio active, until the next switch:

  hw switch 1               portfolio1 of the same wallet
  hw switch --wallet 1      portfolio0 of wallet1

Two options say which account of the active portfolio a command works on.
Each has a default. A key of the configuration file holds that default, and
setconfig sets it:

  Option            Values                        Default      Key
  --network NET     btc or bch                    btc          default-network
  --type TYPE       bip44 or bip84                bip44        default-type

A bip44 account has legacy addresses, which start with 1 on Bitcoin. A bip84
account has native SegWit addresses, which start with bc1q. Bitcoin Cash has
bip44 accounts only: it uses bip44 whatever the default says, and refuses
--type bip84.

A portfolio has accounts on eight networks. hw shows btc and bch, and hides
the six test networks, unless you change it with setconfig --show-network
and --hide-network. A hidden network is left out of every answer, and
--network cannot name it. `sync` and `recover` still work on it when it has
a server.

A payment spends the coins of the active portfolio on one network, of both
types together. hw shows a transaction as the portfolio sees it: Incoming,
Outgoing, or Internal when it moves funds between addresses of the portfolio.

A tag is a word you put on addresses and transactions to group them, as in
hw tag ADDRESS kyc. With --tag, a listing shows only the rows that have the
tag. With --untagged, it shows only the rows that have no tag. With
--spend-from-tag, a payment spends the coins at the addresses that have the
tag. `tags` lists the tags.

The address book keeps the addresses of other people, each with a label, as
in hw newcontact ADDRESS Landlord. The view of a transaction then underlines
such an address and shows its label. The Tab key completes it where you type
the recipient of a payment. `contacts` lists the contacts.

On a terminal, a listing such as `txs` goes through less: scroll it, search
it with /, and quit it with q. A listing that fits on the screen is shown as
it is. A line wider than the screen is cut at the edge of the screen, and the
right arrow key scrolls to the rest of the line. --csv FILENAME writes the
listing to a new file for a spreadsheet instead, with every row whole. A help
longer than the screen goes through less too, such as this one.

The options --unit, --json and --no-pager go before or after the command.
So do --in-wallet and --in-portfolio, with which a program that runs hw names
the portfolio a command works in, in place of the active portfolio.

hw asks a server about the chain of each network, or an indexer that it runs
on this computer, which keeps your addresses to itself. startindexer sets one
up; the manual says what it needs.

The settings are in ~/.hw/config.toml: the server, the default network, the
unit, the view of the listings, the address gap, the backups hw makes by
itself, and others. setconfig changes them: it asks about each one when you
give it no option. showconfig shows them, with the active portfolio.

The Tab key completes the commands, the options, and what the wallet holds:
wallets and portfolios, the hashes of pending transactions, coins, addresses,
tags and the contacts of the address book. The shell needs a script for
this, which hw writes. In bash, add this line to ~/.bashrc:

  source <(hw --bash-completion-script hw)

The manual explains it for zsh and fish.

Type hw COMMAND --help for the help of a command.
|],
      globals = GlobalOptions <$> unitOption <*> jsonOption <*> noPagerOption <*> inWalletOption <*> inPortfolioOption,
      noPagerName = noPagerLongName,
      lineFault = \cmd globals -> eventsWithoutJson cmd globals <|> inPortfolioFault cmd globals,
      groups =
        [ CommandGroup
            "Wallets and portfolios"
            [ newPortfolioCommand,
              recoverCommand,
              checkMnemonicCommand,
              mnemonicSheetCommand,
              exportWalletCommand,
              importWalletCommand,
              portfoliosCommand,
              switchCommand,
              setConfigCommand,
              showConfigCommand,
              deletePortfolioCommand,
              deleteWalletCommand,
              syncCommand
            ],
          CommandGroup
            "Addresses"
            [ receiveCommand,
              showCommand,
              addressesCommand,
              balancesCommand,
              labelCommand
            ],
          CommandGroup
            "Coins"
            [ coinsCommand,
              lockCoinCommand,
              unlockCoinCommand
            ],
          CommandGroup
            "Payments"
            [ feesCommand,
              sendCommand,
              sendAllCommand,
              prepareTxCommand,
              prepareSendAllCommand,
              signTxCommand,
              broadcastCommand,
              bumpFeeCommand
            ],
          CommandGroup
            "Transactions"
            [ txsCommand,
              activityCommand,
              pendingTxsCommand,
              exportTxCommand,
              importTxCommand,
              deleteTxCommand
            ],
          CommandGroup
            "Tags"
            [ tagCommand,
              untagCommand,
              tagsCommand,
              renameTagCommand,
              deleteTagCommand
            ],
          CommandGroup
            "Address book"
            [ newContactCommand,
              contactsCommand,
              deleteContactCommand
            ],
          CommandGroup
            "Sweeps"
            [ sweepCommand,
              prepareSweepCommand,
              signSweepCommand
            ],
          CommandGroup
            "Messages"
            [ signMsgCommand,
              verifyMsgCommand
            ],
          CommandGroup
            "The wallet"
            [ backupCommand,
              showBackupsCommand,
              restoreDatabaseCommand,
              exportSheetCommand,
              exportJournalCommand,
              reportCommand
            ],
          CommandGroup
            "The indexer"
            [ startIndexerCommand,
              stopIndexerCommand,
              indexerStatusCommand,
              resyncIndexerCommand,
              deleteIndexerCommand,
              runIndexerCommand
            ]
        ]
    }

-- | --events without --json, when a command line has the first and not
-- the second: the events of a sync are for a program that reads its
-- answer too, and the answer in words beside events on stderr would
-- serve no reader. The command line is refused before hw does any work.
eventsWithoutJson :: Command -> GlobalOptions -> Maybe LineFault
eventsWithoutJson cmd globals
  | writesEvents cmd && not globals.globalJson = Just (Lacks "--events" "--json")
  | otherwise = Nothing

-- | Why a command line that has --in-wallet or --in-portfolio is refused,
-- if it is, before hw does any work. The two name one portfolio
-- together, for a program: so each goes only with the other, and with
-- --json. They go only with a command that works in one portfolio
-- ('worksInOnePortfolio'): another one would do the same as without
-- them, and the program would believe its command was kept to the
-- portfolio it named. And they do not go with --wallet or --portfolio of
-- a command, which name what the command covers in another way
-- ('coverageOption').
inPortfolioFault :: Command -> GlobalOptions -> Maybe LineFault
inPortfolioFault cmd globals = case (globals.globalInWallet, globals.globalInPortfolio) of
  (Nothing, Nothing) -> Nothing
  (Just _, Nothing) -> Just (Lacks inWallet inPortfolio)
  (Nothing, Just _) -> Just (Lacks inPortfolio inWallet)
  (Just _, Just _)
    | not (worksInOnePortfolio cmd) -> Just (NotTaken [inWallet, inPortfolio] "this command line does not work in one portfolio")
    | not globals.globalJson -> Just (Lacks inWallet "--json")
    | otherwise -> (`Excludes` inWallet) <$> coverageOption cmd
  where
    inWallet = "--" <> inWalletLongName
    inPortfolio = "--" <> inPortfolioLongName

-- | The long name of --in-wallet, without its dashes
inWalletLongName :: String
inWalletLongName = "in-wallet"

-- | The long name of --in-portfolio, without its dashes
inPortfolioLongName :: String
inPortfolioLongName = "in-portfolio"

-- | --in-wallet, which names with --in-portfolio the portfolio a command
-- works in, for a program: the fingerprint of the wallet of that
-- portfolio, as portfolios --json gives it. The shell offers no value:
-- nobody types the option.
inWalletOption :: Args (Maybe Fingerprint)
inWalletOption =
  optional . option (eitherReader fingerprintTyped) $
    long inWalletLongName
      <> metavar "FINGERPRINT"
      <> help
        [r|
For a program that runs hw: the wallet of the portfolio the command works in,
in place of the active portfolio, by its fingerprint, 8 hexadecimal digits
such as bc560f95. It goes with --in-portfolio and --json, and with a command
that works in one portfolio. The command then works in that portfolio only,
whichever is active, and refuses what the portfolio does not have.
|]
  where
    fingerprintTyped :: String -> Either String Fingerprint
    fingerprintTyped typed =
      first (const ("The --in-wallet value " <> typed <> " is not a fingerprint: 8 hexadecimal digits such as bc560f95, as portfolios --json gives them")) $
        textToFingerprint (cs typed)

-- | --in-portfolio, which names with --in-wallet the portfolio a command
-- works in: the index of that portfolio in its wallet, a number, as
-- portfolios --json gives it
inPortfolioOption :: Args (Maybe Natural)
inPortfolioOption =
  optional . option (eitherReader (indexNamed "portfolio" ("The --" <> inPortfolioLongName <> " value"))) $
    long inPortfolioLongName
      <> metavar "INT"
      <> help "For a program that runs hw: the index of the portfolio the command works in, in the wallet that --in-wallet names: 0 for portfolio0. It goes with --in-wallet."

-- | --json, an option of every command: the answer as JSON, for scripts
jsonOption :: Args Bool
jsonOption =
  switch $
    short 'j'
      <> long "json"
      <> help "Print the answer as JSON, for scripts. Questions and warnings go to stderr."

-- | The long name of --no-pager. The option is parsed with the others
-- for a listing. A help is shown before anything is parsed, so the
-- program gives the runner this name to look for.
noPagerLongName :: String
noPagerLongName = "no-pager"

-- | --no-pager, an option of every command: a listing, a help or a view
-- shown before a question printed as it is, through no pager
noPagerOption :: Args Bool
noPagerOption =
  switch $
    long noPagerLongName
      <> help
        [r|
Print a listing or a help as it is, through no pager. Without it, on a
terminal, a listing or a help goes through less, or through the pager that
the environment variable HW_PAGER or PAGER names. So does a transaction
taller than the terminal that a command shows before it asks a question.
|]

-- | --unit, an option of every command: the unit of the amounts of this
-- command, in place of the one of the configuration. A word that is no
-- unit is refused with the units, as the help names them.
unitOption :: Args (Maybe AmountUnit)
unitOption =
  optional . option (eitherReader unitNamed) $
    short 'u'
      <> long "unit"
      <> metavar "UNIT"
      <> completeWith ["btc", "bch", "bit", "sat"]
      <> help
        [r|
The unit of the amounts shown, and of the amounts typed without a unit: btc,
bch, bit or sat. btc and bch both stand for whole coins, which show as btc on
Bitcoin and as bch on Bitcoin Cash. A command that reads amounts refuses the
one of the other chain, as --unit bch for a payment on btc. A bit is 100
satoshis. Without it, the unit is the one that the key unit of config.toml
names, or btc. setconfig --unit sets that key. In hw showconfig --unit, the
option takes no value and shows that key.
|]
  where
    unitNamed :: String -> Either String AmountUnit
    unitNamed word = maybe (Left (word <> " is not a unit hw knows: btc, bch, bit or sat")) Right (readUnit (cs word))

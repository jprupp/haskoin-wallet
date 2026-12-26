{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The command line of the settings: setconfig, which writes a key of the
-- configuration file for each option, or asks about every setting when it
-- is given none, and showconfig, which shows the settings.
-- "Haskoin.Wallet.Commands.Config" runs them.
module Haskoin.Wallet.Cli.Parser.Config
  ( setConfigCommand,
    showConfigCommand,
  )
where

import Control.Applicative (Alternative (..), optional)
import Control.Monad (when)
import Data.List (intercalate)
import Data.String.Conversions (cs)
import Haskoin.Wallet.Cli.Command (Command (..), SetConfig (..), ShowConfig (..))
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Options (everyNetwork, networkOptionWith, orderFlags, readNetwork, typeOptionWith, viewFlags)
import Haskoin.Wallet.Config (NetworkHost, holdsUser, hostOfText, localHostWord, localRefusal, noHostWord, offlineHostWord, userRefusal)
import Haskoin.Wallet.Indexer.Address (runsIndexer)
import Haskoin.Wallet.Network (AnyNetwork, portfolioNetworks)
import Haskoin.Wallet.Testnet3 (isDeprecatedNetwork)
import Text.RawString.QQ (r)

{- setconfig -}

-- | setconfig, which changes the settings of hw: by a question for each,
-- or by the options that name some of them
setConfigCommand :: CommandSpec Command
setConfigCommand =
  CommandSpec
    { name = "setconfig",
      secretUse = NoSecret,
      summary = "Change the settings of hw, by questions or by options",
      details =
        [r|
setconfig writes settings to the configuration file, ~/.hw/config.toml, so
that you do not have to edit it. Without an option, it asks about each
setting of hw, as the setup of the first run does:

  hw setconfig                     answer a question for each setting

Each question explains its setting and starts on the value that hw has now, so
Enter keeps it. hw writes your answers after the last question, also a value
that you kept and that the file does not set yet: a later hw with another
default then does not change it. Escape cancels, and nothing is written. One
question asks for the server of each network that hw shows. Four settings have
a question and no option: the two automatic backups, the number of requests at
once and the gap.

Seven settings are the default of an option, or have options of their own.
In a script, or to change one of them, give setconfig each option with the
value you want as the default, as you would give the option to a command:

  hw setconfig --type bip84        give out native SegWit addresses
  hw setconfig --network bch       work on Bitcoin Cash
  hw setconfig --unit sat          show and read amounts in satoshis
  hw setconfig --tabular           show the listings as tables
  hw setconfig --reverse           list the oldest transaction first

--unit sets the unit of the amounts that hw shows, and of the amounts that
you type without a unit. This help does not list it: hw --help lists it with
the options of every command. --compact, --verbose and --tabular set the view
of the listings: portfolios, addresses, balances, txs, pendingtxs and coins.
A view option given to a listing still sets the view of that one listing.

--reverse makes addresses, balances, coins, txs and pendingtxs list their
rows in the reverse order on the screen. It does for every listing what
--reverse does for one. --no-reverse brings back the usual order. Given to a
listing, it brings back the usual order for that one listing. With --json or
--csv, a listing keeps the usual order unless you give it --reverse. So a
script reads the same rows whatever the configuration file says.

setconfig also sets which networks hw shows, and the server that hw asks
about the chain of each. A portfolio has accounts on eight networks, and each
network has a key of its own, such as host-btc:

  hw setconfig --host btcreg=http://localhost:3000/    a server of your own
  hw setconfig --host btc=local                        the indexer of hw
  hw setconfig --host btctest4=offline                 shown, with no server
  hw setconfig --host bch=none                         hide bch

hw shows a network whose key names a server, local or offline, and hides the
others. Unless you chose others in the setup, hw shows btc and bch, and hides
the six test networks. hw leaves a hidden network out of every answer, no
command can name it, and hw asks no server about it.

Give the full address of the haskoin-store of the network. hw asks that
address as it is, and adds nothing to it. A server sees the addresses hw asks
it about, so hw asks none that the configuration file does not name. The
public server has btc, bch, btctest4 and bchtest4, at https://api.haskoin.com/
followed by the name of the network and a slash. The setup proposes it for the
networks you choose there. With local in place of the address, hw asks the
indexer that it runs on this computer, which startindexer starts: no other
server then sees your addresses. It runs on every network but btctest and
bchtest3. With offline, hw shows the network and asks no server about it, as
on a computer that signs offline: sync leaves it alone. You can give --host
several times. The default network is always shown. To hide it, name another
default network with --network in the same command.

setconfig also says whether hw keeps a journal of your transactions for
ledger, the command-line accounting program:

  hw setconfig --journal           keep ~/.hw/portfolios.ledger up to date
  hw setconfig --no-journal        stop, and remove that file

With --journal, hw writes the journal to ~/.hw/portfolios.ledger at once. It
is the journal that exportjournal writes. hw then writes the file again after
each command that changes the journal, such as sync, label, tag and
newcontact. Include the file in a journal of your own, and never edit it. hw
leaves a journal that did not change as it is. hw keeps no journal unless you
ask for one.

The options write the keys default-network, default-type, unit, listing-view,
listing-reverse and journal, and the key of each network, such as host-btc. The questions also write autobackup-database,
autobackup-labels, parallel-requests and gap.
setconfig leaves the rest of the file as it is, your comments too. You write
the table journal-accounts in the file yourself. showconfig shows the
settings as they are now. The portfolio that the commands work in is not a
setting of the file. It is the active portfolio, which the database keeps and
switch changes.
|],
      args =
        CommandSetConfig
          <$> ( SetConfig
                  <$> networkOptionWith "It becomes the default network. It may be a hidden network when --host shows it in the same command."
                  <*> typeOptionWith "It becomes the default type."
                  -- --unit is read with the options of every command
                  -- ('withUnitToSet')
                  <*> pure Nothing
                  <*> optional
                    ( viewFlags
                        "The listings show each element in a few lines, as they do when no view is set."
                        "The listings show every detail of each element."
                        "The listings show each element on one row of a table."
                    )
                  <*> orderFlags
                    "The listings list their rows in the reverse order on the screen, the oldest transaction first."
                    "The listings list their rows in the usual order, as they do when no order is set."
                  <*> optional
                    ( flag' True (long "journal" <> help "Keep a journal of the transactions for ledger in ~/.hw/portfolios.ledger, and update it after each command that changes it.")
                        <|> flag' False (long "no-journal" <> help "Keep no journal from now on, and remove ~/.hw/portfolios.ledger.")
                    )
                  -- The two automatic backups have a question of
                  -- setconfig, and no option
                  <*> pure Nothing
                  <*> pure Nothing
                  <*> many hostOption
                  -- So do the requests at once and the gap
                  <*> pure Nothing
                  <*> pure Nothing
              )
    }

-- | The sentence of the help of --host on the networks that hw still
-- works on and no longer recommends ('isDeprecatedNetwork'). It stands
-- where the user picks a network to show, as in the setup.
deprecatedNetworks :: String
deprecatedNetworks = intercalate " and " names <> (if length names == 1 then " is deprecated." else " are deprecated.")
  where
    names = [net.name | net <- portfolioNetworks, isDeprecatedNetwork net]

-- | The key of a network that setconfig sets: --host with a network, an
-- equals sign, and the address of the haskoin-store of that network, or
-- the word for the indexer of hw, for no server or for a hidden network.
-- The equals sign tells the two apart where a colon could not, since an
-- address has colons.
hostOption :: Args (AnyNetwork, NetworkHost)
hostOption =
  option (eitherReader readNetworkHost) $
    long "host"
      <> metavar "NETWORK=URL"
      <> help ("Whether hw shows a network from now on, and the server it asks about it: the name of the network, an equals sign, and the full address of its haskoin-store, as in btcreg=http://localhost:3000/. With " <> cs localHostWord <> " for the address, hw asks the indexer that it runs on this computer, which hw startindexer starts. With " <> cs offlineHostWord <> ", hw shows the network and asks no server about it. With " <> cs noHostWord <> ", hw hides the network. The networks are: " <> everyNetwork <> ". " <> deprecatedNetworks <> " Repeat the option for several networks.")

-- | A network and its key, as --host takes them: btc=https:\/\/...,
-- btc=local, btc=offline or btc=none. The network is any of a portfolio,
-- hidden or not: --host is how a hidden network is shown. The indexer of
-- hw is refused on a network it does not run on ('localRefusal'), and an
-- address that holds a user or a password without the address, so that
-- the refusal shows no password ('holdsUser').
readNetworkHost :: String -> Either String (AnyNetwork, NetworkHost)
readNetworkHost typed = case break (== '=') typed of
  (name, '=' : address) -> do
    net <- readNetwork name
    when (holdsUser (cs address)) (Left ("The address of " <> net.name <> " " <> userRefusal))
    host <- maybe (Left (notAHost net address)) Right (hostOfText (cs address))
    maybe (Right ()) (Left . ((show address <> " is no server of " <> net.name <> ": ") <>)) (localRefusal net host)
    return (net, host)
  _ -> Left "Give --host a network, an equals sign and the address of its server, as in btcreg=http://localhost:3000/"
  where
    notAHost net address =
      show address <> " is no address of a server: it must start with http:// or https://, as in http://localhost:3000/. Give " <> localWords net <> cs offlineHostWord <> " for no server, or " <> cs noHostWord <> " to hide the network."
    localWords :: AnyNetwork -> String
    localWords net
      | runsIndexer net = cs localHostWord <> " for the indexer of hw, "
      | otherwise = ""

{- showconfig -}

-- | showconfig, the twin of setconfig: it shows what setconfig writes,
-- and the active portfolio, which switch changes. The two together say
-- where a command without options works, and how it answers.
--
-- Without a switch it shows the settings setconfig asks about. Its
-- switches take the names of the options of setconfig, without a value,
-- so only the settings that have an option have a switch.
--
-- --unit is also the --unit UNIT of every command. After showconfig, the
-- parser takes --unit for the switch of showconfig, since the options of
-- the command come before those of every command (@programInfo@ of
-- "Haskoin.Wallet.Cli.Parser.Run"). So hw showconfig --unit shows the
-- unit, and hw showconfig --unit sat is refused: showconfig shows no
-- amount for a unit to change.
showConfigCommand :: CommandSpec Command
showConfigCommand =
  CommandSpec
    { name = "showconfig",
      secretUse = NoSecret,
      summary = "Show the settings of hw, and the active portfolio",
      details =
        [r|
showconfig shows the settings that setconfig writes, and the active
portfolio. It shows the settings as hw reads them from the configuration
file, ~/.hw/config.toml. The active portfolio is the portfolio that the
commands work in. Give the option of each value you want to see, or no option
to see every setting and the active portfolio:

  hw showconfig                  every setting, and the active portfolio
  hw showconfig --network        the default network
  hw showconfig --type --unit    the default type and the unit
  hw showconfig --portfolio      the active portfolio, with its wallet
  hw showconfig --wallet         the wallet of the active portfolio

--network, --type and --unit are the options of setconfig, without a value.
--view shows the view of the listings, which setconfig sets with --compact,
--verbose or --tabular. --reverse shows whether the listings list their rows
in the reverse order, which setconfig sets with --reverse or --no-reverse.
--journal shows whether hw keeps a journal for ledger, which setconfig sets
with --journal or --no-journal. --host shows the key of each network that hw
shows, which setconfig sets with --host: the address of its server, local for
the indexer of hw, or offline for a network without a server. The four settings that setconfig sets by a question alone have no
option here either: showconfig without an option shows them with the others.
For a key that the file does not have, showconfig shows the value that hw
uses without it.

The active portfolio is not a key of the file. The database keeps it, and
switch changes it.
|],
      args =
        CommandShowConfig
          <$> ( ShowConfig
                  <$> switch (long "network" <> help "The default network: the key default-network.")
                  <*> switch (long "type" <> help "The default type of address: the key default-type.")
                  <*> switch (long "unit" <> help "The unit of the amounts: the key unit. After showconfig, --unit takes no value.")
                  <*> switch (long "view" <> help "The view of the listings: the key listing-view.")
                  <*> switch (long "reverse" <> help "Whether the listings list their rows in the reverse order: the key listing-reverse.")
                  <*> switch (long "journal" <> help "Whether hw keeps a journal for ledger in ~/.hw/portfolios.ledger: the key journal.")
                  <*> switch (long "host" <> help "The key of each network that hw shows, with its server: the keys host-btc, host-bch and so on.")
                  <*> switch (long "portfolio" <> help "The active portfolio, with its wallet.")
                  <*> switch (long "wallet" <> help "The wallet of the active portfolio.")
              )
    }

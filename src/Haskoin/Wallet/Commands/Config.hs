{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | setconfig and showconfig: the settings the configuration file keeps.
--
-- setconfig writes a setting to the configuration file inside its
-- transaction, as its last step (@writeSettings@): when the file cannot
-- be written, the database is left as it was, so that the two never
-- disagree. Its options write the network, the type, the unit, the view
-- of the listings, their order, the networks hw shows, whether hw keeps
-- a journal, and the server of a network. Given no option, it asks its user about every setting
-- first, and runs with the answers ('setConfigAsked'). The active
-- portfolio is no key of the file: it is in the database, and switch
-- changes it ("Haskoin.Wallet.Commands.Portfolio"). showconfig reads
-- both back, and changes neither ('cmdShowConfig').
module Haskoin.Wallet.Commands.Config
  ( setConfigAsked,
    cmdSetConfig,
    cmdShowConfig,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (catMaybes, listToMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin
import Haskoin.Wallet.Amounts (unitName)
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Listing
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Cli.SetConfig (askSetConfig)
import Haskoin.Wallet.Commands.Run (runDBResponse)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Config.TomlEdit (tomlValue)
import Haskoin.Wallet.Config.View (viewName)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Keys
import qualified Toml

-- | Write keys of the configuration file of the data directory, as the
-- last step of a command: a file that cannot be written fails the
-- command, which undoes what it did in the database
writeSettings :: Config -> [(Text, Toml.Value)] -> ExceptT String (DB IO) ()
writeSettings cfg changes =
  ExceptT . liftIO . runExceptT $ setConfigKeys (configDataDirectory cfg) changes

-- | The command to run for the one that was typed. setconfig given no
-- option asks its user about every setting, and becomes the setconfig
-- of the options their answers stand for
-- ("Haskoin.Wallet.Cli.SetConfig"). Every other command is run as typed.
--
-- The questions are asked here, before the command runs, and not inside
-- it. What follows a command reads its options: the journal is written
-- or removed after a setconfig that names it
-- ('Haskoin.Wallet.Commands.Journal.journalAfter'). The answers are
-- options by then, so a journal turned on with a question is written as
-- one turned on with --journal. The user is also asked outside the
-- transaction of the command, which then never waits for an answer.
setConfigAsked :: Config -> Command -> ExceptT String IO Command
setConfigAsked cfg = \case
  CommandSetConfig opts | opts == noSettings -> CommandSetConfig <$> askSetConfig cfg
  cmd -> return cmd

-- | Write the defaults the options give to the configuration file
-- (@settingChanges@). Each is written by the name the file reads back,
-- which is also the name the answer shows.
--
-- No option at all writes nothing, and the answer has no key: the user
-- was asked about every setting, and the file held every answer already
-- ('setConfigAsked').
--
-- --journal and --no-journal only write the key here. The journal itself
-- is written or removed once the command is done (@journalAfter@), as
-- after any command that changes it. The answer says where the journal
-- is, or that it goes (@journalSwitch@). The portfolio the commands
-- work in is no default of the file: switch makes another one active.
--
-- --show-network and --hide-network change the networks hw shows
-- (@shownAfter@). The default network, the one --network names or the
-- one the file has, must be among them once the command is done
-- (@checkDefaultStaysShown@). So one command shows a network and makes it
-- the default, or hides the default network and names another. The
-- networks are written whole, in the order of the networks of a
-- portfolio, and the answer lists them.
cmdSetConfig :: Config -> SetConfig -> IO Response
cmdSetConfig cfg opts =
  runDBResponse cfg $ do
    liftEither $ checkOneHostEach opts.hosts
    shown <- liftEither $ shownAfter cfg opts.showNetworks opts.hideNetworks
    liftEither $ checkDefaultStaysShown cfg opts.network shown
    let changes = settingChanges opts shown
        file = configFile (configDataDirectory cfg)
    writeSettings cfg changes
    return $ ResponseSetConfig [(key, shownValue value) | (key, value) <- changes] file (journalSwitch cfg opts.journal)

-- | What the answer of setconfig says of the journal hw keeps, given
-- what the command wrote for the key journal: where the journal is from
-- now on, or that it goes.
--
-- A journal that is turned off when hw kept none is no news, and the
-- answer says nothing of it. "hw no longer keeps a journal" would be
-- untrue there. It is the case of a user who keeps the answer no to the
-- question of setconfig, with a file that does not set the key: the key
-- is written, and nothing else changes. A journal that is turned on
-- again still names its file, which the user is about to include.
journalSwitch :: Config -> Maybe Bool -> Maybe JournalSwitch
journalSwitch cfg written = case written of
  Just kept | kept || configJournal cfg -> Just (JournalSwitch kept (journalFile cfg))
  _ -> Nothing

-- | The keys of the configuration file that the options of setconfig
-- write, each with its value, in the order the answer shows them. The
-- networks hw shows once the command is done are given: their key is
-- written whole, when an option shows or hides a network.
settingChanges :: SetConfig -> [Network] -> [(Text, Toml.Value)]
settingChanges opts shown =
  catMaybes
    [ (defaultNetworkKey,) . Toml.Text . networkName <$> opts.network,
      (defaultTypeKey,) . Toml.Text . kindName <$> opts.kind,
      (unitKey,) . Toml.Text . unitName <$> opts.unit,
      (listingViewKey,) . Toml.Text . viewName <$> opts.view,
      (listingReverseKey,) . Toml.Bool . (== ReverseOrder) <$> opts.listingOrder,
      (journalKey,) . Toml.Bool <$> opts.journal,
      if null opts.showNetworks && null opts.hideNetworks
        then Nothing
        else Just (shownNetworksKey, Toml.List (Toml.Text . networkName <$> shown)),
      (autoBackupDatabaseKey,) . Toml.Bool <$> opts.autoBackupDatabase,
      (autoBackupLabelsKey,) . Toml.Bool <$> opts.autoBackupLabels
    ]
    <> [(hostKey net, Toml.Text (hostText host)) | net <- portfolioNetworks, Just host <- [lookup net opts.hosts]]
    <> catMaybes
      [ (parallelRequestsKey,) . Toml.Integer . toInteger <$> opts.parallelRequests,
        (gapKey,) . Toml.Integer . toInteger <$> opts.gap
      ]

-- | Refuse two --host for one network: the user cannot mean both
-- servers, and the second would silently win.
checkOneHostEach :: [(Network, Maybe Text)] -> Either String ()
checkOneHostEach hosts = case [net | (net, _) <- hosts, length (filter ((== net) . fst) hosts) > 1] of
  net : _ -> Left ("The network " <> net.name <> " is given to --host twice")
  [] -> Right ()

-- | A value of the configuration file as the answer of setconfig shows
-- it: a name without its quotes, the elements of a list with commas
-- between them, as in "btc, bch, btctest4", and any other value as the
-- file writes it
shownValue :: Toml.Value -> Text
shownValue = \case
  Toml.Text name -> name
  Toml.List elements -> Text.intercalate ", " (shownValue <$> elements)
  value -> tomlValue value

-- | Show the settings setconfig writes, as the configuration has them,
-- and the active portfolio, which switch changes. Each switch asks for
-- one of them, and no switch for all of them ('showsEverything'). A user
-- who wonders where a command works wants to see them together, and a
-- script asks for the one it reads.
--
-- No switch shows the settings setconfig asks about. The four that
-- setconfig sets by a question alone have no switch, as they have no
-- option there, and show only then. The keys come in the order of the
-- questions of setconfig.
--
-- --host shows the server of each network hw shows, a key for each
-- (@hostRows@). A hidden network is left out, as of every answer: its
-- server is in the file.
--
-- A key the file does not have shows the value hw takes without it: the
-- value the commands work with, which is what the user wants to know.
-- The keys come in one order, whatever the order of the switches.
--
-- The active portfolio is no key of the file. It is read from the
-- database, and comes after the keys. --portfolio names it with its
-- wallet, since a portfolio is named by both. --wallet names the wallet
-- alone, for a user of several mnemonics who wants to know which one the
-- commands work with. A database without any portfolio has none, which
-- the answer says. It is no failure: the question has an answer.
cmdShowConfig :: Config -> ShowConfig -> IO Response
cmdShowConfig cfg opts =
  runDBResponse cfg $ do
    active <- activeShownNow
    let file = configFile (configDataDirectory cfg)
    return $ ResponseShowConfig keys file active
  where
    included switchGiven = showsEverything opts || switchGiven
    keys =
      [(defaultNetworkKey, cs (configDefaultNetwork cfg).name) | included opts.askedNetwork]
        <> [(defaultTypeKey, kindName (configDefaultType cfg)) | included opts.askedType]
        <> [(unitKey, unitName (configUnit cfg)) | included opts.askedUnit]
        <> [(listingViewKey, viewName (configListingView cfg)) | included opts.askedView]
        <> [(listingReverseKey, switchText (configListingReverse cfg)) | included opts.askedReverse]
        <> [(shownNetworksKey, shownNetworksText (configShownNetworks cfg)) | included opts.askedShownNetworks]
        <> [(journalKey, switchText (configJournal cfg)) | included opts.askedJournal]
        <> [row | showsEverything opts, row <- backupRows]
        <> [row | included opts.askedHosts, row <- hostRows]
        <> [row | showsEverything opts, row <- serverRows]
    backupRows =
      [ (autoBackupDatabaseKey, switchText (configAutoBackupDatabase cfg)),
        (autoBackupLabelsKey, switchText (configAutoBackupLabels cfg))
      ]
    hostRows = [(hostKey net, hostText (networkHost cfg net)) | net <- configShownNetworks cfg]
    serverRows =
      [ (parallelRequestsKey, countText (configParallelRequests cfg)),
        (gapKey, countText (configGap cfg))
      ]
    countText = Text.pack . show
    -- --portfolio names the wallet too, so it wins over --wallet
    activeShownNow
      | included opts.askedPortfolio = ActivePortfolioShown <$> activePortfolioRef
      | opts.askedWallet = ActiveWalletShown . fmap refWallet <$> activePortfolioRef
      | otherwise = return ActiveNotAsked

-- | A switch of the configuration, as the file writes it and as the
-- answers of setconfig and showconfig give it: true or false
switchText :: Bool -> Text
switchText switch = if switch then "true" else "false"

-- | The networks hw shows, as the answers of setconfig and showconfig
-- give them: their names in a line, as in "btc, bch, btctest4"
shownNetworksText :: [Network] -> Text
shownNetworksText networks = Text.intercalate ", " [cs net.name | net <- networks]

-- | The networks hw shows once setconfig has shown the first ones given
-- and hidden the second ones: those of the configuration, with the ones
-- to show added and the ones to hide taken out, in the order of the
-- networks of a portfolio. Showing a network hw shows already, or hiding
-- a hidden one, changes nothing and is no error, since the file ends up
-- as asked. A network given to both options is refused: the user cannot
-- mean both.
shownAfter :: Config -> [Network] -> [Network] -> Either String [Network]
shownAfter cfg toShow toHide =
  case [net | net <- toShow, net `elem` toHide] of
    net : _ -> Left ("The network " <> net.name <> " is given to both --show-network and --hide-network")
    [] -> Right (inPortfolioOrder [net | net <- configShownNetworks cfg <> toShow, net `notElem` toHide])

-- | Refuse to leave the default network hidden: the one setconfig is
-- given with --network, or else the one of the configuration, must be
-- among the networks hw shows once the command is done. A command without
-- --network works on the default network, and would otherwise work on a
-- network hw shows nothing of. Each refusal gives the command that does
-- what the user meant.
checkDefaultStaysShown :: Config -> Maybe Network -> [Network] -> Either String ()
checkDefaultStaysShown cfg givenM shown = case givenM of
  Just net
    | net `notElem` shown ->
        Left $
          "The network "
            <> net.name
            <> " is hidden, and the default network must be one hw shows. To show it and make it the default, run: "
            <> showNetworkCommand net
            <> " --network "
            <> net.name
  Nothing
    | current `notElem` shown ->
        Left $
          "The network "
            <> current.name
            <> " is the default network, which hw always shows. To hide it, name another default in the same command"
            <> maybe "" (\other -> ", as in: hw setconfig --hide-network " <> current.name <> " --network " <> other.name) (listToMaybe shown)
  _ -> Right ()
  where
    current = configDefaultNetwork cfg

{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | setconfig without an option: a question for each setting of the
-- configuration file, and the options the answers stand for.
--
-- An option of setconfig changes one default, and suits a script and a
-- user who knows the name of the option. A user who does not know what
-- hw can be told has to read the documentation to find out. So setconfig
-- given no option asks instead, as the setup of the first run does
-- ("Haskoin.Wallet.Cli.Setup"): each setting is explained, with the
-- values it takes ("Haskoin.Wallet.Cli.Question.Settings"). The user
-- meets every setting once, and changes those they care about.
--
-- Each question starts on the value hw has now, so Enter keeps it. A
-- user who presses Enter to the end changes no setting, and one who wants
-- to change the last setting does not have to give the others again.
--
-- The server of a network is asked for each network hw shows, those the
-- user just chose in the first question. They are the networks the user
-- works with. A hidden network keeps its server, which --host changes.
-- So the number of questions follows the networks shown.
--
-- The answers become options of setconfig ('optionsOfAnswers'), and
-- setconfig then runs as if they were typed. Every answer is written,
-- unless the file holds it already: the answer that differs from the
-- configuration, and the one that keeps a default the file does not set.
-- A user who read a question and pressed Enter chose the value it
-- showed. Were that value left out of the file, a later hw with another
-- default would change it without a word: the unit of the amounts they
-- type, or the gap of their addresses. Once written, the value is theirs,
-- as an answer of the setup is. The cost is that this user no longer gets
-- a better default of a later hw, which is right: they agreed to this
-- one. A user who never ran the questions still gets it.
--
-- A key the file sets to the value of the answer is not written again.
-- So the file of a user who keeps every value a second time stays as it
-- is, byte for byte.
--
-- The server of a network starts on what hw has now too, which is no
-- server for a network the file does not name. The question says where
-- the public server of the network is, for the user to type, and does not
-- start on it: Enter must change no setting, least of all which server
-- learns the addresses of the wallet. Enter there writes that the
-- network has no server, in the word the file takes for it.
--
-- The table journal-accounts has no question: its lines are written in
-- the file, one for each tag.
module Haskoin.Wallet.Cli.SetConfig
  ( askSetConfig,
    askSettings,
    optionsOfAnswers,
  )
where

import Control.Monad (zipWithM)
import Control.Monad.Except (ExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.Command (SetConfig (..))
import Haskoin.Wallet.Cli.Listing (ListingOrder (..))
import Haskoin.Wallet.Cli.Layout (sentence)
import Haskoin.Wallet.Cli.Question (Asking, askEntry, askOne, askOneIfSeveral, askSeveral, askingHere, checking, say, startingOn)
import Haskoin.Wallet.Cli.Question.Settings
import Haskoin.Wallet.Cli.Style (Style (..))
import Haskoin.Wallet.Config
import Prettyprinter

-- | Ask the user of this run of hw about every setting, and give the
-- options of setconfig that their answers stand for: one for each answer
-- the configuration file does not hold yet. The questions are menus on a
-- terminal, and lines to type elsewhere.
--
-- The keys of the file are read first: a file that no longer reads is
-- refused before the first question, not after the last answer.
askSetConfig :: Config -> ExceptT String IO SetConfig
askSetConfig cfg = do
  fileKeys <- configFileKeys (configDataDirectory cfg)
  asking <- liftIO (askingHere "hw setconfig")
  optionsOfAnswers fileKeys cfg <$> askSettings asking cfg

-- | Ask the questions, in the way given, each starting on what the
-- configuration given has, and give the configuration the user wants.
--
-- The questions come by subject: where the commands work, how the
-- answers look, what hw keeps by itself, then the servers. The settings a
-- user is most likely to change come first, and the ones about the
-- servers, which most users leave alone, come last. The server of each
-- network shown has a question, in the order of the networks.
--
-- The default network is asked among the networks just chosen, since it
-- must be one hw shows. It starts on the default network of the
-- configuration, or on the first network shown when the user just hid
-- that one. With one network shown, it is not asked: that network is the
-- default, hw says so in place of the question
-- ('Haskoin.Wallet.Cli.Question.askOneIfSeveral'), and the key is
-- written as any other answer is ('optionsOfAnswers').
askSettings :: Asking -> Config -> ExceptT String IO Config
askSettings asking cfg = do
  say asking introDoc
  shown <- askSeveral asking 1 (checking (configShownNetworks cfg) networksQuestion)
  defaultNetwork <- askOneIfSeveral asking 2 onlyNetworkShown (startingOn (configDefaultNetwork cfg) (defaultNetworkQuestion shown))
  defaultType <- askOne asking 3 (startingOn (configDefaultType cfg) defaultTypeQuestion)
  unit <- askOne asking 4 (startingOn (configUnit cfg) unitQuestion)
  view <- askOne asking 5 (startingOn (configListingView cfg) listingViewQuestion)
  reversed <- askOne asking 6 (startingOn (configListingReverse cfg) listingReverseQuestion)
  journal <- askOne asking 7 (startingOn (configJournal cfg) journalQuestion)
  copiesDatabase <- askOne asking 8 (startingOn (configAutoBackupDatabase cfg) autoBackupDatabaseQuestion)
  copiesLabels <- askOne asking 9 (startingOn (configAutoBackupLabels cfg) autoBackupLabelsQuestion)
  hosts <- zipWithM (\number net -> (,) net <$> askEntry asking number (hostEntry net (networkHost cfg net))) [10 ..] shown
  let afterHosts = 10 + length shown
  requests <- askEntry asking afterHosts (parallelRequestsEntry (configParallelRequests cfg))
  gap <- askEntry asking (afterHosts + 1) (gapEntry (configGap cfg))
  -- A line between the last answer and what setconfig wrote
  say asking mempty
  return
    cfg
      { configShownNetworks = shown,
        configDefaultNetwork = defaultNetwork,
        configDefaultType = defaultType,
        configUnit = unit,
        configListingView = view,
        configListingReverse = reversed,
        configJournal = journal,
        configAutoBackupDatabase = copiesDatabase,
        configAutoBackupLabels = copiesLabels,
        configHosts = [(net, fromMaybe held (lookup net hosts)) | (net, held) <- configHosts cfg],
        configParallelRequests = requests,
        configGap = gap
      }

-- | What setconfig says before its first question
introDoc :: Doc Style
introDoc =
  vsep
    [ annotate Title "The settings of hw.",
      sentence (pretty <$> Text.words "The questions go through them, one for each setting, and one for the server of each network hw shows. Each one starts on the value hw has now, and Enter keeps it. hw writes your answers after the last question.")
    ]

-- | The options of setconfig that the answers stand for, given the keys
-- the configuration file sets, the configuration before the questions
-- and the one the answers ask for. A setting has an option when its
-- answer differs from the configuration, or when the file does not set
-- its key: the user then kept a default of hw, which is written so that
-- it stays what they agreed to. A setting the file sets to the answer
-- has none. A file that holds every answer gives no option at all
-- ('Haskoin.Wallet.Cli.Command.noSettings').
--
-- The networks hw shows are two lists of options: those to show, which
-- the second configuration shows and the first does not, and those to
-- hide, the other way round. setconfig writes their key whole when
-- either list names a network. So when the file does not set the key,
-- every network of the answer is one to show, and the key is written.
--
-- The servers are a list too: each network whose server differs, with
-- the server of the second configuration, and each network the second
-- configuration shows whose key the file does not set. The server of a
-- hidden network had no question, so its key is left as the file has it.
optionsOfAnswers :: [Text] -> Config -> Config -> SetConfig
optionsOfAnswers fileKeys before after =
  SetConfig
    { network = answered defaultNetworkKey configDefaultNetwork,
      kind = answered defaultTypeKey configDefaultType,
      unit = answered unitKey configUnit,
      view = answered listingViewKey configListingView,
      listingOrder = (\reversed -> if reversed then ReverseOrder else UsualOrder) <$> answered listingReverseKey configListingReverse,
      showNetworks = [net | net <- shown, not (inFile shownNetworksKey) || net `notElem` configShownNetworks before],
      hideNetworks = [net | net <- configShownNetworks before, net `notElem` shown],
      journal = answered journalKey configJournal,
      autoBackupDatabase = answered autoBackupDatabaseKey configAutoBackupDatabase,
      autoBackupLabels = answered autoBackupLabelsKey configAutoBackupLabels,
      hosts = [(net, host) | (net, host) <- configHosts after, networkHost before net /= host || (net `elem` shown && not (inFile (hostKey net)))],
      parallelRequests = answered parallelRequestsKey configParallelRequests,
      gap = answered gapKey configGap
    }
  where
    shown = configShownNetworks after
    inFile key = key `elem` fileKeys
    -- The setting of the second configuration, unless the file sets its
    -- key to it already
    answered :: (Eq a) => Text -> (Config -> a) -> Maybe a
    answered key setting
      | inFile key && setting before == setting after = Nothing
      | otherwise = Just (setting after)

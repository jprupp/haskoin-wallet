{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | label: the label of a receiving address, of a transaction or of a
-- contact, and the description of the active portfolio or of its wallet.
-- The word before the label names what is labelled. With --contact, it
-- names a contact and nothing else. 'namesNothing' is the refusal of a
-- word that names nothing, which tag and untag share, and
-- 'completedCommand' the command to type for a word typed alone, which tag
-- shares.
module Haskoin.Wallet.Commands.Label
  ( cmdLabel,
    namesNothing,
    completedCommand,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..))
import Control.Monad.Trans.Class (lift)
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Haskoin (fingerprintToText)
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.PrettyPrinter.CommandLine (shellWord)
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Answer (addressAnswer, labelledAnswer, viewOfWorkPortfolio)
import Haskoin.Wallet.Commands.Contact (NamedAddress (..), contactAnswer, contactNamed, namedAddress, notHeldOrKept, notInBook)
import Haskoin.Wallet.Commands.Run (runDBResponse)
import Haskoin.Wallet.Commands.Scope (workplaceOf)
import Haskoin.Wallet.Commands.ShortId (heldViews)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Contacts (Contact (..))
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Contact
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Failure (Failure, failWith, orFail)
import Haskoin.Wallet.Keys (kindName)
import Haskoin.Wallet.Network (AnyNetwork)
import Haskoin.Wallet.Util (checkTypedText)

-- | Label what the word before the label names: a receiving address, the
-- receiving address at a path of the portfolio the command works in, the
-- active one unless a program names another ('workplaceOf'), or a
-- transaction ('labelTransaction'). After the word portfolio or the word
-- wallet, the label is the description of that portfolio or of its wallet
-- (@describeActive@). The word is never left out: a label alone is
-- refused with what to type (@labelAlone@), and so are the names
-- portfolio0 and wallet0 (@describedByName@).
--
-- An address that is none of the wallet is looked for in the address
-- book, and its contact is labelled ('namedAddress'). With --contact, the
-- address book is the only place looked in (@labelContact@).
--
-- An address and a transaction tell where they are, so they are labelled
-- in their portfolio, whichever is active. A path means nothing without a
-- portfolio, so it is one of the active portfolio ('heldAddressAt'). An
-- address or a path the wallet has on several networks is the one on the
-- --network, the only one, or else the one on the default network
-- ('chooseOnNetwork'). --type goes only with a path without its type. An
-- address and a typed path say their type, and a transaction has none.
-- An option that would change nothing is refused rather than ignored, as
-- show refuses it.
--
-- With a portfolio named by a program, an address is one of that
-- portfolio, and a transaction one that the portfolio holds
-- ('heldViews'). The label of a transaction stays the same in every
-- portfolio that holds it.
cmdLabel :: Config -> Label -> IO Response
cmdLabel cfg opts
  | opts.contact = runDBResponse cfg (labelContact cfg opts)
  | otherwise = runDBResponse cfg $ do
      work <- workplaceOf cfg
      let word = opts.labelled
      label <- maybe (failWith (labelAlone cfg opts)) return opts.label
      for_ (indexedName word) (failWith . describedByName label)
      case readDescribed word of
        Just described -> describeActive cfg work described opts.target label
        Nothing -> do
          orFail $ checkTypedText "label" label
          labelled <- orFail (readLabelled word)
          case labelled of
            LabelledAddress typed -> do
              unless (readsAsAddress typed) $
                failWith (namesNothing "label" "the label" "ADDRESS|TXID|PATH|portfolio|wallet LABEL" typed)
              refuseType opts "an address"
              named <- namedAddress (notHeldOrKept cfg opts.target.network typed) cfg work opts.target.network typed
              case named of
                OwnAddress accId row -> addressAnswer work accId =<< labelAddress row label
                BookAddress net contact -> relabelContact net contact label
            LabelledPath kindM AddrExternal index -> do
              when (isJust kindM) $ refuseType opts "a path that starts with its type"
              portfolio <- requireWorkPortfolio work
              (accId, row) <- heldAddressAt cfg portfolio opts.target.network (kindM <|> opts.target.kind) AddrExternal index
              addressAnswer work accId =<< labelAddress row label
            LabelledPath _ AddrInternal _ ->
              failWith changeTakesNoLabel
            LabelledTx named -> do
              refuseType opts "a transaction"
              when (isJust opts.target.network) $
                failWith "label takes no --network with a transaction: its label is the same in every portfolio that holds it"
              -- One on hidden networks alone is refused before it is
              -- labelled. Otherwise it is labelled wherever it is, and
              -- shown where hw shows it.
              hash <- fst <$> heldViews cfg work named
              views <- labelTransaction hash label
              return (labelledAnswer cfg work TxLabelled views)

-- | Label the contact at an address, for label --contact.
--
-- Without the flag, an address that a wallet holds is the one of the
-- wallet, and its contact, if it has one, is out of reach
-- ('namedAddress'). A program that lets its user edit the label of a
-- contact cannot know whether a wallet came to hold the address since, and
-- would then change the label of the wallet. So the flag says what is
-- meant, and the wallets are not looked in: the command labels the contact
-- or refuses. The contact is found as deletecontact finds it
-- ('contactNamed'), and needs no portfolio.
labelContact :: Config -> Label -> ExceptT Failure (DB IO) Response
labelContact cfg opts = do
  unless (readsAsAddress typed) $
    failWith "label --contact takes the address of a contact: hw label --contact ADDRESS LABEL"
  label <- maybe (failWith (labelLeftOut "hw label --contact" "an address" opts)) return opts.label
  orFail $ checkTypedText "label" label
  refuseType opts "an address"
  (contact, net) <- contactNamed (notInBook typed) cfg opts.target.network typed
  relabelContact net contact label
  where
    typed = cs opts.labelled

-- | Set the label of a contact, which says whose address it is, and
-- answer with the contact
relabelContact :: AnyNetwork -> Contact -> Text -> ExceptT Failure (DB IO) Response
relabelContact net contact label = do
  lift $ setContactLabel net (contactAddress contact) label
  contactAnswer net (contactAddress contact)

-- | Refuse --type with something that has no use for it, named as the
-- sentence names it
refuseType :: Label -> String -> ExceptT Failure (DB IO) ()
refuseType opts what =
  when (isJust opts.target.kind) $
    failWith ("label takes no --type with " <> what)

-- | The refusal of a first word of label, tag or untag that is neither a
-- path nor a hash, and that reads as an address on no network
-- ('readsAsAddress'): it names nothing the command works on. The refusal
-- says so, then what the command takes: the user may have left out the
-- quotes of a label of two words, or put a tag first. It does not say
-- that the wallet has no such address, which is said of an address
-- (@notGeneratedOrKept@). The arguments are the command, what comes
-- after the first word, and the two as the usage line writes them.
namesNothing :: String -> String -> String -> Text -> String
namesNothing command after usage typed =
  cs typed
    <> " is not an address, a path or the id of a transaction. "
    <> command
    <> " takes what to "
    <> command
    <> " first, then "
    <> after
    <> ": hw "
    <> command
    <> " "
    <> usage

-- | The refusal of a word typed alone for label, which says what to type.
-- label once took such a word for the description of the active
-- portfolio, and a mistyped address whose label was left out replaced
-- that description (the type t'Label'). What the word was meant for
-- cannot be known, so the refusal follows what it reads as: the word
-- portfolio or wallet lacks its description, a word of the shape of
-- something label labels lacks its label ('labelledShapeOf'), and any
-- other word may be a description typed the old way, so the refusal
-- gives the command that sets it.
--
-- A program that named the portfolio of its command
-- ('configInPortfolio') gets a command that names it too
-- (@inSamePortfolio@), whatever the word: a path is one of that portfolio,
-- and an address or a transaction must be held by it. The label would go
-- to the active portfolio otherwise.
labelAlone :: Config -> Label -> String
labelAlone cfg opts
  | Just described <- readDescribed word <|> indexedName word =
      "label needs the description after " <> word <> ": hw label " <> describedWord described <> " DESCRIPTION"
  | Just shape <- labelledShapeOf word =
      labelLeftOut "hw label" shape opts <> maybe "" inSamePortfolio cfg.configInPortfolio
  | otherwise =
      "label needs what to label, then the label: hw label ADDRESS|TXID|PATH LABEL. To describe the active portfolio, run: hw label portfolio "
        <> shellWord word
        <> ". To describe its wallet, run: hw label wallet "
        <> shellWord word
  where
    word = opts.labelled

-- | The end of a command to type that works in the portfolio a program
-- named: --in-wallet and --in-portfolio, as they were typed, and --json,
-- without which hw refuses the two ("Haskoin.Wallet.Cli.Parser").
--
-- label alone needs it. tag with one word and no tag, and label and tag
-- with --contact, work in no portfolio, and their command line is refused
-- with the two options ('worksInOnePortfolio').
inSamePortfolio :: InPortfolio -> String
inSamePortfolio named =
  " --json --in-wallet " <> cs (fingerprintToText named.inPortfolioWallet) <> " --in-portfolio " <> show named.inPortfolioIndex

-- | The refusal of a word whose label was left out, with the command to
-- type ('completedCommand'). The arguments are that command up to the
-- word, what the word reads as, and the command line, for the word and its
-- options.
labelLeftOut :: String -> String -> Label -> String
labelLeftOut command shape opts =
  opts.labelled
    <> " reads as "
    <> shape
    <> ". To label it, give the label after it: "
    <> completedCommand command opts.labelled "LABEL" opts.target

-- | The command to type for a word of label or tag typed alone, whose
-- label or tags were left out. The arguments are the command up to the
-- word, the word, what comes after it, as the usage line writes it, and the
-- options that were typed.
--
-- The command keeps the --network and the --type that were typed: they
-- say which address is meant, where the wallet or the address book has it
-- on several networks, or which account a path is in. Without them, the
-- command would work on another address than the one meant. It keeps an
-- option only where label and tag take it: --network with an address or a
-- path, and --type with a path that does not start with its type. With
-- any other, the command to type would be refused in its turn.
completedCommand :: String -> String -> String -> Target -> String
completedCommand command word after target =
  unwords ([command, word, after] <> typedOptions)
  where
    typedOptions = case readLabelled word of
      Right (LabelledPath Nothing _ _) -> network <> kind
      Right (LabelledTx _) -> []
      _ -> network
    network = concat [["--network", net.name] | Just net <- [target.network]]
    kind = concat [["--type", cs (kindName accountKind)] | Just accountKind <- [target.kind]]

-- | The refusal of a portfolio or a wallet named with its index for
-- label, as in hw label portfolio1 Savings. The views write these names,
-- so a user may type one. label describes the active portfolio and its
-- wallet only, by the bare words, as every command works in the active
-- portfolio. The refusal gives that command, with the description typed.
describedByName :: Text -> Described -> String
describedByName description = \case
  DescribedPortfolio ->
    "label describes the active portfolio, by the word portfolio alone: " <> command DescribedPortfolio <> ". To describe another portfolio, switch to it first"
  DescribedWallet ->
    "label describes the wallet of the active portfolio, by the word wallet alone: " <> command DescribedWallet <> ". To describe another wallet, switch to one of its portfolios first"
  where
    command described = "hw label " <> describedWord described <> " " <> shellWord (cs description)

-- | Set the description of the portfolio the command works in, the
-- active one unless a program named another, or of its wallet, to the
-- label typed after the word portfolio or wallet. An empty description
-- removes it. The answer shows that portfolio, marked as active
-- ('viewOfWorkPortfolio'), with the description of its wallet too.
--
-- A description is of the whole portfolio, or of the whole wallet, so
-- --network and --type are refused with it.
describeActive :: Config -> Workplace -> Described -> Target -> Text -> ExceptT Failure (DB IO) Response
describeActive cfg work described target description = do
  when (isJust target.network) $ failWith (refusedOption "--network")
  when (isJust target.kind) $ failWith (refusedOption "--type")
  orFail $ checkTypedText "description" description
  portfolio <- requireWorkPortfolio work
  lift $ case described of
    DescribedPortfolio -> setPortfolioDescription portfolio.portfolioId description
    DescribedWallet -> setWalletDescription portfolio.portfolioWalletId description
  -- Read again, with the new description
  ResponsePortfolio <$> (viewOfWorkPortfolio cfg =<< getPortfolio portfolio.portfolioId)
  where
    word = describedWord described
    refusedOption option = "label takes no " <> option <> " with " <> word <> ": a description is of the whole " <> word

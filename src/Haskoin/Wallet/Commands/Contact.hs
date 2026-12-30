{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The address book, as the commands keep it: newcontact, contacts and
-- deletecontact. A contact is an address of someone else that the user
-- keeps ("Haskoin.Wallet.Contacts"). The book is of the whole database, so
-- the three commands work whichever portfolio is active.
--
-- label, tag, untag and show take a contact by its address, where they
-- take an address of the wallet ('namedAddress'): the user need not
-- remember which of the two an address is. An address that is both is
-- taken for that of the wallet: only deletecontact, and label, tag and
-- untag with --contact, which look in the address book alone
-- ('contactNamed'), then reach the contact. A transaction shows its
-- addresses that are contacts as such, with their labels
-- ('Haskoin.Wallet.Database.TxInfo.fillContacts').
module Haskoin.Wallet.Commands.Contact
  ( NamedAddress (..),
    namedAddress,
    ownAddressAt,
    contactNamed,
    notInBook,
    notHeldOrKept,
    notHeldToShow,
    contactAnswer,
    cmdNewContact,
    cmdDeleteContact,
    contactsListing,
  )
where

import Control.Monad (forM, forM_, when)
import Control.Monad.Except (ExceptT (..), throwError)
import Control.Monad.Trans.Class (lift)
import Data.List (find, genericTake, intercalate, nub)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Haskoin (Address)
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Listing
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Deletion (confirmDeletion, deleteContactNotice)
import Haskoin.Wallet.Commands.Run (runDBResponse)
import Haskoin.Wallet.Commands.Scope (heldAt, notInNamed)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Contacts (Contact (..), Holder)
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Contact
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.Tag
import Haskoin.Wallet.Failure (Failure, failWith, failureSaying, orFail)
import Haskoin.Wallet.Keys
import Haskoin.Wallet.Network (AnyNetwork (..), On (..), onNetwork, portfolioNetworks, withAnyNetwork)
import Haskoin.Wallet.PayeeAddress (LegacyForm (..), PayeeUse (..), legacyForm, legacyRefusal, payeeAddress)

-- | What an address the user typed names: an address of a wallet of the
-- database, with its account, or a contact of the address book, with its
-- network
data NamedAddress
  = OwnAddress !DBAccountId !DBAddress
  | BookAddress !AnyNetwork !Contact

-- | What an address the user typed names, for label, tag, untag and
-- show. The wallet is looked in first, as before the address book
-- existed. An address that no wallet of the database has is looked for
-- in the address book. So one command works on both kinds of address,
-- and the user need not say which kind an address is.
--
-- An address the wallet has is never a contact: newcontact refuses it.
-- Should the wallet come to hold a contact later, as after importwallet
-- adds the wallet that owns it, the address is the wallet's here too.
--
-- A contact is picked among the networks as an address of the wallet is
-- ('chooseOnNetwork'): the one on --network, or the only one, or else
-- the one on the default network. The first argument is the refusal of
-- an address that is in neither.
--
-- A program that named the portfolio of its command gets an address of
-- that portfolio or a refusal ('ownAddressAt'): the address book, which
-- is of no portfolio, is not looked in.
namedAddress :: String -> Config -> Workplace -> Maybe AnyNetwork -> Text -> ExceptT Failure (DB IO) NamedAddress
namedAddress notFound cfg work netM typed = do
  own <- lift $ findAddressByText typed
  case namedPortfolio work of
    Nothing | null own -> uncurry (flip BookAddress) <$> contactNamed notFound cfg netM typed
    _ -> (\(_, accId, row) -> OwnAddress accId row) <$> ownAmong notFound cfg work netM typed own

-- | The address of a wallet of the database that the user typed, with
-- its account and its portfolio, where the command works: what signmsg
-- takes, which signs for no contact. In the active portfolio, the
-- address is found in every portfolio ('addressByText'). With a
-- portfolio named by a program, it is found in that portfolio only. An
-- address of another portfolio, a contact and an address that the
-- database does not have are then refused with the reason
-- 'Haskoin.Wallet.Failure.NotInPortfolio', and the sentence says where
-- the address is. The first argument is the refusal of an address that
-- no wallet has.
ownAddressAt :: String -> Config -> Workplace -> Maybe AnyNetwork -> Text -> ExceptT Failure (DB IO) (Portfolio, DBAccountId, DBAddress)
ownAddressAt notHeld cfg work netM typed = ownAmong notHeld cfg work netM typed =<< lift (findAddressByText typed)

-- | 'ownAddressAt', given every row the wallets have for the address
ownAmong :: String -> Config -> Workplace -> Maybe AnyNetwork -> Text -> [(Portfolio, DBAccountId, DBAddress)] -> ExceptT Failure (DB IO) (Portfolio, DBAccountId, DBAddress)
ownAmong notHeld cfg work netM typed found = do
  forM_ (namedPortfolio work) $ \named -> when (null found) $ do
    contacts <- lift (contactsNamed typed)
    throwError . notInNamed named what . Just $
      if null contacts then "the wallet has not generated it on this computer" else "it is a contact of the address book"
  kept <- heldAt work what (\(portfolio, _, _) -> portfolioRef portfolio) found
  addressAmong (failureSaying notHeld) cfg netM typed kept
  where
    what = "The address " <> cs typed

-- | The one contact an address the user typed names, with its network,
-- or the refusal given when the address book has none with it. The wallets
-- are not looked in: deletecontact, and label, tag and untag with
-- --contact, work on the contact, whether a wallet holds its address or
-- not.
contactNamed :: String -> Config -> Maybe AnyNetwork -> Text -> ExceptT Failure (DB IO) (Contact, AnyNetwork)
contactNamed notFound cfg netM typed = do
  found <- lift $ contactsNamed typed
  case chooseOnNetwork cfg netM [(row, snd row) | row <- found] of
    Right row -> return row
    Left FoundNowhere -> failWith notFound
    Left (OnHiddenNetworks networks) -> failWith (onHiddenNetworks ("The contact " <> cs typed) networks)
    Left (NotOnGivenNetwork net networks) ->
      failWith $ "The contact " <> cs typed <> " is on " <> networksText networks <> ", not on the --network " <> net.name
    Left (OnSeveralNetworks networks) ->
      failWith $ "The contact " <> cs typed <> " is on " <> networksText (nub networks) <> ": give the --network"

-- | The refusal of label, tag and untag for an address that the wallet
-- has not generated on this computer and that is not in the address
-- book (@notGeneratedOrKept@).
notHeldOrKept :: Config -> Maybe AnyNetwork -> Text -> String
notHeldOrKept cfg = notGeneratedOrKept cfg []

-- | The refusal of show for such an address. It also says how to check
-- an address that another computer of the wallet gave out: by its path,
-- which show derives from the key of the account, whether this computer
-- generated the address or not. The offline computer generates no
-- address, and checking one there is what a user pastes it for.
--
-- show takes a path on the default network, unless --network names
-- another, and a portfolio has another address at that path on each
-- network. So the command names the network of the address, when hw knows
-- it: the --network typed, or else the only shown network that reads the
-- address, when it is not the default one. Without it, the user would
-- compare the address with one of another network, and take the wallet for
-- tampered with. When several shown networks read the address and none of
-- them is the default one, hw does not know which it is, and the command
-- leaves the network to the user (@networkToGive@).
--
-- A Bitcoin Cash network reads an address in its legacy form here, as it
-- does wherever an address names something of the wallet. The advice of
-- newcontact goes by other networks (@contactChoice@), so the two commands
-- of one refusal may name two networks.
notHeldToShow :: Config -> Maybe AnyNetwork -> Text -> String
notHeldToShow cfg netM typed =
  notGeneratedOrKept
    cfg
    ["To check an address that another computer of the wallet gave out, give its path, as receive printed it: hw show PATH" <> pathNetwork]
    netM
    typed
  where
    shown = onShownNetworks cfg id (onNetwork <$> readingNetworks typed)
    pathNetwork = case (netM, shown) of
      (Just net, _) -> networkOption net
      (Nothing, [only]) -> networkUnlessDefault cfg only
      (Nothing, several)
        | configDefaultNetwork cfg `elem` several -> ""
        | otherwise -> networkToGive

-- | The refusal of an address that no wallet of the database has
-- generated and that is not in the address book, with the advice of the
-- command, a sentence each, before the way to keep an address of
-- somebody else.
--
-- It says what this computer knows, and not that the address is none of
-- the wallet: it may well be one. A computer holds the addresses it
-- generated, when receive gave them out or a sync found them paid. The
-- same wallet on another computer, such as the offline one, has not
-- generated the addresses the first one gave out. "The wallet has no
-- address" was false there: a careful user took it for a sign that the
-- online computer was tampered with, and a careless one added an address
-- of the wallet to the address book.
--
-- hw does not look for the address among those the accounts would
-- derive next. Such a search has an end, a thousand addresses for
-- instance, and a chain of a computer that never synced starts at zero:
-- the search would find the address in a small wallet, and deny it again
-- in a large one, after the user learned to trust the answer. A path
-- names an address at any size, so the refusal of show sends there.
--
-- An address that the --network typed does not read is refused as
-- newcontact refuses it (@notAddressOf@), and no command is advised. One
-- without the --network typed would work on another network: newcontact
-- added a contact of btc for an address given with --network btctest4.
--
-- An address that only hidden networks read is refused as anything else
-- on hidden networks alone is ('onHiddenNetworks'), with the command
-- that shows one of them. Every advice here ends in a refusal for it:
-- newcontact keeps no contact on a hidden network, and a path needs the
-- --network of the address. Showing the network is the first step.
--
-- The command that adds a contact keeps the --network typed: without it,
-- newcontact would add the address on another network, or ask for the
-- network again. The address is then written as hw writes it on that
-- network, since newcontact refuses the legacy form on Bitcoin Cash. With
-- no --network typed, the command is the one that newcontact would take
-- (@newContactAdvice@).
--
-- The word is an address: the commands refuse before one that reads as
-- an address on no network, as what it is (@namesNothing@), and show
-- takes such a word for a file.
notGeneratedOrKept :: Config -> [String] -> Maybe AnyNetwork -> Text -> String
notGeneratedOrKept cfg advice netM typed
  | Just net <- netM, net `notElem` reading = notAddressOf typed net
  | Just command <- commandToAdd =
      intercalate ". " $
        ["The wallet has not generated the address " <> cs typed <> " on this computer, and it is not in the address book"]
          <> advice
          <> ["To add an address of somebody else to the address book, run: " <> command]
  | otherwise = onHiddenNetworks ("The address " <> cs typed) reading
  where
    reading = onNetwork <$> readingNetworks typed
    commandToAdd = case netM of
      Just given -> listToMaybe [newContactCommand (contactText addr) (networkOption given) | On net addr <- readingNetworks typed, AnyNetwork net == given]
      Nothing -> newContactAdvice cfg typed <$> contactChoice cfg typed

-- | The command that adds an address typed without --network to the
-- address book, from what newcontact does with that address. The command
-- must do what the sentence says, so it follows the rules of newcontact
-- ('ContactChoice'), and not the networks that read the address.
--
-- It names the network of the contact when that is not the default one: hw
-- takes a legacy address for a contact on Bitcoin, and a user who works on
-- Bitcoin Cash sees so before the contact is made. Where newcontact would
-- refuse the legacy form, it gives the CashAddr form. That form is not the
-- same on every test network. When the networks left to choose from write
-- it in two ways, no command fits them all, and there is one for each
-- form.
newContactAdvice :: Config -> Text -> ContactChoice -> String
newContactAdvice cfg typed = \case
  AddedOn (On net _) -> newContactCommand typed (networkUnlessDefault cfg (AnyNetwork net))
  OnOneOf _ -> newContactCommand typed networkToGive
  InCashAddrForm legacies -> intercalate ", or run: " (withForm <$> NonEmpty.groupWith (legacyCashAddr . snd) legacies)
  where
    withForm :: NonEmpty (AnyNetwork, LegacyForm) -> String
    withForm ((net, legacy) :| others) =
      newContactCommand legacy.legacyCashAddr (if null others then networkUnlessDefault cfg net else networkToGive)

-- | The command that adds an address to the address book, with the words
-- that give its network, if any
newContactCommand :: Text -> String -> String
newContactCommand address network = "hw newcontact " <> cs address <> " LABEL" <> network

-- | The refusal of an address that does not read on the network of
-- --network
notAddressOf :: Text -> AnyNetwork -> String
notAddressOf typed net = cs typed <> " is not an address of " <> net.name

-- | The --network option at the end of a command hw advises
networkOption :: AnyNetwork -> String
networkOption net = " --network " <> net.name

-- | The --network option at the end of a command hw advises, for a network
-- that is not the default one. A command works on the default network
-- without the option, and an advice stays as short as what the user would
-- type.
networkUnlessDefault :: Config -> AnyNetwork -> String
networkUnlessDefault cfg net
  | net == configDefaultNetwork cfg = ""
  | otherwise = networkOption net

-- | The end of a command hw advises where the address may be on several
-- networks and hw cannot tell which: --network with the word NETWORK, for
-- the user to fill in. Without it, the command would work on the default
-- network, which the address is not of, or be refused until the network is
-- given.
networkToGive :: String
networkToGive = " --network NETWORK"

-- | The answer showing a contact of a network as it is now, read again
-- by its address after a command that changed it
contactAnswer :: AnyNetwork -> Text -> ExceptT Failure (DB IO) Response
contactAnswer net address = do
  contactM <- lift $ contactAt net address
  maybe (failWith ("The address book has no contact " <> cs address)) (return . ResponseContact net) contactM

-- | Add an address of somebody else to the address book, with its label,
-- if any, and its tags, and answer with the contact.
--
-- The network of the contact is the one --network names, where the
-- address must read. Without it, it is the only shown network the
-- address reads on, or else the default network, when the address reads
-- there. Most addresses read on one network. An address of a test
-- network reads on the others. hw does not guess past the default: the
-- user is asked for --network. A legacy address is a contact on Bitcoin:
-- Bitcoin Cash takes the address of somebody else in the CashAddr form
-- alone (@contactNetwork@).
--
-- An address of a wallet of the database is refused, with where it is.
-- The address book is for the addresses of others. An address of the
-- wallet has a path, a label and tags of its own, and the views name it
-- by them. Two labels for one address would disagree sooner or later.
-- The check looks on the network of the contact alone: the same address
-- on another network is another chain, where the wallet may not hold it.
--
-- An address of the wallet that this computer has not generated yet is
-- taken: hw cannot know it (@notGeneratedOrKept@). Once the wallet holds
-- it, contacts, sync and the answer of the address say so
-- ("Haskoin.Wallet.Contacts").
cmdNewContact :: Config -> NewContact -> IO Response
cmdNewContact cfg opts =
  runDBResponse cfg $ do
    On net addr <- orFail $ contactNetwork cfg opts.network opts.address
    let address = contactText addr
    held <- lift $ heldRowsOnNetwork (const True) net [addr]
    forM_ (Map.elems held) $ \(portfolio, row) -> do
      -- The command advised names the network when the wallets hold the
      -- address on another one too: it would work on that one otherwise
      networkWords <- lift $ networkWhenSeveral net <$> findAddressByText address
      failWith $
        cs address
          <> " is an address of the wallet: "
          <> cs (maybe (pathText (addrPath row)) poolPathText (addrPoolPath (AnyNetwork net) row))
          <> " of "
          <> cs (portfolioText portfolio)
          <> ". The address book is for the addresses of others. "
          -- A change address takes no label, so label would refuse it
          <> ( if dBAddressInternal row
                 then "A change address takes tags, and no label. To tag it, run: hw tag " <> cs address <> " TAG" <> networkWords
                 else "To label it, run: hw label " <> cs address <> " LABEL" <> networkWords
             )
    addContact net addr (fromMaybe "" opts.label)
    lift $ tagContact net address opts.tags
    contactAnswer (AnyNetwork net) address

-- | The network a new contact is on, and its address read there: see
-- 'cmdNewContact'. A word that reads as an address on no network is
-- refused as no address. One that reads on hidden networks alone is
-- refused with the way to show one.
--
-- A contact is an address of somebody else, so a Bitcoin Cash network
-- reads the CashAddr form alone ("Haskoin.Wallet.PayeeAddress"). A legacy
-- address is then a contact on a network of Bitcoin, whatever the default
-- network. It is refused on the Bitcoin Cash network of --network, and
-- where hw shows no network of Bitcoin that reads it, with its CashAddr
-- form to give instead.
--
-- Without --network, 'contactChoice' settles the network.
contactNetwork :: Config -> Maybe AnyNetwork -> Text -> Either String (On Address)
contactNetwork cfg netM typed = case netM of
  Just (AnyNetwork net) -> case (payeeAddress net typed, legacyForm net typed) of
    (Just addr, _) -> Right (On net addr)
    (Nothing, Just legacy) -> Left (legacyOn (AnyNetwork net) legacy)
    (Nothing, Nothing) -> Left (notAddressOf typed (AnyNetwork net))
  Nothing -> case contactChoice cfg typed of
    Just (AddedOn reading) -> Right reading
    Just (OnOneOf networks) -> Left (readsOnSeveral networks)
    Just (InCashAddrForm ((net, legacy) :| [])) -> Left (legacyOn net legacy)
    Just (InCashAddrForm several) -> Left (readsOnSeveral (fst <$> NonEmpty.toList several))
    Nothing
      | null hidden -> Left (cs typed <> " is not an address")
      | otherwise -> Left (onHiddenNetworks ("The address " <> cs typed) hidden)
  where
    hidden = onNetwork <$> contactReadings typed
    legacyOn net legacy = legacyRefusal ContactAddress net (pure legacy)
    readsOnSeveral networks = "The address " <> cs typed <> " reads on " <> networksText networks <> ": give the --network"

-- | What newcontact does with an address typed without --network, that a
-- network hw shows reads. The advice of the commands that find an address
-- nowhere is built from it too (@newContactAdvice@), so that the command
-- advised does what it says.
data ContactChoice
  = -- | It adds the contact on this network
    AddedOn !(On Address)
  | -- | It asks which of these networks the contact is on: none of them is
    -- the default one
    OnOneOf ![AnyNetwork]
  | -- | It asks for the CashAddr form: the address is in the legacy form,
    -- and hw shows no network of Bitcoin that reads it. The networks are
    -- those of Bitcoin Cash that the contact may be on: one, or several
    -- when none of them is the default one.
    InCashAddrForm !(NonEmpty (AnyNetwork, LegacyForm))

-- | What newcontact does with an address typed without --network
-- ('ContactChoice'), or Nothing when no network hw shows reads it. Among
-- several networks, the contact is on the default one, if it is one of
-- them.
contactChoice :: Config -> Text -> Maybe ContactChoice
contactChoice cfg typed = case (readings, legacies) of
  ([], []) -> Nothing
  ([], firstOne : others) -> Just $ InCashAddrForm (maybe (firstOne :| others) pure (settled fst legacies))
  _ -> Just $ maybe (OnOneOf (onNetwork <$> readings)) AddedOn (settled onNetwork readings)
  where
    readings = onShownNetworks cfg onNetwork (contactReadings typed)
    legacies = onShownNetworks cfg fst [(AnyNetwork net, legacy) | AnyNetwork net <- portfolioNetworks, Just legacy <- [legacyForm net typed]]
    settled :: (reading -> AnyNetwork) -> [reading] -> Maybe reading
    settled _ [only] = Just only
    settled networkOf several = find ((== configDefaultNetwork cfg) . networkOf) several

-- | The networks of a portfolio, hidden or not, where a text is the
-- address of a new contact, each with the address it reads
-- ('payeeAddress')
contactReadings :: Text -> [On Address]
contactReadings typed = [On net addr | AnyNetwork net <- portfolioNetworks, Just addr <- [payeeAddress net typed]]

-- | Delete a contact from the address book, by its address, and answer
-- with the contact as it was. The contact is found as label, tag and untag
-- with --contact find it: on --network, or the only one, or else on the
-- default network ('contactNamed').
--
-- The user is asked first, unless --yes, and shown the contact with its
-- label ('confirmDeletion', 'deleteContactNotice'). The command deletes
-- no funds and no key, and the copy of the labels hw keeps after each
-- change holds the address book as it was before (@backUpLabels@).
--
-- A contact whose address a wallet of the database holds is found here
-- too, and the question then says where the wallet holds the address.
-- label, tag and untag find such a contact as well with --contact.
-- Without that flag, they take its address for that of the wallet, as
-- show does ('namedAddress').
cmdDeleteContact :: Config -> Text -> Maybe AnyNetwork -> Bool -> IO Response
cmdDeleteContact cfg typed netM yes =
  runDBResponse cfg $ do
    (contact, net) <- contactNamed (notInBook typed) cfg netM typed
    holderM <- lift $ withAnyNetwork net (`contactHolder` contact)
    confirmDeletion yes (deleteContactNotice contact holderM) "Delete the contact?"
    lift $ deleteContact net (contactAddress contact)
    return (ResponseContactDeleted net contact)

-- | The refusal of deletecontact, and of label, tag and untag with
-- --contact, for an address the address book does not have
notInBook :: Text -> String
notInBook typed = "The address book has no contact " <> cs typed <> ". hw contacts lists them."

-- | The address book, a section for each network hw shows that has
-- contacts, or for the one --network keeps, in the order of the labels
-- ('Haskoin.Wallet.Contacts.contactOrder'), or in its reverse with
-- --reverse. A contact names the one to go on after, by its address: the
-- listing starts in the section of its network.
--
-- That address is read as the listing writes it, which is as a new
-- contact is read ('payeeAddress'): in a section of Bitcoin Cash, the
-- CashAddr form alone. A script pages with the address of the last row
-- it got. Read in either form, the legacy address of a contact of
-- Bitcoin also named the contact of Bitcoin Cash with the same key, and
-- the listing refused to go on after a row of its own. An address that
-- two test networks write the same way is still in two sections, and
-- still refused ('sectionOfAddress'): taking the section of the default
-- network there would loop, or skip, when the page ended in the other.
--
-- With a filter of tags, the listing keeps the contacts that have any
-- one of the tags, and those without a tag when asked for. Each contact
-- comes with all of its tags, kept or not. A word that is no tag is
-- refused, as in the other listings.
--
-- A contact whose address a wallet of the database holds comes with that
-- address of the wallet ('listedContacts'), so that the listing marks it:
-- the contact is still there, and nothing else shows it any more.
--
-- An address book is typed by hand and holds few rows, so each section
-- is read whole, and its table sizes its columns to all of its contacts
-- ("Haskoin.Wallet.Database.Contact").
--
-- The listing is the same whichever portfolio is active, and works in a
-- database without any: the address book is of the whole database.
contactsListing :: Config -> Maybe AnyNetwork -> TagFilter -> Paging Text -> ExceptT Failure (DB IO) Sections
contactsListing cfg netM kept paging = do
  _ <- requireTags kept.keptTags
  let listed = [net | net <- portfolioNetworks, isShown cfg net, maybe True (== net) netM]
      rowsOf :: AnyNetwork -> ExceptT Failure (DB IO) [(Contact, Maybe Holder)]
      rowsOf net = do
        contacts <- lift $ withAnyNetwork net (`listedContacts` kept)
        return $ case listedOrder paging of
          UsualOrder -> contacts
          ReverseOrder -> reverse contacts
      section net startM =
        Listing
          { listingStart = startM,
            listingRows = \afterM countM -> do
              contacts <- rowsOf net
              let following = case afterM of
                    Nothing -> contacts
                    Just cursor -> drop 1 $ dropWhile ((/= cursor) . contactAddress . fst) contacts
              return $ maybe id genericTake countM following,
            listingCursor = Right . contactAddress . fst,
            listingAnswer = \contacts -> ResponseContacts [(net, contacts) | not (null contacts)],
            listingWhole = True,
            listingShownEmpty = False
          }
  (from, startM) <- case paging.pagingAfter of
    Nothing -> return (listed, Nothing)
    Just typed -> do
      orFail (afterAnAddress typed)
      held <- forM listed $ \named'@(AnyNetwork net) -> do
        contacts <- rowsOf named'
        let named = [contactText addr | Just addr <- [payeeAddress net typed]]
        return (named', listToMaybe [contactAddress contact | (contact, _) <- contacts, contactAddress contact `elem` named])
      found <- orFail $ sectionOfAddress typed held
      case found of
        Just (i, address) -> return (drop i listed, Just address)
        Nothing -> failWith ("The contact " <> cs typed <> " is not among the contacts listed")
  return $ Sections paging.pagingMax (zipWith section from (startM : repeat Nothing))

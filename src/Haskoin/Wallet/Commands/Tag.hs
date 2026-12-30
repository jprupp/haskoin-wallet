{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tags, as the commands manage them: tag, untag, tags, renametag and
-- deletetag. A tag is a word the user puts on addresses and transactions
-- ("Haskoin.Wallet.Tags"). Tags are of the whole database, so the five
-- commands work whichever portfolio is active.
--
-- The listings keep the rows of a tag ("Haskoin.Wallet.Commands.TagFilter"),
-- a payment spends the coins at the addresses of one, and its new change
-- address takes the tags its coins share when asked
-- ('Haskoin.Wallet.Database.PendingTx.changeTakesTags'). tag and untag go
-- down the chain of change of an address when asked
-- ("Haskoin.Wallet.Database.ChangeChain"). A payment that spends coins of
-- different tags together asks first
-- ('Haskoin.Wallet.Commands.Payment.confirmMixing').
--
-- With --contact, tag and untag work on a contact of the address book and
-- on nothing else (@retagContactAt@).
module Haskoin.Wallet.Commands.Tag
  ( cmdTag,
    cmdUntag,
    cmdTags,
    cmdRenameTag,
    cmdDeleteTag,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, when)
import Control.Monad.Except (ExceptT (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_)
import Data.Maybe (isJust, isNothing)
import Data.String.Conversions (cs)
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Prompt
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Commands.Answer (labelledAnswer, retaggedAnswer)
import Haskoin.Wallet.Commands.Contact (NamedAddress (..), contactAnswer, contactNamed, namedAddress, notHeldOrKept, notInBook)
import Haskoin.Wallet.Commands.Deletion (confirmDeletion, deleteTagNotice)
import Haskoin.Wallet.Commands.Label (completedCommand, namesNothing)
import Haskoin.Wallet.Commands.Run (readDBResponse, runDBResponse)
import Haskoin.Wallet.Commands.Scope (workplaceOf)
import Haskoin.Wallet.Commands.ShortId (heldViews)
import Haskoin.Wallet.Commands.TagLock (tellingStopped)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Contacts (Contact (..))
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.ChangeChain (ChainRetagged (..), retagChangeChain)
import Haskoin.Wallet.Database.Contact
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.Tag
import Haskoin.Wallet.Failure (Failure, failWith, orFail)
import Haskoin.Wallet.Network (AnyNetwork (..), On (..))
import Haskoin.Wallet.Tags (ShownTag (..), Tag, readTag, tagText)

-- | Put tags on what the first word names, besides the tags it has: an
-- address of the wallet, the address at a path of the portfolio the
-- command works in ('workplaceOf'), or a transaction, as label finds
-- each ('readLabelled'). Then give each
-- tag the colour of --color, if any. With no tag after the first word,
-- that word is a tag, and the command only sets it up: its colour, and
-- whether it locks its coins (@setUpTag@). --lock-coins and
-- --unlock-coins go with a tag alone. Beside something to tag they
-- would read as locking the coins of that address, which they do not:
-- the tag locks the coins of every address that has it.
-- With --with-change, the change down the chain of the payments of an
-- address takes the tags too (@retagNamed@). With --contact, the first
-- word is the address of a contact, and never a tag to set up
-- (@retagContactAt@).
--
-- An address and a transaction tell where they are, so they are tagged in
-- their portfolio, whichever is active. A change address takes tags, at
-- its path or by itself, though it takes no label: a tag says which
-- group the coins of an address belong to, and the change of a payment
-- belongs to one as much as what was received
-- ("Haskoin.Wallet.Database.Tag"). A transaction is tagged in every
-- portfolio that holds it ('retagTransaction'). An option that would
-- change nothing is refused rather than ignored, as label refuses it.
--
-- A tag that locks its coins may come to lock a coin that a pending
-- transaction spends: the user is told ('tellingStopped'). A tag on a
-- contact locks no coin, so --contact does not read the pending
-- transactions for that.
--
-- A program names the portfolio of what it tags, and not that of a tag
-- typed alone, which is set up for the whole database
-- ('Haskoin.Wallet.Cli.Command.worksInOnePortfolio'). The colour of
-- --color beside something to tag is of the whole database too.
cmdTag :: Config -> TagOptions -> IO Response
cmdTag cfg opts =
  runDBResponse cfg . (if opts.contact then id else tellingStopped) $
    case opts.tags of
      []
        | opts.contact -> failWith (contactTagsLeftOut opts)
        | otherwise -> setUpTag opts
      tag : _ | opts.lockCoins || opts.unlockCoins -> do
        let (option, forOneCoin) =
              if opts.lockCoins
                then ("--lock-coins", "To lock one coin, use lockcoin.")
                else ("--unlock-coins", "To unlock one coin, use unlockcoin.")
            word = cs (tagText tag)
        failWith $
          option
            <> " goes with a tag alone, and is about the coins at every address that has the tag: hw tag "
            <> word
            <> " "
            <> option
            <> ". "
            <> forOneCoin
      tags
        | opts.contact -> do
            colour tags
            retagContactAt cfg AddTags opts.first tags opts.withChange opts.target
        | otherwise -> do
            work <- workplaceOf cfg
            colour tags
            retagNamed cfg work AddTags opts.first tags opts.withChange opts.target
  where
    -- The colours first, so that the answer shows the tags in them. A
    -- refusal of what to tag undoes them with the rest.
    colour :: [Tag] -> ExceptT Failure (DB IO) ()
    colour tags = for_ opts.color $ \colorM -> lift (forM_ tags (`setTagColor` colorM))

-- | Set up the tag typed alone, and answer with the tag as tags lists
-- it: give it a colour or remove its colour (--color), make it lock its
-- coins (--lock-coins) or stop it (--unlock-coins). The tag is made if
-- the database had none of that name: a tag can be coloured before it
-- is used, and can lock its coins before it has any, so that the first
-- one it receives is locked. --unlock-coins makes no tag: there is
-- nothing to unlock, and the word was most likely mistyped.
--
-- A tag that locks its coins already is locked again without a word,
-- and so for one unlocked twice. The answer shows what the tag does
-- now, and a script can run the command without asking first.
--
-- Without an option there is nothing to do, and the user most likely left
-- out the tags of an address or of a transaction, so the refusal says how
-- to give them. A word that has the shape of something tag tags, such as
-- a short id, and that is no tag of the database yet, is refused too, for
-- the same reason: tag would otherwise make a tag out of the id of a
-- transaction. A tag of that shape that exists is coloured as any other.
-- --network, --type and --with-change name nothing beside a tag, and are
-- refused.
setUpTag :: TagOptions -> ExceptT Failure (DB IO) Response
setUpTag opts = do
  let typed = opts.first
      forgotten = tagsAfterIt "hw tag" typed opts.target
  when (opts.lockCoins && opts.unlockCoins) $
    failWith "--lock-coins and --unlock-coins say opposite things: give one of them"
  when (isNothing opts.color && not (opts.lockCoins || opts.unlockCoins)) $
    failWith $ case labelledShapeOf typed of
      Just shape -> typed <> " reads as " <> shape <> ". " <> forgotten
      Nothing -> "tag needs what to tag, then the tags: hw tag ADDRESS|TXID|PATH TAG. To colour the tag " <> typed <> ", add --color COLOR"
  tag <- case readTag (cs typed) of
    Right tag -> return tag
    Left refusal -> failWith $ case labelledShapeOf typed of
      Just shape -> typed <> " reads as " <> shape <> ", not as a tag. " <> forgotten
      Nothing -> refusal
  heldM <- lift $ heldTag tag
  for_ (labelledShapeOf typed) $ \shape ->
    when (isNothing heldM) $
      failWith (typed <> " reads as " <> shape <> ", and is no tag yet. " <> forgotten)
  -- After the word was read: a word that is no tag, typed with --color
  -- and the --network of an address, lacks its tags, and is told so
  when (isJust opts.target.network) $
    failWith "tag takes no --network with a tag alone: a tag is the same in the whole database"
  when (isJust opts.target.kind) $
    failWith "tag takes no --type with a tag alone: a tag is the same in the whole database"
  when opts.withChange $
    failWith "tag takes no --with-change with a tag alone: nothing is tagged"
  when (opts.unlockCoins && isNothing heldM) $ failWith (noSuchTag tag)
  for_ opts.color $ lift . setTagColor tag
  when (opts.lockCoins || opts.unlockCoins) $ lift (setTagLocksCoins tag opts.lockCoins)
  ResponseTags . filter ((== tag) . shownTag . (.tagUseTag)) <$> lift tagUses

-- | The advice for a word typed alone that reads as something to tag,
-- whose tags were left out: the command to type, with the options typed
-- that go with the word ('completedCommand'). The first argument is the
-- command up to the word.
tagsAfterIt :: String -> String -> Target -> String
tagsAfterIt command word target =
  "To tag it, give the tags after it: " <> completedCommand command word "TAG" target

-- | The refusal of tag --contact with one word and no tag. Without the
-- flag, such a word is a tag to set up. With it, the word is an address
-- whose tags were left out, or it names no contact.
contactTagsLeftOut :: TagOptions -> String
contactTagsLeftOut opts
  | readsAsAddress (cs opts.first) =
      opts.first <> " reads as an address. " <> tagsAfterIt "hw tag --contact" opts.first opts.target
  | otherwise = takesContact AddTags

-- | Take tags off what the first word names, which is found as tag finds
-- it. A tag it does not have is refused, and nothing is changed: the
-- command fails, which undoes the tags it took off before. With
-- --with-change, a tag the address does not have still comes off the
-- change addresses down its chain (@retagNamed@). With --contact, the
-- tags come off a contact of the address book (@retagContactAt@).
cmdUntag :: Config -> Untag -> IO Response
cmdUntag cfg opts
  | opts.contact = runDBResponse cfg $ retagContactAt cfg RemoveTags opts.tagged opts.tags opts.withChange opts.target
  | otherwise = runDBResponse cfg $ do
      work <- workplaceOf cfg
      retagNamed cfg work RemoveTags opts.tagged opts.tags opts.withChange opts.target

-- | Put tags on the contact at an address, or take them off, for tag and
-- untag with --contact.
--
-- Without the flag, an address that a wallet holds is the one of the
-- wallet, and its contact, if it has one, is out of reach
-- ('namedAddress'). A tag meant for the contact would then go on the
-- address of the wallet, where a tag that locks its coins locks them. So
-- the flag says what is meant, and the wallets are not looked in: the
-- command tags the contact or refuses. The contact is found as
-- deletecontact finds it ('contactNamed'), and needs no portfolio.
retagContactAt :: Config -> Retag -> String -> [Tag] -> Bool -> Target -> ExceptT Failure (DB IO) Response
retagContactAt cfg retag word tags withChange target = do
  unless (readsAsAddress typed) $ failWith (takesContact retag)
  refuseType retag target "an address"
  refuseWithChange retag withChange noChangeOfContact
  (contact, net) <- contactNamed (notInBook typed) cfg target.network typed
  retagContact retag net contact tags
  where
    typed = cs word

-- | The refusal of tag or untag with --contact for a first word that is
-- not an address: what the command takes
takesContact :: Retag -> String
takesContact retag =
  command <> " --contact takes the address of a contact: hw " <> command <> " --contact ADDRESS TAG"
  where
    command = retagCommand retag

-- | Put tags on a contact of the address book, or take them off, and
-- answer with the contact as it is now. It takes tags as an address of
-- the wallet does, and untag is refused a tag it does not have.
retagContact :: Retag -> AnyNetwork -> Contact -> [Tag] -> ExceptT Failure (DB IO) Response
retagContact retag net contact typedTags = do
  case retag of
    AddTags -> lift $ tagContact net address tags
    RemoveTags -> do
      missing <- lift $ untagContact net address tags
      unless (null missing) $
        failWith ("The contact " <> cs address <> " does not have " <> tagsNamed missing)
  contactAnswer net address
  where
    address = contactAddress contact
    tags = nubOrd typedTags

-- | The command that puts tags on, or takes them off, as its refusals
-- name it
retagCommand :: Retag -> String
retagCommand = \case
  AddTags -> "tag"
  RemoveTags -> "untag"

-- | Refuse --type with something that has no use for it, named as the
-- sentence names it
refuseType :: Retag -> Target -> String -> ExceptT Failure (DB IO) ()
refuseType retag target what =
  when (isJust target.kind) $
    failWith (retagCommand retag <> " takes no --type with " <> what)

-- | Refuse --with-change, when it was typed, with something that has no
-- chain of change, named with the reason
refuseWithChange :: Retag -> Bool -> String -> ExceptT Failure (DB IO) ()
refuseWithChange retag withChange what =
  when withChange $
    failWith (retagCommand retag <> " takes no --with-change with " <> what)

-- | A contact, as the refusal of --with-change names it, with the reason
noChangeOfContact :: String
noChangeOfContact = "a contact: its payments are not of the wallet, so hw knows no change of them"

-- | Put tags on what a word names, or take them off, and answer with it
-- as it is now: the address, or the transaction as each portfolio that
-- holds it sees it. The word is read as label reads it ('readLabelled'):
-- a path, a hash, or else an address. --network tells apart an address or
-- a path the wallet has on several networks, and --type completes a path
-- typed without its type. An address that is none of the wallet is looked
-- for in the address book, and its contact takes the tags
-- ('namedAddress').
--
-- With --with-change, the change down the chain of the payments of an
-- address of the wallet follows it
-- ("Haskoin.Wallet.Database.ChangeChain"), and the answer lists the
-- change addresses that did. Only such an address has a chain: the option
-- is refused with a transaction or a contact.
--
-- With a portfolio named by a program, an address is one of that
-- portfolio and never a contact, and a transaction one that the
-- portfolio holds ('heldViews'), as for label.
retagNamed :: Config -> Workplace -> Retag -> String -> [Tag] -> Bool -> Target -> ExceptT Failure (DB IO) Response
retagNamed cfg work retag word typedTags withChange target = do
  named <- orFail (readLabelled word)
  case named of
    LabelledAddress typed -> do
      -- The user most likely put a tag first
      unless (readsAsAddress typed) $
        failWith (namesNothing (retagCommand retag) "the tags" "ADDRESS|TXID|PATH TAG" typed)
      refuseType retag target "an address"
      found <- namedAddress (notHeldOrKept cfg target.network typed) cfg work target.network typed
      case found of
        OwnAddress accId row -> retagAddress accId row
        BookAddress net contact -> do
          refuseWithChange retag withChange noChangeOfContact
          retagContact retag net contact tags
    LabelledPath kindM addrType index -> do
      when (isJust kindM) $ refuseType retag target "a path that starts with its type"
      portfolio <- requireWorkPortfolio work
      (accId, row) <- heldAddressAt cfg portfolio target.network (kindM <|> target.kind) addrType index
      retagAddress accId row
    LabelledTx hashNamed -> do
      refuseType retag target "a transaction"
      refuseWithChange retag withChange "a transaction: the tags that go down the chain of change are those of an address"
      when (isJust target.network) $
        failWith (retagCommand retag <> " takes no --network with a transaction: its tags are the same in every portfolio that holds it")
      -- One on hidden networks alone is refused before it is tagged.
      -- Otherwise it is tagged wherever it is, and shown where hw shows
      -- it.
      hash <- fst <$> heldViews cfg work hashNamed
      views <- retagTransaction retag hash tags
      return (labelledAnswer cfg work edit views)
  where
    -- A tag typed twice is typed once: untag would otherwise look for
    -- it again once it is off, and say that the address does not have it
    tags = nubOrd typedTags
    edit = case retag of
      AddTags -> TxTagged
      RemoveTags -> TxUntagged
    -- untag is refused a tag the address does not have. With
    -- --with-change it still goes down the chain, and is refused only
    -- when no change address had the tags either: a user who forgot
    -- the option the first time runs the command again with it, and
    -- the address has lost the tag by then.
    retagAddress accId row = do
      missing <- case retag of
        AddTags -> [] <$ lift (tagAddress row tags)
        RemoveTags -> lift $ untagAddress row tags
      followedM <-
        if withChange
          then do
            On _ pool <- accountPool <$> getAccountById accId
            Just <$> retagChangeChain retag pool row tags
          else return Nothing
      onContact <- tagsOfContactAt accId row missing
      let lacked = "The address " <> cs (dBAddressAddress row) <> " does not have " <> tagsNamed missing
      case (missing, (.chainChanged) <$> followedM) of
        ([], _) -> return ()
        (_, Nothing) -> failWith (lacked <> onContact)
        (_, Just []) -> failWith (lacked <> ", and no change address down the chain of its payments has " <> oneOrMore missing "it" "them" <> onContact)
        (_, Just _) -> liftIO $ tell terminal (lacked <> ": " <> oneOrMore missing "it" "they" <> " came off the change addresses alone")
      retaggedAnswer work retag followedM accId row
    -- What the refusal of untag adds for an address of the wallet that
    -- is also in the address book, when its contact has tags the address
    -- lacks: the user saw them in contacts, and untag denies them. A
    -- wallet came to hold the address of the contact, so the command
    -- works on the address of the wallet ('namedAddress'). It says what
    -- takes the tags off the contact, and what deletes the contact. The
    -- two commands name the network when the address is a contact on
    -- another one too: they would work on that one otherwise.
    tagsOfContactAt :: DBAccountId -> DBAddress -> [Tag] -> ExceptT Failure (DB IO) String
    tagsOfContactAt accId row missing = do
      AnyNetwork net <- accountNetwork <$> getAccountById accId
      let address = dBAddressAddress row
      contactM <- lift $ contactAt net address
      networkWords <- lift $ networkWhenSeveral net <$> contactsNamed address
      return $ case [tag | Just contact <- [contactM], tag <- shownTag <$> contactTags contact, tag `elem` missing] of
        [] -> ""
        had ->
          ". The contact of the address book at this address has "
            <> tagsNamed had
            <> ", but the wallet holds the address now, and untag works on the address of the wallet. To take "
            <> oneOrMore had "it" "them"
            <> " off the contact, run: hw untag --contact "
            <> unwords (cs address : [cs (tagText tag) | tag <- had])
            <> networkWords
            <> ". To delete the contact, run: hw deletecontact "
            <> cs address
            <> networkWords
    -- A word for the tags a sentence named before
    oneOrMore :: [Tag] -> String -> String -> String
    oneOrMore named one several = if length named == 1 then one else several

-- | List every tag of the database, with its colour and with how many
-- addresses and transactions have it, in every portfolio: a tag is of the
-- whole database
cmdTags :: Config -> IO Response
cmdTags cfg = readDBResponse cfg (ResponseTags <$> lift tagUses)

-- | Give a tag a new name in the whole database: on every address and
-- every transaction that has it, in every portfolio, and on every contact
-- of the address book. The tag keeps its colour. The answer shows the tag
-- as it is now, with what has it.
--
-- A new name that another tag has is refused, unless --merge asks for the
-- two to become one ('renameTag'). A merge cannot be taken apart, so it
-- never happens by a slip of the keyboard: the refusal names the option.
-- With --merge, the second word must be a tag. One that is none was most
-- likely mistyped, and a rename to the mistyped word would look done.
--
-- A word that is no tag has nothing to rename and is refused, as
-- deletetag refuses it. So is a new name equal to the old one, which
-- happens when only the capital letters differ: there is one tag for
-- both, and the user is told so rather than shown a rename that changed
-- nothing.
--
-- The command asks no question. Nothing is deleted without --merge, and
-- --merge is the word that agrees to a merge. The copy of the labels hw
-- keeps after each change holds the tags as they were before it
-- (@backUpLabels@). A merge into a tag that locks its coins may lock a
-- coin that a pending transaction spends: the user is told
-- ('tellingStopped').
cmdRenameTag :: Config -> RenameTag -> IO Response
cmdRenameTag cfg opts =
  runDBResponse cfg . tellingStopped $ do
    _ <- requireTags [opts.oldTag]
    when (opts.oldTag == opts.newTag) $
      failWith ("The tag is named " <> old <> " already. Capital letters are taken as small ones.")
    takenM <- lift $ heldTag opts.newTag
    case (takenM, opts.merge) of
      (Just _, False) ->
        failWith ("There is a tag " <> new <> " already. To merge " <> old <> " into it, add --merge: hw renametag " <> old <> " " <> new <> " --merge")
      (Nothing, True) ->
        failWith ("There is no tag " <> new <> " to merge " <> old <> " into. hw tags lists the tags. To rename " <> old <> ", leave out --merge.")
      _ -> return ()
    lift $ renameTag opts.oldTag opts.newTag
    uses <- lift tagUses
    use <- case filter ((== opts.newTag) . shownTag . (.tagUseTag)) uses of
      [use] -> return use
      _ -> failWith (noSuchTag opts.newTag)
    return $ if opts.merge then ResponseTagMerged opts.oldTag use else ResponseTagRenamed opts.oldTag use
  where
    old = cs (tagText opts.oldTag)
    new = cs (tagText opts.newTag)

-- | Delete a tag from the whole database: from every address and every
-- transaction that has it, in every portfolio, and from every contact of
-- the address book, with its colour. The answer gives the tag as it was,
-- as tags gives it, with how many had it. A word that is no tag is
-- refused, since there is nothing to delete, and the user most likely
-- mistyped it.
--
-- The user is asked first, unless --yes, and told how many have the tag
-- ('confirmDeletion', 'deleteTagNotice'). The command deletes no funds,
-- no key and no label, but it is easy to take for untag, and it takes
-- the tag off everything at once. The copy of the labels hw keeps after
-- each change holds the tags as they were before it (@backUpLabels@).
cmdDeleteTag :: Config -> Tag -> Bool -> IO Response
cmdDeleteTag cfg tag yes =
  runDBResponse cfg $ do
    _ <- requireTags [tag]
    uses <- lift tagUses
    use <- case filter ((== tag) . shownTag . (.tagUseTag)) uses of
      [use] -> return use
      _ -> failWith (noSuchTag tag)
    confirmDeletion yes (deleteTagNotice use) ("Delete the tag " <> cs (tagText tag) <> "?")
    had <- lift (deleteTag tag)
    -- The counts of what the deletion took the tag off
    return $ ResponseTagDeleted use {tagUseAddresses = had.deletedFromAddresses, tagUseTxs = had.deletedFromTxs, tagUseContacts = had.deletedFromContacts}

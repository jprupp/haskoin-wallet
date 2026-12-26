{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | A recipient as the user types it on the command line: an address, or an
-- address and its amount after a colon, ADDRESS:AMOUNT. preparetx needs the
-- amount of every recipient ('readPayments'). preparesendall and the
-- --sweep-to addresses of preparesweep also take an address without one,
-- which receives a part of what remains once the others and the fee are
-- paid ('readRecipients', 'shareAmounts').
--
-- A recipient is an address of somebody else: on a Bitcoin Cash network it
-- must be in the CashAddr form, and its legacy form is refused with the
-- CashAddr form to give instead ("Haskoin.Wallet.PayeeAddress"). The
-- recipients in the legacy form are refused together, before anything
-- else, so that one refusal converts them all.
--
-- An address given twice is refused ('checkPaidOnce'), and so is change
-- that goes to an address the payment pays ('checkChangeApart'). Each
-- would be two outputs to one address. That is most often a recipient
-- pasted twice, which would be paid twice. The user who wants several
-- coins at one address asks for them with --repeat-address. The
-- alternatives were turned down. Joining the amounts into one output
-- pays a recipient pasted twice without a word. Building the outputs
-- without a question, as hw did, leaves the user to spot the address
-- twice in the transaction.
module Haskoin.Wallet.Tx.Recipient
  ( Share (..),
    readRecipients,
    readPayments,
    readRecipient,
    readPayment,
    recipientAddress,
    checkAddressReads,
    recipientByLabel,
    labelNotAddress,
    checkPaidOnce,
    checkChangeApart,
    checkSharing,
    shareAmounts,
    isNotCovered,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (forM_, guard, unless, when)
import Data.List (isPrefixOf, mapAccumL, nub)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin (Address, KnownNetwork, Network, SomeNetwork (..), addrToText, allNets, textToAddr)
import Haskoin.Wallet.Amounts (AmountUnit, amountWithUnit, readAmount)
import Haskoin.Wallet.Network (HwNetwork)
import Haskoin.Wallet.PayeeAddress (LegacyForm, PayeeUse (..), legacyForm, legacyRefusal, payeeAddressE)
import Haskoin.Wallet.Util (notAnAddress)
import Numeric.Natural (Natural)

-- | What a recipient gets
data Share
  = -- | The amount the user typed, in satoshis
    Fixed !Natural
  | -- | A part of what remains once the fixed amounts and the fee are paid
    Remainder
  deriving (Eq, Show)

-- | The recipients as typed, each read as 'readRecipient' reads it. Those
-- in the legacy form on a Bitcoin Cash network are refused first, in one
-- refusal (@refuseLegacyForms@).
readRecipients :: (HwNetwork n) => Network n -> AmountUnit -> [Text] -> Either String [(Address n, Share)]
readRecipients net unit typed = refuseLegacyForms net typed >> mapM (readRecipient net unit) typed

-- | The recipients of a payment as typed, each read as 'readPayment'
-- reads it, after the same refusal of the legacy form
readPayments :: (HwNetwork n) => Network n -> AmountUnit -> [Text] -> Either String [(Address n, Natural)]
readPayments net unit typed = refuseLegacyForms net typed >> mapM (readPayment net unit) typed

-- | Refuse the recipients typed in the legacy form on a Bitcoin Cash
-- network, all in one refusal that gives the CashAddr form of each
-- ('legacyRefusal'). A payment to twenty legacy addresses is then
-- converted from one answer, and not from twenty.
refuseLegacyForms :: (HwNetwork n) => Network n -> [Text] -> Either String ()
refuseLegacyForms net typed = maybe (Right ()) (Left . legacyRefusal PaidAddress net) (nonEmpty legacies)
  where
    legacies = nub (mapMaybe recipientLegacyForm typed)
    -- The address of a recipient is the whole text, or what comes before
    -- its amount
    recipientLegacyForm :: Text -> Maybe LegacyForm
    recipientLegacyForm recipient = legacyForm net recipient <|> (legacyForm net . fst =<< withAmount recipient)

-- | A recipient as typed: an address, which shares what remains, or an
-- address and its amount after a colon, ADDRESS:AMOUNT. The amount is in
-- the unit given, unless it names one, which must be a unit of the network
-- ('readAmount'). The whole text is read as an address
-- first, since a Bitcoin Cash address may begin with its prefix and a
-- colon, as bitcoincash:qp…; otherwise the amount is what follows the last
-- colon.
--
-- The address is one of somebody else ('payeeAddressE'): its legacy form
-- is refused on a Bitcoin Cash network.
readRecipient :: (HwNetwork n) => Network n -> AmountUnit -> Text -> Either String (Address n, Share)
readRecipient net unit typed =
  case (payeeAddressE PaidAddress net typed, withAmount typed) of
    (Right addr, _) -> Right (addr, Remainder)
    (Left refusal, Nothing) -> Left refusal
    (Left _, Just (address, amount)) -> do
      addr <- payeeAddressE PaidAddress net address
      satoshis <- readAmount net unit amount
      return (addr, Fixed (fromIntegral satoshis))

-- | The address and the amount of a recipient typed as ADDRESS:AMOUNT: the
-- texts around its last colon. The prefix of an address of Bitcoin Cash,
-- as in bitcoincash:qp…, is no address before an amount: with a typo in
-- such an address, the refusal named the prefix, \"The address
-- bitcoincash is not valid\".
withAmount :: Text -> Maybe (Text, Text)
withAmount typed = do
  (address, amount) <- splitAtLastColon typed
  guard (address `notElem` mapMaybe (.cashAddrPrefix) allNets)
  return (address, amount)

-- | The text before the last colon, and the text after it, when there is
-- a colon
splitAtLastColon :: Text -> Maybe (Text, Text)
splitAtLastColon typed
  | Text.null withColon = Nothing
  | otherwise = Just (Text.dropEnd 1 withColon, after)
  where
    -- The text up to and with the last colon, and what follows it
    (withColon, after) = Text.breakOnEnd ":" typed

-- | A recipient of a payment as typed, ADDRESS:AMOUNT, which must have its
-- amount. An address alone is refused with how to write it: it is also how
-- the recipients of hw were typed before, the amount in a word of its own.
readPayment :: (HwNetwork n) => Network n -> AmountUnit -> Text -> Either String (Address n, Natural)
readPayment net unit typed = do
  recipient <- readRecipient net unit typed
  case recipient of
    (addr, Fixed amount) -> Right (addr, amount)
    (_, Remainder) ->
      Left $ "The recipient " <> Text.unpack typed <> " has no amount: write it ADDRESS:AMOUNT, as in " <> Text.unpack typed <> ":0.001"

-- | Refuse a recipient as typed whose address reads on none of the
-- networks: a typo, which preparesweep tells before it knows the network
-- of the sweep, and so before it asks for one
checkAddressReads :: [SomeNetwork] -> Text -> Either String ()
checkAddressReads networks typed =
  unless (any (readsOn typed) networks) $
    Left (notAnAddress (maybe typed fst (withAmount typed)) "any network")

-- | The first recipient typed that names a contact by its label, where a
-- payment takes an address, as the user typed it. The labels are those
-- of the address book.
--
-- A user who keeps an address book types the name first, as in @hw send
-- Landlord:0.001@, and was told that the address Landlord is not valid:
-- the name read as a damaged address, and nothing led to the address
-- book. This is no guess about the word: it is a label of the address
-- book, whatever the case of its letters, or it is not. A recipient that
-- reads as an address on some network is never taken for a label, though
-- a contact may have that label.
--
-- hw does not pay the contact: two contacts may share a label, and a
-- command line must say exactly where the funds go.
recipientByLabel :: [Text] -> [Text] -> Maybe Text
recipientByLabel labels typed =
  listToMaybe
    [ word
    | recipient <- typed,
      not (any (readsOn recipient) allNets),
      -- A label alone, or a label before its amount
      word <- recipient : [beforeAmount | Just (beforeAmount, _) <- [splitAtLastColon recipient]],
      Text.toCaseFold word `Set.member` known
    ]
  where
    known = Set.fromList (Text.toCaseFold <$> labels)

-- | The refusal of a recipient that is the label of a contact
-- ('recipientByLabel'), with where the user finds its address
labelNotAddress :: Text -> String
labelNotAddress label = Text.unpack label <> " is the label of a contact, and a payment takes an address: hw contacts lists it"

-- | The address of a recipient as typed, whether its amount reads or not:
-- preparesweep looks for the account it pays with it, before it knows the
-- network to read the amounts on.
--
-- This is a look for an address the wallet holds, so the legacy form of
-- Bitcoin Cash is read too, which 'readRecipient' refuses afterwards. The
-- sweep is then known to be on Bitcoin Cash, and that refusal gives the
-- CashAddr form. Read on Bitcoin alone, the same text would name no
-- account, and the sweep would ask for a --network.
--
-- It reads on any network of haskoin-core, not only on those of a
-- portfolio: 'recipientByLabel' asks every one of them ('allNets').
recipientAddress :: (KnownNetwork n) => Text -> Maybe (Address n)
recipientAddress typed = textToAddr typed <|> (textToAddr . fst =<< splitAtLastColon typed)

-- | Whether a recipient as typed has an address that reads on the network
-- ('recipientAddress')
readsOn :: Text -> SomeNetwork -> Bool
readsOn typed (SomeNetwork (_ :: Network n)) = isJust (recipientAddress @n typed)

{- An address paid in several outputs -}

-- | Refuse recipients that name an address more than once, unless the
-- user asked for an output each (--repeat-address, the flag). The
-- addresses are compared as read, so an address of Bitcoin Cash typed
-- with its prefix and without it is one address. The refusal names the
-- first address that comes a second time.
checkPaidOnce :: (HwNetwork n) => Bool -> [(Address n, a)] -> Either String ()
checkPaidOnce repeats recipients =
  unless repeats . forM_ (firstRepeated (fst <$> recipients)) $ \addr ->
    Left ("The address " <> Text.unpack (addrToText addr) <> " is given more than once. " <> toRepeat <> " Otherwise, give it once.")

-- | Refuse change that goes to an address the payment pays, unless the
-- user asked for an output each (--repeat-address, the flag): the
-- address of --change-back, most often, when it is also a recipient. The
-- change is given when the payment has some, so a payment without change
-- is never refused here.
checkChangeApart :: (HwNetwork n) => Bool -> [(Address n, a)] -> Maybe (Address n) -> Either String ()
checkChangeApart repeats recipients change =
  unless repeats . forM_ change $ \addr ->
    when (addr `elem` (fst <$> recipients)) $
      Left ("The change goes to the address " <> Text.unpack (addrToText addr) <> ", which the payment also pays. " <> toRepeat)

-- | How to ask for several outputs to one address, as both refusals end
toRepeat :: String
toRepeat = "To pay it in several outputs, each a coin of its own, add --repeat-address."

-- | The first of the values that comes a second time, if any does
firstRepeated :: (Ord a) => [a] -> Maybe a
firstRepeated = go Set.empty
  where
    go _ [] = Nothing
    go seen (x : xs)
      | x `Set.member` seen = Just x
      | otherwise = go (Set.insert x seen) xs

{- What each recipient gets -}

-- | Whether a refusal of 'shareAmounts' says that the coins do not cover
-- the fixed amounts and the fee. A payment from the wallet then adds what
-- the portfolio holds and cannot spend now (@tellingHeldBack@ of
-- "Haskoin.Wallet.Commands.Payment"): a coin a pending transaction holds
-- is often why.
isNotCovered :: String -> Bool
isNotCovered = (notCoveredStart `isPrefixOf`)

-- | How the refusal of coins that do not cover a payment starts
notCoveredStart :: String
notCoveredStart = "The coins, "

-- | Refuse recipients that leave no one to receive what remains
checkSharing :: [(Address n, Share)] -> Either String ()
checkSharing recipients =
  unless (Remainder `elem` (snd <$> recipients)) $
    Left "Give at least one address without an amount, to receive what remains once the fixed amounts and the fee are paid"

-- | The amount of each recipient, in their order, when coins worth the
-- total pay them and the fee: the fixed amounts as typed, and what remains
-- shared equally among the others, the first of them also getting what does
-- not divide. The recipients without an amount pay the fee. Nothing is
-- built when an output would be below its dust limit, or when the coins do
-- not cover the fixed amounts and the fee. The dust limit of the output
-- paying an address is given by the function: it depends on the kind of
-- the output ('Haskoin.Wallet.Tx.Size.outputDustLimit'). The refusal of
-- coins that do not cover the fixed amounts and the fee gives its amounts
-- in the unit of the command, as every amount of the command is shown.
shareAmounts ::
  AmountUnit ->
  -- | The value of the coins
  Natural ->
  -- | The fee
  Natural ->
  -- | The dust limit of the output paying an address
  (Address n -> Natural) ->
  [(Address n, Share)] ->
  Either String [(Address n, Natural)]
shareAmounts unit total fee dustOf recipients = do
  checkSharing recipients
  forM_ [(addr, amount) | (addr, Fixed amount) <- recipients] $ \(addr, amount) ->
    when (amount < dustOf addr) $
      Left $
        "A fixed amount is below the dust limit of " <> show (dustOf addr) <> " satoshis"
  when (total < fixedTotal + fee) $
    Left $ case fixedAmounts of
      [] -> notCoveredStart <> worth total <> ", do not cover the fee, " <> worth fee
      _ -> notCoveredStart <> worth total <> ", do not cover the fixed amounts, " <> worth fixedTotal <> ", and the fee, " <> worth fee
  forM_ [addr | (addr, Remainder) <- recipients] $ \addr ->
    when (each < dustOf addr) $
      Left $
        "What remains for each address without an amount, "
          <> show each
          <> " satoshis, is below the dust limit of "
          <> show (dustOf addr)
  -- What does not divide goes to the first address without an amount
  return $ snd $ mapAccumL give extra recipients
  where
    worth = amountWithUnit unit
    fixedAmounts = [amount | (_, Fixed amount) <- recipients]
    fixedTotal = sum fixedAmounts
    sharing = length [() | (_, Remainder) <- recipients]
    (each, extra) = (total - fixedTotal - fee) `quotRem` fromIntegral sharing
    give left (addr, Fixed amount) = (left, (addr, amount))
    give left (addr, Remainder) = (0, (addr, each + left))

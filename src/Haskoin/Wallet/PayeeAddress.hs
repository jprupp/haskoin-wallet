{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | The address of somebody else, as the user gives it to pay it or to
-- keep it in the address book.
--
-- = Bitcoin Cash takes the CashAddr form only
--
-- Bitcoin Cash writes one address in two forms. The legacy form, such as
-- 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu, is the form of Bitcoin: the same
-- text is a valid address on both chains. The CashAddr form, such as
-- bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a, is valid on
-- Bitcoin Cash alone.
--
-- hw refuses the legacy form for the address of somebody else on a
-- Bitcoin Cash network, for two reasons:
--
-- * A legacy address does not say which chain the payee uses. A Bitcoin
--   address pasted while the network is Bitcoin Cash was paid without a
--   word, and coins sent to the other chain are hard or impossible to get
--   back.
--
-- * hw writes a Bitcoin Cash address in the CashAddr form. A legacy
--   address typed came back in a form the user never typed, so the user
--   could not compare what hw was about to pay with what the payee gave,
--   on this computer or on the one that signs.
--
-- With the refusal, a text that starts with 1 or 3 names Bitcoin wherever
-- hw pays or records somebody, and hw shows the address as it was typed.
--
-- The refusal gives the CashAddr form of the address ('legacyRefusal'), so
-- that a user whose payee did give a legacy address of Bitcoin Cash does
-- not look for a converter. Pasting that form is the deliberate step. An
-- option that lets the legacy form through was turned down: kept in an
-- alias or a script, it brings back both problems.
--
-- The CashAddr form is taken with its prefix or without: its checksum
-- covers the prefix, so the text without it is still valid on one network
-- only.
--
-- = Where the legacy form is still read
--
-- Only where an address of somebody else comes in: a recipient of a
-- payment, a destination of a sweep, a new contact. An address that names
-- something hw has already is read in either form (@textToAddr@): an
-- address of the wallet or a contact to show or to label, an address
-- whose coins a sweep takes, the signer of a message. Nothing is paid or
-- recorded there, and the paper wallet of a key from before Bitcoin Cash
-- has a legacy address.
module Haskoin.Wallet.PayeeAddress
  ( PayeeUse (..),
    LegacyForm (..),
    payeeAddress,
    payeeAddressE,
    legacyForm,
    legacyRefusal,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin (Address, Network, addrToText, base58ToAddr, cashToAddr, textToAddr)
import Haskoin.Wallet.Config (networksText)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, NetworkRecord, portfolioNetworks)
import Haskoin.Wallet.Util (notAnAddress)

-- | What the user gives the address of somebody else for. The refusal of
-- a legacy form names it.
data PayeeUse
  = -- | To pay it: a recipient of a payment, a destination of a sweep
    PaidAddress
  | -- | To keep it in the address book
    ContactAddress
  deriving (Eq, Show)

-- | An address typed in the legacy form on a Bitcoin Cash network
data LegacyForm = LegacyForm
  { -- | The address as it was typed
    legacyTyped :: !Text,
    -- | The same address in the CashAddr form of the network
    legacyCashAddr :: !Text
  }
  deriving (Eq, Show)

-- | The address of somebody else as typed, read on a network. On a
-- Bitcoin Cash network, the CashAddr form alone is an address: nothing
-- for the legacy form, which 'legacyForm' reads.
payeeAddress :: (HwNetwork n) => Network n -> Text -> Maybe (Address n)
payeeAddress net typed
  | isJust net.cashAddrPrefix = cashToAddr typed
  | otherwise = textToAddr typed

-- | The address typed, when it is in the legacy form on a Bitcoin Cash
-- network, with its CashAddr form
legacyForm :: forall n. (HwNetwork n) => Network n -> Text -> Maybe LegacyForm
legacyForm net typed
  | isNothing net.cashAddrPrefix = Nothing
  | otherwise = LegacyForm typed . addrToText @n <$> base58ToAddr typed

-- | The address of somebody else as typed, or why hw does not take it on
-- the network: its legacy form on Bitcoin Cash ('legacyRefusal'), or no
-- address there.
payeeAddressE :: (HwNetwork n) => PayeeUse -> Network n -> Text -> Either String (Address n)
payeeAddressE use net typed = case (payeeAddress net typed, legacyForm net typed) of
  (Just addr, _) -> Right addr
  (Nothing, Just legacy) -> Left (legacyRefusal use net (legacy :| []))
  (Nothing, Nothing) -> Left (notAnAddress typed net.name)

-- | The refusal of addresses given in the legacy form on a Bitcoin Cash
-- network. It names the networks of Bitcoin where the same text is an
-- address, and gives the CashAddr form of each address, to copy.
--
-- Several addresses are listed below the sentence, each on a line of its
-- own, so that one refusal converts every recipient of a payment.
legacyRefusal :: (NetworkRecord net) => PayeeUse -> net -> NonEmpty LegacyForm -> String
legacyRefusal use net legacies = subject <> onBitcoin <> ". To " <> verb <> " " <> them <> " on " <> net.name <> ", give " <> forms
  where
    verb = case use of
      PaidAddress -> "pay"
      ContactAddress -> "add"
    (subject, are, them, forms) = case legacies of
      one :| [] ->
        ( Text.unpack one.legacyTyped <> " is a legacy address",
          "is",
          "it",
          "its CashAddr form: " <> Text.unpack one.legacyCashAddr
        )
      _ ->
        ( "These are legacy addresses",
          "are",
          "them",
          "their CashAddr forms:" <> concatMap converted (NonEmpty.toList legacies)
        )
    -- A line of its own for each address, which the wrapping keeps whole
    converted :: LegacyForm -> String
    converted legacy = "\n  " <> Text.unpack legacy.legacyTyped <> " is " <> Text.unpack legacy.legacyCashAddr
    -- The networks of Bitcoin where one of the texts is an address too
    twins = [twin | twin <- portfolioNetworks, isNothing twin.cashAddrPrefix, any (readOn twin . (.legacyTyped)) legacies]
    readOn :: AnyNetwork -> Text -> Bool
    readOn (AnyNetwork (_ :: Network n)) = isJust . textToAddr @n
    onBitcoin = case twins of
      -- No network of Bitcoin reads the legacy form of a script address
      -- with a 32-byte hash, which Bitcoin Cash alone has
      [] -> ""
      [twin] -> validOn <> ". To " <> verb <> " " <> them <> " on " <> twin.name <> ", give --network " <> twin.name
      _ -> validOn <> ". To " <> verb <> " " <> them <> " on one of them, give its --network"
    validOn = ", which " <> are <> " valid on " <> networksText twins <> " too"

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | A network that hw chooses while it runs.
--
-- haskoin-core puts the network of an address, a transaction or an answer
-- of the store in its type: an @Address 'Btc@ cannot be paid on Bitcoin
-- Cash, and the compiler says so. hw follows it: the code of one network
-- is polymorphic in @n@, with the one constraint 'HwNetwork'.
--
-- But hw learns its network while it runs: from an option, the
-- configuration, a row of the database, a file. This module holds what
-- joins the two:
--
-- * t'AnyNetwork' is a network whose type is not known. A value that only
--   names a network holds one: the configuration, a parsed option, the
--   place of an account. A command opens it once, with 'withAnyNetwork',
--   and runs polymorphic code on it.
-- * t'On' is a value of a network whose type is not known, with that
--   network: what a list over several networks holds, such as the pending
--   transactions of every account.
-- * 'sameNetwork' is the proof that two networks are one, which gives a
--   value of the first the type of the second. Use it where data from
--   outside names a network and must be on the one of the command; the
--   other answer, 'Nothing', is a refusal of hw, never an 'error'.
--
-- hw uses @SomeNetwork@ of haskoin-core only where a library gives or
-- takes one, and turns it into a t'AnyNetwork' by its name at once
-- ('networkNamed'): a t'AnyNetwork' is always one of 'portfolioNetworks',
-- and a @SomeNetwork@ may be the chipnet of Bitcoin Cash.
module Haskoin.Wallet.Network
  ( HwNetwork,
    NetworkRecord,
    AnyNetwork (..),
    withAnyNetwork,
    sameNetwork,
    On (..),
    onNetwork,
    portfolioNetworks,
    networkNamed,
  )
where

import Data.Function (on)
import Data.List (find)
import Data.Text (Text)
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import Data.Word (Word32)
import GHC.Records (HasField (..))
import Haskoin (ChainFamily, KnownNetwork, Net (..), Network, bch, bchRegTest, bchTest3, bchTest4, btc, btcRegTest, btcTest4)
import Haskoin.Wallet.Testnet3 (btcTestnet3)

-- | A network that hw has portfolios on: the eight of 'portfolioNetworks',
-- never the chipnet of Bitcoin Cash, which haskoin-core knows too. It is
-- the one constraint of the polymorphic code of hw: it gives the record of
-- the network and all that haskoin-core asks of one (@KnownNetwork@), and
-- the equality of two networks ('sameNetwork', through @Typeable@).
class (KnownNetwork n, Typeable n) => HwNetwork (n :: Net)

instance HwNetwork 'Btc

instance HwNetwork 'Bch

instance HwNetwork 'BtcTest

instance HwNetwork 'BtcTest4

instance HwNetwork 'BtcRegTest

instance HwNetwork 'BchTest3

instance HwNetwork 'BchTest4

instance HwNetwork 'BchRegTest

-- | A network chosen while hw runs: from an option, the configuration, a
-- row of the database, a file. It holds the record of the network and
-- hides its type, so that a value which only names a network (a setting,
-- the place of an account, a list of networks) has one type whatever the
-- network. Open it with 'withAnyNetwork' to work on that network.
data AnyNetwork = forall n. (HwNetwork n) => AnyNetwork !(Network n)

instance Show AnyNetwork where
  show net = "AnyNetwork " <> net.name

-- | Two networks are the same when they have the same name
instance Eq AnyNetwork where
  (==) = (==) `on` (.name)

-- | By name: an order for the keys of a map, not the one hw lists networks
-- in, which is the order of 'portfolioNetworks'
instance Ord AnyNetwork where
  compare = compare `on` (.name)

-- The fields of the record that hw reads from a network whose type is not
-- known: @net.name@ works on a t'AnyNetwork' as on a @Network n@. A new
-- field goes here and in 'NetworkRecord'.

instance HasField "name" AnyNetwork String where
  getField (AnyNetwork net) = net.name

instance HasField "chain" AnyNetwork ChainFamily where
  getField (AnyNetwork net) = net.chain

instance HasField "segWit" AnyNetwork Bool where
  getField (AnyNetwork net) = net.segWit

instance HasField "bip44Coin" AnyNetwork Word32 where
  getField (AnyNetwork net) = net.bip44Coin

instance HasField "cashAddrPrefix" AnyNetwork (Maybe Text) where
  getField (AnyNetwork net) = net.cashAddrPrefix

instance HasField "bech32Prefix" AnyNetwork (Maybe Text) where
  getField (AnyNetwork net) = net.bech32Prefix

-- | A network as a function takes it that only reads its record: its
-- name, its chain, its prefixes, its coin type. It is a @Network n@ in the
-- code of one network, and a t'AnyNetwork' in the code that holds a
-- setting, a row or a place, and such a function serves both with no
-- opening and no wrapping: @unitOn net choice@ reads the same in a command
-- and in a view. A function that takes or gives a value of the network
-- (an address, a transaction) takes a @Network n@ instead, which ties the
-- value to it.
class
  ( HasField "name" net String,
    HasField "chain" net ChainFamily,
    HasField "segWit" net Bool,
    HasField "bip44Coin" net Word32,
    HasField "cashAddrPrefix" net (Maybe Text),
    HasField "bech32Prefix" net (Maybe Text)
  ) =>
  NetworkRecord net

instance NetworkRecord (Network n)

instance NetworkRecord AnyNetwork

-- | Run code that is polymorphic in the network on a network chosen while
-- hw runs. A command does it once, at its top: the code below takes a
-- @Network n@ and never opens a network again.
withAnyNetwork :: AnyNetwork -> (forall n. (HwNetwork n) => Network n -> r) -> r
withAnyNetwork (AnyNetwork net) f = f net

-- | The proof that two networks are one, or 'Nothing'. A match on its
-- @Refl@ gives every value of the first network the type of the second:
-- an address read on the network that a file names becomes one of the
-- network of the account.
sameNetwork :: forall a b. (HwNetwork a, HwNetwork b) => Network a -> Network b -> Maybe (a :~: b)
sameNetwork _ _ = eqT @a @b

-- | A value of a network chosen while hw runs, with its network: an
-- address, a transaction, a record of them (@f@ is the type without its
-- network, as in @On Address@). It is what a list over several networks
-- holds, and what an answer holds that names its network once. A match on
-- the constructor gives the network and the value, with 'HwNetwork' for
-- the code that works on them.
data On f = forall n. (HwNetwork n) => On !(Network n) !(f n)

-- | Two values are equal when they are on one network and equal there
instance (forall n. (HwNetwork n) => Eq (f n)) => Eq (On f) where
  On netA a == On netB b = case sameNetwork netA netB of
    Just Refl -> a == b
    Nothing -> False

instance (forall n. (HwNetwork n) => Show (f n)) => Show (On f) where
  showsPrec d (On net value) =
    showParen (d > 10) (showString ("On " <> net.name <> " ") . showsPrec 11 value)

-- | The network of a value, to name it or to compare it with another
onNetwork :: On f -> AnyNetwork
onNetwork (On net _) = AnyNetwork net

-- | The networks of a portfolio, in the order hw lists them: Bitcoin,
-- Bitcoin Cash, then the test networks of Bitcoin and those of Bitcoin
-- Cash. A portfolio has accounts on every one of them, the test networks
-- included, so that the user never creates an account: a network that is
-- never used costs a few rows.
portfolioNetworks :: [AnyNetwork]
portfolioNetworks =
  [ AnyNetwork btc,
    AnyNetwork bch,
    AnyNetwork btcTestnet3,
    AnyNetwork btcTest4,
    AnyNetwork btcRegTest,
    AnyNetwork bchTest3,
    AnyNetwork bchTest4,
    AnyNetwork bchRegTest
  ]

-- | The network of a portfolio of that name, as a file, a setting or a
-- command names it. haskoin-core knows more networks than a portfolio
-- has: its @netByName@ reads @bchchip@, the chipnet of Bitcoin Cash. hw
-- reads only its own, so that the name of another network is refused as
-- unknown, never taken for a network on which hw holds no account.
networkNamed :: String -> Maybe AnyNetwork
networkNamed name = find ((== name) . (.name)) portfolioNetworks

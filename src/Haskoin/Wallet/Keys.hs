{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | The keys of a seed: from its mnemonic and passphrase to the master key,
-- or the master key as the user holds it, to the signing key of an account
-- along the path of its kind, BIP44 or BIP84; the accounts a portfolio is
-- made of, one for each network and kind at the same account index; the
-- path of an address in a portfolio on a network (the type t'PoolPath');
-- the public side of a seed, its fingerprint and the public keys of its
-- accounts, which is all a command keeps of it outside signing; and the
-- private keys of a sweep, as users write them and where they come from.
module Haskoin.Wallet.Keys where

import Control.Applicative ((<|>))
import Control.Monad (forM, forM_, zipWithM)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Bytewise.Json (FromJSON (..), ToJSON (..), object, withObject, withText, (.:), (.=))
import qualified Data.Bytewise.Json as Json
import Data.Char (isAlphaNum, isAscii, isHexDigit)
import Data.Maybe (catMaybes, isJust)
import Data.Proxy (Proxy (..))
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin
import Haskoin.Crypto.Keys.Slip39 (EncryptedMasterSecret, decryptMasterSecret)
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, NetworkRecord, On (..), portfolioNetworks)
import Haskoin.Wallet.Testnet3 (btcTestnet3)
import Haskoin.Wallet.Util (hasSecKeyForm, lineWords, withoutByteOrderMark, wordsOfLine)
import Numeric.Natural (Natural)

{- The kinds of accounts -}

-- | The kind of an account: the standard it follows, which sets the first
-- step of its path, the purpose of BIP43, and the kind of its addresses.
-- The two kinds share everything else: the coin type of the network, the
-- index, and the two chains of addresses below the account key.
data AccountKind
  = -- | BIP44: the account at m\/44'\/coin'\/index', with legacy P2PKH
    -- addresses, which start with 1 on Bitcoin
    Bip44
  | -- | BIP84: the account at m\/84'\/coin'\/index', with native SegWit
    -- P2WPKH addresses, which start with bc1q on Bitcoin and pay lower
    -- fees. Bitcoin Cash has no SegWit, so it has no such account.
    Bip84
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The purpose of a kind, the first step of the path of its accounts: 44
-- or 84, as the BIP of the kind is numbered
kindPurpose :: AccountKind -> Natural
kindPurpose Bip44 = 44
kindPurpose Bip84 = 84

-- | The kind of a purpose, for the two hw holds
kindOfPurpose :: Natural -> Maybe AccountKind
kindOfPurpose purpose = lookup purpose [(kindPurpose kind, kind) | kind <- [minBound .. maxBound]]

-- | The name of a kind, as the command line and the answers give it: bip44
-- or bip84
kindName :: AccountKind -> Text
kindName kind = "bip" <> cs (show (kindPurpose kind))

-- | The kind of a name, in any case: Nothing for a name that is none
kindNamed :: Text -> Maybe AccountKind
kindNamed name = lookup (Text.toLower name) [(kindName kind, kind) | kind <- [minBound .. maxBound]]

-- | The names of the kinds, as the help lists them
kindNames :: [Text]
kindNames = kindName <$> [minBound .. maxBound]

-- | The kind of coin an account spends, as the signer names it: P2PKH for
-- BIP44, P2WPKH for BIP84
kindCoinName :: AccountKind -> String
kindCoinName Bip44 = "P2PKH"
kindCoinName Bip84 = "P2WPKH"

-- | The kinds of accounts a network has: both on the networks of Bitcoin,
-- BIP44 alone on those of Bitcoin Cash, which has no SegWit
networkKinds :: (NetworkRecord net) => net -> [AccountKind]
networkKinds net = [kind | kind <- [minBound .. maxBound], kindOnNetwork net kind]

-- | Whether a network has accounts of the kind
kindOnNetwork :: (NetworkRecord net) => net -> AccountKind -> Bool
kindOnNetwork net kind = case kind of
  Bip44 -> True
  Bip84 -> net.segWit

-- | Refuse a kind of account the network does not have
checkKindOnNetwork :: (NetworkRecord net) => net -> AccountKind -> Either String ()
checkKindOnNetwork net kind
  | kindOnNetwork net kind = Right ()
  | otherwise = Left $ "A " <> cs (kindName kind) <> " account needs SegWit, which " <> net.name <> " does not have"

-- | The address of a key of an account of the kind: the P2PKH address of
-- the key for BIP44, its P2WPKH address for BIP84. The keys of an
-- extended key are compressed, so both addresses exist. Nothing for
-- BIP84 on a network of Bitcoin Cash, which has no such address, and no
-- such account ('checkKindOnNetwork').
keyAddress :: forall n. (HwNetwork n) => AccountKind -> XPubKey -> Maybe (Address n)
keyAddress Bip44 key = Just (xPubAddr key)
keyAddress Bip84 key = onChain (Proxy @n) (Just (xPubWitnessAddr key)) Nothing

-- | The output script that pays a key of an account of the kind, the one
-- of its address: P2PKH for BIP44, P2WPKH for BIP84
keyScript :: AccountKind -> PublicKey -> ScriptOutput
keyScript kind public = case kind of
  Bip44 -> PayPKHash hash
  Bip84 -> PayWitnessPKHash hash
  where
    hash = addressHash (encodeSerial public)

-- | Whether an output script is of a coin an account of the kind spends:
-- the script of one of its addresses
spendsScript :: AccountKind -> ScriptOutput -> Bool
spendsScript kind script = case (kind, script) of
  (Bip44, PayPKHash _) -> True
  (Bip84, PayWitnessPKHash _) -> True
  _ -> False

-- | The kind of account an address belongs to, by its form: a P2PKH
-- address is of a BIP44 account, a P2WPKH one of a BIP84 account. Nothing
-- for an address of another form, which no account of hw has. A coin of a
-- portfolio is at an address of one of its accounts, so this tells the
-- size of its input, and the type coins lists it under.
addressKind :: Address n -> Maybe AccountKind
addressKind addr = case addr of
  PubKeyAddress {} -> Just Bip44
  WitnessPubKeyAddress {} -> Just Bip84
  _ -> Nothing

instance ToJSON AccountKind where
  toJSON = Json.String . kindName

instance FromJSON AccountKind where
  parseJSON = withText "account type" $ \name ->
    maybe (fail ("Unknown account type " <> cs name)) return (kindNamed name)

{- The accounts of a portfolio -}

-- | The networks of a portfolio that read a text as an address, each with
-- the address it reads. The text of an address does not always name one
-- network: one that starts with 1 reads on btc and on bch, and one that
-- starts with m on every test network.
readingNetworks :: Text -> [On Address]
readingNetworks typed = [On net addr | AnyNetwork net <- portfolioNetworks, Just addr <- [textToAddr typed]]

-- | The place of a network among those of a portfolio, which orders
-- whatever hw groups by network
networkRank :: (NetworkRecord net) => net -> Int
networkRank net = length (takeWhile ((/= net.name) . (.name)) portfolioNetworks)

-- | Every account of a whole portfolio, by its network and its kind: each
-- network of 'portfolioNetworks' with the kinds it has. Twelve accounts,
-- from five keys: the test networks share the coin type 1, so the
-- accounts of one kind on them have the same key.
portfolioAccounts :: [(AnyNetwork, AccountKind)]
portfolioAccounts = [(net, kind) | net <- portfolioNetworks, kind <- networkKinds net]

{- The path of an address in a portfolio -}

-- | Where an address of a portfolio is on a network: the kind of the
-- account that has it, and its path below the key of that account, \/0\/n
-- or \/1\/n. A portfolio has up to two accounts on a network, one of each
-- kind, so the path alone no longer tells an address. The signing data
-- and the summaries of transactions name the addresses of the portfolio
-- this way.
data PoolPath = PoolPath
  { -- | The kind of the account of the address
    pathKind :: !AccountKind,
    -- | The path of the address below the key of its account
    pathInAccount :: !SoftPath
  }
  deriving (Eq, Ord, Show)

-- | A path of a BIP44 account, whose P2PKH addresses are the legacy ones
legacyPath :: SoftPath -> PoolPath
legacyPath = PoolPath Bip44

-- | A path as every view writes it, with the kind of its account in
-- front, as in bip84\/0\/3: the path \/0\/3 is one address in the BIP44
-- account and another in the BIP84 one. A view that writes the address in
-- full writes its path so too, so that one address has one name
-- everywhere, and show reads it back.
poolPathText :: PoolPath -> Text
poolPathText path = kindName (pathKind path) <> cs (pathToStr (pathInAccount path))

-- | In JSON, a path is an object with the path and the type of its
-- account
instance ToJSON PoolPath where
  toJSON path = object ["type" .= pathKind path, "path" .= pathInAccount path]

instance FromJSON PoolPath where
  parseJSON = withObject "path" (\o -> PoolPath <$> o .: "type" <*> o .: "path")

{- The kinds of accounts hw does not hold -}

-- | A kind of account hw does not hold, but looks for when it recovers a
-- seed: a wallet of another kind may have paid the seed at its path, and
-- the user is told of funds hw cannot spend, rather than shown an empty
-- wallet. Such an account is never created, and hw signs for none.
-- 'AccountKind' stays the kinds hw spends from.
data ForeignKind
  = -- | BIP49: the account at m\/49'\/coin'\/index', with P2SH-P2WPKH
    -- addresses, SegWit wrapped in a script hash, which start with 3 on
    -- Bitcoin. Hardware wallets made such accounts before native SegWit.
    Bip49
  | -- | BIP86: the account at m\/86'\/coin'\/index', with P2TR addresses,
    -- Taproot spent by its key alone, which start with bc1p on Bitcoin
    Bip86
  | -- | BIP44 with the coin type of Bitcoin, m\/44'\/0'\/index', on Bitcoin
    -- Cash, whose own coin type is 145: the keys that held Bitcoin at the
    -- fork of 2017 hold Bitcoin Cash as well, and the wallets of that
    -- time spent it from there. Their addresses are the Bitcoin addresses
    -- of the seed, so recover asks the server of bch about them only where
    -- it may learn those ('Haskoin.Wallet.Sync.recoverForeignKinds').
    Bip44OfBitcoin
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name of a foreign kind, as the answers give it: bip49, bip86, or
-- bip44 for the accounts of Bitcoin, whose path tells them from hw's own
foreignKindName :: ForeignKind -> Text
foreignKindName kind = case kind of
  Bip49 -> "bip49"
  Bip86 -> "bip86"
  Bip44OfBitcoin -> "bip44"

-- | The foreign kind of a name, which the JSON of an answer carries:
-- Nothing for a name that is none
foreignKindNamed :: Text -> Maybe ForeignKind
foreignKindNamed name = lookup name [(foreignKindName kind, kind) | kind <- [minBound .. maxBound]]

-- | A foreign kind as the answers describe it: its name, and what sets it
-- apart
foreignKindDescription :: ForeignKind -> String
foreignKindDescription kind = case kind of
  Bip49 -> "bip49, wrapped SegWit"
  Bip86 -> "bip86, Taproot"
  Bip44OfBitcoin -> "bip44 with the coin type of Bitcoin"

-- | The foreign kinds a seed may have been paid at on a network: BIP49
-- and BIP86 on the networks of Bitcoin, which have SegWit, and the BIP44
-- accounts of Bitcoin on Bitcoin Cash. The test networks of Bitcoin Cash
-- have the coin type of Bitcoin's test networks, so the accounts of
-- Bitcoin are their own there, and nothing else is looked for on them.
networkForeignKinds :: (NetworkRecord net) => net -> [ForeignKind]
networkForeignKinds net = [kind | kind <- [minBound .. maxBound], foreignKindOnNetwork net kind]

-- | Whether a seed may have been paid at accounts of the foreign kind on
-- the network. The accounts of Bitcoin are foreign where the coin type is
-- the one of Bitcoin Cash, 145: its test networks have the coin type 1 of
-- every test network, where the accounts of Bitcoin are hw's own.
foreignKindOnNetwork :: (NetworkRecord net) => net -> ForeignKind -> Bool
foreignKindOnNetwork net kind = case kind of
  Bip49 -> net.segWit
  Bip86 -> net.segWit
  Bip44OfBitcoin -> net.bip44Coin == bch.bip44Coin

-- | The path of an account of a foreign kind on a network:
-- m\/purpose'\/coin'\/index', with the coin type of the network, or that of
-- Bitcoin for its BIP44 accounts
foreignDeriv :: (NetworkRecord net) => ForeignKind -> net -> Natural -> HardPath
foreignDeriv kind net a = Deriv :| purpose :| pathStep coin :| pathStep a
  where
    (purpose, coin) = case kind of
      Bip49 -> (idx 49, net.bip44Coin)
      Bip86 -> (idx 86, net.bip44Coin)
      Bip44OfBitcoin -> (idx 44, btc.bip44Coin)

-- | The address of a key of an account of a foreign kind on a network:
-- P2SH-P2WPKH for BIP49, P2TR for BIP86, and P2PKH for the BIP44 accounts
-- of Bitcoin. Nothing on a network that has no such address: neither
-- SegWit output has one on a network without SegWit, where no account of
-- BIP49 or BIP86 is looked for ('foreignKindOnNetwork').
foreignAddress :: forall n. (HwNetwork n) => ForeignKind -> XPubKey -> Maybe (Address n)
foreignAddress kind key = case kind of
  Bip49 -> onChain (Proxy @n) (Just (xPubCompatWitnessAddr key)) Nothing
  Bip86 -> taprootAddress key
  Bip44OfBitcoin -> Just (xPubAddr key)

-- | The P2TR address of a key on a network, as BIP 86 derives it: the
-- output key is the x-only key tweaked by the tagged hash of itself, with
-- no script tree, which haskoin-core's taprootOutputKey computes as BIP
-- 341 defines it. haskoin-core gives the output an address on a network
-- that has SegWit, and none elsewhere. It gives no output when the tweak
-- makes no key, about one key in 2^128, which then has no address.
taprootAddress :: (HwNetwork n) => XPubKey -> Maybe (Address n)
taprootAddress key =
  outputAddress =<< eitherToMaybe (taprootScriptOutput (TaprootOutput key.key Nothing))

{- The keys of an account -}

-- | A mnemonic and its passphrase
data MnemonicPass = MnemonicPass
  { mnemonicWords :: !Text,
    mnemonicPass :: !Text
  }
  deriving (Eq)

-- | The words and the passphrase are not shown. Together they give every
-- key of the seed. A value that ends up in a log, in an error message or
-- in the output of a failed test must not reveal them.
instance Show MnemonicPass where
  showsPrec d _ =
    showParen (d > 10) $
      showString "MnemonicPass {mnemonicWords = <redacted>, mnemonicPass = <redacted>}"

-- | The first index a wallet or a portfolio cannot have: 2^31, which is
-- 2147483648. The index of a portfolio is the account index of its
-- accounts, the last step of their paths. That step is hardened, and
-- BIP32 has 2^31 hardened steps. A larger index would wrap around to a
-- smaller one when it is made a step of a path, or a number of the
-- database, and name another portfolio. A wallet index is no step of a
-- path, and takes the same bound, so that the two indexes read alike.
indexBound :: Natural
indexBound = 0x80000000

-- | Whether a wallet or a portfolio can have the index: below
-- 'indexBound'
indexFits :: Natural -> Bool
indexFits index = index < indexBound

-- | The path of an account of a kind: m\/purpose'\/coin'\/account', with the
-- purpose of the kind and the coin type of the network
accountDeriv :: (NetworkRecord net) => AccountKind -> net -> Natural -> HardPath
accountDeriv kind net a = Deriv :| pathStep (kindPurpose kind) :| pathStep net.bip44Coin :| pathStep a

-- | The step of a path for a number, which must be below 2^31, as every
-- step of a path is. The callers give numbers that were checked or made
-- below that bound: the account index of a portfolio ('indexFits'), the
-- coin type of a network, the index of an address that a path the user
-- typed or the derivation gave. A number beyond it is a bug of the caller,
-- and fails here by name, where it used to wrap around to the step of
-- another account or address.
pathStep :: (Integral a, Show a) => a -> PathIndex
pathStep n
  | n >= 0 && n < 0x80000000, Just step <- pathIndex (fromIntegral n) = step
  | otherwise = error ("pathStep: " <> show n <> " is not below 2^31, so it is no step of a path")

-- | Whether a path below the key of an account is of one of its
-- addresses: \/0\/n on its receiving chain, or \/1\/n on its change chain.
-- An account has no address anywhere else. hw refuses to show or sign a
-- transaction that names a key of the account at any other path: funds
-- paid there would be the account's, and yet never seen by it, which
-- scans the two chains alone.
isChainPath :: SoftPath -> Bool
isChainPath path = case pathToList path of
  [chain, _] -> chain == 0 || chain == 1
  _ -> False

-- | The index of an account from its public key: the last step of its path
xPubIndex :: XPubKey -> Natural
xPubIndex = fromIntegral . fromPathIndex . xPubChild

-- | Whether two extended public keys are the same key: the same public key
-- and the same chain code, which give the same addresses. The text of an
-- extended key also holds its depth, the fingerprint of its parent and
-- its child number. A file can write those as it likes, and the same key
-- written with another child number would pass for another key, of
-- another portfolio, with the addresses of the first.
sameKey :: XPubKey -> XPubKey -> Bool
sameKey a b = a.key == b.key && a.chain == b.chain

-- | The master key of a seed: the root of its accounts on every network.
-- The sentence and the passphrase are normalized to NFKD, as BIP39 asks,
-- so that the seed is the same whatever form accented letters were typed
-- in, and the one other BIP39 wallets derive.
--
-- haskoin-core refuses a passphrase whose normal form could change: one
-- with a code point that Unicode does not assign yet, which a later
-- version of Unicode may normalize otherwise, so that the passphrase
-- would give another wallet. It refuses one with more than 30 combining
-- characters in a row too, which no real text has. Its message names its
-- function, which tells the user nothing, so hw says it in its own words
-- ('passphraseRefusal').
masterKey :: MnemonicPass -> Either String XPrvKey
masterKey mnem = makeXPrvKey =<< first passphraseRefusal (mnemonicToSeed (mnemonicPass mnem) (mnemonicWords mnem))

-- | A refusal of 'mnemonicToSeed', in the words of hw. haskoin-core
-- exports no type of its errors, so its two refusals of a passphrase are
-- known by their text: a test of each pins the words of hw, and fails
-- when haskoin-core words one anew. Any other error is left as it is: the
-- words of a mnemonic are checked before
-- ('Haskoin.Wallet.Cli.Prompt.readMnemonic').
passphraseRefusal :: String -> String
passphraseRefusal err = case err of
  "mnemonicToSeed: the passphrase holds a code point that Unicode does not assign" ->
    "The passphrase holds a character that Unicode does not assign yet. A later version of Unicode could change it, and the passphrase would then give another wallet"
  "mnemonicToSeed: the passphrase has more than 30 combining characters in a row" ->
    "The passphrase has more than 30 combining characters in a row, such as accents: no real text has so many"
  _ -> err

{- The secret of a seed -}

-- | The secret of a seed as the user holds it, with its passphrase: the
-- mnemonic of BIP39, or the backup that the shares of SLIP-39 rebuild,
-- which the passphrase decrypts; or the master key itself, which the
-- other two lead to and which has no passphrase left to take.
--
-- hw stores no key, so a user who wants to sign without typing keeps the
-- secret in a file of their own and gives it to hw on its input. The
-- master key is the least they can keep there: it signs for its wallet as
-- the mnemonic and the passphrase do, and says nothing of the mnemonic,
-- nor of the wallets the mnemonic gives with another passphrase.
data SeedSecret
  = MnemonicSecret !MnemonicPass
  | SharesSecret !EncryptedMasterSecret !Text
  | MasterKeySecret !XPrvKey
  deriving (Eq)

-- | Nothing secret is shown. The mnemonic, the bytes of the backup, the
-- passphrase and the master key are left out. The kind of secret and the
-- identifier of a backup stay, since neither is secret.
instance Show SeedSecret where
  showsPrec d secret =
    showParen (d > 10) $ case secret of
      MnemonicSecret mnem -> showString "MnemonicSecret " . showsPrec 11 mnem
      SharesSecret backup _ -> showString "SharesSecret " . showsPrec 11 backup . showString " <redacted>"
      MasterKeySecret _ -> showString "MasterKeySecret <redacted>"

-- | The master key of a seed, from its secret. A mnemonic gives the one of
-- BIP39 ('masterKey'). A backup in shares gives the one of SLIP-39: the
-- backup decrypted with the passphrase is the seed itself, which BIP32
-- derives the master key from, with no mnemonic in between. Any passphrase
-- decrypts it to a seed, so a wrong one is not told here. A master key is
-- given as it is.
--
-- The passphrase of a backup has printable ASCII characters only, as its
-- format asks: haskoin-core refuses any other, and hw with it. The prompt
-- tells the user before (@passphraseOf@ of "Haskoin.Wallet.Cli.Prompt").
secretMasterKey :: SeedSecret -> Either String XPrvKey
secretMasterKey (MnemonicSecret mnem) = masterKey mnem
secretMasterKey (SharesSecret backup passphrase) =
  backupSeedMasterKey =<< decryptMasterSecret passphrase backup
secretMasterKey (MasterKeySecret master) = Right master

-- | A master private key as the user gives it, in the text of BIP32: it
-- starts with xprv, or with tprv when a tool set to a test network wrote
-- it. Both are read, since the master key of a wallet is the same on
-- every network and only the account paths differ. What is wrong with
-- the text is told without repeating any of it, which is secret.
--
-- A key further down the tree is refused. It would read as the master
-- key of another wallet, one that no mnemonic gives: signing would only
-- say that it does not match, and newportfolio --existing would create
-- that wallet.
readMasterKey :: Text -> Either String XPrvKey
readMasterKey typed =
  case catMaybes [xPrvImport btc (Text.strip typed), xPrvImport btcTestnet3 (Text.strip typed)] of
    [] -> Left "The master private key does not read: it is mistyped, or it is not a key that starts with xprv or tprv"
    master : _
      | master.depth == 0 -> Right master
      | otherwise -> Left ("This is not a master private key: it is a key derived from one, at depth " <> show master.depth)

-- | The master key of the seed a backup in shares holds. BIP32 takes a
-- seed of 16 to 64 bytes, and haskoin-core's makeXPrvKey throws for any
-- other length. The format of the shares allows a longer secret, which is
-- then no seed: it is refused here, with its length.
backupSeedMasterKey :: ByteString -> Either String XPrvKey
backupSeedMasterKey seed
  | bytes < 16 || bytes > 64 = Left ("The backup holds a secret of " <> show bytes <> " bytes, which is not a seed: a seed has 16 to 64 bytes")
  | otherwise = makeXPrvKey seed
  where
    bytes = BS.length seed

-- | The master private key of a secret in the text of BIP32, which starts
-- with xprv: what newportfolio and checkmnemonic print with
-- --show-master-key, and what 'readMasterKey' reads back. It is written as
-- Bitcoin writes it, whatever network the user works on, since the master
-- key of a wallet is the same on every network.
masterKeyText :: SeedSecret -> Either String Text
masterKeyText secret = xPrvExport btc <$> secretMasterKey secret

-- | The signing key of an account under a master key: the key at the path
-- of its kind, or what is wrong with a child key on the way, which BIP32
-- calls invalid
accountKey :: (NetworkRecord net) => AccountKind -> net -> XPrvKey -> Natural -> Either String XPrvKey
accountKey kind net master acc = derivePath (accountDeriv kind net acc) master

-- | The signing key of an account, from the mnemonic of its seed
signingKey :: (NetworkRecord net) => AccountKind -> net -> MnemonicPass -> Natural -> Either String XPrvKey
signingKey kind net mnem acc = (\master -> accountKey kind net master acc) =<< masterKey mnem

-- | The public key of an account of a seed, or Nothing when the child key
-- at that index is invalid, where BIP32 says to skip the index, as
-- "Haskoin.Wallet.Database.Address" does for an address
accountPubKey :: (NetworkRecord net) => AccountKind -> net -> XPrvKey -> Natural -> Maybe XPubKey
accountPubKey kind net master index = pubKeyAtPath master (accountDeriv kind net index)

-- | The public key at a hardened path under a master key, or Nothing when
-- a child key on the way is invalid. The master key comes from the
-- mnemonic, the shares or the master key that the user gives, so the
-- derivation of haskoin-core, 'derivePath', says so with an error value.
pubKeyAtPath :: XPrvKey -> HardPath -> Maybe XPubKey
pubKeyAtPath master path = deriveXPubKey <$> eitherToMaybe (derivePath path master)

-- | The fingerprint of a seed: the first four bytes of the hash of its
-- master public key, which PSBTs and output descriptors write before a key
-- of the seed, as in [bc560f95\/44'\/0'\/0']. The same on every network, and
-- public: it is computed from the public key, never from the private one.
masterFingerprint :: XPubKey -> Fingerprint
masterFingerprint = xPubFP

{- The public side of a seed -}

-- | What a command keeps of a seed once it has the mnemonic: the
-- fingerprint, and the public key of any of its accounts, of either kind
-- hw holds or of a foreign kind, derived on demand, Nothing at an index
-- whose child key is invalid. The account steps are hardened, so these
-- public keys can only come from the master private key, which stays
-- inside this record and never comes out of it. The private key of an
-- account reaches a command in one way only: as the signing key that
-- "Haskoin.Wallet.Cli.Prompt" asks for.
--
-- The two functions take the network as any function does that only
-- reads its record ('NetworkRecord'): the path of an account needs the
-- coin type of the network, and nothing of its type.
data PublicSeed = PublicSeed
  { seedFingerprint :: !Fingerprint,
    seedAccountKey :: forall net. (NetworkRecord net) => AccountKind -> net -> Natural -> Maybe XPubKey,
    -- | The public key of an account of a foreign kind, which recover
    -- looks for and hw never holds
    seedForeignKey :: forall net. (NetworkRecord net) => ForeignKind -> net -> Natural -> Maybe XPubKey
  }

-- | The public side of a seed, from its mnemonic
seedOf :: MnemonicPass -> Either String PublicSeed
seedOf mnem = seedOfMaster <$> masterKey mnem

-- | The public side of a seed, from its secret
secretSeed :: SeedSecret -> Either String PublicSeed
secretSeed secret = seedOfMaster <$> secretMasterKey secret

-- | The public side of a seed, from its master key
seedOfMaster :: XPrvKey -> PublicSeed
seedOfMaster master =
  PublicSeed
    { seedFingerprint = masterFingerprint (deriveXPubKey master),
      seedAccountKey = \kind net index -> accountPubKey kind net master index,
      seedForeignKey = \kind net index -> pubKeyAtPath master (foreignDeriv kind net index)
    }

-- | The keys of every account of the portfolio of a seed at an index, by
-- network and kind ('portfolioAccounts'). Nothing when one of them is
-- invalid: BIP32 says to skip such an index, so the seed has no portfolio
-- there.
seedPortfolioKeys :: PublicSeed -> Natural -> Maybe [(AnyNetwork, AccountKind, XPubKey)]
seedPortfolioKeys seed index =
  forM portfolioAccounts $ \(net, kind) ->
    (\key -> (net, kind, key)) <$> seedAccountKey seed kind net index

{- Private keys of a sweep -}

-- | Where the private keys of a sweep come from
data KeySource
  = -- | A file with one or more keys per line
    KeysInFile !FilePath
  | -- | On the input of hw, asked for with --key-file -: typed on the
    -- terminal without echo, or piped
    KeysOnTerminal
  deriving (Eq, Show)

-- | A private key as a user writes it: in WIF, compressed or not, of the
-- network; as a minikey; or as 64 hexadecimal digits. Whether the key is
-- meant for a compressed public key is not kept: a sweep tries both.
parseSecKey :: Network n -> Text -> Maybe SecKey
parseSecKey net word = wif <|> mini <|> hex
  where
    wif = (.key) <$> fromWif net word
    mini = (.key) <$> fromMiniKey (cs word)
    hex = decodeSecKey =<< decodeHex word

-- | The private keys of a text, as a key file or a pipe holds them:
-- every word that is a key, on any line ('parseSecKeysOfLine'), after a
-- byte order mark ('withoutByteOrderMark').
parseSecKeys :: Network n -> Text -> Either String [SecKey]
parseSecKeys net text = concat <$> zipWithM (parseSecKeysOfLine net) [1 ..] (Text.lines (withoutByteOrderMark text))

-- | The private keys of one line of such a text, which has this number:
-- the keys typed on a terminal come a line at a time. The line is read as
-- 'wordsOfLine' reads it: a comment is passed over, a word that is no key
-- is a label, and a line with words but no key is an error.
--
-- A word that was meant as a key and does not read is an error too, with
-- the reason ('unreadKey'). Read as a label, it was dropped without a
-- word: with one key mistyped among good ones, signsweep then said that
-- the key of an address was missing, when the user had given it. The keys
-- are typed hidden, so the user cannot see the typo.
--
-- A word or a line is named by its number alone, never by its text: a
-- private key with one character wrong is the key all the same, found
-- again in moments by trying the characters of that place against its
-- checksum, and a key of another network is whole.
parseSecKeysOfLine :: Network n -> Int -> Text -> Either String [SecKey]
parseSecKeysOfLine net number line = do
  forM_ (zip [1 :: Int ..] (lineWords line)) $ \(place, word) ->
    forM_ (unreadKey net word) $ \reason ->
      Left ("Word " <> show place <> " of line " <> show number <> " " <> reason <> ". No key was read")
  wordsOfLine noSecKey (parseSecKey net) number line

-- | The error of a line with words but no private key
noSecKey :: Int -> Text -> String
noSecKey number _ = "No private key on line " <> show number

-- | Why a word that was meant as a private key is not one on the network,
-- as the rest of a sentence about the word. Nothing for a key, and for a
-- word that has nothing of a key: a label.
--
-- A word is meant as a key when it is one on another network, or when it
-- has the letters and about the length of a key: of a WIF or of a
-- minikey ('hasSecKeyForm'), of a WIF with a character lost or added, or
-- of the hexadecimal digits of a key, with a digit lost or added or with
-- 0x before them. No address and no word of a label has such a form.
--
-- The WIF of a main network reads on Bitcoin and on Bitcoin Cash alike,
-- and the WIF of a test network on every test network: the reason names
-- the side the key is of.
unreadKey :: Network n -> Text -> Maybe String
unreadKey net word
  | isJust (parseSecKey net word) = Nothing
  | (other : _) <- readingAsWif =
      Just $
        ("is a private key of " <> (if other `elem` [AnyNetwork btc, AnyNetwork bch] then "btc or bch" else "a test network"))
          <> (", and the keys are read for " <> net.name)
  | hasSecKeyForm word, Text.all isBase58 word = Just "has the form of a private key, but its checksum is wrong, as when a character is mistyped"
  | wifLike =
      Just $
        ("has the letters of a private key, but not its length: it has " <> show len <> " characters, ")
          <> "and a key in WIF has 51 when it starts with 5 or 9, and 52 when it starts with K, L or c"
  | Just digits <- Text.stripPrefix "0x" (Text.toLower word), hexLike digits = Just "is written with 0x: write the 64 hexadecimal digits of a private key alone"
  | hexLike word, len == 64 = Just "has the 64 hexadecimal digits of a private key, but no key has this number"
  | hexLike word = Just ("has " <> show len <> " hexadecimal digits, and a private key has 64")
  | otherwise = Nothing
  where
    len = Text.length word
    readingAsWif = [other | other@(AnyNetwork wifNet) <- portfolioNetworks, isJust (fromWif wifNet word)]
    -- A WIF with up to two characters lost or added
    wifLike = len >= 49 && len <= 54 && Text.all isBase58 word && Text.any (== Text.head word) "59KLc"
    isBase58 c = isAscii c && isAlphaNum c && c `notElem` ("0OIl" :: String)
    -- The digits of a key, with up to four lost or added
    hexLike digits = Text.length digits >= 60 && Text.length digits <= 68 && Text.all isHexDigit digits

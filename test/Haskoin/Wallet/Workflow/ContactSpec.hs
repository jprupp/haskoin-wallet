{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The address book, through the commands of hw: newcontact, contacts
-- and deletecontact, the label, the tags and the view of a contact,
-- label, tag and untag with --contact for one whose address a wallet
-- holds, the contacts in the views of a transaction, the Tab key, and the address
-- book in the file of a wallet and in a spreadsheet.
--
-- The contacts are addresses of other wallets. The landlord is at
-- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU: the address the payment of the
-- shared story was paid from, and the one the tests pay 20000 to. Alice
-- is at bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4. The home holds
-- portfolio0 of the test wallet, whose first receiving address is
-- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj.
module Haskoin.Wallet.Workflow.ContactSpec (spec) where

import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (UTCTime)
import Haskoin
import Haskoin.Wallet.Cli.Response (Group (..), GroupOf (..), Prepared (..), Response (..))
import Haskoin.Wallet.Contacts (Contact (..), Holder (..))
import Haskoin.Wallet.Database.Portfolio (Placed (..), PortfolioRef (..))
import Haskoin.Wallet.Database.Tag (TagUse (..))
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.Failure (FailureKind (..))
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Keys (AccountKind (..), PoolPath (..))
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork, On (..))
import Haskoin.Wallet.Tags (ShownTag (..), colorName, tagText)
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Util (addrToString)
import Haskoin.Wallet.WalletFile (ImportReport (..))
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  newContactSpec
  changeSpec
  deleteSpec
  listingSpec
  heldSpec
  labelContactSpec
  tagContactSpec
  transactionSpec
  labelRecipientSpec
  completionSpec
  walletFileSpec
  sheetSpec

{- The contacts of these tests -}

-- | The address of the landlord, of Alice, and the address of Bitcoin
-- Cash that the specification of CashAddr gives in both forms
landlord, alice, cashLegacy, cashAddr :: String
landlord = "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"
alice = "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"
cashLegacy = "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"
cashAddr = "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"

{- What an answer shows of the address book -}

-- | The contact of an answer about one: its network, its address, its
-- label and its tags
contactOf :: Response -> Either String (String, Text, Text, [Text])
contactOf = \case
  ResponseContact net contact -> Right (shown net contact)
  ResponseContactDeleted net contact -> Right (shown net contact)
  other -> Left (show other)
  where
    shown :: AnyNetwork -> Contact -> (String, Text, Text, [Text])
    shown net contact = (net.name, contactAddress contact, contactLabel contact, namesOf (contactTags contact))

-- | The contacts contacts lists: the network of each group, with the
-- label of each of its contacts, in their order
listedOf :: Response -> Either String [(String, [Text])]
listedOf (ResponseContacts groups) = Right [(net.name, contactLabel . fst <$> contacts) | (net, contacts) <- groups]
listedOf other = Left (show other)

-- | When each contact contacts lists was added, by its label
addedOf :: Response -> Either String [(Text, UTCTime)]
addedOf (ResponseContacts groups) = Right [(contactLabel contact, contactCreated contact) | (_, contacts) <- groups, (contact, _) <- contacts]
addedOf other = Left (show other)

-- | The contacts of the transactions of an answer: the label of each
-- contact, by its address, for each transaction
txContactsOf :: Response -> Either String [[(String, Text)]]
txContactsOf = \case
  ResponseTxs groups -> Right [contactsIn (listedTxInfo listed) | On _ (GroupOf g) <- groups, listed <- groupRows g]
  ResponsePendingTxs _ held -> Right [contactsIn (placedValue value) | On _ value <- held]
  ResponsePrepared (On _ prepared) _ -> Right [contactsIn (preparedInfo prepared)]
  ResponseTx (On _ value) _ -> Right [contactsIn (placedValue value)]
  other -> Left (show other)
  where
    contactsIn :: (HwNetwork n) => TxInfo n -> [(String, Text)]
    contactsIn info = [(addrToString addr, contactLabel contact) | (addr, contact) <- Map.toList (txInfoContacts info)]

-- | Three contacts of btc in a home: the landlord, Alice, tagged
-- friends, and Zoe at the second address of other wallets of TestUtils,
-- tagged friends too
threeContacts :: FilePath -> IO ()
threeContacts home = do
  _ <- answer home ["newcontact", landlord, "landlord"] []
  _ <- answer home ["newcontact", alice, "Alice", "--tag", "friends"] []
  _ <- answer home ["newcontact", "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ", "Zoe", "--tag", "friends"] []
  return ()

newContactSpec :: Spec
newContactSpec =
  describe "newcontact" $ do
    it "adds an address of somebody else to the address book, with its label, which the answer shows" $
      withHome $ \home ->
        (contactOf <$> hwJson home ["newcontact", landlord, "Landlord"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", [])

    it "adds an address without a label" $
      withHome $ \home ->
        (contactOf <$> hwJson home ["newcontact", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "", [])

    -- The runtime of GHC took +RTS and the words after it for its own
    -- options, before hw read the command line
    it "takes +RTS as the label, a word for hw like any other" $
      withHome $ \home ->
        (contactOf <$> hwJson home ["newcontact", landlord, "+RTS"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "+RTS", [])

    it "refuses a label made of spaces alone, and adds no contact" $
      withHome $ \home -> do
        run <- hw home ["newcontact", landlord, "   "] []
        run `shouldSatisfy` printedSentence "The label must not start or end with a space"
        shown <- hw home ["contacts"] []
        shown `shouldSatisfy` printedSentence "There are no contacts to display"

    it "gives the contact the tags of --tag" $
      withHome $ \home ->
        (contactOf <$> hwJson home ["newcontact", alice, "Alice", "--tag", "friends", "--tag", "kyc"] [])
          `shouldReturn` Right ("btc", "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4", "Alice", ["friends", "kyc"])

    -- The home has no portfolio: the address book is of the database
    it "works in a database without any portfolio" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Landlord"])]

    -- A CashAddr address reads on Bitcoin Cash alone, among btc and bch
    it "takes the only shown network the address reads on, whatever the default network" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        (contactOf <$> hwJson home ["newcontact", cashAddr, "Bob"] [])
          `shouldReturn` Right ("bch", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "Bob", [])

    -- An address that starts with m is one of every test network of
    -- Bitcoin, and btcreg is the default
    it "takes the default network for an address that reads on several" $
      withHome $ \home -> do
        setDefaultNetwork home (Just "btcreg")
        (contactOf <$> hwJson home ["newcontact", "mvwQoNGmBEtqv8VCBMMmzuGfpTAuiYw3Ee", "Bob"] [])
          `shouldReturn` Right ("btcreg", "mvwQoNGmBEtqv8VCBMMmzuGfpTAuiYw3Ee", "Bob", [])

    it "takes the network of --network for an address that reads on several" $
      withHome $ \home -> do
        setDefaultNetwork home (Just "btcreg")
        (contactOf <$> hwJson home ["newcontact", "mvwQoNGmBEtqv8VCBMMmzuGfpTAuiYw3Ee", "Bob", "--network", "btctest4"] [])
          `shouldReturn` Right ("btctest4", "mvwQoNGmBEtqv8VCBMMmzuGfpTAuiYw3Ee", "Bob", [])

    it "keeps a Bitcoin Cash address with its prefix, when it is typed without it" $
      withHome $ \home ->
        (contactOf <$> hwJson home ["newcontact", "qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "Bob"] [])
          `shouldReturn` Right ("bch", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "Bob", [])

    -- A legacy address is valid on Bitcoin and on Bitcoin Cash, and does
    -- not say which chain the payee uses: it is a contact on Bitcoin, in
    -- the form typed, and never one on Bitcoin Cash without a word
    -- (finding BOOK-05 of the usability review, with its addresses)
    it "takes Bitcoin for a legacy address, though the default network is Bitcoin Cash" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        setDefaultNetwork home (Just "bch")
        (contactOf <$> hwJson home ["newcontact", "1A1zP1eP5QGefi2DMPTfTL5SLmv7DivfNa", "Satoshi"] [])
          `shouldReturn` Right ("btc", "1A1zP1eP5QGefi2DMPTfTL5SLmv7DivfNa", "Satoshi", [])

    it "refuses a legacy address on the Bitcoin Cash network of --network, with its CashAddr form to give" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        (errorOf <$> hwJson home ["newcontact", "3J98t1WpEZ73CNmQviecrnyiWrnqRhWNLy", "Exchange", "--network", "bch"] [])
          `shouldReturn` Right "3J98t1WpEZ73CNmQviecrnyiWrnqRhWNLy is a legacy address, which is valid on btc too. To add it on btc, give --network btc. To add it on bch, give its CashAddr form: bitcoincash:pz689gnx6z7cnsfhq6jpxtx0k9hhcwulev5cpumfk0"

    -- btc reads the address, and is hidden: the user who works on Bitcoin
    -- Cash alone is told the form to give, and not to show a network
    it "refuses a legacy address the same way when hw shows Bitcoin Cash alone" $
      withHome $ \home -> do
        setDefaultNetwork home (Just "bch")
        setShownNetworks home ["bch"]
        (errorOf <$> hwJson home ["newcontact", "1A1zP1eP5QGefi2DMPTfTL5SLmv7DivfNa", "Satoshi"] [])
          `shouldReturn` Right "1A1zP1eP5QGefi2DMPTfTL5SLmv7DivfNa is a legacy address, which is valid on btc too. To add it on btc, give --network btc. To add it on bch, give its CashAddr form: bitcoincash:qp3wjpa3tjlj042z2wv7hahsldgwhwy0rq9sywjpyy"

    -- btc is hidden, and bch is the only shown network that reads the
    -- address. The --network would change nothing: bch refuses the form.
    it "refuses a legacy address the same way when bch alone reads it and is not the default network" $
      withHome $ \home -> do
        setShownNetworks home ["bch", "btctest"]
        setDefaultNetwork home (Just "btctest")
        (errorOf <$> hwJson home ["newcontact", cashLegacy, "Bob"] [])
          `shouldReturn` Right "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu is a legacy address, which is valid on btc too. To add it on btc, give --network btc. To add it on bch, give its CashAddr form: bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"

    -- A SegWit address of Bitcoin has no form on Bitcoin Cash
    it "refuses an address that does not read on the network of --network" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["newcontact", alice, "Alice", "--network", "bch"] [])
          `shouldReturn` Right "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4 is not an address of bch"

    it "refuses a word that is no address" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["newcontact", "landlord"] [])
          `shouldReturn` Right "landlord is not an address"

    it "refuses an address that is in the address book already, with the label it has" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (errorOf <$> hwJson home ["newcontact", landlord, "Somebody else"] [])
          `shouldReturn` Right "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is in the address book already, as \"Landlord\". To change its label, run: hw label --contact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU LABEL"

    -- Without the network, the command would label the contact on the
    -- default network, or be refused
    it "gives the command that changes the label with the network of the contact, for an address that is a contact on two networks" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest"] []
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Faucet", "--network", "btctest4"] []
        (errorOf <$> hwJson home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Somebody", "--network", "btctest4"] [])
          `shouldReturn` Right "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn is in the address book already, as \"Faucet\". To change its label, run: hw label --contact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn LABEL --network btctest4"

    -- receive gives out the first receiving address of the portfolio
    it "refuses an address of the wallet, with where it is" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (errorOf <$> hwJson home ["newcontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Me"] [])
          `shouldReturn` Right "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is an address of the wallet: bip44/0/0 of portfolio0 of wallet0. The address book is for the addresses of others. To label it, run: hw label 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj LABEL"

    -- The test networks share their keys: the portfolio has the address
    -- mhHhjvhZ… at bip44/0/0 on btctest and on btctest4
    it "gives the command that labels an address of the wallet with its network, when the wallet has the address on two networks" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "btctest"] []
        _ <- answer home ["receive", "--network", "btctest4"] []
        (errorOf <$> hwJson home ["newcontact", "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih", "Me", "--network", "btctest4"] [])
          `shouldReturn` Right "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih is an address of the wallet: bip44/0/0 of portfolio0 of wallet0. The address book is for the addresses of others. To label it, run: hw label mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih LABEL --network btctest4"

    -- The payment leaves its change at the first change address, which
    -- takes tags and no label
    it "refuses a change address of the wallet, and gives the command that tags it" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        (errorOf <$> hwJson home ["newcontact", "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", "Me"] [])
          `shouldReturn` Right "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn is an address of the wallet: bip44/1/0 of portfolio0 of wallet0. The address book is for the addresses of others. A change address takes tags, and no label. To tag it, run: hw tag 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn TAG"

    it "shows the address in one piece, then in fours, with its network" $
      withHome $ \home -> do
        shown <- Text.lines . runOut <$> hw home ["newcontact", alice, "Alice", "--tag", "friends"] []
        take 3 shown
          `shouldBe` [ "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4  \"Alice\"  [friends]",
                       "  In fours: bc1q w508 d6qe jxtd g4y5 r3za rvar y0c5 xw7k v8f3 t4",
                       "  Network : btc"
                     ]

changeSpec :: Spec
changeSpec =
  describe "A contact of the address book" $ do
    it "takes the label label gives it, by its address" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (contactOf <$> hwJson home ["label", landlord, "Mr Smith"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Mr Smith", [])

    it "is refused a label with a space at its end, and keeps its own" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (errorOf <$> hwJson home ["label", landlord, "Mr Smith "] [])
          `shouldReturn` Right "The label must not start or end with a space"
        (contactOf <$> hwJson home ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", [])

    it "loses its label with an empty one" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (contactOf <$> hwJson home ["label", landlord, ""] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "", [])

    it "takes the tags tag puts on it, besides those it has" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (contactOf <$> hwJson home ["tag", landlord, "kyc"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["kyc", "rent"])

    it "loses the tags untag takes off it" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent", "--tag", "kyc"] []
        (contactOf <$> hwJson home ["untag", landlord, "kyc"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])

    it "is refused the untag of a tag it does not have" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (errorOf <$> hwJson home ["untag", landlord, "kyc"] [])
          `shouldReturn` Right "The contact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU does not have the tag kyc"

    it "is shown by show, by its address" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (contactOf <$> hwJson home ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])

    -- The contact is on bch: its address is found without its prefix,
    -- and in its legacy form
    it "is found by either form of a Bitcoin Cash address" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", cashAddr, "Bob"] []
        (contactOf <$> hwJson home ["show", "qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"] [])
          `shouldReturn` Right ("bch", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "Bob", [])
        (contactOf <$> hwJson home ["label", cashLegacy, "Robert", "--network", "bch"] [])
          `shouldReturn` Right ("bch", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "Robert", [])

    it "is counted by tags, among what has each tag" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["newcontact", alice, "Alice", "--tag", "rent"] []
        listed <- hwJson home ["tags"] []
        case listed of
          ResponseTags [use] -> (tagText (shownTag use.tagUseTag), use.tagUseAddresses, use.tagUseTxs, use.tagUseContacts) `shouldBe` ("rent", 0, 0, 2)
          other -> expectationFailure (show other)

    it "takes the new name of a tag that renametag renames" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["renametag", "rent", "housing"] []
        (contactOf <$> hwJson home ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["housing"])

    it "loses a tag that deletetag deletes, which says how many contacts had it" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["newcontact", alice, "Alice", "--tag", "rent"] []
        deleted <- hwJson home ["deletetag", "rent", "--yes"] []
        case deleted of
          ResponseTagDeleted use -> (tagText (shownTag use.tagUseTag), use.tagUseAddresses, use.tagUseTxs, use.tagUseContacts) `shouldBe` ("rent", 0, 0, 2)
          other -> expectationFailure (show other)
        (contactOf <$> hwJson home ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", [])

    -- The address is neither of the wallet nor of the address book
    it "must be in the address book to be labelled, and the refusal says how to add it" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["label", landlord, "Landlord"] [])
          `shouldReturn` Right "The wallet has not generated the address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU LABEL"

    it "must be in the address book to be tagged, and the refusal says how to add it" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["tag", landlord, "rent"] [])
          `shouldReturn` Right "The wallet has not generated the address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU LABEL"

    it "must be in the address book for untag to take a tag off it, and the refusal says how to add it" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["untag", landlord, "rent"] [])
          `shouldReturn` Right "The wallet has not generated the address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU LABEL"

    -- Without the network, newcontact would ask for it
    it "must be in the address book, and the command that adds it keeps the --network typed" $
      withHome $ \home -> do
        (errorOf <$> hwJson home ["label", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest4"] [])
          `shouldReturn` Right "The wallet has not generated the address mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn LABEL --network btctest4"
        (errorOf <$> hwJson home ["tag", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "friends", "--network", "btctest4"] [])
          `shouldReturn` Right "The wallet has not generated the address mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn LABEL --network btctest4"

    -- newcontact refuses the legacy form on bch
    it "must be in the address book, and the command that adds a legacy address on bch gives its CashAddr form" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["tag", cashLegacy, "friends", "--network", "bch"] [])
          `shouldReturn` Right "The wallet has not generated the address 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a LABEL --network bch"

    -- An address that starts with 1 is none of a test network. A command
    -- without the network would add a contact of btc.
    it "must be an address of the --network typed: the refusal is that of newcontact, and advises no command" $
      withHome $ \home -> do
        let refusalOf args = errorOf <$> hwJson home (args <> ["--network", "btctest4"]) []
        refusalOf ["label", landlord, "Landlord"] `shouldReturn` Right "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not an address of btctest4"
        refusalOf ["tag", landlord, "friends"] `shouldReturn` Right "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not an address of btctest4"
        refusalOf ["untag", landlord, "friends"] `shouldReturn` Right "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not an address of btctest4"
        refusalOf ["newcontact", landlord, "Landlord"] `shouldReturn` Right "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is not an address of btctest4"

    it "is said to be on its own network when it is in the address book, for a --network that does not read it" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (errorOf <$> hwJson home ["tag", landlord, "friends", "--network", "btctest4"] [])
          `shouldReturn` Right "The contact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is on btc, not on the --network btctest4"

    -- The default network is btc. Without a network, newcontact would ask
    -- for one.
    it "must be in the address book, and the command that adds an address of two test networks asks for the network" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "btctest", "btctest4"]
        (errorOf <$> hwJson home ["tag", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "friends"] [])
          `shouldReturn` Right "The wallet has not generated the address mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn LABEL --network NETWORK"

    -- newcontact makes a contact of btc from a legacy address, also when
    -- the default network is bch
    it "must be in the address book, and the command that adds a legacy address on btc names btc when the default network is bch, and adds it there" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch"]
        setDefaultNetwork home (Just "bch")
        (errorOf <$> hwJson home ["label", cashLegacy, "Bob"] [])
          `shouldReturn` Right "The wallet has not generated the address 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu LABEL --network btc"
        (contactOf <$> hwJson home ["newcontact", "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu", "LABEL", "--network", "btc"] [])
          `shouldReturn` Right ("btc", "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu", "LABEL", [])

    it "must be in the address book, and the command that adds a legacy address gives its CashAddr form when hw shows bch alone, and adds it there" $
      withHome $ \home -> do
        setDefaultNetwork home (Just "bch")
        setShownNetworks home ["bch"]
        (errorOf <$> hwJson home ["untag", cashLegacy, "friends"] [])
          `shouldReturn` Right "The wallet has not generated the address 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a LABEL"
        (contactOf <$> hwJson home ["newcontact", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "LABEL"] [])
          `shouldReturn` Right ("bch", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "LABEL", [])

    -- The user puts bchtest4 in the place of NETWORK
    it "must be in the address book, and the command that adds a legacy address of two networks of Bitcoin Cash adds it on the one the user gives" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bchtest3", "bchtest4"]
        (errorOf <$> hwJson home ["tag", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "friends"] [])
          `shouldReturn` Right "The wallet has not generated the address mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn on this computer, and it is not in the address book. To add an address of somebody else to the address book, run: hw newcontact bchtest:qqjr7yu573z4faxw8ltgvjwpntwys08fysk07zmvce LABEL --network NETWORK"
        (contactOf <$> hwJson home ["newcontact", "bchtest:qqjr7yu573z4faxw8ltgvjwpntwys08fysk07zmvce", "LABEL", "--network", "bchtest4"] [])
          `shouldReturn` Right ("bchtest4", "bchtest:qqjr7yu573z4faxw8ltgvjwpntwys08fysk07zmvce", "LABEL", [])

deleteSpec :: Spec
deleteSpec =
  describe "deletecontact" $ do
    it "deletes a contact, and answers with the contact as it was" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (contactOf <$> hwJson home ["deletecontact", landlord, "--yes"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right []

    it "leaves the other contacts as they are" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["newcontact", alice, "Alice"] []
        _ <- answer home ["deletecontact", landlord, "--yes"] []
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Alice"])]

    it "keeps the tags the contact had as tags of the database" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["deletecontact", landlord, "--yes"] []
        listed <- hwJson home ["tags"] []
        case listed of
          ResponseTags [use] -> (tagText (shownTag use.tagUseTag), colorName <$> shownTagColor use.tagUseTag, use.tagUseContacts) `shouldBe` ("rent", Nothing, 0)
          other -> expectationFailure (show other)

    it "refuses an address the address book does not have" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["deletecontact", landlord] [])
          `shouldReturn` Right "The address book has no contact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU. hw contacts lists them."

    it "shows the contact it deleted" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        shown <- Text.lines . runOut <$> hw home ["deletecontact", landlord, "--yes"] []
        shown
          `shouldBe` [ "Deleted from the address book",
                       "  1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  \"Landlord\""
                     ]

    it "asks first, with the contact and its label, and what becomes of the transactions that paid it" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        run <- hw home ["deletecontact", landlord] ["y"]
        Text.lines (runErr run)
          `shouldBe` [ "The contact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU \"Landlord\" will be deleted from",
                       "the address book.",
                       "The transactions that paid the address stay in the history, and show it as the",
                       "address of a stranger.",
                       "Delete the contact? [y/N] "
                     ]

    -- The tag rent stays in the database, for what else has it
    it "asks with a word that the tags stay, when the contact has tags" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        run <- hw home ["deletecontact", landlord] ["n"]
        take 1 (drop 2 (Text.lines (runErr run))) `shouldBe` ["Its tags come off it, and the tags themselves stay."]

    it "deletes the contact once the user answers yes" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        run <- hw home ["deletecontact", landlord] ["y"]
        runExit run `shouldBe` ExitSuccess
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right []

    it "keeps the contact when the user answers no, and hw fails" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        run <- hw home ["deletecontact", landlord] ["n"]
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printed "Nothing was deleted"
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Landlord"])]

    it "asks nothing with --yes" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        run <- hw home ["deletecontact", landlord, "--yes"] []
        (runExit run, runErr run) `shouldBe` (ExitSuccess, "")

listingSpec :: Spec
listingSpec =
  describe "contacts" $ do
    it "lists the contacts in the order of their labels, capital and small letters alike" $
      withHome $ \home -> do
        threeContacts home
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Alice", "landlord", "Zoe"])]

    it "lists them in the reverse order with --reverse" $
      withHome $ \home -> do
        threeContacts home
        (listedOf <$> hwJson home ["contacts", "--reverse"] []) `shouldReturn` Right [("btc", ["Zoe", "landlord", "Alice"])]

    it "puts a contact without a label last" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord] []
        _ <- answer home ["newcontact", alice, "Alice"] []
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Alice", ""])]

    it "lists the contacts of each network in a group of its own, btc first" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", cashAddr, "Bob"] []
        _ <- answer home ["newcontact", alice, "Alice"] []
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Alice"]), ("bch", ["Bob"])]

    it "keeps the contacts of one network with --network" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", cashAddr, "Bob"] []
        _ <- answer home ["newcontact", alice, "Alice"] []
        (listedOf <$> hwJson home ["contacts", "--network", "bch"] []) `shouldReturn` Right [("bch", ["Bob"])]

    it "keeps the contacts that have the tag of --tag" $
      withHome $ \home -> do
        threeContacts home
        (listedOf <$> hwJson home ["contacts", "--tag", "friends"] []) `shouldReturn` Right [("btc", ["Alice", "Zoe"])]

    it "refuses a word that is no tag" $
      withHome $ \home -> do
        threeContacts home
        (errorOf <$> hwJson home ["contacts", "--tag", "nope"] [])
          `shouldReturn` Right "There is no tag nope. hw tags lists the tags."

    it "goes on after the contact --after names, for as many rows as --max says" $
      withHome $ \home -> do
        threeContacts home
        (listedOf <$> hwJson home ["contacts", "--after", alice, "--max", "1"] []) `shouldReturn` Right [("btc", ["landlord"])]

    it "refuses to go on after a word that is no address, and says that --after takes an address" $
      withHome $ \home -> do
        threeContacts home
        (errorOf <$> hwJson home ["contacts", "--after", "landlord"] [])
          `shouldReturn` Right "landlord is not an address: --after takes the address of a row of the listing"

    -- 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu and bitcoincash:qpm2qszn... are the
    -- two forms of one key. The contact of btc is listed in the first
    -- form, and the contact of bch in the second: the first form names
    -- the row of btc alone, and the section of bch follows it.
    it "goes on after a contact of btc whose key is a contact of bch too, the address read as the listing writes it" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", cashLegacy, "Bob on Bitcoin"] []
        _ <- answer home ["newcontact", cashAddr, "Bob"] []
        (listedOf <$> hwJson home ["contacts", "--after", cashLegacy] []) `shouldReturn` Right [("bch", ["Bob"])]

    -- The listing writes a contact of bch in the CashAddr form alone
    it "does not go on after the legacy form of a contact of bch, which is no row of the listing" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", cashAddr, "Bob"] []
        (errorOf <$> hwJson home ["contacts", "--after", cashLegacy] [])
          `shouldReturn` Right "The contact 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu is not among the contacts listed"

    -- The test networks of Bitcoin write an address the same way: the
    -- listing has the same row in two sections
    it "refuses to go on after an address that is a contact on two test networks, and asks for --network" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest"] []
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest4"] []
        (errorOf <$> hwJson home ["contacts", "--after", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn"] [])
          `shouldReturn` Right "The address mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn is on btctest and btctest4: give the --network"

    it "refuses to go on after an address that is no contact" $
      withHome $ \home -> do
        threeContacts home
        (errorOf <$> hwJson home ["contacts", "--after", "191J7K3FaXXyM7C9ceSMRsJNF6aWCvvf1Q"] [])
          `shouldReturn` Right "The contact 191J7K3FaXXyM7C9ceSMRsJNF6aWCvvf1Q is not among the contacts listed"

    -- The home shows every network, so the section says which one it is
    it "shows each contact in two lines on the screen, under the name of its network" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", alice, "Alice", "--tag", "friends"] []
        shown <- Text.lines . runOut <$> hw home ["contacts"] []
        shown
          `shouldBe` [ "btc",
                       "",
                       "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4  \"Alice\"  [friends]",
                       "  bc1q w508 d6qe jxtd g4y5 r3za rvar y0c5 xw7k v8f3 t4"
                     ]

    it "names the network of a section on the screen though hw shows one network only" $
      withHome $ \home -> do
        setShownNetworks home ["btc"]
        _ <- answer home ["newcontact", alice, "Alice"] []
        shown <- Text.lines . runOut <$> hw home ["contacts"] []
        take 3 shown `shouldBe` ["btc", "", "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4  \"Alice\""]

    it "starts with a line that names the tags it keeps" $
      withHome $ \home -> do
        threeContacts home
        shown <- Text.lines . runOut <$> hw home ["contacts", "--tag", "friends"] []
        take 2 shown `shouldBe` ["Contacts tagged friends", ""]

    it "lists the contacts that have no tag, under a line that says so, with --untagged" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", alice, "Alice", "--tag", "friends"] []
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        shown <- Text.lines . runOut <$> hw home ["contacts", "--network", "btc", "--untagged"] []
        take 5 shown
          `shouldBe` [ "Contacts without a tag",
                       "",
                       "btc",
                       "",
                       "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  \"Landlord\""
                     ]

    it "says how to add a contact when the address book is empty" $
      withHome $ \home -> do
        shown <- Text.lines . runOut <$> hw home ["contacts"] []
        shown
          `shouldBe` [ "There are no contacts to display",
                       "To add an address of somebody else to the address book, run: hw newcontact ADDRESS LABEL"
                     ]

    -- The three contacts are on btc: the address book is not empty
    it "says that there are no contacts to display, and not how to add one, when --network leaves none" $
      withHome $ \home -> do
        threeContacts home
        (Text.lines . runOut <$> hw home ["contacts", "--network", "bch"] [])
          `shouldReturn` ["There are no contacts to display"]

    -- Two contacts on btc have the tag friends, and none on bch
    it "says the same under the line of the tags kept, when the tags leave none" $
      withHome $ \home -> do
        threeContacts home
        (Text.lines . runOut <$> hw home ["contacts", "--network", "bch", "--tag", "friends"] [])
          `shouldReturn` ["Contacts tagged friends", "", "There are no contacts to display"]

    it "says the same after the last contact of the listing, with --after" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (Text.lines . runOut <$> hw home ["contacts", "--after", landlord] [])
          `shouldReturn` ["There are no contacts to display"]

    -- The command line narrows the listing: hw does not look whether the
    -- address book holds a contact elsewhere
    it "says the same of an empty address book when the command line narrows the listing" $
      withHome $ \home ->
        (Text.lines . runOut <$> hw home ["contacts", "--network", "btc"] [])
          `shouldReturn` ["There are no contacts to display"]

{- A contact the wallet holds -}

-- | A home whose wallet came to hold the address of a contact. The user
-- added the first receiving address of the test wallet,
-- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, as the contact Savings, tagged
-- friends, before this computer generated it: hw could not know it for
-- an address of the wallet. receive then gave it out, at bip44/0/0 of
-- portfolio0.
holdingContact :: FilePath -> IO ()
holdingContact home = do
  newTestPortfolio home
  _ <- answer home ["newcontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Savings", "--tag", "friends"] []
  void $ answer home ["receive"] []

-- | The contacts contacts lists, each by its label, with the address of
-- the wallet it is, if a wallet holds its address
holdersOf :: Response -> Either String [(Text, Maybe Holder)]
holdersOf (ResponseContacts groups) = Right [(contactLabel contact, holderM) | (_, contacts) <- groups, (contact, holderM) <- contacts]
holdersOf other = Left (show other)

-- | The contacts sync lists as held by the wallet: the network of each
-- group, with the label of each contact and its address of the wallet
syncHeldOf :: Response -> Either String [(String, [(Text, Holder)])]
syncHeldOf (ResponseSync _ _ _ held _) = Right [(net.name, [(contactLabel contact, holder) | (contact, holder) <- contacts]) | (net, contacts) <- held]
syncHeldOf other = Left (show other)

heldSpec :: Spec
heldSpec =
  describe "A contact whose address the wallet came to hold" $ do
    it "is still listed by contacts, with a third line that names the address of the wallet it is and says to delete it" $
      withHome $ \home -> do
        holdingContact home
        shown <- Text.lines . runOut <$> hw home ["contacts", "--network", "btc"] []
        shown
          `shouldBe` [ "btc",
                       "",
                       "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  \"Savings\"  [friends]",
                       "  1KEn 7jEX a7KC LeZy 59dk a5qR JBLn PMmr Lj",
                       "  now bip44/0/0 of portfolio0: delete the contact"
                     ]

    -- The second test mnemonic makes wallet1
    it "is listed with the wallet of that address in a database of several wallets" $
      withHome $ \home -> do
        holdingContact home
        newPortfolioOf home testMnemonic2
        shown <- Text.lines . runOut <$> hw home ["contacts", "--network", "btc"] []
        -- Below the network, a blank line, the address and the address in fours
        drop 4 shown `shouldBe` ["  now bip44/0/0 of portfolio0 of wallet0: delete the contact"]

    it "comes with its address of the wallet in the answer of contacts, and a contact of somebody else without one" $
      withHome $ \home -> do
        holdingContact home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (holdersOf <$> hwJson home ["contacts"] [])
          `shouldReturn` Right [("Landlord", Nothing), ("Savings", Just (Holder (PortfolioRef 0 0) (PoolPath Bip44 (Deriv :/ idx 0 :/ idx 0))))]

    -- The wallet holds the address 1KEn7jEX… on btc. On bch it has other
    -- keys, so the same address there, in its CashAddr form, is of
    -- somebody else.
    it "is not marked when it is on another network than the one the wallet holds the address on" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", cashTextOf (externalAddr 0), "Savings"] []
        _ <- answer home ["receive"] []
        (holdersOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("Savings", Nothing)]

    it "is named in the answer of receive that gives its address out, with its label and its tags" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Savings", "--tag", "friends"] []
        shown <- Text.lines . runOut <$> hw home ["receive"] []
        take 1 (reverse shown) `shouldBe` ["  Address book: also a contact, \"Savings\" [friends]: delete the contact"]

    -- show takes the address for that of the wallet, and names the
    -- contact in its last field
    it "is named in the answer of show for its address, which shows the address of the wallet" $
      withHome $ \home -> do
        holdingContact home
        shown <- Text.lines . runOut <$> hw home ["show", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"] []
        (take 1 shown, take 1 (reverse shown))
          `shouldBe` ( ["bip44/0/0  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"],
                       ["  Address book: also a contact, \"Savings\" [friends]: delete the contact"]
                     )

    -- The address of the wallet has no tag: friends is on the contact
    it "is named in the refusal of untag for a tag that it has and that the address of the wallet lacks" $
      withHome $ \home -> do
        holdingContact home
        (errorOf <$> hwJson home ["untag", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "friends"] [])
          `shouldReturn` Right "The address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj does not have the tag friends. The contact of the address book at this address has the tag friends, but the wallet holds the address now, and untag works on the address of the wallet. To take it off the contact, run: hw untag --contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj friends. To delete the contact, run: hw deletecontact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"

    it "is named in the refusal of untag for two tags that it has, with the command that takes both off it" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Savings", "--tag", "family", "--tag", "friends"] []
        _ <- answer home ["receive"] []
        (errorOf <$> hwJson home ["untag", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "family", "friends"] [])
          `shouldReturn` Right "The address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj does not have the tags family friends. The contact of the address book at this address has the tags family friends, but the wallet holds the address now, and untag works on the address of the wallet. To take them off the contact, run: hw untag --contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj family friends. To delete the contact, run: hw deletecontact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"

    -- The wallet holds the address mhHhjvhZ… on btctest4 alone. Without the
    -- network, the two commands would ask for it.
    it "is named in the refusal of untag with commands that name its network, for an address that is a contact on two networks" $
      withHome $ \home -> do
        newTestPortfolio home
        onTwoTestNetworks home "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih"
        _ <- answer home ["receive", "--network", "btctest4"] []
        (errorOf <$> hwJson home ["untag", "mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih", "friends"] [])
          `shouldReturn` Right "The address mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih does not have the tag friends. The contact of the address book at this address has the tag friends, but the wallet holds the address now, and untag works on the address of the wallet. To take it off the contact, run: hw untag --contact mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih friends --network btctest4. To delete the contact, run: hw deletecontact mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih --network btctest4"

    it "is not named in the refusal of untag for a tag that it does not have either" $
      withHome $ \home -> do
        holdingContact home
        (errorOf <$> hwJson home ["untag", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "kyc"] [])
          `shouldReturn` Right "The address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj does not have the tag kyc"

    it "is deleted by deletecontact, whose question says where the wallet holds its address" $
      withHome $ \home -> do
        holdingContact home
        run <- hw home ["deletecontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"] ["y"]
        Text.lines (runErr run)
          `shouldBe` [ "The contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj \"Savings\" will be deleted from",
                       "the address book.",
                       "Its tags come off it, and the tags themselves stay.",
                       "The wallet holds its address, at bip44/0/0 of portfolio0 of wallet0: the",
                       "transactions show it by that path already.",
                       "Delete the contact? [y/N] "
                     ]
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right []

    it "is listed at the end of sync, with its address of the wallet" $
      withChain paidChain $ \home _ -> do
        holdingContact home
        (syncHeldOf <$> hwJson home ["sync"] [])
          `shouldReturn` Right [("btc", [("Savings", Holder (PortfolioRef 0 0) (PoolPath Bip44 (Deriv :/ idx 0 :/ idx 0)))])]

    -- The first sync found the payment. The second has nothing new, and
    -- names the contact again: it is still in the address book.
    it "is named by each sync until it is deleted, after the syncs, with a sentence on its tags" $
      withChain paidChain $ \home _ -> do
        holdingContact home
        _ <- answer home ["sync"] []
        shown <- Text.lines . runOut <$> hw home ["sync"] []
        take 5 (dropWhile (/= "The wallet now holds the address of a contact of the address book:") shown)
          `shouldBe` [ "The wallet now holds the address of a contact of the address book:",
                       "  1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  \"Savings\"  [friends]",
                       "    now bip44/0/0 of portfolio0: delete the contact",
                       "Its tags still count in tags, and in txs --address-tag and txs --untagged, until",
                       "you delete the contact."
                     ]

    it "is no longer named by sync once it is deleted" $
      withChain paidChain $ \home _ -> do
        holdingContact home
        _ <- answer home ["deletecontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--yes"] []
        (syncHeldOf <$> hwJson home ["sync"] []) `shouldReturn` Right []

    -- The contact is on btc
    it "is named by a sync of its network alone, with --network" $
      withChain paidChain $ \home _ -> do
        holdingContact home
        (syncHeldOf <$> hwJson home ["sync", "--network", "bch"] []) `shouldReturn` Right []
        (syncHeldOf <$> hwJson home ["sync", "--network", "btc"] [])
          `shouldReturn` Right [("btc", [("Savings", Holder (PortfolioRef 0 0) (PoolPath Bip44 (Deriv :/ idx 0 :/ idx 0)))])]

    -- The landlord is nobody's address in this database
    it "is the only kind of contact that sync names: a contact of somebody else is not" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (syncHeldOf <$> hwJson home ["sync"] []) `shouldReturn` Right []

{- The label of a contact, by --contact -}

labelContactSpec :: Spec
labelContactSpec =
  describe "label --contact" $ do
    it "changes the label of a contact, which the answer shows" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (contactOf <$> hwJson home ["label", "--contact", landlord, "Mr Smith"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Mr Smith", ["rent"])

    it "removes the label of a contact with an empty one" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (contactOf <$> hwJson home ["label", "--contact", landlord, ""] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "", [])

    -- The contact is Savings, tagged friends. The address of the wallet
    -- is labelled Rent.
    it "changes the contact alone when a wallet holds its address: the address of the wallet keeps its label" $
      withHome $ \home -> do
        holdingContact home
        _ <- answer home ["label", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent"] []
        (contactOf <$> hwJson home ["label", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Old savings"] [])
          `shouldReturn` Right ("btc", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Old savings", ["friends"])
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Old savings"])]
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent")]

    it "is the only way to it then: label without --contact changes the address of the wallet, and leaves the contact as it was" $
      withHome $ \home -> do
        holdingContact home
        (addressesOf <$> hwJson home ["label", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent"] [])
          `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent")]
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Savings"])]

    it "refuses a contact that was deleted, although a wallet holds its address, and changes nothing" $
      withHome $ \home -> do
        holdingContact home
        _ <- answer home ["label", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent"] []
        _ <- answer home ["deletecontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--yes"] []
        (failureOf <$> hwJson home ["label", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Savings"] [])
          `shouldReturn` Right (NoReason, "The address book has no contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj. hw contacts lists them.")
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right []
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Rent")]

    it "refuses an address of the wallet that never was a contact, and makes no contact of it" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        (failureOf <$> hwJson home ["label", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Savings"] [])
          `shouldReturn` Right (NoReason, "The address book has no contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj. hw contacts lists them.")
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right []
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "")]

    it "changes the contact on the network of --network alone, for an address that is a contact on two" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest"] []
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest4"] []
        (contactOf <$> hwJson home ["label", "--contact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Faucet", "--network", "btctest4"] [])
          `shouldReturn` Right ("btctest4", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Faucet", [])
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btctest", ["Tester"]), ("btctest4", ["Faucet"])]

    -- The default network is btc
    it "asks for --network when the address is a contact on two networks, neither of them the default one" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest"] []
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest4"] []
        (errorOf <$> hwJson home ["label", "--contact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Faucet"] [])
          `shouldReturn` Right "The contact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn is on btctest and btctest4: give the --network"
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btctest", ["Tester"]), ("btctest4", ["Tester"])]

    it "works in a home without a portfolio" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (contactOf <$> hwJson home ["label", "--contact", landlord, "Mr Smith"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Mr Smith", [])

    it "takes either form of a Bitcoin Cash address" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", cashAddr, "Bob"] []
        (contactOf <$> hwJson home ["label", "--contact", cashLegacy, "Robert"] [])
          `shouldReturn` Right ("bch", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "Robert", [])

    -- What label labels without --contact: a path, the short id of a
    -- transaction, and the active portfolio and its wallet
    it "refuses what is not an address, and says what it takes" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        let refusalOf word = errorOf <$> hwJson home ["label", "--contact", word, "Savings"] []
        refusalOf "bip44/0/0" `shouldReturn` Right "label --contact takes the address of a contact: hw label --contact ADDRESS LABEL"
        refusalOf "61ecd188" `shouldReturn` Right "label --contact takes the address of a contact: hw label --contact ADDRESS LABEL"
        refusalOf "portfolio" `shouldReturn` Right "label --contact takes the address of a contact: hw label --contact ADDRESS LABEL"
        refusalOf "wallet" `shouldReturn` Right "label --contact takes the address of a contact: hw label --contact ADDRESS LABEL"
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "")]

    it "refuses --type, and the contact keeps its label" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (errorOf <$> hwJson home ["label", "--contact", landlord, "Mr Smith", "--type", "bip44"] [])
          `shouldReturn` Right "label takes no --type with an address"
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Landlord"])]

    it "refuses an address whose label was left out, with the command to type, and the contact keeps its label" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (errorOf <$> hwJson home ["label", "--contact", landlord] [])
          `shouldReturn` Right "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU reads as an address. To label it, give the label after it: hw label --contact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU LABEL"
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Landlord"])]

    it "keeps the --network typed in the command to type, for an address whose label was left out" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest"] []
        _ <- answer home ["newcontact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", "--network", "btctest4"] []
        (errorOf <$> hwJson home ["label", "--contact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "--network", "btctest4"] [])
          `shouldReturn` Right "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn reads as an address. To label it, give the label after it: hw label --contact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn LABEL --network btctest4"

    it "refuses a label with a space at its end, and the contact keeps its label" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (errorOf <$> hwJson home ["label", "--contact", landlord, "Mr Smith "] [])
          `shouldReturn` Right "The label must not start or end with a space"
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Landlord"])]

    -- A program reads this text. It does not tell that a wallet holds the
    -- address: contacts does, under ownaddress.
    it "answers with this text for a contact whose address a wallet holds, with --json" $
      withHome $ \home -> do
        holdingContact home
        datedAsFixtures home
        jsonText home ["label", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Old savings"]
          `shouldReturn` (ExitSuccess, labelledContactText)

-- | The contact at 1KEn7jEX…, tagged friends, once label --contact gave it
-- the label Old savings
labelledContactText :: Text
labelledContactText =
  [r|{
  "contact": {
    "address": "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
    "created": "2023-11-14T22:13:20Z",
    "label": "Old savings",
    "tags": [
      {
        "color": null,
        "name": "friends"
      }
    ]
  },
  "network": "btc",
  "type": "contact"
}
|]

{- The tags of a contact, by --contact -}

tagContactSpec :: Spec
tagContactSpec =
  describe "tag --contact and untag --contact" $ do
    it "put a tag on a contact, which the answer shows beside the tags it had" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (contactOf <$> hwJson home ["tag", "--contact", landlord, "kyc"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["kyc", "rent"])

    it "take a tag off a contact, which keeps its other tag and its label" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent", "--tag", "kyc"] []
        (contactOf <$> hwJson home ["untag", "--contact", landlord, "kyc"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])

    it "give the tag the colour of --color" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["tag", "--contact", landlord, "rent", "--color", "red"] []
        (tagUsesOf <$> hwJson home ["tags"] []) `shouldReturn` Right [("rent", Just "red", 0, 0)]

    -- The contact is Savings, tagged friends
    it "tag the contact alone when a wallet holds its address: the address of the wallet has no tag" $
      withHome $ \home -> do
        holdingContact home
        (contactOf <$> hwJson home ["tag", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "family"] [])
          `shouldReturn` Right ("btc", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Savings", ["family", "friends"])
        (addressTagsOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", [])]

    -- tag without --contact puts friends on the address of the wallet
    it "take a tag off the contact alone when a wallet holds its address: the address of the wallet keeps the same tag" $
      withHome $ \home -> do
        holdingContact home
        _ <- answer home ["tag", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "friends"] []
        (contactOf <$> hwJson home ["untag", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "friends"] [])
          `shouldReturn` Right ("btc", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "Savings", [])
        (addressTagsOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", ["friends"])]

    -- The chain pays 50000 to the address, which is of the wallet and of
    -- the contact. The coin stays free to spend.
    it "lock no coin of the wallet with a tag that locks its coins, put on a contact whose address the wallet holds" $
      withChain paidChain $ \home _ -> do
        holdingContact home
        _ <- answer home ["sync"] []
        _ <- answer home ["tag", "savings", "--lock-coins"] []
        _ <- answer home ["tag", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "savings"] []
        (fmap (fmap (\(_, _, _, lock, spendable) -> (lock, spendable))) . coinsShown <$> hwJson home ["coins"] [])
          `shouldReturn` Right [(Nothing, True)]

    -- The tag friends stays in the database once the contact is gone
    it "refuse to tag a contact that was deleted, although a wallet holds its address, and make no contact and no tag" $
      withHome $ \home -> do
        holdingContact home
        _ <- answer home ["deletecontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--yes"] []
        (failureOf <$> hwJson home ["tag", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "family"] [])
          `shouldReturn` Right (NoReason, "The address book has no contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj. hw contacts lists them.")
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right []
        (addressTagsOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", [])]
        (tagUsesOf <$> hwJson home ["tags"] []) `shouldReturn` Right [("friends", Nothing, 0, 0)]

    it "colour no tag when they refuse the contact" $
      withHome $ \home -> do
        holdingContact home
        _ <- answer home ["deletecontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--yes"] []
        (errorOf <$> hwJson home ["tag", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "friends", "--color", "red"] [])
          `shouldReturn` Right "The address book has no contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj. hw contacts lists them."
        (tagUsesOf <$> hwJson home ["tags"] []) `shouldReturn` Right [("friends", Nothing, 0, 0)]

    it "refuse to untag a contact that was deleted, although a wallet holds its address with the same tag" $
      withHome $ \home -> do
        holdingContact home
        _ <- answer home ["tag", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "friends"] []
        _ <- answer home ["deletecontact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--yes"] []
        (failureOf <$> hwJson home ["untag", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "friends"] [])
          `shouldReturn` Right (NoReason, "The address book has no contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj. hw contacts lists them.")
        (addressTagsOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", ["friends"])]

    it "tag the contact on the network of --network alone, for an address that is a contact on two" $
      withHome $ \home -> do
        onTwoTestNetworks home "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn"
        (contactOf <$> hwJson home ["tag", "--contact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "family", "--network", "btctest4"] [])
          `shouldReturn` Right ("btctest4", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", ["family", "friends"])
        (contactOf <$> hwJson home ["show", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "--network", "btctest"] [])
          `shouldReturn` Right ("btctest", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", ["friends"])

    it "untag the contact on the network of --network alone, for an address that is a contact on two" $
      withHome $ \home -> do
        onTwoTestNetworks home "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn"
        (contactOf <$> hwJson home ["untag", "--contact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "friends", "--network", "btctest4"] [])
          `shouldReturn` Right ("btctest4", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", [])
        (contactOf <$> hwJson home ["show", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "--network", "btctest"] [])
          `shouldReturn` Right ("btctest", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "Tester", ["friends"])

    -- The default network is btc
    it "ask for --network when the address is a contact on two networks, neither of them the default one" $
      withHome $ \home -> do
        onTwoTestNetworks home "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn"
        (errorOf <$> hwJson home ["tag", "--contact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "family"] [])
          `shouldReturn` Right "The contact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn is on btctest and btctest4: give the --network"
        (errorOf <$> hwJson home ["untag", "--contact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "friends"] [])
          `shouldReturn` Right "The contact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn is on btctest and btctest4: give the --network"

    it "work in a home without a portfolio" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (contactOf <$> hwJson home ["tag", "--contact", landlord, "rent"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])
        (contactOf <$> hwJson home ["untag", "--contact", landlord, "rent"] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", [])

    it "refuse to take off a tag that the contact does not have, and leave it its tags" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (errorOf <$> hwJson home ["untag", "--contact", landlord, "rent", "kyc"] [])
          `shouldReturn` Right "The contact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU does not have the tag kyc"
        (contactOf <$> hwJson home ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])

    -- What tag tags without --contact: a path and the short id of a
    -- transaction. The word kyc names nothing.
    it "refuse what is not an address, and say what they take" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        let refusalOf command word = errorOf <$> hwJson home [command, "--contact", word, "family"] []
        refusalOf "tag" "bip44/0/0" `shouldReturn` Right "tag --contact takes the address of a contact: hw tag --contact ADDRESS TAG"
        refusalOf "tag" "61ecd188" `shouldReturn` Right "tag --contact takes the address of a contact: hw tag --contact ADDRESS TAG"
        refusalOf "tag" "kyc" `shouldReturn` Right "tag --contact takes the address of a contact: hw tag --contact ADDRESS TAG"
        refusalOf "untag" "bip44/0/0" `shouldReturn` Right "untag --contact takes the address of a contact: hw untag --contact ADDRESS TAG"
        refusalOf "untag" "61ecd188" `shouldReturn` Right "untag --contact takes the address of a contact: hw untag --contact ADDRESS TAG"
        refusalOf "untag" "kyc" `shouldReturn` Right "untag --contact takes the address of a contact: hw untag --contact ADDRESS TAG"
        (addressTagsOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", [])]
        (tagUsesOf <$> hwJson home ["tags"] []) `shouldReturn` Right []

    it "refuse an address whose tags were left out, with the command to type" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (errorOf <$> hwJson home ["tag", "--contact", landlord] [])
          `shouldReturn` Right "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU reads as an address. To tag it, give the tags after it: hw tag --contact 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU TAG"

    it "keep the --network typed in the command to type, for an address whose tags were left out" $
      withHome $ \home -> do
        onTwoTestNetworks home "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn"
        (errorOf <$> hwJson home ["tag", "--contact", "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn", "--network", "btctest4"] [])
          `shouldReturn` Right "mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn reads as an address. To tag it, give the tags after it: hw tag --contact mipcBbFg9gMiCh81Kj8tqqdgoZub1ZJRfn TAG --network btctest4"

    -- Without --contact, each of these sets up the tag rent
    it "set up no tag typed alone" $
      withHome $ \home -> do
        let refusalOf options = errorOf <$> hwJson home (["tag", "--contact", "rent"] <> options) []
        refusalOf [] `shouldReturn` Right "tag --contact takes the address of a contact: hw tag --contact ADDRESS TAG"
        refusalOf ["--color", "red"] `shouldReturn` Right "tag --contact takes the address of a contact: hw tag --contact ADDRESS TAG"
        refusalOf ["--lock-coins"] `shouldReturn` Right "tag --contact takes the address of a contact: hw tag --contact ADDRESS TAG"
        (tagUsesOf <$> hwJson home ["tags"] []) `shouldReturn` Right []

    it "refuse --with-change, and the contact keeps its tags" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (errorOf <$> hwJson home ["tag", "--contact", landlord, "kyc", "--with-change"] [])
          `shouldReturn` Right "tag takes no --with-change with a contact: its payments are not of the wallet, so hw knows no change of them"
        (errorOf <$> hwJson home ["untag", "--contact", landlord, "rent", "--with-change"] [])
          `shouldReturn` Right "untag takes no --with-change with a contact: its payments are not of the wallet, so hw knows no change of them"
        (contactOf <$> hwJson home ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])

    it "refuse --type, and the contact keeps its tags" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (errorOf <$> hwJson home ["tag", "--contact", landlord, "kyc", "--type", "bip44"] [])
          `shouldReturn` Right "tag takes no --type with an address"
        (errorOf <$> hwJson home ["untag", "--contact", landlord, "rent", "--type", "bip44"] [])
          `shouldReturn` Right "untag takes no --type with an address"
        (contactOf <$> hwJson home ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])

    it "refuse --lock-coins and --unlock-coins, and the contact keeps its tags" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        (errorOf <$> hwJson home ["tag", "--contact", landlord, "savings", "--lock-coins"] [])
          `shouldReturn` Right "--lock-coins goes with a tag alone, and is about the coins at every address that has the tag: hw tag savings --lock-coins. To lock one coin, use lockcoin."
        (errorOf <$> hwJson home ["tag", "--contact", landlord, "savings", "--unlock-coins"] [])
          `shouldReturn` Right "--unlock-coins goes with a tag alone, and is about the coins at every address that has the tag: hw tag savings --unlock-coins. To unlock one coin, use unlockcoin."
        (contactOf <$> hwJson home ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])

    -- A program reads these two texts
    it "answer with this text for a contact tagged whose address a wallet holds, with --json" $
      withHome $ \home -> do
        holdingContact home
        datedAsFixtures home
        jsonText home ["tag", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "family"]
          `shouldReturn` (ExitSuccess, taggedContactText)

    it "answer with this text for a contact untagged whose address a wallet holds, with --json" $
      withHome $ \home -> do
        holdingContact home
        datedAsFixtures home
        jsonText home ["untag", "--contact", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "friends"]
          `shouldReturn` (ExitSuccess, untaggedContactText)

-- | An address as the contact Tester, tagged friends, on btctest and on
-- btctest4
onTwoTestNetworks :: FilePath -> String -> IO ()
onTwoTestNetworks home address = do
  _ <- answer home ["newcontact", address, "Tester", "--tag", "friends", "--network", "btctest"] []
  void $ answer home ["newcontact", address, "Tester", "--tag", "friends", "--network", "btctest4"] []

-- | The contact at 1KEn7jEX…, tagged friends, once tag --contact gave it
-- the tag family too
taggedContactText :: Text
taggedContactText =
  [r|{
  "contact": {
    "address": "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
    "created": "2023-11-14T22:13:20Z",
    "label": "Savings",
    "tags": [
      {
        "color": null,
        "name": "family"
      },
      {
        "color": null,
        "name": "friends"
      }
    ]
  },
  "network": "btc",
  "type": "contact"
}
|]

-- | The contact at 1KEn7jEX…, tagged friends, once untag --contact took
-- that tag off it
untaggedContactText :: Text
untaggedContactText =
  [r|{
  "contact": {
    "address": "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
    "created": "2023-11-14T22:13:20Z",
    "label": "Savings",
    "tags": []
  },
  "network": "btc",
  "type": "contact"
}
|]

transactionSpec :: Spec
transactionSpec =
  describe "A transaction at an address of the address book" $ do
    -- The payment of the paid chain was paid from the address of the
    -- landlord
    it "names the contact a payment received was paid from, in the answer of txs" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (txContactsOf <$> hwJson home ["txs"] [])
          `shouldReturn` Right [[("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord")]]

    it "names no contact for the address of a stranger" $
      withChain paidChain $ \home _ -> do
        synced home
        (txContactsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [[]]

    it "names the contact as it is now: one added after the sync, or deleted since" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["label", landlord, "Mr Smith"] []
        (txContactsOf <$> hwJson home ["txs"] [])
          `shouldReturn` Right [[("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Mr Smith")]]
        _ <- answer home ["deletecontact", landlord, "--yes"] []
        (txContactsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [[]]

    -- The payment prepared pays 20000 to the address of the landlord
    it "names the contact a payment pays in the answer of preparetx, before it is signed" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        (txContactsOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] [])
          `shouldReturn` Right [[("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord")]]

    it "follows the address a pending payment pays with the label of its contact, in pendingtxs" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        shown <- Text.lines . runOut <$> hw home ["pendingtxs"] []
        drop 1 (take 2 shown) `shouldBe` ["  portfolio0 btc, to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU \"Landlord\""]

    -- The payment of the paid chain was paid from the address of the
    -- landlord, at the first receiving address of the wallet. The
    -- listing has no option of tags: the contact is named all the same,
    -- without its tag.
    it "names the contact a payment received was paid from on the screen of txs, on a line of its own" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        listed <- Text.lines . runOut <$> hw home ["txs", "--network", "btc"] []
        dropWhile (not . Text.isPrefixOf "  ") listed
          `shouldBe` [ "  balance 0.00050000 btc, at bip44/0/0",
                       "  from 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU \"Landlord\""
                     ]

    -- The payment pays 10000 to the landlord and 20000 to a stranger, at
    -- 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ
    it "names the contact a pending payment pays before a stranger that it pays more, in pendingtxs" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0001", fixedTo (otherAddr 1) "0.0002", "--fee-rate", "10"] []
        shown <- Text.lines . runOut <$> hw home ["pendingtxs"] []
        drop 1 (take 2 shown) `shouldBe` ["  portfolio0 btc, to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU \"Landlord\" and 1 more"]

    -- The payment pays 20000 to Alice, 10000 to the landlord, and 5000
    -- to a stranger, at 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ. The count is
    -- of the stranger alone, after the last contact.
    it "names each contact a pending payment pays, the one it pays the most first, then counts the addresses it does not name, in pendingtxs" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["newcontact", alice, "Alice"] []
        _ <- answer home ["preparetx", alice <> ":0.0002", fixedTo (otherAddr 0) "0.0001", fixedTo (otherAddr 1) "0.00005", "--fee-rate", "10"] []
        shown <- Text.lines . runOut <$> hw home ["pendingtxs"] []
        drop 1 (take 3 shown)
          `shouldBe` [ "  portfolio0 btc, to bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4 \"Alice\"",
                       "  to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU \"Landlord\" and 1 more"
                     ]

    it "puts the label of the contact below its address in the verbose view of txs" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        shown <- Text.lines . runOut <$> hw home ["txs", "--network", "btc", "--verbose"] []
        take 2 (dropWhile (not . Text.isPrefixOf "  From") shown)
          `shouldBe` [ "  From     : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
                       "             \"Landlord\"  [rent]"
                     ]

    -- The payment of the paid chain was paid from the address of the
    -- landlord, who has the tag rent. Alice has the tag friends, and
    -- paid nothing.
    it "is kept by txs --address-tag when its contact has the tag" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["newcontact", alice, "Alice", "--tag", "friends"] []
        (txContactsOf <$> hwJson home ["txs", "--address-tag", "rent"] [])
          `shouldReturn` Right [[("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord")]]
        (txContactsOf <$> hwJson home ["txs", "--address-tag", "friends"] []) `shouldReturn` Right []

    -- The contact is added and tagged after the sync that brought the
    -- payment
    it "is kept by txs --address-tag for a contact tagged after the transaction was synced" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["tag", landlord, "rent"] []
        (fmap length . txContactsOf <$> hwJson home ["txs", "--address-tag", "rent"] []) `shouldReturn` Right 1
        _ <- answer home ["untag", landlord, "rent"] []
        (fmap length . txContactsOf <$> hwJson home ["txs", "--address-tag", "rent"] []) `shouldReturn` Right 0

    -- The pending payment pays 20000 to the address of the landlord
    it "is kept by pendingtxs --address-tag when the contact it pays has the tag" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["newcontact", alice, "Alice", "--tag", "friends"] []
        (txContactsOf <$> hwJson home ["pendingtxs", "--address-tag", "rent"] [])
          `shouldReturn` Right [[("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord")]]
        (txContactsOf <$> hwJson home ["pendingtxs", "--address-tag", "friends"] []) `shouldReturn` Right []

    -- The payment received names the address it was paid at. The contact
    -- that paid it follows on a line of its own, with the tag that put
    -- the payment there.
    it "names the contact and the tag asked for on the screen of txs --address-tag" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent", "--tag", "kyc"] []
        listed <- Text.lines . runOut <$> hw home ["txs", "--network", "btc", "--address-tag", "rent"] []
        (take 4 listed, drop 5 listed)
          `shouldBe` ( ["Transactions at addresses tagged rent", "", "portfolio0  btc", ""],
                       [ "  balance 0.00050000 btc, at bip44/0/0",
                         "  from 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU \"Landlord\" [rent]"
                       ]
                     )

    -- The payment and the contact it pays both have the tag rent. The
    -- first line is about the payment, so the tag there is its own. The
    -- tag beside the address is that of the contact. The payment takes
    -- 20000 and a fee of 2260 from the portfolio: 22260. Its time is in
    -- the zone of the computer, so the test reads what follows it.
    it "shows the tag of a payment on its first line and the same tag of the contact it pays beside the contact, in pendingtxs --address-tag" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--label", "rent of November", "--tag", "rent"] []
        listed <- Text.lines . runOut <$> hw home ["pendingtxs", "--address-tag", "rent"] []
        (Text.takeEnd 51 <$> take 1 (drop 2 listed), drop 3 listed)
          `shouldBe` ( ["     -0.00022260 btc  not signed, 10 sat/vB  [rent]"],
                       ["  portfolio0 btc, to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU \"rent of November\" [rent]"]
                     )

    -- ESC[4m underlines, and ESC[0m ends it
    it "underlines the address of a contact on a terminal" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        run <- hwOnScreen [] home ["pendingtxs", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "to \ESC[0;4m1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\ESC[0m"

    it "does not underline the address of a stranger" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        run <- hwOnScreen [] home ["pendingtxs", "--no-pager"]
        runOut run `shouldSatisfy` (not . Text.isInfixOf "\ESC[0;4m")

-- | A user who keeps an address book types the name first: a payment
-- takes an address, and the refusal says what the word is
labelRecipientSpec :: Spec
labelRecipientSpec =
  describe "The label of a contact given as a recipient" $ do
    let refusal = "Landlord is the label of a contact, and a payment takes an address: hw contacts lists it"
        -- A wallet with a coin of 50000, and the contact Landlord at
        -- 1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ
        withLandlord test = withChain paidChain $ \home _ -> do
          synced home
          _ <- answer home ["newcontact", textOf (otherAddr 1), "Landlord"] []
          test home

    it "is refused by send, which says that it is the label of a contact and where the address is listed" $
      withLandlord $ \home ->
        (errorOf <$> hwJson home ["send", "Landlord:0.0002", "--fee-rate", "10"] []) `shouldReturn` Right refusal

    it "is refused the same way by preparetx" $
      withLandlord $ \home ->
        (errorOf <$> hwJson home ["preparetx", "Landlord:0.0002", "--fee-rate", "10"] []) `shouldReturn` Right refusal

    it "is refused the same way by sendall, which takes it without an amount" $
      withLandlord $ \home ->
        (errorOf <$> hwJson home ["sendall", "Landlord", "--fee-rate", "10"] []) `shouldReturn` Right refusal

    it "is refused the same way by preparesendall" $
      withLandlord $ \home ->
        (errorOf <$> hwJson home ["preparesendall", "Landlord", "--fee-rate", "10"] []) `shouldReturn` Right refusal

    it "is refused the same way as the --sweep-to of preparesweep, before the keys are typed" $
      withLandlord $ \home -> do
        run <- hw home ["preparesweep", "--key-file", "-", "--sweep-to", "Landlord", "--network", "btc", "--output", home </> "sweep.json", "--fee-rate", "10"] []
        run `shouldSatisfy` printedSentence ("Error: " <> refusal)
        runErr run `shouldNotSatisfy` Text.isInfixOf "Private keys"

    it "is refused the same way as the --sweep-to of a preparesweep without a --network" $
      withLandlord $ \home ->
        (errorOf <$> hwJson home ["preparesweep", "--key-file", "-", "--sweep-to", "Landlord", "--fee-rate", "10"] []) `shouldReturn` Right refusal

    it "is refused the same way as the --sweep-to of sweep" $
      withLandlord $ \home ->
        (errorOf <$> hwJson home ["sweep", "--key-file", "-", "--sweep-to", "Landlord", "--network", "btc", "--fee-rate", "10"] []) `shouldReturn` Right refusal

    it "is named whole when it has several words" $
      withLandlord $ \home -> do
        _ <- answer home ["newcontact", textOf (otherAddr 2), "Landlord both"] []
        (errorOf <$> hwJson home ["send", "Landlord both:0.0002", "--fee-rate", "10"] [])
          `shouldReturn` Right "Landlord both is the label of a contact, and a payment takes an address: hw contacts lists it"

    it "is on the screen as an error, on its two lines" $
      withLandlord $ \home -> do
        run <- hw home ["send", "Landlord:0.0002", "--fee-rate", "10"] []
        (runExit run, Text.lines (runOut run))
          `shouldBe` ( ExitFailure 1,
                       [ "Error: Landlord is the label of a contact, and a payment takes an address: hw",
                         "contacts lists it"
                       ]
                     )

    it "leaves the refusal of a word that is the label of no contact as it was" $
      withLandlord $ \home ->
        (errorOf <$> hwJson home ["send", "Nobody:0.0002", "--fee-rate", "10"] []) `shouldReturn` Right "The address Nobody is not valid on btc"

completionSpec :: Spec
completionSpec =
  describe "The Tab key" $ do
    -- The colon is escaped, as bash takes every value hw offers
    it "completes the address of a contact for a recipient of send, up to the colon before its amount" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["send", "1J"] `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\\:"]

    it "writes the address of the one contact whose label starts with the word typed" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["send", "ali"] `shouldReturn` ["bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4\\:"]

    -- bash inserts the address after the quote, and closes the quote
    -- itself: the colon needs no backslash there
    it "writes the address of a contact for a label typed after a double quote, with no backslash" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["send", "\"ali"] `shouldReturn` ["bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4:"]

    it "writes the address of a contact for a label of two words typed after a quote" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Coffee shop"] []
        bashCompletion home ["sendall", "\"Coffee sh"] `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"]
        bashCompletion home ["sendall", "'coffee sh"] `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"]

    -- No word is typed yet, so the options of sendall are offered too,
    -- and left out here
    it "offers every contact after a quote alone" $
      withHome $ \home -> do
        threeContacts home
        offered <- bashCompletion home ["sendall", "\""]
        sort [word | word <- offered, not ("-" `Text.isPrefixOf` word)]
          `shouldBe` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ", "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"]

    it "does the same for a recipient of preparetx" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["preparetx", "LAND"] `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\\:"]

    -- A recipient of sendall takes what remains, without an amount
    it "completes the address alone for a recipient of sendall and of preparesendall" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["sendall", "zo"] `shouldReturn` ["1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ"]
        bashCompletion home ["preparesendall", "1P"] `shouldReturn` ["1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ"]

    -- Two contacts are labelled Alice
    it "offers nothing for a name that several contacts start with" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", alice, "Alice"] []
        _ <- answer home ["newcontact", landlord, "Alice, at home"] []
        bashCompletion home ["send", "ali"] `shouldReturn` []

    -- Bob's address and the label "3M supplies" both start with 3M. The
    -- user may mean either, and bash would write Bob's address in place of
    -- the name of the other contact.
    it "offers nothing for a word that starts the address of one contact and the label of another" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", "3MX67qqbNGwFyX2jXhzuCvUCAr9HEf1WBm", "Bob"] []
        _ <- answer home ["newcontact", landlord, "3M supplies"] []
        bashCompletion home ["send", "3M"] `shouldReturn` []

    -- With more letters, no address starts with the word any more: the
    -- label alone names the contact, whose address Tab writes.
    it "writes the address of the contact named by the label, once the word no longer starts any address" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", "3MX67qqbNGwFyX2jXhzuCvUCAr9HEf1WBm", "Bob"] []
        _ <- answer home ["newcontact", landlord, "3M supplies"] []
        bashCompletion home ["send", "3M\\ su"] `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\\:"]

    -- The label of Alice, bc1q savings, starts with what her address
    -- starts with: the word names her only, and her address is offered.
    it "offers the address of a contact when the word starts its address and its own label" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", alice, "bc1q savings"] []
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        bashCompletion home ["send", "bc1q"] `shouldReturn` ["bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4\\:"]

    -- Both addresses start with 1
    it "offers every contact whose address starts with the word typed" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["send", "1"] `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\\:", "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ\\:"]

    it "offers nothing once the amount of a recipient is started" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["send", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\\:0.0"] `shouldReturn` []

    it "keeps to the contacts of the network of --network" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", cashAddr, "Bob"] []
        bashCompletion home ["sendall", "--network", "bch", "bo"] `shouldReturn` ["qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"]
        bashCompletion home ["sendall", "--network", "btc", "bo"] `shouldReturn` []

    it "completes the contact to delete after deletecontact" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["deletecontact", "bc1"] `shouldReturn` ["bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"]

    it "completes the address of a contact for label, tag, untag and show" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["label", "bc1"] `shouldReturn` ["bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"]
        bashCompletion home ["tag", "bc1"] `shouldReturn` ["bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"]
        bashCompletion home ["untag", "bc1"] `shouldReturn` ["bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"]
        bashCompletion home ["show", "bc1"] `shouldReturn` ["bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"]

    -- The wallet gave out 1KEn7jEX…, and two contacts start with 1. The
    -- words portfolio and wallet name no contact.
    it "completes the contacts alone for label after --contact" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        threeContacts home
        (sort <$> bashCompletion home ["label", "--contact", "1"])
          `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ"]
        bashCompletion home ["label", "--contact", "por"] `shouldReturn` []

    -- The wallet gave out 1KEn7jEX…, and two contacts start with 1. The
    -- database has the tag friends, which tag offers without --contact.
    it "completes the contacts alone for the first word of tag and untag after --contact" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        threeContacts home
        (sort <$> bashCompletion home ["tag", "--contact", "1"])
          `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ"]
        (sort <$> bashCompletion home ["untag", "--contact", "1"])
          `shouldReturn` ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ"]
        bashCompletion home ["tag", "--contact", "fri"] `shouldReturn` []

    it "completes the tags after the contact of tag --contact and untag --contact" $
      withHome $ \home -> do
        threeContacts home
        bashCompletion home ["tag", "--contact", landlord, "fri"] `shouldReturn` ["friends"]
        bashCompletion home ["untag", "--contact", alice, "fri"] `shouldReturn` ["friends"]

    it "completes the option --contact of label, tag and untag" $
      withHome $ \home -> do
        bashCompletion home ["label", "--con"] `shouldReturn` ["--contact"]
        bashCompletion home ["tag", "--con"] `shouldReturn` ["--contact"]
        bashCompletion home ["untag", "--con"] `shouldReturn` ["--contact"]

walletFileSpec :: Spec
walletFileSpec =
  describe "The address book in the file of a wallet" $ do
    it "is written by exportwallet and put back by importwallet, with the labels, the tags and their colours" $
      withHome $ \home -> withHome $ \fresh -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["tag", "rent", "--color", "yellow"] []
        _ <- answer home ["newcontact", cashAddr] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        imported <- answer fresh ["importwallet", home </> "wallet.jsonl"] []
        case imported of
          ResponseImport report _ -> reportContacts report `shouldBe` 2
          other -> expectationFailure (show other)
        (contactOf <$> hwJson fresh ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])
        (contactOf <$> hwJson fresh ["show", cashAddr] [])
          `shouldReturn` Right ("bch", "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "", [])
        listed <- hwJson fresh ["tags"] []
        case listed of
          ResponseTags [use] -> (tagText (shownTag use.tagUseTag), colorName <$> shownTagColor use.tagUseTag, use.tagUseContacts) `shouldBe` ("rent", Just "yellow", 1)
          other -> expectationFailure (show other)

    -- Neither home has a wallet: the address book is all that moves
    it "is written by exportwallet in a home without a wallet, and put back by importwallet in another one" $
      withHome $ \home -> withHome $ \fresh -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["exportwallet", home </> "book.jsonl"] []
        _ <- answer fresh ["importwallet", home </> "book.jsonl"] []
        (contactOf <$> hwJson fresh ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Landlord", ["rent"])

    -- The home has no wallet. hw copied the address book after
    -- newcontact, and made no copy after the deletion, of an address book
    -- with nothing in it.
    it "comes back from the copy hw made before the deletion, in a home without a wallet" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["deletecontact", landlord, "--yes"] []
        let backups = home </> ".hw" </> "auto-backups"
        copies <- listDirectory backups
        case copies of
          [copy] -> void (answer home ["importwallet", backups </> copy] [])
          other -> expectationFailure ("Not one copy: " <> show other)
        (listedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right [("btc", ["Landlord"])]

    -- One line of the file: an addr record without an origin, marked as
    -- a contact, which ends with the date the contact was added, the
    -- time of this run
    it "is written as addr records that name their network, say they are contacts and give the date they were added" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        written <- Text.lines . decodeUtf8 <$> BS.readFile (home </> "wallet.jsonl")
        map (fst . Text.breakOn "\"added\":\"") (filter (Text.isInfixOf "\"contact\"") written)
          `shouldBe` ["{\"type\":\"addr\",\"ref\":\"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU\",\"label\":\"Landlord\",\"network\":\"btc\",\"contact\":true,"]

    -- The second computer imports the file later, and shows the contact
    -- as added when the first computer added it
    it "keeps the date it was added on the computer that imports the file" $
      withHome $ \home -> withHome $ \fresh -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        added <- either fail return . addedOf =<< hwJson home ["contacts"] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        _ <- answer fresh ["importwallet", home </> "wallet.jsonl"] []
        (addedOf <$> hwJson fresh ["contacts"] []) `shouldReturn` Right added

    -- The copy of the labels hw made before the deletion has the date
    it "comes back with the date it was added, when a deleted contact is imported from the file written before" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        added <- either fail return . addedOf =<< hwJson home ["contacts"] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        _ <- answer home ["deletecontact", landlord, "--yes"] []
        _ <- answer home ["importwallet", home </> "wallet.jsonl"] []
        (addedOf <$> hwJson home ["contacts"] []) `shouldReturn` Right added

    -- A file narrowed to one portfolio is made to show less
    it "is left out of a file of one portfolio" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl", "--portfolio", "0"] []
        written <- Text.lines . decodeUtf8 <$> BS.readFile (home </> "wallet.jsonl")
        filter (Text.isInfixOf "\"contact\"") written `shouldBe` []

    -- The contact here is labelled Mr Smith, and Landlord in the file
    it "leaves a contact the address book has its label, and adds the tags of the file" $
      withHome $ \home -> withHome $ \other -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        _ <- answer other ["newcontact", landlord, "Mr Smith", "--tag", "kyc"] []
        _ <- answer other ["importwallet", home </> "wallet.jsonl"] []
        (contactOf <$> hwJson other ["show", landlord] [])
          `shouldReturn` Right ("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "Mr Smith", ["kyc", "rent"])

    it "names in the answer of importwallet the label of the file a contact did not take, and the label it keeps" $
      withHome $ \home -> withHome $ \other -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        _ <- answer other ["newcontact", landlord, "Mr Smith"] []
        run <- hw other ["importwallet", home </> "wallet.jsonl"] []
        run `shouldSatisfy` printed "Kept in place of the file\n  Address book\n    btc  1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  \"Landlord\"  left aside: it keeps \"Mr Smith\"\n"

    -- hw writes a contact of Bitcoin Cash in the CashAddr form. The last
    -- line was added by hand, with the address in its legacy form.
    it "is not given a contact of Bitcoin Cash that the file has in the legacy form, which newcontact refuses" $
      withHome $ \home -> withHome $ \fresh -> do
        newTestPortfolio home
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        BS.appendFile (home </> "wallet.jsonl") "{\"type\":\"addr\",\"ref\":\"1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu\",\"label\":\"Bob\",\"network\":\"bch\",\"contact\":true}\n"
        imported <- answer fresh ["importwallet", home </> "wallet.jsonl"] []
        case imported of
          ResponseImport report _ -> (reportContacts report, reportNotKept report) `shouldBe` (0, 1)
          other -> expectationFailure (show other)
        (listedOf <$> hwJson fresh ["contacts"] []) `shouldReturn` Right []

    it "is named on the screen of importwallet, after the labels" $
      withHome $ \home -> withHome $ \fresh -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord"] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        shown <- Text.lines . runOut <$> hw fresh ["importwallet", home </> "wallet.jsonl"] []
        filter (Text.isPrefixOf "Address book") shown `shouldBe` ["Address book: 1 contact"]

    it "is shown by show before the file is imported, under a heading of its own" $
      withHome $ \home -> withHome $ \fresh -> do
        newTestPortfolio home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- answer home ["exportwallet", home </> "wallet.jsonl"] []
        shown <- Text.lines . runOut <$> hw fresh ["show", home </> "wallet.jsonl"] []
        take 2 (dropWhile (/= "Address book") shown)
          `shouldBe` [ "Address book",
                       "  btc  1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  \"Landlord\"  [rent]"
                     ]

sheetSpec :: Spec
sheetSpec =
  describe "The address book in a spreadsheet" $ do
    let -- The lines of a CSV file, without the mark it starts with
        linesOf file = filter (not . Text.null) . Text.splitOn "\r\n" . Text.drop 1 . decodeUtf8 <$> BS.readFile file
        -- A line without its last three fields: when the contact was
        -- added, which is the time of the test
        withoutCreated = Text.intercalate "," . reverse . drop 3 . reverse . Text.splitOn ","
        -- The fields of each row of a CSV file under the headings given.
        -- No field of the files of these tests holds a comma.
        fieldsUnder headings file = do
          rows <- map (Text.splitOn ",") <$> linesOf file
          let columns = zip (concat (take 1 rows)) [0 :: Int ..]
          return [[maybe "" (row !!) (lookup heading columns) | heading <- headings] | row <- drop 1 rows]

    it "is written by contacts --csv, a row for each contact, with its address in one piece and in fours" $
      withHome $ \home -> do
        _ <- answer home ["newcontact", alice, "Alice", "--tag", "friends", "--tag", "kyc"] []
        let file = home </> "contacts.csv"
        run <- hw home ["contacts", "--csv", file] []
        runOut run `shouldBe` "Written to " <> Text.pack file <> "\n"
        rows <- linesOf file
        (take 1 rows, withoutCreated <$> drop 1 rows)
          `shouldBe` ( ["Network,Address,Address in fours,Contact label,Contact tags,Created (UTC),Created (local),Created (offset)"],
                       ["btc,bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4,bc1q w508 d6qe jxtd g4y5 r3za rvar y0c5 xw7k v8f3 t4,Alice,friends kyc"]
                     )

    -- The payment of the paid chain was paid from the address of the
    -- landlord, at the first receiving address of the wallet
    it "names the contact a payment received came from in the row of the payment, in the file of txs --csv" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        let file = home </> "txs.csv"
        _ <- answer home ["txs", "--csv", file] []
        fieldsUnder ["From address", "From label", "From contact label", "From contact tags", "To contact label"] file
          `shouldReturn` [["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "", "Landlord", "rent", ""]]

    -- The payment signed pays 20000 to the address of the landlord
    it "names the contact a pending payment pays in the row of the payment, in the file of pendingtxs --csv" $
      withChain paidChain $ \home _ -> do
        _ <- answer home ["newcontact", landlord, "Landlord", "--tag", "rent"] []
        _ <- paymentSigned home
        let file = home </> "pending.csv"
        _ <- answer home ["pendingtxs", "--csv", file] []
        fieldsUnder ["To address", "To label", "To contact label", "To contact tags", "To value (sats)"] file
          `shouldReturn` [["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU", "", "Landlord", "rent", "20000"]]

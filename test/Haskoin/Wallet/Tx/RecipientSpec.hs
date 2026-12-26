{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The recipients as the user types them, ADDRESS:AMOUNT for preparetx,
-- and also an address alone for preparesendall and the --sweep-to addresses
-- of preparesweep; and what each recipient gets of the coins
module Haskoin.Wallet.Tx.RecipientSpec (spec) where

import Haskoin
import Haskoin.Wallet.Amounts (AmountUnit (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.Recipient
import Numeric.Natural (Natural)
import Test.Hspec

spec :: Spec
spec = do
  recipientSpec
  paymentSpec
  legacyFormSpec
  addressSpec
  labelSpec
  repeatSpec
  shareSpec

-- The address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is otherAddr 0. The Bitcoin
-- Cash address is the example of the CashAddr specification, whose legacy
-- form is 1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu.

recipientSpec :: Spec
recipientSpec =
  describe "A recipient as typed" $ do
    it "is an address alone, which shares what remains" $
      readRecipient btc UnitBitcoin "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" `shouldBe` Right (otherAddr 0, Remainder)

    it "is an address and the amount it gets after a colon, in the unit given" $
      readRecipient btc UnitBitcoin "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0003" `shouldBe` Right (otherAddr 0, Fixed 30000)

    it "takes the unit typed after the amount" $
      readRecipient btc UnitBitcoin "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:30000sat" `shouldBe` Right (otherAddr 0, Fixed 30000)

    it "is a Bitcoin Cash address with its prefix and its colon" $
      readRecipient bch UnitBitcoinCash "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"
        `shouldBe` Right (keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"), Remainder)

    it "is a Bitcoin Cash address with its prefix, and its amount after the last colon" $
      readRecipient bch UnitBitcoinCash "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a:0.001"
        `shouldBe` Right (keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"), Fixed 100000)

    it "is refused when it is not an address" $
      readRecipient btc UnitBitcoin "nonsense" `shouldBe` Left "The address nonsense is not valid on btc"

    it "is refused when what comes before its colon is not an address" $
      readRecipient btc UnitBitcoin "nonsense:0.001" `shouldBe` Left "The address nonsense is not valid on btc"

    -- The last letter is wrong. The refusal named the prefix alone, "The
    -- address bitcoincash is not valid on bch".
    it "is refused whole when it is a Bitcoin Cash address with its prefix and a typo" $
      readRecipient bch UnitBitcoinCash "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6b"
        `shouldBe` Left "The address bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6b is not valid on bch"

    -- The key of the Bitcoin wiki's "Wallet import format" page
    it "is refused when it is a private key, which the error does not print" $ do
      readRecipient btc UnitBitcoin "KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617" `shouldBe` Left "This is a private key, not an address"
      readRecipient btc UnitBitcoin "KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617:0.001" `shouldBe` Left "This is a private key, not an address"

    it "takes bch after its amount on Bitcoin Cash" $
      readRecipient bch UnitSatoshi "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a:0.001bch"
        `shouldBe` Right (keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"), Fixed 100000)

    -- A legacy address reads on both chains, so the address does not
    -- tell that the user means the other coin: the unit does
    it "is refused an amount in bch at a legacy address on Bitcoin" $
      readRecipient btc UnitBitcoin "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.5bch"
        `shouldBe` Left "The amount 0.5bch is in bch, the unit of Bitcoin Cash, and the network is btc: give it in btc, bit or sat"

    it "is refused an amount in btc on Bitcoin Cash" $
      readRecipient bch UnitBitcoinCash "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a:0.5btc"
        `shouldBe` Left "The amount 0.5btc is in btc, the unit of Bitcoin, and the network is bch: give it in bch, bit or sat"

    it "is refused an amount that is not a number" $
      readRecipient btc UnitBitcoin "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:1,5"
        `shouldBe` Left "The amount 1,5 is not a number: write digits, with a point before the decimals"

-- A legacy address is valid on Bitcoin and on Bitcoin Cash, so it does not
-- say which chain the payee uses. On Bitcoin Cash, a recipient must be in
-- the CashAddr form. The refusal gives that form, to copy.
--
-- The addresses are examples of the CashAddr specification, each with its
-- legacy form: 1BpEi6… is bitcoincash:qpm2…, 1KXrWX… is bitcoincash:qr95…,
-- and the script address 3CWFdd… is bitcoincash:ppm2…. The address of
-- bchreg and its legacy form are a line of the usability review (PAY-04).
legacyFormSpec :: Spec
legacyFormSpec =
  describe "A recipient typed in the legacy form on Bitcoin Cash" $ do
    it "is refused, with the network of Bitcoin it is valid on and its CashAddr form" $
      readRecipient bch UnitBitcoinCash "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"
        `shouldBe` Left "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu is a legacy address, which is valid on btc too. To pay it on btc, give --network btc. To pay it on bch, give its CashAddr form: bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"

    it "is refused the same way when it has an amount" $
      readPayment bch UnitBitcoinCash "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu:0.001"
        `shouldBe` Left "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu is a legacy address, which is valid on btc too. To pay it on btc, give --network btc. To pay it on bch, give its CashAddr form: bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"

    it "is refused when it is the address of a script, which starts with 3" $
      readRecipient bch UnitBitcoinCash "3CWFddi6m4ndiGyKqzYvsFYagqDLPVMTzC"
        `shouldBe` Left "3CWFddi6m4ndiGyKqzYvsFYagqDLPVMTzC is a legacy address, which is valid on btc too. To pay it on btc, give --network btc. To pay it on bch, give its CashAddr form: bitcoincash:ppm2qsznhks23z7629mms6s4cwef74vcwvn0h829pq"

    -- An address of a script with a 32-byte hash exists on Bitcoin Cash
    -- alone. Its legacy form is the one Bitcoin Cash Node 29.2.0 writes
    -- with -usecashaddr=0. Its CashAddr form was derived apart from hw with
    -- btc.py of the message-signing vectors.
    it "is refused when it is the address of a 32-byte script hash, with no network of Bitcoin it is valid on" $
      readRecipient bch UnitBitcoinCash "AuTpKqgd4jFk1bvGSPahaJT9xdug41sAds2jJeBxWdfoeGMM7a"
        `shouldBe` Left "AuTpKqgd4jFk1bvGSPahaJT9xdug41sAds2jJeBxWdfoeGMM7a is a legacy address. To pay it on bch, give its CashAddr form: bitcoincash:pvvxx9puznz3v6qyh5vjqv6kmgfkexzk0rx56faphrrr99syjqexyrusee847"

    -- The test networks of Bitcoin share the legacy form of their addresses
    it "is refused on a test network, with the test networks of Bitcoin it is valid on" $
      readRecipient bchRegTest UnitBitcoinCash "mvwQoNGmBEtqv8VCBMMmzuGfpTAuiYw3Ee"
        `shouldBe` Left "mvwQoNGmBEtqv8VCBMMmzuGfpTAuiYw3Ee is a legacy address, which is valid on btctest, btctest4 and btcreg too. To pay it on one of them, give its --network. To pay it on bchreg, give its CashAddr form: bchreg:qz5jnlk4p0f3pyzhfkt4vt2tvlvkc52ygcrcm7nlxq"

    -- One refusal converts every recipient: the second one is in the
    -- CashAddr form already, and is not listed
    it "is refused with every other one, each on a line with its CashAddr form" $
      readPayments
        bch
        UnitBitcoinCash
        [ "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu:0.001",
          "bitcoincash:qr95sy3j9xwd2ap32xkykttr4cvcu7as4y0qverfuy:0.002",
          "3CWFddi6m4ndiGyKqzYvsFYagqDLPVMTzC:0.003"
        ]
        `shouldBe` Left
          "These are legacy addresses, which are valid on btc too. To pay them on btc, give --network btc. To pay them on bch, give their CashAddr forms:\n\
          \  1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu is bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a\n\
          \  3CWFddi6m4ndiGyKqzYvsFYagqDLPVMTzC is bitcoincash:ppm2qsznhks23z7629mms6s4cwef74vcwvn0h829pq"

    it "is a recipient on Bitcoin, where it is the form of an address" $
      readRecipient btc UnitBitcoin "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"
        `shouldBe` Right (keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"), Remainder)

    it "does not stop the recipients that are all in the CashAddr form" $
      readPayments bch UnitBitcoinCash ["bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a:0.001", "qr95sy3j9xwd2ap32xkykttr4cvcu7as4y0qverfuy:0.002"]
        `shouldBe` Right [(keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"), 100000), (keyHashOn (testAddress "1KXrWXciRDZUpQwQmuM1DbwsKDLYAYsVLR"), 200000)]

paymentSpec :: Spec
paymentSpec =
  describe "A recipient of a payment as typed" $ do
    it "is an address and the amount it gets after a colon" $
      readPayment btc UnitBitcoin "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0003" `shouldBe` Right (otherAddr 0, 30000)

    it "takes the unit typed after the amount, or the one given" $ do
      readPayment btc UnitBitcoin "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:30000sat" `shouldBe` Right (otherAddr 0, 30000)
      readPayment btc UnitSatoshi "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:30000" `shouldBe` Right (otherAddr 0, 30000)

    it "is a Bitcoin Cash address with its prefix, and its amount" $
      readPayment bch UnitBitcoinCash "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a:0.001"
        `shouldBe` Right (keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu"), 100000)

    -- As the recipients were typed before, the amount in a word of its own
    it "is refused without an amount, with how to write one" $
      readPayment btc UnitBitcoin "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"
        `shouldBe` Left "The recipient 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU has no amount: write it ADDRESS:AMOUNT, as in 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.001"

    it "is refused a Bitcoin Cash address with its prefix but no amount" $
      readPayment bch UnitBitcoinCash "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"
        `shouldBe` Left "The recipient bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a has no amount: write it ADDRESS:AMOUNT, as in bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a:0.001"

-- preparesweep looks for the portfolio it pays before it knows the network
-- to read the amounts on
addressSpec :: Spec
addressSpec =
  describe "The address of a recipient as typed" $ do
    it "is the address alone" $
      recipientAddress "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU" `shouldBe` Just (otherAddr 0)

    it "is the address before the amount" $
      recipientAddress "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.0003" `shouldBe` Just (otherAddr 0)

    it "is the address before an amount that does not read" $
      recipientAddress "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:1,5" `shouldBe` Just (otherAddr 0)

    it "is a Bitcoin Cash address with its prefix, an amount after it or not" $ do
      recipientAddress "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a" `shouldBe` Just (keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu") :: Address 'Bch)
      recipientAddress "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a:0.001" `shouldBe` Just (keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu") :: Address 'Bch)

    -- The look for the portfolio a sweep pays must find an address of the
    -- wallet on Bitcoin Cash in its legacy form too: the sweep is then
    -- known to be on Bitcoin Cash, and refuses the form there
    it "is a Bitcoin Cash address in its legacy form, which only a recipient that is paid refuses" $
      recipientAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu:0.001" `shouldBe` Just (keyHashOn (testAddress "1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu") :: Address 'Bch)

    it "is none when the text has no address" $ do
      recipientAddress "nonsense" `shouldBe` (Nothing :: Maybe (Address 'Btc))
      recipientAddress "nonsense:0.001" `shouldBe` (Nothing :: Maybe (Address 'Btc))

-- The address book has two labels, "Landlord" and "Rent: flat"
labelSpec :: Spec
labelSpec =
  describe "A recipient typed as the label of a contact" $ do
    let labels = ["Landlord", "Rent: flat"]

    it "is found before its amount" $
      recipientByLabel labels ["Landlord:0.001"] `shouldBe` Just "Landlord"

    it "is found without an amount, as sendall takes a recipient" $
      recipientByLabel labels ["Landlord"] `shouldBe` Just "Landlord"

    it "is found whatever the case of its letters, and named as it was typed" $
      recipientByLabel labels ["LANDlord:0.001"] `shouldBe` Just "LANDlord"

    it "is found when the label has a colon of its own: the amount is after the last colon" $
      recipientByLabel labels ["Rent: flat:0.001"] `shouldBe` Just "Rent: flat"

    it "is the first one, among recipients that are addresses" $
      recipientByLabel labels ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.001", "Rent: flat:0.002", "Landlord:0.003"] `shouldBe` Just "Rent: flat"

    it "is none for a word that is the label of no contact" $
      recipientByLabel labels ["Nobody:0.001"] `shouldBe` Nothing

    it "is none for the start of a label" $
      recipientByLabel labels ["Land:0.001"] `shouldBe` Nothing

    -- A contact may have an address as its label
    it "is none for an address, which a payment takes" $
      recipientByLabel ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"] ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:0.001"] `shouldBe` Nothing

    it "is refused with what it is, and where its address is listed" $
      labelNotAddress "Landlord" `shouldBe` "Landlord is the label of a contact, and a payment takes an address: hw contacts lists it"

-- Coins of 80000 satoshis in all, with a dust limit of 546
shareSpec :: Spec
shareSpec =
  describe "What each recipient gets of the coins" $ do
    it "is everything but the fee for an address without an amount" $
      shareAmounts UnitSatoshi 80000 3400 (const 546) [(otherAddr 0, Remainder)] `shouldBe` Right [(otherAddr 0, 76600)]

    -- 80000 - 30000 - 3740 = 46260
    it "is the amount typed for a fixed one, the fee paid by the address without one" $
      shareAmounts UnitSatoshi 80000 3740 (const 546) [(otherAddr 0, Fixed 30000), (otherAddr 1, Remainder)]
        `shouldBe` Right [(otherAddr 0, 30000), (otherAddr 1, 46260)]

    -- 80000 - 3740 = 76260, 38130 each
    it "is an equal part of what remains for the addresses without an amount" $
      shareAmounts UnitSatoshi 80000 3740 (const 546) [(otherAddr 0, Remainder), (otherAddr 1, Remainder)]
        `shouldBe` Right [(otherAddr 0, 38130), (otherAddr 1, 38130)]

    -- 80001 - 20000 - 4080 = 55921, 27960 each and the satoshi left to the
    -- first
    it "gives what does not divide to the first address without an amount" $
      shareAmounts UnitSatoshi 80001 4080 (const 546) [(otherAddr 0, Fixed 20000), (otherAddr 1, Remainder), (otherAddr 2, Remainder)]
        `shouldBe` Right [(otherAddr 0, 20000), (otherAddr 1, 27961), (otherAddr 2, 27960)]

    it "is nothing, cutting no fixed amount, when the coins do not cover the fixed amounts and the fee" $
      shareAmounts UnitSatoshi 80000 3740 (const 546) [(otherAddr 0, Fixed 80000), (otherAddr 1, Remainder)]
        `shouldBe` Left "The coins, 80000 sats, do not cover the fixed amounts, 80000 sats, and the fee, 3740 sats"

    it "is nothing when the coins do not cover the fee, without fixed amounts" $
      shareAmounts UnitSatoshi 80000 80001 (const 546) [(otherAddr 0, Remainder)]
        `shouldBe` Left "The coins, 80000 sats, do not cover the fee, 80001 sats"

    -- 80000 satoshis are 0.0008 bitcoins
    it "is refused with the amounts in the unit given" $
      shareAmounts UnitBitcoin 80000 80001 (const 546) [(otherAddr 0, Remainder)]
        `shouldBe` Left "The coins, 0.00080000 btc, do not cover the fee, 0.00080001 btc"

    -- 80000 - 76000 - 3740 = 260
    it "is nothing when what remains for an address without an amount is below the dust limit" $
      shareAmounts UnitSatoshi 80000 3740 (const 546) [(otherAddr 0, Fixed 76000), (otherAddr 1, Remainder)]
        `shouldBe` Left "What remains for each address without an amount, 260 satoshis, is below the dust limit of 546"

    it "is nothing for a fixed amount below the dust limit" $
      shareAmounts UnitSatoshi 80000 3740 (const 546) [(otherAddr 0, Fixed 545), (otherAddr 1, Remainder)]
        `shouldBe` Left "A fixed amount is below the dust limit of 546 satoshis"

    -- The limit depends on the kind of the output: 546 for the first
    -- address here, 294 for the second
    it "is held to the dust limit of each recipient's own output" $ do
      let limitOf addr = if addr == otherAddr 0 then 546 else 294
      shareAmounts UnitSatoshi 80000 3740 limitOf [(otherAddr 1, Fixed 294), (otherAddr 2, Remainder)]
        `shouldBe` Right [(otherAddr 1, 294), (otherAddr 2, 75966)] -- 80000 - 294 - 3740
      shareAmounts UnitSatoshi 80000 3740 limitOf [(otherAddr 0, Fixed 545), (otherAddr 2, Remainder)]
        `shouldBe` Left "A fixed amount is below the dust limit of 546 satoshis"
      -- 80000 - 75800 - 3740 = 460 remains: below the 546 of the first
      -- address, above the 294 of the second
      shareAmounts UnitSatoshi 80000 3740 limitOf [(otherAddr 1, Fixed 75800), (otherAddr 0, Remainder)]
        `shouldBe` Left "What remains for each address without an amount, 460 satoshis, is below the dust limit of 546"
      shareAmounts UnitSatoshi 80000 3740 limitOf [(otherAddr 0, Fixed 75800), (otherAddr 1, Remainder)]
        `shouldBe` Right [(otherAddr 0, 75800), (otherAddr 1, 460)]

    it "is nothing without an address to receive what remains" $ do
      checkSharing [(otherAddr 0, Fixed 30000), (otherAddr 1, Fixed 20000)]
        `shouldBe` Left "Give at least one address without an amount, to receive what remains once the fixed amounts and the fee are paid"
      shareAmounts UnitSatoshi 80000 3740 (const 546) [(otherAddr 0, Fixed 30000)]
        `shouldBe` Left "Give at least one address without an amount, to receive what remains once the fixed amounts and the fee are paid"

-- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is externalAddr 0, the first
-- receiving address of the test portfolio

repeatSpec :: Spec
repeatSpec =
  describe "An address that a transaction would pay in several outputs" $ do
    it "is refused when the recipients name it twice, with the option that takes it" $
      checkPaidOnce False [(otherAddr 0, Fixed 30000), (otherAddr 1, Fixed 20000), (otherAddr 0, Remainder)]
        `shouldBe` Left "The address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU is given more than once. To pay it in several outputs, each a coin of its own, add --repeat-address. Otherwise, give it once."

    it "is taken twice among the recipients with --repeat-address" $
      checkPaidOnce True [(otherAddr 0, Fixed 30000), (otherAddr 1, Fixed 20000), (otherAddr 0, Remainder)]
        `shouldBe` Right ()

    it "is not looked for among recipients that all differ" $
      checkPaidOnce False [(otherAddr 0, Fixed 30000), (otherAddr 1, Fixed 30000), (otherAddr 2, Remainder)]
        `shouldBe` Right ()

    -- The example of the CashAddr specification, typed with its prefix,
    -- then without it
    it "is one address of Bitcoin Cash, whether typed with its prefix or without it" $ do
      let typed = mapM (readRecipient bch UnitBitcoinCash) ["bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a", "qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a"]
      (checkPaidOnce False =<< typed)
        `shouldBe` Left "The address bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a is given more than once. To pay it in several outputs, each a coin of its own, add --repeat-address. Otherwise, give it once."

    it "is refused when the change goes to it and the payment pays it too" $
      checkChangeApart False [(externalAddr 0, 20000 :: Natural)] (Just (externalAddr 0))
        `shouldBe` Left "The change goes to the address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj, which the payment also pays. To pay it in several outputs, each a coin of its own, add --repeat-address."

    it "takes the change and a payment with --repeat-address" $
      checkChangeApart True [(externalAddr 0, 20000 :: Natural)] (Just (externalAddr 0))
        `shouldBe` Right ()

    it "is not refused for change that goes to another address than those the payment pays" $
      checkChangeApart False [(otherAddr 0, 20000 :: Natural)] (Just (internalAddr 0))
        `shouldBe` Right ()

    it "is not refused for a payment without change" $
      checkChangeApart False [(externalAddr 0, 20000 :: Natural)] Nothing
        `shouldBe` Right ()

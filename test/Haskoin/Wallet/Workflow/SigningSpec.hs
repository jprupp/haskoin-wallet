{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A payment signed by signtx and sent by broadcast, on the same computer
-- or offline: the --input and --output files, the portfolio a file is of,
-- a transfer between two portfolios, what the signing commands refuse
-- before they ask for the mnemonic, and the question broadcast asks before
-- it sends.
module Haskoin.Wallet.Workflow.SigningSpec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.Bytewise.Json as Json
import Data.Char (isHexDigit)
import Data.IORef (modifyIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Data.Word (Word32)
import Haskoin
import Haskoin.Wallet.Cli.Response (Response (..))
import Haskoin.Wallet.Database.TxInfo
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Keys (AccountKind (..), keyAddress, legacyPath)
import Haskoin.Wallet.Network (AnyNetwork (..), On (..))
import Haskoin.Wallet.Store (PublishFailure (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Tx.SignData (TxFile (..), TxSignData (..), isSigned, noLabel)
import Haskoin.Wallet.Workflow.TestUtils
import Numeric.Natural (Natural)
import System.Directory (copyFile, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Test.Hspec
import qualified Toml

spec :: Spec
spec = do
  signingSpec
  inputFileSpec
  foreignFileSpec
  confirmationSpec
  notPublishedSpec

{- Signing -}

-- | What deletetx answers: the nosigHash and the txid of the transaction
-- deleted, as typed, and how many coins and change addresses it freed
deletedTxOf :: Response -> Either String (String, Maybe String, Natural, Natural)
deletedTxOf (ResponseDeleteTx nosigH txidM coins addrs) = Right (hex nosigH, hex <$> txidM, coins, addrs)
  where
    hex = Text.unpack . txHashToHex
deletedTxOf other = Left (show other)

-- 20000 satoshis are paid at 10 satoshis a byte: the transaction of one
-- input and two outputs is 226 bytes, so the fee is 2260, and the change
-- 50000 - 20000 - 2260 = 27740.
signingSpec :: Spec
signingSpec = do
  describe "A payment signed on the same computer" $ do
    -- signtx keeps the signed version in the wallet, which broadcast sends: it
    -- sends no transaction that is not signed
    it "is prepared, signed and sent by its nosigHash, and confirmed by a sync" $
      withChain paidChain $ \home chain -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        signed <- txOf =<< answer home ["signtx", nosig] seedOnce
        pendingState signed `shouldBe` Just (True, False)
        sent <- txOf =<< answer home ["broadcast", nosig, "--yes"] []
        pendingState sent `shouldBe` Just (True, True)
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]
        modifyIORef chain mine
        (spendableOn (AnyNetwork btc) <$> hwJson home ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 27740)]

    it "is sent by the txid signtx shows" $
      withChain paidChain $ \home chain -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        txid <- txidOf =<< txOf =<< answer home ["signtx", nosig] seedOnce
        _ <- answer home ["broadcast", txid, "--yes"] []
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]

    it "is signed by the short id of its nosigHash, as pendingtxs shows it" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        signed <- txOf =<< answer home ["signtx", shortOf nosig] seedOnce
        pendingState signed `shouldBe` Just (True, False)

    it "is sent by the short id of its txid once signed" $
      withChain paidChain $ \home chain -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        _ <- answer home ["broadcast", shortOf txid, "--yes"] []
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]

    it "is deleted by the short id of its nosigHash" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        _ <- answer home ["deletetx", shortOf nosig, "--yes"] []
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- No pending transaction has a hash that starts with 00000000
    it "is not found by a short id that matches no pending transaction, as a hash that matches none" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        (errorOf <$> hwJson home ["deletetx", "00000000"] []) `shouldReturn` Right "The wallet has no pending transaction 00000000: hw pendingtxs lists them"

    -- The payment that paid the wallet is in a block of the chain
    it "is not found by the txid of a transaction of the history, which is said to be pending no longer" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["exporttx", shortOf (txidArg payment), home </> "payment.psbt"] [])
          `shouldReturn` Right ("The transaction " <> Text.pack (shortOf (txidArg payment)) <> " is not pending: a sync has seen it on the network. hw txs shows where it stands")

    -- It held the coin of 50000 and the change address
    it "is deleted by its txid once signed, and deletetx answers with both its hashes" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        (deletedTxOf <$> hwJson home ["deletetx", txid, "--yes"] []) `shouldReturn` Right (nosig, Just txid, 1, 1)
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- As pendingtxs showed it, even when named by its nosigHash
    it "is shown by deletetx by its txid once signed" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home ["deletetx", nosig, "--yes"] []
        runOut run `shouldSatisfy` Text.isInfixOf ("Deleted  : " <> Text.pack txid)

    it "is shown by deletetx by its txid in full, then its short id" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home ["deletetx", nosig, "--yes"] []
        runOut run `shouldSatisfy` Text.isInfixOf ("Deleted  : " <> Text.pack txid <> "\n  Short id : " <> Text.pack (shortOf txid) <> "\n")

    -- The payment spends one coin and pays its change to one change address
    it "says what deletetx freed: the coins it spent, and the change addresses it paid" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["deletetx", nosig, "--yes"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\n  Freed    : 1 coin, 1 change address\n"

    -- pendingtxs shows a signed transaction by its txid, and the question
    -- names it by the short id of that hash
    it "is asked about before deletetx deletes it, with a word that it is signed and that its coins are freed" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home ["deletetx", txid] ["y"]
        Text.lines (runErr run)
          `shouldBe` [ "The pending transaction " <> Text.pack (shortOf txid) <> " will be deleted from the wallet, with its label",
                       "and its tags.",
                       "It is signed, and was not sent.",
                       "The coins it spends can be spent again, and its change address is free again.",
                       "Delete the pending transaction? [y/N] "
                     ]

    it "is asked about with a word that it is not signed, before the mnemonic signed it" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home ["deletetx", nosig] ["n"]
        take 3 (Text.lines (runErr run))
          `shouldBe` [ "The pending transaction " <> Text.pack (shortOf nosig) <> " will be deleted from the wallet, with its label",
                       "and its tags.",
                       "It is not signed."
                     ]

    -- Another transaction spends the coin of the payment, and the sync
    -- sees it
    it "is asked about with a word that it is in conflict, when another transaction spent its coin" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        _ <- hw home ["sync"] []
        run <- hw home ["deletetx", nosig] ["n"]
        take 1 (drop 2 (Text.lines (runErr run))) `shouldBe` ["It is in conflict with another transaction, and can no longer be sent."]

    -- The other transaction spent the one coin of the payment
    it "is asked about without a word that its coins can be spent again, when another transaction spent one of them" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        _ <- hw home ["sync"] []
        run <- hw home ["deletetx", nosig] ["n"]
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "It is in conflict with another transaction, and can no longer be sent. The coins it spends that no other transaction spent can be spent again, and its change address is free again."

    it "is deleted by deletetx once the user answers yes" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["deletetx", nosig] ["y"]
        runExit run `shouldBe` ExitSuccess
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- The payment is still signed and not sent
    it "stays pending when the user answers no to deletetx, and hw fails" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["deletetx", nosig] ["n"]
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printed "Nothing was deleted"
        onePendingState home `shouldReturn` Just (True, False)

    it "is deleted by deletetx without a question with --yes" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["deletetx", nosig, "--yes"] []
        (runExit run, runErr run) `shouldBe` (ExitSuccess, "")

    -- The chain pays the first address of the bip44 account of portfolio0
    -- of the backup on testnet, and the portfolio pays 20000 to another
    -- wallet there
    it "is signed from the shares of a backup, typed in place of the mnemonic" $
      withChain (chainPaying sharesTestnetAddr) $ \home _ -> do
        _ <- answer home ["newportfolio", "--existing"] sharesForNew
        _ <- answer home ["receive", "--network", "btctest"] []
        _ <- answer home ["sync"] []
        let recipient = Text.unpack (addrToText (keyHashOn (otherAddr 0) :: Address 'BtcTest))
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", recipient <> ":0.0002", "--network", "btctest", "--fee-rate", "10"] []
        signed <- txOf =<< answer home ["signtx", nosig] sharesOnce
        pendingState signed `shouldBe` Just (True, False)

    -- The one line of a file a script gives hw: no passphrase follows it
    it "is signed from the master private key of the wallet, given in place of the mnemonic and the passphrase" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        signed <- txOf =<< answer home ["signtx", nosig] [testMasterXPrv]
        pendingState signed `shouldBe` Just (True, False)

    it "is not signed from the master private key of another wallet, which signtx says does not match" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        (errorOf <$> hwJson home ["signtx", nosig] (replicate 3 otherMasterXPrv))
          `shouldReturn` Right "The master private key does not match portfolio0 of wallet0"

    -- The wallet has portfolio0 and portfolio1 of the test seed, and the
    -- payment is pending in portfolio1, which the chain pays alone. It is
    -- prepared while portfolio1 is active, and signed once portfolio0 is.
    it "is signed in the portfolio that holds it, whichever is active" $
      withChain (chainPaying account1Addr) $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        switchTo home 0 0
        signed <- answer home ["signtx", nosig] seedOnce
        placeOf signed `shouldBe` Right portfolio1Place
        pendingState <$> txOf signed `shouldReturn` Just (True, False)

  -- The signer holds the portfolio and asks for its mnemonic; the online
  -- computer holds the same portfolio, imported, and talks to the store
  describe "A payment signed offline" $ do
    it "is prepared online, signed offline, sent online, and confirmed by a sync" $
      withHome $ \signer -> withChain paidChain $ \online chain -> do
        signerAndOnline signer online
        prepared <- txOf =<< answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        pendingState prepared `shouldBe` Just (False, False)
        paidToOthers prepared `shouldBe` Map.fromList [(otherAddr 0, 20000)]
        paidToWallet prepared `shouldBe` Map.fromList [(internalAddr 0, 27740)]
        summaryFee (txInfoSummary prepared) `shouldBe` 2260
        signed <- txOf =<< answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        pendingState signed `shouldBe` Just (True, False)
        sent <- txOf =<< answer online ["broadcast", "--input", signer </> "signed.psbt", "--yes"] []
        pendingState sent `shouldBe` Just (True, True)
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]
        modifyIORef chain mine
        (spendableOn (AnyNetwork btc) <$> hwJson online ["sync"] []) `shouldReturn` Right [(mainPortfolioRef, 27740)]
        (txsOf <$> hwJson online ["pendingtxs"] []) `shouldReturn` Right []
        (txsOf <$> hwJson online ["txs"] []) `shouldReturn` Right [(TxOutgoing, -22260, Just 1), (TxIncoming, 50000, Just 4)]
        (addressesOf <$> hwJson online ["addresses", "--change"] []) `shouldReturn` Right [(internalAddrsText !! 0, "")]

    -- Prepared without a file, the transaction is written out by exporttx
    it "is exported by exporttx, signed offline, imported back by importtx, and sent by its nosigHash" $
      withHome $ \signer -> withChain paidChain $ \online chain -> do
        signerAndOnline signer online
        nosig <- nosigOf =<< txOf =<< answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        answer online ["exporttx", nosig, online </> "unsigned.psbt"] [] `shouldReturn` ResponseFile (online </> "unsigned.psbt")
        -- The file is a PSBT (BIP 174), by its first five bytes
        BS.take 5 <$> BS.readFile (online </> "unsigned.psbt") `shouldReturn` "psbt\xff"
        (txFileNetwork <$> readTxFile (online </> "unsigned.psbt")) `shouldReturn` Just btc
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        imported <- txOf =<< answer online ["importtx", signer </> "signed.psbt"] []
        pendingState imported `shouldBe` Just (True, False)
        sent <- txOf =<< answer online ["broadcast", nosig, "--yes"] []
        pendingState sent `shouldBe` Just (True, True)
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]

    -- A user who imports a file a second time, to be sure, did nothing
    -- wrong. The answer was the error "The transaction already exists".
    it "is imported a second time with no error, and a note that the wallet holds it, signed and not sent" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        _ <- answer online ["importtx", signer </> "signed.psbt"] []
        run <- hw online ["importtx", signer </> "signed.psbt"] []
        runExit run `shouldBe` ExitSuccess
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The wallet holds this transaction already, signed and not sent: nothing was changed."
        onePendingState online `shouldReturn` Just (True, False)

    it "is imported from its unsigned file with no error, and a note that the wallet holds it, not signed" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        run <- hw online ["importtx", online </> "unsigned.psbt"] []
        runExit run `shouldBe` ExitSuccess
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The wallet holds this transaction already, not signed: nothing was changed."

    -- The answer was "Can not replace a signed transaction with an
    -- unsigned one"
    it "stays signed when its unsigned file is imported after the signed one, with a note and no error" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        _ <- answer online ["importtx", signer </> "signed.psbt"] []
        run <- hw online ["importtx", online </> "unsigned.psbt"] []
        runExit run `shouldBe` ExitSuccess
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The wallet holds this transaction already, signed and not sent: nothing was changed."
        onePendingState online `shouldReturn` Just (True, False)

    -- The answer was "The transaction is already online". The store was
    -- away for the sync that follows the sending, so the transaction is
    -- still pending.
    it "is imported from its signed file once it was sent and no sync has seen it, with no error, and a note that the wallet holds it, sent" $
      withHome $ \signer -> withChainAwayAfterSending paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        _ <- answer online ["broadcast", "--input", signer </> "signed.psbt", "--yes"] []
        run <- hw online ["importtx", signer </> "signed.psbt"] []
        runExit run `shouldBe` ExitSuccess
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The wallet holds this transaction already, sent: nothing was changed."

    it "is imported for the first time without that note" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        run <- hw online ["importtx", signer </> "signed.psbt"] []
        runErr run `shouldNotSatisfy` Text.isInfixOf "The wallet holds this transaction already"

    -- Both computers have portfolio0 and portfolio1 of the test wallet, and
    -- the payment is of portfolio1, which the chain pays alone. The file
    -- names no portfolio: the keys of portfolio1 derive the addresses it
    -- spends, and the online wallet holds it pending. portfolio0 is
    -- active on both computers once the payment is prepared.
    it "is shown, signed and imported back by wallets of several portfolios, whichever is active" $
      withHome $ \signer -> withChain (chainPaying account1Addr) $ \online _ -> do
        newTestPortfolio signer
        newTestPortfolio signer
        _ <- answer signer ["exportwallet", signer </> "wallet.jsonl"] []
        _ <- answer online ["importwallet", signer </> "wallet.jsonl"] []
        switchTo online 0 1
        _ <- answer online ["receive"] []
        _ <- answer online ["sync"] []
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        switchTo online 0 0
        (placeOf <$> hwJson signer ["show", online </> "unsigned.psbt"] []) `shouldReturn` Right portfolio1Place
        signed <- txOf =<< answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        pendingState signed `shouldBe` Just (True, False)
        (placeOf <$> hwJson online ["importtx", signer </> "signed.psbt"] []) `shouldReturn` Right portfolio1Place

    -- The signer has no coins: the file carries the transactions the
    -- payment spends, and the paths of the change
    it "is shown from its file by show, as the signer reads it before signing, and not kept" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        reviewed <- txOf =<< answer signer ["show", online </> "unsigned.psbt"] []
        paidToOthers reviewed `shouldBe` Map.fromList [(otherAddr 0, 20000)]
        paidToWallet reviewed `shouldBe` Map.fromList [(internalAddr 0, 27740)]
        summaryFee (txInfoSummary reviewed) `shouldBe` 2260
        (txsOf <$> hwJson signer ["pendingtxs"] []) `shouldReturn` Right []

    -- The signer never handed out the address the payment spends from, and
    -- a signed input names no key any more. The file names the path of
    -- that address in a field of hw, which the signer follows.
    it "is shown again from its file on the signer once signed, as the payment it signed" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        reviewed <- hwJson signer ["show", signer </> "signed.psbt"] []
        placeOf reviewed `shouldBe` Right mainPlace
        shown <- txOf reviewed
        pendingState shown `shouldBe` Just (True, False)
        -- 20000 paid and 2260 of fee leave the portfolio
        txRow shown `shouldBe` (TxOutgoing, -22260, Nothing)
        spentFromWallet shown `shouldBe` Map.fromList [(externalAddr 0, 50000)]
        paidToOthers shown `shouldBe` Map.fromList [(otherAddr 0, 20000)]
        paidToWallet shown `shouldBe` Map.fromList [(internalAddr 0, 27740)]

    -- A payment of every coin has no change, so no output of the file
    -- names the portfolio either: the path of the address spent from is all
    -- that does. One input and one output are 192 bytes, so the fee is
    -- 1920, and 50000 - 1920 = 48080 are paid.
    it "of every coin of the portfolio is shown again from its file on the signer once signed, as spent from its portfolio" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparesendall", textOf (otherAddr 0), "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        reviewed <- hwJson signer ["show", signer </> "signed.psbt"] []
        placeOf reviewed `shouldBe` Right mainPlace
        shown <- txOf reviewed
        txRow shown `shouldBe` (TxOutgoing, -50000, Nothing)
        spentFromWallet shown `shouldBe` Map.fromList [(externalAddr 0, 50000)]
        paidToOthers shown `shouldBe` Map.fromList [(otherAddr 0, 48080)]

    -- The payment is from the bip44 account of portfolio0 on btc
    it "is shown from its file with its portfolio, its network and the types it involves" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        run <- hw home ["show", home </> "payment.psbt"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\n  Portfolio: portfolio0\n  Network  : btc\n  Types    : bip44\n"

  -- portfolio0 pays 20000 of its coin of 50000 to the first receiving
  -- address of portfolio1, 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo, with 2260 of
  -- fee. The online computer prepares it. The signer holds both
  -- portfolios, and not the payment, and handed out the address of
  -- portfolio1 the payment pays: a database knows an address of its
  -- portfolios once it has handed it out.
  describe "A transfer between two portfolios, in its file" $ do
    let transferFile online = do
          syncedTwoPortfolios online
          _ <- answer online ["preparetx", fixedTo account1Addr "0.0002", "--output", online </> "transfer.psbt", "--fee-rate", "10"] []
          return (online </> "transfer.psbt")
        -- receive gives out the address of portfolio1 while it is active
        twoPortfoliosSigner signer = do
          newTestPortfolio signer
          newTestPortfolio signer
          switchTo signer 0 1
          _ <- answer signer ["receive"] []
          switchTo signer 0 0
        -- The online computer deletes the transfer it holds pending, and
        -- holds its coin again: importtx then finds the portfolio of the
        -- file by itself
        deletedTransfer online = do
          file <- transferFile online
          nosig <- nosigOf =<< onePendingTx online
          _ <- answer online ["deletetx", nosig, "--yes"] []
          return file
    it "is imported by importtx into the portfolio that pays it" $
      withChain paidChain $ \online _ -> do
        file <- deletedTransfer online
        (placeOf <$> hwJson online ["importtx", file] []) `shouldReturn` Right mainPlace

    -- The portfolio that pays locks the coins it spends, and signs
    it "is imported by importtx into the portfolio that pays it, though the portfolio it pays is active" $
      withChain paidChain $ \online _ -> do
        file <- deletedTransfer online
        switchTo online 0 1
        (placeOf <$> hwJson online ["importtx", file] []) `shouldReturn` Right mainPlace

    it "is signed by the portfolio that pays it, though the portfolio it pays is active" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        file <- transferFile online
        twoPortfoliosSigner signer
        switchTo signer 0 1
        signed <- answer signer ["signtx", "--input", file, "--output", signer </> "signed.psbt"] seedOnce
        placeOf signed `shouldBe` Right mainPlace
        pendingState <$> txOf signed `shouldReturn` Just (True, False)

    -- The mnemonic signs for portfolio0, so the view before it is that of
    -- portfolio0, and says that portfolio1 is active
    it "is shown before the mnemonic as the portfolio that pays sees it, which says it is not the active one" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        file <- transferFile online
        twoPortfoliosSigner signer
        switchTo signer 0 1
        run <- hw signer ["signtx", "--input", file, "--output", signer </> "signed.psbt"] seedOnce
        let (beforeMnemonic, _) = Text.breakOn "Mnemonic" (runErr run)
        beforeMnemonic `shouldSatisfy` Text.isInfixOf "\n  Portfolio: portfolio0, not the active portfolio1\n"

    -- The payment pays 20000 to the first receiving address of the bip44
    -- account of portfolio1, which the signer gave out
    it "is shown before the mnemonic with the portfolio of the address it pays named after the path of that address" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        file <- transferFile online
        twoPortfoliosSigner signer
        run <- hw signer ["signtx", "--input", file, "--output", signer </> "signed.psbt"] seedOnce
        let (beforeMnemonic, _) = Text.breakOn "Mnemonic" (runErr run)
        beforeMnemonic `shouldSatisfy` Text.isInfixOf "\n  To       : 17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo  0.00020000 btc  bip44/0/0 of portfolio1\n"

  -- The online computer holds portfolio0 and portfolio1, and the payment
  -- is of portfolio1, which the chain pays alone. The signer holds
  -- portfolio0 alone.
  describe "A payment signed offline by a signer that lacks its portfolio" $
    it "is refused before the mnemonic is asked, with how to add the portfolio" $
      withHome $ \signer -> withChain (chainPaying account1Addr) $ \online _ -> do
        syncedTwoPortfolios online
        newTestPortfolio signer
        switchTo online 0 1
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        run <- hw signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        run
          `shouldSatisfy` printedSentence "The transaction does not involve this wallet. It may be of a portfolio this database does not have yet: newportfolio --existing adds the next portfolio of a mnemonic, and importwallet the portfolios of a file"
        run `shouldNotSatisfy` askedMnemonic

  -- Two computers hold portfolio0 of the test wallet and sync with the
  -- same chain. The payment is prepared on the first, where it takes the
  -- first change address, bip44/1/0, which the second has not generated:
  -- a sync generates the addresses the chain has used, and nothing has
  -- paid this one yet.
  describe "A payment prepared on another computer of the wallet" $ do
    -- 20000 paid and 2260 of fee leave the portfolio
    it "is imported by importtx on a second computer, which had not generated its change address" $
      withChain paidChain $ \first _ -> withHomeOnStoreOf first $ \second -> do
        synced first
        synced second
        _ <- answer first ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", first </> "unsigned.psbt", "--fee-rate", "10"] []
        (placeOf <$> hwJson second ["importtx", first </> "unsigned.psbt"] []) `shouldReturn` Right mainPlace
        (txsOf <$> hwJson second ["pendingtxs"] []) `shouldReturn` Right [(TxOutgoing, -22260, Nothing)]

    it "has its change address among the addresses of the second computer once it is imported there" $
      withChain paidChain $ \first _ -> withHomeOnStoreOf first $ \second -> do
        synced first
        synced second
        _ <- answer first ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", first </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer second ["importtx", first </> "unsigned.psbt"] []
        (addressesOf <$> hwJson second ["addresses", "--change"] []) `shouldReturn` Right [("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", "")]

    -- The first computer spends the coin of 30000 at bip44/0/1, with its
    -- change at bip44/1/0. The second computer then pays 20000 from the
    -- coin of 50000: 50000 - 20000 - 2260 of fee = 27740 of change, which
    -- must not go to the address the imported payment holds.
    it "keeps its change address on the second computer, where the next payment takes the next one" $
      withChain (confirmedChain twoAddressesTx) $ \first _ -> withHomeOnStoreOf first $ \second -> do
        synced first
        synced second
        _ <- answer first ["preparetx", fixedTo (otherAddr 0) "0.0002", "--spend-from", textOf (externalAddr 1), "--output", first </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer second ["importtx", first </> "unsigned.psbt"] []
        next <- txOf =<< answer second ["preparetx", fixedTo (otherAddr 1) "0.0002", "--fee-rate", "10"] []
        paidToWallet next `shouldBe` Map.fromList [(internalAddr 1, 27740)]

    -- The second computer has the portfolio and never synced. It knows
    -- nothing of the coin of 50000 that the payment spends, the first
    -- output of the payment of the chain, a16ab47f...080e.
    it "is refused by importtx on a computer that has not seen its coin, which names the coin, the sync to run, and signtx --input for a computer that stays offline" $
      withChain paidChain $ \first _ -> withHomeOnStoreOf first $ \second -> do
        synced first
        newTestPortfolio second
        _ <- answer first ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", first </> "unsigned.psbt", "--fee-rate", "10"] []
        (errorOf <$> hwJson second ["importtx", first </> "unsigned.psbt"] [])
          `shouldReturn` Right "The transaction spends the coin a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e:0, which the wallet does not have. hw sync finds the coins received since the last sync: run it, then import the file again. A computer that stays offline holds no coins, and importtx cannot work there: sign the file with hw signtx --input instead"

    it "is imported by importtx on that computer once it has synced, as the refusal says" $
      withChain paidChain $ \first _ -> withHomeOnStoreOf first $ \second -> do
        synced first
        newTestPortfolio second
        _ <- answer first ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", first </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer second ["sync"] []
        (placeOf <$> hwJson second ["importtx", first </> "unsigned.psbt"] []) `shouldReturn` Right mainPlace

  -- The wallet signed and sent the payment, and a sync saw it on the
  -- network: the wallet holds it in its history, and no longer as pending
  describe "The file of a payment that the wallet sent, imported after a sync saw the payment" $ do
    -- A payment shuffles its outputs, so its id differs from run to run:
    -- the refusal must name the id broadcast answered with
    it "is refused in its signed form, since the network has the transaction, which the refusal names" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
        txid <- txidOf =<< txOf =<< answer home ["broadcast", nosig, "--yes"] []
        _ <- answer home ["sync"] []
        (errorOf <$> hwJson home ["importtx", home </> "signed.psbt"] [])
          `shouldReturn` Right ("The network has this transaction already: it is in the history of portfolio0 of wallet0 on btc, and there is nothing to import. hw show " <> Text.pack (shortOf txid) <> " shows it")

    it "leaves the wallet without a pending transaction when it refuses that file" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
        _ <- answer home ["broadcast", nosig, "--yes"] []
        _ <- answer home ["sync"] []
        _ <- hwJson home ["importtx", home </> "signed.psbt"] []
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- The unsigned file of a legacy payment has another id than the
    -- payment the network has, so the refusal names the coin, a16ab47f:0,
    -- and the transaction that spent it: the payment itself, by the id
    -- broadcast answered with
    it "is refused in its unsigned form with the coin it spends and the transaction that spent it since" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", home </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer home ["signtx", nosig] seedOnce
        txid <- txidOf =<< txOf =<< answer home ["broadcast", nosig, "--yes"] []
        _ <- answer home ["sync"] []
        (errorOf <$> hwJson home ["importtx", home </> "unsigned.psbt"] [])
          `shouldReturn` Right ("The transaction spends the coin a16ab47f:0, which the transaction " <> Text.pack (shortOf txid) <> " spent already. hw show " <> Text.pack (shortOf txid) <> " shows it")

  describe "A payment prepared on another computer of the wallet, signed there" $ do
    -- The file is signed on the second computer, which wrote it itself
    it "is imported there once signtx --input signed its file on that computer" $
      withChain paidChain $ \first _ -> withHomeOnStoreOf first $ \second -> do
        synced first
        synced second
        _ <- answer first ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", first </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer second ["signtx", "--input", first </> "unsigned.psbt", "--output", second </> "signed.psbt"] seedOnce
        imported <- txOf =<< answer second ["importtx", second </> "signed.psbt"] []
        pendingState imported `shouldBe` Just (True, False)

{- The files of other wallets -}

-- | A file Bitcoin Core wrote, copied from test/data/psbt/core into a
-- home: see test/data/psbt/README.md
coreFile :: FilePath -> FilePath -> IO FilePath
coreFile home name = do
  copyFile ("test/data/psbt/core" </> name) (home </> name)
  return (home </> name)

-- | The network show shows a transaction outside the wallet on
outsideNetworkOf :: Response -> Either String String
outsideNetworkOf (ResponseOutsideTx (On net _)) = Right net.name
outsideNetworkOf other = Left (show other)

-- | The files of other wallets, and the forms a file takes: base64 text,
-- and the transaction alone in hexadecimal
foreignFileSpec :: Spec
foreignFileSpec =
  describe "A file of another wallet" $ do
    -- Core prepared 1 BTC from the coin of 50 BTC of /0/0 to another
    -- wallet, with the change at /1/0 and a fee of 2250. The signed file
    -- is the one Core accepts, pinned in TestUtils.
    it "prepared by Bitcoin Core for the portfolio is shown, and signed into that file, which is base64 text as Core gives it" $
      withHome $ \home -> do
        newTestPortfolio home
        prepared <- coreFile home "core-prepared.psbt"
        shown <- txOf =<< answer home ["show", prepared] []
        pendingState shown `shouldBe` Just (False, False)
        paidToOthers shown `shouldBe` Map.fromList [(testAddress "1GfJmWwG2JUjrvQ6WjVfwaWpPgtbHDhSdE", 100000000)]
        paidToWallet shown `shouldBe` Map.fromList [(internalAddr 0, 4899997750)]
        feeOf shown `shouldBe` 2250
        signed <- txOf =<< answer home ["signtx", "--input", prepared, "--output", home </> "signed.psbt"] seedOnce
        pendingState signed `shouldBe` Just (True, False)
        (Base64.encode <$> BS.readFile (home </> "signed.psbt")) `shouldReturn` corePreparedSignedText

    -- Core's file has no field of hw. The wallet never handed out the
    -- address the payment spends from: signtx writes its path into the
    -- file it signs, which the wallet then follows.
    it "prepared by Bitcoin Core and signed by hw is shown again as the payment of the portfolio, by a wallet that never handed out its address" $
      withHome $ \home -> do
        newTestPortfolio home
        prepared <- coreFile home "core-prepared.psbt"
        _ <- answer home ["signtx", "--input", prepared, "--output", home </> "signed.psbt"] seedOnce
        shown <- txOf =<< answer home ["show", home </> "signed.psbt"] []
        pendingState shown `shouldBe` Just (True, False)
        spentFromWallet shown `shouldBe` Map.fromList [(externalAddr 0, 5000000000)]
        paidToOthers shown `shouldBe` Map.fromList [(testAddress "1GfJmWwG2JUjrvQ6WjVfwaWpPgtbHDhSdE", 100000000)]
        paidToWallet shown `shouldBe` Map.fromList [(internalAddr 0, 4899997750)]

    -- Bitcoin Core 32 and later write a PSBT of version 2 (BIP 370) unless
    -- asked for version 0: the same payment, as Core 32.1 writes it. The
    -- signed file keeps the version: it is the one Core accepts, pinned
    -- in TestUtils.
    it "prepared by Bitcoin Core as a PSBT of version 2 is shown and signed the same, into a file of version 2" $
      withHome $ \home -> do
        newTestPortfolio home
        prepared <- coreFile home "core-prepared-v2.psbt"
        shown <- txOf =<< answer home ["show", prepared] []
        paidToOthers shown `shouldBe` Map.fromList [(testAddress "1GfJmWwG2JUjrvQ6WjVfwaWpPgtbHDhSdE", 100000000)]
        paidToWallet shown `shouldBe` Map.fromList [(internalAddr 0, 4899997750)]
        feeOf shown `shouldBe` 2250
        signed <- txOf =<< answer home ["signtx", "--input", prepared, "--output", home </> "signed.psbt"] seedOnce
        pendingState signed `shouldBe` Just (True, False)
        (Base64.encode <$> BS.readFile (home </> "signed.psbt")) `shouldReturn` corePreparedSignedV2Text

    -- Core prepared 1 BTC from the coin of 50 BTC of /0/0 of the bip84
    -- account to another wallet, with the change at /1/0 and a fee of
    -- 1440: 10 satoshis a virtual byte for 144. The signed file is the one
    -- Core accepts, pinned in TestUtils.
    it "prepared by Bitcoin Core for a bip84 account is shown and signed into that file, the signature in the witness" $
      withHome $ \home -> do
        newTestPortfolio home
        prepared <- coreFile home "core-prepared-segwit.psbt"
        shown <- txOf =<< answer home ["show", prepared] []
        paidToOthers shown `shouldBe` Map.fromList [(testAddress "157L9V7wdL7pYt2nndN5NN5DMynh1HdYhF", 100000000)]
        paidToWallet shown `shouldBe` Map.fromList [(segwitInternalAddr 0, 4899998560)]
        (feeOf shown, summarySize (txInfoSummary shown)) `shouldBe` (1440, 144)
        signed <- txOf =<< answer home ["signtx", "--input", prepared, "--output", home </> "signed.psbt"] seedOnce
        pendingState signed `shouldBe` Just (True, False)
        (Base64.encode <$> BS.readFile (home </> "signed.psbt")) `shouldReturn` coreSegwitPreparedSignedText

    -- Core prepared 2.5 BTC of a wallet of its own to another address of
    -- that wallet, with a fee of 2250
    it "prepared by Bitcoin Core for another wallet is shown outside the wallet on the --network given" $
      withHome $ \home -> do
        newTestPortfolio home
        outside <- coreFile home "core-outside.psbt"
        shown <- hwJson home ["show", outside, "--network", "btc"] []
        case shown of
          ResponseOutsideTx outsideTx -> do
            outsideNetworkOf shown `shouldBe` Right "btc"
            let info = valueOn btc outsideTx
            feeOf info `shouldBe` 2250
            paidToOthers info `shouldBe` Map.fromList [(testAddress "13tJFzYnF13gRMh6Z6eb44mLD9e9R8sHeZ", 250000000), (testAddress "1588dPBmgVnvS2N3BE5YHXUqXcb468zpsz", 4749997750)]
          other -> expectationFailure ("Not a transaction outside the wallet: " <> show other)

    -- The file names no network, as a file of another wallet does
    it "prepared by Bitcoin Core for another wallet is shown on the default network of the configuration file without --network" $
      withHome $ \home -> do
        newTestPortfolio home
        setDefaultNetwork home (Just "bch")
        outside <- coreFile home "core-outside.psbt"
        (outsideNetworkOf <$> hwJson home ["show", outside] []) `shouldReturn` Right "bch"

    -- btc is the default network when the configuration file names none
    it "prepared by Bitcoin Core for another wallet is shown on btc when the configuration file names no default network" $
      withHome $ \home -> do
        newTestPortfolio home
        setDefaultNetwork home Nothing
        outside <- coreFile home "core-outside.psbt"
        (outsideNetworkOf <$> hwJson home ["show", outside] []) `shouldReturn` Right "btc"

    -- Core signed the coin of a bip84 address, so the transaction has a
    -- witness, which Bitcoin Cash does not have. The home has no portfolio.
    it "with a SegWit signature is refused on the --network bch, which does not read its transaction" $
      withHome $ \home -> do
        signed <- coreFile home "core-prepared-segwit-v2-finalized.psbt"
        (errorOf <$> hwJson home ["show", signed, "--network", "bch"] [])
          `shouldReturn` Right "The transaction does not read as a transaction of bch: bch has no SegWit, and the transaction, or one that it spends from, has a witness"

    -- The payment spends the coin of 50000 of /0/0, which a transaction
    -- with a witness paid: bch reads no file that holds that transaction
    it "that the default network does not read is read on the network of the portfolio that it spends from" $
      withHome $ \home -> do
        newTestPortfolio home
        setDefaultNetwork home (Just "bch")
        writeOtherWalletTxFile (home </> "payment.psbt") paymentOfSegWitFunding
        (placeOf <$> hwJson home ["show", home </> "payment.psbt"] []) `shouldReturn` Right mainPlace

    it "written by hw names its network, which --network may only repeat" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", home </> "unsigned.psbt", "--fee-rate", "10"] []
        (errorOf <$> hwJson home ["show", home </> "unsigned.psbt", "--network", "bch"] [])
          `shouldReturn` Right "The file is on btc, not on the --network bch"
        (placeOf <$> hwJson home ["show", home </> "unsigned.psbt", "--network", "btc"] []) `shouldReturn` Right mainPlace

    -- Bitcoin Core's finalizepsbt gives the transaction alone, in hexadecimal
    it "holding the signed transaction alone is sent when the wallet holds the transaction, and refused otherwise" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
        signed <- readTxFile (home </> "signed.psbt")
        writeFile (home </> "signed.hex") (Text.unpack (encodeHex (encodeSerial (txSignDataTx (txFileData signed)))) <> "\n")
        sent <- txOf =<< answer home ["broadcast", "--input", home </> "signed.hex", "--yes"] []
        pendingState sent `shouldBe` Just (True, True)
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]
        writeFile (home </> "other.hex") (Text.unpack (encodeHex (encodeSerial (txSignDataTx signedPayment))))
        (errorOf <$> hwJson home ["broadcast", "--input", home </> "other.hex"] [])
          `shouldReturn` Right "The file holds a transaction alone, which the wallet does not hold as pending: hw needs the whole transaction each of its coins comes from, which a PSBT carries"

    -- A node reads this text, of Bitcoin Core and of Bitcoin Cash Node
    it "written by exporttx --raw holds the signed transaction alone, in hexadecimal, which broadcast sends" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
        signed <- readTxFile (home </> "signed.psbt")
        answer home ["exporttx", nosig, home </> "signed.hex", "--raw"] [] `shouldReturn` ResponseFile (home </> "signed.hex")
        readFile (home </> "signed.hex") `shouldReturn` Text.unpack (encodeHex (encodeSerial (txSignDataTx (txFileData signed)))) <> "\n"
        sent <- txOf =<< answer home ["broadcast", "--input", home </> "signed.hex", "--yes"] []
        pendingState sent `shouldBe` Just (True, True)
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]

    it "is not written by exporttx --raw for a transaction that is not signed" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        (errorOf <$> hwJson home ["exporttx", nosig, home </> "signed.hex", "--raw"] [])
          `shouldReturn` Right notFullySigned
        doesFileExist (home </> "signed.hex") `shouldReturn` False

    it "is not written by exporttx --raw while an input of another signer alone is signed" $
      withChain paidChain $ \home _ -> do
        synced home
        writeTxFile (home </> "shared.psbt") (sharedPaymentSignedWith sigHashAll)
        nosig <- nosigOf =<< txOf =<< answer home ["importtx", home </> "shared.psbt"] []
        (errorOf <$> hwJson home ["exporttx", nosig, home </> "signed.hex", "--raw"] [])
          `shouldReturn` Right notFullySigned
        doesFileExist (home </> "signed.hex") `shouldReturn` False

    -- A transaction given alone is the whole file. Bytes after it would
    -- be dropped without a word, so the file is refused, as Bitcoin Core
    -- refuses such hexadecimal. A transaction cut short is refused the
    -- same way.
    it "holding a transaction in hexadecimal with bytes after it, or cut short, is refused" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
        signed <- readTxFile (home </> "signed.psbt")
        let hex = Text.unpack (encodeHex (encodeSerial (txSignDataTx (txFileData signed))))
            longer = home </> "longer.hex"
            shorter = home </> "shorter.hex"
        writeFile longer (hex <> "00\n")
        writeFile shorter (take (length hex - 2) hex <> "\n")
        forM_ [longer, shorter] $ \file ->
          (errorOf <$> hwJson home ["broadcast", "--input", file] [])
            `shouldReturn` Right ("The file " <> Text.pack file <> " could not be read: The hexadecimal text is not one whole transaction")

    it "in base64 text, as Bitcoin Core and HWI give a PSBT, is read like its bytes" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
        BS.writeFile (home </> "signed.txt") . (<> "\n") . Base64.encode =<< BS.readFile (home </> "signed.psbt")
        sent <- txOf =<< answer home ["broadcast", "--input", home </> "signed.txt", "--yes"] []
        pendingState sent `shouldBe` Just (True, True)
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]

    -- Some editors of Windows write U+FEFF, in UTF-8, at the start of a
    -- file of text
    it "in base64 text after a byte order mark is read like its bytes" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
        BS.writeFile (home </> "signed.txt") . ("\xEF\xBB\xBF" <>) . (<> "\r\n") . Base64.encode =<< BS.readFile (home </> "signed.psbt")
        _ <- answer home ["broadcast", "--input", home </> "signed.txt", "--yes"] []
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]

{- The files of signtx, signsweep and broadcast -}

-- | A payment of the test wallet to another wallet, unsigned
unsignedPayment :: TxSignData 'Btc
unsignedPayment =
  TxSignData (spendingTx [(txHash funding, 0)] [(otherAddr 0, 40000)]) [funding] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel
  where
    funding = fundingTx 1 [(externalAddr 0, 50000)]

-- | The same payment, when the transaction that paid its coin has a witness
paymentOfSegWitFunding :: TxSignData 'Btc
paymentOfSegWitFunding = unsignedPayment {txSignDataInputs = [tx {witness = [["a signature"]]} | tx <- unsignedPayment.txSignDataInputs]}

-- | The same payment signed by the test wallet, which another wallet holds
signedPayment :: TxSignData 'Btc
signedPayment = signedByWallet unsignedPayment

-- | The coin of 'payment' and a coin of another signer, 'oldCoin', spent
-- together to another wallet: 77000, so 50000 + 30000 - 77000 = 3000 of
-- fee. No input is signed. The second input is the other signer's.
sharedPayment :: TxSignData 'Btc
sharedPayment =
  TxSignData (spendingTx [(txHash payment, 0), (txHash oldCoin, 0)] [(otherAddr 0, 77000)]) [payment, oldCoin] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel

-- | 'sharedPayment' once the other signer signed its input, with the key
-- of 'wikiAddr' and the sighash given
sharedPaymentSignedWith :: SigHash -> TxSignData 'Btc
sharedPaymentSignedWith sighash = sharedPayment {txSignDataTx = forceRight (signInput sharedPayment.txSignDataTx 1 theirs key)}
  where
    theirs = SigInput (fromMaybe (error "wikiAddr") (addressToOutput wikiAddr)) (Satoshi 30000) Nothing (OutPoint (txHash oldCoin) 0) sighash Nothing
    key = fromMaybe (error "wikiKeyWif") (fromWif btc wikiKeyWif)

-- | The refusal of exporttx --raw
notFullySigned :: Text.Text
notFullySigned =
  "The transaction is not fully signed, and --raw writes signed transactions only: sign it first, with signtx, or with signsweep if it is a sweep. Without --raw, exporttx writes it to a file for another signer"

-- | 200000 satoshis at the first address of the BIP86 account of the test
-- wallet, a Taproot coin: hw holds no such account, so the coin is
-- another signer's
taprootCoin :: Tx 'Btc
taprootCoin = fundingTx 3 [(taprootExternalAddr 0, 200000)]

-- | The coin of 'payment' and 'taprootCoin' spent together to another
-- wallet: 247000, so 50000 + 200000 - 247000 = 3000 of fee. The other
-- signer has signed the second input, with the sighash given.
paymentWithTaprootSignedWith :: SigHash -> TxSignData 'Btc
paymentWithTaprootSignedWith sighash =
  TxSignData (signedByTaprootKey (payment.outputs <> taprootCoin.outputs) 1 sighash tx) [payment, taprootCoin] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] Nothing Nothing [] noLabel
  where
    tx = spendingTx [(txHash payment, 0), (txHash taprootCoin, 0)] [(otherAddr 0, 247000)]

-- | 'unsignedPayment' as a file that was changed on its way holds it: in
-- version 2, with the lock time and the sequence of its input given
paymentWaiting :: Word32 -> Word32 -> TxSignData 'Btc
paymentWaiting lockTime inputSeq =
  unsignedPayment {txSignDataTx = Tx 2 [TxIn input.outpoint input.script (Sequence inputSeq) | input <- tx.inputs] tx.outputs tx.witness (LockTime lockTime)}
  where
    tx = unsignedPayment.txSignDataTx

-- | The warning of the full view of a file whose input waits for 1000
-- confirmations of its coin, its words on one line: 1000 blocks of 10
-- minutes are 6.9 days
waitsFor1000 :: Text.Text
waitsFor1000 = "Warning : The network takes this transaction only when a coin that it spends has 1000 confirmations (about 7 days). This is a relative lock, which hw never writes: the transaction was made or changed outside hw."

-- | The coin of 'payment' paying 20000 to another wallet and 27740 of
-- change to the bip44 account at \/1\/30, further than any wallet with the
-- gap of 20 looks while no change address is in use: 2260 of fee
changeAt30 :: TxSignData 'Btc
changeAt30 =
  TxSignData tx [payment] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath farPath] (Just 10) Nothing [] noLabel
  where
    farPath = Deriv :/ idx 1 :/ idx 30 :: SoftPath
    tx = spendingTx [(txHash payment, 0)] [(otherAddr 0, 20000), (fromMaybe (error "farPath") (keyAddress Bip44 (pubAt farPath testAccountPub)), 27740)]

-- | The coin of 'payment' paying 40000 to another wallet and an output
-- of 0 that carries data (OP_RETURN) and pays no address: 10000 of fee
paymentWithData :: Tx 'Btc
paymentWithData =
  Tx 1 [TxIn (OutPoint (txHash payment) 0) BS.empty finalSequence] [TxOut (Satoshi 40000) (addressScript (otherAddr 0)), TxOut (Satoshi 0) (BS.pack [0x6a, 0x02, 0x68, 0x77])] [] (LockTime 0)

-- | The warning of the full view of 'changeAt30' on a computer that
-- synced the portfolio, its words on one line
recoveryMisses30 :: Text.Text
recoveryMisses30 = "Warning : A wallet restored from the mnemonic with a gap of 20 does not find bip44/1/30: no address of its chain is in use before it."

-- | The files of signtx, signsweep and broadcast: what they refuse, and the
-- --input file replaced by the signed transaction
inputFileSpec :: Spec
inputFileSpec = do
  describe "broadcast from a file" $ do
    it "needs a txid or a file" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["broadcast"] []) `shouldReturn` Right "Give the TXID of a pending transaction or an --input file"

    it "takes a txid or a file, not both" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["broadcast", Text.unpack (txHashToHex (fakeTxHash 1)), "--input", home </> "sweep.psbt"] [])
          `shouldReturn` Right "Can not specify both a TXID and an --input file"

    it "refuses a missing file" $
      withHome $ \home ->
        (errorOf <$> hwJson home ["broadcast", "--input", home </> "missing.json"] [])
          `shouldReturn` Right (noSuchFile (home </> "missing.json"))

    it "refuses an unsigned transaction" $
      withHome $ \home -> do
        writeTxFile (home </> "payment.psbt") unsignedPayment
        (errorOf <$> hwJson home ["broadcast", "--input", home </> "payment.psbt"] [])
          `shouldReturn` Right "The transaction is not signed"

    -- The file is written as another wallet writes it, without the
    -- network, and the configuration names no default network: btc is
    -- the default network then
    it "sends a file of another wallet, which names no network, for a transaction the wallet does not hold, on btc without a default network" $
      withChain paidChain $ \home chain -> do
        setDefaultNetwork home Nothing
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        sent <- hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []
        case sent of
          ResponseSentTx net txid _ -> (net.name, txid) `shouldBe` ("btc", txHash (txSignDataTx signedPayment))
          other -> expectationFailure ("Not a transaction sent from outside the wallet: " <> show other)
        (map txHash . inMempool <$> readIORef chain) `shouldReturn` [txHash (txSignDataTx signedPayment)]

    -- The payment spends the coin of 50000 of the portfolio, and pays
    -- 40000 to another wallet with no change. The wallet does not hold
    -- it as pending, so only the sync frees the wallet of the coin.
    it "syncs the portfolio whose coin a transaction of a file spends, which the wallet did not hold: the coin is gone at once" $
      withChain paidChain $ \home _ -> do
        synced home
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        sent <- hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []
        syncedAfterOf sent `shouldBe` Right ([(mainPortfolioRef, 0)], Nothing)
        (coinsShown <$> hwJson home ["coins"] []) `shouldReturn` Right []

    -- The wallet keeps the payment as pending and sent before the store
    -- lists it, and the sync that follows the sending retires it
    it "leaves no pending transaction once the store lists a transaction of a file, which the wallet did not hold" $
      withChain paidChain $ \home _ -> do
        synced home
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        _ <- hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- The latest transaction of the history is the one of the file
    it "has such a transaction in the history after the sending" $
      withChain paidChain $ \home _ -> do
        synced home
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        _ <- hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []
        (txidOf =<< latestTx home) `shouldReturn` Text.unpack (txHashToHex (txHash (txSignDataTx signedPayment)))

    -- The store lists the payment, and no sync has seen it: before, the
    -- wallet had no trace of it, and its coin was free for a second
    -- payment
    it "keeps such a transaction pending as sent when the sync after the sending fails" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        synced home
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        _ <- hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []
        onePendingState home `shouldReturn` Just (True, True)

    -- The home has no portfolio
    it "syncs nothing after a transaction of a file that touches no portfolio" $
      withChain paidChain $ \home _ -> do
        setDefaultNetwork home Nothing
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        (syncedAfterOf <$> hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []) `shouldReturn` Right ([], Nothing)

    -- The payment spends a coin of the Bitcoin account of the portfolio,
    -- and its file names no network. Sent as a transaction of nobody, it
    -- would go to the store of the wrong chain.
    it "refuses a file of another wallet for a payment of the portfolio on btc when --network names bch, and sends nothing" $
      withChain paidChain $ \home chain -> do
        newTestPortfolio home
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        (errorOf <$> hwJson home ["broadcast", "--input", home </> "payment.psbt", "--network", "bch", "--yes"] [])
          `shouldReturn` Right "The transaction involves an account of another network"
        (map txHash . inMempool <$> readIORef chain) `shouldReturn` []

  describe "signtx and signsweep" $ do
    let nosig = Text.unpack (txHashToHex (fakeTxHash 1))
    it "need a nosigHash or an --input file, not both" $
      withHome $ \home ->
        forM_ ["signtx", "signsweep"] $ \command -> do
          (errorOf <$> hwJson home [command] [])
            `shouldReturn` Right "Give the NOSIGHASH of a pending transaction, or an --input file"
          (errorOf <$> hwJson home [command, nosig, "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"] [])
            `shouldReturn` Right "Can not specify both a NOSIGHASH and an --input file"

    it "refuse a missing --input file" $
      withHome $ \home ->
        forM_ ["signtx", "signsweep"] $ \command ->
          (errorOf <$> hwJson home [command, "--input", home </> "missing.json", "--output", home </> "signed.psbt"] [])
            `shouldReturn` Right (noSuchFile (home </> "missing.json"))

  -- The payment of 40000 to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU, from the
  -- coin at /0/0
  describe "signtx, showing what the mnemonic signs" $ do
    it "shows the transaction as show does before it asks for the mnemonic" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt"] seedOnce
        let (beforeMnemonic, mnemonicOnward) = Text.breakOn "Mnemonic" (runErr run)
        beforeMnemonic `shouldSatisfy` Text.isInfixOf "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00040000 btc\n"
        mnemonicOnward `shouldSatisfy` (not . Text.null)

    it "answers on the screen with the id of the signed transaction and the file written, not with the transaction again" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt"] seedOnce
        case Text.lines (runOut run) of
          signedLine : writtenLine : _ -> do
            Text.stripPrefix "Signed, txid " signedLine `shouldSatisfy` maybe False (\txid -> Text.length txid == 64 && Text.all isHexDigit txid)
            writtenLine `shouldBe` "Written to " <> Text.pack (home </> "signed.psbt")
          other -> expectationFailure ("Not the answer of a signature: " <> show other)
        runOut run `shouldNotSatisfy` Text.isInfixOf "To       :"

  -- The unsigned file is of no use once the transaction is signed
  describe "signtx and signsweep with an --input file and no --output file" $ do
    let question file = "Replace " <> Text.pack file <> " with the signed transaction? Give an --output file to write it elsewhere. [y/N] "
    it "replace the --input file with the signed transaction when the user agrees" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        signed <- txOf =<< answer home ["signtx", "--input", home </> "payment.psbt"] (["y"] <> seedOnce)
        pendingState signed `shouldBe` Just (True, False)
        written <- readTxFile (home </> "payment.psbt")
        isSigned (txSignDataTx (txFileData written)) `shouldBe` True

    it "ask whether to replace the --input file, naming --output" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        run <- hw home ["signtx", "--input", home </> "payment.psbt"] (["y"] <> seedOnce)
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf (question (home </> "payment.psbt"))

    -- The mnemonic would be typed for nothing
    it "ask before the mnemonic, and leave the file as it was when the user does not agree" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        original <- BS.readFile (home </> "payment.psbt")
        run <- hw home ["signtx", "--input", home </> "payment.psbt"] (["n"] <> seedOnce)
        run `shouldSatisfy` printed "The transaction was not signed: give an --output file to write it to"
        run `shouldNotSatisfy` askedMnemonic
        BS.readFile (home </> "payment.psbt") `shouldReturn` original

    -- The mnemonic would be typed for nothing: the file cannot take the
    -- signed transaction
    it "refuse an --input file that is read-only before the question and the mnemonic, with the reason" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        setFileMode (home </> "payment.psbt") 0o400
        run <- hw home ["signtx", "--input", home </> "payment.psbt"] (["y"] <> seedOnce)
        run `shouldSatisfy` printed (Text.pack ("The file " <> home </> "payment.psbt" <> " could not be written: permission denied"))
        runErr run `shouldNotSatisfy` Text.isInfixOf "Replace "
        run `shouldNotSatisfy` askedMnemonic

    it "do not ask with --output, and leave the --input file as it was" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        original <- BS.readFile (home </> "payment.psbt")
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt"] seedOnce
        runErr run `shouldNotSatisfy` Text.isInfixOf "Replace "
        BS.readFile (home </> "payment.psbt") `shouldReturn` original

    -- A script has the mnemonic on its input, and no answer before it
    it "replace the --input file without asking with --yes" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--yes"] seedOnce
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldNotSatisfy` Text.isInfixOf "Replace "
        written <- readTxFile (home </> "payment.psbt")
        isSigned (txSignDataTx (txFileData written)) `shouldBe` True

    -- --output says where the signed transaction goes: --yes has no
    -- question left to answer
    it "leave the --input file as it was with --yes and --output, and write the --output file" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        original <- BS.readFile (home </> "payment.psbt")
        _ <- answer home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt", "--yes"] seedOnce
        BS.readFile (home </> "payment.psbt") `shouldReturn` original
        written <- readTxFile (home </> "signed.psbt")
        isSigned (txSignDataTx (txFileData written)) `shouldBe` True

    -- A script with neither option has nothing to answer with
    it "sign nothing when the input ends before the answer, and name --yes and --output" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        original <- BS.readFile (home </> "payment.psbt")
        (errorOf <$> hwJson home ["signtx", "--input", home </> "payment.psbt"] [])
          `shouldReturn` Right "Cancelled: the input ended before the answer. In a script, --yes or --output answers this question."
        BS.readFile (home </> "payment.psbt") `shouldReturn` original

    -- The keys would be typed for nothing
    it "ask before the keys of a sweep" $
      withChain oldKeyChain $ \home _ -> do
        keys <- writeKeyFile home
        _ <- answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (otherAddr 0), "--network", "btc", "--output", home </> "sweep.json", "--fee-rate", "10"] []
        run <- hw home ["signsweep", "--input", home </> "sweep.json", "--key-file", "-"] ["n", wikiKeyWif]
        run `shouldSatisfy` printed "The transaction was not signed: give an --output file to write it to"
        runErr run `shouldNotSatisfy` Text.isInfixOf "Private keys"

    -- In a wallet without accounts: the file is all there is of the sweep
    it "sign a sweep outside the wallet in place of its file, which is sent from there" $
      withChain oldKeyChain $ \home chain -> do
        keys <- writeKeyFile home
        _ <- answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (otherAddr 0), "--network", "btc", "--output", home </> "sweep.json", "--fee-rate", "10"] []
        _ <- answer home ["signsweep", "--input", home </> "sweep.json", "--key-file", keys] ["y"]
        _ <- answer home ["broadcast", "--input", home </> "sweep.json", "--yes"] []
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [([OutPoint (txHash oldCoin) 0], [(28080, Right (otherAddr 0))])]

    -- The keys are read to the end of the input, so no answer can come
    -- before them
    it "sign a sweep in place of its file with --yes, the keys alone on the input" $
      withChain oldKeyChain $ \home chain -> do
        keys <- writeKeyFile home
        _ <- answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (otherAddr 0), "--network", "btc", "--output", home </> "sweep.json", "--fee-rate", "10"] []
        _ <- answer home ["signsweep", "--input", home </> "sweep.json", "--yes"] [wikiKeyWif]
        _ <- answer home ["broadcast", "--input", home </> "sweep.json", "--yes"] []
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [([OutPoint (txHash oldCoin) 0], [(28080, Right (otherAddr 0))])]

  -- The mnemonic would be typed for nothing
  describe "signtx, before it asks for the mnemonic," $ do
    it "refuses a transaction signed already" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") signedPayment
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed "The transaction is already signed"
        run `shouldNotSatisfy` askedMnemonic

    -- The store was away for the sync that follows the sending, so the
    -- transaction is still pending
    it "refuses a transaction sent already, which no sync has seen" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        _ <- answer home ["signtx", nosig] seedOnce
        _ <- answer home ["broadcast", nosig, "--yes"] []
        run <- hw home ["signtx", nosig] seedOnce
        run `shouldSatisfy` printed "The transaction was sent already: there is nothing left to sign"
        run `shouldNotSatisfy` askedMnemonic

    it "refuses an --output file that exists" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") unsignedPayment
        writeFile (home </> "signed.psbt") ""
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed (alreadyExists (home </> "signed.psbt"))
        run `shouldNotSatisfy` askedMnemonic

    -- A file crafted to pay the wallet's coin to the key of the account at
    -- /2/7, where it has no address, with the record that would make hw
    -- take the output for the account's own change. The wallet would never
    -- see the funds, since it scans /0/n and /1/n alone.
    it "refuses a file that names a key of the account at a path of no address of it, as show does" $
      withHome $ \home -> do
        newTestPortfolio home
        let hidden = spendingTx [(txHash payment, 0)] [(addrAt27, 40000)]
            refusal = "Output 0 names a key of the account at /2/7, where it has no address: its addresses are at /0/n and /1/n"
        psbt <- psbtOnBitcoin (TxSignData hidden [payment] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [] (Just 10) Nothing [] noLabel)
        let naming = insertOutputDerivation keyAt27 (Derivation testFingerprint "m/44'/0'/0'/2/7")
        BS.writeFile (home </> "hidden.psbt") (encodePsbt (Psbt psbt.version psbt.unsignedTx psbt.globals psbt.inputs (naming <$> psbt.outputs)))
        review <- hw home ["show", home </> "hidden.psbt"] []
        review `shouldSatisfy` printed refusal
        run <- hw home ["signtx", "--input", home </> "hidden.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed refusal
        run `shouldNotSatisfy` askedMnemonic

    -- The change goes to the key of the account at /1/2000000000, as a
    -- genuine record says: no wallet looks for funds there
    it "refuses a file whose change lies beyond the index 1000000 of its chain, as show does, and writes no signed file" $
      withHome $ \home -> do
        newTestPortfolio home
        let farPath = Deriv :/ idx 1 :/ idx 2000000000 :: SoftPath
            farChange = fromMaybe (error "farPath") (keyAddress Bip44 (pubAt farPath testAccountPub))
            tx = spendingTx [(txHash payment, 0)] [(otherAddr 0, 20000), (farChange, 27740)]
            refusal = "The path bip44/1/2000000000 of an output is beyond the index 1000000, the furthest that hw pays along a chain of an account"
        writeTxFile (home </> "far.psbt") (TxSignData tx [payment] [legacyPath (Deriv :/ idx 0 :/ idx 0)] [legacyPath farPath] (Just 10) Nothing [] noLabel)
        review <- hw home ["show", home </> "far.psbt"] []
        review `shouldSatisfy` printed refusal
        run <- hw home ["signtx", "--input", home </> "far.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed refusal
        run `shouldNotSatisfy` askedMnemonic
        doesFileExist (home </> "signed.psbt") `shouldReturn` False

    -- A signer that never synced tells it too: the lock is in the file
    it "warns before the mnemonic of a file whose input waits for 1000 confirmations of its coin, and signs" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "waiting.psbt") (paymentWaiting 0 1000)
        run <- hw home ["signtx", "--input", home </> "waiting.psbt", "--output", home </> "signed.psbt"] seedOnce
        Text.unwords (Text.words (shownBeforeMnemonic run)) `shouldSatisfy` Text.isInfixOf waitsFor1000
        doesFileExist (home </> "signed.psbt") `shouldReturn` True

    -- ESC[33m is yellow. Each word has the colour, so that the sentence
    -- keeps it over a line break.
    it "show gives the same warning, its first sentence in yellow on a terminal" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "waiting.psbt") (paymentWaiting 0 1000)
        review <- hw home ["show", home </> "waiting.psbt"] []
        Text.unwords (Text.words (runOut review)) `shouldSatisfy` Text.isInfixOf waitsFor1000
        onScreen <- hwOnScreen [] home ["show", home </> "waiting.psbt"]
        runOut onScreen `shouldSatisfy` Text.isInfixOf "\ESC[0;33mThe\ESC[0m \ESC[0;33mnetwork\ESC[0m \ESC[0;33mtakes\ESC[0m"
        runOut onScreen `shouldSatisfy` Text.isInfixOf "\ESC[0;33mdays).\ESC[0m This is a relative lock"

    -- --yes shows no transaction before it sends
    it "broadcast --yes writes the same warning on stderr, for a file whose input waits for 1000 confirmations of its coin" $
      withChain paidChain $ \home _ -> do
        synced home
        writeTxFile (home </> "waiting.psbt") (paymentWaiting 0 1000)
        _ <- answer home ["signtx", "--input", home </> "waiting.psbt", "--output", home </> "signed.psbt"] seedOnce
        run <- hw home ["broadcast", "--input", home </> "signed.psbt", "--yes"] []
        Text.unwords (Text.words (runErr run))
          `shouldSatisfy` Text.isInfixOf "Warning: The network takes this transaction only when a coin that it spends has 1000 confirmations (about 7 days). This is a relative lock, which hw never writes: the transaction was made or changed outside hw."

    it "shows no such warning for the same payment as hw writes it" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "payment.psbt") (paymentWaiting 0 0xfffffffd)
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldNotSatisfy` printed "Warning"
        doesFileExist (home </> "signed.psbt") `shouldReturn` True

    -- The file names block 5000000 and its input is final: the network
    -- takes the payment at once
    it "says before the mnemonic that the lock time of a file has no effect when its input is final" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "locked.psbt") (paymentWaiting 5000000 0xffffffff)
        run <- hw home ["signtx", "--input", home </> "locked.psbt", "--output", home </> "signed.psbt"] seedOnce
        shownBeforeMnemonic run `shouldSatisfy` Text.isInfixOf "  Lock time: block 5000000, with no effect: every input is final\n"

    it "shows the lock time of a file alone when its input lets it apply" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "locked.psbt") (paymentWaiting 5000000 0xfffffffd)
        run <- hw home ["signtx", "--input", home </> "locked.psbt", "--output", home </> "signed.psbt"] seedOnce
        shownBeforeMnemonic run `shouldSatisfy` Text.isInfixOf "  Lock time: block 5000000\n"

    -- 4000000000 seconds of Unix time are 2 Oct 2096 07:06:40 UTC: 09:06:40
    -- on the clock of Central Europe, in summer time then
    it "shows the lock time of a file that is a time as its date, on the clock of the computer" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "locked.psbt") (paymentWaiting 4000000000 0xfffffffd)
        run <- hwWithEnv [("TZ", centralEurope)] home ["signtx", "--input", home </> "locked.psbt", "--output", home </> "signed.psbt"] seedOnce
        shownBeforeMnemonic run `shouldSatisfy` Text.isInfixOf "  Lock time: 02 Oct 2096 09:06:40 CEST\n"

    it "show --json gives the version of the transaction of a file and the sequence of each input" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "waiting.psbt") (paymentWaiting 0 1000)
        answered <- hwJsonValue home ["show", home </> "waiting.psbt"] []
        Json.parseEither (Json.withObject "answer" (\o -> o Json..: "tx" >>= \tx -> (,) <$> tx Json..: "version" <*> tx Json..: "sequences")) answered
          `shouldBe` Right (2 :: Int, [1000 :: Int])

    -- The change of the file is at /1/30. The computer has synced the
    -- portfolio, and no change address is in use: a recovery with the gap
    -- of 20 asks about /1/0 to /1/19.
    it "warns before the mnemonic of change that a recovery would not find, on a computer that synced the portfolio, and signs" $
      withChain paidChain $ \home _ -> do
        synced home
        writeTxFile (home </> "far.psbt") changeAt30
        run <- hw home ["signtx", "--input", home </> "far.psbt", "--output", home </> "signed.psbt"] seedOnce
        Text.unwords (Text.words (shownBeforeMnemonic run)) `shouldSatisfy` Text.isInfixOf recoveryMisses30
        doesFileExist (home </> "signed.psbt") `shouldReturn` True

    -- A signer generates no address and never syncs: it does not know
    -- which addresses are in use
    it "shows no such warning on a computer that never synced the portfolio, and signs" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "far.psbt") changeAt30
        run <- hw home ["signtx", "--input", home </> "far.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldNotSatisfy` printed "Warning"
        run `shouldNotSatisfy` printed "does not find"
        doesFileExist (home </> "signed.psbt") `shouldReturn` True

    it "show names the change of a file that a recovery would not find, in its view and under pastgap" $
      withChain paidChain $ \home _ -> do
        synced home
        writeTxFile (home </> "far.psbt") changeAt30
        review <- hw home ["show", home </> "far.psbt"] []
        Text.unwords (Text.words (runOut review)) `shouldSatisfy` Text.isInfixOf recoveryMisses30
        shown <- txOf =<< answer home ["show", home </> "far.psbt"] []
        txInfoPastGap shown `shouldBe` [PastGap (legacyPath (Deriv :/ idx 1 :/ idx 30)) Nothing 20]

    it "show names it for the pending transaction that importtx kept, by its id" $
      withChain paidChain $ \home _ -> do
        synced home
        writeTxFile (home </> "far.psbt") changeAt30
        imported <- txOf =<< answer home ["importtx", home </> "far.psbt"] []
        txInfoPastGap imported `shouldBe` [PastGap (legacyPath (Deriv :/ idx 1 :/ idx 30)) Nothing 20]
        nosig <- nosigOf imported
        review <- hw home ["show", nosig] []
        Text.unwords (Text.words (runOut review)) `shouldSatisfy` Text.isInfixOf recoveryMisses30

    it "broadcast shows the change of a file that a recovery would not find, above its question" $
      withChain paidChain $ \home _ -> do
        synced home
        writeTxFile (home </> "far.psbt") changeAt30
        _ <- answer home ["signtx", "--input", home </> "far.psbt", "--output", home </> "signed.psbt"] seedOnce
        run <- hw home ["broadcast", "--input", home </> "signed.psbt"] ["n"]
        Text.unwords (Text.words (fst (Text.breakOn sendQuestion (runErr run)))) `shouldSatisfy` Text.isInfixOf recoveryMisses30

    -- --yes shows no transaction before it sends
    it "broadcast --yes writes the change of a file that a recovery would not find on stderr, and sends the file" $
      withChain paidChain $ \home chain -> do
        synced home
        writeTxFile (home </> "far.psbt") changeAt30
        _ <- answer home ["signtx", "--input", home </> "far.psbt", "--output", home </> "signed.psbt"] seedOnce
        run <- hw home ["broadcast", "--input", home </> "signed.psbt", "--yes"] []
        Text.unwords (Text.words (runErr run))
          `shouldSatisfy` Text.isInfixOf "Warning: A wallet restored from the mnemonic with a gap of 20 does not find bip44/1/30: no address of its chain is in use before it."
        (length . inMempool <$> readIORef chain) `shouldReturn` 1

    -- The portfolio hands out /0/1 to /0/4 with the gap of 20, then the
    -- user lowers the gap to 3 and pays /0/4 from the coin at /0/0, the one
    -- receiving address in use: a recovery with a gap of 3 asks about /0/1
    -- to /0/3
    it "preparetx warns of a payment to an address of the portfolio that the gap, once lowered, no longer reaches" $
      withChain paidChain $ \home _ -> do
        synced home
        forM_ [1 .. 4 :: Int] $ \_ -> receiveWith home []
        setConfigKey home "gap" (Toml.Integer 3)
        prepared <- txOf =<< answer home ["preparetx", fixedTo (externalAddr 4) "0.0002", "--fee-rate", "10"] []
        txInfoPastGap prepared `shouldBe` [PastGap (legacyPath (Deriv :/ idx 0 :/ idx 4)) (Just (Deriv :/ idx 0 :/ idx 0)) 3]

    -- The input asks for the sighash ALL, 1. Another signer left it a
    -- signature that ends with 2, NONE, under the key of another wallet.
    -- The format has a finalizer leave such an input as it is, so the
    -- signature of hw would never make it final.
    it "refuses a file whose input has a signature of another sighash than the input asks for" $
      withHome $ \home -> do
        newTestPortfolio home
        psbt <- psbtOnBitcoin unsignedPayment
        let other = forceRight (decodeSerial (hexBytes "02b31089d88f43ba74b787dad983c54486772e2d5c7b432e1bbf16591d698912c8")) :: PublicKey
            ofNone = hexBytes "3044022074f111ce88a136dea1259050e9a564a9a021d07e5bc9e35710f4768da5b1b9a502200fbdf1799186f1bb53be566c1f529be81f44d4c461521d9ef5f1495a951f24b702"
        BS.writeFile (home </> "stray.psbt") (encodePsbt (Psbt psbt.version psbt.unsignedTx psbt.globals (insertPartialSignature other ofNone <$> psbt.inputs) psbt.outputs))
        run <- hw home ["signtx", "--input", home </> "stray.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed "Input 0: a signature of the input does not use the sighash type 1"
        run `shouldNotSatisfy` askedMnemonic

    -- The coin of 50000 is paid whole to the other wallet
    it "refuses a file whose outputs take the whole of its coins" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "no-fee.psbt") unsignedPayment {txSignDataTx = spendingTx [(txHash payment, 0)] [(otherAddr 0, 50000)]}
        run <- hw home ["signtx", "--input", home </> "no-fee.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed "The transaction pays no fee"
        run `shouldNotSatisfy` askedMnemonic

    -- The input of the wallet has a final script of no bytes, or a final
    -- witness of no item. hw reads it as unsigned, and the file would keep
    -- that field in place of the signature of hw.
    it "refuses a file whose input is marked final and carries no signature" $
      withHome $ \home -> do
        newTestPortfolio home
        psbt <- psbtOnBitcoin unsignedPayment
        forM_ [insertFinalScriptSig BS.empty, insertFinalScriptWitness []] $ \markedFinal -> do
          BS.writeFile (home </> "final.psbt") (encodePsbt (Psbt psbt.version psbt.unsignedTx psbt.globals (markedFinal <$> psbt.inputs) psbt.outputs))
          run <- hw home ["signtx", "--input", home </> "final.psbt", "--output", home </> "signed.psbt"] seedOnce
          run `shouldSatisfy` printed "Input 0 is final in the file and carries no signature"
          run `shouldNotSatisfy` askedMnemonic

    it "refuses a file whose input of another signer carries a script that does not sign its coin" $
      withHome $ \home -> do
        newTestPortfolio home
        let tx = sharedPayment.txSignDataTx
            theirs = [TxIn input.outpoint (if i == 1 then "a signature of the other signer" else input.script) input.sequence | (i, input) <- zip [0 :: Int ..] tx.inputs]
        writeTxFile (home </> "shared.psbt") sharedPayment {txSignDataTx = Tx tx.version theirs tx.outputs tx.witness tx.locktime}
        run <- hw home ["signtx", "--input", home </> "shared.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed "Invalid signature for input 1 (1LoVGDgRs9hTfTNJNuXKSpywcbdvwRXpmK)"
        run `shouldNotSatisfy` askedMnemonic

    -- With NONE and ANYONECANPAY, the signature of the other signer signs
    -- its own input and no output: anyone could take it into another
    -- transaction once this one is out
    it "refuses a file whose input of another signer is signed with another sighash than ALL" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "shared.psbt") (sharedPaymentSignedWith (setAnyoneCanPay sigHashNone))
        run <- hw home ["signtx", "--input", home </> "shared.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed "The signature of input 1 (1LoVGDgRs9hTfTNJNuXKSpywcbdvwRXpmK) has the sighash NONE|ANYONECANPAY, not ALL"
        run `shouldNotSatisfy` askedMnemonic

    it "refuses a file whose Taproot input of another signer is signed with another sighash than ALL" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "shared.psbt") (paymentWithTaprootSignedWith (setAnyoneCanPay sigHashNone))
        run <- hw home ["signtx", "--input", home </> "shared.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed "The signature of input 1 (bc1p8zl0j9e73592k9n6ftz4keyq24dq8djqd3rkcrepu2fw6zeryyjs8zz3ev) has the sighash NONE|ANYONECANPAY, not ALL"
        run `shouldNotSatisfy` askedMnemonic

    -- The default sighash of Taproot signs the whole transaction
    it "signs a file whose Taproot input of another signer is signed with the default sighash" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "shared.psbt") (paymentWithTaprootSignedWith sigHashDefault)
        run <- hw home ["signtx", "--input", home </> "shared.psbt", "--output", home </> "signed.psbt"] seedOnce
        runExit run `shouldBe` ExitSuccess
        (isSigned . txSignDataTx . txFileData <$> readTxFile (home </> "signed.psbt")) `shouldReturn` True

    -- Another transaction spends the coin of the payment, and the sync
    -- sees it. broadcast would refuse the payment once it is signed.
    it "refuses a pending transaction in conflict, with the command that deletes it" $
      withChain paidChain $ \home chain -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
            short = Text.pack (take 8 nosig)
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        _ <- hw home ["sync"] []
        run <- hw home ["signtx", nosig] seedOnce
        run `shouldSatisfy` printedSentence ("The transaction " <> short <> " is in conflict: a coin it spends was spent by another transaction, or is gone. It can no longer be sent: delete it with deletetx " <> short)
        run `shouldNotSatisfy` askedMnemonic

    it "refuses the file of a pending transaction in conflict the same way" $
      withChain paidChain $ \home chain -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        _ <- answer home ["exporttx", nosig, home </> "payment.psbt"] []
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
            short = Text.pack (take 8 nosig)
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        _ <- hw home ["sync"] []
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printedSentence ("The transaction " <> short <> " is in conflict: a coin it spends was spent by another transaction, or is gone. It can no longer be sent: delete it with deletetx " <> short)
        run `shouldNotSatisfy` askedMnemonic

    -- The file was written before the payment was signed and sent. The
    -- store was away for the sync that follows the sending, so the
    -- payment is still pending.
    it "refuses the unsigned file of a transaction sent already" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        _ <- answer home ["exporttx", nosig, home </> "payment.psbt"] []
        _ <- answer home ["signtx", nosig] seedOnce
        _ <- answer home ["broadcast", nosig, "--yes"] []
        run <- hw home ["signtx", "--input", home </> "payment.psbt", "--output", home </> "signed.psbt"] seedOnce
        run `shouldSatisfy` printed "The transaction was sent already: there is nothing left to sign"
        run `shouldNotSatisfy` askedMnemonic

    -- 60000 from the coin of 50000
    it "says that a file pays more than its coins hold, as show does" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "over.psbt") unsignedPayment {txSignDataTx = spendingTx [(txHash payment, 0)] [(otherAddr 0, 60000)]}
        run <- hw home ["signtx", "--input", home </> "over.psbt", "--output", home </> "signed.psbt"] seedOnce
        shown <- hw home ["show", home </> "over.psbt"] []
        run `shouldSatisfy` printed "Fee is negative"
        shown `shouldSatisfy` printed "Fee is negative"
        run `shouldNotSatisfy` askedMnemonic

    it "importtx says so too" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "over.psbt") unsignedPayment {txSignDataTx = spendingTx [(txHash payment, 0)] [(otherAddr 0, 60000)]}
        (errorOf <$> hwJson home ["importtx", home </> "over.psbt"] []) `shouldReturn` Right "Fee is negative"

    -- The coin of 50000 pays 40000 to another wallet, and an output of
    -- data, OP_RETURN, that pays no address: no portfolio reads the file
    it "says that a file of the wallet has an output that pays no address, as show does" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "data.psbt") unsignedPayment {txSignDataTx = paymentWithData}
        (errorOf <$> hwJson home ["signtx", "--input", home </> "data.psbt", "--output", home </> "signed.psbt"] seedOnce)
          `shouldReturn` Right "There are non-standard outputs in the transaction"

    it "importtx says that a file of the wallet has an output that pays no address" $
      withHome $ \home -> do
        newTestPortfolio home
        writeTxFile (home </> "data.psbt") unsignedPayment {txSignDataTx = paymentWithData}
        (errorOf <$> hwJson home ["importtx", home </> "data.psbt"] []) `shouldReturn` Right "There are non-standard outputs in the transaction"

  -- The keys would be typed for nothing
  describe "signsweep, before it asks for the private keys," $ do
    -- The coin of the key, 30000, is paid whole to another wallet
    it "refuses a file whose outputs take the whole of its coins" $
      withHome $ \home -> do
        writeTxFile (home </> "sweep.psbt") (TxSignData (spendingTx [(txHash oldCoin, 0)] [(otherAddr 0, 30000)]) [oldCoin] [] [] Nothing Nothing [] noLabel)
        run <- hw home ["signsweep", "--input", home </> "sweep.psbt", "--output", home </> "signed.psbt", "--key-file", "-"] [wikiKeyWif]
        run `shouldSatisfy` printed "The transaction pays no fee"
        runErr run `shouldNotSatisfy` Text.isInfixOf "Private keys"

    -- The coin of the key and a coin of 30000 at a Taproot address, swept
    -- together to another wallet: 50000, so 10000 of fee. No private key
    -- of a sweep signs the Taproot coin.
    it "refuses a file that spends a coin of a Taproot address, by its input" $
      withHome $ \home -> do
        let funding = fundingTx 7 [(wikiAddr, 30000), (taprootExternalAddr 0, 30000)]
            tx = spendingTx [(txHash funding, 0), (txHash funding, 1)] [(otherAddr 0, 50000)]
        writeOtherWalletTxFile (home </> "sweep.psbt") (TxSignData tx [funding] [] [] Nothing Nothing [] noLabel)
        run <- hw home ["signsweep", "--input", home </> "sweep.psbt", "--output", home </> "signed.psbt"] []
        run `shouldSatisfy` printedSentence "Error: hw cannot sign input 1 (bc1p8zl0j9e73592k9n6ftz4keyq24dq8djqd3rkcrepu2fw6zeryyjs8zz3ev). A sweep takes the coins of legacy, native SegWit and nested SegWit addresses, which one private key signs"
        runErr run `shouldNotSatisfy` Text.isInfixOf "Private keys"

{- Sending -}

confirmationSpec :: Spec
confirmationSpec =
  describe "broadcast, before it sends" $ do
    -- On stderr, which keeps the answer clean: the payment of 20000 to
    -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU
    it "shows the transaction on stderr and asks whether to send it" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig] ["y"]
        runErr run `shouldSatisfy` Text.isInfixOf "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"
        runErr run `shouldSatisfy` Text.isInfixOf sendQuestion

    -- The payment is from the bip44 account of portfolio0 on btc, as show
    -- shows it
    it "names the portfolio, the network and the types of the transaction it shows" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig] ["n"]
        runErr run `shouldSatisfy` Text.isInfixOf "\n  Portfolio: portfolio0\n  Network  : btc\n  Types    : bip44\n"

    -- The payment is of portfolio0, and portfolio1 is active when it is
    -- sent
    it "says the portfolio of the transaction it shows is not the active one, when another one is active" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        newTestPortfolio home
        switchTo home 0 1
        run <- hw home ["broadcast", nosig] ["n"]
        runErr run `shouldSatisfy` Text.isInfixOf "\n  Portfolio: portfolio0, not the active portfolio1\n"

    -- The payment of 20000 at 10 satoshis a byte, with 2260 of fee: 22260
    -- leave the portfolio. The wallet deleted it after writing its file,
    -- as a second computer with the same wallet never held it.
    it "shows a payment of the wallet read from a file that it does not hold as its portfolio sees it" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", home </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer home ["deletetx", nosig, "--yes"] []
        _ <- answer home ["signtx", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"] seedOnce
        run <- hw home ["broadcast", "--input", home </> "signed.psbt"] ["n"]
        let shown = Text.lines (runErr run)
        take 1 shown `shouldBe` ["from a file        Outgoing     -0.00022260 btc  signed, not sent, 10 sat/vB"]
        filter (\l -> any (`Text.isPrefixOf` l) ["  Portfolio", "  From", "  To", "  Change"]) shown
          `shouldBe` [ "  Portfolio: portfolio0",
                       "  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc",
                       "  Change   : 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn  0.00027740 btc  bip44/1/0",
                       "  From     : 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj  0.00050000 btc  bip44/0/0"
                     ]

    it "sends it when the user answers yes, the --json answer kept clean" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        sent <- txOf =<< answer home ["broadcast", nosig] ["y"]
        pendingState sent `shouldBe` Just (True, True)
        published <- inMempool <$> readIORef chain
        (spendsAndPays <$> published) `shouldBe` [paymentSent]

    -- The user read the transaction above the question. The payment of
    -- 20000 with 2260 of fee leaves 27740 of the coin of 50000 as change,
    -- which the wallet can spend unconfirmed, since it made the payment.
    it "answers a yes with the txid of the transaction it sent, not with the transaction again" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig] ["y"]
        txid <- txidOf =<< latestTx home
        Text.lines (runOut run)
          `shouldBe` [ "Sent, txid " <> Text.pack txid,
                       "",
                       "portfolio0  btc",
                       "  total 0.00027740 btc, spendable 0.00027740 btc, 1 coin"
                     ]

    it "answers a yes to the transaction of a file with its txid too" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        run <- hw online ["broadcast", "--input", signer </> "signed.psbt"] ["y"]
        txid <- txidOf =<< latestTx online
        take 1 (Text.lines (runOut run)) `shouldBe` ["Sent, txid " <> Text.pack txid]

    it "sends nothing when the user answers anything else, and keeps the transaction as it was" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        (errorOf <$> hwJson home ["broadcast", nosig] ["n"]) `shouldReturn` Right "The transaction was not sent"
        (inMempool <$> readIORef chain) `shouldReturn` []
        onePendingState home `shouldReturn` Just (True, False)

    -- The file of the signer takes the place of the unsigned version before
    -- the question: the answer no undoes it
    it "keeps the unsigned version of a file signed offline that the user does not send" $
      withHome $ \signer -> withChain paidChain $ \online chain -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        (errorOf <$> hwJson online ["broadcast", "--input", signer </> "signed.psbt"] ["no"]) `shouldReturn` Right "The transaction was not sent"
        (inMempool <$> readIORef chain) `shouldReturn` []
        onePendingState online `shouldReturn` Just (False, False)

    it "sends without asking with --yes" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig, "--yes"] []
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldNotSatisfy` Text.isInfixOf sendQuestion
        (spendsAndPays <$>) . inMempool <$> readIORef chain `shouldReturn` [paymentSent]

    -- Nothing showed the transaction before the sending, so the answer
    -- does: the payment of 20000 to 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU,
    -- with 2260 of fee
    it "answers with the transaction, marked as sent, with --yes" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig, "--yes"] []
        runOut run `shouldSatisfy` Text.isInfixOf "  Outgoing     -0.00022260 btc  sent, 10 sat/vB\n"
        runOut run `shouldSatisfy` Text.isInfixOf "\n  To       : 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU  0.00020000 btc\n"

    it "shows the transaction once with --yes, in its answer" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig, "--yes"] []
        runErr run `shouldNotSatisfy` Text.isInfixOf "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"

    -- A script without --yes has nothing to answer with
    it "sends nothing when the input ends before the answer" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        (errorOf <$> hwJson home ["broadcast", nosig] []) `shouldReturn` Right "Cancelled: the input ended before the answer. In a script, --yes answers this question."
        (inMempool <$> readIORef chain) `shouldReturn` []

-- | What broadcast does with a transaction the store does not publish, and
-- with one that needs no sending. A haskoin-store says why when it can
-- tell that no node will take the transaction, refuses a request when it
-- is too busy, and answers a server error when its node gave no answer:
-- the node may then have the transaction.
notPublishedSpec :: Spec
notPublishedSpec = do
  -- What broadcast adds to the failure of a sending the user agreed to:
  -- that the transaction is signed and kept, and the two commands that
  -- take it from there, each with the short id of its txid, its first 8
  -- digits
  let keptNote txid =
        ". The transaction is signed and stays pending: broadcast "
          <> Text.pack (shortOf txid)
          <> " sends it again, and deletetx "
          <> Text.pack (shortOf txid)
          <> " deletes it and frees its coins"
  -- The wallet holds the payment of 20000 as pending, signed and not
  -- sent: it spends the coin of 50000. The file is another payment of the
  -- wallet from that coin, 40000 to another wallet, which the wallet
  -- does not hold. The network keeps one transaction for a coin.
  describe "A file that spends the coin of a pending payment" $ do
    let withRivalFile home = do
          nosig <- paymentSigned home
          short <- shortOf <$> (txidOf =<< onePendingTx home)
          writeTxFile (home </> "rival.psbt") signedPayment
          return (nosig, short)
        spendsAlready short = Text.pack ("This transaction spends the coin " <> shortCoinArg payment 0 <> ", which the pending transaction " <> short <> " spends already: once this one is sent, " <> short <> " can no longer be sent.")
        wordsOf = Text.unwords . Text.words
        conflictedOf info = case txInfoStatus info of
          Pending status -> pendingConflicted status
          OnChain _ -> False

    it "is shown by broadcast with the pending payment and the coin, before the question" $
      withChain paidChain $ \home _ -> do
        (_, short) <- withRivalFile home
        run <- hw home ["broadcast", "--input", home </> "rival.psbt"] ["n"]
        wordsOf (fst (Text.breakOn sendQuestion (runErr run)))
          `shouldSatisfy` Text.isInfixOf ("Warning : " <> spendsAlready short)

    -- --yes shows no transaction before it sends
    it "is sent by broadcast --yes after the same warning on stderr" $
      withChain paidChain $ \home chain -> do
        (_, short) <- withRivalFile home
        run <- hw home ["broadcast", "--input", home </> "rival.psbt", "--yes"] []
        wordsOf (runErr run) `shouldSatisfy` Text.isInfixOf ("Warning: " <> spendsAlready short)
        (map txHash . inMempool <$> readIORef chain) `shouldReturn` [txHash (txSignDataTx signedPayment)]

    it "is shown by signtx with the same warning, before the mnemonic" $
      withChain paidChain $ \home _ -> do
        (_, short) <- withRivalFile home
        writeTxFile (home </> "unsigned.psbt") unsignedPayment
        run <- hw home ["signtx", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"] seedOnce
        wordsOf (shownBeforeMnemonic run) `shouldSatisfy` Text.isInfixOf ("Warning : " <> spendsAlready short)

    it "is shown by show with the pending payment as its rival" $
      withChain paidChain $ \home _ -> do
        (_, short) <- withRivalFile home
        shown <- txOf =<< answer home ["show", home </> "rival.psbt"] []
        [(rivalCoin rival, rivalCoinInWallet rival, take 8 (Text.unpack (txHashToHex (rivalTx rival))), rivalPortfolio rival, rivalHold rival, rivalSent rival) | rival <- txInfoRivals shown]
          `shouldBe` [(OutPoint (txHash payment) 0, True, short, Nothing, SpendsCoin, False)]

    it "has no warning when it is the file of the pending payment itself" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        _ <- answer home ["signtx", nosig, "--output", home </> "held.psbt"] seedOnce
        run <- hw home ["broadcast", "--input", home </> "held.psbt"] ["n"]
        runErr run `shouldSatisfy` Text.isInfixOf sendQuestion
        runErr run `shouldSatisfy` (not . Text.isInfixOf "Warning")

    -- The sync after the sending fails, so no sync marks the pending
    -- payment. Sent then, it would be a rival of the file on the network,
    -- with no word that the two spend one coin.
    it "leaves the pending payment in conflict once it is sent, also when the sync that follows fails" $
      withChainAwayAfterSending paidChain $ \home _ -> do
        (nosig, short) <- withRivalFile home
        _ <- hwJson home ["broadcast", "--input", home </> "rival.psbt", "--yes"] []
        (conflictedOf <$> onePendingTx home) `shouldReturn` True
        (errorOf <$> hwJson home ["broadcast", nosig, "--yes"] [])
          `shouldReturn` Right (Text.pack ("The transaction " <> short <> " is in conflict: a coin it spends was spent by another transaction, or is gone. It can no longer be sent: delete it with deletetx " <> short))

  describe "broadcast of a transaction the store says no node would take" $ do
    it "fails with what the store said, then with what the wallet keeps and what to do with it" $
      withChainNotPublishing (NotPublished "bad-txns-inputs-missingorspent") paidChain $ \home _ -> do
        nosig <- paymentSigned home
        failure <- errorOf <$> hwJson home ["broadcast", nosig, "--yes"] []
        txid <- txidOf =<< onePendingTx home
        failure `shouldSatisfy` either (const False) (Text.isSuffixOf (" refused the transaction: \"bad-txns-inputs-missingorspent\"" <> keptNote txid))

    -- A node chooses the reason it refuses a transaction, and the store
    -- passes it on. A line break of it would start a line of its own, in
    -- the voice of hw.
    it "keeps a reason with a line break inside the paragraph of the error, with the line break written out" $
      withChainNotPublishing (NotPublished "x\nSent, txid 00") paidChain $ \home _ -> do
        nosig <- paymentSigned home
        run <- hw home ["broadcast", nosig, "--yes"] []
        filter (Text.isPrefixOf "Sent") (Text.lines (runOut run)) `shouldBe` []
        map (Text.take 6) (Text.lines (unwrappedParagraphs (runOut run))) `shouldBe` ["Error:"]
        unwrapped (runOut run) `shouldSatisfy` Text.isInfixOf "refused the transaction: \"x\\nSent, txid 00\". The transaction is signed"

    -- Signed, and not online: the user can send it again, or delete it
    it "leaves the transaction signed, and not marked as sent" $
      withChainNotPublishing (NotPublished "bad-txns-inputs-missingorspent") paidChain $ \home _ -> do
        nosig <- paymentSigned home
        _ <- hwJson home ["broadcast", nosig, "--yes"] []
        onePendingState home `shouldReturn` Just (True, False)

  describe "broadcast of a transaction that a store too busy did not take" $ do
    it "fails, and says that the store is busy, then what the wallet keeps" $
      withChainNotPublishing (PublishFailed "the store is busy") paidChain $ \home _ -> do
        nosig <- paymentSigned home
        failure <- errorOf <$> hwJson home ["broadcast", nosig, "--yes"] []
        txid <- txidOf =<< onePendingTx home
        failure `shouldSatisfy` either (const False) (Text.isSuffixOf (" is busy: wait, then try again" <> keptNote txid))

    it "leaves the transaction signed, and not marked as sent" $
      withChainNotPublishing (PublishFailed "the store is busy") paidChain $ \home _ -> do
        nosig <- paymentSigned home
        _ <- hwJson home ["broadcast", nosig, "--yes"] []
        onePendingState home `shouldReturn` Just (True, False)

  -- The request went, and the store answers a server error: its node
  -- gave it no answer, and may have the payment. A user who read "not
  -- sent" there paid again from another coin, or deleted the payment.
  describe "broadcast of a transaction that the store may have taken, with no answer that says so" $ do
    let unanswered = withChainNotPublishing (MaybePublished "the node gave no answer") paidChain
        mayBeHanded = " failed while it handed the transaction to its node. The transaction may have been handed to the network all the same"
        mayConfirm = ". It may still be confirmed, so do not pay again"
        sentNote txid = ". The transaction stays pending as sent: sync looks for it and sends it again, and deletetx " <> Text.pack (shortOf txid) <> " gives it up"

    it "fails with what the store answered, says that the payment may still be confirmed and not to pay again, and that it stays pending as sent" $
      unanswered $ \home _ -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        failure <- errorOf <$> hwJson home ["broadcast", nosig, "--yes"] []
        failure `shouldSatisfy` either (const False) (Text.isSuffixOf (mayBeHanded <> mayConfirm <> sentNote txid))

    -- 20000 paid and 2260 of fee
    it "leaves a payment that pendingtxs lists as sent" $
      unanswered $ \home _ -> do
        nosig <- paymentSigned home
        _ <- hwJson home ["broadcast", nosig, "--yes"] []
        run <- hw home ["pendingtxs"] []
        run `shouldSatisfy` printed "-0.00022260 btc  sent, 10 sat/vB"

    -- The payment of a file that another computer of the wallet prepared
    it "keeps as pending and sent a payment of the wallet read from a file, which the wallet did not hold" $
      unanswered $ \home _ -> do
        synced home
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        _ <- hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []
        onePendingState home `shouldReturn` Just (True, True)

    -- The home has no portfolio: the transaction is of nobody here
    it "says of a file of no portfolio that the transaction may still be confirmed, and that the wallet does not hold it" $
      unanswered $ \home _ -> do
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        failure <- errorOf <$> hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []
        failure `shouldSatisfy` either (const False) (Text.isSuffixOf (mayBeHanded <> mayConfirm <> ". The wallet does not hold this transaction, and its file is not changed: broadcast --input sends it again"))

  -- The home is synced and holds the payment, then its configuration
  -- names a store that refuses every connection. Nothing is lost: the
  -- failure says so, in the words send uses.
  describe "broadcast when the store cannot be reached" $ do
    let unreachable home = setConfigKey home "host-btc" "http://127.0.0.1:1/"
        awayFailure = "The store at http://127.0.0.1:1/ could not be reached: the connection failed"

    it "says that the transaction stays signed and pending, and which commands send it again or delete it" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        unreachable home
        (errorOf <$> hwJson home ["broadcast", nosig, "--yes"] []) `shouldReturn` Right (awayFailure <> keptNote txid)

    it "says the same after a yes to its question" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        unreachable home
        (errorOf <$> hwJson home ["broadcast", nosig] ["y"]) `shouldReturn` Right (awayFailure <> keptNote txid)

    -- The failure of a proxy in front of a store ends with a full stop,
    -- and what the wallet keeps starts with one
    it "puts one full stop between a failure that ends with one and what the wallet keeps" $
      withChain paidChain $ \home _ -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        withServerRefusing 502 "<html><body><h1>502 Bad Gateway</h1></body></html>" $ \url -> do
          useStoreOf ["btc"] home url
          failure <- errorOf <$> hwJson home ["broadcast", nosig, "--yes"] []
          failure `shouldSatisfy` either (const False) (Text.isSuffixOf (": try again later" <> keptNote txid))

    -- The wallet held the unsigned version. The user agreed to the
    -- sending, so the signed version of the file stays: broadcast by its
    -- id sends it once the store is back.
    it "keeps the signed version of a file signed offline, and says that the transaction stays signed and pending" $
      withHome $ \signer -> withChain paidChain $ \online _ -> do
        signerAndOnline signer online
        _ <- answer online ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", online </> "unsigned.psbt", "--fee-rate", "10"] []
        _ <- answer signer ["signtx", "--input", online </> "unsigned.psbt", "--output", signer </> "signed.psbt"] seedOnce
        unreachable online
        failure <- errorOf <$> hwJson online ["broadcast", "--input", signer </> "signed.psbt", "--yes"] []
        onePendingState online `shouldReturn` Just (True, False)
        txid <- txidOf =<< onePendingTx online
        failure `shouldBe` Right (awayFailure <> keptNote txid)

    -- A refusal before the user agreed keeps nothing of the file: the
    -- transaction is not signed, and the failure does not say that it is
    it "says nothing of a signed transaction when it refuses one that is not signed" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        unreachable home
        (errorOf <$> hwJson home ["broadcast", nosig, "--yes"] []) `shouldReturn` Right "The transaction is not signed"

    -- The wallet does not hold the payment of the file: nothing of it is
    -- kept, and the file is what sends it again
    it "says of a file the wallet does not hold that the file is not changed, and that the same command sends it again" $
      withChain paidChain $ \home _ -> do
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        unreachable home
        (errorOf <$> hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] [])
          `shouldReturn` Right (awayFailure <> ". The wallet does not hold this transaction, and its file is not changed: broadcast --input sends it again")

    -- The failure ends with the command that sets a server, on a line of
    -- its own: what follows it is a sentence of its own, on the next line
    it "says what the wallet keeps on the line after a command that ends the failure" $
      withChain paidChain $ \home _ -> do
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        setConfigKey home "host-btc" "offline"
        (errorOf <$> hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] [])
          `shouldReturn` Right "The network btc has no server to ask about its chain. To set one, give the address of a haskoin-store of btc:\n  hw setconfig --host btc=URL\nThe wallet does not hold this transaction, and its file is not changed: broadcast --input sends it again"

  -- The store takes the payment and never lists it. Its node may hold the
  -- payment, or may have refused it and said nothing: the network may
  -- have it. A user who read "not sent" there paid again from another
  -- coin, and the recipient was paid twice.
  describe "broadcast when the store took the transaction and does not list it" $ do
    let notListed = "The transaction was handed to the network but the store has not seen it after 10 seconds"
        mayConfirm = ". It may still be confirmed, so do not pay again"
        sentNote txid = ". The transaction stays pending as sent: sync looks for it and sends it again, and deletetx " <> Text.pack (shortOf txid) <> " gives it up"

    it "fails, says that the payment may still be confirmed and not to pay again, and that it stays pending as sent" $
      withChainNotListing paidChain $ \home _ -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        (errorOf <$> hwJson home ["broadcast", nosig, "--yes"] []) `shouldReturn` Right (notListed <> mayConfirm <> sentNote txid)

    -- 20000 paid and 2260 of fee
    it "leaves a payment that pendingtxs lists as sent" $
      withChainNotListing paidChain $ \home _ -> do
        nosig <- paymentSigned home
        _ <- hwJson home ["broadcast", nosig, "--yes"] []
        run <- hw home ["pendingtxs"] []
        run `shouldSatisfy` printed "-0.00022260 btc  sent, 10 sat/vB"

    -- The payment of a file that another computer of the wallet prepared.
    -- Nothing held its coin here: it is now pending, and holds it.
    it "keeps as pending and sent a payment of the wallet read from a file, which the wallet did not hold" $
      withChainNotListing paidChain $ \home _ -> do
        synced home
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        _ <- hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] []
        onePendingState home `shouldReturn` Just (True, True)

    it "says of such a file that the payment may still be confirmed, and that it stays pending as sent" $
      withChainNotListing paidChain $ \home _ -> do
        synced home
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        (errorOf <$> hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] [])
          `shouldReturn` Right (notListed <> mayConfirm <> sentNote (Text.unpack (txHashToHex (txHash (txSignDataTx signedPayment)))))

    -- The home has no portfolio: the transaction is of nobody here
    it "says of a file of no portfolio that the transaction may still be confirmed, and that the wallet does not hold it" $
      withChainNotListing paidChain $ \home _ -> do
        writeOtherWalletTxFile (home </> "payment.psbt") signedPayment
        (errorOf <$> hwJson home ["broadcast", "--input", home </> "payment.psbt", "--yes"] [])
          `shouldReturn` Right (notListed <> mayConfirm <> ". The wallet does not hold this transaction, and its file is not changed: broadcast --input sends it again")

  -- Another transaction spends the coin of the signed payment, and the
  -- sync sees it: the payment is in conflict
  describe "broadcast of a payment in conflict" $ do
    it "is refused at once, with the command that deletes it" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        _ <- hw home ["sync"] []
        (errorOf <$> hwJson home ["broadcast", nosig, "--yes"] [])
          `shouldReturn` Right
            ( "The transaction "
                <> Text.pack (take 8 txid)
                <> " is in conflict: a coin it spends was spent by another transaction, or is gone. It can no longer be sent: delete it with deletetx "
                <> Text.pack (take 8 txid)
            )

    -- The mempool holds the other transaction alone
    it "sends nothing to the store" $
      withChain paidChain $ \home chain -> do
        nosig <- paymentSigned home
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        _ <- hw home ["sync"] []
        _ <- hwJson home ["broadcast", nosig, "--yes"] []
        (map txHash . inMempool <$> readIORef chain) `shouldReturn` [txHash other]

  describe "broadcast of a payment that a sync has seen on the network" $ do
    -- The payment is in the history now, and no longer pending: the user
    -- who names it is told so, rather than that no transaction has its id
    it "says the payment was sent already, and where to look" $
      withChain paidChain $ \home _ -> do
        txid <- sentPayment home
        _ <- answer home ["sync"] []
        (errorOf <$> hwJson home ["broadcast", txid, "--yes"] [])
          `shouldReturn` Right
            ( "The transaction "
                <> Text.pack txid
                <> " is not pending: it was sent, and a sync has seen it on the network, so there is nothing to send."
                <> " txs shows where it stands. A payment of Bitcoin that stays unconfirmed is replaced with bumpfee"
            )

    it "sends nothing more to the store" $
      withChain paidChain $ \home chain -> do
        txid <- sentPayment home
        _ <- answer home ["sync"] []
        _ <- hwJson home ["broadcast", txid, "--yes"] []
        (length . inMempool <$> readIORef chain) `shouldReturn` 1

    -- The file of the payment, written while it was signed and pending,
    -- gets the answer its txid gets. The store would take it again and say
    -- nothing, and "Sent" would tell that the payment left now.
    it "says so for the file of the payment too, which names it by its short id" $
      withChain paidChain $ \home _ -> do
        let file = home </> "signed.psbt"
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, file] []
        txid <- txidOf =<< txOf =<< answer home ["broadcast", nosig, "--yes"] []
        _ <- answer home ["sync"] []
        (errorOf <$> hwJson home ["broadcast", "--input", file, "--yes"] [])
          `shouldReturn` Right
            ( "The transaction "
                <> Text.pack (take 8 txid)
                <> " is not pending: it was sent, and a sync has seen it on the network, so there is nothing to send."
                <> " txs shows where it stands. A payment of Bitcoin that stays unconfirmed is replaced with bumpfee"
            )

    it "sends nothing more to the store for the file of the payment" $
      withChain paidChain $ \home chain -> do
        let file = home </> "signed.psbt"
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, file] []
        _ <- answer home ["broadcast", nosig, "--yes"] []
        _ <- answer home ["sync"] []
        _ <- hwJson home ["broadcast", "--input", file, "--yes"] []
        (length . inMempool <$> readIORef chain) `shouldReturn` 1

    -- The network forgets the payment, as a node does with one that stays
    -- unconfirmed too long. The next sync makes it pending again and
    -- sends it again, and the network forgets it once more. broadcast
    -- then sends it, as it sends any pending transaction that was sent.
    it "sends a payment that is pending again since the network dropped it, named by its txid" $
      withChain paidChain $ \home chain -> do
        txid <- forgottenPayment home chain
        _ <- answer home ["sync"] []
        modifyIORef chain withoutMempool
        run <- hw home ["broadcast", txid, "--yes"] []
        (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
        (map txidArg . inMempool <$> readIORef chain) `shouldReturn` [txid]

    it "sends the file of a payment that is pending again since the network dropped it" $
      withChain paidChain $ \home chain -> do
        let file = home </> "signed.psbt"
        nosig <- paymentSigned home
        _ <- answer home ["exporttx", nosig, file] []
        _ <- answer home ["broadcast", nosig, "--yes"] []
        _ <- answer home ["sync"] []
        modifyIORef chain withoutMempool
        _ <- answer home ["sync"] []
        modifyIORef chain withoutMempool
        run <- hw home ["broadcast", "--input", file, "--yes"] []
        (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
        (length . inMempool <$> readIORef chain) `shouldReturn` 1

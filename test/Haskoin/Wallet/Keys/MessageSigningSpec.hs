{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Haskoin.Wallet.Keys.MessageSigningSpec where

import Control.Monad (forM_, unless)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import Data.Bytewise.Json (FromJSON (..), withObject, (.!=), (.:), (.:?))
import Data.Char (isAscii)
import Data.List (sort)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word8)
import Haskoin
import Haskoin.Util.Arbitrary (arbitraryPrivateKey)
import Haskoin.Wallet.Arbitrary (arbitraryText)
import Haskoin.Wallet.Keys.MessageSigning
import Haskoin.Wallet.Network (AnyNetwork (..), HwNetwork)
import Haskoin.Wallet.TestUtils
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (choose, forAll, (==>))

-- The test vectors live in JSON files in this directory (see the README.md
-- file there for the format and the origin of the vectors). Every .json file
-- is loaded, so new vectors can be added without changing this module.
vectorDir :: FilePath
vectorDir = "test/data/message-signing"

spec :: Spec
spec = do
  files <- runIO $ loadVectorFiles vectorDir
  describe "Message signing test vectors" $ do
    forM_ files $ vectorFileSpec vectorCount fileProblems
    -- Counted apart from hw: 332 vectors, as verify_vectors.py finds them
    vectorCountsSpec vectorCount [("bitcoin-core.json", 8), ("bitcoinjs-message.json", 18), ("edge-cases.json", 54), ("electrum.json", 10), ("hw-regression.json", 10), ("python-bitcoinlib.json", 200), ("trezor.json", 32)] files
    coverageSpec files
  verifySpec
  writtenKeysSpec
  signingWarningsSpec
  blockSpec
  propertiesSpec

{- Vector files -}

data VectorFile = VectorFile
  { fileHashVectors :: ![HashVector],
    fileVectors :: ![Vector],
    fileRejected :: ![Rejected],
    fileVerification :: ![Verification]
  }

instance FromJSON VectorFile where
  parseJSON =
    withObject "VectorFile" $ \o ->
      VectorFile
        <$> o .:? "hashVectors" .!= []
        <*> o .:? "vectors" .!= []
        <*> o .:? "rejected" .!= []
        <*> o .:? "verification" .!= []

data HashVector = HashVector
  { hashName :: !Text,
    hashMessage :: !Text,
    hashUtf8Hex :: !(Maybe Text),
    hashExpected :: !Text
  }

instance FromJSON HashVector where
  parseJSON =
    withObject "HashVector" $ \o ->
      HashVector
        <$> o .: "name"
        <*> o .: "message"
        <*> o .:? "messageUtf8Hex"
        <*> o .: "messageHash"

-- | What a vector expects from hw's signature
data Expect
  = -- | hw must produce exactly the signature of the vector
    ExpectMatch
  | -- | The signature was made with a different nonce. It must be a valid
    -- signature of hw's message hash by the key.
    ExpectVerify
  | -- | The source signs different bytes, so hw must produce a different
    -- signature
    ExpectDiffer
  deriving (Eq)

data Vector = Vector
  { vecName :: !Text,
    vecNetwork :: !AnyNetwork,
    vecKey :: !KeySpec,
    vecAddress :: !Text,
    vecMessage :: !Text,
    vecUtf8Hex :: !(Maybe Text),
    vecHash :: !(Maybe Text),
    vecSignature :: !Text,
    vecExpect :: !Expect,
    -- | Expected signmsg warnings. An absent field means no warnings.
    vecWarnings :: ![Text]
  }

instance FromJSON Vector where
  parseJSON =
    withObject "Vector" $ \o -> do
      net <- parseNetwork =<< o .: "network"
      message <- o .: "message"
      rep <- o .:? "messageRepeat" .!= 1
      expect <-
        (o .:? "expect" .!= "match") >>= \case
          "match" -> return ExpectMatch
          "verify" -> return ExpectVerify
          "differ" -> return ExpectDiffer
          e -> fail $ "Invalid expect value: " <> Text.unpack e
      Vector
        <$> o .: "name"
        <*> pure net
        <*> o .: "key"
        <*> o .: "address"
        <*> pure (Text.replicate rep message)
        <*> o .:? "messageUtf8Hex"
        <*> o .:? "messageHash"
        <*> o .: "signature"
        <*> pure expect
        <*> o .:? "warnings" .!= []

-- | A key and an address that signMessage must refuse to sign for
data Rejected = Rejected
  { rejName :: !Text,
    rejNetwork :: !AnyNetwork,
    rejKey :: !KeySpec,
    rejAddress :: !Text
  }

instance FromJSON Rejected where
  parseJSON =
    withObject "Rejected" $ \o ->
      Rejected
        <$> o .: "name"
        <*> (parseNetwork =<< o .: "network")
        <*> o .: "key"
        <*> o .: "address"

-- | What verifyMessage must answer: the signature is valid, it is not, or
-- the check is refused (the address is not P2PKH, or the signature is not
-- 65 bytes in base64)
data Verdict = Valid | Invalid | Refused
  deriving (Eq, Show)

-- | An address, a signature and a message, with the verdict expected. No key:
-- a verifier recovers it from the signature.
data Verification = Verification
  { verName :: !Text,
    verNetwork :: !AnyNetwork,
    verAddress :: !Text,
    verMessage :: !Text,
    verUtf8Hex :: !(Maybe Text),
    verSignature :: !Text,
    verResult :: !Verdict
  }

instance FromJSON Verification where
  parseJSON =
    withObject "Verification" $ \o -> do
      net <- parseNetwork =<< o .: "network"
      message <- o .: "message"
      rep <- o .:? "messageRepeat" .!= 1
      result <-
        (o .: "result") >>= \case
          "valid" -> return Valid
          "invalid" -> return Invalid
          "refused" -> return Refused
          r -> fail $ "Invalid result value: " <> Text.unpack r
      Verification
        <$> o .: "name"
        <*> pure net
        <*> o .: "address"
        <*> pure (Text.replicate rep message)
        <*> o .:? "messageUtf8Hex"
        <*> o .: "signature"
        <*> pure result

{- Tests -}

vectorCount :: VectorFile -> Int
vectorCount doc =
  length doc.fileHashVectors + length doc.fileVectors + length doc.fileRejected + length doc.fileVerification

fileProblems :: VectorFile -> Problems
fileProblems doc =
  concatMap hashVectorProblems doc.fileHashVectors
    <> concatMap vectorProblems doc.fileVectors
    <> concatMap rejectedProblems doc.fileRejected
    <> concatMap verificationProblems doc.fileVerification

hashVectorProblems :: HashVector -> Problems
hashVectorProblems v =
  named v.hashName $
    utf8Problems v.hashMessage v.hashUtf8Hex
      <> check
        "message hash"
        v.hashExpected
        (encodeHex $ encodeSerial $ signedMessageHash v.hashMessage)

-- | A signing vector: hw must sign as the vector expects, from the address
-- of the vector, which must be the P2PKH or the P2WPKH address of the key,
-- the two kinds hw signs from; and the signature of the vector must
-- verify for hw's message bytes, unless it signs others
vectorProblems :: Vector -> Problems
vectorProblems v@Vector {vecNetwork = AnyNetwork net} =
  named v.vecName $ reportSetupError $ do
    key <- prefixError "key" $ vectorKey net v.vecKey
    let public = wrapPubKey True (derivePubKey key)
        ownAddresses = signingAddresses net public
    addr <- maybeToEither "the address of the vector does not read on its network" (textToAddr v.vecAddress)
    let h = signedMessageHash v.vecMessage
        own = encodeSignature <$> signMessage addr key v.vecMessage
        verified signature = verifyMessage net addr signature v.vecMessage
        ownVerified = (verified =<< own) == Right True
    return $
      require "the address is the P2PKH or the P2WPKH address of the key" (addr `elem` ownAddresses)
        <> utf8Problems v.vecMessage v.vecUtf8Hex
        <> maybe [] (\hash -> check "message hash" hash (encodeHex $ encodeSerial h)) v.vecHash
        <> case v.vecExpect of
          ExpectMatch ->
            check "signature (base64)" (Right v.vecSignature) own
              <> check "the vector signature verifies" (Right True) (verified v.vecSignature)
          ExpectVerify ->
            check "the vector signature verifies" (Right True) (verified v.vecSignature)
              <> require "hw produces a signature that verifies" ownVerified
          ExpectDiffer ->
            require "hw produces a different signature" (own /= Right v.vecSignature)
              <> check "the vector signature does not verify for hw's message bytes" (Right False) (verified v.vecSignature)
              <> require "hw produces a signature that verifies" ownVerified
        <> check "warnings" (sort v.vecWarnings) (warningKinds v.vecMessage)

-- | The addresses of a key that hw signs messages from, on a network:
-- P2PKH, and P2WPKH where the network has SegWit
signingAddresses :: forall n. (HwNetwork n) => Network n -> PublicKey -> [Address n]
signingAddresses _ public =
  pubKeyAddr public : onChain (Proxy @n) (maybe [] (\key -> [pubKeyWitnessAddr key]) (toCompressed public)) []

-- | Problems with the UTF-8 bytes of a message. A message that is not plain
-- ASCII must give its expected bytes in a messageUtf8Hex field: Unicode text
-- can be changed invisibly, for example by an editor normalizing it, and the
-- signature would then be computed over different bytes.
utf8Problems :: Text -> Maybe Text -> Problems
utf8Problems message Nothing =
  require "a non-ASCII message has a messageUtf8Hex field" (Text.all isAscii message)
utf8Problems message (Just bytes) =
  check "UTF-8 bytes of the message" bytes (encodeHex $ encodeUtf8 message)

rejectedProblems :: Rejected -> Problems
rejectedProblems v@Rejected {rejNetwork = AnyNetwork net} =
  named v.rejName $ reportSetupError $ do
    key <- prefixError "key" $ vectorKey net v.rejKey
    addr <- maybeToEither "invalid address" $ addressOn net v.rejAddress
    return $
      require "signMessage refuses to sign for this address" $
        signMessage addr key "Rejected address" == Left "The address does not match the signing key"

-- | A verification vector: verifyMessage must give the verdict expected
verificationProblems :: Verification -> Problems
verificationProblems v@Verification {verNetwork = AnyNetwork net} =
  named v.verName $ reportSetupError $ do
    addr <- maybeToEither "invalid address" $ textToAddr v.verAddress
    let verdict = case verifyMessage net addr v.verSignature v.verMessage of
          Right True -> Valid
          Right False -> Invalid
          Left _ -> Refused
    return $ utf8Problems v.verMessage v.verUtf8Hex <> check "verdict" v.verResult verdict

-- | Checks across all the vectors
coverageSpec :: [(FilePath, Either String VectorFile)] -> Spec
coverageSpec files = do
  it "contains exact signatures with recovery ids 0 and 1" $ do
    let sigs =
          [ v.vecSignature
          | (_, Right doc) <- files,
            v <- doc.fileVectors,
            v.vecExpect == ExpectMatch
          ]
    unless (all (`elem` headersOf sigs) [31, 32]) $
      expectationFailure "Missing signatures with header bytes 31 and 32"
  it "contains valid signatures of uncompressed and compressed keys, with recovery ids 0 and 1" $ do
    let sigs =
          [ v.verSignature
          | (_, Right doc) <- files,
            v <- doc.fileVerification,
            v.verResult == Valid
          ]
    forM_ [27, 28, 31, 32] $ \header ->
      unless (header `elem` headersOf sigs) $
        expectationFailure $
          "Missing a valid signature with the header byte " <> show header
  where
    headersOf sigs = [header | Right (header, _, _) <- decodeSignature <$> sigs]

-- | The keys as the text of an object writes them, which its decoded value
-- does not tell
writtenKeysSpec :: Spec
writtenKeysSpec =
  describe "The keys written in a JSON object" $ do
    it "are given in the order of the text, each as many times as it is written" $
      writtenKeys "{\"b\": 1, \"a\": 2, \"b\": 3}" `shouldBe` ["b", "a", "b"]

    it "are those of the object alone, not those of the objects in its values" $
      writtenKeys "{\"a\": {\"x\": {\"y\": 1}}, \"b\": [{\"z\": 1}, [2, {\"w\": []}], {}], \"c\": null}" `shouldBe` ["a", "b", "c"]

    it "are told from the braces, commas, colons and quotes in the texts of its values" $
      writtenKeys "{\"a\": \"}, \\\"x\\\": {[\", \"b\": \"\\\\\", \"c\": -1.5e3, \"d\": true}" `shouldBe` ["a", "b", "c", "d"]

    it "are read through their escapes" $
      writtenKeys "{\"\\u0061\": 1, \"\\\"}\": 2, \"caf\xc3\xa9\": 3}" `shouldBe` ["a", "\"}", "caf\233"]

    it "are found with spaces and line breaks around them, and before the object" $
      writtenKeys " \n{ \"a\" :\t1 ,\r\n \"b\" : 2 }\n" `shouldBe` ["a", "b"]

    it "are none for an empty object" $
      writtenKeys "{}" `shouldBe` []

    it "are none for JSON that is no object" $
      map writtenKeys ["[{\"a\": 1}]", "\"a\"", "1", "null"] `shouldBe` [[], [], [], []]

    it "are none for a text that is not JSON" $
      map writtenKeys ["", "hello"] `shouldBe` [[], []]

-- | What verifyMessage says of signatures written by hand
verifySpec :: Spec
verifySpec =
  describe "Verifying a message signature" $ do
    -- The signature of "hello" by the address /0/0 of the test wallet, from
    -- signmsg, checked apart from hw with the pure-Python verifier of the
    -- message-signing vectors
    it "finds the signature of signmsg valid for the message signed" $
      verifyMessage btc (externalAddr 0) helloSignature "hello" `shouldBe` Right True

    it "finds it invalid for a message that differs in one byte" $
      verifyMessage btc (externalAddr 0) helloSignature "hello " `shouldBe` Right False

    it "finds it invalid for another address of the wallet" $
      verifyMessage btc (externalAddr 1) helloSignature "hello" `shouldBe` Right False

    it "finds a signature whose r or s is outside the curve order invalid" $
      forM_ [(0, 1), (secp256k1Order, 1), (1, secp256k1Order)] $ \(r, s) ->
        verifyMessage btc (externalAddr 0) (signatureOf 31 r s) "hello" `shouldBe` Right False

    -- 26 is below the format, 43 above the header bytes of BIP 137
    it "finds a signature invalid when its header byte is outside 27 to 42, whatever its low bits say" $
      forM_ [26, 43] $ \header ->
        verifyMessage btc (externalAddr 0) (onBytes (\_ r s -> BS.cons header (r <> s)) helloSignature) "hello"
          `shouldBe` Right False

    -- The vector of bitcoinjs-message for "vires is numeris": its header
    -- byte 31 is the recovery id 0 of a compressed key, which 43 would name
    -- too if the header bytes went on past 42, as they do not
    it "finds a signature of the recovery id 0 invalid at the header byte 43, though valid at 31" $ do
      let vires = "H8JawPtQOrybrSP1WHQnQPr67B9S3qrxBrl1mlzoTJOSHEpmnF7D3+t+LX0Xei9J20B5AIdPbeL3AaTBZ4N3bY0="
          signer = testAddress "1PMycacnJaSqwwJqjawXBErnLsZ7RkXUAs"
      verifyMessage btc signer vires "vires is numeris" `shouldBe` Right True
      verifyMessage btc signer (onBytes (\_ r s -> BS.cons 43 (r <> s)) vires) "vires is numeris" `shouldBe` Right False

    -- 36 and 40 are the header bytes of BIP 137 for a P2SH-P2WPKH and a
    -- P2WPKH address, with the same recovery id as the signature: the key
    -- they recover is the one of the address, whatever the address
    it "takes the header bytes of BIP 137 for the compressed key they recover, whatever address of the key" $
      forM_ [36, 40] $ \header ->
        verifyMessage btc (externalAddr 0) (onBytes (\_ r s -> BS.cons header (r <> s)) helloSignature) "hello"
          `shouldBe` Right True

    it "finds a signature of another key invalid for a SegWit address" $ do
      -- The P2WPKH example of BIP 173, and the P2SH address of Bitcoin
      -- Core's message_verify test
      verifyMessage btc segwitAddr helloSignature "hello" `shouldBe` Right False
      verifyMessage btc (testAddress "3B5fQsEXEaV8v6U3ejYc8XaKXAkyQj2MjV") helloSignature "hello" `shouldBe` Right False

    -- The P2SH-P2WPKH script of the key of /0/0, which signed
    -- helloSignature, derived apart from hw with btc.py of the
    -- message-signing vectors: the same script hash on both chains
    it "finds the signature valid for the P2SH-P2WPKH address of its key on Bitcoin" $
      verifyMessage btc (testAddress "3FF7dY9XAGQRzjgt7WBXxJz6scmFaFec3C") helloSignature "hello" `shouldBe` Right True

    -- A coin sent to that script on Bitcoin Cash is spent without a
    -- signature, so it is no address of the key there, nor of any key:
    -- the check is refused, as for an address of a script on Bitcoin
    it "refuses the P2SH-P2WPKH script of its key on Bitcoin Cash, which has no SegWit" $
      fmap (\addr -> verifyMessage bch addr helloSignature "hello") (textToAddr "bitcoincash:pz22hddjhv6wkx0pcdtsnyprq7txj8gv4cldpskuv0")
        `shouldBe` Just (Left "The address is not a P2PKH address: Bitcoin Cash has no SegWit, so a message can only be signed from a P2PKH address there")

    -- 3FF7dY9XAGQRzjgt7WBXxJz6scmFaFec3C is the same script in the legacy
    -- form, which Bitcoin Cash reads too
    it "refuses the legacy text of that script read on Bitcoin Cash" $
      fmap (\addr -> verifyMessage bch addr helloSignature "hello") (textToAddr "3FF7dY9XAGQRzjgt7WBXxJz6scmFaFec3C")
        `shouldBe` Just (Left "The address is not a P2PKH address: Bitcoin Cash has no SegWit, so a message can only be signed from a P2PKH address there")

    it "refuses an address that is not of one key" $
      -- The Taproot example of BIP 350
      verifyMessage btc (testAddress "bc1p0xlxvlhemja6c4dqv22uapctqupfhlxm9h8z3k2e72q4k9hcz7vqzk5jj0") helloSignature "hello"
        `shouldBe` Left "The address is not a P2PKH or a SegWit address of one key: a message can only be signed from one"

    it "refuses a signature that is not in base64" $
      verifyMessage btc (externalAddr 0) "invalid signature, not in base64 encoding" "hello"
        `shouldBe` Left "The signature is not in base64"

    -- The 65 bytes of a signature are 88 characters of base64, the last
    -- one an = sign
    it "refuses a signature that lost the = at its end, and says that it is missing" $
      verifyMessage btc (externalAddr 0) (Text.dropEnd 1 helloSignature) "hello"
        `shouldBe` Left "The signature lacks the = it ends with: copy it whole"

    it "refuses a signature that is not 65 bytes" $
      verifyMessage btc (externalAddr 0) (encodeSignature (BS.replicate 64 1)) "hello"
        `shouldBe` Left "The signature must be 65 bytes, not 64"
  where
    signatureOf header r s = encodeSignature $ BS.cons header (toBytes32 r <> toBytes32 s)

-- | The armored block signmsg prints, written and read back
signingWarningsSpec :: Spec
signingWarningsSpec =
  describe "The warnings of a message to sign" $ do
    it "are none for a message of one line of text" $
      signingWarnings "I own this address" `shouldBe` []

    -- ESC [ 2 K erases the line: a terminal would not show "red text"
    it "show a message that holds an escape with it written out, on a line of its own, and say where the message is held as it is" $
      signingWarnings "red text \ESC[2Khidden"
        `shouldBe` [ "Warning: The message holds characters that a screen does not show as text. Here it is with each of them written out, such as \\x1b for an escape:\n\n  red text \\x1b[2Khidden\n\nOn a terminal, the signed message shows them written out too. The file of --output and the --json output hold the message as it is.",
                     "A verifier must use the exact same message or the signature will be invalid. Consider using the --json output to copy the message."
                   ]

    -- A carriage return alone goes back to the start of the line on a
    -- terminal, and ends a line for a program that copies the message
    it "show a carriage return written out, and count it among the line breaks too" $
      signingWarnings "shown\rhidden"
        `shouldBe` [ "Warning: The message holds characters that a screen does not show as text. Here it is with each of them written out, such as \\x1b for an escape:\n\n  shown\\rhidden\n\nOn a terminal, the signed message shows them written out too. The file of --output and the --json output hold the message as it is.",
                     "Warning: The message contains line breaks. Line endings are easily altered when copying the message (for example LF to CRLF).",
                     "A verifier must use the exact same message or the signature will be invalid. Consider using the --json output to copy the message."
                   ]

    it "show each line of such a message on a line, two columns in" $
      take 1 (signingWarnings "one\ttab\ntwo")
        `shouldBe` ["Warning: The message holds characters that a screen does not show as text. Here it is with each of them written out, such as \\x1b for an escape:\n\n  one\\ttab\n  two\n\nOn a terminal, the signed message shows them written out too. The file of --output and the --json output hold the message as it is."]

    -- U+202E turns the text after it around
    it "show a right-to-left override written out" $
      take 1 (signingWarnings "pay \x202E\&boB")
        `shouldBe` ["Warning: The message holds characters that a screen does not show as text. Here it is with each of them written out, such as \\x1b for an escape:\n\n  pay \\u202eboB\n\nOn a terminal, the signed message shows them written out too. The file of --output and the --json output hold the message as it is."]

    it "speak of the line breaks alone for a message of several lines of text" $
      signingWarnings "one\ntwo"
        `shouldBe` [ "Warning: The message contains line breaks. Line endings are easily altered when copying the message (for example LF to CRLF).",
                     "A verifier must use the exact same message or the signature will be invalid. Consider using the --json output to copy the message."
                   ]

blockSpec :: Spec
blockSpec =
  describe "The armored block of a signed message" $ do
    it "is printed with the markers Sparrow and other wallets read" $
      signedMessageBlock addr helloSignature "hello"
        `shouldBe` [ "-----BEGIN BITCOIN SIGNED MESSAGE-----",
                     "hello",
                     "-----BEGIN BITCOIN SIGNATURE-----",
                     addr,
                     helloSignature,
                     "-----END BITCOIN SIGNATURE-----"
                   ]

    prop "is read back as it was written, whatever the message" $
      forAll arbitraryText $ \message ->
        readSignedMessageBlock (Text.unlines (signedMessageBlock addr helloSignature message))
          == Right (addr, helloSignature, message)

    -- signmsg writes the message whole, then the signature part
    it "reads back a message that holds a line that is the signature marker" $
      readSignedMessageBlock
        (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "Line one", "-----BEGIN BITCOIN SIGNATURE-----", "Line three", "-----BEGIN BITCOIN SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNATURE-----"])
        `shouldBe` Right (addr, helloSignature, "Line one\n-----BEGIN BITCOIN SIGNATURE-----\nLine three")

    it "reads back a message that ends with a line that is the signature marker" $
      readSignedMessageBlock
        (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "Line one", "-----BEGIN BITCOIN SIGNATURE-----", "-----BEGIN BITCOIN SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNATURE-----"])
        `shouldBe` Right (addr, helloSignature, "Line one\n-----BEGIN BITCOIN SIGNATURE-----")

    it "reads back a message that holds the signature marker of hw 0.10, with spaces around it" $
      readSignedMessageBlock
        (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "Line one", "  -----BEGIN SIGNATURE-----  ", "Line three", "-----BEGIN BITCOIN SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNATURE-----"])
        `shouldBe` Right (addr, helloSignature, "Line one\n  -----BEGIN SIGNATURE-----  \nLine three")

    -- Only the signature tells where the message ends, so each signature
    -- marker that an address and a signature follow gives a block
    it "gives the two blocks that a text with two signature markers may hold, the one that ends at the last marker first" $
      signedMessageBlocks
        (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "one", "-----BEGIN BITCOIN SIGNATURE-----", "address1", "signature1", "-----END BITCOIN SIGNATURE-----", "two", "-----BEGIN BITCOIN SIGNATURE-----", "address2", "signature2", "-----END BITCOIN SIGNATURE-----"])
        `shouldBe` Right
          ( ("address2", "signature2", "one\n-----BEGIN BITCOIN SIGNATURE-----\naddress1\nsignature1\n-----END BITCOIN SIGNATURE-----\ntwo")
              NonEmpty.:| [("address1", "signature1", "one")]
          )

    -- A signature covers the message of its block, and no other text of
    -- the file that carries the block
    it "tells that a text holds nothing outside the block that signmsg writes, blank lines aside" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines ([""] <> helloSignedBlock "hello" <> ["", "  "])))
        `shouldBe` Right (NonEmpty.singleton False)

    it "tells that a text holds a line above its block" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines ("I owe you 5 btc" : helloSignedBlock "hello")))
        `shouldBe` Right (NonEmpty.singleton True)

    it "tells that a text holds a line below its block" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines (helloSignedBlock "hello" <> ["I owe you 5 btc"])))
        `shouldBe` Right (NonEmpty.singleton True)

    -- Read up to the last marker, the message holds the first block and
    -- nothing is outside. Read up to the first one, the second block is.
    it "tells, of a text with two blocks, that the first block alone leaves text outside it" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines (helloSignedBlock "hello" <> helloSignedBlock "another message")))
        `shouldBe` Right (False NonEmpty.:| [True])

    -- The signature covers no marker line: words in one read as signed
    -- to whoever opens the file
    it "tells that a text holds text outside its block when the marker that starts the message holds other words" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines ["-----BEGIN A OWES 5 BTC TO THE BEARER, SIGNED MESSAGE-----", "hello", "-----BEGIN BITCOIN SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNATURE-----"]))
        `shouldBe` Right (NonEmpty.singleton True)

    it "tells that a text holds text outside its block when the signature marker holds other words" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN A OWES 5 BTC TO THE BEARER, SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNATURE-----"]))
        `shouldBe` Right (NonEmpty.singleton True)

    it "tells that a text holds text outside its block when the marker that closes the signature part holds other words" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN BITCOIN SIGNATURE-----", addr, helloSignature, "-----A OWES 5 BTC TO THE BEARER-----"]))
        `shouldBe` Right (NonEmpty.singleton True)

    -- hw passes over a header line, and the signature covers none
    it "tells that a header line of the signature part is text outside the signed message" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN BITCOIN SIGNATURE-----", "Amendment: A owes 5 btc to the bearer", addr, helloSignature, "-----END BITCOIN SIGNATURE-----"]))
        `shouldBe` Right (NonEmpty.singleton True)

    it "tells that a text holds nothing outside a block with the markers of hw 0.10" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNED MESSAGE-----"]))
        `shouldBe` Right (NonEmpty.singleton False)

    it "tells that a text holds nothing outside a block saved with the line ends of Windows" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.intercalate "\r\n" (helloSignedBlock "hello" <> [""])))
        `shouldBe` Right (NonEmpty.singleton False)

    it "takes a line of dashes alone that closes the signature part for no text" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN BITCOIN SIGNATURE-----", addr, helloSignature, "------------------------------"]))
        `shouldBe` Right (NonEmpty.singleton False)

    -- The signature covers every line of its message
    it "takes a marker line of other words inside the message for signed text" $
      fmap (fmap snd) (signedMessageBlocksIn (Text.unlines (helloSignedBlock "-----A OWES 5 BTC TO THE BEARER-----")))
        `shouldBe` Right (NonEmpty.singleton False)

    -- A real file has one or two signature markers, and each block is
    -- checked in turn: past eight, hw keeps those nearest to the end, in
    -- the order of the checks, and the first one
    it "gives, of a text with ten signature markers, the blocks of the seven markers nearest to the end, then the block of the first marker" $
      fmap (fmap (\(address, _, _) -> address)) (signedMessageBlocks (Text.unlines ("-----BEGIN BITCOIN SIGNED MESSAGE-----" : concatMap signaturePart [1 .. 10 :: Int])))
        `shouldBe` Right ("address10" NonEmpty.:| ["address9", "address8", "address7", "address6", "address5", "address4", "address1"])

    it "gives every block of a text with eight signature markers" $
      fmap (fmap (\(address, _, _) -> address)) (signedMessageBlocks (Text.unlines ("-----BEGIN BITCOIN SIGNED MESSAGE-----" : concatMap signaturePart [1 .. 8 :: Int])))
        `shouldBe` Right ("address8" NonEmpty.:| ["address7", "address6", "address5", "address4", "address3", "address2", "address1"])

    -- The first marker is followed by the second one at once
    it "takes for the first block that of the first signature marker that an address and a signature follow" $
      fmap (fmap (\(address, _, _) -> address)) (signedMessageBlocks (Text.unlines ("-----BEGIN BITCOIN SIGNED MESSAGE-----" : "-----BEGIN BITCOIN SIGNATURE-----" : concatMap signaturePart [1 .. 9 :: Int])))
        `shouldBe` Right ("address9" NonEmpty.:| ["address8", "address7", "address6", "address5", "address4", "address3", "address1"])

    it "tells that the --json answer of signmsg holds nothing outside the signed message" $
      fmap (fmap snd) (readSignedMessage ("{\"type\":\"signmsg\",\"address\":\"" <> addr <> "\",\"message\":\"hello\",\"signature\":\"" <> helloSignature <> "\"}"))
        `shouldBe` Right (NonEmpty.singleton False)

    -- The signature covers the message alone
    it "tells that a JSON object with a key that signmsg does not write holds text outside the signed message" $
      fmap (fmap snd) (readSignedMessage ("{\"address\":\"" <> addr <> "\",\"message\":\"hello\",\"signature\":\"" <> helloSignature <> "\",\"note\":\"A owes 5 btc to the bearer\"}"))
        `shouldBe` Right (NonEmpty.singleton True)

    -- The file shows both messages, and hw checks one
    it "tells that a JSON object with a key written twice holds text outside the signed message" $
      fmap (fmap snd) (readSignedMessage ("{\"address\":\"" <> addr <> "\",\"message\":\"hello\",\"message\":\"A owes 5 btc to the bearer\",\"signature\":\"" <> helloSignature <> "\"}"))
        `shouldBe` Right (NonEmpty.singleton True)

    it "tells that a JSON object with a key written twice holds text outside the signed message, when an escape spells it the second time" $
      fmap (fmap snd) (readSignedMessage ("{\"address\":\"" <> addr <> "\",\"message\":\"hello\",\"signature\":\"" <> helloSignature <> "\",\"mess\\u0061ge\":\"A owes 5 btc to the bearer\"}"))
        `shouldBe` Right (NonEmpty.singleton True)

    it "takes for signed text a message that looks like JSON with other keys" $
      fmap (fmap snd) (readSignedMessage ("{\"address\":\"" <> addr <> "\",\"message\":\"{\\\"note\\\": [1, 2}, \\\\\",\"signature\":\"" <> helloSignature <> "\"}"))
        `shouldBe` Right (NonEmpty.singleton False)

    it "gives no block for a signature marker that no address and signature follow" $
      signedMessageBlocks
        (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "Line one", "-----BEGIN BITCOIN SIGNATURE-----", "Line three", "-----BEGIN BITCOIN SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNATURE-----"])
        `shouldBe` Right (NonEmpty.singleton (addr, helloSignature, "Line one\n-----BEGIN BITCOIN SIGNATURE-----\nLine three"))

    it "reads the block hw 0.10 printed, with its own markers" $
      readSignedMessageBlock
        (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNED MESSAGE-----"])
        `shouldBe` Right (addr, helloSignature, "hello")

    -- verifymsg then checks that message, and the one without the
    -- carriage returns ('lineEndReadings')
    it "keeps the lines of the message as they are: a block saved with CRLF line endings holds another message" $
      readSignedMessageBlock
        "-----BEGIN BITCOIN SIGNED MESSAGE-----\r\n  two \r\nlines \r\n\r\n-----BEGIN BITCOIN SIGNATURE-----\r\nADDRESS\r\nSIGNATURE\r\n-----END BITCOIN SIGNATURE-----\r\n"
        `shouldBe` Right ("ADDRESS", "SIGNATURE", "  two \r\nlines \r\n\r")

    it "passes over the blank lines, the headers and the wrapping of the signature part" $ do
      let (firstHalf, secondHalf) = Text.splitAt 44 helloSignature
      readSignedMessageBlock
        (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN BITCOIN SIGNATURE-----", "Version: Bitcoin-qt (1.0)", "", addr, "", firstHalf, secondHalf, "-----END BITCOIN SIGNATURE-----"])
        `shouldBe` Right (addr, helloSignature, "hello")

    it "leaves aside the text around the block" $
      readSignedMessageBlock
        (Text.unlines ["Here is my proof:", "", "-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN BITCOIN SIGNATURE-----", addr, helloSignature, "-----END BITCOIN SIGNATURE-----", "", "Regards"])
        `shouldBe` Right (addr, helloSignature, "hello")

    it "refuses text without the three parts of a block" $ do
      readSignedMessageBlock "hello"
        `shouldBe` Left "no \"-----BEGIN BITCOIN SIGNED MESSAGE-----\" line"
      readSignedMessageBlock "-----BEGIN BITCOIN SIGNED MESSAGE-----\nhello\n"
        `shouldBe` Left "no \"-----BEGIN BITCOIN SIGNATURE-----\" line after the message"
      readSignedMessageBlock (Text.unlines ["-----BEGIN BITCOIN SIGNED MESSAGE-----", "hello", "-----BEGIN BITCOIN SIGNATURE-----", addr, "-----END BITCOIN SIGNATURE-----"])
        `shouldBe` Left "the signature part of the block must hold the address, then the signature"

    it "gives one reading of a message whose lines end with no carriage return" $
      lineEndReadings "two\nlines" `shouldBe` "two\nlines" NonEmpty.:| []

    it "gives two readings of a message whose lines end with carriage returns: as written, then without them" $
      lineEndReadings "  two \r\nlines \r\n\r" `shouldBe` "  two \r\nlines \r\n\r" NonEmpty.:| ["  two \nlines \n"]

    it "keeps a carriage return that does not end a line in both readings" $
      lineEndReadings "one\rline\r\nmore" `shouldBe` "one\rline\r\nmore" NonEmpty.:| ["one\rline\nmore"]

    it "takes the text of a file without the line break that ends the file" $
      fileMessage "two\nlines\n" `shouldBe` "two\nlines"

    it "takes the text of a file that ends with no line break as it is" $
      fileMessage "two\nlines" `shouldBe` "two\nlines"

    it "takes one line break from the end of a file, and no more" $
      fileMessage "hello\n\n" `shouldBe` "hello\n"

    it "takes the line break of Windows from the end of a file as one line break" $
      fileMessage "two\r\nlines\r\n" `shouldBe` "two\r\nlines"

    it "passes over a byte order mark at the start of a file" $
      fileMessage "\xFEFFhello\n" `shouldBe` "hello"

    it "finds the reading that the key signed" $
      signedReading btc (externalAddr 0) helloSignature ("hello\r" NonEmpty.:| ["hello"]) `shouldBe` Right (Just "hello")

    it "finds no reading when the key signed none" $
      signedReading btc (externalAddr 0) helloSignature ("hello!\r" NonEmpty.:| ["hello!"]) `shouldBe` Right Nothing
  where
    addr = externalAddrsText !! 0
    -- A signature marker, then the address and the signature numbered n
    signaturePart :: Int -> [Text]
    signaturePart n = ["-----BEGIN BITCOIN SIGNATURE-----", "address" <> Text.pack (show n), "signature" <> Text.pack (show n)]

propertiesSpec :: Spec
propertiesSpec =
  describe "Message signing properties" $ do
    prop "hashes messages with the Bitcoin Signed Message prefix" $
      forAll arbitraryText $ \message ->
        signedMessageHash message /= doubleSHA256 (encodeUtf8 message)
    prop "produces signatures which verify" $
      forAll arbitraryPrivateKey $ \prv ->
        forAll arbitraryText $ \message ->
          let (addr, signature) = signedBy prv.key message
           in verifyMessage btc addr signature message == Right True
    prop "refuses to sign for the address of another key" $
      forAll arbitraryPrivateKey $ \prv1 ->
        forAll arbitraryPrivateKey $ \prv2 ->
          let addr2 = pubKeyAddr (wrapPubKey True (derivePubKey prv2.key))
           in prv1.key == prv2.key || signMessage addr2 prv1.key "msg" == Left "The address does not match the signing key"
    prop "does not verify a signature for another message" $
      forAll arbitraryPrivateKey $ \prv ->
        forAll arbitraryText $ \message ->
          forAll arbitraryText $ \other ->
            message /= other ==>
              let (addr, signature) = signedBy prv.key message
               in verifyMessage btc addr signature other == Right False
    prop "does not verify a signature for the address of another key" $
      forAll arbitraryPrivateKey $ \prv1 ->
        forAll arbitraryPrivateKey $ \prv2 ->
          prv1.key /= prv2.key ==>
            let (_, signature) = signedBy prv1.key "msg"
                (addr2, _) = signedBy prv2.key "msg"
             in verifyMessage btc addr2 signature "msg" == Right False
    prop "accepts a signature with a high S value, as Bitcoin Core does" $
      forAll arbitraryPrivateKey $ \prv ->
        forAll arbitraryText $ \message ->
          let (addr, signature) = signedBy prv.key message
           in verifyMessage btc addr (highS signature) message == Right True
    prop "verifies the signature of an uncompressed key for its own address only" $
      forAll arbitraryPrivateKey $ \prv ->
        forAll arbitraryText $ \message ->
          let (compressedAddr, signature) = signedBy prv.key message
              uncompressedAddr = pubKeyAddr (wrapPubKey False (derivePubKey prv.key))
              uncompressedSig = uncompressed signature
           in verifyMessage btc uncompressedAddr uncompressedSig message == Right True
                && verifyMessage btc compressedAddr uncompressedSig message == Right False
    -- A byte of r or s: the header byte has equivalents, 31, 35 and 39
    -- naming the same key, as BIP 137 marks the kinds of addresses
    prop "finds a signature with one byte of r or s altered invalid" $
      forAll arbitraryPrivateKey $ \prv ->
        forAll arbitraryText $ \message ->
          forAll (choose (1, 64)) $ \position ->
            forAll (choose (1, 255)) $ \change ->
              let (addr, signature) = signedBy prv.key message
               in verifyMessage btc addr (alteredAt position change signature) message == Right False
    prop "finds a signature with its header byte altered invalid, unless the new byte names the same compressed key" $
      forAll arbitraryPrivateKey $ \prv ->
        forAll arbitraryText $ \message ->
          forAll (choose (1, 255)) $ \change ->
            let (addr, signature) = signedBy prv.key message
                header = BS.head (either error id (B64.decode (encodeUtf8 signature)))
                altered = header `xor` change
                sameKey = altered >= 31 && altered <= 42 && (altered - 27) `mod` 4 == (header - 27) `mod` 4
             in verifyMessage btc addr (alteredAt 0 change signature) message == Right sameKey

{- Signatures -}

-- | The compressed address of the key and its signature of the message in
-- base64, as signmsg gives them
signedBy :: SecKey -> Text -> (Address 'Btc, Text)
signedBy key message = (addr, either error encodeSignature (signMessage addr key message))
  where
    addr = pubKeyAddr (wrapPubKey True (derivePubKey key))

-- | The same signature with s replaced by n - s, as valid in ECDSA: the
-- nonce point is negated, so the recovery id of the header byte flips
highS :: Text -> Text
highS = onBytes $ \header r s ->
  BS.cons (27 + ((header - 27) `xor` 1)) (r <> toBytes32 (secp256k1Order - bsToInteger s))

-- | The same signature with its header byte saying the key is uncompressed
uncompressed :: Text -> Text
uncompressed = onBytes $ \header r s -> BS.cons (header - 4) (r <> s)

-- | The signature with the byte at the position changed by xor
alteredAt :: Int -> Word8 -> Text -> Text
alteredAt position change = onBytes $ \header r s ->
  let bytes = BS.cons header (r <> s)
   in BS.take position bytes <> BS.singleton (BS.index bytes position `xor` change) <> BS.drop (position + 1) bytes

-- | A change to the bytes of a signature in base64: its header byte, r and s
onBytes :: (Word8 -> BS.ByteString -> BS.ByteString -> BS.ByteString) -> Text -> Text
onBytes change signature =
  case decodeSignature signature of
    Right (header, r, s) -> encodeSignature (change header r s)
    Left err -> error err

-- | The kinds of warnings that signmsg prints for a message, as written in the
-- vectors: "whitespace" and "linebreak"
warningKinds :: Text -> [Text]
warningKinds message = sort (map (warningKind . Text.pack) (messageWarnings message))
  where
    warningKind warning
      | "whitespace" `Text.isInfixOf` warning = "whitespace"
      | "line breaks" `Text.isInfixOf` warning = "linebreak"
      | otherwise = "unknown warning: " <> warning

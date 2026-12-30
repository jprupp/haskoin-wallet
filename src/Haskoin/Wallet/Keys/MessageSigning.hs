{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Signing of messages with the key of a wallet address, in the Bitcoin
-- Signed Message format, with the header byte of BIP 137 for a SegWit
-- address, and the verification of such signatures from any address of
-- one key.
module Haskoin.Wallet.Keys.MessageSigning where

import Control.Monad (unless)
import Crypto.Secp256k1.Recovery (exportCompactRecSig, importCompactRecSig, recover, signRecMsg)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as C8
import qualified Data.Bytewise.Json as Json
import qualified Data.Bytewise.Json.KeyMap as KeyMap
import Data.Char (isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.List (find, inits, intercalate, tails)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Word (Word8)
import Haskoin
import Haskoin.Wallet.Network (HwNetwork)
import Haskoin.Wallet.Util (isHidden, visibleLines, withoutByteOrderMark)

{- Signing -}

-- Message signatures follow the "legacy" format of BIP-322 (Generic Signed
-- Message Format), which is the Bitcoin Core signmessage/verifymessage scheme
-- (src/common/signmessage.cpp in Bitcoin Core):
--
--   * BIP-322 states that the legacy format "MUST be restricted to the legacy
--     P2PKH invoice address format". From a P2PKH address, hw signs as
--     Bitcoin Core does, and signMessage rejects any address that is not
--     an address of the compressed key. verifyMessage takes the signatures
--     of uncompressed keys too, for their P2PKH address, as Bitcoin Core
--     does.
--   * From a native SegWit address, the P2WPKH address of a BIP84 account,
--     hw signs the same way with the header byte of BIP 137, 39 to 42,
--     which marks the kind of address: what Trezor, Ledger, Coldcard and
--     Sparrow give for such an address. Bitcoin Core verifies no signature
--     from a SegWit address, and Electrum signs from one with the header
--     byte of a P2PKH address. verifyMessage therefore takes any header
--     byte of a compressed key for a SegWit address, as Sparrow does: the
--     verdict is whether the key the signature recovers gives the address.
--   * BIP-322 recommends (SHOULD) its new formats even for P2PKH. We use the
--     legacy format because it is accepted by Bitcoin Core and other legacy
--     verifiers. Taproot addresses would require the BIP-322 simple or
--     full formats instead.
--   * The message is signed byte for byte as UTF-8, with no normalization.
--     Leading or trailing whitespace and line endings are part of the signed
--     message (see messageWarnings). A file is another matter: the line
--     ends of an armored block are those of the system that saved the
--     file, so verifymsg reads the message of a block both ways (see
--     lineEndReadings).
--   * There is no standard for the armored "BEGIN BITCOIN SIGNED MESSAGE"
--     block. Bitcoin Core never parses it: verifiers take the address, the
--     signature and the message as three separate values.

-- | Hash a message using the Bitcoin Signed Message format:
-- SHA256d(VarString "Bitcoin Signed Message:\n" <> VarString message)
-- The prefix provides domain separation so that a message signature can
-- never be valid as a transaction signature.
signedMessageHash :: Text -> Hash256
signedMessageHash message =
  doubleSHA256 $
    encodeSerial (VarString "Bitcoin Signed Message:\n")
      <> encodeSerial (VarString $ encodeUtf8 message)

-- | Sign a message using the Bitcoin Signed Message format. The address
-- must be the P2PKH or the P2WPKH address of the compressed signing key.
-- Returns the 65-byte recoverable signature: a header byte followed by r
-- and s (32 bytes each). The header byte is 27 + recovery id + 4 for the
-- P2PKH address of a compressed public key (31 or 32 in practice), as
-- CKey::SignCompact in Bitcoin Core makes it, and 27 + recovery id + 12
-- for a P2WPKH address, as BIP 137 marks it (39 or 40 in practice).
signMessage :: Address n -> SecKey -> Text -> Either String BS.ByteString
signMessage addr key message = do
  -- A match on a SegWit address tells the compiler that its network is
  -- one of Bitcoin, where the key has a P2WPKH address to compare it with
  headerBase <- case addr of
    PubKeyAddress _ | pubKeyAddr (fromCompressed public) == addr -> Right compressedHeader
    WitnessPubKeyAddress _ | pubKeyWitnessAddr public == addr -> Right witnessHeader
    _ -> Left "The address does not match the signing key"
  return $ BS.cons (headerBase + recId) compact.get
  where
    public = CompressedKey (derivePubKey key)
    -- libsecp256k1 signs with an RFC 6979 nonce and gives a low-S
    -- signature, with the id that recovers the key
    (compact, recId) = exportCompactRecSig (signRecMsg key (hashMsg (signedMessageHash message)))

-- | A signature in base64, as signmsg writes it
encodeSignature :: BS.ByteString -> Text
encodeSignature = decodeUtf8 . B64.encode

{- Verifying -}

-- | Whether the key of the address signed the message, from the signature in
-- base64 as signmsg writes it. The check is refused (Left) when the address
-- is not one of a single key, P2PKH, P2WPKH or P2SH-P2WPKH, the kinds the
-- format signs from, or when the signature does not decode to 65 bytes. On
-- a network without SegWit, Bitcoin Cash, only a P2PKH address is one of a
-- key: a script address there is refused, since what it holds is spent
-- without the signature of any key it could be checked against.
-- The header byte is read as BIP 137 writes it, for every kind of address
-- ('keyHeader'): the signature recovers a public key, compressed or not
-- as the byte says, and the address must be one of that key. For a SegWit
-- address, that is whatever header byte of a compressed key the signer
-- chose: the one of BIP 137 or the one of a P2PKH address. A signature
-- that recovers no key is not valid: a header byte outside 27 to 42, or r
-- or s outside the curve order.
--
-- For a P2PKH address the verdict is that of Bitcoin Core's verifymessage
-- for the header bytes 27 to 34 alone. Core reads any byte, the key as
-- compressed when bit 2 of the byte less 27 is set: it finds 35 to 38,
-- which BIP 137 gives a P2SH-P2WPKH address, a byte of an uncompressed
-- key, and it takes bytes past 42 that hw refuses, such as 43 for the
-- recovery id 0 of an uncompressed key. hw follows BIP 137, as Sparrow
-- does, so that a signature reads the same from every address of a key.
verifyMessage :: (HwNetwork n) => Network n -> Address n -> Text -> Text -> Either String Bool
verifyMessage net addr signature message = do
  unless (isPubKeyAddress addr || net.segWit && (isWitnessPubKeyAddress addr || isScriptAddress addr)) $
    Left $
      if net.segWit
        then "The address is not a P2PKH or a SegWit address of one key: a message can only be signed from one"
        else "The address is not a P2PKH address: Bitcoin Cash has no SegWit, so a message can only be signed from a P2PKH address there"
  (header, r, s) <- decodeSignature signature
  return $ case keyHeader header of
    Nothing -> False
    Just (compressed, recId) ->
      let signer = wrapPubKey compressed <$> recoverSigner (signedMessageHash message) recId (r <> s)
       in maybe False (\key -> addr `elem` keyAddresses key) signer

-- | The addresses of a key on a network that a message can be signed
-- from: its P2PKH address, and, for a compressed key on a network with
-- SegWit, its P2WPKH and P2SH-P2WPKH ones. On Bitcoin Cash a P2SH-P2WPKH
-- script is no address of the key: a coin sent to it can be spent
-- without its signature, and haskoin-core gives it no address there.
keyAddresses :: forall n. (HwNetwork n) => PublicKey -> [Address n]
keyAddresses key = pubKeyAddr key : onChain (Proxy @n) (maybe [] segWitAddresses (toCompressed key)) []
  where
    segWitAddresses compressed = [pubKeyWitnessAddr compressed, pubKeyCompatWitnessAddr compressed]

-- | The reading of a message that the key of the address signed: the
-- first one the signature is valid for, and Nothing when it is valid for
-- none. A message has several readings when the file that carries it may
-- have changed it ('lineEndReadings'). The check is refused as
-- 'verifyMessage' refuses it.
--
-- No reading is found valid that the key did not sign: each is checked
-- as a message of its own, and the answer names the one that passed.
signedReading :: (HwNetwork n) => Network n -> Address n -> Text -> NonEmpty Text -> Either String (Maybe Text)
signedReading net addr signature readings =
  fmap fst . find snd . NonEmpty.zip readings <$> traverse (verifyMessage net addr signature) readings

-- | The header byte, r and s of a signature written in base64: 65 bytes.
-- Base64 writes groups of four characters, and fills the last one up
-- with = signs. A copy of a signature may lose them, and the refusal then
-- names them. The signature is not read without them, as Bitcoin Core
-- does not read it.
decodeSignature :: Text -> Either String (Word8, BS.ByteString, BS.ByteString)
decodeSignature signature = do
  bytes <- case B64.decode (encodeUtf8 signature) of
    Right bytes -> Right bytes
    Left _
      | not (Text.null padding) && isRight (B64.decode (encodeUtf8 (signature <> padding))) ->
          Left ("The signature lacks the " <> cs padding <> " it ends with: copy it whole")
      | otherwise -> Left "The signature is not in base64"
  case BS.uncons bytes of
    Just (header, rs) | BS.length rs == 64 -> Right (header, BS.take 32 rs, BS.drop 32 rs)
    _ -> Left $ "The signature must be 65 bytes, not " <> show (BS.length bytes)
  where
    padding = Text.replicate ((4 - Text.length signature `mod` 4) `mod` 4) "="

-- | What the header byte of a signature says of the key: whether it is
-- compressed, and the recovery id. The bytes 27 to 30 are the ids 0 to 3 of
-- an uncompressed key, 31 to 34 those of a compressed one, and 35 to 42
-- those of a compressed one again, where BIP 137 marks a P2SH-P2WPKH
-- address with 35 to 38 and a P2WPKH one with 39 to 42. Nothing for any
-- other byte.
keyHeader :: Word8 -> Maybe (Bool, Word8)
keyHeader header
  | header >= uncompressedHeader && header <= witnessHeader + 3 = Just (header >= compressedHeader, (header - uncompressedHeader) `mod` 4)
  | otherwise = Nothing

-- | The header byte of the recovery id 0 for each kind of key and
-- address: 27 for an uncompressed key, 31 for a compressed one and its
-- P2PKH address, 39 for a P2WPKH address as BIP 137 marks it
uncompressedHeader, compressedHeader, witnessHeader :: Word8
uncompressedHeader = 27
compressedHeader = 31
witnessHeader = 39

{- Recovering the key -}

-- | The public key that made the signature r‖s of the hash, given the
-- recovery id, as libsecp256k1 recovers it. Nothing when no key comes
-- out: r or s zero or not below the curve order, or no point at that x.
recoverSigner :: Hash256 -> Word8 -> BS.ByteString -> Maybe PubKey
recoverSigner h recId rs = do
  compact <- compactSig rs
  recSig <- importCompactRecSig compact recId
  recover recSig (hashMsg h)

-- | A hash as libsecp256k1 signs and recovers it. A hash is 32 bytes, the
-- one length it takes.
hashMsg :: Hash256 -> Msg
hashMsg h = fromMaybe (error "A hash is 32 bytes") (msg (encodeSerial h))

{- The armored block -}

-- | The lines of the block signmsg prints: the message between a marker
-- and the signature marker, then the address and the signature. The
-- markers are those of Sparrow and of the block Bitcoin users have passed
-- around since Bitcoin-Qt, so that other wallets read it.
signedMessageBlock :: Text -> Text -> Text -> [Text]
signedMessageBlock address signature message =
  [ "-----BEGIN BITCOIN SIGNED MESSAGE-----",
    message,
    "-----BEGIN BITCOIN SIGNATURE-----",
    address,
    signature,
    "-----END BITCOIN SIGNATURE-----"
  ]

-- | The block as signmsg prints it, or writes it to its --output file:
-- its lines, each ending with a line break
signedMessageText :: Text -> Text -> Text -> Text
signedMessageText address signature message = Text.unlines (signedMessageBlock address signature message)

-- | The address, the signature and the message of an armored block, such
-- as signmsg prints, or why the text is not one: the first of the blocks
-- that the text may hold ('signedMessageBlocks'), which is the block as
-- signmsg writes it.
readSignedMessageBlock :: Text -> Either String (Text, Text, Text)
readSignedMessageBlock = fmap NonEmpty.head . signedMessageBlocks

-- | The blocks that a text may hold, each with its address, its signature
-- and its message, or why the text holds none. A marker line is five
-- dashes, words and five dashes: the message is every line between the
-- first BEGIN ... SIGNED MESSAGE marker and a BEGIN ... SIGNATURE marker,
-- taken as it is, line endings included. The signature part, up to the
-- next marker line, holds the address and then the signature, which may
-- be wrapped on several lines; its blank lines and "Key: value" headers,
-- which some wallets write, are passed over. Text outside the markers,
-- such as a quoting email, is left aside. hw 0.10 printed the markers
-- "BEGIN SIGNATURE" and "END BITCOIN SIGNED MESSAGE", which read as well.
--
-- A text with several signature markers has one block for each marker
-- that an address and a signature follow, and the text alone does not
-- tell which one was signed. A message may hold a marker line, and even a
-- whole block that it quotes: the message then ends at the last marker.
-- A file may also hold a second block, or a mail the signature of its
-- own program, after the block: the message then ends at the first
-- marker. Only the signature tells, so verifymsg checks the blocks in
-- turn. The block that ends at the last marker comes first, since signmsg
-- writes the message whole and the signature part after it: hw reads
-- back every block it writes. The others follow, the nearest to the end
-- first, up to 'blocksChecked' blocks, the last of which is the block
-- that ends at the first marker.
--
-- The first marker alone cut a message at its marker line, and took the
-- next line for the address. The last marker alone found the first of two
-- blocks not valid.
signedMessageBlocks :: Text -> Either String (NonEmpty (Text, Text, Text))
signedMessageBlocks = fmap (fmap fst) . signedMessageBlocksIn

-- | The blocks of 'signedMessageBlocks', each with whether the text
-- holds something outside it: a line that is not blank above the marker
-- that starts the message, or below the marker line that closes the
-- signature part; a header line of the signature part; or words of the
-- three marker lines of the block other than those that wallets write
-- ('holdsOtherWords').
--
-- The signature covers the message of its block and nothing else. A
-- sentence above the block, or a second block below it, is in the same
-- file, and a reader of "signed this message" takes it for signed too.
-- verifymsg says so of the block it checked. A mail that carries a block
-- has such text as a rule, so this is no reason to refuse the file.
--
-- The same holds of a sentence in a marker line, or in a header line,
-- which hw passes over: the signature covers neither. hw reads such a
-- line as before, since a wallet may write it, and says that the text
-- holds something outside the block. The marker lines that wallets write
-- carry no such sentence, so they alone pass without a word. A file of a
-- wallet that writes a header, such as @Version: Bitcoin-qt (1.0)@, gets
-- the sentence too, and it is true there as well.
--
-- The work is in proportion to the text. A block is found by a look at
-- its own signature part, up to the next marker line, and its message and
-- the text outside it are read only for the blocks kept ('keptBlocks').
signedMessageBlocksIn :: Text -> Either String (NonEmpty ((Text, Text, Text), Bool))
signedMessageBlocksIn content =
  case break (isMarker beginsMessage) (Text.splitOn "\n" content) of
    (_, []) -> Left noMessageMarker
    (above, begin : afterBegin) ->
      case reverse [(messageLines, line, part) | (messageLines, line : part) <- zip (inits afterBegin) (tails afterBegin), isMarker beginsSignature line] of
        [] -> Left "no \"-----BEGIN BITCOIN SIGNATURE-----\" line after the message"
        endings ->
          maybe (Left "the signature part of the block must hold the address, then the signature") Right $
            NonEmpty.nonEmpty (keptBlocks (mapMaybe (block textAround) endings))
      where
        textAround = any written above || holdsOtherWords messageForms begin
  where
    block textAround (messageLines, marker, part) = case filter isValue signaturePart of
      address : signatureLines@(_ : _) ->
        Just
          ( (Text.strip address, Text.concat (Text.strip <$> signatureLines), Text.intercalate "\n" messageLines),
            textAround || holdsOtherWords signatureForms marker || any isHeader signaturePart || textBelow below
          )
      _ -> Nothing
      where
        (signaturePart, below) = span (isNothing . markerWords) part
    -- The first line after the signature part is the marker that closes it
    textBelow (closing : rest) = holdsOtherWords closingForms closing || any written rest
    textBelow [] = False
    -- The words of the marker lines that wallets write: those signmsg
    -- writes, then those of hw 0.10
    messageForms = [["BEGIN", "BITCOIN", "SIGNED", "MESSAGE"]]
    signatureForms = [["BEGIN", "BITCOIN", "SIGNATURE"], ["BEGIN", "SIGNATURE"]]
    closingForms = [["END", "BITCOIN", "SIGNATURE"], ["END", "BITCOIN", "SIGNED", "MESSAGE"]]
    written = not . Text.null . Text.strip
    beginsMessage ws = take 1 ws == ["BEGIN"] && drop (length ws - 2) ws == ["SIGNED", "MESSAGE"]
    beginsSignature ws = take 1 ws == ["BEGIN"] && drop (length ws - 1) ws == ["SIGNATURE"]
    isMarker kind line = maybe False kind (markerWords line)
    isValue line = not (Text.null (Text.strip line)) && not (isHeader line)
    -- "Version: Bitcoin-qt (1.0)": a first word ending with a colon. No
    -- address or base64 signature ends a word so. Passed over, and counted
    -- as text outside the block.
    isHeader line = case Text.words line of
      w : _ -> ":" `Text.isSuffixOf` w
      [] -> False

-- | The most blocks of a text that verifymsg checks
-- ('signedMessageBlocks'). A file holds the signature marker of its block,
-- and seldom one more: a marker that the message quotes, that of a second
-- block, or that of the signature of a mail program. Each block costs a
-- check of its message, which may be nearly the whole file, so a file of
-- a few thousand markers made hw hold gigabytes before this bound.
blocksChecked :: Int
blocksChecked = 8

-- | The blocks that verifymsg checks, of those of a text in the order of
-- 'signedMessageBlocks': the first ones, which end at the signature
-- markers nearest to the end, and the last one, which ends at the first
-- marker: 'blocksChecked' at most
keptBlocks :: [a] -> [a]
keptBlocks blocks = case splitAt (blocksChecked - 1) blocks of
  (nearest, []) -> nearest
  (nearest, farther) -> nearest <> [last farther]

-- | The words of a marker line, between its dashes: Nothing for any other line
markerWords :: Text -> Maybe [Text]
markerWords line = do
  inner <- Text.stripSuffix "-----" =<< Text.stripPrefix "-----" (Text.strip line)
  return (Text.words inner)

-- | Whether a line is a marker line with words other than those of the
-- forms given, the forms that wallets write: text that a signature does
-- not cover. A line of dashes alone holds no words. White space does not
-- count, so a line that ends with a carriage return, from a file saved on
-- Windows, keeps its form.
holdsOtherWords :: [[Text]] -> Text -> Bool
holdsOtherWords forms line = case markerWords line of
  Just ws -> ws `notElem` forms && not (all (Text.all (== '-')) ws)
  Nothing -> False

-- | Why a text with no line that starts the message is not a block
noMessageMarker :: String
noMessageMarker = "no \"-----BEGIN BITCOIN SIGNED MESSAGE-----\" line"

-- | The messages a text file may carry, in a block or as its whole text
-- ('fileMessage'): its lines as they are, then, when some end with a
-- carriage return, the same lines without it.
--
-- The message is signed byte for byte, but a file takes the line ends of
-- the system that saves it: an editor of Windows, a mail program or a
-- download writes CRLF where the signer wrote LF. The carriage returns
-- are then those of the file, as they are on the marker lines of a
-- block, and the signature of the message is still good. The cleartext
-- signature of OpenPGP, which the block copies, leaves the line ends out
-- of the signed text for this reason. A Bitcoin signature covers them,
-- so hw cannot leave them out: a signer may have written them. It checks
-- the message as written first, and without them only when that fails
-- ('signedReading').
--
-- One carriage return is taken from the end of each line, which undoes
-- one conversion. A carriage return inside a line was not put there by
-- a change of line ends, and stays. Sparrow and Coldcard trim both ends
-- of the message of a block instead, which reads a message of one line
-- and no other. The reverse case is not read: a message signed with CRLF
-- in a file saved with LF.
lineEndReadings :: Text -> NonEmpty Text
lineEndReadings message = message NonEmpty.:| [unixLines | unixLines /= message]
  where
    unixLines = Text.intercalate "\n" (withoutCarriageReturn <$> Text.splitOn "\n" message)
    withoutCarriageReturn line = fromMaybe line (Text.stripSuffix "\r" line)

{- A message in a file -}

-- | The message that a text file holds, for signmsg and verifymsg
-- --message-file: its text, without the line break that ends the file
-- and without a byte order mark at its start.
--
-- Both belong to the file and not to the text. A text file ends its last
-- line with a line break, and whoever reads the text aloud, types it or
-- pastes it into another wallet gives it without. The shell does the
-- same in @$(cat FILE)@. Signed with that line break, the message of
-- nearly every file would end with white space, which Sparrow and
-- Coldcard trim before they check, so they would find no signature of a
-- file valid. The armored block has the same rule: the line break before
-- the signature marker is no part of the message.
--
-- One line break is taken, LF or CRLF, and no more: a file that ends
-- with an empty line holds a message that ends with a line break. The
-- other line ends stay as they are for signing. verifymsg reads them
-- both ways ('lineEndReadings').
fileMessage :: Text -> Text
fileMessage content = maybe text withoutCarriageReturn (Text.stripSuffix "\n" text)
  where
    text = withoutByteOrderMark content
    withoutCarriageReturn line = fromMaybe line (Text.stripSuffix "\r" line)

{- A signed message in a file -}

-- | The signed messages that a file with the output of signmsg may hold,
-- each with its address, its signature and the readings of its message.
-- The --json answer of signmsg holds one. Its armored block may be read
-- as several, when the text has several signature markers: the first is
-- the block as signmsg writes it ('signedMessageBlocks',
-- 'lineEndReadings'). The message of the answer has one reading: JSON
-- writes a line break of the message as an escape, which no change of the
-- line ends of the file touches.
--
-- A byte order mark at the start is passed over. Some editors of Windows
-- write it first, and the first line then read as no marker line.
--
-- The text is JSON when all of it parses as JSON, and a block when it
-- has the marker line of a message, whatever it starts with: a block
-- quoted in a mail may follow a line such as @[Forwarded]@.
--
-- Each comes with whether the file holds text outside it: for a block,
-- as 'signedMessageBlocksIn' tells; for JSON, a key that signmsg does not
-- write, or a key written twice ('holdsOtherKeys').
--
-- Left is what is wrong with the file, written to follow its name:
-- @The file signed.txt@, then @holds ...@ or @could not be read: ...@.
readSignedMessage :: Text -> Either String (NonEmpty ((Text, Text, NonEmpty Text), Bool))
readSignedMessage content = case Json.decodeStrict' bytes of
  Just json -> NonEmpty.singleton . (\answer -> (withReadings NonEmpty.singleton answer, holdsOtherKeys bytes)) <$> readSignMsgAnswer json
  Nothing -> case signedMessageBlocksIn text of
    Right blocks -> Right ((\(block, outside) -> (withReadings lineEndReadings block, outside)) <$> blocks)
    Left reason
      | reason /= noMessageMarker -> notRead reason
      | "{" `Text.isPrefixOf` Text.stripStart text ->
          notRead "it starts with \"{\", as the --json answer of signmsg does, but it is not valid JSON. The file may be cut short"
      | otherwise -> notRead (noMessageMarker <> ", and no --json answer of signmsg at the start of the file")
  where
    text = withoutByteOrderMark content
    bytes = encodeUtf8 text
    withReadings readingsOf (address, signature, message) = (address, signature, readingsOf message)
    notRead reason = Left ("could not be read: " <> reason)

-- | The address, the signature and the message of the --json answer of
-- signmsg, or what the JSON holds instead, written to follow the name of
-- its file. The three texts are all that a check needs, so an object
-- that has them and no type reads as well: one a user or another
-- program wrote. Its other keys are not read: the signature covers none
-- of them, and verifymsg says so ('holdsOtherKeys').
--
-- An answer of another type is not read further, so that a file crafted
-- as one has nothing more to be read for.
readSignMsgAnswer :: Json.Value -> Either String (Text, Text, Text)
readSignMsgAnswer (Json.Object answer)
  | maybe False (/= Json.String "signmsg") (KeyMap.lookup "type" answer) = Left "holds an answer of hw, but not one of signmsg"
  | [address, message, signature] <- snd <$> texts = Right (address, signature, message)
  | null texts = Left notSignMsgAnswer
  | otherwise = Left ("holds JSON, but not the --json answer of signmsg: it has no text under " <> intercalate " and " (show <$> missing))
  where
    names = ["address", "message", "signature"] :: [Text]
    texts = [(name, text) | name <- names, Just (Json.String text) <- [KeyMap.lookup name answer]]
    missing = filter (`notElem` (fst <$> texts)) names
readSignMsgAnswer _ = Left notSignMsgAnswer

-- | Whether the JSON of a signed message holds text that its signature
-- does not cover, which a reader of the file may take for signed: a key
-- that the --json answer of signmsg does not have (@typed \"signmsg\"@ of
-- "Haskoin.Wallet.Cli.Response"), or a key written twice. The answer
-- holds one value of a key, the first one, and the file shows both.
holdsOtherKeys :: BS.ByteString -> Bool
holdsOtherKeys bytes = any (`notElem` ["type", "address", "message", "signature"]) keys || length (nubOrd keys) /= length keys
  where
    keys = writtenKeys bytes

-- | The keys of a JSON object, as many times as each is written, in the
-- order of the text: none for any other JSON. The answer that the text
-- decodes to has each key once.
--
-- bytewise gives the value of a document and not its tokens, so hw scans
-- the text itself, for the names of the outer object alone: it passes
-- over each value from its first character to its end. The text is one
-- that read as JSON, a signed message here ('readSignedMessage') or the
-- reply of a program ('Haskoin.Wallet.Cli.Events.replyAnswer'), so the
-- scan checks no more than it needs to find the names, and stops at what
-- it cannot follow.
writtenKeys :: BS.ByteString -> [Json.Key]
writtenKeys bytes = maybe [] namesOf (C8.stripPrefix "{" (afterSpace bytes))
  where
    namesOf fields = case jsonText (afterSpace fields) of
      Just (name, afterName)
        | Just value <- C8.stripPrefix ":" (afterSpace afterName) ->
            name : maybe [] namesOf (C8.stripPrefix "," . afterSpace =<< afterValue (afterSpace value))
      _ -> []

-- | The bytes after the white space of JSON that they start with
afterSpace :: BS.ByteString -> BS.ByteString
afterSpace = C8.dropWhile (`C8.elem` " \t\n\r")

-- | The text of the JSON string that the bytes start with, read through
-- its escapes, and the bytes that follow it. Nothing when the bytes do
-- not start with a string.
jsonText :: BS.ByteString -> Maybe (Text, BS.ByteString)
jsonText bytes = do
  rest <- afterString =<< C8.stripPrefix "\"" bytes
  text <- Json.decodeStrict (BS.take (BS.length bytes - BS.length rest) bytes)
  Just (text, rest)

-- | What follows a JSON string, from the bytes after the quote that opens
-- it: the bytes after the quote that closes it, the first one with no
-- backslash before it. Nothing when no quote closes the string.
afterString :: BS.ByteString -> Maybe BS.ByteString
afterString inside = case C8.uncons (C8.dropWhile (`C8.notElem` "\"\\") inside) of
  Just ('"', rest) -> Just rest
  Just (_, escaped) -> afterString (BS.drop 1 escaped)
  Nothing -> Nothing

-- | What follows the JSON value that the bytes start with: Nothing when
-- the value does not end. A string ends at its closing quote, an array
-- or an object at the bracket that closes it, and a number or a word
-- where a comma, a bracket or white space begins.
afterValue :: BS.ByteString -> Maybe BS.ByteString
afterValue bytes = case C8.uncons bytes of
  Just ('"', inside) -> afterString inside
  Just (open, inside) | open `C8.elem` "{[" -> afterBrackets (1 :: Int) inside
  Just _ -> Just (C8.dropWhile (`C8.notElem` ",}] \t\n\r") bytes)
  Nothing -> Nothing
  where
    -- The bytes after the bracket that closes as many brackets as are
    -- open. A bracket inside a string opens and closes nothing.
    afterBrackets 0 rest = Just rest
    afterBrackets depth rest = case C8.uncons rest of
      Just ('"', inside) -> afterBrackets depth =<< afterString inside
      Just (c, more)
        | c `C8.elem` "{[" -> afterBrackets (depth + 1) more
        | c `C8.elem` "}]" -> afterBrackets (depth - 1) more
        | otherwise -> afterBrackets depth more
      Nothing -> Nothing

-- | What a file holds whose JSON has nothing of the answer of signmsg
notSignMsgAnswer :: String
notSignMsgAnswer = "holds JSON, but not the --json answer of signmsg, which is an object with \"address\", \"message\" and \"signature\""

{- Warnings -}

-- | Warnings for messages that are hard to reproduce exactly. A verifier must
-- use the exact signed bytes, but whitespace at the edges of a message and
-- line endings are easily altered when copying it (for example from the
-- armored block, or through email or Windows tools converting LF to CRLF).
-- A single altered byte makes a valid signature fail verification.
messageWarnings :: Text -> [String]
messageWarnings message =
  [ "Warning: The message has leading or trailing whitespace. It is part of\
    \ the signed message and is easily lost when copying it."
  | edgeSpace
  ]
    <> [ "Warning: The message contains line breaks. Line endings are easily\
         \ altered when copying the message (for example LF to CRLF)."
       | lineBreaks
       ]
  where
    edgeSpace =
      not (Text.null message)
        && (isSpace (Text.head message) || isSpace (Text.last message))
    lineBreaks = Text.any (`elem` ['\n', '\r']) message

-- | What verifymsg says, beside its answer, of the readings of a message
-- ('lineEndReadings') and of the one the key signed ('signedReading'), if
-- any.
--
-- A message found valid as written gets nothing. One found valid only
-- without the carriage returns of its file gets a sentence that says so:
-- the answer then holds a message that differs from the bytes of the
-- file, and the same file fails in a wallet that reads them as they are.
-- A message found valid in no reading gets the warnings of
-- 'messageWarnings' for the last reading, without the carriage returns:
-- hw has ruled those out, and says so.
verifyingNotes :: NonEmpty Text -> Maybe Text -> [String]
verifyingNotes readings signed = case signed of
  Just message
    | message == NonEmpty.head readings -> []
    | otherwise -> [carriageReturns <> " The signature is valid for the message without them."]
  Nothing ->
    [carriageReturns <> " The signature is not valid without them either." | length readings > 1]
      <> messageWarnings (NonEmpty.last readings)
  where
    carriageReturns = "The lines of the message end with carriage returns in this file, as Windows writes them."

-- | The warnings of a message that is being signed, with what the signer can
-- do about them
signingWarnings :: Text -> [String]
signingWarnings message =
  warnings
    <> [ "A verifier must use the exact same message or the signature will\
         \ be invalid. Consider using the --json output to copy the message."
       | not (null warnings)
       ]
  where
    warnings = hiddenWarning message <> messageWarnings message

-- | The warning of a message to sign that holds a character a screen does
-- not show as text: a control character, or a format character such as
-- U+202E, which turns the text after it around. The line feed is not one:
-- 'messageWarnings' speaks of the line breaks.
--
-- A terminal obeys such characters. A text that somebody sends to be
-- signed can hold a sequence that erases a line, so that the signer reads
-- another text than the one the key signs. The warning shows the message
-- with each of them written out, on lines of its own, before the mnemonic
-- is asked: the signer can still stop. hw does not refuse the message: a
-- tab, and the marks of a text written from right to left, are part of
-- honest messages.
--
-- Each line of the message starts with two spaces, so that the wrapping
-- of a message keeps it whole ('Haskoin.Wallet.Cli.Wrap.wrapTextWithin').
hiddenWarning :: Text -> [String]
hiddenWarning message =
  [ "Warning: The message holds characters that a screen does not show as text. Here it is with each of them written out, such as \\x1b for an escape:\n\n"
      <> Text.unpack (Text.unlines (("  " <>) <$> Text.splitOn "\n" (visibleLines message)))
      <> "\nOn a terminal, the signed message shows them written out too. The file of --output and the --json output hold the message as it is."
  | Text.any (\c -> isHidden c && c /= '\n') message
  ]

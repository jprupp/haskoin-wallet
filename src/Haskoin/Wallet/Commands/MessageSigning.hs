{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | signmsg and verifymsg: a message signed with the key of an address of
-- the wallet, and the check of a signed message, whoever signed it
-- ("Haskoin.Wallet.Keys.MessageSigning"). verifymsg needs no wallet.
--
-- NoFieldSelectors: the fields of @CheckedMessage@ are named as the
-- variables of the commands, and are read with a dot.
module Haskoin.Wallet.Commands.MessageSigning
  ( cmdSignMsg,
    cmdVerifyMsg,
    showCheckedMessage,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (unless)
import Control.Monad.Except (ExceptT (..))
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.Either (isRight)
import Data.Foldable (find, for_)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, isJust)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Haskoin
import Haskoin.Wallet.Cli.Command
import Haskoin.Wallet.Cli.Prompt
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Cli.Wrap (warn)
import Haskoin.Wallet.Commands.Contact (ownAddressAt)
import Haskoin.Wallet.Commands.Run (runDBResponse, runResponse)
import Haskoin.Wallet.Commands.Scope (workplaceOf)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Address
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Failure (Failure, failWith, orFail)
import Haskoin.Wallet.FileIO
import Haskoin.Wallet.Keys (PoolPath (..), pathStep, poolPathText, readingNetworks)
import Haskoin.Wallet.Keys.MessageSigning
import Haskoin.Wallet.Network (AnyNetwork (..), On (..))
import Haskoin.Wallet.Util
import System.IO (hPutStrLn, stderr)

-- | Sign a message with the key of an address of the wallet. The answer is
-- the signed message, or the --output file its armored block went to.
--
-- An address tells its portfolio, whichever is active. The wallet must
-- hold it. One it has on several networks is the one on the --network,
-- or on the default network ('addressByText'). With a portfolio named by
-- a program, the address must be one of that portfolio, and the command
-- is refused before the mnemonic is asked otherwise ('ownAddressAt').
--
-- A path, such as bip84\/0\/3, names the address the public key of the
-- account derives there, in the portfolio the command works in, the
-- active one unless a program names another, on the --network or the
-- default network, as show derives it ('derivedAddressAt'). It needs no
-- row. The offline computer never gives out an address, since receive
-- runs online, and holds none: a path is how it signs. The signed message
-- names the address as typed, or, for a path, in the form the wallet
-- stores, so that the reader sees which address signed.
--
-- Before the mnemonic is asked, the user reads what the message hides, if
-- anything ('signingWarnings'), and which key signs (@signingWith@): the
-- question is the last moment to stop.
cmdSignMsg :: Config -> SignMsg -> IO Response
cmdSignMsg cfg opts =
  runDBResponse cfg $ do
    work <- workplaceOf cfg
    -- Before the mnemonic is asked, not after
    for_ opts.output checkFileToWrite
    (portfolio, acc, path, On net addr) <- case opts.address of
      NamedByAddress typed -> do
        unless (readsAsAddress typed) $ failWith (notToSignWith typed)
        -- Without a wallet, the refusal of an address it lacks would
        -- point to a path, which needs a wallet too
        _ <- requireWorkPortfolio work
        (portfolio, accId, row) <- ownAddressAt (notHeldToSign typed) cfg work opts.network typed
        acc <- getAccountById accId
        AnyNetwork net <- return (accountNetwork acc)
        addr <- orFail $ textToAddrE net typed
        return (portfolio, acc, addrPath row, On net addr)
      NamedByPath kind addrType index -> do
        portfolio <- requireWorkPortfolio work
        (_, acc) <- chooseAccount cfg portfolio opts.network (Just kind)
        derived <- derivedAddressAt acc addrType index
        return (portfolio, acc, addrDeriv addrType :/ pathStep index, derived)
    let -- The address as hw writes it everywhere, however it was typed: with
        -- the prefix of Bitcoin Cash, which says its network, and a bech32
        -- address in small letters. The block is what the user hands on.
        signer = addrToText addr
    -- Read, and warned about, before the mnemonic is asked, so that the
    -- user can stop. On stderr, to keep the armored block and the --json
    -- output clean.
    message <- messageToSign opts.message
    liftIO $ mapM_ warn $ signingWarnings message
    -- Last before the question, which does not say whose mnemonic it wants
    liftIO $ tell terminal (signingWith signer (PoolPath (accountKind acc) path) portfolio)
    (_, accountPrvKey) <- askSigningKey terminal (portfolioText portfolio) (accountKind acc) net (portfolioIndex portfolio.portfolioRow) (accountXPubKey acc)
    addrKey <- orFail (derivePath path accountPrvKey)
    signature <- encodeSignature <$> orFail (signMessage addr addrKey.key message)
    case opts.output of
      Nothing -> return $ ResponseSignMsg message signature signer
      Just file -> do
        liftEitherIO $ writeTextFile file (signedMessageText signer signature message)
        return $ ResponseFile file

-- | What signmsg says before it asks for the mnemonic: the address whose
-- key signs, its path, its portfolio and its wallet, with the fingerprint
-- of the wallet.
--
-- signmsg finds the portfolio of an address by itself, whichever is
-- active, so the mnemonic it wants may be that of another wallet than
-- the one the user works in: the user would type the words of the wrong
-- one, unseen, before hw could say so. The fingerprint tells the wallets
-- apart on any computer, where the index of a wallet is of this database
-- alone. For a path, the line shows the address the path gives before
-- the key signs for it, where the user had only the signed message to
-- check it on.
signingWith :: Text -> PoolPath -> Portfolio -> String
signingWith signer path portfolio =
  "Signing with the key of "
    <> cs signer
    <> ", at "
    <> cs (poolPathText path)
    <> " in "
    <> portfolioText portfolio
    <> " (fingerprint "
    <> cs (fingerprintToText (walletFingerprint portfolio.portfolioWallet))
    <> ")."

-- | The message signmsg signs: the one typed, or the text of the
-- --message-file ('fileMessage')
messageToSign :: (MonadIO m) => MessageSource -> ExceptT Failure m Text
messageToSign (MessageTyped message) = return message
messageToSign (MessageInFile file) = fileMessage <$> liftEitherIO (readTextFile file)

-- | The refusal of signmsg for a word that is no path and that reads as
-- an address on no network ('readsAsAddress'). It is not said to be an
-- address the wallet lacks (@notHeldToSign@): the path that refusal
-- sends to would not help with a word that is no address.
notToSignWith :: Text -> String
notToSignWith typed =
  cs typed <> " is not an address or a path. signmsg takes the address whose key signs, or its path, such as bip84/0/3, then the message: hw signmsg ADDRESS|PATH MESSAGE"

-- | The refusal of signmsg for an address the wallet does not hold. A
-- computer holds the addresses it gave out, and the offline one gives out
-- none, so the refusal points to the path, which needs no row.
notHeldToSign :: Text -> String
notHeldToSign typed =
  "The wallet has no address "
    <> cs typed
    <> ". A computer holds only the addresses it gave out. On another one, such as the offline computer, give the path of the address instead, as addresses shows it, such as bip84/0/3"

-- | Check a signed message: whether the key of the address signed it. The
-- wallet is not needed: the address can be anyone's. hw reads the address
-- on the network it is written for, shown or hidden, so the user gives no
-- --network (@signerAddress@).
--
-- A message given as an argument is checked byte for byte. The address
-- and the signature are read without the white space a copy adds. One read from
-- a file, the --message-file or the block of a --signed-message-file, is
-- also checked without the carriage returns that the file may have added
-- to its lines ('lineEndReadings'). The answer holds the message that the
-- key signed, and the message as written when it signed none.
cmdVerifyMsg :: Config -> VerifyMsg -> IO Response
cmdVerifyMsg _ opts =
  runResponse $ do
    candidates <- case opts.source of
      -- A copy from a mail or a chat adds white space around the two, and
      -- a mail breaks the line of a long signature, as the block of a
      -- --signed-message-file may (@signedMessageBlocks@)
      Given address signature message -> NonEmpty.singleton . (,False) . (Text.strip address,Text.filter (not . isSpace) signature,) <$> messageReadings message
      InSignedMessageFile file -> signedMessageFromFile file
    checked <- orFail $ signedAmong (checkedMessage opts.network <$> candidates)
    -- On stderr, to keep the --json answer clean
    liftIO . mapM_ warn $
      verifyingNotes checked.readings checked.signed
        <> [note | Nothing <- [checked.signed], note <- signedMessageAsMessage opts.source checked.readings]
        <> [textOutsideMessage file | checked.textOutside, InSignedMessageFile file <- [opts.source]]
    return $ ResponseVerifyMsg (fromMaybe (NonEmpty.head checked.readings) checked.signed) checked.signature checked.address (isJust checked.signed)

-- | What verifymsg says when the file of a signed message holds text
-- outside the block it checked
-- ('Haskoin.Wallet.Keys.MessageSigning.signedMessageBlocksIn')
textOutsideMessage :: FilePath -> String
textOutsideMessage file = "The file " <> file <> " holds text outside the signed message, which the signature does not cover."

-- | Show on the screen the message of a signed message file that
-- verifymsg checked, before its answer, which says \"this message\":
-- given the command and its answer, for any other command nothing.
--
-- The user typed a message given as an argument, and a --message-file
-- is its message whole. The message of a signed message file is a part
-- of the file that hw picked, between two marker lines, and the answer
-- named the address alone: a sentence above the block read as signed,
-- and so did the second of two blocks. hw now shows which text the
-- answer is about.
--
-- It goes on stderr, as the notes of verifymsg do: the answer on stdout
-- stays one line for a script. The caller shows nothing with --json,
-- whose answer holds the message. The lines of the message are not
-- wrapped, and what they hide is written out ('visibleLines'), since a
-- terminal would obey it. An empty line ends the message.
showCheckedMessage :: Command -> Response -> IO ()
showCheckedMessage (CommandVerifyMsg VerifyMsg {source = InSignedMessageFile file}) (ResponseVerifyMsg message _ _ _) = do
  warn ("The message of the file " <> file <> ":")
  Text.hPutStrLn stderr (visibleLines message)
  hPutStrLn stderr ""
showCheckedMessage _ _ = return ()

-- | A signed message that verifymsg checked: its address and its
-- signature as read, the readings of its message, and the reading that
-- the key of the address signed, if any
data CheckedMessage = CheckedMessage
  { address :: Text,
    signature :: Text,
    readings :: NonEmpty Text,
    signed :: Maybe Text,
    -- | Whether its file holds text outside it
    textOutside :: Bool
  }

-- | Check a signed message as read: the reading of its message that the
-- key of its address signed ('signedReading'), or why hw cannot check it
checkedMessage :: Maybe AnyNetwork -> ((Text, Text, NonEmpty Text), Bool) -> Either String CheckedMessage
checkedMessage netM ((address, signature, readings), textOutside) = do
  On net addr <- signerAddress netM address
  signed <- signedReading net addr signature readings
  return (CheckedMessage address signature readings signed textOutside)

-- | The answer for a file that may be read as several signed messages
-- ('signedMessageBlocks'): the first one found signed. A signature that
-- is valid proves what the answer states, the address and the message,
-- whichever way the file is read. When none is signed, the answer is
-- that of the first that hw could check, and else the refusal of the
-- first: the one that signmsg would have written.
signedAmong :: NonEmpty (Either String CheckedMessage) -> Either String CheckedMessage
signedAmong checks = fromMaybe (NonEmpty.head checks) (find isSigned checks <|> find isRight checks)
  where
    isSigned = either (const False) (isJust . (.signed))

-- | The readings of the message verifymsg checks: the one typed, or
-- those of the text of the --message-file ('fileMessage')
messageReadings :: MessageSource -> ExceptT Failure IO (NonEmpty Text)
messageReadings (MessageTyped message) = return (NonEmpty.singleton message)
messageReadings (MessageInFile file) = lineEndReadings . fileMessage <$> liftEitherIO (readTextFile file)

-- | What verifymsg says of a --message-file that holds a whole signed
-- message, when the signature is not valid for its text. The two files
-- that verifymsg reads are easy to take for each other: the file that
-- signmsg --output wrote goes to --signed-message-file, and here hw
-- checked its marker lines, its address and its signature as part of the
-- message. hw says what the file holds and which option reads it. It
-- does not check the file that way by itself: the user named an address
-- and a signature, and the answer is about those.
signedMessageAsMessage :: SignedMessageSource -> NonEmpty Text -> [String]
signedMessageAsMessage (Given _ _ (MessageInFile file)) readings
  | isRight (readSignedMessageBlock (NonEmpty.head readings)) =
      ["The file " <> file <> " holds a signed message: a message with its address and its signature. hw checked the whole text of the file as the message. To check the signed message that the file holds, give the file alone: hw verifymsg --signed-message-file " <> file]
signedMessageAsMessage _ _ = []

-- | The address a message is said to be signed by, with the network it is
-- read on: the --network when it is given. Without it, the address is
-- read on a network that can read it, whether hw shows that network or
-- hides it.
--
-- The text of an address does not always name one network
-- ('readingNetworks'). This seldom matters here. Every network that reads
-- the text reads the same hash from it, and the message is hashed the
-- same way on each network ('signedMessageHash'). One kind of address
-- differs: a P2SH-P2WPKH script is an address of a key only on a network
-- with SegWit ('Haskoin.Wallet.Keys.MessageSigning.keyAddresses'). A
-- legacy text of a script hash is read first on the Bitcoin network of
-- its prefix, which has SegWit, and a CashAddr text only on Bitcoin Cash,
-- so the first network that reads the address gives the answer. Asking
-- for --network, as hw did before, only made the user name a network
-- that changes nothing.
--
-- A hidden network reads the address as a shown one does. The check
-- reads nothing of the wallet and answers with nothing of a network: the
-- address is anyone's, and the answer is valid or not. hw first refused
-- an address that only hidden networks read, as it refuses what the
-- wallet has on hidden networks alone. The user then had to show a
-- network of the own wallet, and hide it again, to check the proof of
-- somebody else. For the same reason the --network of verifymsg may name
-- a hidden network ('Haskoin.Wallet.Cli.Command.networkNamedBy').
signerAddress :: Maybe AnyNetwork -> Text -> Either String (On Address)
signerAddress (Just (AnyNetwork net)) typed = On net <$> textToAddrE net typed
signerAddress Nothing typed = case readingNetworks typed of
  reading : _ -> Right reading
  [] -> Left (notAnAddress typed "any network")

-- | The signed messages that the output of signmsg saved in a file may
-- hold, each with its address, its signature, the readings of its
-- message and whether the file holds text outside it
-- ('readSignedMessage'), or what is wrong with the file
signedMessageFromFile :: FilePath -> ExceptT Failure IO (NonEmpty ((Text, Text, NonEmpty Text), Bool))
signedMessageFromFile file = do
  content <- liftEitherIO $ readTextFile file
  orFail $ first (("The file " <> file <> " ") <>) (readSignedMessage content)

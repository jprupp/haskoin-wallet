{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The command line of the signed messages: signmsg and verifymsg, each
-- with its options and its help. "Haskoin.Wallet.Commands.MessageSigning"
-- runs them.
module Haskoin.Wallet.Cli.Parser.MessageSigning
  ( signMsgCommand,
    verifyMsgCommand,
  )
where

import Control.Applicative (Alternative (..), optional)
import Data.Text (Text)
import Haskoin.Wallet.Cli.Command (Command (..), MessageSource (..), SignMsg (..), SignedMessageSource (..), VerifyMsg (..))
import Haskoin.Wallet.Cli.Completion (walletAddresses)
import Haskoin.Wallet.Cli.Parser.Args
import Haskoin.Wallet.Cli.Parser.Options (everyNetwork, fileCompletion, networkOptionSaying, networkOptionWith)
import Haskoin.Wallet.Database.Address (AddressNamed, readAddressNamed)
import Haskoin.Wallet.Network (AnyNetwork)
import Text.RawString.QQ (r)

{- signmsg -}

-- | signmsg, which signs a message with the key of an address
signMsgCommand :: CommandSpec Command
signMsgCommand =
  CommandSpec
    { name = "signmsg",
      secretUse = SecretOffline,
      summary = "Sign a message with the key of an address",
      details =
        [r|
signmsg signs a message with the key of an address of the wallet, to prove
that you control the address. It asks for the mnemonic of the wallet of that
address, or for the shares of its backup. The signature uses the Bitcoin
Signed Message format, the legacy format of BIP 322. Any wallet can verify a
signature made from a P2PKH address, which starts with 1. A signature made
from a native SegWit address, which starts with bc1q, has the header byte of
BIP 137. The wallets that sign from such an address write and verify that
byte. Some wallets verify no signature from a SegWit address.

Before it asks for the mnemonic, signmsg says which key signs: the address,
its path, its portfolio and its wallet, with the fingerprint of the wallet.
With several wallets, that is the wallet whose mnemonic to type.

The message is signed exactly as given. hw warns about spaces or line breaks
at its start or end. Copying a message easily changes them, and the signature
would then fail to verify. hw also warns about a message that holds
characters a screen does not show, such as an escape that erases a line, and
shows the message with them written out, before it asks for the mnemonic. On
a terminal, the signed message shows them written out too. The file of
--output, the --json output and a pipe hold the message as it is.

With --message-file, hw signs the text of a file in place of a MESSAGE typed
on the command line. This is the way to sign a text of several lines, or a
long one. The message is the text of the file without the line break that
ends the file, which every text file has. The file must be UTF-8 text.
verifymsg --message-file reads the same file the same way.

The address must be one that the wallet holds: one that this computer gave
out. The offline computer gives out no address, since receive runs on the
online computer. On the offline computer, give the path of the address
instead, with its type, such as bip84/0/3. addresses shows the path on the
online computer. signmsg derives the address at the path from the public key
of the account, as show does. The path is in the active portfolio, on
--network or the default network. The signed message names the address, so
you see which address signed. It writes the address as hw shows it, however
you typed it: a Bitcoin Cash address with its prefix, which says its network.
Sign with an address you gave out: a payment to an address far past the
others would not be found.

signmsg prints the signed message as a block of text: the message between two
marker lines, then the address and the signature. With --output, hw writes
that block to a file instead of printing it. verifymsg --signed-message-file
can then check the file. It also reads the --json answer of signmsg, saved to
a file.
|],
      args =
        CommandSignMsg
          <$> (SignMsg <$> signAddressArg <*> messageSource signMsgArg "sign" <*> signedMessageOutputOption <*> signNetworkOption)
    }

-- | The address whose key signs the message of signmsg, or its path in the
-- active portfolio
signAddressArg :: Args AddressNamed
signAddressArg =
  argument (eitherReader readAddressNamed) $
    metavar "ADDRESS|PATH"
      <> completer (mkCompleter walletAddresses)
      <> help "The address whose key signs the message. It must be an address that this wallet holds. Or give a path, such as bip84/0/3. It names the address at that path in the active portfolio, whether the wallet holds it or not. Use a path on the offline computer."

-- | The network of signmsg: that of an address the wallet has on several,
-- or that of the account of a path, which the path does not say
signNetworkOption :: Args (Maybe AnyNetwork)
signNetworkOption =
  networkOptionWith "With an address: the network to find the address on, when the wallet has it on several networks. Without it, the only network that has the address, or else the default network. With a path: the network of the account of the path. Without it, the default-network of the configuration file, or btc."

-- | The message signmsg signs
signMsgArg :: Args Text
signMsgArg =
  strArgument $
    metavar "MESSAGE"
      <> help "The message to sign. Quote it if it has spaces. A message that starts with a dash goes after --, with the options before --: hw signmsg ADDRESS -- \"-1 btc to Bob\"."

-- | The message of signmsg or of verifymsg: its argument, or the file
-- that --message-file names in its place. The help of the option says
-- what the command does with the message.
messageSource :: Args Text -> String -> Args MessageSource
messageSource typed verb =
  (MessageTyped <$> typed)
    <|> ( MessageInFile
            <$> strOption
              ( long "message-file"
                  <> metavar "FILENAME"
                  <> fileCompletion
                  <> help ("Read the message to " <> verb <> " from this file, in place of MESSAGE: the text of the file, without the line break that ends the file.")
              )
        )

-- | The file to write the armored block to. It is -o, as the file of a
-- transaction is in the other commands.
signedMessageOutputOption :: Args (Maybe FilePath)
signedMessageOutputOption =
  optional . strOption $
    short 'o'
      <> long "output"
      <> metavar "FILENAME"
      <> fileCompletion
      <> help "Write the signed message to this file instead of printing it. The file must not exist yet."

{- verifymsg -}

-- | verifymsg, which checks the signature of a message
verifyMsgCommand :: CommandSpec Command
verifyMsgCommand =
  CommandSpec
    { name = "verifymsg",
      secretUse = NoSecret,
      summary = "Check the signature of a message",
      details =
        [r|
verifymsg checks that the key of ADDRESS signed MESSAGE. SIGNATURE is the
signature that signmsg or another wallet made. The address can be anyone's:
a P2PKH address, which starts with 1, or a SegWit address of one key, native
or wrapped, which starts with bc1q or 3. A signature from a SegWit address
is valid when its key gives the address, whatever header byte the wallet
that signed chose. Bitcoin Cash has no SegWit, so there the address must be
a P2PKH address.

verifymsg needs no --network. hw finds the network from the address itself,
among all the networks, those it hides too: the check reads nothing of the
wallet. A message is signed the same way on every network, so the network
does not change the answer.

Give the message exactly as it was signed. A single changed byte makes the
signature invalid. With --message-file, the message is the text of a file,
without the line break that ends the file, as signmsg --message-file signs
it.

hw exits with 0 only when the signature is valid. It exits with 1 when the
signature is invalid, and also when it could not check it, as with a file it
cannot read. A script that must tell the two apart reads the --json answer:
an invalid signature gives "valid": false, and a check that hw could not make
gives "type": "error".

A script that gives hw a value it did not write, as the signature of
someone else, puts the value after -- or after its option. Before --, hw
reads --help among the arguments as a request for its help, which ends
with 0. So a script runs hw verifymsg -- ADDRESS SIGNATURE MESSAGE.

With --signed-message-file, hw reads the address, the signature and the
message from one file, which holds the output of signmsg. The file holds the
block of text that signmsg prints, which other wallets write too, or the
--json answer of signmsg. In the block, the message is everything between the
first marker line and the last signature marker line, exactly as it is, so a
message may hold a marker line too. After the signature marker come the
address, then the signature. When text with a signature marker of its own
follows the block, as a second block does, the signature is not valid for the
message read that way: hw then checks the message that ends at each earlier
signature marker, the nearest first, and answers with the first one whose
signature is valid. hw checks eight messages at most: those that end at the
seven markers nearest to the end, and the one that ends at the first marker.

You did not type the message of such a file, so hw shows the message it
checked, above its answer. The answer is about that message alone. hw says
that the file holds text outside the signed message, which the signature does
not cover, when the file holds other text above or below the signed message,
a marker line with other words than those of signmsg and of hw 0.10, or a
header line beside the address and the signature. Of a JSON file, hw says the same when it holds
a key other than type, address, message and signature, or a key written
twice.

A file saved on Windows, or by a mail program, may end each line with a
carriage return that the signer did not write. When the signature is not
valid for the message as the file has it, hw checks the message without these
carriage returns too, and says so when the signature is valid that way. The
answer then holds the message without them. hw does this for the message of
a --message-file and for the block of a --signed-message-file.
|],
      args = CommandVerifyMsg <$> (VerifyMsg <$> source <*> verifyNetworkOption)
    }
  where
    source =
      (Given <$> verifyAddressArg <*> signatureArg <*> messageSource verifyMsgArg "check")
        <|> (InSignedMessageFile <$> signedMessageFileOption)

-- | The network of verifymsg, which the user seldom needs: hw reads the
-- address on any network that reads it. It is kept for a user who wants
-- the address read on one network alone, and refused when it is not an
-- address there. It may be a hidden network, unlike the --network of the
-- other commands ('Haskoin.Wallet.Cli.Command.networkNamedBy'), so its
-- help does not say that it is one of the networks hw shows.
verifyNetworkOption :: Args (Maybe AnyNetwork)
verifyNetworkOption =
  networkOptionSaying ("Read the address as an address of this network only: " <> everyNetwork <> ". It may be a network hw hides. Without it, hw takes the address on any network where it is valid. The answer is the same on each network.")

-- | --signed-message-file of verifymsg: the file that holds what signmsg
-- wrote, in place of the three arguments.
--
-- The option is named after what its file holds, as --message-file,
-- --key-file and --address-file are. It was --input, the name of the file
-- of a transaction in the other commands. With two files that verifymsg
-- reads, that name no longer said which one: the message, as a user of
-- signmsg expects of its input, or the signed message.
signedMessageFileOption :: Args FilePath
signedMessageFileOption =
  strOption $
    long "signed-message-file"
      <> metavar "FILENAME"
      <> fileCompletion
      <> help "Read the address, the signature and the message from this file, in place of the three arguments. It holds the output of signmsg: the block of text that signmsg prints, or its --json answer."

-- | The address verifymsg checks the signature against
verifyAddressArg :: Args Text
verifyAddressArg =
  strArgument $
    metavar "ADDRESS"
      <> help "The address that is said to have signed the message"

-- | The signature verifymsg checks, in base64
signatureArg :: Args Text
signatureArg =
  strArgument $
    metavar "SIGNATURE"
      <> help "The signature in base64, as signmsg writes it"

-- | The message verifymsg checks the signature of
verifyMsgArg :: Args Text
verifyMsgArg =
  strArgument $
    metavar "MESSAGE"
      <> help "The message, exactly as it was signed. A message that starts with a dash goes after --, with the options before --."

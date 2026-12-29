{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The answers of the commands, as hw prints them for a person, and the
-- next steps of a payment. Each part of an answer names what it is with a
-- 'Style', as the help does: a field, an amount, an account, a command to
-- type. "Haskoin.Wallet.Cli.Style" says how each one looks, so that the help
-- and the answers speak the same colours.
--
-- An answer is a document of lines. A line that may be missing, such as
-- the label of an address, comes as a list of none or one line.
--
-- This module is the way in: 'prettyPrinter' prints the answer of a
-- command, and 'responsePrinter' makes its document. The documents are made
-- in the modules below this one, in three layers. A module uses the layers
-- under its own, and never a module above it.
--
-- The parts every answer is made of:
--
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Base": text, fields, sentences,
--   amounts, times, confirmations and tags
--
-- What several kinds of answers share:
--
-- * "Haskoin.Wallet.Cli.PrettyPrinter.CommandLine": a command line the user
--   can copy
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Place": the portfolio an answer is
--   about, and the paths of its addresses
-- * "Haskoin.Wallet.Cli.PrettyPrinter.AddressWords": an address on a line,
--   of the wallet or of the address book
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Table": the tables of --tabular
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Balance": the amounts of a balance
--
-- The answers, in modules named as those of "Haskoin.Wallet.Commands":
--
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Portfolio": mnemonics, wallets,
--   portfolios and their table
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Config": what setconfig and
--   showconfig answer
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Sync": syncs
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Tag": tags
-- * "Haskoin.Wallet.Cli.PrettyPrinter.WalletFile": the file of a wallet and
--   its import
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Backup": database files and backups
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Address": addresses, balances and
--   their tables
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Coin": coins and their table
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Transaction": transactions, the
--   tables of txs and pendingtxs
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Activity": the months of activity
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Payment": what a command says before
--   it prepares a payment, and fee rates
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Sweep": sweeps
-- * "Haskoin.Wallet.Cli.PrettyPrinter.BumpFee": what bumpfee asks
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Contact": the address book
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Indexer": the indexer that hw runs
-- * "Haskoin.Wallet.Cli.PrettyPrinter.Listing": the sections and the rows
--   of a listing
-- * "Haskoin.Wallet.Cli.PrettyPrinter.NextSteps": the next steps
module Haskoin.Wallet.Cli.PrettyPrinter
  ( -- * Printing an answer
    prettyPrinter,
    responsePrinter,

    -- * The modules of the answers
    module Haskoin.Wallet.Cli.PrettyPrinter.Base,
    module Haskoin.Wallet.Cli.PrettyPrinter.CommandLine,
    module Haskoin.Wallet.Cli.PrettyPrinter.Place,
    module Haskoin.Wallet.Cli.PrettyPrinter.AddressWords,
    module Haskoin.Wallet.Cli.PrettyPrinter.Table,
    module Haskoin.Wallet.Cli.PrettyPrinter.Balance,
    module Haskoin.Wallet.Cli.PrettyPrinter.Config,
    module Haskoin.Wallet.Cli.PrettyPrinter.Portfolio,
    module Haskoin.Wallet.Cli.PrettyPrinter.Sync,
    module Haskoin.Wallet.Cli.PrettyPrinter.Tag,
    module Haskoin.Wallet.Cli.PrettyPrinter.WalletFile,
    module Haskoin.Wallet.Cli.PrettyPrinter.Backup,
    module Haskoin.Wallet.Cli.PrettyPrinter.Address,
    module Haskoin.Wallet.Cli.PrettyPrinter.Coin,
    module Haskoin.Wallet.Cli.PrettyPrinter.Transaction,
    module Haskoin.Wallet.Cli.PrettyPrinter.Activity,
    module Haskoin.Wallet.Cli.PrettyPrinter.Payment,
    module Haskoin.Wallet.Cli.PrettyPrinter.Sweep,
    module Haskoin.Wallet.Cli.PrettyPrinter.BumpFee,
    module Haskoin.Wallet.Cli.PrettyPrinter.Contact,
    module Haskoin.Wallet.Cli.PrettyPrinter.Listing,
    module Haskoin.Wallet.Cli.PrettyPrinter.NextSteps,
  )
where

import Control.Monad
import Data.List (intercalate, intersperse)
import Data.Maybe (fromMaybe, maybeToList)
import Data.String.Conversions (cs)
import qualified Data.Text.IO as Text
import Data.Time (getCurrentTime)
import Haskoin
import Haskoin.Wallet.Amounts
import Haskoin.Wallet.Cli.Command (AddressCode (..), CoinsListed, TxShown (..), WordsLayout (..))
import Haskoin.Wallet.Cli.PrettyPrinter.Activity
import Haskoin.Wallet.Cli.PrettyPrinter.Address
import Haskoin.Wallet.Cli.PrettyPrinter.AddressWords
import Haskoin.Wallet.Cli.PrettyPrinter.Backup
import Haskoin.Wallet.Cli.PrettyPrinter.Balance
import Haskoin.Wallet.Cli.PrettyPrinter.Base
import Haskoin.Wallet.Cli.PrettyPrinter.BumpFee
import Haskoin.Wallet.Cli.PrettyPrinter.Coin
import Haskoin.Wallet.Cli.PrettyPrinter.CommandLine
import Haskoin.Wallet.Cli.PrettyPrinter.Config
import Haskoin.Wallet.Cli.PrettyPrinter.Contact
import Haskoin.Wallet.Cli.PrettyPrinter.Indexer (indexerAnswerDoc)
import Haskoin.Wallet.Cli.PrettyPrinter.Listing
import Haskoin.Wallet.Cli.PrettyPrinter.NextSteps
import Haskoin.Wallet.Cli.PrettyPrinter.Payment
import Haskoin.Wallet.Cli.PrettyPrinter.Place
import Haskoin.Wallet.Cli.PrettyPrinter.Portfolio
import Haskoin.Wallet.Cli.PrettyPrinter.Sweep
import Haskoin.Wallet.Cli.PrettyPrinter.Sync
import Haskoin.Wallet.Cli.PrettyPrinter.Table
import Haskoin.Wallet.Cli.PrettyPrinter.Tag
import Haskoin.Wallet.Cli.PrettyPrinter.Transaction
import Haskoin.Wallet.Cli.PrettyPrinter.WalletFile
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Config.View (View (..))
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Database.Tag (TagWidths (..))
import Haskoin.Wallet.Failure (failureText)
import Haskoin.Wallet.Keys.MessageSigning (signedMessageText)
import Haskoin.Wallet.Network (AnyNetwork (..), On (..))
import Haskoin.Wallet.ShortId (shortHashText)
import Haskoin.Wallet.Util (visibleLines)
import Prettyprinter (indent, vcat)
import System.Exit
import System.IO (Handle, hIsTerminalDevice, stdout)

-- | Print the answer of a command. A listing shows each element in the
-- view given, and an address that goes with a code shows it on a terminal.
-- The words of a new secret come in the layout given. A portfolio is
-- named with its wallet or not, as given: the answer does not say it,
-- since it follows from the wallets of the database ('WalletNaming').
-- Which coins a transaction just prepared lists below it is given too:
-- it follows from the command.
prettyPrinter :: UnitChoice -> View -> WalletNaming -> AddressCode -> TxShown -> CoinsListed -> WordsLayout -> Response -> IO ()
prettyPrinter choice view naming code shown listed layout res = do
  responsePrinter stdout choice view naming code shown listed layout res
  when (responseFailed res) exitFailure

-- | Print the answer of a command on the handle, as 'prettyPrinter' does on
-- stdout, without the exit status of a failure
responsePrinter :: Handle -> UnitChoice -> View -> WalletNaming -> AddressCode -> TxShown -> CoinsListed -> WordsLayout -> Response -> IO ()
responsePrinter out choice view naming code shown listed layout answer =
  case answer of
    -- A transaction just signed, shown in full before the secret was asked
    ResponseTx (On _ (Placed _ info)) _ | SignedTx fileM <- shown -> renderOn out $ signedDoc fileM info
    ResponseOutsideTx (On _ info) | SignedTx fileM <- shown -> renderOn out $ signedDoc fileM info
    -- A transaction just sent, shown in full before too: by send,
    -- sendall or sweep before the secret, by broadcast before its question
    ResponseSentPending (On _ (Placed _ info)) after _ | SentTx <- shown -> renderOn out $ withSyncAfter after (sentDoc info)
    -- The transaction broadcast --yes sent, as the wallet held it
    ResponseSentPending (On net (Placed portfolio info)) after activeM -> do
      shownTx <- txAnswerDoc naming net (Just (SeenFrom portfolio activeM)) choice info
      renderOn out $ withSyncAfter after shownTx
    -- The listings, which the screen reads in chunks ('sectionsPrinter')
    ResponsePortfolios {} -> listing
    ResponseAddresses {} -> listing
    ResponseBalances {} -> listing
    ResponseTxs {} -> listing
    ResponsePendingTxs {} -> listing
    ResponseCoins {} -> listing
    ResponseContacts {} -> listing
    ResponseError err -> renderOn out $ errorDoc (cs (failureText err))
    -- The sheet is right below the words it is for. The warning is
    -- apart, below what was created and above the step that switches to
    -- it, so that it is read before the switch.
    ResponseNewPortfolio secretM masterKeyM portfolio active warningM sheetM ->
      renderOn out . vcat . intersperse mempty $
        [secretDoc layout secret | Just secret <- [secretM]]
          <> [secretSheetDoc secret sheet | Just secret <- [secretM], Just sheet <- [sheetM]]
          <> [masterKeyDoc key | Just key <- [masterKeyM]]
          <> [newPortfolioDoc portfolio active]
          <> [sentence (wordsOf (cs warning)) `withStyle` Waiting | Just warning <- [warningM]]
    ResponsePortfolio portfolio -> renderOn out =<< listedPortfolioDoc choice portfolio
    -- The outcome first, then the portfolio as portfolios shows it
    ResponseSwitched portfolio -> do
      portfolioDoc <- listedPortfolioDoc choice portfolio
      renderOn out $ vcat [prose ("The active portfolio is now " <> refText (viewRef portfolio) <> "."), portfolioDoc]
    -- In green when the mnemonic matches, in red otherwise. The master
    -- private key is below, apart, as newportfolio shows it.
    ResponseChecked _ matches said masterKeyM ->
      renderOn out . vcat . intersperse mempty $
        proseIn (if matches then Good else Failure) (cs said) : [masterKeyDoc key | Just key <- [masterKeyM]]
    -- What was deleted, then the backup hw made of it first
    ResponseDeleted said backupM ->
      renderOn out . vcat $
        proseIn Good (cs said) : maybe [] (backupFilesDocs "Before that, the database was copied to") backupM
    -- No key written: the user was asked about every setting, and the
    -- file held every answer already
    ResponseSetConfig [] file _ -> renderOn out (flow (wordsOf "Nothing changed in" <> [styled UserText file]))
    -- The keys written, then where the journal is kept from now on, or
    -- that it is gone, when the command turned it on or off
    ResponseSetConfig settings file journalM ->
      renderOn out . vcat $
        settingRowsDoc settings
          <> [flow (wordsOf "Written to" <> [styled UserText file])]
          <> [journalSwitchDoc switched | Just switched <- [journalM]]
    -- The keys of the file, then the active portfolio of the database,
    -- apart from them. No key asked for leaves the file out too.
    ResponseShowConfig settings file active ->
      renderOn out . vcat . intersperse mempty $
        [vcat (settingRowsDoc settings <> [flow (wordsOf "Read from" <> [styled UserText file])]) | not (null settings)]
          <> maybeToList (activeShownDoc active)
    ResponseFile f -> renderOn out $ flow (wordsOf "Written to" <> [styled UserText f])
    ResponseBackup database labels ->
      renderOn out $
        vcat
          [ flow (wordsOf "The database was copied to" <> [styled UserText database]),
            flow (wordsOf "Its labels were written to" <> [styled UserText labels])
          ]
    ResponseRestored file contents backupM damagedM -> renderOn out =<< restoredAnswerDoc file contents backupM damagedM
    ResponseBackups backups -> do
      now <- getCurrentTime
      renderOn out (backupsDoc now backups)
    ResponseIndexer done -> renderOn out (indexerAnswerDoc done)
    ResponseImport report active -> renderOn out $ importDoc report active
    ResponseWalletFile file contents -> renderOn out $ walletFileAnswerDoc file contents
    ResponseDatabaseFile file contents -> renderOn out =<< databaseFileAnswerDoc file contents
    -- The code of an address is for a terminal only
    ResponseAddress ref addr funds tags contactM followedM activeM -> do
      onScreen <- hIsTerminalDevice out
      renderOn out =<< addressAnswerDoc naming (if onScreen then code else WithoutCode) choice activeM ref addr funds tags contactM followedM
    ResponseTags uses -> renderOn out (tagUsesDoc uses)
    ResponseTagRenamed old use -> renderOn out (tagRenamedDoc old use)
    ResponseTagMerged old use -> renderOn out (tagMergedDoc old use)
    ResponseTagDeleted use -> renderOn out (tagDeletedDoc use)
    ResponseContact net contact -> renderOn out =<< contactAnswerDoc net contact
    ResponseContactDeleted _ contact -> renderOn out (contactDeletedDoc contact)
    ResponseDerivedAddr ref path addr -> renderOn out $ derivedAddrDoc naming ref path addr
    ResponseCoin kind (On net (Placed portfolio coin)) activeM ->
      renderOn out =<< coinAnswerDoc naming choice activeM (AccountRef (Place portfolio (AnyNetwork net)) kind) coin
    ResponseTx (On net (Placed portfolio txInfo)) activeM ->
      renderOn out =<< txAnswerDoc naming net (Just (SeenFrom portfolio activeM)) choice txInfo
    ResponseLabelledTxs edit held activeM -> renderOn out =<< editedTxDoc naming choice edit activeM held
    -- Each portfolio's view of the transaction, a blank line between them
    ResponseHeldTxs held activeM -> renderOn out =<< heldTxsDoc naming choice activeM held
    ResponsePrepared (On net prepared) activeM -> renderOn out =<< preparedDoc naming choice listed net prepared activeM
    ResponseSweep (On net swept) activeM -> renderOn out =<< sweepDoc naming choice net swept activeM
    ResponseOutsideTx (On net txInfo) -> renderOn out =<< txAnswerDoc naming net Nothing choice txInfo
    ResponseSentTx net h after ->
      renderOn out . withSyncAfter after $
        vcat
          [ field 9 "Sent" <> text (cs $ txHashToHex h),
            indent 2 $ field 9 "Short id" <> text (shortHashText h),
            indent 2 $ field 9 "Network" <> text net.name
          ]
    -- By the hash pendingtxs showed: the id of a signed transaction. The
    -- coins it spent are free to spend again, and the change addresses it
    -- paid are free for the next transaction.
    ResponseDeleteTx nosigH txidM coins addrs ->
      renderOn out $
        vcat
          [ field 9 "Deleted" <> styled PendingHash (cs $ txHashToHex deleted),
            indent 2 $ field 9 "Short id" <> styled PendingHash (shortHashText deleted),
            indent 2 $ field 9 "Freed" <> freed
          ]
      where
        deleted = fromMaybe nosigH txidM
        freed = case [counted coins "coin" "coins" | coins > 0] <> [counted addrs "change address" "change addresses" | addrs > 0] of
          [] -> text "nothing"
          parts -> prose (intercalate ", " parts)
    -- As it is, byte for byte, as signmsg --output writes it: verifymsg
    -- reads it back, and other wallets check the message exactly. Not on
    -- a terminal, which would obey an escape of the message and show
    -- another text than the one signed: there, what the message hides is
    -- written out, but its line breaks. signmsg warned of it before the
    -- mnemonic ("Haskoin.Wallet.Keys.MessageSigning".'hiddenWarning').
    ResponseSignMsg m s a -> do
      onScreen <- hIsTerminalDevice out
      Text.hPutStr out $ signedMessageText a s (if onScreen then visibleLines m else m)
    -- In green when the signature is valid, in red otherwise
    ResponseVerifyMsg _ _ addr valid ->
      renderOn out $
        if valid
          then proseIn Good ("The key of " <> cs addr <> " signed this message")
          else proseIn Failure ("This is not a signature of this message by the key of " <> cs addr)
    -- The networks left out last, where the user sees them
    ResponseSync results notServed notSynced held wallets ->
      renderOn out . vcat . intersperse mempty $
        [syncResultsPrinter choice wallets results | not (null results)]
          <> [heldContactsDoc naming held | not (null held)]
          <> [noServerDoc notServed | not (null notServed)]
          <> [failedNetworksDoc "not synced" notSynced | not (null notSynced)]
    ResponseRecover searched gap walletM created results elsewhere bitcoinLeftOut notServed notSearched activeM hintM ->
      renderOn out . vcat . intersperse mempty $
        [vcat (recoveredDoc searched gap (walletShownIndex <$> walletM) created : [activeDoc active | Just active <- [activeM], not (null created)] <> [prose (cs hint) | Just hint <- [hintM]])]
          <> [syncResultsPrinter choice (maybeToList walletM) results | not (null results)]
          <> [foreignFundsDoc choice elsewhere | not (null elsewhere)]
          <> [bitcoinLeftOutDoc | bitcoinLeftOut]
          <> [noServerDoc notServed | not (null notServed)]
          <> [failedNetworksDoc "left out" notSearched | not (null notSearched)]
    ResponseActivity groups -> renderOn out $ activityDoc choice naming groups
    ResponseFees net rates -> do
      now <- getCurrentTime
      renderOn out $ feeRatesDoc net now rates
  where
    -- The screen reads
    -- a listing chunk by chunk ('chunkDoc'), with the widths of the tags
    -- of the database: an answer printed whole here gives the columns of
    -- tags of a table the width of their heading.
    listing = mapM_ (renderOn out . listingDoc) =<< sectionsPrinter choice view naming (TagWidths 0 0 0) answer
    withSyncAfter after sent = vcat (intersperse mempty (sent : syncAfterDocs naming choice after))

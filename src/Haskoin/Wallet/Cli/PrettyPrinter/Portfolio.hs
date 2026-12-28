{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The answers about wallets and portfolios: a new mnemonic or its shares,
-- the line of a wallet, the portfolios of a listing under their wallets and
-- in their table, and what newportfolio and recover say of the portfolios
-- they made.
module Haskoin.Wallet.Cli.PrettyPrinter.Portfolio
  ( mnemonicDoc,
    sharesDoc,
    secretDoc,
    secretSheetDoc,
    masterKeyDoc,
    walletLine,
    describedBy,
    portfolioLine,
    listedWalletDocs,
    listedPortfolioDoc,
    walletDoc,
    activeMarkDoc,
    compactPortfolioDoc,
    verbosePortfolioDoc,
    portfolioTableColumns,
    portfolioRowDocs,
    newPortfolioDoc,
    activeDoc,
    recoveredDoc,
  )
where

import Data.Function (on)
import Data.List (intersperse, sort)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.List.Split (chunksOf)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, ZonedTime, utcToZonedTime)
import Haskoin
import Haskoin.Wallet.Amounts
import Haskoin.Wallet.Cli.Command (WordsLayout (..))
import Haskoin.Wallet.Cli.PrettyPrinter.Balance (heldAmountCell, notSyncedWords, shortBalanceFigures, waitingAmount, waitingAmountCell)
import Haskoin.Wallet.Cli.PrettyPrinter.Base (amountPrinter, andList, andListWords, block, cellsLine, columns, commaList, countPrinter, counted, dayText, field, flow, goingOn, labelWord, leftCell, orList, prose, proseIn, rblock, secondText, sentence, styled, text, withStyle, wordsOf)
import Haskoin.Wallet.Cli.PrettyPrinter.Place (refText)
import Haskoin.Wallet.Cli.PrettyPrinter.Table (Column (..), Side (..), amountColumn, column, tableLine, widestCell)
import Haskoin.Wallet.Cli.Response
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Config.View (View (..))
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.BestBlock (LastSync (..))
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Keys (kindName)
import Haskoin.Wallet.Network (AnyNetwork)
import Haskoin.Wallet.Util (ZoneAt, localZonesAt)
import Numeric.Natural (Natural)
import Prettyprinter (Doc, hsep, indent, pageWidth, pretty, vcat, (<+>))

{- Mnemonics -}

-- | A new mnemonic: what it is and where its entropy came from, then its
-- words in the layout given
mnemonicDoc :: WordsLayout -> Text -> [Text] -> Doc Style
mnemonicDoc layout source ws = vcat [heading, wordsDoc layout ws]
  where
    heading = flow (wordsOf ("Mnemonic of " <> show (length ws) <> " words,") <> (styled Muted <$> words ("from " <> cs source)))

-- | The shares of a new backup: how many they are, of how many words, how
-- many of them rebuild the seed and where their entropy came from, then
-- each share under its number, a blank line between them, its words in
-- the layout given
sharesDoc :: WordsLayout -> Text -> Natural -> [[Text]] -> Doc Style
sharesDoc layout source threshold shares =
  vcat . intersperse mempty $ heading : [vcat [text ("Share " <> show i), wordsDoc layout share] | (i, share) <- zip [1 :: Natural ..] shares]
  where
    heading = flow (wordsOf ("Backup in " <> counted (fromIntegral (length shares)) "share" "shares" <> " of " <> show (maybe 0 length (listToMaybe shares)) <> " words, " <> needed <> ",") <> (styled Muted <$> words ("from " <> cs source)))
    needed
      | length shares == 1 = "which is the whole backup"
      | otherwise = "any " <> show threshold <> " of them rebuild the seed"

-- | The words of a mnemonic or of a share in the layout given
-- ('WordsLayout').
--
-- In numbered columns, four words are on a line, each after its number. A
-- word of the BIP39 list has at most 8 letters, and so has one of the
-- SLIP-39 list. A screen too narrow for four takes as many words on a
-- line as fit, the same number on every line: two on a screen of 40
-- columns. The numbers then still run down each column in steps.
--
-- On one line, the words have a space between them and nothing else, not
-- even the indent of the columns: a line selected whole on the terminal
-- holds the words alone. The line is one text, which the layout never
-- breaks. A break would make two lines to copy. 24 words are wider than
-- most terminals, which wrap the line on the screen only, and copy it as
-- one.
wordsDoc :: WordsLayout -> [Text] -> Doc Style
wordsDoc OneLine ws = styled Secret (cs (Text.unwords ws))
wordsDoc NumberedColumns ws =
  indent 2 . pageWidth $ \page ->
    vcat (cellsLine . map numbered <$> chunksOf (wordsOnLine page) (zip [1 :: Natural ..] ws))
  where
    numbered (i, w) =
      let number = rblock 2 (show i) <> "."
       in leftCell wordWidth (number <> " " <> cs w) (styled Field number <+> styled Secret (cs w))
    -- A number, a space and a word of 8 letters
    wordWidth = 12
    -- Each word takes its column and the two spaces after it, and the
    -- line starts two columns in
    wordsOnLine page = maybe 4 (\screen -> max 1 (min 4 (screen `div` (wordWidth + 2)))) (screenOf page)

-- | The secret newportfolio made, which it shows once, its words in the
-- layout given
secretDoc :: WordsLayout -> NewSecret -> Doc Style
secretDoc layout (NewMnemonic source ws) = mnemonicDoc layout source ws
secretDoc layout (NewShares source threshold shares) = sharesDoc layout source threshold shares

-- | Where the sheet is that newportfolio wrote for the secret it made:
-- a PDF file to print, with a line for each word. It is named right
-- below the words, where the user is about to look for paper. The
-- sentence says what to do with the file, since nothing was asked for it.
--
-- The file is on a line of its own, with nothing else on it, not even an
-- indent, as the master private key is: the two together are wider than
-- 80 columns, and a line selected whole on the terminal holds the path
-- alone, to give it to a program that prints.
secretSheetDoc :: NewSecret -> FilePath -> Doc Style
secretSheetDoc secret file = vcat [prose (toPrint <> ":"), styled UserText file]
  where
    toPrint = case secret of
      NewMnemonic _ _ -> "A sheet to print, to write the mnemonic on"
      NewShares _ _ [_] -> "A sheet to print, to write the share on"
      NewShares {} -> "A sheet to print, with a page to write each share on"

-- | The master private key of a wallet, which --show-master-key asks
-- for: newportfolio shows it once, for the secret it made, and
-- checkmnemonic for a secret that matches. The key is on a line of its own,
-- with nothing else on it, not even an indent: a line selected whole on
-- the terminal holds the key alone, and a script takes the line that
-- starts with xprv. The key is one text of 111 characters, which the
-- layout never breaks at 80 columns.
masterKeyDoc :: Text -> Doc Style
masterKeyDoc key = vcat ["Master private key", styled Secret (cs key)]

{- Wallets -}

-- | The line of a wallet: its name, its fingerprint after the word that
-- says what it is, then the cells given, such as its description.
--
-- Every view that lists wallets starts a wallet with this line, and puts
-- its portfolios under it: the listing of the portfolios, the view of a
-- database file and that of a file of a wallet. So a wallet reads the
-- same wherever the user meets it.
--
-- The fingerprint is what names a wallet for good: the name follows an
-- index, which a deleted wallet frees. It is written after the word
-- fingerprint, since eight hexadecimal digits alone read as the short id
-- of a transaction or of a coin, and a user who looks for the fingerprint
-- looks for the word.
walletLine :: Natural -> Fingerprint -> [Doc Style] -> Doc Style
walletLine index fingerprint cells =
  columns $
    [ pretty (walletName index) `withStyle` Account,
      flow ["fingerprint", pretty (fingerprintToText fingerprint)]
    ]
      <> cells

-- | The description of a wallet or of a portfolio, as a cell of its line
-- ('walletLine', 'portfolioLine'): none when it has none
describedBy :: Text -> [Doc Style]
describedBy description = [labelWord description | not (Text.null description)]

{- Portfolios -}

-- | The portfolios of a listing, in the view asked for: a document for
-- each wallet, with its portfolios under its line ('walletDoc'), their
-- times in the time zone of the computer.
--
-- The portfolios of a wallet must follow each other, as the listing gives
-- them, and come in one chunk, as a listing read whole does: a wallet cut
-- in two would show its line twice.
listedWalletDocs :: View -> UnitChoice -> [PortfolioView] -> IO [Doc Style]
listedWalletDocs view choice portfolios = do
  zoneAt <- localZonesAt (concatMap timesOf portfolios)
  return $ walletDoc view choice zoneAt <$> NonEmpty.groupBy ((==) `on` (refWallet . viewRef)) portfolios
  where
    timesOf portfolio = viewCreated portfolio : concatMap syncTimes (mapMaybe networkViewLastSync (viewNetworks portfolio))
    syncTimes synced = [synced.lastSyncTime, synced.lastSyncBlockTime]

-- | One portfolio as the listing of the portfolios shows it, under the
-- line of its wallet: what switch and label answer with
listedPortfolioDoc :: UnitChoice -> PortfolioView -> IO (Doc Style)
listedPortfolioDoc choice portfolio = vcat <$> listedWalletDocs Compact choice [portfolio]

-- | A wallet with its portfolios, their times in the zones given: the
-- line of the wallet, with its fingerprint and its description when it
-- has one ('walletLine'), then its portfolios under it, indented, in the
-- view asked for, a blank line between two of them.
--
-- The listing was once flat: each portfolio named its wallet on its first
-- line, repeated the description of the wallet under it, and gave the
-- fingerprint in the verbose view alone, among the descriptors. A
-- fingerprint and a description are of the wallet, so they are said once,
-- on its line, in every view.
walletDoc :: View -> UnitChoice -> ZoneAt -> NonEmpty PortfolioView -> Doc Style
walletDoc view choice zoneAt portfolios =
  vcat $
    walletLine (refWallet (viewRef first)) (viewFingerprint first) (describedBy (viewWalletDescription first))
      : intersperse mempty (indent 2 . portfolioDoc <$> NonEmpty.toList portfolios)
  where
    -- Any of them names the wallet
    first = NonEmpty.head portfolios
    portfolioDoc = case view of
      Verbose -> verbosePortfolioDoc choice zoneAt
      -- The table is laid out by sectionsPrinter ('portfolioRowDocs')
      _ -> compactPortfolioDoc choice zoneAt

-- | The first line of a portfolio, given whether it is the active one,
-- its index and its description: the mark of the active one, its name,
-- and its description when it has one. The line of its wallet is above
-- it ('walletDoc'). The mark is a column of its own before the name, a *
-- for the active portfolio and a space for the others, so that the names
-- line up and the eye finds the active one at the edge of the portfolios.
-- The lines under the first one are indented past the mark.
--
-- The listing of the portfolios starts a portfolio with it, and so does
-- the answer of sync and recover, which puts the syncs of each portfolio
-- under it.
portfolioLine :: Bool -> Natural -> Text -> Doc Style
portfolioLine active index description =
  activeMarkDoc active <+> columns ((pretty (portfolioName index) `withStyle` Account) : describedBy description)

-- | The first line of a portfolio of a listing ('portfolioLine')
viewLine :: PortfolioView -> Doc Style
viewLine portfolio = portfolioLine (viewActive portfolio) (refPortfolio (viewRef portfolio)) (viewDescription portfolio)

-- | The mark of a portfolio, given whether it is the active one
activeMarkDoc :: Bool -> Doc Style
activeMarkDoc active
  | active = styled Good "*"
  | otherwise = " "

-- | The networks of a portfolio that a short view shows: those it has an
-- address or a coin on. A whole portfolio has an account on every network,
-- most of which a user never touches.
activeNetworks :: PortfolioView -> [NetworkView]
activeNetworks portfolio = filter networkInUse (viewNetworks portfolio)

-- | What a portfolio holds on a network, in one line: what its coins
-- are worth and what it can spend now ('shortBalanceFigures'), and how
-- many coins and addresses it has.
--
-- On a network where it never synced, the line says so in place of the
-- amounts and the coins ('notSyncedWords'), then gives the addresses:
-- "total 0.00000000 btc, no coins" would say that the portfolio holds
-- nothing there, and hw asked no server.
--
-- The amounts are in the unit of the network ('unitOn'): a portfolio shows
-- its bitcoins as btc and, a line below, its coins of Bitcoin Cash as bch.
networkFigures :: UnitChoice -> NetworkView -> Doc Style
networkFigures choice net
  | networkViewSynced net = commaList (shortBalanceFigures unit (networkViewTotal net) (networkViewSpendable net) <> [coins, addresses])
  | otherwise = commaList [notSyncedWords, addresses]
  where
    unit = unitOn (networkViewNetwork net) choice
    coins = text (counted (fromIntegral (networkViewCoins net)) "coin" "coins")
    addresses = text (counted (networkViewAddresses net) "address" "addresses")

-- | A portfolio in a few lines: its first line, with the mark of the
-- active portfolio, the date it was created, then a line for each
-- network it has addresses or coins on, with what it holds there.
--
-- A portfolio without such a network has one line in their place. It has
-- no addresses yet, or it has some on hidden networks alone
-- ('viewUsedOnHidden'): it then has nothing on the shown networks, which
-- is true and names no hidden network.
compactPortfolioDoc :: UnitChoice -> ZoneAt -> PortfolioView -> Doc Style
compactPortfolioDoc choice zoneAt portfolio =
  vcat $
    viewLine portfolio
      : (indent 4 <$> (flow ["created", text (dayText (onClock zoneAt (viewCreated portfolio)))] : networks))
  where
    active = activeNetworks portfolio
    pad = maximum (0 : (length . (.name) . networkViewNetwork <$> active))
    networks
      | null active && viewUsedOnHidden portfolio = [styled Muted "nothing on the shown networks"]
      | null active = [styled Muted "no addresses yet"]
      -- The figures stay beside the name, and go on under themselves
      -- ('commaList'): the networks of a portfolio then read alike,
      -- whichever of them has figures too wide for its line
      | otherwise = [text (block (fromIntegral pad) (networkViewNetwork net).name) <> "  " <> networkFigures choice net | net <- active]

-- | A portfolio with every detail: its first line, the time it was
-- created, then every network it has an account on, with its last sync and
-- each of its balances, and under each network its accounts, each with its
-- path and the keys another wallet takes it by. The output descriptor comes
-- whole, with its origin, the fingerprint of the line of the wallet and the
-- path of the account. Each account adds its key in the form of SLIP-132, a
-- zpub or a vpub for a bip84 account, for the wallets that take only that
-- form.
--
-- The last sync comes first on a network, since hw knows the balances and
-- the coins below it from that sync. It has two rows, one for each of its
-- times (the type t'LastSync'): when the wallet last asked, and the block
-- it reached, with the date of that block, which says how far the wallet
-- knows the chain. The short view has neither: its line of a network is
-- for what the portfolio holds.
--
-- A descriptor row takes 148 columns or more, and a zpub row 126. On a
-- screen narrower than that, the descriptor goes below the name of its
-- field, as any value too wide for its line. It is still wider than
-- most screens: the terminal wraps it, and the pager does not cut it
-- ('Haskoin.Wallet.Cli.Command.wrapsLines'), so that the user can copy
-- it whole.
verbosePortfolioDoc :: UnitChoice -> ZoneAt -> PortfolioView -> Doc Style
verbosePortfolioDoc choice zoneAt portfolio =
  vcat $
    viewLine portfolio
      : ( indent 4
            <$> ((field 11 "Created" <> text (timeText (viewCreated portfolio))) : concatMap networkBlock (viewNetworks portfolio))
        )
  where
    timeText = secondText . onClock zoneAt
    networkBlock net =
      styled Field (networkViewNetwork net).name
        : ( indent 2
              <$> ( holdings net
                      <> [field 11 "Addresses" <> countPrinter (networkViewAddresses net)]
                      <> concatMap accountBlock (networkViewAccounts net)
                  )
          )
    -- One row stands for the last sync, the amounts and the coins of a
    -- network that never synced, as in the verbose view of an address
    holdings net
      | Just synced <- networkViewLastSync net =
          [ field 11 "Last sync" <> text (timeText synced.lastSyncTime),
            field 11 "Block" <> flow (wordsOf (show synced.lastSyncHeight <> ", dated " <> timeText synced.lastSyncBlockTime)),
            field 11 "Total" <> amountPrinter unit (networkViewTotal net),
            field 11 "Spendable" <> amountPrinter unit (networkViewSpendable net),
            field 11 "Unspendable" <> waitingAmount unit (networkViewUnspendable net),
            field 11 "Confirmed" <> amountPrinter unit (networkViewConfirmed net),
            field 11 "Unconfirmed" <> waitingAmount unit (networkViewUnconfirmed net),
            field 11 "Coins" <> countPrinter (fromIntegral (networkViewCoins net))
          ]
      | otherwise = [field 11 "Balance" <> notSyncedWords]
      where
        unit = unitOn (networkViewNetwork net) choice
    accountBlock keys =
      columns [text (cs (kindName (keysKind keys))), text (pathToStr (keysPath keys))]
        : ( indent 2
              <$> ( [field 10 "Descriptor" <> text (cs (keysDescriptor keys))]
                      <> [field 10 "SLIP-132" <> text (cs key) | Just key <- [keysSlip132 keys]]
                  )
          )

-- | A time as the clock of the zones given reads it
onClock :: ZoneAt -> UTCTime -> ZonedTime
onClock zoneAt time = utcToZonedTime (zoneAt time) time

{- The table of portfolios -}

-- The table of portfolios gives a row to each network of each portfolio
-- that has addresses or coins, as the compact view gives it a line. A
-- portfolio without any gets one row with no network, so that it shows.
-- The listing is read whole, so its first columns are as wide as their
-- widest cells.

-- | The columns of the table of portfolios, for the portfolios listed. The
-- first one, without a heading, marks the active portfolio, as the other
-- views do. The fingerprint of the wallet comes after its name, on every
-- row, as on the line of a wallet. Each amount has the unit of its
-- network after it ('amountColumn'): btc on a row of Bitcoin, bch on one
-- of Bitcoin Cash.
portfolioTableColumns :: UnitChoice -> [PortfolioView] -> [Column]
portfolioTableColumns choice portfolios =
  [ column "" 1 LeftSide,
    column "Wallet" (widestCell (cs . walletName . refWallet . viewRef) portfolios) LeftSide,
    -- Eight hexadecimal digits, under a wider heading
    column "Fingerprint" 8 LeftSide,
    column "Portfolio" (widestCell (cs . portfolioName . refPortfolio . viewRef) portfolios) LeftSide,
    column "Network" (widestCell (\net -> (networkViewNetwork net).name) (concatMap activeNetworks portfolios)) LeftSide,
    amountColumn "Total" unit,
    amountColumn "Spendable" unit,
    amountColumn "Unspendable" unit,
    -- The headings set the widths: 99 999 coins, 999 999 999 addresses
    column "Coins" 1 RightSide,
    column "Addresses" 1 RightSide,
    column "Description" 0 LeftSide
  ]
  where
    unit = chosenUnit choice

-- | A portfolio on the rows of the table of portfolios: one for each
-- network it has addresses or coins on, or one without a network
portfolioRowDocs :: UnitChoice -> [Column] -> PortfolioView -> [Doc Style]
portfolioRowDocs choice headed portfolio =
  case activeNetworks portfolio of
    [] -> [tableLine (zip headed (named <> replicate 6 mempty <> [describedCell]))]
    active ->
      [ tableLine . zip headed $
          named
            <> [text (networkViewNetwork net).name]
            <> holdings net
            <> [text (show (networkViewAddresses net)), describedCell]
      | net <- active
      ]
  where
    -- The three amounts, then the number of coins. A network that never
    -- synced says so under the total, and leaves the rest empty: a zero
    -- there would say that the portfolio holds nothing.
    holdings net
      | networkViewSynced net =
          [ heldAmountCell unit (networkViewTotal net),
            heldAmountCell unit (networkViewSpendable net),
            waitingAmountCell unit (networkViewUnspendable net),
            text (show (networkViewCoins net))
          ]
      | otherwise = notSyncedWords : replicate 3 mempty
      where
        unit = unitOn (networkViewNetwork net) choice
    named =
      [ activeMarkDoc (viewActive portfolio),
        pretty (walletName (refWallet (viewRef portfolio))),
        pretty (fingerprintToText (viewFingerprint portfolio)),
        pretty (portfolioName (refPortfolio (viewRef portfolio))) `withStyle` Account
      ]
    describedCell =
      hsep (describedBy (viewDescription portfolio))

{- New portfolios -}

-- | The portfolio newportfolio created: its name and its wallet, the
-- fingerprint of the wallet, which names the mnemonic from then on, and
-- the accounts it has (@newAccountsDoc@), then which portfolio is active
-- ('activeDoc')
newPortfolioDoc :: PortfolioView -> ActiveAfter -> Doc Style
newPortfolioDoc portfolio active =
  vcat $
    flow [styled Good "Created", pretty (portfolioName (refPortfolio ref)) `withStyle` Account, "of", pretty (walletName (refWallet ref))]
      : ( indent 2
            <$> [ field 11 "Fingerprint" <> pretty (fingerprintToText (viewFingerprint portfolio)),
                  field 11 "Accounts" <> newAccountsDoc (viewNetworks portfolio)
                ]
        )
        <> [activeDoc active]
  where
    ref = viewRef portfolio

-- | The accounts of a new portfolio on the networks the view shows: how
-- many they are, then each network with the types of its accounts, as in
-- "3, on btc (bip44 and bip84) and bch (bip44)".
--
-- The types are there so that the count adds up on the line. Bitcoin Cash
-- has bip44 accounts only, so the count is not twice the networks named,
-- and a count beside the networks alone looked wrong. A hidden network is
-- neither named nor counted, as in every view, although the portfolio
-- has its accounts.
--
-- With every network shown, the value is wider than 80 columns. It wraps
-- under its first line, between two networks, never inside the types of
-- one ('andListWords'). On a screen too narrow for a network there, it
-- goes on two columns in from the name of the field ('goingOn').
newAccountsDoc :: [NetworkView] -> Doc Style
newAccountsDoc networks = goingOn said (sentence said)
  where
    said = text (show accounts <> ", on") : andListWords (networkWithTypes <$> networks)
    accounts = sum (length . networkViewAccounts <$> networks)
    -- "btc (bip44 and bip84)", bip44 first
    networkWithTypes net = (networkViewNetwork net).name <> " (" <> andList (cs . kindName <$> sort (keysKind <$> networkViewAccounts net)) <> ")"

-- | What a command that created portfolios says of the active one, the
-- one the commands work in: that it made the first portfolio of the
-- database the active one, or which one is still active. switch, which a
-- next step names, makes a new one active (@switchStep@ of
-- "Haskoin.Wallet.Cli.PrettyPrinter.NextSteps").
activeDoc :: ActiveAfter -> Doc Style
activeDoc active
  | active.activeAfterActivated = prose (refText ref <> " is the active portfolio: the commands work in it.")
  | otherwise = prose ("The active portfolio is still " <> refText ref <> ".")
  where
    ref = active.activeAfterRef

-- | What recover found, above the syncs of the portfolios: the portfolios
-- it created, or that the search found none
recoveredDoc :: [AnyNetwork] -> Natural -> Maybe Natural -> [Natural] -> Doc Style
recoveredDoc searched gap walletM created =
  case walletM of
    Nothing -> prose ("No portfolio of the mnemonic was paid on " <> orList ((.name) <$> searched) <> ". " <> ended)
    Just wallet -> case created of
      [] -> prose ("No new portfolio of the mnemonic was paid on " <> orList ((.name) <$> searched) <> ". " <> ended)
      _ -> flow [styled Good "Recovered", proseIn Account (andList (cs . portfolioName <$> created)), "of", pretty (walletName wallet)]
  where
    ended = "The search ended after " <> counted gap "portfolio" "portfolios in a row" <> " without a payment."

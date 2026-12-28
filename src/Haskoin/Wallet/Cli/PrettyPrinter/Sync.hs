{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The answers of a sync: what each portfolio holds after it, what is new,
-- each portfolio under the line of its wallet, the networks that failed
-- or that have no server, and the funds found at addresses of a kind hw
-- cannot spend, or the kind recover did not search.
module Haskoin.Wallet.Cli.PrettyPrinter.Sync
  ( syncResultsPrinter,
    syncResultDoc,
    syncedAfterDoc,
    noServerDoc,
    failedNetworksDoc,
    foreignFundsDoc,
    bitcoinLeftOutDoc,
    syncAfterDocs,
  )
where

import Data.List (genericLength, intercalate, intersperse)
import Data.String.Conversions (cs)
import Haskoin
import Haskoin.Wallet.Amounts
import Haskoin.Wallet.Cli.PrettyPrinter.Balance (shortBalanceFigures)
import Haskoin.Wallet.Cli.PrettyPrinter.Base (amountPrinter, andList, block, cellsLine, commaList, counted, endingWith, flow, leftCell, plainCell, prose, proseIn, styled, text, wordsOf)
import Haskoin.Wallet.Cli.PrettyPrinter.CommandLine (hwLine, metavarWord, optionWord)
import Haskoin.Wallet.Cli.PrettyPrinter.Place (placeLine)
import Haskoin.Wallet.Cli.PrettyPrinter.Portfolio (describedBy, portfolioLine, walletLine)
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Failure (Failure, failureText)
import Haskoin.Wallet.Keys (foreignKindDescription)
import Haskoin.Wallet.Network (AnyNetwork)
import Haskoin.Wallet.ShortId (shortCoinText, shortHashText)
import Haskoin.Wallet.Sync
import Numeric.Natural (Natural)
import Prettyprinter (Doc, indent, vcat, (<+>))

-- | Whether a sync is worth a block of its own: the portfolio holds
-- something on the network, or the sync changed something. sync goes over
-- every network of every portfolio, and most of them hold nothing.
syncWorthShowing :: SyncRes -> Bool
syncWorthShowing result =
  syncResCoins result > 0
    || syncResConfirmed result > 0
    || syncResUnconfirmed result > 0
    || syncResTxUpdates result > 0
    || syncResCoinUpdates result > 0
    || syncResRebroadcast result > 0
    || not (null (syncResNotPublished result))
    || not (null (syncResNotListed result))
    || syncResConflicted result > 0
    || syncResNewAddrs result > 0

-- | The syncs of a sync or of a recover, laid out as the listing of the
-- portfolios: each wallet on its line, with its fingerprint
-- ('walletLine'), and under it each portfolio synced on its line, with
-- the mark of the active one ('portfolioLine'), then a block for each
-- network worth showing (@syncedPortfolioDoc@). A blank line sets two
-- wallets apart, and two portfolios of a wallet. The wallets and their
-- portfolios come in the order of their indexes, the networks in the
-- order of the syncs.
--
-- The answer was once flat: a block for each portfolio and network,
-- named as "portfolio0 of wallet0  btc", then a line for each portfolio
-- with the networks where nothing happened. A sync goes over every
-- portfolio of every wallet, and the user read the same names again and
-- again. Nested, each name is said once, and the answer reads as the
-- listing the user knows.
--
-- A portfolio without a sync is left out, and so is a wallet without
-- one: the store of a network that fails during the sync of a portfolio
-- leaves the portfolios after it on that network unsynced ('syncEach'),
-- and a sync of one network may then leave whole portfolios without a
-- sync.
syncResultsPrinter :: UnitChoice -> [WalletShown] -> [SyncRes] -> Doc Style
syncResultsPrinter choice wallets results =
  vcat . intersperse mempty $
    [ vcat $
        walletLine (walletShownIndex wallet) (walletShownFingerprint wallet) (describedBy (walletShownDescription wallet))
          : intersperse mempty [indent 2 (syncedPortfolioDoc choice portfolio synced) | (portfolio, synced) <- portfolios]
    | wallet <- wallets,
      let portfolios = syncedPortfolios wallet,
      not (null portfolios)
    ]
  where
    syncedPortfolios wallet =
      [ (portfolio, synced)
      | portfolio <- walletShownPortfolios wallet,
        let ref = PortfolioRef (walletShownIndex wallet) (portfolioShownIndex portfolio),
        let synced = [result | result <- results, placePortfolio (syncResPlace result) == ref],
        not (null synced)
      ]

-- | A portfolio synced on its networks: its line ('portfolioLine'), then
-- a block for each network worth showing ('syncWorthShowing'), and one
-- line that names the networks where it holds nothing and nothing
-- changed. A portfolio has accounts on every network, most of which hold
-- nothing. The names of the networks with a block are padded to the
-- widest of them, so that their details line up, as in the listing of
-- the portfolios.
syncedPortfolioDoc :: UnitChoice -> PortfolioShown -> [SyncRes] -> Doc Style
syncedPortfolioDoc choice portfolio results =
  vcat $
    portfolioLine (portfolioShownActive portfolio) (portfolioShownIndex portfolio) (portfolioShownDescription portfolio)
      : (indent 4 <$> (syncResultDoc choice width <$> shown) <> [proseIn Muted ("nothing on " <> andList quiet) | not (null quiet)])
  where
    shown = filter syncWorthShowing results
    quiet = [(placeNetwork (syncResPlace result)).name | result <- results, not (syncWorthShowing result)]
    width = maximum (0 : [genericLength (placeNetwork (syncResPlace result)).name | result <- shown])

-- | A network of a portfolio synced: its name, padded to the width
-- given, then what the portfolio holds there, the block it is synced
-- to, and what changed, one kind of change a line. What did not change
-- is left out, and a sync that changed nothing says so. The lines after
-- the first start under the figures.
--
-- The figures stay beside the name and go on as those of the listing of
-- the portfolios do ('commaList'). The lines under them are indented by
-- the width of the name, and not aligned to the figures: on a narrow
-- screen, the figures go on two columns in from the name when they do
-- not fit under themselves, and an alignment would take that from them.
syncResultDoc :: UnitChoice -> Natural -> SyncRes -> Doc Style
syncResultDoc choice width result =
  vcat
    [ text name <> "  " <> syncHoldsDoc unit result,
      indent (length name + 2) (vcat (synced : changes))
    ]
  where
    name = block width (placeNetwork (syncResPlace result)).name
    unit = syncedUnit choice result
    synced
      | null changes = prose ("synced at block " <> height <> ", nothing new")
      | otherwise = prose ("synced at block " <> height)
    height = show (syncResBlockHeight result)
    changes = updated <> syncNewsDocs unit result
    updated = case (syncResTxUpdates result, syncResCoinUpdates result) of
      (0, 0) -> []
      (t, 0) -> [prose (counted t "transaction" "transactions" <> " updated")]
      (0, c) -> [prose (counted c "coin" "coins" <> " updated")]
      (t, c) -> [prose (counted t "transaction" "transactions" <> " and " <> counted c "coin" "coins" <> " updated")]

-- | A portfolio as the sync that follows a sending leaves it
-- ('syncAfterDocs'): where it is and what it holds, then what the sync
-- has to tell (@syncNewsDocs@). The block of a sync
-- ('syncResultDoc') has two more lines, the block reached and the count
-- of what was updated. They say that a sync was done, which the user of
-- send did not ask about, and the payment itself always updates
-- something.
--
-- The news stays. A sync tells each of them once: a lock that moved to
-- the coin of a replacement just sent, or a coin with tokens that came
-- since the last sync, would otherwise never be told.
syncedAfterDoc :: WalletNaming -> UnitChoice -> SyncRes -> Doc Style
syncedAfterDoc naming choice result =
  vcat $ placeLine naming (syncResPlace result) : (indent 2 <$> syncHoldsDoc unit result : syncNewsDocs unit result)
  where
    unit = syncedUnit choice result

-- | The unit of the amounts of a portfolio synced on a network: that of
-- its network ('unitOn'). A sync goes over several networks.
syncedUnit :: UnitChoice -> SyncRes -> AmountUnit
syncedUnit choice result = unitOn (placeNetwork (syncResPlace result)) choice

-- | What a portfolio holds on a network once synced: what its coins are
-- worth and what it can spend ('shortBalanceFigures'), and how many
-- coins
syncHoldsDoc :: AmountUnit -> SyncRes -> Doc Style
syncHoldsDoc unit result = commaList (shortBalanceFigures unit (syncResTotal result) (syncResSpendable result) <> [coins])
  where
    coins = text (counted (fromIntegral (syncResCoins result)) "coin" "coins")

-- | What a sync has to tell beyond its counts, a line or two for each:
-- the locks that moved, the coins with tokens that came, the
-- transactions sent again and those that could not be, the pending
-- transactions found in conflict, and the addresses found
syncNewsDocs :: AmountUnit -> SyncRes -> [Doc Style]
syncNewsDocs unit result = locksMoved <> withTokens <> sentAgain <> notPublished <> notListed <> conflicted <> found
  where
    -- A coin the user locked is gone, its payment replaced, and the coin
    -- of the replacement is locked: both short ids, since unlockcoin now
    -- takes the second
    locksMoved =
      [ prose ("lock moved from " <> shortCoinText old <> " to " <> shortCoinText heir <> ", the coin that replaced it")
      | (old, heir) <- syncResLocksMoved result
      ]
    -- A coin that holds tokens of Bitcoin Cash arrived. hw locks it for
    -- good, so the lines say how many came, what they hold, and what
    -- moves them: no command of hw does.
    withTokens = case syncResTokenCoins result of
      [] -> []
      values ->
        [ flow $
            wordsOf (counted (fromIntegral (length values)) "new coin holds" "new coins hold" <> " tokens (CashTokens):")
              <> [amountPrinter unit (sum values) <> ","]
              <> wordsOf "which hw never spends",
          indent 2 . prose $ "a wallet that handles tokens moves " <> (if length values == 1 then "it" else "them") <> ", with the same mnemonic"
        ]
    sentAgain = [text (counted r "transaction" "transactions") <+> "sent again" | let r = syncResRebroadcast result, r > 0]
    -- A transaction the store did not publish stays pending: its short
    -- id, to name it in deletetx, then what the store said, whole
    notPublished =
      [ flow (endingWith ":" (styled Failure <$> words (shortHashText txid <> " not sent again")) <> wordsOf why)
      | (txid, why) <- syncResNotPublished result
      ]
    -- A transaction the store took again and does not list stays pending
    -- too. The network may have it, so the line does not say that it was
    -- not sent.
    notListed =
      [ flow (endingWith ":" (styled Failure <$> words (shortHashText txid <> " sent again, not listed")) <> wordsOf why)
      | (txid, why) <- syncResNotListed result
      ]
    -- A conflicted transaction can no longer be sent
    conflicted = [proseIn Failure (counted k "pending transaction" "pending transactions" <> " conflicted") | let k = syncResConflicted result, k > 0]
    found = [text (counted n "new address" "new addresses") <+> "found" | let n = syncResNewAddrs result, n > 0]

-- | The networks without a server, in one line, then the command that
-- sets one, on a line of its own to copy: no failure, since the user gave
-- these networks no server
noServerDoc :: [AnyNetwork] -> Doc Style
noServerDoc nets =
  vcat
    [ proseIn Muted ("No server set for: " <> intercalate ", " ((.name) <$> nets) <> ". To set one:"),
      indent 2 (hwLine "setconfig" [optionWord "--host", metavarWord "NETWORK=URL"])
    ]

-- | The networks a sync or a search left out because their store is down,
-- a line for each with the failure of its store. The word says what was
-- not done there: "not synced", or "left out" for recover, whose
-- network may fail during the search or during the syncs after it.
--
-- A failure is wrapped as an error is ('wrappedAfter'), after the network
-- and the word: its sentences break between words, and a command to copy
-- that it gives on a line of its own stays whole.
failedNetworksDoc :: String -> [(AnyNetwork, Failure)] -> Doc Style
failedNetworksDoc notDone nets =
  vcat [wrappedAfter (text net.name <> "  " <> styled Failure (notDone <> ":")) (net.name <> "  " <> notDone <> ":") (cs (failureText failure)) | (net, failure) <- nets]

-- | The funds of a seed at accounts hw does not hold, as recover shows
-- them: a line for each account, with its network, its path, its kind, how
-- many of its addresses were used and what they hold, then what to do with
-- the funds. The network comes first, as on the line of an account. The
-- path alone does not tell it, since m\/44'\/0' is searched on Bitcoin Cash
-- too.
foreignFundsDoc :: UnitChoice -> [(AnyNetwork, ForeignFunds)] -> Doc Style
foreignFundsDoc choice elsewhere =
  vcat $
    prose "The seed was paid at paths hw cannot spend from:"
      : (indent 2 . fundsLine <$> elsewhere)
        <> [indent 2 (prose "A wallet that holds such accounts can move the funds to an address of this wallet.")]
  where
    netOf (net, _) = net.name
    pathOf (net, funds) = pathToStr (foreignPath net funds)
    -- The widest of the column, so that the next one lines up
    widthOf shown = maximum (0 : (length . shown <$> elsewhere))
    fundsLine entry@(net, funds) =
      cellsLine
        [ leftCell (widthOf netOf) (netOf entry) (text (netOf entry)),
          leftCell (widthOf pathOf) (pathOf entry) (text (pathOf entry)),
          plainCell . flow $
            wordsOf (foreignKindDescription (foreignKind funds) <> ": " <> counted (foreignUsed funds) "address" "addresses" <> " used,")
              <> left net (foreignBalance funds)
        ]
    left _ 0 = wordsOf "nothing left"
    left net balance = [amountPrinter (unitOn net choice) balance, "left"]

-- | What recover says when it did not search the bip44 accounts of
-- Bitcoin on bch: why, then the command that searches them, on a line of
-- its own to copy ('Haskoin.Wallet.Sync.recoverForeignKinds'). It is no
-- failure: the user chose a server for bch that is not that of btc.
bitcoinLeftOutDoc :: Doc Style
bitcoinLeftOutDoc =
  vcat
    [ proseIn Muted "The bip44 accounts of Bitcoin were not searched on bch: its server is not the server of btc, and would learn the Bitcoin addresses of the seed. To search them:",
      indent 2 (hwLine "recover" [optionWord "--bitcoin-accounts"])
    ]

-- | What follows the answer of a sending, each part after a blank line:
-- the portfolios the transaction touches as the sync left them
-- ('syncedAfterDoc'), then why the sync did not go through, when it did
-- not. Nothing for a transaction that touches no portfolio.
--
-- The failure starts with what matters most to a user who reads the word
-- \"failed\" below a payment: the transaction is sent.
syncAfterDocs :: WalletNaming -> UnitChoice -> SyncAfter -> [Doc Style]
syncAfterDocs naming choice after =
  (syncedAfterDoc naming choice <$> after.syncedAfter)
    <> [wrappedAfter (text sent) sent failure | Just failure <- [after.notSyncedAfter]]
  where
    sent = "The transaction is sent, and the wallet could not sync after it:"

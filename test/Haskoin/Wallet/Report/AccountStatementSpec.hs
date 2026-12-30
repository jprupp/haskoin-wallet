{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The account statement of report: the opening balance of a period,
-- its lines with the balance after each, which transactions it lists,
-- when a statement is refused, and what the report says, of every
-- transaction or of some. The story of the transactions is that of
-- "Haskoin.Wallet.Report.TestUtils".
module Haskoin.Wallet.Report.AccountStatementSpec (spec) where

import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, LocalTime (..), TimeOfDay (..), TimeZone (..), UTCTime (..), ZonedTime (..), fromGregorian)
import Haskoin
import qualified Haskoin.Store.Data as Store
import Haskoin.Wallet.Database.BestBlock (Staleness (..))
import Haskoin.Wallet.Database.Portfolio (PortfolioRef (..))
import Haskoin.Wallet.Database.TxInfo
-- The rows of a table are those of a report here, not those of a
-- table of the database

import Haskoin.Wallet.Export.TxSelection (TxSelection (..))
import Haskoin.Wallet.Failure (Failure, Reason (SyncFirst), failureBecause, orFail)
import Haskoin.Wallet.Network (AnyNetwork (..), On (..))
import Haskoin.Wallet.Report.AccountStatement
import Haskoin.Wallet.Report.Layout
import Haskoin.Wallet.Report.Pdf (Font (..), Mark (..), textWidth)
import Haskoin.Wallet.Report.Price (Price (..))
import Haskoin.Wallet.Report.Statement
import Haskoin.Wallet.Report.TestUtils
import Haskoin.Wallet.TestUtils hiding (tableRows)
import Test.Hspec

-- The payment of 50000 is received on 14 Nov 2023, and 41000 of it are
-- spent the same day, fee included, unless a test dates them otherwise.
-- A history lists its transactions the newest first, so the payment
-- made comes before the payment received in the lists below.

-- | The first, the fifteenth and the last day of November 2023
november1, november15, november30 :: Day
november1 = fromGregorian 2023 11 1
november15 = fromGregorian 2023 11 15
november30 = fromGregorian 2023 11 30

-- | 20 Nov 2023 at 12:00 UTC, 13:00 in Central Europe
on20th :: UTCTime
on20th = UTCTime (fromGregorian 2023 11 20) (12 * 3600)

-- | The statement of portfolio0 with the transactions given, the newest
-- first, from the start of a day to the date given, on a clock of
-- Central Europe in winter, on btc alone, which was never synced
statementOver :: Day -> StatementDate -> [TxInfo 'Btc] -> Either Failure AccountStatement
statementOver firstDay end transactions = accountStatement EveryWallet (const cet) (PeriodStart firstDay cet) end [savings transactions]

-- | The accounts of a statement on its first network, one for each
-- portfolio
accountsOf :: Either Failure AccountStatement -> Either Failure [PortfolioActivity]
accountsOf = fmap (concatMap activityPortfolios . take 1 . accountsAssets)

-- | The lines of the first account of a statement, each as what the
-- function reads of it
linesOf :: (StatementLine -> a) -> Either Failure AccountStatement -> Either Failure [a]
linesOf reading = fmap (map reading . concatMap activityLines . take 1) . accountsOf

-- | The statement of November 2023 of portfolio0 with the transactions
-- given, the newest first, on btc and bch, both synced in January 2024
statementOfNovember :: [TxInfo 'Btc] -> Either Failure AccountStatement
statementOfNovember transactions =
  accountStatement
    EveryWallet
    (const cet)
    (PeriodStart november1 cet)
    (AtEndOf november30 cet)
    [reaching syncedInJanuary (PortfolioHistory mainPortfolioRef "" "Savings" [On btc (PoolHistory PoolNeverSynced [ListedTx info Nothing | info <- transactions]), On bch (PoolHistory PoolNeverSynced [])])]

-- | The statement of November 2023 of the portfolios a scope covers,
-- among those given, on btc alone, which was never synced
statementOfPortfolios :: StatementScope -> [PortfolioHistory] -> Either Failure AccountStatement
statementOfPortfolios scope = accountStatement scope (const cet) (PeriodStart november1 cet) (AtEndOf november30 cet)

-- | The report of that statement, made at 'preparedAt'
reportOfNovember :: [TxInfo 'Btc] -> Either Failure Report
reportOfNovember transactions = accountStatementReport preparedAt <$> statementOfNovember transactions

-- | That statement of the two payments, valued in Swiss francs at 87500
-- a bitcoin, a price that came from "the tax office"
valuedOfNovember :: Either Failure AccountStatement
valuedOfNovember = orFail . accountsValued (Valuation "CHF" [(AnyNetwork btc, Price 87500 0)] "the tax office") =<< statementOfNovember [spent, received]

-- | The id of the transaction 1 of the tests as hw writes it: 62 zeros,
-- then 01. That of the transaction 2 ends in 02.
txid1, txid2 :: Text
txid1 = "0000000000000000000000000000000000000000000000000000000000000001"
txid2 = "0000000000000000000000000000000000000000000000000000000000000002"

spec :: Spec
spec = do
  describe "The opening balance of an account" $ do
    it "is zero when no transaction came before the period" $
      fmap (map activityOpening) (accountsOf (statementOver november1 (AtEndOf november30 cet) [spent, received])) `shouldBe` Right [0]

    -- The payment received on the 14th came before the period, and the
    -- payment made on the 20th is in it
    it "is what the transactions before the period add up to" $
      fmap (map activityOpening) (accountsOf (statementOver november15 (AtEndOf november30 cet) [datedAt on20th spent, received])) `shouldBe` Right [50000]

    -- 50000 received - 41000 spent = 9000, all before December
    it "counts every transaction before the period, a payment made too" $
      fmap (map activityOpening) (accountsOf (statementOver (fromGregorian 2023 12 1) (AtEndOf (fromGregorian 2023 12 31) cet) [spent, received])) `shouldBe` Right [9000]

    -- The first statement stops on the 14th, after the payment received.
    -- The second starts on the 15th.
    it "is the closing balance of the statement of the days before" $ do
      let history = [datedAt on20th spent, received]
          closing = fmap (map lineBalance . take 1 . reverse) . linesOf id
      (closing (statementOver november1 (AtEndOf day14 cet) history), fmap (map activityOpening) (accountsOf (statementOver november15 (AtEndOf november30 cet) history)))
        `shouldBe` (Right [50000], Right [50000])

    -- The block 800000 is dated on the 20th, in the period, and the block
    -- 800001 after it on the 14th, before the period: both count for
    -- the opening balance, 50000 - 41000 = 9000
    it "counts a block dated in the period when a later block is dated before it" $
      fmap (map (\account -> (activityOpening account, length (activityLines account)))) (accountsOf (statementOver november15 (AtEndOf november30 cet) [spent, datedAt on20th received]))
        `shouldBe` Right [(9000, 0)]

  describe "The lines of an account" $ do
    -- 50000 received, then 41000 spent: 50000 - 41000 = 9000
    it "are the transactions of the period, the oldest first, each with what the portfolio gained or lost and the balance after it" $
      linesOf (\line -> (lineAmount line, lineBalance line)) (statementOver november1 (AtEndOf november30 cet) [spent, received])
        `shouldBe` Right [(50000, 50000), (-41000, 9000)]

    it "name each transaction by its id and by the height of its block" $
      linesOf (\line -> (lineTxid line, lineBlock line)) (statementOver november1 (AtEndOf november30 cet) [spent, received])
        `shouldBe` Right [(fakeTxHash 1, 800000), (fakeTxHash 2, 800001)]

    it "are dated on the day of their block" $
      linesOf lineDay (statementOver november1 (AtEndOf november30 cet) [datedAt on20th spent, received])
        `shouldBe` Right [Just day14, Just (fromGregorian 2023 11 20)]

    -- 22:13:20 UTC on the 14th is 00:13:20 on the 15th on a clock two
    -- hours ahead of UTC
    it "read the day of a block on the clock of the computer" $ do
      let twoAhead = TimeZone 120 False "EET"
      linesOf lineDay (accountStatement EveryWallet (const twoAhead) (PeriodStart november1 twoAhead) (AtEndOf november30 twoAhead) [savings [received]])
        `shouldBe` Right [Just november15]

    it "leave out a transaction that came before the period" $
      linesOf lineTxid (statementOver november15 (AtEndOf november30 cet) [datedAt on20th spent, received]) `shouldBe` Right [fakeTxHash 2]

    it "leave out a transaction that came after the period" $
      linesOf lineTxid (statementOver november1 (AtEndOf november15 cet) [datedAt on20th spent, received]) `shouldBe` Right [fakeTxHash 1]

    it "leave out an unconfirmed transaction" $
      linesOf lineTxid (statementOver november1 AtPreparation [spentUnconfirmed, received]) `shouldBe` Right [fakeTxHash 1]

    it "leave out a dead transaction, even one that was in a block" $ do
      let dead = txOnChain spendSummary 2 (Store.BlockRef 800001 1) 0 True ""
      linesOf lineTxid (statementOver november1 AtPreparation [dead, received]) `shouldBe` Right [fakeTxHash 1]

    -- The block 800000 is dated on the 20th, after the period, and the
    -- block 800001 after it on the 14th, in the period
    it "list a block dated after the period when a later block is dated in it" $
      linesOf lineTxid (statementOver november1 (AtEndOf november15 cet) [spent, datedAt on20th received])
        `shouldBe` Right [fakeTxHash 1, fakeTxHash 2]

    it "state the fee of a payment the portfolio made, and none for a payment it received" $
      linesOf lineFee (statementOver november1 (AtEndOf november30 cet) [spent, received]) `shouldBe` Right [Nothing, Just 1000]

    it "are refused when they take the balance below zero: such a history is not sound" $
      statementOver november1 (AtEndOf november30 cet) [spent]
        `shouldBe` Left "The transactions of portfolio0 of wallet0 on btc take its balance below zero: hw sync --full reads them again"

  describe "The description of a line" $ do
    it "is the label of its transaction" $
      linesOf lineName (statementOver november1 AtPreparation [txOnChain paymentSummary 1 (Store.BlockRef 800000 1) 3 False "Invoice 42"]) `shouldBe` Right ["Invoice 42"]

    -- The journal writes the semicolon as an escape for hledger. A
    -- statement is read by people alone.
    it "keeps a semicolon of the label of its transaction" $
      linesOf lineName (statementOver november1 AtPreparation [txOnChain paymentSummary 1 (Store.BlockRef 800000 1) 3 False "Invoice 42; hosting"]) `shouldBe` Right ["Invoice 42; hosting"]

    it "is the label of the address a payment was received at, when the transaction has none" $
      linesOf lineName (statementOver november1 AtPreparation [txOnChain paymentToRent 1 (Store.BlockRef 800000 1) 3 False ""]) `shouldBe` Right ["Rent"]

    it "says what the transaction did when nothing has a label" $
      linesOf lineName (statementOver november1 AtPreparation [spent, received]) `shouldBe` Right ["Payment received", "Payment sent"]

    it "says internal transfer for a payment between the addresses of the portfolio" $
      linesOf lineName (statementOver november1 AtPreparation [txOnChain internalSummary 2 (Store.BlockRef 800001 1) 2 False "", received])
        `shouldBe` Right ["Payment received", "Internal transfer"]

  describe "A payment from one portfolio to another" $ do
    -- portfolio0 pays 40000 to an address of portfolio1, with 9000 of
    -- change and 1000 of fee: it loses 41000, and portfolio1 gains 40000
    let transfer = statementOfPortfolios EveryWallet [savings [spent, received], spending]
        namesOf = fmap (map (map lineName . activityLines)) . accountsOf

    it "is a line of both accounts: sent by the first and received by the second" $
      fmap (map (map lineAmount . activityLines)) (accountsOf transfer) `shouldBe` Right [[50000, -41000], [40000]]

    it "is described as a transfer to the portfolio it pays in the first account, and as a transfer from the portfolio that paid in the second" $
      namesOf transfer `shouldBe` Right [["Payment received", "Transfer to portfolio1"], ["Transfer from portfolio0"]]

    it "keeps its label in both accounts, and says after it which portfolio it pays or comes from" $
      namesOf (statementOfPortfolios EveryWallet [savings [txOnChain spendSummary 2 (Store.BlockRef 800001 1) 2 False "Nest egg", received], spending])
        `shouldBe` Right [["Payment received", "Nest egg (transfer to portfolio1)"], ["Nest egg (transfer from portfolio0)"]]

    -- wallet1 has one portfolio, without a transaction
    it "names the wallet of the other portfolio when the database has several wallets" $
      namesOf (statementOfPortfolios EveryWallet [savings [spent, received], spending, PortfolioHistory (PortfolioRef 1 0) "Business" "Till" [On btc (PoolHistory PoolNeverSynced [])]])
        `shouldBe` Right [["Payment received", "Transfer to portfolio1 of wallet0"], ["Transfer from portfolio0 of wallet0"], []]

    -- portfolio0 pays 60000 to portfolio1 and 30000 to another wallet in
    -- one transaction. All that portfolio1 received came from portfolio0.
    it "is a transfer in part for the portfolio that pays somebody else too, and a transfer for the portfolio it pays" $
      namesOf (statementOfPortfolios EveryWallet paidInPart)
        `shouldBe` Right [["Payment received", "Payment received", "Payment sent (in part a transfer to portfolio1)"], ["Transfer from portfolio0"]]

  describe "An account statement of one wallet or of one portfolio" $ do
    -- portfolio0 pays 40000 to an address of portfolio1, as above.
    -- wallet1 is described as "Business", and its portfolio0 received a
    -- payment of 50000 of its own.
    let business = PortfolioHistory (PortfolioRef 1 0) "Business" "Till" [On btc (PoolHistory PoolNeverSynced [ListedTx received Nothing])]
        ofScope = statementOfPortfolios

    it "holds the accounts of the one wallet it is of" $
      fmap (map activityRef) (accountsOf (ofScope (OneWallet 0) [savings [spent, received], spending, business])) `shouldBe` Right [mainPortfolioRef, PortfolioRef 0 1]

    it "holds the account of the one portfolio it is of" $
      fmap (map activityRef) (accountsOf (ofScope (OnePortfolio (PortfolioRef 0 1)) [savings [spent, received], spending, business])) `shouldBe` Right [PortfolioRef 0 1]

    it "still names a portfolio it leaves out, on the line of a payment to it" $
      fmap (map (map lineName . activityLines)) (accountsOf (ofScope (OnePortfolio mainPortfolioRef) [savings [spent, received], spending]))
        `shouldBe` Right [["Payment received", "Transfer to portfolio1"]]

    it "says in its facts and in a note which portfolio it is of, and that it is of that one only" $
      fmap (\statement -> let report = accountStatementReport preparedAt statement in (factsNamed "Wallets" report, take 1 (drop 2 (notesOf report)))) (ofScope (OnePortfolio mainPortfolioRef) [savings [spent, received], spending])
        `shouldBe` Right
          ( [["portfolio0 only"]],
            ["The statement covers only portfolio0. The other wallets and portfolios of the holder are not part of it, and neither are assets the holder keeps elsewhere, such as at an exchange."]
          )

    -- The payment of portfolio0 is in block 800000, dated on the 20th,
    -- in the period. That of wallet1 is in block 800001, dated on the
    -- 14th, before the period, so every block up to 800001 counts for
    -- the opening balance. A statement of portfolio0 alone must open
    -- with the same 50000.
    it "opens an account with the balance it has in the statement of everything, whatever blocks the portfolios left out count" $ do
      let later = PortfolioHistory (PortfolioRef 1 0) "Business" "Till" [On btc (PoolHistory PoolNeverSynced [ListedTx (txOnChain paymentSummary 3 (Store.BlockRef 800001 1) 2 False "") Nothing])]
      fmap (map (\account -> (activityOpening account, length (activityLines account)))) (accountsOf (accountStatement (OnePortfolio mainPortfolioRef) (const cet) (PeriodStart november15 cet) (AtEndOf november30 cet) [savings [datedAt on20th received], later]))
        `shouldBe` Right [(50000, 0)]

    it "is the statement of everything when its portfolio is the only one" $
      fmap accountsScope (ofScope (OnePortfolio mainPortfolioRef) [savings [spent, received]]) `shouldBe` Right EveryWallet

    -- The lines are "from 2023-11-01", "end of 2023-11-30", "holder ",
    -- "scope portfolio 0 0", then the opening balance and the two lines
    -- of the account, hashed with sha256sum
    it "has a reference that states its scope" $
      fmap (accountStatementReference preparedAt) (ofScope (OnePortfolio mainPortfolioRef) [savings [spent, received], spending]) `shouldBe` Right "4956-272E"

  describe "An account statement of some transactions" $ do
    -- The selection keeps the payment made, the transaction 2, as
    -- portfolio0 sees it on btc. The payment received is left out.
    let rentOnly = TxSelection "tagged rent" (Set.fromList [(mainPortfolioRef, "btc", fakeTxHash 2)])
        rentOfNovember = accountsSelected rentOnly <$> statementOfNovember [spent, received]
        rentReport = accountStatementReport preparedAt <$> rentOfNovember
        -- portfolio0 pays 40000 to portfolio1, with 1000 of fee
        transfer = statementOfPortfolios EveryWallet [savings [spent, received], spending]
        atPortfolio1 = TxSelection "at addresses tagged kyc" (Set.fromList [(PortfolioRef 0 1, "btc", fakeTxHash 2)])

    it "lists the transactions the selection keeps, and no other" $
      linesOf lineAmount rentOfNovember `shouldBe` Right [-41000]

    -- portfolio0 pays 40000 to portfolio1. The selection keeps the
    -- payment as portfolio1 sees it, and not as portfolio0 does.
    it "lists a payment from a portfolio to another for the portfolio it is kept for" $
      fmap (map (map lineAmount . activityLines)) (accountsOf (accountsSelected atPortfolio1 <$> transfer)) `shouldBe` Right [[], [40000]]

    -- The 40000 are listed as received by portfolio1, and not as sent by
    -- portfolio0: for the lines listed, they came in
    it "counts a payment from a portfolio to another as received by the asset when it lists it for the portfolio paid alone" $
      fmap (take 1 . tablesOf . accountStatementReport preparedAt . accountsSelected atPortfolio1) transfer
        `shouldBe` Right [[["Bitcoin (BTC)", "0.00040000", "0.00000000", "0.00040000"]]]

    -- The selection keeps the payment for both portfolios: 41000 sent by
    -- portfolio0 and 40000 received by portfolio1. The 40000 are taken
    -- off both sides, which leaves the fee: 0 - 1000 = -1000
    it "takes a payment from a portfolio to another off the amounts of the asset when it lists it for both" $ do
      let atBoth = TxSelection "tagged rent" (Set.fromList [(mainPortfolioRef, "btc", fakeTxHash 2), (PortfolioRef 0 1, "btc", fakeTxHash 2)])
      fmap (take 2 . tablesOf . accountStatementReport preparedAt . accountsSelected atBoth) transfer
        `shouldBe` Right
          [ [["Bitcoin (BTC)", "0.00000000", "0.00001000", "-0.00001000"]],
            [ ["portfolio0", "0.00000000", "0.00041000", "-0.00041000"],
              ["portfolio1", "0.00040000", "0.00000000", "0.00040000"],
              ["Transfers between portfolios", "-0.00040000", "-0.00040000", ""],
              ["Total Bitcoin", "0.00000000", "0.00001000", "-0.00001000"]
            ]
          ]

    -- Bitcoin and Bitcoin Cash share the transactions made before they
    -- split, so an id alone does not name a transaction
    it "leaves out a transaction of another network that has the id of one it keeps" $ do
      let onBch = TxSelection "tagged rent" (Set.fromList [(mainPortfolioRef, "bch", fakeTxHash 2)])
      linesOf lineAmount (accountsSelected onBch <$> statementOfNovember [spent, received]) `shouldBe` Right []

    it "is titled Digital Asset Transaction Statement, and says above the title that its transactions are selected by tag" $
      fmap (\report -> (reportKind report, reportTitle report, reportSubtitle report)) rentReport
        `shouldBe` Right ("Statement of cryptocurrency transactions, selected by tag", "Digital Asset Transaction Statement", "1 November 2023 to 30 November 2023")

    it "says in its facts which transactions it lists, after its period" $
      fmap (\report -> take 2 [(factName fact, factLines fact) | FactsBlock facts <- reportBlocks report, fact <- facts]) rentReport
        `shouldBe` Right
          [ ("Statement period", ["From 1 November 2023, 00:00 (UTC+01:00)", "To 30 November 2023, 24:00 (UTC+01:00)"]),
            ("Transactions", ["Only those tagged rent"])
          ]

    it "heads the amounts of its summary Received, Sent and Net amount: it has no column for a balance" $
      fmap (\report -> [columnTitle column | TableBlock table <- take 1 [block | block@(TableBlock _) <- reportBlocks report], column <- tableColumns table]) rentReport
        `shouldBe` Right ["Asset", "Received", "Sent", "Net amount"]

    -- Nothing received and 0.00041000 sent: 0 - 0.00041000 = -0.00041000
    it "sums up each asset: what its lines received, what they sent, and the net amount" $
      fmap (take 1 . tablesOf) rentReport
        `shouldBe` Right
          [ [ ["Bitcoin (BTC)", "0.00000000", "0.00041000", "-0.00041000"],
              ["Bitcoin Cash (BCH)", "0.00000000", "0.00000000", "0.00000000"]
            ]
          ]

    -- Two transactions of the period, one of them kept
    it "says under each asset of the summary how many transactions it lists" $
      fmap (\report -> [cellRemark cell | TableBlock table <- take 1 [block | block@(TableBlock _) <- reportBlocks report], row <- tableRows table, cell <- take 1 (rowCells row)]) rentReport
        `shouldBe` Right ["1 transaction", "0 transactions"]

    it "lists the lines of a portfolio and their totals, with no opening balance, no closing balance and no balance after a line" $
      fmap (drop 2 . tablesOf) rentReport
        `shouldBe` Right
          [ [ ["14 Nov 2023", "Payment sent", "", "0.00041000"],
              ["", "Total", "0.00000000", "0.00041000"]
            ]
          ]

    -- In December the portfolio holds 9000 and has no transaction
    it "lists no account for a portfolio that holds coins and has no line kept" $
      fmap (\statement -> [title | SectionBlock title <- reportBlocks (accountStatementReport preparedAt (accountsSelected rentOnly statement))]) (statementOver (fromGregorian 2023 12 1) (AtEndOf (fromGregorian 2023 12 31) cet) [spent, received])
        `shouldBe` Right ["Summary", "Blockchain data", "Notes"]

    it "says in a note which transactions it lists, and that it states no balance" $
      fmap (take 1 . drop 3 . notesOf) rentReport
        `shouldBe` Right ["The statement lists some of the transactions only: the confirmed transactions of each portfolio in the statement period, on each blockchain, that are tagged rent. A tag is a word the holder gave to a transaction, to an address or to a contact, to sort the payments. The portfolios may have other transactions in the period, so the statement states no balance."]

    it "says nothing of a balance in any note or title of a table" $
      fmap (\report -> [text | text <- notesOf report <> [columnTitle column | TableBlock table <- reportBlocks report, column <- tableColumns table], Text.isInfixOf "balance" (Text.toLower text), not (Text.isInfixOf "states no balance" text)]) rentReport
        `shouldBe` Right []

    -- The lines are "from 2023-11-01", "end of 2023-11-30", "holder ",
    -- "selection tagged rent", and "btc 0 0 " then the id of the
    -- payment made then " -41000", hashed with sha256sum. No line
    -- states an opening balance.
    it "has a reference that states its selection and its lines, and no opening balance" $
      fmap (accountStatementReference preparedAt) rentOfNovember `shouldBe` Right "49FB-0739"

  describe "An account statement and the last sync" $ do
    -- The last sync reached a block dated at seenTime, 23:13:20 on 14
    -- Nov 2023 in Central Europe
    let syncedOn14th = reaching (SyncedTo 800001 (fakeBlockHash 2) seenTime)
    it "is refused when the last sync of its portfolio reached a block dated on the last day of the period, and names the portfolio" $
      accountStatement EveryWallet (const cet) (PeriodStart november1 cet) (AtEndOf day14 cet) [syncedOn14th (savings [received])]
        `shouldBe` Left (failureBecause SyncFirst "The last sync of portfolio0 on btc reached a block dated 14 November 2023, and the statement is for the end of 14 November 2023: it could miss transactions. Run hw sync first")

    it "is made when the last sync reached a block dated after the period" $
      linesOf lineTxid (accountStatement EveryWallet (const cet) (PeriodStart november1 cet) (AtEndOf day13 cet) [syncedOn14th (savings [received])]) `shouldBe` Right []

    it "is made up to now however old the last sync is" $
      linesOf lineTxid (accountStatement EveryWallet (const cet) (PeriodStart november1 cet) AtPreparation [syncedOn14th (savings [received])]) `shouldBe` Right [fakeTxHash 1]

  describe "An account statement of portfolios whose last syncs differ" $ do
    -- portfolio0 synced in January 2024, up to the block 800002.
    -- portfolio1 stopped at the block 800001, dated 23:13 on 14 Nov 2023.
    let behindOn14th = [reaching syncedInJanuary (savings [spent, received]), reaching (SyncedTo 800001 (fakeBlockHash 1) seenTime) spending]

    it "is refused when one portfolio was last synced on the last day of the period, though the other synced after it, and names that portfolio" $
      accountStatement EveryWallet (const cet) (PeriodStart november1 cet) (AtEndOf day14 cet) behindOn14th
        `shouldBe` Left (failureBecause SyncFirst "The last sync of portfolio1 on btc reached a block dated 14 November 2023, and the statement is for the end of 14 November 2023: it could miss transactions. Run hw sync first")

    it "is made for that period when it is narrowed down to the portfolio that synced after it" $
      linesOf lineTxid (accountStatement (OnePortfolio mainPortfolioRef) (const cet) (PeriodStart november1 cet) (AtEndOf day14 cet) behindOn14th)
        `shouldBe` Right [fakeTxHash 1, fakeTxHash 2]

    it "is made up to now with one portfolio behind, and names the lower of the blocks they reached" $
      fmap (map activitySynced . accountsAssets) (accountStatement EveryWallet (const cet) (PeriodStart november1 cet) AtPreparation behindOn14th)
        `shouldBe` Right [Just (BlockNamed 800001 (Just (fakeBlockHash 1)) (Just seenLocalInCet))]

    -- portfolio0 synced up to the block 800003, and has a payment
    -- received in that block. portfolio1, without a transaction, stopped
    -- at the block 800002. Both blocks are dated 2 Jan 2024.
    it "is refused up to now when a portfolio has a transaction in a block above the block another portfolio reached, and names the portfolio that is behind and both blocks" $ do
      let ahead = reaching (SyncedTo 800003 (fakeBlockHash 3) (noonOf 2024 1 2)) (savings [txOnChain paymentSummary 3 (Store.BlockRef 800003 1) 1 False "", received])
          holidays = PortfolioHistory (PortfolioRef 0 1) "" "Holidays" [On btc (PoolHistory (PoolReached syncedInJanuary InMainChain) [])]
      accountStatement EveryWallet (const cet) (PeriodStart november1 cet) AtPreparation [ahead, holidays]
        `shouldBe` Left (failureBecause SyncFirst "The last sync of portfolio1 on btc stopped at block 800002, and the statement counts a transaction of block 800003: it could miss transactions. Run hw sync first")

    -- portfolio1 never synced, and has an address on btc
    it "is refused, up to now too, when a portfolio it covers never synced on a network where another portfolio did" $ do
      let holidays = PortfolioHistory (PortfolioRef 0 1) "" "Holidays" [On btc (PoolHistory PoolNeverSynced [])]
      accountStatement EveryWallet (const cet) (PeriodStart november1 cet) AtPreparation [reaching syncedInJanuary (savings [received]), holidays]
        `shouldBe` Left (failureBecause SyncFirst "The addresses of portfolio1 on btc were never synced: the statement could miss their transactions. Run hw sync first")

  describe "An account statement that rests on a portfolio whose last sync reached a block that the chain replaced" $ do
    -- portfolio0 holds the 50000 it received in the block 800000.
    -- portfolio1 holds 40000, which portfolio0 paid it in the block
    -- 800001 of the chain that portfolio1 read. The chain then replaced
    -- its block 800001 and went on to the block 800002, where a sync
    -- ended for portfolio0 alone: portfolio0 never read its payment, and
    -- that sync found the block of portfolio1 out of the chain. Both
    -- blocks are dated 2 Jan 2024.
    let at800001 = SyncedTo 800001 (fakeBlockHash 1) (noonOf 2024 1 2)
        leftBehind = [reaching syncedInJanuary (savings [received]), reachingStale at800001 spending]
        refusal = failureBecause SyncFirst "The block that the last sync of portfolio1 on btc reached, at height 800001, was not in the chain at a later sync of another portfolio: the statement would count blocks that the chain may have replaced. Run hw sync first"

    it "is refused up to now, and names the portfolio that was left behind and the height of its block" $
      accountStatement EveryWallet (const cet) (PeriodStart november1 cet) AtPreparation leftBehind `shouldBe` Left refusal

    it "is refused for a period that both last syncs came after" $
      accountStatement EveryWallet (const cet) (PeriodStart november1 cet) (AtEndOf day14 cet) leftBehind `shouldBe` Left refusal

    it "is refused when it is narrowed down to the other portfolio, since the one left behind has a confirmed transaction" $
      accountStatement (OnePortfolio mainPortfolioRef) (const cet) (PeriodStart november1 cet) AtPreparation leftBehind `shouldBe` Left refusal

    -- portfolio0 went on to the block 800002 of the chain that has the
    -- block 800001 of portfolio1, and has read its payment: 50000 -
    -- 40000 - 1000 of fee = 9000 at the end. portfolio1 holds its 40000.
    -- The last block with a transaction is 800001, which both reached.
    it "is made when the last syncs stopped at different heights of one chain and both reached the last block counted" $
      fmap (map activityClosing) (accountsOf (accountStatement EveryWallet (const cet) (PeriodStart november1 cet) AtPreparation [reaching syncedInJanuary (savings [spent, received]), reaching at800001 spending]))
        `shouldBe` Right [9000, 40000]

  describe "An account statement when portfolio1 gave out an address after its last sync that a payment of portfolio0 had paid" $ do
    let paying transaction = [reaching syncedInJanuary (savings [withLearntAddress transaction, received]), beforeItsPayment]
        upToDay14 = accountStatement EveryWallet (const cet) (PeriodStart november1 cet) (AtEndOf day14 cet)

    it "is refused for a period with the payment, and names the transaction and the portfolio that must sync" $
      upToDay14 (paying spent)
        `shouldBe` Left (failureBecause SyncFirst "The transaction 00000000 on btc has an address of portfolio1, which the last sync of portfolio1 did not count as its own: the statement would count it as an address of somebody else. Run hw sync first")

    -- The payment is in a block dated 2 Jan 2024
    it "is made for a period that ends before the block of the payment, and lists the payment received alone" $
      linesOf lineTxid (upToDay14 (paying (datedAt (noonOf 2024 1 2) spent))) `shouldBe` Right [fakeTxHash 1]

  describe "An account statement that stops now" $ do
    it "says how many unconfirmed transactions it leaves out, and what they add up to" $
      fmap (map activityUnconfirmed . accountsAssets) (statementOver november1 AtPreparation [spentUnconfirmed, received]) `shouldBe` Right [(1, -41000)]

    it "that stops at the end of a day counts none as left out" $
      fmap (map activityUnconfirmed . accountsAssets) (statementOver november1 (AtEndOf november30 cet) [spentUnconfirmed, received]) `shouldBe` Right [(0, 0)]

  describe "The report of an account statement" $ do
    it "is titled Digital Asset Account Statement, with its period, and says above the title that it is about cryptocurrency" $
      fmap (\report -> (reportKind report, reportTitle report, reportSubtitle report, reportFooter report)) (reportOfNovember [spent, received])
        `shouldBe` Right ("Statement of cryptocurrency transactions", "Digital Asset Account Statement", "1 November 2023 to 30 November 2023", "Digital Asset Account Statement \183 1 November 2023 to 30 November 2023 \183 Ref. 1610-2DDB")

    it "starts with the facts: its period, when and by whom it was made, its reference, the custody, the wallets, the assets and the blocks of the last sync" $
      fmap (take 1 . reportBlocks) (reportOfNovember [spent, received])
        `shouldBe` Right
          [ FactsBlock
              [ Fact "Statement period" ["From 1 November 2023, 00:00 (UTC+01:00)", "To 30 November 2023, 24:00 (UTC+01:00)"],
                Fact "Prepared on" ["15 November 2026, 14:32 (UTC+01:00)"],
                Fact "Prepared by" ["The holder, from public blockchain data. Not audited."],
                Fact "Reference" ["1610-2DDB"],
                Fact "Custody" ["Self-custody: the holder keeps the keys. No exchange or online wallet."],
                Fact "Wallets" ["1 wallet, 1 portfolio"],
                Fact "Assets" ["Bitcoin (BTC), Bitcoin Cash (BCH)"],
                Fact "Blockchain data" ["Bitcoin: synchronised to block 800002, dated 2 January 2024, 13:00", "Bitcoin Cash: synchronised to block 800002, dated 2 January 2024, 13:00"]
              ]
          ]

    -- The clock is two hours ahead of UTC at both ends of June, and one
    -- hour ahead when the statement is made
    it "states each end of its period with the zone the clock has at that midnight" $ do
      let summer = TimeZone 120 True "CEST"
      fmap (factsNamed "Statement period" . accountStatementReport preparedAt) (accountStatement EveryWallet (const cet) (PeriodStart (fromGregorian 2023 6 1) summer) (AtEndOf (fromGregorian 2023 6 30) summer) [savings []])
        `shouldBe` Right [["From 1 June 2023, 00:00 (UTC+02:00)", "To 30 June 2023, 24:00 (UTC+02:00)"]]

    it "stops at the time it is made when its last day is not over, and is titled up to that day" $ do
      let report = accountStatementReport preparedAt <$> statementOver (fromGregorian 2026 11 1) AtPreparation [spent, received]
      fmap (\made -> (reportSubtitle made, factsNamed "Statement period" made)) report
        `shouldBe` Right ("1 November 2026 to 15 November 2026", [["From 1 November 2026, 00:00 (UTC+01:00)", "To 15 November 2026, 14:32 (UTC+01:00)"]])

    it "names the holder first, when it has one" $
      fmap (take 1 . concat . (\report -> [[(factName fact, factLines fact) | fact <- facts] | FactsBlock facts <- reportBlocks report]) . accountStatementReport preparedAt . (\statement -> statement {accountsHolder = "Jane Doe"})) (statementOfNovember [spent, received])
        `shouldBe` Right [("Holder", ["Jane Doe"])]

    it "has its sections in order: the summary, the portfolios, the transactions, the blocks, the notes" $
      fmap (\report -> [title | SectionBlock title <- reportBlocks report]) (reportOfNovember [spent, received])
        `shouldBe` Right ["Summary", "Activity by portfolio", "Transactions by portfolio", "Blockchain data", "Notes"]

    -- Nothing before November, 0.00050000 received, 0.00041000 sent:
    -- 0.00050000 - 0.00041000 = 0.00009000 at the end
    it "sums up each asset: its opening balance, what was received, what was sent and its closing balance, an asset without a transaction too" $
      fmap (take 1 . tablesOf) (reportOfNovember [spent, received])
        `shouldBe` Right
          [ [ ["Bitcoin (BTC)", "0.00000000", "0.00050000", "0.00041000", "0.00009000"],
              ["Bitcoin Cash (BCH)", "0.00000000", "0.00000000", "0.00000000", "0.00000000"]
            ]
          ]

    it "says under each asset of the summary how many transactions it has in the period" $
      fmap (\report -> [cellRemark cell | TableBlock table <- take 1 [block | block@(TableBlock _) <- reportBlocks report], row <- tableRows table, cell <- take 1 (rowCells row)]) (reportOfNovember [spent, received])
        `shouldBe` Right ["2 transactions", "0 transactions"]

    it "sums up each portfolio of an asset that has an account to list, and their total" $
      fmap (take 1 . drop 1 . tablesOf) (reportOfNovember [spent, received])
        `shouldBe` Right
          [ [ ["portfolio0", "0.00000000", "0.00050000", "0.00041000", "0.00009000"],
              ["Total Bitcoin", "0.00000000", "0.00050000", "0.00041000", "0.00009000"]
            ]
          ]

    it "lists the account of a portfolio: its opening balance, its lines with the balance after each, then its totals and its closing balance" $
      fmap (drop 2 . tablesOf) (reportOfNovember [spent, received])
        `shouldBe` Right
          [ [ ["1 Nov 2023", "Opening balance", "", "", "0.00000000"],
              ["14 Nov 2023", "Payment received", "0.00050000", "", "0.00050000"],
              ["14 Nov 2023", "Payment sent", "", "0.00041000", "0.00009000"],
              ["30 Nov 2023", "Closing balance", "0.00050000", "0.00041000", "0.00009000"]
            ]
          ]

    -- The fee of 1000 satoshis is 0.00001000 coins
    it "writes under each line the id of its transaction, its block, and the fee the portfolio paid" $
      fmap (\report -> [cellRemark cell | TableBlock table <- drop 2 [block | block@(TableBlock _) <- reportBlocks report], row <- tableRows table, cell <- rowCells row, not (Text.null (cellRemark cell))]) (reportOfNovember [spent, received])
        `shouldBe` Right [txid1 <> " \183 Block 800000", txid2 <> " \183 Block 800001 \183 Fee 0.00001000"]

    -- A label of 1200 words makes its line of the statement higher than a
    -- page
    it "has every word of a label higher than a page on its pages, and the line of its transaction below the label" $ do
      let labelled = txOnChain paymentSummary 1 (Store.BlockRef 800000 1) 3 False (Text.unwords (labelWords 1200))
          pages = either (const []) reportPages (reportOfNovember [spent, labelled])
      (wordsInRoom (labelWords 1200) pages, filter (== txid1 <> " \183 Block 800000") (concatMap textsInRoom pages))
        `shouldBe` (labelWords 1200, [txid1 <> " \183 Block 800000"])

    it "heads the tables and the blocks of an asset with its name and its unit, and the account of a portfolio with its description" $
      fmap (\report -> [(title, remark) | GroupBlock title remark <- reportBlocks report]) (reportOfNovember [spent, received])
        `shouldBe` Right [("Bitcoin (BTC)", ""), ("portfolio0 \183 Bitcoin (BTC)", "Savings"), ("Bitcoin (BTC)", ""), ("Bitcoin Cash (BCH)", "")]

    it "lists the account of a portfolio that held coins and had no transaction" $
      fmap (drop 2 . tablesOf . accountStatementReport preparedAt) (statementOver (fromGregorian 2023 12 1) (AtEndOf (fromGregorian 2023 12 31) cet) [spent, received])
        `shouldBe` Right
          [ [ ["1 Dec 2023", "Opening balance", "", "", "0.00009000"],
              ["31 Dec 2023", "Closing balance", "0.00000000", "0.00000000", "0.00009000"]
            ]
          ]

    it "has no table of portfolios or of transactions when nothing was held and nothing happened" $
      fmap (\report -> ([title | SectionBlock title <- reportBlocks report], length (tablesOf report))) (reportOfNovember [])
        `shouldBe` Right (["Summary", "Blockchain data", "Notes"], 1)

    -- No transaction came before November, so no block is before the
    -- period. The payment made is the last one counted, in block 800001.
    it "names on each network the block of the last sync, the last block before the period and the last block with a transaction" $
      fmap (\report -> [(factName fact, factLines fact) | FactsBlock facts <- drop 1 (reportBlocks report), fact <- facts]) (reportOfNovember [spent, received])
        `shouldBe` Right
          [ ("Last block of the sync", ["Block 800002, dated 2 January 2024, 13:00", "Hash " <> hashOfBlock2]),
            ("Last block before the period", ["None: no transaction came before the period"]),
            ("Last block with a transaction", ["Block 800001, dated 14 November 2023, 23:13", "Hash not available: the server did not give it"]),
            ("Last block of the sync", ["Block 800002, dated 2 January 2024, 13:00", "Hash " <> hashOfBlock2]),
            ("Last block before the period", ["None: no transaction came before the period"]),
            ("Last block with a transaction", ["None: the statement counts no transaction"])
          ]

    -- The value of a fact starts 118 points to the right of its name
    it "gives every fact a name that ends before its value starts" $
      fmap (\report -> [factName fact | FactsBlock facts <- reportBlocks report, fact <- facts, textWidth Regular bodySize 0 (factName fact) >= 118]) (reportOfNovember [spent, received])
        `shouldBe` Right []

    -- A reader who sees a block dated weeks before the period must not
    -- take it for the block where the opening balance stops
    it "says that the two blocks it names hold a transaction of the wallets, and that the blocks after each hold none" $
      fmap (any (Text.isSuffixOf "The section Blockchain data names two blocks that hold a transaction of the wallets: the last one before the period, and the last one that the statement counts. The blocks after each of them, up to that end of the period, hold none.") . notesOf) (reportOfNovember [spent, received])
        `shouldBe` Right True

    it "says first who prepared it, that the wallets are self-custody wallets, and what it covers" $
      fmap (take 3 . notesOf) (reportOfNovember [spent, received])
        `shouldBe` Right
          [ "This statement was prepared by the holder of the wallets, from the data of public blockchains. No third party has audited or confirmed it.",
            "The wallets are self-custody wallets: the holder keeps the keys that control the assets. They are not accounts at an exchange, at a bank or with an online wallet service, and no third party holds the assets.",
            "The statement covers only the wallets it was prepared from. Assets the holder keeps elsewhere, such as at an exchange or in another wallet, are not part of it."
          ]

    it "says in a note that an amount sent includes the fee" $
      fmap (filter ("An amount received" `Text.isPrefixOf`) . notesOf) (reportOfNovember [spent, received])
        `shouldBe` Right ["An amount received is what a transaction added to the addresses of a portfolio, and an amount sent is what it took from them. An amount sent includes the transaction fee. A line states the fee when the portfolio paid all of it."]

    it "says that it gives no value in a currency when it has no price" $
      fmap (filter ("Amounts are in units" `Text.isPrefixOf`) . notesOf) (reportOfNovember [spent, received])
        `shouldBe` Right ["Amounts are in units of each asset, to eight decimal places. One unit is 100,000,000 satoshis. The statement gives no value in a currency."]

    -- The payment made is unconfirmed: it would take 41000 satoshis
    -- from the balance
    it "says in a note what the unconfirmed transactions left out would change" $
      fmap (filter ("Transactions that were not confirmed" `Text.isPrefixOf`) . notesOf . accountStatementReport preparedAt) (statementOver november1 AtPreparation [spentUnconfirmed, received])
        `shouldBe` Right ["Transactions that were not confirmed are not listed. On Bitcoin, 1 unconfirmed transaction was left out, which would change the balance by -0.00041000 BTC."]

    -- The name in the logo is the one place a report names a program
    it "names no program on any of its pages, but hw once, in its logo" $ do
      let texts = either (const []) (\report -> [Text.toLower text | page <- reportPages report, TextMark _ _ _ _ _ _ text <- page]) (reportOfNovember [spent, received])
      ([text | text <- texts, "hw" `elem` Text.words text], [text | text <- texts, "haskoin" `Text.isInfixOf` text]) `shouldBe` (["hw"], [])

  describe "The report of an account statement with a payment from one portfolio to another" $ do
    -- portfolio0 receives 50000 from others, then pays 40000 to
    -- portfolio1 with 1000 of fee
    let reportOf scope histories = accountStatementReport preparedAt <$> statementOfPortfolios scope histories
        transferReport = reportOf EveryWallet [savings [spent, received], spending]

    -- The 40000 stayed with the holder. 50000 came from others, and the
    -- fee of 1000 is all that went to others: 0 + 50000 - 1000 = 49000
    it "sums up an asset by what its portfolios received from others and sent to others: the payment counts for its fee alone" $
      fmap (take 1 . tablesOf) transferReport
        `shouldBe` Right [[["Bitcoin (BTC)", "0.00000000", "0.00050000", "0.00001000", "0.00049000"]]]

    -- portfolio0: 50000 - 41000 = 9000. portfolio1: 40000. The total:
    -- 50000 + 40000 - 40000 = 50000 received, 41000 - 40000 = 1000 sent,
    -- 9000 + 40000 = 49000 at the end
    it "sums up each portfolio with the payment, then takes the payment off what was received and what was sent, in a row above the total" $
      fmap (take 1 . drop 1 . tablesOf) transferReport
        `shouldBe` Right
          [ [ ["portfolio0", "0.00000000", "0.00050000", "0.00041000", "0.00009000"],
              ["portfolio1", "0.00000000", "0.00040000", "0.00000000", "0.00040000"],
              ["Transfers between portfolios", "", "-0.00040000", "-0.00040000", ""],
              ["Total Bitcoin", "0.00000000", "0.00050000", "0.00001000", "0.00049000"]
            ]
          ]

    it "keeps the payment in the account of the portfolio it pays, and in the totals of that account" $
      fmap (take 1 . drop 3 . tablesOf) transferReport
        `shouldBe` Right
          [ [ ["1 Nov 2023", "Opening balance", "", "", "0.00000000"],
              ["14 Nov 2023", "Transfer from portfolio0", "0.00040000", "", "0.00040000"],
              ["30 Nov 2023", "Closing balance", "0.00040000", "0.00000000", "0.00040000"]
            ]
          ]

    -- portfolio0 receives 50000 twice, then pays 60000 to portfolio1 and
    -- 30000 to another wallet, with 1000 of fee: 100000 - 91000 = 9000.
    -- The total: 100000 + 60000 - 60000 = 100000 received, 91000 - 60000
    -- = 31000 sent, 9000 + 60000 = 69000 at the end
    it "takes off what went to the other portfolio alone, when the payment pays somebody else too" $
      fmap (take 1 . drop 1 . tablesOf) (reportOf EveryWallet paidInPart)
        `shouldBe` Right
          [ [ ["portfolio0", "0.00000000", "0.00100000", "0.00091000", "0.00009000"],
              ["portfolio1", "0.00000000", "0.00060000", "0.00000000", "0.00060000"],
              ["Transfers between portfolios", "", "-0.00060000", "-0.00060000", ""],
              ["Total Bitcoin", "0.00000000", "0.00100000", "0.00031000", "0.00069000"]
            ]
          ]

    -- The statement is of portfolio0 alone: the 40000 left what it
    -- covers, with the fee of 1000
    it "counts as sent a payment to a portfolio the statement leaves out, and has no row of transfers" $
      fmap (take 2 . tablesOf) (reportOf (OnePortfolio mainPortfolioRef) [savings [spent, received], spending])
        `shouldBe` Right
          [ [["Bitcoin (BTC)", "0.00000000", "0.00050000", "0.00041000", "0.00009000"]],
            [ ["portfolio0", "0.00000000", "0.00050000", "0.00041000", "0.00009000"],
              ["Total Bitcoin", "0.00000000", "0.00050000", "0.00041000", "0.00009000"]
            ]
          ]

    it "says in a note that such a payment is in both accounts, and that the amounts of an asset leave it out but for its fee" $
      fmap (filter ("A payment from one portfolio" `Text.isPrefixOf`) . notesOf) transferReport
        `shouldBe` Right ["A payment from one portfolio to another is a transfer. It is listed in both accounts: sent by the first and received by the second. Each line names the other portfolio. The amounts received and sent of an asset are what its portfolios received from others and sent to others: they leave out what a transfer moved, and count its fee as sent. Where there are transfers, the row Transfers between portfolios states what is left out."]

    it "says in that note, when it leaves portfolios out, that a transfer to one of them is counted as sent" $
      fmap (filter ("A payment from one portfolio" `Text.isPrefixOf`) . notesOf) (reportOf (OnePortfolio mainPortfolioRef) [savings [spent, received], spending])
        `shouldBe` Right ["A payment from one portfolio to another is a transfer. It is listed in both accounts: sent by the first and received by the second. Each line names the other portfolio. The amounts received and sent of an asset are what its portfolios received from others and sent to others: they leave out what a transfer moved, and count its fee as sent. Where there are transfers, the row Transfers between portfolios states what is left out. A portfolio the statement does not cover has no account here. A transfer to it or from it is counted as sent or received, and its line still names that portfolio."]

  describe "An account statement with prices" $ do
    -- 9000 satoshis are 0.00009 bitcoins: 0.00009 x 87500 = 7.875,
    -- which rounds to 7.88
    it "states the value of each closing balance at the price of its asset, and their total" $
      fmap (take 1 . drop 1 . tablesOf . accountStatementReport preparedAt) valuedOfNovember
        `shouldBe` Right
          [ [ ["Bitcoin (BTC)", "0.00009000", "87,500.00", "7.88"],
              ["Bitcoin Cash (BCH)", "0.00000000", "", ""],
              ["Total value", "", "", "7.88"]
            ]
          ]

    it "names the currency in the titles of the columns of prices and values" $
      fmap (\statement -> [columnTitle column | TableBlock table <- take 1 (drop 1 [block | block@(TableBlock _) <- reportBlocks (accountStatementReport preparedAt statement)]), column <- tableColumns table]) valuedOfNovember
        `shouldBe` Right ["Asset", "Closing balance", "Price (CHF)", "Value (CHF)"]

    it "states no value for a transaction" $
      fmap (take 1 . drop 3 . tablesOf . accountStatementReport preparedAt) valuedOfNovember
        `shouldBe` Right
          [ [ ["1 Nov 2023", "Opening balance", "", "", "0.00000000"],
              ["14 Nov 2023", "Payment received", "0.00050000", "", "0.00050000"],
              ["14 Nov 2023", "Payment sent", "", "0.00041000", "0.00009000"],
              ["30 Nov 2023", "Closing balance", "0.00050000", "0.00041000", "0.00009000"]
            ]
          ]

    it "says in its facts and in a note that the holder gave the prices, where they came from, and what they value" $
      fmap (\statement -> let report = accountStatementReport preparedAt statement in (factsNamed "Valuation" report, [note | note <- notesOf report, "Values are in CHF." `Text.isPrefixOf` note])) valuedOfNovember
        `shouldBe` Right
          ( [["In CHF, at the prices the holder gave", "Source of the prices: the tax office"]],
            ["Values are in CHF. The value of a closing balance is the balance times the price of its asset, rounded to the nearest hundredth. The holder gave the prices. Their source: the tax office. The prices are those of the end of the period, so the transactions and the opening balances are not valued."]
          )

    it "is refused when an asset the wallets hold at the end of the period has no price: the total would leave it out" $
      (orFail . accountsValued (Valuation "CHF" [(AnyNetwork bch, Price 400 0)] "") =<< statementOfNovember [spent, received])
        `shouldBe` Left "The wallets hold coins on btc, which has no price: give one with --price btc=PRICE, or the total value would leave them out"

    it "needs no price for an asset the wallets hold none of at the end of the period" $
      fmap accountsValuation valuedOfNovember `shouldBe` Right (Just (Valuation "CHF" [(AnyNetwork btc, Price 87500 0)] "the tax office"))

    it "is refused a price for a network it does not cover" $
      (orFail . accountsValued (Valuation "CHF" [(AnyNetwork btc, Price 87500 0), (AnyNetwork bch, Price 400 0)] "") =<< statementOver november1 AtPreparation [spent, received])
        `shouldBe` Left "The statement does not cover bch, which --price names: it covers btc"

  -- The references below are the first eight digits of the SHA-256 hash
  -- of the lines a statement states, worked out apart from hw with
  -- sha256sum. For the statement of November of the two payments, the
  -- lines are "from 2023-11-01", "end of 2023-11-30", "holder ", "btc 0
  -- 0 opening 0", "btc 0 0 " then the id of the payment received then
  -- " 50000", "btc 0 0 " then the id of the payment made then
  -- " -41000", and "bch 0 0 opening 0".
  describe "The reference of an account statement" $ do
    it "is eight digits of the hash of its period, its holder, its opening balances and its lines" $
      fmap (accountStatementReference preparedAt) (statementOfNovember [spent, received]) `shouldBe` Right "1610-2DDB"

    it "is the same whenever the statement of a period is made" $ do
      let aYearLater = ZonedTime (LocalTime (fromGregorian 2027 11 15) (TimeOfDay 9 0 0)) cet
      fmap (accountStatementReference aYearLater) (statementOfNovember [spent, received]) `shouldBe` Right "1610-2DDB"

    it "is the same whatever hash the blocks it names are given" $
      fmap (accountStatementReference preparedAt . namingAccountBlocks [(AnyNetwork btc, 800001, fakeBlockHash 9)]) (statementOfNovember [spent, received]) `shouldBe` Right "1610-2DDB"

    -- The third line is then "holder Jane Doe"
    it "changes with the holder" $
      fmap (accountStatementReference preparedAt . (\statement -> statement {accountsHolder = "Jane Doe"})) (statementOfNovember [spent, received]) `shouldBe` Right "B91B-8CFA"

    -- Two lines follow the accounts: "currency CHF" and "price btc
    -- 87,500.00"
    it "changes with the prices" $
      fmap (accountStatementReference preparedAt) valuedOfNovember `shouldBe` Right "B42F-F589"

  describe "The hashes of the blocks an account statement names" $ do
    -- The payment received on the 14th is the last block before the
    -- period, and the payment made on the 20th the last block counted
    let fromThe15th =
          accountStatement
            EveryWallet
            (const cet)
            (PeriodStart november15 cet)
            (AtEndOf november30 cet)
            [reaching syncedInJanuary (savings [datedAt on20th spent, received])]

    it "are to be asked for the last block before the period and for the last block counted" $
      fmap accountBlocksUnnamed fromThe15th `shouldBe` Right [(AnyNetwork btc, 800000), (AnyNetwork btc, 800001)]

    it "are asked once when the two are one block, as in a period without a transaction" $
      fmap accountBlocksUnnamed (accountStatement EveryWallet (const cet) (PeriodStart november15 cet) (AtEndOf november30 cet) [reaching syncedInJanuary (savings [received])])
        `shouldBe` Right [(AnyNetwork btc, 800000)]

    it "are those given for their network and their height" $
      fmap (map (\asset -> (blockNamedHash <$> activityOpeningBlock asset, blockNamedHash <$> activityLastBlock asset)) . accountsAssets . namingAccountBlocks [(AnyNetwork btc, 800000, fakeBlockHash 8), (AnyNetwork btc, 800001, fakeBlockHash 9)]) fromThe15th
        `shouldBe` Right [(Just (Just (fakeBlockHash 8)), Just (Just (fakeBlockHash 9)))]

  describe "A day in the lines of a table" $
    it "is written short, with its month as a word and no zero before the day" $
      (shortDate (fromGregorian 2025 12 31), shortDate (fromGregorian 2026 1 5)) `shouldBe` ("31 Dec 2025", "5 Jan 2026")

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The rules that every command which signs or sends a transaction
-- keeps, each tested over every path that can break it.
--
-- A fault of these commands is most often a rule that holds on one path
-- and not on its sibling: by a pending id and not by a file, with a typed
-- yes and not with @--yes@, in @send@ and not in @broadcast@. So this
-- module is the one home of the rules, and each rule is one group of
-- tests, made from a table of paths: a new path is one new row of its
-- table, and it gets every rule.
--
-- The user of these rules works with their own files and an honest
-- store. A file that somebody else made, and a store that lies, are out:
-- no rule here is about them. An honest store still fails: it cannot be
-- reached, it refuses a transaction and says why, it is too busy, its
-- answer is lost after it took the transaction, it answers with an
-- error, it does not list the transaction.
--
-- = The rules
--
-- Each rule names where it comes from: the manual (@docs\/@), or a note
-- of @claude-notes\/@ that keeps a ruling of the owner.
--
-- 1. A command shows the transaction, with each warning of its view,
--    before the secret or the question that agrees to it, and
--    @broadcast --yes@, which shows nothing before it sends, writes each
--    warning on the error output after @Warning:@.
--    (@docs\/transaction-files.md@, \"An output that a recovery would not
--    find\"; @docs\/addresses.md@, \"A transaction that is not sent yet\".)
-- 2. A file of a transaction that the wallet holds is shown with the time
--    the wallet has for it: @from a file@ stands for a transaction that
--    the wallet does not hold. (@docs\/addresses.md@, the fields of a
--    transaction that is not sent yet; the help of @show@.)
-- 3. A transaction that is signed already, that was sent, or that is in
--    conflict is refused with one sentence by @signtx@ and by @signsweep@,
--    by its id and from its file, before the secret is asked for.
--    (@docs\/payments.md@, @signtx@: \"It refuses these too, before the
--    mnemonic\", \"signsweep refuses the same\".)
-- 4. An input that ends before an answer cancels the command: it exits
--    with 1, names the option that answers the question in a script, and
--    changes nothing. (@docs\/scripts.md@, \"The exit code\" and
--    \"Options answer the questions\".)
-- 5. A transaction that the store did not take stays signed and not sent:
--    the command exits with 1, gives the reason of the store, and names
--    the commands that take the transaction from there.
--    (@docs\/payments.md@, @send@ and @broadcast@; @docs\/sweeps.md@.)
-- 6. A transaction that the store may have taken is never left as not
--    sent: the command exits with 1 and says that it may still be
--    confirmed, and a transaction of a portfolio stays pending as sent.
--    (@docs\/payments.md@, @broadcast@; @docs\/scripts.md@, \"A sending
--    that fails may have left the computer\"; @claude-notes\/sending.md@.)
-- 7. The listing of the store decides, not its answer to the handing
--    over: a sending whose answer was lost succeeds when the store lists
--    the transaction. (@docs\/payments.md@, @broadcast@.)
-- 8. What a sending records is saved before it waits: a command stopped
--    while the store holds the transaction leaves it signed, and one
--    stopped while it waits for the listing leaves it pending as sent.
--    (@docs\/payments.md@, @send@: \"If you interrupt send after the
--    mnemonic\"; @claude-notes\/sending.md@.)
-- 9. A sending that the store lists is a success when the sync after it
--    fails: the command exits with 0, names @sync@, and the transaction
--    stays pending as sent. (@docs\/payments.md@, @broadcast@.)
-- 10. The command that a failure names finishes the sending: @broadcast@
--    sends a transaction that was not taken, and @sync@ finds one that
--    was. (@docs\/payments.md@, @broadcast@.)
-- 11. With @--json@, the answer or the error is one JSON document on the
--    standard output, and an error has the sentence of the screen.
--    (@docs\/scripts.md@, \"An error is an answer too\".)
--
-- Older specs test these rules over every path, so they have no rows
-- here:
--
-- 12. A transaction that spends a locked coin is refused by @signtx@ and
--    by @broadcast@, by its id and from its file, with @--yes@ too,
--    before anything is asked: "Haskoin.Wallet.Workflow.TagSpec" and
--    "Haskoin.Wallet.Workflow.PaymentSpec". They send with @--yes@: the
--    two rows of @broadcast@ and its question are here.
-- 13. The view of a file names each pending transaction that holds a coin
--    it spends, and the sending of the file leaves that one in conflict:
--    "Haskoin.Wallet.Workflow.SigningSpec".
-- 14. @sync@ sends again a transaction that is pending as sent and that
--    the store does not list, names the one it could not send, and keeps
--    it pending: "Haskoin.Wallet.Workflow.PaymentSpec".
-- 15. A no to a question changes nothing, and the command exits with 1:
--    "Haskoin.Wallet.Workflow.SigningSpec" (@broadcast@, a file to
--    replace), "Haskoin.Wallet.Workflow.SweepCommandSpec" (@sweep@),
--    "Haskoin.Wallet.Workflow.SendSpec" (the questions of a payment),
--    "Haskoin.Wallet.Workflow.BumpFeeSpec" (@bumpfee@).
-- 16. A store that cannot be reached stops @send@, @sendall@ and @sweep@
--    before the secret, and leaves to @broadcast@ a transaction that
--    stays signed: "Haskoin.Wallet.Workflow.SendSpec",
--    "Haskoin.Wallet.Workflow.SweepCommandSpec",
--    "Haskoin.Wallet.Workflow.SigningSpec".
--
-- = The tables
--
-- A row leaves out a cell that an older spec has: its @elsewhere@ names
-- the cell, and the comment of the row names the spec. The sending of a
-- replacement that @bumpfee@ prepared is no row: it retires the payment
-- it replaces, which "Haskoin.Wallet.Workflow.BumpFeeSpec" tests.
--
-- The store of a test has its address on a port that differs from run to
-- run. A payment with change shuffles its outputs, and its lock time is
-- drawn at random now and then, so its txid differs too. The tests read
-- what hw wrote with the address written @STORE\/@ and the short id of
-- the transaction written @SHORT@ ('asWritten'), and every expectation is
-- then a literal.
module Haskoin.Wallet.Workflow.SendingRulesSpec (spec) where

import Control.Monad (forM_, unless, void)
import qualified Data.Bytewise.Json as Json
import qualified Data.Bytewise.Json.KeyMap as KeyMap
import Data.IORef (IORef, modifyIORef, readIORef)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Haskoin
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Store (PublishFailure (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import qualified Toml

spec :: Spec
spec = do
  warningSpec
  heldFileSpec
  refusedToSignSpec
  inputEndedSpec
  notTakenSpec
  maybeTakenSpec
  notListedSpec
  answerLostSpec
  stoppedSpec
  syncAfterSpec
  finishedSpec
  jsonSpec
  lockedCoinSpec

{- The sendings -}

-- | What the wallet keeps of the transaction of a sending, which decides
-- what a failure leaves and says
data Keeps
  = -- | The wallet holds the transaction as pending before the sending,
    -- or the command makes it pending when it signs it
    StaysPending
  | -- | A file of a transaction of a portfolio, which the wallet does not
    -- hold: it becomes pending once the store took it, or may have
    BecomesPending
  | -- | A sweep that pays no portfolio: the wallet never keeps it
    SweepOfNobody
  | -- | A file of a transaction of no portfolio: the wallet never keeps it
    FileOfNobody
  deriving (Eq, Show)

-- | A cell of the table that an older spec has
data Cell = Refused | TooBusy | SyncAfterFails | SentAgain
  deriving (Eq, Show)

-- | A path that sends a transaction: a command, and the way the
-- transaction comes to it
data Sending = Sending
  { name :: String,
    -- | The chain of the store
    chain :: Chain,
    -- | Bring a home to the point where the command runs: its arguments,
    -- and what the user types
    ready :: FilePath -> IO ([String], [Text]),
    keeps :: Keeps,
    elsewhere :: [Cell]
  }

-- | Every path that sends a transaction. The payment is the one of the
-- shared fixtures: 20000 satoshis to another wallet at 10 satoshis a
-- byte, from the coin of 50000. The sweep takes the coin of 30000 of the
-- key of the tests.
sendings :: [Sending]
sendings =
  [ -- "Haskoin.Wallet.Workflow.SendSpec" has the four cells of send and of
    -- sendall
    Sending "send" paidChain (\home -> (["send", toOther, "--fee-rate", "10"], seedOnce) <$ synced home) StaysPending [Refused, TooBusy, SyncAfterFails, SentAgain],
    Sending "sendall" paidChain (\home -> (["sendall", textOf (otherAddr 0), "--fee-rate", "10"], seedOnce) <$ synced home) StaysPending [Refused, TooBusy, SyncAfterFails, SentAgain],
    -- "Haskoin.Wallet.Workflow.SweepCommandSpec" has the cells of sweep
    sweepIntoPortfolio,
    Sending "sweep to an address of no portfolio" oldKeyChain (sweepTo (otherAddr 0) ["--network", "btc", "--yes"] []) SweepOfNobody [Refused],
    -- "Haskoin.Wallet.Workflow.SigningSpec" has the cells of broadcast
    Sending "broadcast TXID --yes" paidChain (\home -> (\nosig -> (["broadcast", nosig, "--yes"], [])) <$> paymentSigned home) StaysPending [Refused, TooBusy],
    Sending "broadcast TXID and a typed yes" paidChain (\home -> (\nosig -> (["broadcast", nosig], ["y"])) <$> paymentSigned home) StaysPending [],
    Sending "broadcast --input of the file of a signed pending transaction" paidChain exportedFile StaysPending [],
    Sending "broadcast --input of a file signed apart, of a transaction held unsigned" paidChain (\home -> (["broadcast", "--input", home </> "signed.psbt", "--yes"], []) <$ signedApart home) StaysPending [],
    Sending "broadcast --input of a payment of the wallet that it does not hold" paidChain notHeldFile BecomesPending [],
    Sending "broadcast --input of a sweep that pays no portfolio" oldKeyChain sweepFileOfNobody FileOfNobody []
  ]
  where
    exportedFile home = do
      nosig <- paymentSigned home
      _ <- answer home ["exporttx", nosig, home </> "signed.psbt"] []
      return (["broadcast", "--input", home </> "signed.psbt", "--yes"], [])
    notHeldFile home = do
      forgotten home =<< signedApart home
      return (["broadcast", "--input", home </> "signed.psbt"], ["y"])
    sweepFileOfNobody home = do
      synced home
      keys <- writeKeyFile home
      _ <- answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf (otherAddr 0), "--network", "btc", "--fee-rate", "10", "--output", home </> "sweep.psbt"] []
      _ <- answer home ["signsweep", "--input", home </> "sweep.psbt", "--key-file", keys, "--output", home </> "signed.psbt"] []
      return (["broadcast", "--input", home </> "signed.psbt", "--yes"], [])

-- | The sweep of the coin of the key into the first address of the
-- portfolio, with a yes to its question
sweepIntoPortfolio :: Sending
sweepIntoPortfolio = Sending "sweep into a portfolio" oldKeyChain (sweepTo (externalAddr 0) [] ["y"]) StaysPending [Refused, SentAgain]

-- | The payment of the tests, as preparetx and send take it
toOther :: String
toOther = fixedTo (otherAddr 0) "0.0002"

-- | A home ready for sweep: synced, with the file of the key. The sweep
-- pays the address given, with the options and the typed lines given.
sweepTo :: Address 'Btc -> [String] -> [Text] -> FilePath -> IO ([String], [Text])
sweepTo address options typed home = do
  synced home
  keys <- writeKeyFile home
  return (["sweep", "--key-file", keys, "--sweep-to", textOf address, "--fee-rate", "10"] <> options, typed)

-- | Prepare a payment in a home that is synced, to the recipient given,
-- at 10 satoshis a byte: the wallet holds it unsigned, and its file is
-- unsigned.psbt. The nosigHash of the payment.
preparedTo :: String -> FilePath -> IO String
preparedTo recipient home =
  nosigOf =<< txOf =<< answer home ["preparetx", recipient, "--fee-rate", "10", "--output", home </> "unsigned.psbt"] []

-- | Prepare the sweep of the coin of the key in a home that is synced, to
-- the address given, at 10 satoshis a byte: the wallet holds a sweep
-- that pays one of its portfolios unsigned, and the file of the sweep is
-- unsigned.psbt. The nosigHash of the sweep.
sweepPreparedTo :: Address 'Btc -> FilePath -> IO String
sweepPreparedTo address home = do
  keys <- writeKeyFile home
  nosigOf =<< txOf =<< answer home ["preparesweep", "--key-file", keys, "--sweep-to", textOf address, "--fee-rate", "10", "--output", home </> "unsigned.psbt"] []

-- | A synced home that holds the payment of the tests unsigned, with its
-- file unsigned.psbt: its nosigHash
paymentPrepared :: FilePath -> IO String
paymentPrepared home = synced home >> preparedTo toOther home

-- | A synced home that holds the sweep into the first address of the
-- portfolio unsigned, with its file unsigned.psbt: its nosigHash
sweepPrepared :: FilePath -> IO String
sweepPrepared home = synced home >> sweepPreparedTo (externalAddr 0) home

-- | 'paymentPrepared', with the file signed.psbt that signtx --input
-- signed from the unsigned file, as an offline computer does: the wallet
-- still holds the payment unsigned
signedApart :: FilePath -> IO String
signedApart home = do
  nosig <- paymentPrepared home
  nosig <$ answer home ["signtx", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"] seedOnce

-- | Delete a pending transaction of a home, which leaves its file: a
-- second computer of the wallet never held the transaction either
forgotten :: FilePath -> String -> IO ()
forgotten home nosig = void $ answer home ["deletetx", nosig, "--yes"] []

-- | The rows that an older spec does not have a cell of
without :: Cell -> [Sending] -> [Sending]
without cell = filter ((cell `notElem`) . (.elsewhere))

-- | The rows of the transactions of a portfolio: the wallet keeps one of
-- them, at some point
ofAPortfolio :: [Sending] -> [Sending]
ofAPortfolio = filter ((`elem` [StaysPending, BecomesPending]) . (.keeps))

{- What a command left -}

-- | A text that hw wrote in a home, with the address of the store of the
-- home written STORE\/ and the short id of each signed pending
-- transaction of the home written SHORT
asWritten :: FilePath -> Text -> IO Text
asWritten home text = do
  server <- serverOf home
  held <- pendingTxsOf home
  shorts <- mapM (fmap (Text.pack . shortOf) . txidOf) [info | info <- held, fmap fst (pendingState info) == Just True]
  return $ foldr (`Text.replace` "SHORT") (Text.replace server "STORE/" text) shorts

-- | What hw wrote on its standard output, on one line, as 'asWritten' writes
-- it
saidBy :: FilePath -> Run -> IO Text
saidBy home run = asWritten home (Text.unwords (Text.words (runOut run)))

-- | What the wallet holds as pending, each transaction as signed and as
-- sent, and how many transactions the store took
keptIn :: FilePath -> IORef Chain -> IO ([(Bool, Bool)], Int)
keptIn home chain = do
  held <- pendingTxsOf home
  taken <- inMempool <$> readIORef chain
  return (mapMaybe pendingState held, length taken)

-- | How a command ended, what it said, and what it left ('saidBy',
-- 'keptIn')
leftBy :: FilePath -> IORef Chain -> Run -> IO (ExitCode, Text, ([(Bool, Bool)], Int))
leftBy home chain run = (,,) (runExit run) <$> saidBy home run <*> keptIn home chain

-- | The pending transactions that a transaction which the store did not
-- take leaves, and what the failure says after the reason of the store
notTaken :: Keeps -> ([(Bool, Bool)], Text)
notTaken StaysPending = ([(True, False)], ". The transaction is signed and stays pending: broadcast SHORT sends it again, and deletetx SHORT deletes it and frees its coins")
notTaken BecomesPending = ([], ". The wallet does not hold this transaction, and its file is not changed: broadcast --input sends it again")
notTaken SweepOfNobody = ([], ". The wallet keeps nothing of a sweep that pays none of its portfolios: run sweep again to send it")
notTaken FileOfNobody = ([], ". The wallet does not hold this transaction, and its file is not changed: broadcast --input sends it again")

-- | The pending transactions that a transaction which the store may have
-- taken leaves, and what the failure says after the reason of the store
maybeTaken :: Keeps -> ([(Bool, Bool)], Text)
maybeTaken StaysPending = ([(True, True)], ". It may still be confirmed, so do not pay again. The transaction stays pending as sent: sync looks for it and sends it again, and deletetx SHORT gives it up")
maybeTaken BecomesPending = maybeTaken StaysPending
maybeTaken SweepOfNobody = ([], ". It may still be confirmed. The wallet keeps nothing of a sweep that pays none of its portfolios: run sweep again to send it")
maybeTaken FileOfNobody = ([], ". It may still be confirmed, so do not pay again. The wallet does not hold this transaction, and its file is not changed: broadcast --input sends it again")

{- Rule 5 -}

notTakenSpec :: Spec
notTakenSpec =
  describe "A transaction that the store did not take stays signed and not sent: the command exits with 1, gives the reason of the store, and names the commands that take the transaction from there" $ do
    forM_ (without Refused sendings) $ \row ->
      it (row.name <> ", when the store refuses the transaction and says why") $
        withChainNotPublishing (NotPublished "bad-txns-inputs-missingorspent") row.chain $ \home chain -> do
          run <- uncurry (hw home) =<< row.ready home
          let (held, note) = notTaken row.keeps
          leftBy home chain run
            `shouldReturn` (ExitFailure 1, "Error: The store at STORE/btc/ refused the transaction: \"bad-txns-inputs-missingorspent\"" <> note, (held, 0))

    forM_ (without TooBusy sendings) $ \row ->
      it (row.name <> ", when the store is too busy to take the transaction") $
        withChainNotPublishing (PublishFailed "the store is busy") row.chain $ \home chain -> do
          run <- uncurry (hw home) =<< row.ready home
          let (held, note) = notTaken row.keeps
          leftBy home chain run
            `shouldReturn` (ExitFailure 1, "Error: The store at STORE/btc/ is busy: wait, then try again" <> note, (held, 0))

{- Rule 6 -}

-- The store took the transaction, and its answer is the error page of a
-- proxy. Every question after that gets the same page, so hw cannot learn
-- whether the store lists the transaction, and does not wait for it.
maybeTakenSpec :: Spec
maybeTakenSpec =
  describe "A transaction that the store may have taken is never left as not sent: the command exits with 1 and says that it may still be confirmed, and a transaction of a portfolio stays pending as sent" $
    forM_ sendings $ \row ->
      it (row.name <> ", when the answer of the store is lost and the store answers with an error from then on") $
        withChainAwayOnceItTook row.chain $ \home chain -> do
          run <- uncurry (hw home) =<< row.ready home
          let (held, note) = maybeTaken row.keeps
          leftBy home chain run
            `shouldReturn` (ExitFailure 1, "Error: The store at STORE/btc/ answered with an error hw could not read: HTTP 502. The transaction may have been handed to the network all the same" <> note, (held, 1))

-- The same rule, for a store that takes the transaction and never lists
-- it. Each such sending waits ten seconds, so this group has one row: the
-- one command that no older spec has this cell of. send and sendall have
-- it in "Haskoin.Wallet.Workflow.SendSpec", a sweep to no portfolio in
-- "Haskoin.Wallet.Workflow.SweepCommandSpec", and broadcast, by an id and
-- from a file, in "Haskoin.Wallet.Workflow.SigningSpec".
notListedSpec :: Spec
notListedSpec =
  describe "A transaction that the store took and does not list within ten seconds is never left as not sent: the command exits with 1 and says that it may still be confirmed, and the transaction stays pending as sent" $
    forM_ [sweepIntoPortfolio] $ \row ->
      it row.name $
        withChainNotListing row.chain $ \home chain -> do
          run <- uncurry (hw home) =<< row.ready home
          let (held, note) = maybeTaken row.keeps
          leftBy home chain run
            `shouldReturn` (ExitFailure 1, "Error: The transaction was handed to the network but the store has not seen it after 10 seconds" <> note, (held, 0))

{- Rule 7 -}

-- The sync that follows the sending finds the transaction on the network,
-- and retires it from the pending transactions
answerLostSpec :: Spec
answerLostSpec =
  describe "The listing of the store decides, not its answer to the handing over: a sending whose answer was lost succeeds when the store lists the transaction" $
    forM_ sendings $ \row ->
      it row.name $
        withChainLosingAnswer row.chain $ \home chain -> do
          run <- uncurry (hw home) =<< row.ready home
          ((,) (runExit run) <$> keptIn home chain) `shouldReturn` (ExitSuccess, ([], 1))

{- Rule 8 -}

stoppedSpec :: Spec
stoppedSpec =
  describe "What a sending records is saved before it waits: a command stopped while the store holds the transaction leaves it signed, and one stopped while it waits for the listing leaves it pending as sent" $ do
    -- The store neither took the transaction nor refused it. The wallet
    -- never keeps a transaction of no portfolio. A payment of the wallet
    -- that it does not hold is no cell: the manual says that such a file
    -- changes the wallet once the store took the transaction, or may have,
    -- and no source says which of the two a request without an answer is.
    forM_ (filter ((/= BecomesPending) . (.keeps)) sendings) $ \row ->
      it (row.name <> ", stopped while the store holds the transaction without an answer") $
        withChainAskedToTake row.chain $ \home chain asked -> do
          (args, typed) <- row.ready home
          hwInterruptedOnce asked home args typed
          keptIn home chain `shouldReturn` (if row.keeps == StaysPending then [(True, False)] else [], 0)

    -- The store took the transaction: a wallet that kept it as not sent
    -- would free its coins for a second payment
    forM_ sendings $ \row ->
      it (row.name <> ", stopped while it waits for the store to list the transaction") $
        withChainAskedToList row.chain $ \home chain asked -> do
          (args, typed) <- row.ready home
          hwInterruptedOnce asked home args typed
          keptIn home chain `shouldReturn` (fst (maybeTaken row.keeps), 1)

{- Rule 9 -}

-- A transaction of no portfolio has no sync after its sending: no cell.
syncAfterSpec :: Spec
syncAfterSpec =
  describe "A sending that the store lists is a success when the sync after it fails: the command exits with 0, names sync, and the transaction stays pending as sent" $
    forM_ (without SyncAfterFails (ofAPortfolio sendings)) $ \row ->
      it row.name $
        withChainAwayAfterSending row.chain $ \home chain -> do
          run <- uncurry (hw home) =<< row.ready home
          (code, said, kept) <- leftBy home chain run
          (code, Text.takeEnd (Text.length syncFailed) said, kept) `shouldBe` (ExitSuccess, syncFailed, ([(True, True)], 1))
  where
    syncFailed = "The transaction is sent, and the wallet could not sync after it: The store at STORE/btc/ answered with an error hw could not read: HTTP 502. The server behind this address is down or too busy: try again later. Next, sync the wallet to follow the transaction: hw sync"

{- Rule 10 -}

finishedSpec :: Spec
finishedSpec =
  describe "The command that a failure names finishes the sending: broadcast sends a transaction that was not taken, and sync finds one that was" $ do
    -- The store is too busy the first time, and takes the transaction
    -- the second time. The failure names broadcast with the short id for
    -- a pending transaction, and the same broadcast --input for a file.
    -- For a sweep that pays no portfolio, it names sweep again, which
    -- makes a new transaction, as the sweep of
    -- "Haskoin.Wallet.Workflow.SweepCommandSpec" does: no cell.
    forM_ (filter ((/= SweepOfNobody) . (.keeps)) (without SentAgain sendings)) $ \row ->
      it (row.name <> ", sent again once the store takes the transaction") $
        withChainNotPublishingAtFirst (PublishFailed "the store is busy") row.chain $ \home chain -> do
          (args, typed) <- row.ready home
          _ <- hw home args typed
          again <-
            if row.keeps == StaysPending
              then do
                txid <- txidOf =<< onePendingTx home
                hw home ["broadcast", shortOf txid, "--yes"] []
              else hw home args typed
          ((,) (runExit again) <$> keptIn home chain) `shouldReturn` (ExitSuccess, ([], 1))

    -- The store took the transaction and is back: the sync finds it on
    -- the network, and it is no longer pending. The wallet keeps nothing
    -- of a transaction of no portfolio: no cell.
    forM_ (ofAPortfolio sendings) $ \row ->
      it (row.name <> ", found by sync once the store that took the transaction is back") $
        withChainAwayOnceItTook row.chain $ \home chain -> do
          _ <- uncurry (hw home) =<< row.ready home
          sync <- hw home ["sync"] []
          ((,) (runExit sync) <$> keptIn home chain) `shouldReturn` (ExitSuccess, ([], 1))

{- Rule 11 -}

-- The view, the questions and the prompts go to the error output. The
-- answer of a transaction of a portfolio is the transaction, and the
-- answer of another one names its txid.
jsonSpec :: Spec
jsonSpec =
  describe "With --json, the answer or the error is one JSON document on the standard output, and an error has the sentence of the screen" $ do
    forM_ sendings $ \row ->
      it (row.name <> ", sent") $
        withChain row.chain $ \home _ -> do
          (args, typed) <- row.ready home
          run <- hw home (args <> ["--json"]) typed
          (typeOf =<< Json.decodeStrict (encodeUtf8 (runOut run)))
            `shouldBe` Just (Json.String (if row.keeps == StaysPending then "tx" else "senttx"))

    forM_ sendings $ \row ->
      it (row.name <> ", refused by the store") $
        withChainNotPublishing (NotPublished "bad-txns-inputs-missingorspent") row.chain $ \home _ -> do
          (args, typed) <- row.ready home
          run <- hw home (args <> ["--json"]) typed
          written <- asWritten home (runOut run)
          Json.decodeStrict (encodeUtf8 written)
            `shouldBe` Just
              ( Json.object
                  [ "type" Json..= ("error" :: Text),
                    "error" Json..= ("The store at STORE/btc/ refused the transaction: \"bad-txns-inputs-missingorspent\"" <> snd (notTaken row.keeps))
                  ]
              )
  where
    typeOf :: Json.Value -> Maybe Json.Value
    typeOf (Json.Object document) = KeyMap.lookup "type" document
    typeOf _ = Nothing

{- Rule 1 -}

-- | A path that shows a transaction to the user who agrees to it, or
-- that answers with one it prepared
data Showing = Showing
  { name :: String,
    chain :: Chain,
    -- | Bring a home whose gap is 3 to the point where the command runs
    ready :: FilePath -> IO ([String], [Text]),
    -- | What the user has read by the time they agree
    reads :: Run -> Text,
    -- | The warning that must be there
    warning :: Text
  }

-- | A synced home whose configuration has a gap of 3, with the receiving
-- addresses up to bip44\/0\/4 handed out. The address 0 holds the coin of
-- the paid chain. A recovery with that gap looks up to the address 3, so
-- it does not find what a transaction pays to the address 4,
-- 1cWcYiGK7NwjPBJuKRqZxV4aymUnPu1mx.
gapLowered :: FilePath -> IO ()
gapLowered home = do
  synced home
  forM_ [1 .. 4 :: Int] $ \_ -> receiveWith home []
  setConfigKey home "gap" (Toml.Integer 3)

-- | What hw wrote on the error output before it asked what is given, the
-- lines of each paragraph joined: nothing when it did not ask
shownBefore :: Text -> Run -> Text
shownBefore asked run
  | asked `Text.isInfixOf` runErr run = unwrapped (fst (Text.breakOn asked (runErr run)))
  | otherwise = ""

-- | Every path that shows a transaction before an agreement, or as the
-- answer of a command that prepares one. Each pays the address 4 of the
-- portfolio. "Haskoin.Wallet.Workflow.SigningSpec" has the rows of
-- preparetx, of show, of signtx --input and of broadcast --input, with
-- its question and with --yes.
--
-- bumpfee is no row: its replacement pays the addresses of a payment that
-- was sent, and the sync after the sending found them in use.
showings :: [Showing]
showings =
  [ Showing "send, before the mnemonic" paidChain (\home -> (["send", toFour, "--fee-rate", "10"], seedOnce) <$ gapLowered home) (shownBefore "Mnemonic") (inView pastAddressZero),
    Showing "sendall, before the mnemonic" paidChain (\home -> (["sendall", textOf (externalAddr 4), "--fee-rate", "10"], seedOnce) <$ gapLowered home) (shownBefore "Mnemonic") (inView pastAddressZero),
    Showing "sweep, before its question" oldKeyChain (sweepToFour "sweep" [] ["n"]) (shownBefore sweepQuestion) (inView noAddressInUse),
    -- No question comes: the view is what sweep writes before it sends
    Showing "sweep --yes, on the error output" oldKeyChain (sweepToFour "sweep" ["--yes"] []) (unwrapped . runErr) (inView noAddressInUse),
    Showing "preparesweep, in its answer" oldKeyChain (sweepToFour "preparesweep" [] []) runOut (inView noAddressInUse),
    Showing "signtx TXID, before the mnemonic" paidChain (\home -> (\nosig -> (["signtx", nosig], seedOnce)) <$> preparedToFour home) (shownBefore "Mnemonic") (inView pastAddressZero),
    Showing "signsweep TXID, before the private keys" oldKeyChain (\home -> (\nosig -> (["signsweep", nosig], [wikiKeyWif])) <$> sweepPreparedToFour home) (shownBefore "Private keys") (inView noAddressInUse),
    Showing "signsweep --input, before the private keys" oldKeyChain sweepFileToFour (shownBefore "Private keys") (inView noAddressInUse),
    Showing "importtx, in its answer" paidChain importedToFour runOut (inView pastAddressZero),
    Showing "broadcast TXID, before its question" paidChain (\home -> (\nosig -> (["broadcast", nosig], ["n"])) <$> signedToFour home) (shownBefore sendQuestion) (inView pastAddressZero),
    Showing "broadcast TXID --yes, on the error output after Warning:" paidChain (\home -> (\nosig -> (["broadcast", nosig, "--yes"], [])) <$> signedToFour home) (unwrapped . runErr) ("Warning: " <> pastAddressZero)
  ]
  where
    toFour = fixedTo (externalAddr 4) "0.0002"
    -- The line of a view
    inView sentence = "  Warning  : " <> sentence
    -- The coin of the paid chain is at the address 0
    pastAddressZero = "A wallet restored from the mnemonic with a gap of 3 does not find bip44/0/4: it is 4 addresses past bip44/0/0, the last address in use before it."
    -- The chain of the old key pays no address of the portfolio
    noAddressInUse = "A wallet restored from the mnemonic with a gap of 3 does not find bip44/0/4: no address of its chain is in use before it."
    preparedToFour home = gapLowered home >> preparedTo toFour home
    signedToFour home = do
      nosig <- preparedToFour home
      nosig <$ answer home ["signtx", nosig] seedOnce
    importedToFour home = do
      forgotten home =<< preparedToFour home
      return (["importtx", home </> "unsigned.psbt"], [])
    sweepToFour command options typed home = do
      gapLowered home
      keys <- writeKeyFile home
      return ([command, "--key-file", keys, "--sweep-to", textOf (externalAddr 4), "--fee-rate", "10"] <> options, typed)
    sweepPreparedToFour home = gapLowered home >> sweepPreparedTo (externalAddr 4) home
    sweepFileToFour home = do
      _ <- sweepPreparedToFour home
      return (["signsweep", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"], [wikiKeyWif])

warningSpec :: Spec
warningSpec =
  describe "A command shows the transaction, with each warning of its view, before the secret or the question that agrees to it, and broadcast --yes writes each warning on the error output after Warning:" $
    forM_ showings $ \row ->
      it row.name $
        withChain row.chain $ \home _ -> do
          run <- uncurry (hw home) =<< row.ready home
          row.reads run `shouldSatisfy` Text.isInfixOf row.warning

{- Rule 2 -}

-- | A path that shows the transaction of a file
data FileShown = FileShown
  { name :: String,
    chain :: Chain,
    -- | Bring a home to the point where the command runs, with a
    -- transaction that the wallet holds as pending, or does not
    ready :: Bool -> FilePath -> IO ([String], [Text]),
    -- | The view of the transaction
    view :: Run -> Text
  }

-- | Every path that shows the transaction of a file. The wallet prepared
-- each transaction, and holds it as pending, or deleted it after it wrote
-- the file, as a second computer of the wallet never held it.
filesShown :: [FileShown]
filesShown =
  [ FileShown "show FILE" paidChain (fileOf paymentPrepared (\home -> (["show", home </> "unsigned.psbt"], []))) runOut,
    FileShown "signtx --input" paidChain (fileOf paymentPrepared (\home -> (["signtx", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"], seedOnce))) runErr,
    FileShown "signsweep --input" oldKeyChain (fileOf sweepPrepared (\home -> (["signsweep", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"], [wikiKeyWif]))) runErr,
    FileShown "broadcast --input" paidChain (fileOf signedApart (\home -> (["broadcast", "--input", home </> "signed.psbt"], ["n"]))) runErr
  ]
  where
    -- A command on a file of a home that prepared a transaction, and
    -- holds it or not
    fileOf prepared command held home = do
      nosig <- prepared home
      unless held (forgotten home nosig)
      return (command home)

-- A view starts with the time of the transaction, and has a Created
-- field, when the wallet holds it. A file keeps no time.
heldFileSpec :: Spec
heldFileSpec =
  describe "A file of a transaction that the wallet holds is shown with the time the wallet has for it: from a file stands for a transaction that the wallet does not hold" $ do
    forM_ filesShown $ \row ->
      it (row.name <> ", of a transaction that the wallet holds as pending: its time") $
        withChain row.chain $ \home _ -> do
          run <- uncurry (hw home) =<< row.ready True home
          timeOf (row.view run) `shouldBe` (False, True)

    forM_ filesShown $ \row ->
      it (row.name <> ", of a transaction that the wallet does not hold: from a file") $
        withChain row.chain $ \home _ -> do
          run <- uncurry (hw home) =<< row.ready False home
          timeOf (row.view run) `shouldBe` (True, False)
  where
    -- Whether a view starts with "from a file", and whether it has the
    -- field of the time the wallet created the transaction
    timeOf shown = ("from a file" `Text.isPrefixOf` shown, "\n  Created  : " `Text.isInfixOf` shown)

{- Rule 3 -}

-- | A kind of transaction that a command signs, by an id or from a file
data Signed = Signed
  { command :: String,
    chain :: Chain,
    -- | A synced home that holds the transaction unsigned, with its file
    -- unsigned.psbt: its nosigHash
    prepared :: FilePath -> IO String,
    -- | What the user types for the secret
    secret :: [Text],
    -- | The start of the prompt of the secret
    prompt :: Text,
    -- | A transaction of somebody else that spends the coin
    rival :: Tx 'Btc
  }

-- | What stops a signature
data Stopped = AlreadySigned | AlreadySent | InConflict
  deriving (Eq, Show)

-- | The payment that signtx signs, and the sweep into the portfolio that
-- signsweep signs
signedKinds :: [Signed]
signedKinds =
  [ Signed "signtx" paidChain paymentPrepared seedOnce "Mnemonic" (spendingTx [(txHash payment, 0)] [(otherAddr 1, 49000)]),
    Signed "signsweep" oldKeyChain sweepPrepared [wikiKeyWif] "Private keys" (spendingTx [(txHash oldCoin, 0)] [(otherAddr 1, 29000)])
  ]

-- | The cells that "Haskoin.Wallet.Workflow.SigningSpec" has: signtx by
-- an id, and signtx from the unsigned file of a transaction that was sent
-- or is in conflict
signingElsewhere :: String -> Bool -> Stopped -> Bool
signingElsewhere command byFile stopped = command == "signtx" && (not byFile || stopped /= AlreadySigned)

-- The store is away for the sync after a sending, so a transaction sent
-- stays pending. Signed, the command wrote the file signed.psbt: by a
-- file, the refusal of a signed transaction is the one of that file, and
-- the two others are those of the unsigned file. The transaction in
-- conflict is not signed, so its short id is the one of its nosigHash.
refusedToSignSpec :: Spec
refusedToSignSpec =
  describe "A transaction that is signed already, that was sent, or that is in conflict is refused with one sentence by signtx and by signsweep, by its id and from its file, before the secret is asked for" $
    forM_ signedKinds $ \kind ->
      forM_ [False, True] $ \byFile ->
        forM_ stops $ \(stopped, state, refusal) ->
          unless (signingElsewhere kind.command byFile stopped) $
            it (kind.command <> (if byFile then " --input" else " TXID") <> ", of a transaction " <> state) $
              withChainAwayAfterSending kind.chain $ \home chain -> do
                nosig <- kind.prepared home
                bring kind stopped home chain nosig
                let file = home </> (if stopped == AlreadySigned then "signed.psbt" else "unsigned.psbt")
                    args = if byFile then [kind.command, "--input", file, "--output", home </> "again.psbt"] else [kind.command, nosig]
                run <- hw home args kind.secret
                (Text.replace (Text.pack (shortOf nosig)) "SHORT" (unwrapped (runOut run)), kind.prompt `Text.isInfixOf` runErr run)
                  `shouldBe` (refusal, False)
  where
    stops =
      [ (AlreadySigned, "signed already", "Error: The transaction is already signed"),
        (AlreadySent, "sent already", "Error: The transaction was sent already: there is nothing left to sign"),
        (InConflict, "in conflict", "Error: The transaction SHORT is in conflict: a coin it spends was spent by another transaction, or is gone. It can no longer be sent: delete it with deletetx SHORT")
      ]
    sign :: Signed -> FilePath -> String -> IO ()
    sign kind home nosig = void $ answer home [kind.command, nosig, "--output", home </> "signed.psbt"] kind.secret
    bring :: Signed -> Stopped -> FilePath -> IORef Chain -> String -> IO ()
    bring kind AlreadySigned home _ nosig = sign kind home nosig
    bring kind AlreadySent home _ nosig = sign kind home nosig >> void (answer home ["broadcast", nosig, "--yes"] [])
    bring kind InConflict home chain _ = modifyIORef chain (takingTx kind.rival) >> void (answer home ["sync"] [])

{- Rule 4 -}

-- | A question, or a secret, that a command asks for, with an input that
-- ends before the answer
data Asking = Asking
  { name :: String,
    -- | The store of the test, with its chain
    store :: (FilePath -> IORef Chain -> IO ()) -> IO (),
    -- | Bring a home to the point where the command runs: its arguments.
    -- The user types nothing.
    ready :: FilePath -> IO [String],
    -- | The question, or the prompt of the secret: the last words of the
    -- error output
    asked :: Text,
    -- | What the cancellation says after "the input ended before the
    -- answer"
    inScript :: Text,
    -- | What the wallet held as pending and what the store had taken
    -- before the command, which it must leave
    left :: ([(Bool, Bool)], Int)
  }

-- | Every question of a command that signs or sends, and of the two that
-- prepare for them, bumpfee and preparesweep: the table of
-- @docs\/scripts.md@, \"Options answer the questions\", and the secrets.
-- Older specs have the rows of the question of broadcast TXID and of the
-- file that signtx would replace
-- ("Haskoin.Wallet.Workflow.SigningSpec"), of the question of
-- sweep ("Haskoin.Wallet.Workflow.SweepCommandSpec"), of the mnemonic of
-- send and of sendall ("Haskoin.Wallet.Workflow.SendSpec"), of the coins
-- worth less than their fee of preparesweep
-- ("Haskoin.Wallet.Workflow.SweepSpec"), and of the recipient who pays of
-- bumpfee ("Haskoin.Wallet.Workflow.BumpFeeSpec").
--
-- Two rows have no shared fixture, and are left out: the coins worth less
-- than their fee of sweep, and the coins of different tags of bumpfee.
--
-- The payment that bumpfee replaces was sent, and the sync after it
-- retired it: the store has it, and the wallet holds nothing pending.
askings :: [Asking]
askings =
  concat
    [ [Asking (command <> ", at the question of the fee rate") (withChain chain) (ready []) feeRateQuestion (option "--fee-rate") left | (command, chain, ready, left) <- feePayers],
      [Asking (command <> ", at the question of a fee rate above 100 satoshis a byte") (withChain chain) (ready ["--fee-rate", "101"]) highFeeQuestion (option "--yes") left | (command, chain, ready, left) <- feePayers],
      -- The best block was mined nine hours before the test: the wallet
      -- counts as behind the chain after eight. The payment that bumpfee
      -- replaces was prepared with --yes, which answers the same question.
      [Asking (command <> ", at the question of a wallet behind the chain") (withChainMinedAgo [] (9 * 3600) chain) (ready ["--fee-rate", "10"]) behindQuestion (option "--yes") left | (command, chain, ready, left) <- take 2 feePayers],
      [ Asking "bumpfee, at the question of a wallet behind the chain" (withChainMinedAgo [] (9 * 3600) paidChain) sentBehind behindQuestion (option "--yes") ([], 1),
        -- The last sync of portfolio1, which pays, reached a block that
        -- the chain may have replaced
        Asking "send, at the question of a portfolio that may be behind the chain" (withChain paidToPortfolio1Chain) (\home -> ["send", toOther, "--fee-rate", "10"] <$ portfolio1StaleActive home) behindQuestion (option "--yes") nothing,
        Asking "sendall, at the question of a portfolio that may be behind the chain" (withChain paidToPortfolio1Chain) (\home -> ["sendall", textOf (otherAddr 0), "--fee-rate", "10"] <$ portfolio1StaleActive home) behindQuestion (option "--yes") nothing,
        Asking "bumpfee, at the question of a portfolio that may be behind the chain" (withChain paidToPortfolio1Chain) sentStale behindQuestion (option "--yes") ([], 1),
        -- The two coins are at addresses of different tags, and the
        -- payment spends both
        Asking "send, at the question of coins of different tags" (withChain (confirmedChain twoAddressesTx)) (\home -> ["send", toOther, "--coin", coinArg twoAddressesTx 0, "--coin", coinArg twoAddressesTx 1, "--fee-rate", "10"] <$ syncedTagged ["kyc"] ["p2p"] home) mixingQuestion (option "--yes") nothing,
        Asking "sendall, at the question of coins of different tags" (withChain (confirmedChain twoAddressesTx)) (\home -> ["sendall", textOf (otherAddr 0), "--fee-rate", "10"] <$ syncedTagged ["kyc"] ["p2p"] home) mixingQuestion (option "--yes") nothing,
        Asking "sendall, at the question of the coins worth less than their fee" (withChain (confirmedChain dustCoinsTx)) (\home -> ["sendall", textOf (otherAddr 0), "--fee-rate", "10"] <$ synced home) dustQuestion (option "--spend-dust or --leave-dust") nothing,
        Asking "broadcast --input, at its question" (withChain paidChain) notHeld sendQuestion (option "--yes") nothing,
        -- No option gives a secret
        Asking "signtx TXID, at the mnemonic" (withChain paidChain) (\home -> (\nosig -> ["signtx", nosig]) <$> paymentPrepared home) mnemonicPrompt "" unsigned,
        Asking "signtx --input, at the mnemonic" (withChain paidChain) (\home -> ["signtx", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"] <$ paymentPrepared home) mnemonicPrompt "" unsigned,
        Asking "sweep, at the private keys" (withChain oldKeyChain) (\home -> ["sweep", "--sweep-to", textOf (externalAddr 0), "--fee-rate", "10"] <$ synced home) keysPrompt "" nothing,
        Asking "signsweep TXID, at the private keys" (withChain oldKeyChain) (\home -> (\nosig -> ["signsweep", nosig]) <$> sweepPrepared home) keysPrompt "" unsigned,
        Asking "signsweep --input, at the private keys" (withChain oldKeyChain) (\home -> ["signsweep", "--input", home </> "unsigned.psbt", "--output", home </> "signed.psbt"] <$ sweepPrepared home) keysPrompt "" unsigned
      ]
    ]
  where
    option given = ". In a script, " <> given <> " answers this question."
    feeRateQuestion = "Which fee rate? Type low, median, high or a whole number of satoshis per virtual byte [median] "
    behindQuestion = "Prepare the transaction anyway, with a lock time of 0? [y/N] "
    mnemonicPrompt = "Mnemonic, or a share of a backup: "
    keysPrompt = "Private keys (WIF, minikey or hex, separated by spaces): "
    nothing = ([], 0)
    unsigned = ([(False, False)], 0)
    sentBehind home = do
      synced home
      nosig <- nosigOf =<< txOf =<< answer home ["preparetx", toOther, "--fee-rate", "10", "--yes"] []
      _ <- answer home ["signtx", nosig] seedOnce
      stuck <- txidOf =<< txOf =<< answer home ["broadcast", nosig, "--yes"] []
      return ["bumpfee", stuck, "--fee-rate", "20"]
    sentStale home = do
      syncedTwoPortfolios home
      switchTo home 0 1
      stuck <- txidOf =<< paidWith WithSend home [toOther, "--fee-rate", "10"] []
      portfolio1Stale home
      return ["bumpfee", stuck, "--fee-rate", "20"]
    feePayers =
      [ ("send", paidChain, \options home -> (["send", toOther] <> options) <$ synced home, nothing),
        ("sendall", paidChain, \options home -> (["sendall", textOf (otherAddr 0)] <> options) <$ synced home, nothing),
        ("sweep", oldKeyChain, sweeping "sweep", nothing),
        ("preparesweep", oldKeyChain, sweeping "preparesweep", nothing),
        ("bumpfee", paidChain, \options home -> (\stuck -> ["bumpfee", stuck] <> options) <$> sentPayment home, ([], 1))
      ]
    sweeping command options home = do
      synced home
      keys <- writeKeyFile home
      return ([command, "--key-file", keys, "--sweep-to", textOf (externalAddr 0)] <> options)
    notHeld home = do
      forgotten home =<< signedApart home
      return ["broadcast", "--input", home </> "signed.psbt"]

inputEndedSpec :: Spec
inputEndedSpec =
  describe "An input that ends before an answer cancels the command: it exits with 1, names the option that answers the question in a script, and changes nothing" $
    forM_ askings $ \row ->
      it row.name $
        row.store $ \home chain -> do
          args <- row.ready home
          run <- hw home args []
          left <- leftBy home chain run
          (Text.takeEnd (Text.length row.asked) (unwrapped (runErr run)), left)
            `shouldBe` (row.asked, (ExitFailure 1, "Error: Cancelled: the input ended before the answer" <> row.inScript, row.left))

{- Rule 12 -}

-- The older specs send with --yes, which asks nothing on any path. These
-- are the two rows they lack: broadcast with its question. The coin is
-- the one of 50000 that the payment spends, at the first receiving
-- address, locked once the payment is signed. A tag locks the coin of a
-- pending payment: lockcoin refuses a coin that a pending transaction
-- holds, so it locks the coin of the file that the wallet does not hold.
lockedCoinSpec :: Spec
lockedCoinSpec =
  describe "A transaction that spends a locked coin is refused by broadcast before its question, by its id and from its file" $
    forM_ rows $ \(name, ready, refusal, left) ->
      it name $
        withChain paidChain $ \home chain -> do
          args <- ready home
          run <- hw home args ["y"]
          ended <- leftBy home chain run
          ("Send this transaction to the network?" `Text.isInfixOf` runErr run, ended)
            `shouldBe` (False, (ExitFailure 1, "Error: The transaction spends the coin a16ab47f:0, which " <> refusal, left))
  where
    rows :: [(String, FilePath -> IO [String], Text, ([(Bool, Bool)], Int))]
    rows =
      [ ( "broadcast TXID, of a payment whose coin a tag locks",
          \home -> do
            nosig <- paymentSigned home
            _ <- answer home ["tag", textOf (externalAddr 0), "savings"] []
            _ <- answer home ["tag", "savings", "--lock-coins"] []
            return ["broadcast", nosig],
          "the tag savings locks. A payment made with --spend-from-tag savings spends it, and hw tag savings --unlock-coins unlocks it",
          ([(True, False)], 0)
        ),
        ( "broadcast --input, of a payment that the wallet does not hold, whose coin lockcoin locks",
          \home -> do
            forgotten home =<< signedApart home
            _ <- answer home ["lockcoin", "a16ab47f:0"] []
            return ["broadcast", "--input", home </> "signed.psbt"],
          "is locked by you: unlockcoin a16ab47f:0 unlocks it",
          ([], 0)
        )
      ]

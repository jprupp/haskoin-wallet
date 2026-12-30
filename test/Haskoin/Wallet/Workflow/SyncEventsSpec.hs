{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | sync --json --events, as a program sees it that runs hw as a child
-- process, with a pipe on each stream and no terminal: the events on
-- stderr, the replies it writes on stdin, the one answer on stdout and
-- the code hw exits with.
--
-- An event is compared as the whole line hw wrote, and an answer as its
-- whole text. The counts of the addresses found are left out where a
-- test compares every event of a run: hw writes ten of them a second at
-- most, so how many it writes depends on the speed of the run.
module Haskoin.Wallet.Workflow.SyncEventsSpec (spec) where

import Control.Monad (void)
import Data.IORef (readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Haskoin.Wallet.Database.TxInfo (TxType (..))
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Posix.Signals (sigTERM)
import Test.Hspec
import Text.RawString.QQ (r)

spec :: Spec
spec = do
  progressSpec
  questionSpec
  faultySpec
  unreadableSpec
  stopSpec
  earlierPoolSpec
  optionSpec

progressSpec :: Spec
progressSpec =
  describe "The progress of sync --json --events" $ do
    -- The store keeps its answer about the balances, the first question
    -- of a pool: hw has started on the pool, and has not ended
    it "is on stderr while hw still runs: the three first steps are there when hw waits for the store" $
      withChainAskedForBalances paidChain $ \home _ asked answerNow -> do
        setShownNetworks home ["btc"]
        newTestPortfolio home
        seen <- hwPiped home ["sync", "--json", "--events"] $ \run -> do
          asked
          steps <- errorLinesTo run ("\"step\":\"lookingforaddresses\"" `Text.isInfixOf`)
          (,) steps <$> stillRuns run
        answerNow
        seen
          `shouldBe` ( [ "{\"event\":\"progress\",\"operation\":\"sync\",\"network\":\"btc\",\"step\":\"checkinghealth\"}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"checkingstore\"}",
                         "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"lookingforaddresses\",\"found\":0}"
                       ],
                       True
                     )

    -- The portfolio has one address on btc, which the chain paid once:
    -- each count of btc goes from 0 to 1. It has none on bch, where the
    -- sync stops after the look for addresses.
    it "names the health check of each network, then each step of each pool, with a count from 0 to its total" $
      withChain paidChain $ \home _ -> do
        setShownNetworks home ["btc", "bch"]
        newTestPortfolio home
        void (answer home ["receive"] [])
        run <- syncByEvents home [] []
        filter (not . ("\"step\":\"lookingforaddresses\"" `Text.isInfixOf`)) (eventsErr run)
          `shouldBe` [ "{\"event\":\"progress\",\"operation\":\"sync\",\"network\":\"btc\",\"step\":\"checkinghealth\"}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"network\":\"bch\",\"step\":\"checkinghealth\"}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"checkingstore\"}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"readingbalances\",\"done\":0,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"readingbalances\",\"done\":1,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"listingtransactions\",\"done\":0,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"listingtransactions\",\"done\":1,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"fetchingtransactions\",\"done\":0,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"fetchingtransactions\",\"done\":1,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"readingcoins\",\"done\":0,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"readingcoins\",\"done\":1,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"fetchingrawtransactions\",\"done\":0,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"fetchingrawtransactions\",\"done\":1,\"total\":1}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"bch\",\"step\":\"checkingstore\"}"
                     ]

    -- hw warns of a directory ~/.hw that other users may open, in two
    -- paragraphs on stderr for a person: here they are one event
    it "gives a warning of hw as a notice, before the first step" $
      withChain paidChain $ \home _ -> do
        setShownNetworks home ["btc"]
        newTestPortfolio home
        setFileMode (home </> ".hw") 0o755
        run <- syncByEvents home [] []
        take 2 (eventsErr run)
          `shouldBe` [ "{\"event\":\"notice\",\"text\":\"Other users of this computer can open the directory /home/example/.hw (mode 755), where hw keeps every address and balance of your portfolios. Make it yours alone with this command:\\n  chmod 700 /home/example/.hw\"}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"network\":\"btc\",\"step\":\"checkinghealth\"}"
                     ]

    -- A program may give hw a terminal for its errors, where a sync
    -- without --events draws its status line. The portfolio has no
    -- address on bch, so the sync has three steps.
    it "is alone on a stderr that is a terminal: no status line, and no code that erases one" $
      withChain paidChain $ \home _ -> do
        setShownNetworks home ["bch"]
        setDefaultNetwork home (Just "bch")
        newTestPortfolio home
        run <- hwOnTerminal [] home ["sync", "--json", "--events"] []
        filter (not . ("\"step\":\"lookingforaddresses\"" `Text.isInfixOf`)) (Text.splitOn "\r\n" (runErr run))
          `shouldBe` [ "{\"event\":\"progress\",\"operation\":\"sync\",\"network\":\"bch\",\"step\":\"checkinghealth\"}",
                       "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"bch\",\"step\":\"checkingstore\"}",
                       ""
                     ]

questionSpec :: Spec
questionSpec =
  describe "The question of a scan at its limit, with sync --json --events" $ do
    it "is one line on stderr, with the sentences of the terminal, the answers it takes, and the chain it is about" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] []
        eventsNamed "question" (eventsErr run) `shouldBe` [firstQuestion]

    it "is asked again a thousand addresses further after a yes, under the next id" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"yes\"}"]
        eventsNamed "question" (eventsErr run) `shouldBe` [firstQuestion, secondQuestion]

    -- The store reports no address past the 2000 that the two questions
    -- were about: the sync ends, and its answer counts them as found
    it "lets the sync complete after a yes to each of two questions: hw exits with 0, and the answer counts 2000 addresses found" $
      withScanQuestion $ \home tellTruth -> do
        run <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"yes\"}", tellTruth >> return "{\"id\":2,\"answer\":\"yes\"}"]
        (eventsExit run, "\"discovered\": 2000," `Text.isInfixOf` eventsOut run) `shouldBe` (ExitSuccess, True)

    it "takes a reply with no new line at its end, when stdin ends after it: the sync goes on to the second question" $
      withScanQuestion $ \home _ -> do
        writeFile (home </> "reply") "{\"id\":1,\"answer\":\"yes\"}"
        run <- hwReadingFrom (home </> "reply") home ["sync", "--json", "--events"]
        eventsNamed "question" (Text.lines (runErr run)) `shouldBe` [firstQuestion, secondQuestion]

    it "ends the sync after a no, with the reason declined, and hw exits with 1" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"no\"}"]
        (eventsExit run, eventsOut run) `shouldBe` (ExitFailure 1, declinedText)

    it "keeps none of the thousand addresses after a no" $
      withScanQuestion $ \home _ -> do
        _ <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"no\"}"]
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right []

    it "ends the sync when stdin ends at the question, with the reason cancelled, and hw exits with 1" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] []
        (eventsExit run, eventsOut run) `shouldBe` (ExitFailure 1, cancelledText)

faultySpec :: Spec
faultySpec =
  describe "A reply that is not one, with sync --json --events" $ do
    it "is an error without a reason when it names a question that hw did not ask yet" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "{\"id\":2,\"answer\":\"yes\"}"]
        (eventsExit run, eventsOut run) `shouldBe` (ExitFailure 1, otherQuestionText)

    it "is an error without a reason when it names the question before, which has its answer" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"yes\"}", return "{\"id\":1,\"answer\":\"yes\"}"]
        (eventsExit run, eventsOut run) `shouldBe` (ExitFailure 1, questionBeforeText)

    it "is an error without a reason when it says yes and then no: no address is kept" $
      withScanQuestion $ \home tellTruth -> do
        run <- syncByEvents home [] [tellTruth >> return "{\"id\":1,\"answer\":\"yes\",\"answer\":\"no\"}"]
        (eventsExit run, eventsOut run) `shouldBe` (ExitFailure 1, answerTwiceText)
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right []

    it "is an error without a reason when it says no and then yes: no address is kept" $
      withScanQuestion $ \home tellTruth -> do
        run <- syncByEvents home [] [tellTruth >> return "{\"id\":1,\"answer\":\"no\",\"answer\":\"yes\"}"]
        (eventsExit run, eventsOut run) `shouldBe` (ExitFailure 1, answerTwiceText)
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right []

    it "is an error without a reason when it is not JSON" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "yes"]
        (eventsExit run, eventsOut run)
          `shouldBe` (ExitFailure 1, notJsonText)

    it "is an error without a reason when its answer is not one the question takes" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"maybe\"}"]
        (eventsExit run, eventsOut run)
          `shouldBe` (ExitFailure 1, otherAnswerText)

    -- The default of the question is for a person who presses Enter
    it "is an error without a reason when its answer is empty: no default answers for a program" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"\"}"]
        (eventsExit run, eventsOut run)
          `shouldBe` (ExitFailure 1, emptyAnswerText)

    it "is an error without a reason when it is an empty line" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return ""]
        (eventsExit run, eventsOut run) `shouldBe` (ExitFailure 1, notJsonText)

    it "gets no second attempt: hw asks nothing more" $
      withScanQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "yes", return "{\"id\":1,\"answer\":\"yes\"}"]
        eventsNamed "question" (eventsErr run) `shouldBe` [firstQuestion]

    it "keeps none of the thousand addresses" $
      withScanQuestion $ \home _ -> do
        _ <- syncByEvents home [] [return "yes"]
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right []

-- A program that hands hw a directory for its stdin: no reply can be read
-- there, and no end of the input is found either. What follows the
-- sentence of hw is the error of the system, in words that hw does not
-- choose, so the test leaves them out.
unreadableSpec :: Spec
unreadableSpec =
  describe "A stdin that is a directory, at the question of sync --json --events" $ do
    it "is an error without a reason, and hw exits with 1" $
      withScanQuestion $ \home _ -> do
        run <- hwReadingFrom home home ["sync", "--json", "--events"]
        (runExit run, "\"error\": \"The reply could not be read on stdin. " `Text.isInfixOf` runOut run, "\"reason\"" `Text.isInfixOf` runOut run)
          `shouldBe` (ExitFailure 1, True, False)

    it "writes nothing on stderr after the question" $
      withScanQuestion $ \home _ -> do
        run <- hwReadingFrom home home ["sync", "--json", "--events"]
        dropWhile (/= firstQuestion) (Text.lines (runErr run)) `shouldBe` [firstQuestion]

-- A program stops a sync with SIGTERM. The library of the tests gives a
-- process that a signal ended as the signal, negated: -15. A shell gives
-- 128 + 15 = 143.
stopSpec :: Spec
stopSpec =
  describe "SIGTERM to sync --json --events" $ do
    it "ends hw by the signal, with nothing on stdout, while hw waits for a reply" $
      withScanQuestion $ \home _ ->
        hwPipedSignalledOnce sigTERM atQuestion home ["sync", "--json", "--events"] `shouldReturn` (ExitFailure (-15), "")

    it "keeps none of the thousand addresses found before the question" $
      withScanQuestion $ \home _ -> do
        _ <- hwPipedSignalledOnce sigTERM atQuestion home ["sync", "--json", "--events"]
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right []

    -- The server takes the question of the health check and never answers
    it "ends hw by the signal, with nothing on stdout, while hw waits for the store" $
      withServerHolding $ \home asked -> do
        newTestPortfolio home
        hwPipedSignalledOnce sigTERM (const asked) home ["sync", "--json", "--events"] `shouldReturn` (ExitFailure (-15), "")

    it "leaves the wallet as it was, with its one address, when it comes while hw waits for the store" $
      withServerHolding $ \home asked -> do
        newTestPortfolio home
        void (answer home ["receive"] [])
        _ <- hwPipedSignalledOnce sigTERM (const asked) home ["sync", "--json", "--events"]
        (addressesOf <$> hwJson home ["addresses"] []) `shouldReturn` Right [("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "")]
  where
    atQuestion run = void (errorLinesTo run ((/= []) . eventsNamed "question" . (: [])))

-- The home has the payment of 'forgottenPayment' on btc, which the
-- network forgot: a sync sends it again. Its store then reports every
-- address of bch used, so the sync asks its question in the pool of bch,
-- after the pool of btc. A sync is one change of the database: a no
-- keeps nothing of the pool of btc either. A sync that is kept takes the
-- payment out of the history and holds it as pending again.
earlierPoolSpec :: Spec
earlierPoolSpec =
  describe "A no to the question about bch, after the pool of btc sent a payment again" $ do
    it "tells the sending as a step of the pool of btc, before the question" $
      withForgottenPaymentAndQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"no\"}"]
        eventsErr run `shouldContain` ["{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"sendingagain\"}"]

    it "ends the sync with the reason declined, and names bch" $
      withForgottenPaymentAndQuestion $ \home _ -> do
        run <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"no\"}"]
        (eventsExit run, eventsOut run) `shouldBe` (ExitFailure 1, declinedOnBchText)

    -- 20000 and 226 bytes × 10 = 2260 of fee leave the portfolio: 22260.
    -- The payment received is 3 blocks deep: 800000 under 800002.
    it "leaves the history as it was, with the payment unconfirmed" $
      withForgottenPaymentAndQuestion $ \home _ -> do
        _ <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"no\"}"]
        (txsOf <$> hwJson home ["txs"] []) `shouldReturn` Right [(TxOutgoing, -22260, Just 0), (TxIncoming, 50000, Just 3)]

    it "leaves no pending transaction, as before" $
      withForgottenPaymentAndQuestion $ \home _ -> do
        _ <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"no\"}"]
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- What was handed to the network cannot be taken back
    it "does not undo the sending: the store has the payment again" $
      withForgottenPaymentAndQuestion $ \home chain -> do
        _ <- syncByEvents home [] [return "{\"id\":1,\"answer\":\"no\"}"]
        (length . inMempool <$> readIORef chain) `shouldReturn` 1

optionSpec :: Spec
optionSpec =
  describe "The option --events" $ do
    it "is refused without --json, and hw exits with 1" $
      withChain paidChain $ \home _ -> do
        run <- hw home ["sync", "--events"] []
        (runExit run, printed "Error: --events goes only with --json" run) `shouldBe` (ExitFailure 1, True)

    it "is what Tab completes --e to after sync" $
      withHome $
        \home -> bashCompletion home ["sync", "--e"] `shouldReturn` ["--events"]

    it "is needed for an event: sync --json alone writes nothing on stderr" $
      withChain paidChain $ \home _ -> do
        newTestPortfolio home
        (runErr <$> hw home ["sync", "--json"] []) `shouldReturn` ""

firstQuestion :: Text
firstQuestion = "{\"event\":\"question\",\"id\":1,\"kind\":\"scanlimit\",\"context\":[\"The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond.\",\"A store that lies can report this without end.\",\"If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept.\"],\"question\":\"Keep looking?\",\"answers\":[\"yes\",\"no\"],\"default\":\"no\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"type\":\"bip44\",\"derivation\":\"/44'/0'/0'\",\"internal\":false,\"discovered\":1000}"

secondQuestion :: Text
secondQuestion = "{\"event\":\"question\",\"id\":2,\"kind\":\"scanlimit\",\"context\":[\"The store reports used addresses as far as 2000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond.\",\"A store that lies can report this without end.\",\"If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept.\"],\"question\":\"Keep looking?\",\"answers\":[\"yes\",\"no\"],\"default\":\"no\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"type\":\"bip44\",\"derivation\":\"/44'/0'/0'\",\"internal\":false,\"discovered\":2000}"

declinedText :: Text
declinedText =
  [r|{
  "error": "The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time.",
  "reason": "declined",
  "type": "error"
}
|]

declinedOnBchText :: Text
declinedOnBchText =
  [r|{
  "error": "The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on bch, and more beyond. The scan stopped there, and nothing of what was found was kept. If the report is right for this wallet, answer yes the next time.",
  "reason": "declined",
  "type": "error"
}
|]

cancelledText :: Text
cancelledText =
  [r|{
  "error": "Cancelled: the input ended before the answer. No option answers this question: it needs a person, to see what the store reports.",
  "reason": "cancelled",
  "type": "error"
}
|]

otherQuestionText :: Text
otherQuestionText =
  [r|{
  "error": "The reply is to question 2, and the question asked is question 1",
  "type": "error"
}
|]

questionBeforeText :: Text
questionBeforeText =
  [r|{
  "error": "The reply is to question 1, and the question asked is question 2",
  "type": "error"
}
|]

notJsonText :: Text
notJsonText =
  [r|{
  "error": "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\"",
  "type": "error"
}
|]

answerTwiceText :: Text
answerTwiceText =
  [r|{
  "error": "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\", and this one has the key \"answer\" more than once",
  "type": "error"
}
|]

otherAnswerText :: Text
otherAnswerText =
  [r|{
  "error": "The reply to question 1 gives the answer \"maybe\", and the question takes one of: yes, no",
  "type": "error"
}
|]

emptyAnswerText :: Text
emptyAnswerText =
  [r|{
  "error": "The reply to question 1 gives the answer \"\", and the question takes one of: yes, no",
  "type": "error"
}
|]

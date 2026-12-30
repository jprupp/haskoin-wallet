{-# LANGUAGE OverloadedStrings #-}

-- | The events of sync --events as lines, the reading of a reply to a
-- question, and how often the count of a step is written. The events of
-- a whole sync, through the pipes of a process, are in the workflow of
-- the events.
module Haskoin.Wallet.Cli.EventsSpec (spec) where

import Data.Bifunctor (first)
import Data.Bytewise.Json ((.=))
import Data.Text (Text)
import Haskoin.Wallet.Cli.Events
import Haskoin.Wallet.Failure (FailureKind (..), failureKind, failureText)
import Test.Hspec hiding (context)

-- | A count of the transactions listed on btc for portfolio0 of wallet0:
-- how many are done, of 400
listed :: Int -> Progress
listed done =
  Progress
    { operation = "sync",
      scope = ["wallet" .= (0 :: Int), "portfolio" .= (0 :: Int), "network" .= ("btc" :: Text)],
      step = "listingtransactions",
      figures = ["done" .= done, "total" .= (400 :: Int)],
      closing = done == 400
    }

-- | A question with two answers, about no chain
keepLooking :: Question
keepLooking =
  Question
    { kind = "scanlimit",
      context = ["The store reports many addresses.", "A store can lie."],
      question = "Keep looking?",
      answers = ["yes", "no"],
      defaultAnswer = "no",
      about = ["discovered" .= (1000 :: Int)]
    }

spec :: Spec
spec = do
  describe "The line of an event" $ do
    it "names a progress event first, then the command, the pool, the step and its count" $
      eventLine (ProgressEvent (listed 120))
        `shouldBe` "{\"event\":\"progress\",\"operation\":\"sync\",\"wallet\":0,\"portfolio\":0,\"network\":\"btc\",\"step\":\"listingtransactions\",\"done\":120,\"total\":400}\n"

    it "gives a notice as its text" $
      eventLine (NoticeEvent "A backup of the database was made.")
        `shouldBe` "{\"event\":\"notice\",\"text\":\"A backup of the database was made.\"}\n"

    it "gives a question with its id, its kind, what to read first, the answers it takes and its default, then what it is about" $
      eventLine (QuestionEvent 3 keepLooking)
        `shouldBe` "{\"event\":\"question\",\"id\":3,\"kind\":\"scanlimit\",\"context\":[\"The store reports many addresses.\",\"A store can lie.\"],\"question\":\"Keep looking?\",\"answers\":[\"yes\",\"no\"],\"default\":\"no\",\"discovered\":1000}\n"

  describe "The reply to a question" $ do
    it "gives its answer when it names the question and one of its answers" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"yes\"}") `shouldBe` Right "yes"

    -- A program may write its keys in any order, and keys of its own
    it "is read with its keys in another order, and with a key hw does not know" $
      first failureText (replyAnswer 1 keepLooking "{\"answer\":\"no\",\"sent\":\"12:00\",\"id\":1}") `shouldBe` Right "no"

    -- A program on a system whose lines end with a carriage return and a
    -- line feed: hw reads the line up to the line feed
    it "is read with a carriage return at its end" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"yes\"}\r") `shouldBe` Right "yes"

    it "is refused when it names another question" $
      first failureText (replyAnswer 2 keepLooking "{\"id\":1,\"answer\":\"yes\"}")
        `shouldBe` Left "The reply is to question 1, and the question asked is question 2"

    it "is refused when it is not JSON" $
      first failureText (replyAnswer 1 keepLooking "yes")
        `shouldBe` Left "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\""

    it "is refused when its id is a text, and not a number" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":\"1\",\"answer\":\"yes\"}")
        `shouldBe` Left "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\""

    it "is refused when it has no answer" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1}")
        `shouldBe` Left "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\""

    -- A reply that says yes and no must never count as a yes
    it "is refused when it gives its answer twice, whichever comes first" $ do
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"yes\",\"answer\":\"no\"}")
        `shouldBe` Left "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\", and this one has the key \"answer\" more than once"
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"no\",\"answer\":\"yes\"}")
        `shouldBe` Left "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\", and this one has the key \"answer\" more than once"

    it "is refused when it gives the same answer twice" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"yes\",\"answer\":\"yes\"}")
        `shouldBe` Left "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\", and this one has the key \"answer\" more than once"

    it "is refused when it gives its id twice" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"id\":2,\"answer\":\"yes\"}")
        `shouldBe` Left "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\", and this one has the key \"id\" more than once"

    -- In JSON, \u0061 is the letter a
    it "is refused when it gives its answer twice, once with an escape in the key" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"yes\",\"\\u0061nswer\":\"no\"}")
        `shouldBe` Left "The reply to question 1 could not be read: a reply is one line of JSON with the keys \"id\" and \"answer\", and this one has the key \"answer\" more than once"

    it "is read when it gives twice a key that hw does not know" $
      first failureText (replyAnswer 1 keepLooking "{\"sent\":\"12:00\",\"id\":1,\"answer\":\"yes\",\"sent\":\"12:01\"}") `shouldBe` Right "yes"

    -- The reply gives its own id and answer once each, at the top
    it "is read when the value of a key that hw does not know has an id and an answer of its own" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"yes\",\"last\":{\"id\":0,\"answer\":\"no\"}}") `shouldBe` Right "yes"

    it "is refused when its answer is not one of the question's" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"maybe\"}")
        `shouldBe` Left "The reply to question 1 gives the answer \"maybe\", and the question takes one of: yes, no"

    -- A program must not have to guess the letters hw takes
    it "is refused when its answer is in other letters than the question gives: Yes is not yes" $
      first failureText (replyAnswer 1 keepLooking "{\"id\":1,\"answer\":\"Yes\"}")
        `shouldBe` Left "The reply to question 1 gives the answer \"Yes\", and the question takes one of: yes, no"

    -- The reason of a failure is for what the user did: a reply that is
    -- not one is a fault of the program
    it "has no reason when it is refused" $
      first failureKind (replyAnswer 1 keepLooking "yes") `shouldBe` Left NoReason

  -- Ten counts a second at most: a count is written when 100
  -- milliseconds have passed since the last line written. The times are
  -- in milliseconds.
  describe "How often the count of a step is written" $ do
    it "writes the first count of a step" $
      fst (paced 5000 (listed 0) startPace) `shouldBe` True

    it "leaves out a count that comes 99 milliseconds after the last one written" $
      fst (paced 5099 (listed 10) (snd (paced 5000 (listed 0) startPace))) `shouldBe` False

    it "writes a count that comes 100 milliseconds after the last one written" $
      fst (paced 5100 (listed 10) (snd (paced 5000 (listed 0) startPace))) `shouldBe` True

    -- Written at 5000, left out at 5060: 5120 is 120 milliseconds after
    -- the last one written, and 60 after the one left out
    it "counts the time from the last count written, and not from one left out" $
      fst (paced 5120 (listed 20) (snd (paced 5060 (listed 10) (snd (paced 5000 (listed 0) startPace))))) `shouldBe` True

    it "writes the last count of a step at once: 400 of 400" $
      fst (paced 5010 (listed 400) (snd (paced 5000 (listed 390) startPace))) `shouldBe` True

    -- A sync can fetch transactions twice in a row, with nothing between
    it "writes the first count of a step that starts again right after its last count" $
      fst (paced 5000 (listed 0) (snd (paced 5000 (listed 400) startPace))) `shouldBe` True

    it "writes the first count of the next step at once" $
      fst (paced 5010 ((listed 0) {step = "fetchingtransactions"}) (snd (paced 5000 (listed 390) startPace))) `shouldBe` True

    it "writes the same step of another pool at once" $
      fst (paced 5010 ((listed 0) {scope = ["wallet" .= (0 :: Int), "portfolio" .= (0 :: Int), "network" .= ("bch" :: Text)]}) (snd (paced 5000 (listed 390) startPace)))
        `shouldBe` True

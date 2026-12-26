{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The command line of hw as the user meets it: the help, the version,
-- a command line hw cannot parse, among them the commands and options
-- that portfolios and the active portfolio replaced, the completion the
-- shell asks for, how a command that fails says so and leaves nothing
-- behind, and a directory ~/.hw that links to another disk.
module Haskoin.Wallet.Workflow.CommandLineSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_, replicateM, replicateM_)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (modifyIORef)
import Data.List (sort)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Haskoin
import Haskoin.Wallet.Database (databaseInUse, runDBWith)
import Haskoin.Wallet.Database.Migration (StoredVersion (..), storedVersion)
import Haskoin.Wallet.Database.Migration.TestUtils (version4Database)
import Haskoin.Wallet.HwTestUtils
import Haskoin.Wallet.Keys (MnemonicPass (..))
import Haskoin.Wallet.TestUtils
import Haskoin.Wallet.Workflow.TestUtils
import System.Directory (createDirectory, createDirectoryLink, createFileLink, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removeDirectoryRecursive, renameDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Posix.Signals (sigHUP, sigTERM)
import Test.Hspec
import UnliftIO.Async (async, wait)

spec :: Spec
spec = do
  commandLineSpec
  typedAheadSpec

-- A terminal keeps what is typed before a program reads it. What hw does
-- not read waits there for the shell, which shows it, runs it as a
-- command and keeps it in its history: so would go the last line of a
-- secret pasted with a line too many.
typedAheadSpec :: Spec
typedAheadSpec = do
  describe "What is typed ahead on the terminal while hw runs" $ do
    -- The mnemonic, the passphrase and one more line, pasted at once
    it "is not left for the shell by a command that asked for a secret" $
      withHome $ \home -> do
        newTestPortfolio home
        (run, left) <- hwThenShell home ["checkmnemonic"] [("Mnemonic", encodeUtf8 (Text.unlines (seedOnce <> ["one line too many"])))]
        runExit run `shouldBe` ExitSuccess
        left `shouldBe` ""

    it "is not left for the shell by a command that asked for a secret and failed" $
      withHome $ \home -> do
        newTestPortfolio home
        (run, left) <- hwThenShell home ["checkmnemonic"] [("Mnemonic", "not a mnemonic\nnot one either\nnor this\none line too many\n")]
        runExit run `shouldBe` ExitFailure 1
        left `shouldBe` ""

    -- The mnemonic, the passphrase, then the private keys of the numbers
    -- 1 to 400, which hold nothing: 21200 bytes more, in pieces of 4095
    -- bytes, 2 ms apart. The terminal marks its pastes, so hw knows where
    -- this one ends, however long it takes to come.
    it "is not shown, and not left for the shell, when it is a long paste after a mnemonic" $
      withHome $ \home -> do
        newTestPortfolio home
        let keys = numberedKeyWifs 400
        (run, left) <- hwThenShellTyping home ["checkmnemonic"] [("Mnemonic", MarkedPaste 4095 2000 (encodeUtf8 (Text.unlines (seedOnce <> keys))))]
        runExit run `shouldBe` ExitSuccess
        left `shouldBe` ""
        runErr run `shouldNotSatisfy` (`showsPartOf` keys)

    -- hw checkmnemonic 2> errors: the prompts go to the file, and the
    -- secret is still typed on the terminal, which hw asks to mark its
    -- pastes. The terminal pastes once it is asked: the mnemonic, the
    -- passphrase, then the private keys of the numbers 1 to 400, as above.
    it "is not left for the shell when the errors of hw go to a file, which gets nothing meant for the terminal" $
      withHome $ \home -> do
        newTestPortfolio home
        let errors = home </> "errors"
        (run, left) <-
          hwThenShellErrorsIn errors home ["checkmnemonic"] [("\ESC[?2004h", MarkedPaste 4095 2000 (encodeUtf8 (Text.unlines (seedOnce <> numberedKeyWifs 400))))]
        runExit run `shouldBe` ExitSuccess
        left `shouldBe` ""
        readFile errors `shouldReturn` "Mnemonic, or a share of a backup: \nPassphrase, or nothing if the seed has none: \n"

    -- The terminal puts its two marks around what is pasted. The words
    -- are pasted, and the Enter key is pressed after them.
    it "is read without the marks of the terminal when it is a pasted secret" $
      withHome $ \home -> do
        newTestPortfolio home
        run <-
          hwAtKeyboardTyping
            home
            ["checkmnemonic"]
            [ ("Mnemonic", MarkedPaste 4095 0 "snow senior nerve virus fabric now fringe clip marble interest analyst can"),
              ("", Keys "\n"),
              ("Passphrase", MarkedPaste 4095 0 "correct horse battery staple"),
              ("", Keys "\n")
            ]
        run `shouldSatisfy` printed "The mnemonic and passphrase matched portfolio0 of wallet0"

    -- A terminal that starts a paste and never says that it ended: hw
    -- waits two seconds for the end, and ends
    it "does not keep hw waiting when the terminal never marks the end of a paste" $
      withHome $ \home -> do
        newTestPortfolio home
        (run, left) <- hwThenShell home ["checkmnemonic"] [("Mnemonic", "\ESC[200~" <> encodeUtf8 (Text.unlines seedOnce))]
        runExit run `shouldBe` ExitSuccess
        left `shouldBe` ""

    -- A shell turns the marks on again for its own line. A program that
    -- reads the terminal after hw, and knows nothing of them, must not
    -- get them.
    it "leaves the terminal with the marks of a paste off, as hw found it" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hwAtKeyboard [] home ["checkmnemonic"] [("Mnemonic", encodeUtf8 (Text.unlines seedOnce))]
        runExit run `shouldBe` ExitSuccess
        -- The last word of hw on the marks: an h turns them on, an l off
        Text.take 1 (snd (Text.breakOnEnd "\ESC[?2004" (runErr run))) `shouldBe` "l"

    -- A terminal named dumb shows every byte it gets, a request it does
    -- not know too
    it "is read with no request for the marks of a paste on a terminal named dumb" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hwAtKeyboard [("TERM", "dumb")] home ["checkmnemonic"] [("Mnemonic", encodeUtf8 (Text.unlines seedOnce))]
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldNotSatisfy` Text.isInfixOf "\ESC[?2004"

    -- A user types the next command while hw works
    it "is left for the shell by a command that asked for no secret" $
      withHome $ \home -> do
        newTestPortfolio home
        (run, left) <- hwThenShell home ["portfolios"] [("", "hw addresses\n")]
        runExit run `shouldBe` ExitSuccess
        left `shouldBe` "hw addresses"

  describe "A secret typed on the terminal" $ do
    -- The words of the test mnemonic and of its passphrase, typed at
    -- their two questions
    it "is not shown: neither the mnemonic nor its passphrase" $
      withHome $ \home -> do
        newTestPortfolio home
        run <-
          hwAtKeyboard
            []
            home
            ["signmsg", "bip44/0/0", "hello"]
            [ ("Mnemonic, or a share of a backup:", "snow senior nerve virus fabric now fringe clip marble interest analyst can\n"),
              ("Passphrase, or nothing if the seed has none:", "correct horse battery staple\n")
            ]
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldNotSatisfy` Text.isInfixOf "snow"
        runErr run `shouldNotSatisfy` Text.isInfixOf "correct"

  -- hw hides what is typed at the question of the mnemonic. A signal that
  -- ends it there must put the echo back, as Ctrl-C does, and hw then
  -- ends by that signal. The second value is the echo at the question,
  -- and the third the echo once hw has ended.
  describe "A signal that ends hw at the question of the mnemonic" $ do
    -- SIGTERM is 15: a shell shows 143
    it "finds the echo of the terminal off, and puts it back, when hw is killed" $
      withHome $ \home -> do
        newTestPortfolio home
        hwSignalledAt sigTERM home ["signmsg", "bip44/0/0", "hello"] "Mnemonic, or a share of a backup:"
          `shouldReturn` (ExitFailure (-15), False, True)

    -- A terminal that closes sends SIGHUP, 1
    it "finds the echo of the terminal off, and puts it back, when its terminal hangs up" $
      withHome $ \home -> do
        newTestPortfolio home
        hwSignalledAt sigHUP home ["signmsg", "bip44/0/0", "hello"] "Mnemonic, or a share of a backup:"
          `shouldReturn` (ExitFailure (-1), False, True)

    -- The terminal started a paste and never marks its end, so hw waits
    -- two seconds for it as it ends. A second kill in that wait once
    -- ended hw there, with the terminal as the wait had it: without echo,
    -- and giving bytes in place of lines. The values after the exit are
    -- the echo and the lines of the terminal once hw has ended.
    it "puts the terminal back before hw ends, when hw is killed a second time while it waits for the end of a paste" $
      withHome $ \home -> do
        newTestPortfolio home
        hwSignalledTwiceInPaste sigTERM home ["signmsg", "bip44/0/0", "hello"] "Mnemonic, or a share of a backup:"
          `shouldReturn` (ExitFailure (-15), True, True)

  -- Ctrl-Z stops hw, and the shell then reads the terminal: it must show
  -- what is typed there, without the marks of a paste. A shell turns the
  -- marks off for its own line, so hw asks for them again when it
  -- continues. Each pair is the echo of the terminal, then whether it
  -- marks its pastes.
  describe "hw stopped at the question of the mnemonic, then continued" $
    it "leaves the terminal with its echo and no marks while it is stopped, and hides the input and asks for the marks again once it continues" $
      withHome $ \home -> do
        newTestPortfolio home
        hwStoppedAt home ["signmsg", "bip44/0/0", "hello"] "Mnemonic, or a share of a backup:"
          `shouldReturn` ((True, False), (False, True))

  -- A user stops a long hw sync with Ctrl-Z and types bg to get the shell
  -- back while it runs. The system stops a program in the background that
  -- sets the modes of its terminal: hw set them after every stop, so bg
  -- stopped it again at once, for good. The pair is whether hw was stopped
  -- by Ctrl-Z, then whether it is stopped again a second after bg.
  describe "hw stopped while it waits for the store, then continued in the background" $
    it "is stopped by Ctrl-Z, and keeps running once bg continues it" $
      withServerHolding $ \home asked ->
        hwStoppedThenInBackground home ["fees"] asked
          `shouldReturn` (True, False)

commandLineSpec :: Spec
commandLineSpec = do
  describe "The help" $ do
    it "of a command is shown with --help, its summary first, and hw exits with success" $
      withHome $ \home -> do
        run <- hw home ["signtx", "--help"] []
        runExit run `shouldBe` ExitSuccess
        runOut run `shouldSatisfy` Text.isPrefixOf "Sign a pending transaction or a transaction file\n"
        runOut run `shouldSatisfy` Text.isInfixOf "Usage: hw signtx"
        runOut run `shouldSatisfy` Text.isInfixOf "-i, --input FILENAME"

    it "of a command that asks for a mnemonic says to run it on an offline computer" $
      withHome $ \home -> do
        run <- hw home ["signtx", "--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "This command asks for a mnemonic or private keys.\nRun it on an offline computer if you can.\n"

    it "of a command lists its options under their subheadings" $
      withHome $ \home -> do
        run <- hw home ["preparetx", "--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "\n\n  Change\n      --change-back "

    -- --help is the last of them, and Fee the first subheading of preparetx
    it "of a command lists the options without a subheading first" $
      withHome $ \home -> do
        run <- hw home ["preparetx", "--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "Show this help text\n\n  Fee\n  -f, --fee-rate RATE "

    -- The text of preparetx names them in this order. It names send, tag,
    -- coins and balances in backticks, since each is an everyday word too.
    -- balances and untag come last, in what it says of the tags of the
    -- change. The ten names are longer than a line of 80 columns, so the
    -- last two go to a second line, under the first name.
    it "of a command ends with the commands its text names" $
      withHome $ \home -> do
        run <- hw home ["preparetx", "--help"] []
        runOut run `shouldSatisfy` Text.isSuffixOf "See also: signtx, broadcast, send, pendingtxs, deletetx, tag, bumpfee, coins,\n          balances, untag\n"

    -- exporttx and importtx are the two ends of one file, and their helps
    -- share the text of both: each starts with its own command.
    it "of importtx starts its text with what importtx does, and that of exporttx with exporttx" $
      withHome $ \home -> do
        importHelp <- hw home ["importtx", "--help"] []
        exportHelp <- hw home ["exporttx", "--help"] []
        runOut importHelp `shouldSatisfy` Text.isInfixOf "Show this help text\n\nimporttx adds the transaction of a file"
        runOut exportHelp `shouldSatisfy` Text.isInfixOf "Show this help text\n\nexporttx writes a pending transaction"

    -- btctest is the testnet3 of Bitcoin, which haskoin-core deprecates.
    -- The testnet3 of Bitcoin Cash, bchtest3, is not deprecated. The words
    -- are compared, as the help breaks the sentence.
    it "of setconfig says, where it lists the networks to show, which ones are deprecated" $
      withHome $ \home -> do
        run <- hw home ["setconfig", "--help"] []
        Text.unwords (Text.words (runOut run))
          `shouldSatisfy` Text.isInfixOf "btctest, btctest4, btcreg, bchtest3, bchtest4, bchreg. btctest is deprecated."

    it "of the program lists the commands by group with --help" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        runExit run `shouldBe` ExitSuccess
        runOut run `shouldSatisfy` Text.isInfixOf "Usage: hw COMMAND"
        runOut run `shouldSatisfy` Text.isInfixOf "Payments\n  fees "

    -- The logo is the bits of the name: h is 0x68, 0110 1000, and w is
    -- 0x77, 0111 0111. In a pipe it has no colours, so a set bit is a
    -- block and a clear bit a low line.
    it "of the program starts with the logo: a blank line, the bits of h and of w, the name, and a blank line" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        take 4 (Text.lines (runOut run)) `shouldBe` ["", "▁ ▄ ▄ ▁ ▄ ▁ ▁ ▁", "▁ ▄ ▄ ▄ ▁ ▄ ▄ ▄  hw", ""]

    it "of the program says what hw is right after the logo" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        take 1 (drop 4 (Text.lines (runOut run))) `shouldBe` ["hw is a BIP44 and BIP84 wallet for Bitcoin and Bitcoin Cash. It stores public"]

    it "of the program has the same logo when nothing is typed" $
      withHome $ \home -> do
        run <- hw home [] []
        take 4 (Text.lines (runOut run)) `shouldBe` ["", "▁ ▄ ▄ ▁ ▄ ▁ ▁ ▁", "▁ ▄ ▄ ▄ ▁ ▄ ▄ ▄  hw", ""]

    it "of a command has no logo" $
      withHome $ \home -> do
        run <- hw home ["signtx", "--help"] []
        runOut run `shouldSatisfy` (not . Text.any (`elem` ['▄', '▁']))

    -- In a pipe, the help has no colours to show them
    it "marks the commands that ask for a mnemonic or private keys with ! when plain" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "The commands marked ! ask for a mnemonic or private keys."
        runOut run `shouldSatisfy` Text.isInfixOf "! Make a mnemonic and its wallet, or add a portfolio"
        runOut run `shouldSatisfy` (not . Text.isInfixOf "! Send a signed transaction")

    -- recover, send, sendall and sweep cannot run on an offline computer:
    -- the secret is typed on an online one
    it "marks the commands that ask for a mnemonic or private keys and need the server with !! when plain" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "The commands marked !! ask for them too, and\nneed the server, so they run on an online computer."
        runOut run `shouldSatisfy` Text.isInfixOf "  recover                   !! Find the portfolios of a mnemonic that were paid\n"
        runOut run `shouldSatisfy` Text.isInfixOf "  send                      !! Prepare, sign and send a payment in one command\n"
        runOut run `shouldSatisfy` Text.isInfixOf "  sendall                   !! Prepare, sign and send all the coins in one\n"
        runOut run `shouldSatisfy` Text.isInfixOf "  sweep                     !! Prepare, sign and send a sweep in one command\n"

    -- signtx needs no server, so it keeps the single mark
    it "does not mark with !! a command that can run on an offline computer" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "  signtx                    ! Sign a pending transaction or a transaction file\n"

    -- preparesweep asks for private keys only with --key-file, and bumpfee
    -- signs nothing. A mark would sit before the summary.
    it "does not mark a command that asks for no secret unless an option says so" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "  preparesweep              Prepare a transaction that moves coins"
        runOut run `shouldSatisfy` Text.isInfixOf "  bumpfee                   Replace a stuck payment"

    it "of the program says why preparesweep is not marked, and where it reads the keys" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "preparesweep is not marked, since it asks for private keys only with --key-file.\nIt needs the server, so it then reads them on an online computer."

    it "of a command that asks for a secret and needs the server says that it runs on an online computer" $
      withHome $ \home -> do
        run <- hw home ["send", "--help"] []
        runOut run `shouldSatisfy` Text.isPrefixOf "Prepare, sign and send a payment in one command\nThis command asks for a mnemonic or private keys, and it needs the server.\nSo it runs on an online computer. Read below how to keep the secret offline.\n"

    it "of recover does not say to run it on an offline computer" $
      withHome $ \home -> do
        run <- hw home ["recover", "--help"] []
        runOut run `shouldSatisfy` (not . Text.isInfixOf "Run it on an offline computer")

    it "of recover warns that the mnemonic is typed on an online computer" $
      withHome $ \home -> do
        run <- hw home ["recover", "--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "recover needs the mnemonic and the server at the same time, so it runs on an\nonline computer"

    it "of recover says how to keep the mnemonic offline" $
      withHome $ \home -> do
        run <- hw home ["recover", "--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "To keep the mnemonic offline, create the\nportfolios on the offline computer with newportfolio --existing instead."

    it "of preparesweep warns that --key-file reads the keys on an online computer" $
      withHome $ \home -> do
        run <- hw home ["preparesweep", "--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "preparesweep needs the server, so it runs on an online computer"
        runOut run `shouldSatisfy` Text.isInfixOf "With --key-file, the private keys are read on that computer too"

    it "of preparesweep says how to keep the keys offline" $
      withHome $ \home -> do
        run <- hw home ["preparesweep", "--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "Name the coins\nwith --sweep-from, --address-file or --coin instead."

    it "of the --key-file of preparesweep says to leave it out if one can" $
      withHome $ \home -> do
        run <- hw home ["preparesweep", "--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "on an online computer, so leave it out if you can."

    -- signsweep can run on an offline computer, so the warning is not its
    it "of the --key-file of signsweep says nothing of an online computer" $
      withHome $ \home -> do
        run <- hw home ["signsweep", "--help"] []
        runOut run `shouldSatisfy` (not . Text.isInfixOf "online computer")

    it "has no colour codes when written to a pipe" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        runOut run `shouldSatisfy` (not . Text.isInfixOf "\ESC")

    -- Magenta is colour 35 of the terminal, and yellow is colour 33.
    -- --no-pager prints the help itself.
    it "on a terminal names in magenta a command that asks for a mnemonic and needs no server" $
      withHome $ \home -> do
        run <- hwOnScreen [] home ["--help", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "The commands in \ESC[0;35mmagenta\ESC[0m ask for a mnemonic or private keys."
        runOut run `shouldSatisfy` Text.isInfixOf "  \ESC[0;35msigntx\ESC[0m "

    it "on a terminal names in yellow the commands that ask for a mnemonic or private keys and need the server" $
      withHome $ \home -> do
        run <- hwOnScreen [] home ["--help", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "The commands in \ESC[0;33myellow\ESC[0m ask for them too"
        runOut run `shouldSatisfy` Text.isInfixOf "  \ESC[0;33mrecover\ESC[0m "
        runOut run `shouldSatisfy` Text.isInfixOf "  \ESC[0;33msend\ESC[0m "
        runOut run `shouldSatisfy` Text.isInfixOf "  \ESC[0;33msendall\ESC[0m "
        runOut run `shouldSatisfy` Text.isInfixOf "  \ESC[0;33msweep\ESC[0m "

    -- The colour says it, so the summary follows the name
    it "on a terminal has no mark before the summary of a command in colour" $
      withHome $ \home -> do
        run <- hwOnScreen [] home ["--help", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "\ESC[0;33msend\ESC[0m                      Prepare, sign and send a payment"
        runOut run `shouldSatisfy` Text.isInfixOf "\ESC[0;35msigntx\ESC[0m                    Sign a pending transaction"
        runOut run `shouldSatisfy` (not . Text.isInfixOf "!")

    it "on a terminal says in yellow, in the help of send, that it runs on an online computer" $
      withHome $ \home -> do
        run <- hwOnScreen [] home ["send", "--help", "--no-pager"]
        runOut run `shouldSatisfy` Text.isInfixOf "\ESC[0;33mThis command asks for a mnemonic or private keys, and it needs the server.\r\nSo it runs on an online computer. Read below how to keep the secret offline.\ESC[0m"

    -- The help of every option starts at column 28
    it "of the program lists --version under --help" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        runOut run `shouldSatisfy` Text.isInfixOf "  -h, --help                Show this help text\n      --version             Show the version of hw\n"

    -- --unit and --json go before or after the command, and --help too
    it "of a command is shown with --help after its options" $
      withHome $ \home -> do
        run <- hw home ["--unit", "sat", "sync", "--json", "--help"] []
        runExit run `shouldBe` ExitSuccess
        runOut run `shouldSatisfy` Text.isInfixOf "Usage: hw sync"

    -- Before, hw txs -vh listed the transactions and showed no help
    it "of a command is shown with -h among flags typed as one word, and hw exits with success" $
      withHome $ \home -> do
        run <- hw home ["txs", "-vh"] []
        (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
        runOut run `shouldSatisfy` Text.isPrefixOf "List the transactions of a portfolio\n\nUsage: hw txs "

    it "of a command is shown when it is typed alone and needs arguments, as a failure" $
      withHome $ \home -> do
        run <- hw home ["preparetx"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Prepare a payment, without signing it\n"
        runErr run `shouldSatisfy` Text.isInfixOf "Options:"

    it "of a command is shown when it is typed alone after an option of every command, as a failure" $
      withHome $ \home -> do
        run <- hw home ["--json", "preparetx"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Prepare a payment, without signing it\n"

    -- The help alone would hide what is wrong
    it "of a command typed alone is not shown when an option before the command has a wrong value: hw says what is wrong" $
      withHome $ \home -> do
        run <- hw home ["--unit", "eur", "txs"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: option --unit: eur is not a unit hw knows: btc, bch, bit or sat\n"

    -- The word is refused as without --help
    it "is not shown for a word that names no command: the word is refused, and hw exits with 1" $
      withHome $ \home -> do
        run <- hw home ["nosuch", "--help"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "Error: \"nosuch\" is not a command of hw\n"

    -- Typing hw alone asks what hw does: it is no mistake, and the help
    -- is the answer, where hw | less finds it
    it "of the program is shown when nothing is typed, as an answer, and hw exits with success" $
      withHome $ \home -> do
        run <- hw home [] []
        (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
        runOut run `shouldSatisfy` Text.isInfixOf "Usage: hw COMMAND"
        runOut run `shouldSatisfy` Text.isInfixOf "Payments\n  fees "

    -- label runs with --help as the label, and finds no address in an
    -- empty wallet
    it "is not shown for a --help after --, which is an argument" $
      withHome $ \home -> do
        run <- hw home ["label", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--", "--help"] []
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printed "The wallet has not generated the address 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj on this computer"

    -- The groups of the manual, in its order
    it "of the program lists the commands in their groups, wallets and portfolios first" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        filter (`elem` helpGroups) (Text.lines (runOut run)) `shouldBe` helpGroups

    it "of the program lists the commands of wallets and portfolios in their group, in the order of the manual" $
      withHome $ \home -> do
        run <- hw home ["--help"] []
        let commands = ["newportfolio", "recover", "checkmnemonic", "mnemonicsheet", "exportwallet", "importwallet", "portfolios", "switch", "setconfig", "showconfig", "deleteportfolio", "deletewallet", "sync"]
            group = takeWhile (/= "Addresses") (drop 1 (dropWhile (/= "Wallets and portfolios") (Text.lines (runOut run))))
        [word | line <- group, Just word <- [listToMaybe (Text.words line)], word `elem` commands] `shouldBe` commands

  describe "The version" $ do
    it "of hw and of its database format is shown with --version, and hw exits with success" $
      withHome $ \home -> do
        run <- hw home ["--version"] []
        runExit run `shouldBe` ExitSuccess
        runOut run `shouldBe` "Software version: 0.10.0\nDatabase version: 5\n"

    it "is shown without touching the database" $
      withHome $ \home -> do
        _ <- hw home ["--version"] []
        doesFileExist (home </> ".hw" </> "portfolios.sqlite") `shouldReturn` False

    it "is not an option of a command, which refuses it" $
      withHome $ \home -> do
        run <- hw home ["sync", "--version"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "Error: --version goes alone, without a command: hw --version\n"

    -- txs needs no argument: the help of txs would hide the reason
    it "is refused before a command as after it" $
      withHome $ \home -> do
        run <- hw home ["--version", "txs"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "Error: --version goes alone, without a command: hw --version\n"

    -- The user corrects the first wrong word first
    it "leaves the refusal to the first option that is wrong, when it follows that option after a command" $
      withHome $ \home -> do
        run <- hw home ["txs", "--bogus", "--version"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "Error: --bogus is not an option of hw txs\n"

  -- A script that passed the words of a stranger had the runtime of GHC
  -- read +RTS -l -olFILE as its options, and write its event log over FILE
  describe "The options of the runtime of GHC" $ do
    it "are not read on the command line: +RTS -l -olFILE leaves FILE as it was" $
      withHome $ \home -> do
        let victim = home </> "victim.txt"
        BS.writeFile victim "a file of the user\n"
        _ <- hw home ["verifymsg", "+RTS", "-l", "-ol" <> victim] []
        -- Its size (the 19 bytes written above) and its start, and not
        -- the whole file: an event log there is too large for a failure
        -- to show
        ((,) <$> BS.length <*> BS.take 19) <$> BS.readFile victim
          `shouldReturn` (19, "a file of the user\n")

    it "are not read from the variable GHCRTS: -l -olFILE there writes no FILE" $
      withHome $ \home -> do
        let eventLog = home </> "runtime.eventlog"
        _ <- hwWithEnv [("GHCRTS", "-l -ol" <> eventLog)] home ["--version"] []
        doesFileExist eventLog `shouldReturn` False

  -- A shell closes a stream with <&-, >&- or 2>&-. The runtime of GHC then
  -- took its number for a file of its own, and hw never ended.
  describe "A standard stream that the program starting hw closed" $ do
    it "is no output: the command ends with success, and nothing goes to the error output" $
      withHome $ \home -> do
        run <- hwWithClosed ClosedOutput home ["portfolios"]
        runExit run `shouldBe` ExitSuccess
        runErr run `shouldBe` ""

    it "is an input that ended: a question ends the command, as with an empty input" $
      withHome $ \home -> do
        run <- hwWithClosed ClosedInput home ["newportfolio", "--existing"]
        runExit run `shouldBe` ExitFailure 1
        runOut run `shouldBe` "Error: Cancelled: the input ended before the answer\n"

    it "is no error output: a warning goes nowhere, and the command still gives its answer" $
      withHome $ \home -> do
        -- Every command warns while others may open ~/.hw
        setFileMode (home </> ".hw") 0o755
        run <- hwWithClosed ClosedErrorOutput home ["portfolios"]
        runExit run `shouldBe` ExitSuccess
        runOut run `shouldBe` "There are no portfolios to display\n"

  describe "A command line hw cannot parse" $ do
    it "names --verbose and --tabular in txs as two options that cannot go together, since the two are a choice" $
      withHome $ \home -> do
        run <- hw home ["txs", "--verbose", "--tabular"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: --verbose and --tabular cannot go together\n\nUsage: hw txs "

    it "names --tabular and --csv in txs as two options that cannot go together, since the screen and the file are a choice" $
      withHome $ \home -> do
        run <- hw home ["txs", "--tabular", "--csv", home </> "txs.csv"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: --tabular and --csv cannot go together\n"

    it "says that an option was given twice, and does not call it invalid" $
      withHome $ \home -> do
        run <- hw home ["txs", "--max", "1", "--max", "2"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: --max was given twice\n"

    -- balances is typed alone, and its help would hide the reason
    it "says that an option of every command was given twice before a command typed alone" $
      withHome $ \home -> do
        run <- hw home ["--unit", "sat", "--unit", "bit", "balances"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: --unit was given twice\n\nUsage: hw balances "

    -- The option read -1 as its value: -- would not make it a number of rows
    it "does not say so of a value that starts with a dash and that its option refuses" $
      withHome $ \home -> do
        run <- hw home ["addresses", "--max", "-1"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isPrefixOf "Error: option --max: -1 is not a number of rows: give a whole number, 1 or more  Usage:"
        runErr run `shouldNotSatisfy` Text.isInfixOf "put -- before it"

    -- A message to sign is free text: no option of hw has a space
    it "says how to give an argument that starts with a dash, when no option can be the word" $
      withHome $ \home -> do
        run <- hw home ["signmsg", textOf (externalAddr 0), "-1 btc to Bob"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "Error: \"-1 btc to Bob\" starts with a dash, so it is read as an option. To give an argument that starts with a dash, put -- before it, and the options before --"

    -- A mistyped option is no argument to put after --
    it "says nothing of -- for a word that an option could be" $
      withHome $ \home -> do
        run <- hw home ["txs", "--verbos"] []
        runErr run `shouldNotSatisfy` Text.isInfixOf "put -- before it"

    it "names the unknown command, and suggests the closest one" $
      withHome $ \home -> do
        run <- hw home ["preparetxx"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: \"preparetxx\" is not a command of hw\n\nDid you mean this?\n    preparetx\n\nUsage: hw COMMAND "

    -- Before, -u, -j and -h were offered among the commands, and tag,
    -- which shares one letter with tx
    it "suggests commands alone for a mistyped command, and no option" $
      withHome $ \home -> do
        run <- hw home ["tx"] []
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: \"tx\" is not a command of hw\n\nDid you mean this?\n    txs\n\nUsage: "

    -- Before, newcontact alone was offered: the opposite command
    it "suggests first the command that the word shortens: deletecontact for delcontact, before newcontact" $
      withHome $ \home -> do
        run <- hw home ["delcontact", "LANDLORD"] []
        runErr run `shouldSatisfy` Text.isInfixOf "\n\nDid you mean one of these?\n    deletecontact\n    newcontact\n\nUsage: "

    it "suggests the nearest command first: sync before send for sinc" $
      withHome $ \home -> do
        run <- hw home ["sinc"] []
        runErr run `shouldSatisfy` Text.isInfixOf "\n\nDid you mean one of these?\n    sync\n    send\n\nUsage: "

    it "suggests every command that starts with the word: the three that sign for sign" $
      withHome $ \home -> do
        run <- hw home ["sign"] []
        runErr run `shouldSatisfy` Text.isInfixOf "\n\nDid you mean one of these?\n    signtx\n    signmsg\n    signsweep\n\nUsage: "

    it "suggests --help for help typed as a command" $
      withHome $ \home -> do
        run <- hw home ["help"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: \"help\" is not a command of hw\n\nDid you mean this?\n    --help\n\nUsage: "

    it "suggests a command for its name typed in capitals" $
      withHome $ \home -> do
        run <- hw home ["TXS"] []
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: \"TXS\" is not a command of hw\n\nDid you mean this?\n    txs\n\nUsage: "

    it "suggests no command for a word that is close to none" $
      withHome $ \home -> do
        run <- hw home ["frobnicate"] []
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: \"frobnicate\" is not a command of hw\n\nUsage: "

    it "suggests the option of the command that a mistyped option is closest to" $
      withHome $ \home ->
        forM_ [(["sync", "--ful"], "--ful", "sync", "--full"), (["portfolios", "--tabluar"], "--tabluar", "portfolios", "--tabular"), (["recover", "--portfoliogap", "3"], "--portfoliogap", "recover", "--portfolio-gap")] $
          \(typed, option, command, meant) -> do
            run <- hw home typed []
            runExit run `shouldBe` ExitFailure 1
            runErr run `shouldSatisfy` Text.isPrefixOf ("Error: " <> option <> " is not an option of hw " <> command <> "\n\nDid you mean this?\n    " <> meant <> "\n\nUsage: hw " <> command <> " ")

    -- --full is an option of sync
    it "suggests no option of another command" $
      withHome $ \home -> do
        run <- hw home ["txs", "--ful"] []
        runErr run `shouldSatisfy` Text.isPrefixOf "Error: --ful is not an option of hw txs\n\nUsage: "

    it "says what is wrong with the value of an option, then the usage of the command" $
      withHome $ \home -> do
        run <- hw home ["newportfolio", "--shares", "20"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "Error: option --shares: 20 is not a number from 1 to 16"
        runErr run `shouldSatisfy` Text.isInfixOf "Usage: hw newportfolio"

    it "ends with the help to read" $
      withHome $ \home -> do
        run <- hw home ["newportfolio", "--shares", "20"] []
        runErr run `shouldSatisfy` Text.isSuffixOf "Type hw newportfolio --help for the help of newportfolio.\n"

    it "refuses a word of 9 digits for a hash, which is neither a short id nor a whole hash" $
      withHome $ \home -> do
        run <- hw home ["deletetx", "a1075db5c"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The hash a1075db5c is not valid: give its 64 digits, or its short id, its first 8 digits, as the listings show it"

    -- preparesweep fetches the coin from the server, which looks up whole
    -- txids only
    it "refuses a coin to sweep given by its short id" $
      withHome $ \home -> do
        run <- hw home ["preparesweep", "--sweep-to", textOf (otherAddr 0), "--coin", "a1075db5:0"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "The coin a1075db5:0 needs its txid in full: the wallet does not hold a coin it sweeps, and the server looks up a whole txid only"

    it "says what a command misses" $
      withHome $ \home -> do
        run <- hw home ["exporttx", Text.unpack (txHashToHex (fakeTxHash 1))] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "Missing: FILENAME"
        runErr run `shouldSatisfy` Text.isInfixOf "Usage: hw exporttx HASH FILENAME"

    it "says what a command misses, even when an option of every command follows" $
      withHome $ \home -> do
        run <- hw home ["label", "--json"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "Missing: ADDRESS|TXID|PATH|portfolio|wallet"

    -- The commands work in the active portfolio, which switch changes
    it "refuses --wallet and --portfolio for the commands that work in the active portfolio" $
      withHome $ \home ->
        refusesOptions home ["--wallet", "--portfolio"] ["receive", "addresses", "balances", "coins", "txs", "pendingtxs", "send", "sendall", "preparetx", "preparesendall", "checkmnemonic", "setconfig"]

    it "refuses --wallet and --portfolio for the commands that cover every portfolio" $
      withHome $ \home ->
        refusesOptions home ["--wallet", "--portfolio"] ["portfolios", "sync", "exportsheet", "exportjournal"]

    it "refuses --wallet and --portfolio for the commands that find their portfolio by themselves" $
      withHome $ \home ->
        refusesOptions home ["--wallet", "--portfolio"] ["importtx", "signtx", "bumpfee", "sweep", "preparesweep", "signsweep", "label", "lockcoin", "unlockcoin", "signmsg"]

    -- Its argument names a portfolio of the wallet of the active
    -- portfolio
    it "refuses --wallet and --portfolio for deleteportfolio" $
      withHome $ \home ->
        refusesOptions home ["--wallet", "--portfolio"] ["deleteportfolio"]

    -- deletewallet deletes a whole wallet, which its argument names
    it "refuses --wallet and --portfolio for deletewallet" $
      withHome $ \home ->
        refusesOptions home ["--wallet", "--portfolio"] ["deletewallet"]

    it "refuses --new-change, which --change-back ADDRESS replaces" $
      withHome $ \home -> do
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--new-change"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "Error: --new-change is not an option of hw preparetx\n"

    -- recover searches every network
    it "refuses --network for recover, and --account-gap, which --portfolio-gap replaces" $
      withHome $ \home ->
        forM_ [("--network", "btc"), ("--account-gap", "2")] $ \(option, value) -> do
          run <- hw home ["recover", option, value] []
          runExit run `shouldBe` ExitFailure 1
          runErr run `shouldSatisfy` Text.isInfixOf ("Error: " <> Text.pack option <> " is not an option of hw recover\n")

  describe "The completion the shell asks for" $ do
    it "offers an option of every command after the command" $
      withHome $ \home -> do
        run <- hw home (tabAfter ["txs", "-nbtc", "--js"]) []
        runOut run `shouldBe` "--json\n"

    -- showconfig has a --unit switch, and every command a --unit UNIT
    it "offers --unit once after showconfig" $
      withHome $ \home -> do
        run <- hw home (tabAfter ["showconfig", "--un"]) []
        runOut run `shouldBe` "--unit\n"

    it "offers --help after the command" $
      withHome $ \home -> do
        run <- hw home (tabAfter ["txs", "--he"]) []
        runOut run `shouldBe` "--help\n"

    it "offers --version right after hw" $
      withHome $ \home -> do
        run <- hw home (tabAfter ["--v"]) []
        runOut run `shouldBe` "--version\n"

    -- txs has --verbose
    it "does not offer --version after a command, which refuses it" $
      withHome $ \home -> do
        run <- hw home (tabAfter ["txs", "--v"]) []
        runOut run `shouldBe` "--verbose\n"

    it "offers the indexes of the portfolios of the wallet of the active portfolio after the --portfolio of switch" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        run <- hw home (tabAfter ["switch", "--portfolio", ""]) []
        runOut run `shouldBe` "0\n1\n"

    -- wallet1 has its portfolio0 alone, wallet0 portfolio0 and portfolio1
    it "offers the indexes of the portfolios of the wallet of the active portfolio after a switch to another wallet" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        switchTo home 1 0
        run <- hw home (tabAfter ["switch", "--portfolio", ""]) []
        runOut run `shouldBe` "0\n"

    it "offers the indexes of the portfolios after the --portfolio of exportwallet too" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        run <- hw home (tabAfter ["exportwallet", "--portfolio", ""]) []
        runOut run `shouldBe` "0\n1\n"

    -- The home has portfolio0 and portfolio1. An empty word would be
    -- offered the options of the command too, as for any argument.
    it "offers the index of the portfolio that starts with the digit typed after deleteportfolio, for its argument" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        run <- hw home (tabAfter ["deleteportfolio", "1"]) []
        runOut run `shouldBe` "1\n"

    -- The wallet is one of the file, named by its fingerprint, which the
    -- database may not have
    it "offers no value after the --wallet of importwallet and of show, which names a wallet of a file" $
      withHome $ \home -> do
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        forM_ ["importwallet", "show"] $ \command -> do
          run <- hw home (tabAfter [command, "--wallet", ""]) []
          (command, runOut run) `shouldBe` (command, "")

    -- The portfolio is one of the file, which the database may not have
    it "offers no index after the --portfolio of importwallet and of show, which names a portfolio of a file" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        forM_ ["importwallet", "show"] $ \command -> do
          run <- hw home (tabAfter [command, "--portfolio", ""]) []
          (command, runOut run) `shouldBe` (command, "")

    it "offers the indexes of the wallets after the --wallet of switch" $
      withHome $ \home -> do
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        run <- hw home (tabAfter ["switch", "--wallet", ""]) []
        runOut run `shouldBe` "0\n1\n"

    -- The home has wallet0 and wallet1. An empty word would be offered
    -- the options of the command too, as for any argument.
    it "offers the index of the wallet that starts with the digit typed after deletewallet, for its argument" $
      withHome $ \home -> do
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        run <- hw home (tabAfter ["deletewallet", "1"]) []
        runOut run `shouldBe` "1\n"

    it "offers the indexes of the wallets after the --wallet of exportwallet" $
      withHome $ \home -> do
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        run <- hw home (tabAfter ["exportwallet", "--wallet", ""]) []
        runOut run `shouldBe` "0\n1\n"

    -- wallet1 has its portfolio0 alone, wallet0 portfolio0 and portfolio1
    it "offers after the --portfolio of exportwallet the portfolios of the wallet its --wallet names" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        run <- hw home (tabAfter ["exportwallet", "--wallet", "1", "--portfolio", ""]) []
        runOut run `shouldBe` "0\n"

    -- wallet1 has its portfolio0 alone, wallet0 portfolio0 and portfolio1
    it "offers the indexes of the portfolios of the wallet --wallet names before --portfolio" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        run <- hw home (tabAfter ["switch", "--wallet", "1", "--portfolio", ""]) []
        runOut run `shouldBe` "0\n"

    -- The index replaces the word typed, the option before it
    it "offers the index of a portfolio after -p in the same word, -p before it, only when the wallet has it" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        run <- hw home (tabAfter ["switch", "-p1"]) []
        runOut run `shouldBe` "-p1\n"
        missing <- hw home (tabAfter ["switch", "-p2"]) []
        runOut missing `shouldBe` ""

    -- zsh and fish keep --portfolio= one word, which the index offered
    -- replaces whole
    it "offers the indexes of the portfolios after --portfolio= in the same word, --portfolio= before each" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        run <- hw home ("--bash-completion-enriched" : tabAfter ["switch", "--portfolio="]) []
        runOut run `shouldBe` "--portfolio=0\n--portfolio=1\n"

    -- The home of a test shows every network
    it "offers the networks that start with the word typed after --network" $
      withHome $ \home -> do
        run <- hw home (tabAfter ["receive", "--network", "btct"]) []
        runOut run `shouldBe` "btctest\nbtctest4\n"

    -- The commands refuse a hidden network
    it "offers the networks hw shows after --network, and no hidden one" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "bch", "btctest4"]
        run <- hw home (tabAfter ["receive", "--network", ""]) []
        runOut run `shouldBe` "btc\nbch\nbtctest4\n"

    -- The indexer of hw does not run on btctest and bchtest3
    it "offers the networks hw shows that the indexer runs on after startindexer --network" $
      withHome $ \home -> do
        setShownNetworks home ["btc", "btctest", "btctest4", "bchtest3"]
        run <- hw home (tabAfter ["startindexer", "--network", ""]) []
        runOut run `shouldBe` "btc\nbtctest4\n"

    -- The address was handed out on bch, which is then hidden
    it "offers no address of a hidden network" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        shown <- hw home (tabAfter ["show", "qzvz"]) []
        runOut shown `shouldBe` "qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u\n"
        setShownNetworks home ["btc"]
        hidden <- hw home (tabAfter ["show", "qzvz"]) []
        runOut hidden `shouldBe` ""

    -- The first receiving address of btc, 1KEn7…, and that of bch,
    -- qzvzk6…, are handed out
    it "offers label the addresses of the network --network names only" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        _ <- answer home ["receive", "--network", "bch"] []
        run <- hw home (tabAfter ["label", "--network", "bch", "1KEn"]) []
        runOut run `shouldBe` ""

    it "offers show the addresses of the network --network names only" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        _ <- answer home ["receive", "--network", "bch"] []
        run <- hw home (tabAfter ["show", "--network", "btc", "qzvz"]) []
        runOut run `shouldBe` ""

    -- 1KEn7… is the first receiving address of the bip44 account
    it "offers tag the addresses of the type --type names only" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hw home (tabAfter ["tag", "--type", "bip84", "1KEn"]) []
        runOut run `shouldBe` ""

    it "offers the two types after --type" $
      withHome $ \home -> do
        run <- hw home (tabAfter ["receive", "--type", ""]) []
        runOut run `shouldBe` "bip44\nbip84\n"

    -- txs has --verbose, which takes no value
    it "offers nothing after the = of an option that takes no value" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hw home ("--bash-completion-enriched" : tabAfter ["txs", "--verbose=m"]) []
        runOut run `shouldBe` ""

    -- preparetx shows the nosigHash of the transaction it prepares. The
    -- lock time and the order of the outputs are drawn at random, so the
    -- hashes of a pending transaction are read from what hw answers, and
    -- the short id offered is their first 8 digits.
    it "offers the nosigHash of a transaction to sign after signtx, by its short id" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home (tabAfter ["signtx", take 4 nosig]) []
        runOut run `shouldBe` Text.pack (take 8 nosig) <> "\n"

    -- Once signed, the transaction is shown by its id, which would be
    -- offered
    it "does not offer a signed transaction after signtx" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home (tabAfter ["signtx", take 4 txid]) []
        runOut run `shouldBe` ""

    it "offers the id of a signed transaction after broadcast" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home (tabAfter ["broadcast", take 4 txid]) []
        runOut run `shouldBe` Text.pack (take 8 txid) <> "\n"

    it "does not offer a transaction not signed yet after broadcast" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home (tabAfter ["broadcast", take 4 nosig]) []
        runOut run `shouldBe` ""

    -- The sync sends it again should the network lose it
    it "does not offer a transaction sent already after broadcast" $
      withChain paidChain $ \home _ -> do
        txid <- sentPayment home
        run <- hw home (tabAfter ["broadcast", take 4 txid]) []
        runOut run `shouldBe` ""

    -- Another transaction of the mempool spends the coin of the payment,
    -- which the sync finds
    it "does not offer a transaction in conflict after broadcast, which the network would refuse" $
      withChain paidChain $ \home chain -> do
        _ <- paymentSigned home
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        _ <- hw home ["sync"] []
        txid <- txidOf =<< onePendingTx home
        run <- hw home (tabAfter ["broadcast", take 4 txid]) []
        runOut run `shouldBe` ""

    it "offers a transaction in conflict after deletetx, which frees its coins" $
      withChain paidChain $ \home chain -> do
        _ <- paymentSigned home
        let other = spendingTx [(txHash payment, 0)] [(otherAddr 1, 40000)]
        modifyIORef chain $ \c -> c {chainTxs = c.chainTxs <> [(other, Nothing)]}
        _ <- hw home ["sync"] []
        txid <- txidOf =<< onePendingTx home
        run <- hw home (tabAfter ["deletetx", take 4 txid]) []
        runOut run `shouldBe` Text.pack (take 8 txid) <> "\n"

    it "offers a pending transaction after exporttx by the hash pendingtxs shows, its id once signed" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home (tabAfter ["exporttx", take 4 txid]) []
        runOut run `shouldBe` Text.pack (take 8 txid) <> "\n"

    it "offers a pending transaction after pendingtxs --after by the hash pendingtxs shows" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home (tabAfter ["pendingtxs", "--after", take 4 txid]) []
        runOut run `shouldBe` Text.pack (take 8 txid) <> "\n"

    -- The coin of the paid chain, as coins lists it, TXID:0, and as it is
    -- offered to bash, by the short id of its txid, a16ab47f. bash inserts
    -- a word as it is, so the colon goes escaped: a16ab47f\:0.
    let paidTxid = Text.unpack (txHashToHex (txHash payment))
        paidCoin = paidTxid <> ":0"
        offeredCoin = "a16ab47f\\:0\n"

    it "offers the coins free to lock after lockcoin" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["lockcoin", take 4 paidCoin]) []
        runOut run `shouldBe` offeredCoin

    it "does not offer a coin the user locked after lockcoin" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", paidCoin] []
        run <- hw home (tabAfter ["lockcoin", take 4 paidCoin]) []
        runOut run `shouldBe` ""

    -- The coin is at the first receiving address, whose tag locks it.
    -- lockcoin may still lock it, for a payment that names the tag.
    it "offers a coin that only a tag locks after lockcoin" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", "bip44/0/0", "savings"] []
        _ <- answer home ["tag", "savings", "--lock-coins"] []
        run <- hw home (tabAfter ["lockcoin", take 4 paidCoin]) []
        runOut run `shouldBe` offeredCoin

    it "does not offer a coin that only a tag locks after unlockcoin, which cannot free it" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["tag", "bip44/0/0", "savings"] []
        _ <- answer home ["tag", "savings", "--lock-coins"] []
        run <- hw home (tabAfter ["unlockcoin", take 4 paidCoin]) []
        runOut run `shouldBe` ""

    it "offers the coins the user locked after unlockcoin" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", paidCoin] []
        run <- hw home (tabAfter ["unlockcoin", take 4 paidCoin]) []
        runOut run `shouldBe` offeredCoin

    it "does not offer a free coin after unlockcoin" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["unlockcoin", take 4 paidCoin]) []
        runOut run `shouldBe` ""

    it "offers the coins that can be spent now after --coin" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["preparetx", "--coin", take 4 paidCoin]) []
        runOut run `shouldBe` offeredCoin

    -- send takes the options of preparetx, with what the shell offers
    -- for each
    it "offers the coins that can be spent now after --coin of send too" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["send", "--coin", take 4 paidCoin]) []
        runOut run `shouldBe` offeredCoin

    -- sendall takes the options of preparesendall, with what the shell
    -- offers for each
    it "offers the coins that can be spent now after --coin of sendall too" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["sendall", "--coin", take 4 paidCoin]) []
        runOut run `shouldBe` offeredCoin

    it "does not offer a locked coin after --coin" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["lockcoin", paidCoin] []
        run <- hw home (tabAfter ["preparetx", "--coin", take 4 paidCoin]) []
        runOut run `shouldBe` ""

    -- bash completes the two coins up to their colon, which it escapes
    it "offers the coins of a transaction after the colon bash escaped" $ do
      let twoCoins = fundingTx 1 [(externalAddr 0, 50000), (externalAddr 0, 20000)]
          txid = Text.unpack (txHashToHex (txHash twoCoins))
      withChain (Chain 800002 [(twoCoins, Just 800000)]) $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["lockcoin", txid <> "\\:"]) []
        runOut run `shouldBe` Text.pack (txid <> "\\:0\n" <> txid <> "\\:1\n")

    -- A colon typed as it is breaks the word in bash, which keeps the
    -- TXID: and inserts what is offered after it
    it "offers the indexes of the coins of a transaction after a colon typed after its txid, through the script of bash" $ do
      let twoCoins = fundingTx 1 [(externalAddr 0, 50000), (externalAddr 0, 20000)]
          txid = Text.unpack (txHashToHex (txHash twoCoins))
      withChain (Chain 800002 [(twoCoins, Just 800000)]) $ \home _ -> do
        synced home
        bashCompletion home ["lockcoin", txid, ":"] `shouldReturn` ["0", "1"]

    it "offers the indexes of the coins of a transaction after a colon typed after the short id of its txid, through the script of bash" $ do
      let twoCoins = fundingTx 1 [(externalAddr 0, 50000), (externalAddr 0, 20000)]
          txid = Text.unpack (txHashToHex (txHash twoCoins))
      withChain (Chain 800002 [(twoCoins, Just 800000)]) $ \home _ -> do
        synced home
        bashCompletion home ["lockcoin", take 8 txid, ":"] `shouldReturn` ["0", "1"]

    it "completes the index typed after the colon of a coin, through the script of bash" $ do
      let twoCoins = fundingTx 1 [(externalAddr 0, 50000), (externalAddr 0, 20000)]
          txid = Text.unpack (txHashToHex (txHash twoCoins))
      withChain (Chain 800002 [(twoCoins, Just 800000)]) $ \home _ -> do
        synced home
        bashCompletion home ["lockcoin", take 8 txid, ":", "1"] `shouldReturn` ["1"]

    -- zsh and fish pass the word whole, and get the coin as it was typed,
    -- by the short id of its txid
    it "offers the coins of a transaction after the short id of its txid and a colon, for zsh and fish" $ do
      let twoCoins = fundingTx 1 [(externalAddr 0, 50000), (externalAddr 0, 20000)]
          short = take 8 (Text.unpack (txHashToHex (txHash twoCoins)))
      withChain (Chain 800002 [(twoCoins, Just 800000)]) $ \home _ -> do
        synced home
        run <- hw home ("--bash-completion-enriched" : tabAfter ["lockcoin", short <> ":"]) []
        runOut run `shouldBe` Text.pack (short <> ":0\n" <> short <> ":1\n")

    -- The coin of payment i of manyCoins
    let coinOf i = Text.unpack (txHashToHex (txHash (fundingTx i [(externalAddr 0, 1000)])))

    it "offers nothing when more than twenty coins start with the word typed" $
      withChain (manyCoins 21) $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["lockcoin", ""]) []
        Text.lines (runOut run) `shouldSatisfy` all (Text.isPrefixOf "-")

    it "offers twenty coins" $
      withChain (manyCoins 20) $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["lockcoin", ""]) []
        length (filter (not . Text.isPrefixOf "-") (Text.lines (runOut run))) `shouldBe` 20

    -- The eight digits typed are those of one of the twenty-one, the
    -- payment funded by the fake coin 7, whose txid starts with 61ade1c9
    it "offers the coins that start with the word typed, among more than twenty" $
      withChain (manyCoins 21) $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["lockcoin", take 8 (coinOf 7)]) []
        runOut run `shouldBe` "61ade1c9\\:0\n"

    -- The bip44 account holds twenty-two coins, those of the twenty-one
    -- payments and the one of bothTypesTx, and the bip84 account one
    it "offers no coin when more than twenty start with the word typed in all the accounts together" $ do
      let Chain height payments = manyCoins 21
      withChain (Chain height ((bothTypesTx, Just 800000) : payments)) $ \home _ -> do
        syncedBothTypes home
        run <- hw home (tabAfter ["lockcoin", ""]) []
        Text.lines (runOut run) `shouldSatisfy` all (Text.isPrefixOf "-")

    -- The bip44 account holds coins at twenty-one addresses: its first
    -- receiving address, paid by bothTypesTx, and twenty more that a
    -- block pays. The bip84 account holds a coin at one.
    it "offers no address to spend from when more than twenty hold coins in all the accounts together" $
      withChain (confirmedChain bothTypesTx) $ \home chain -> do
        syncedBothTypes home
        given <- replicateM 20 (addressesOf <$> answer home ["receive"] [])
        let paid = [testAddress text | Right [(text, _)] <- given]
        modifyIORef chain (mine . takingTx (fundingTx 31 [(addr, 1000) | addr <- paid]))
        _ <- answer home ["sync"] []
        run <- hw home (tabAfter ["preparetx", "--spend-from", ""]) []
        runOut run `shouldBe` ""

    -- The first receiving address is paid, and twenty more are given out
    it "offers nothing when more than twenty addresses start with the word typed" $
      withChain paidChain $ \home _ -> do
        synced home
        replicateM_ 20 (answer home ["receive"] [])
        run <- hw home (tabAfter ["label", "1"]) []
        runOut run `shouldBe` ""

    it "offers twenty addresses" $
      withChain paidChain $ \home _ -> do
        synced home
        replicateM_ 19 (answer home ["receive"] [])
        run <- hw home (tabAfter ["label", "1"]) []
        length (Text.lines (runOut run)) `shouldBe` 20

    it "offers the addresses that start with the word typed, among more than twenty" $
      withChain paidChain $ \home _ -> do
        synced home
        replicateM_ 20 (answer home ["receive"] [])
        run <- hw home (tabAfter ["label", "1KEn"]) []
        runOut run `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n"

    -- A description comes after the word portfolio or the word wallet
    it "offers label the word wallet for a w, since the wallet takes a description" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hw home (tabAfter ["label", "w"]) []
        runOut run `shouldBe` "wallet\n"

    -- Twenty-one addresses are too many to offer, and the two words are
    -- not. The options of label follow them, as for any empty word.
    it "offers label the words portfolio and wallet first for an empty word, though the addresses are too many to offer" $
      withChain paidChain $ \home _ -> do
        synced home
        replicateM_ 20 (answer home ["receive"] [])
        run <- hw home (tabAfter ["label", ""]) []
        take 2 (Text.lines (runOut run)) `shouldBe` ["portfolio", "wallet"]
        filter (Text.isPrefixOf "1") (Text.lines (runOut run)) `shouldBe` []

    -- The txid of the payment of the paid chain is
    -- a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e
    it "offers a transaction of the history by its short id after label" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["label", "a16a"]) []
        runOut run `shouldBe` "a16ab47f\n"

    it "offers a transaction of the history by its short id after report --payment" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["report", "receipt.pdf", "--payment", "a16a"]) []
        runOut run `shouldBe` "a16ab47f\n"

    it "offers a transaction of the history by its short id after txs --after" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["txs", "--after", "a16a"]) []
        runOut run `shouldBe` "a16ab47f\n"

    it "offers a coin of the active portfolio after coins --after" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["coins", "--after", "a16ab47fe"]) []
        runOut run `shouldBe` "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e\\:0\n"

    it "offers an address of the active portfolio after addresses --after" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["addresses", "--after", "1KEn"]) []
        runOut run `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n"

    -- 1KEn7jEX... holds the payment of the paid chain. receive gives out
    -- bip44/0/1, which holds nothing, and balances does not list it.
    it "offers after balances --after only the addresses that hold coins" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive", "--type", "bip44"] []
        run <- hw home (tabAfter ["balances", "--after", "1"]) []
        runOut run `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n"

    it "offers a transaction by its short id when the word typed is the whole short id" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["label", "a16ab47f"]) []
        runOut run `shouldBe` "a16ab47f\n"

    -- Nine digits start the full txid alone
    it "offers a transaction in full once the word typed is longer than its short id" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["label", "a16ab47fe"]) []
        runOut run `shouldBe` "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e\n"

    it "offers a coin in full once the word typed is longer than the short id of its txid" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["lockcoin", "a16ab47fe"]) []
        runOut run `shouldBe` "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e\\:0\n"

    -- label would refuse the short id 61ecd188, which names both. The two
    -- portfolios hold one each, and label looks in every portfolio.
    it "offers in full two transactions that share their short id" $
      withChain shortIdClashChain $ \home _ -> do
        syncedTwoPortfolios home
        run <- hw home (tabAfter ["label", "61ec"]) []
        sort (Text.lines (runOut run))
          `shouldBe` [ "61ecd1881ba374b36e5476bdadccd2c625bf9ff486cb8196ee4909f304e6fa51",
                       "61ecd188f00503cb0e11cfd351e5934e45ec7894bb048c903bb86b2cca75d36e"
                     ]

    -- The two coins are at index 0 of their transactions, so 61ecd188:0
    -- names both
    it "offers in full two coins that share the short id of their txids and their index" $
      withChain shortIdClashChain $ \home _ -> do
        syncedTwoPortfolios home
        run <- hw home (tabAfter ["lockcoin", "61ec"]) []
        sort (Text.lines (runOut run))
          `shouldBe` [ "61ecd1881ba374b36e5476bdadccd2c625bf9ff486cb8196ee4909f304e6fa51\\:0",
                       "61ecd188f00503cb0e11cfd351e5934e45ec7894bb048c903bb86b2cca75d36e\\:0"
                     ]

    -- portfolio0 is active, and --coin offers its coin alone. preparetx
    -- looks the short id up among every coin of the wallet, where
    -- 61ecd188:0 also names the coin of portfolio1, and would refuse it.
    it "offers a coin in full after --coin when a coin of another portfolio shares its short id and its index" $
      withChain shortIdClashChain $ \home _ -> do
        syncedTwoPortfolios home
        run <- hw home (tabAfter ["preparetx", "--coin", "61ec"]) []
        runOut run `shouldBe` "61ecd1881ba374b36e5476bdadccd2c625bf9ff486cb8196ee4909f304e6fa51\\:0\n"

    it "offers a pending transaction by the hash pendingtxs shows after label" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home (tabAfter ["label", take 4 txid]) []
        runOut run `shouldBe` Text.pack (take 8 txid) <> "\n"

    it "offers the id of a payment the portfolio sent after bumpfee" $
      withChain paidChain $ \home _ -> do
        txid <- sentPayment home
        run <- hw home (tabAfter ["bumpfee", take 4 txid]) []
        runOut run `shouldBe` Text.pack (take 8 txid) <> "\n"

    it "does not offer a payment not sent yet after bumpfee" $
      withChain paidChain $ \home _ -> do
        _ <- paymentSigned home
        txid <- txidOf =<< onePendingTx home
        run <- hw home (tabAfter ["bumpfee", take 4 txid]) []
        runOut run `shouldBe` ""

    -- The sync finds the payment in the mempool and retires it from the
    -- pending transactions: it is in the history then
    it "offers a sent payment the sync found in the mempool after bumpfee" $
      withChain paidChain $ \home _ -> do
        txid <- sentPayment home
        _ <- hw home ["sync"] []
        run <- hw home (tabAfter ["bumpfee", take 4 txid]) []
        runOut run `shouldBe` Text.pack (take 8 txid) <> "\n"

    it "does not offer a payment in a block after bumpfee, which nothing can replace" $
      withChain paidChain $ \home chain -> do
        txid <- sentPayment home
        modifyIORef chain mine
        _ <- hw home ["sync"] []
        run <- hw home (tabAfter ["bumpfee", take 4 txid]) []
        runOut run `shouldBe` ""

    -- Only its sender can replace the payment received
    it "does not offer a payment received after bumpfee" $
      withChain (Chain 800002 [(payment, Nothing)]) $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["bumpfee", take 4 paidTxid]) []
        runOut run `shouldBe` ""

    -- bash breaks --wallet=1 into --wallet, = and 1. wallet0 has
    -- portfolio0 and portfolio1, wallet1 portfolio0 alone.
    it "reads the wallet of --wallet=INDEX among the words typed, as bash breaks it" $
      withHome $ \home -> do
        newTestPortfolio home
        newTestPortfolio home
        newPortfolioOf home testMnemonic2
        run <- hw home (tabAfter ["switch", "--wallet", "=", "1", "--portfolio", ""]) []
        runOut run `shouldBe` "0\n"
        other <- hw home (tabAfter ["switch", "--wallet", "=", "0", "--portfolio", ""]) []
        runOut other `shouldBe` "0\n1\n"

    -- The coin is of portfolio0, and portfolio1, which has no coins, is
    -- active: coin control refuses a coin of another portfolio
    it "offers only the coins of the active portfolio after --coin" $
      withChain paidChain $ \home _ -> do
        syncedTwoPortfolios home
        switchTo home 0 1
        run <- hw home (tabAfter ["preparetx", "--coin", take 4 paidCoin]) []
        runOut run `shouldBe` ""

    it "offers the receiving addresses after label" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hw home (tabAfter ["label", "1KEn"]) []
        runOut run `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n"

    -- The payment of preparetx sends its change to the first change
    -- address, 17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn
    it "does not offer a change address after label" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home (tabAfter ["label", "17Ki"]) []
        runOut run `shouldBe` ""

    it "offers the receiving addresses of the wallet after show" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["show", "1KEn"]) []
        runOut run `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n"

    it "offers the change addresses too after show" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home (tabAfter ["show", "17Ki"]) []
        runOut run `shouldBe` "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn\n"

    -- show offers the transaction beside its coin, so Tab stops before
    -- the colon, and the user types it. A user who typed the whole txid
    -- goes on with it: bash passes an escaped colon as TXID\:. The one
    -- coin of the wallet in the paid chain is at index 0.
    it "offers the coins of a transaction after show and the colon bash escaped" $
      withChain paidChain $ \home _ -> do
        synced home
        bashCompletion home ["show", txidArg payment <> "\\:"] `shouldReturn` [Text.pack (txidArg payment <> "\\:0")]

    -- bash does not break a word at a colon between quotes: it replaces
    -- all that follows the quote, so the coin is offered whole
    it "offers a coin whole, with no backslash, after show, a quote, its txid and a colon" $
      withChain paidChain $ \home _ -> do
        synced home
        bashCompletion home ["show", "\"" <> txidArg payment <> ":"] `shouldReturn` [Text.pack (txidArg payment <> ":0")]

    -- The one coin of the wallet in the paid chain, at index 0
    it "offers the index of a coin after show, the short id of its txid and a colon, through the script of bash" $
      withChain paidChain $ \home _ -> do
        synced home
        bashCompletion home ["show", take 8 (txidArg payment), ":"] `shouldReturn` ["0"]

    -- The payment of the paid chain, by the short id of its txid,
    -- a16ab47f, and its one coin of the wallet, a16ab47f:0, which bash
    -- takes as it is: a16ab47f\:0
    it "offers the transactions and the coins of the wallet after show, by their short ids" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["show", "a16a"]) []
        runOut run `shouldBe` "a16ab47f\na16ab47f\\:0\n"

    -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj is the first receiving address of
    -- main. The script of bash runs in the home.
    it "offers the files after show, with the addresses of the wallet" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        writeFile (home </> "1KEn-notes.psbt") ""
        (sort <$> bashCompletion home ["show", "1KEn"]) `shouldReturn` ["1KEn-notes.psbt", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"]

    it "offers a directory after show with a /, so that the path goes on into it" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        bashCompletion home ["show", "do"] `shouldReturn` ["docs/"]

    -- show would take the bare name for a short id
    it "leaves out after show a file named like a short id, and offers it once ./ is typed" $
      withHome $ \home -> do
        newTestPortfolio home
        writeFile (home </> "a1075db5") ""
        bashCompletion home ["show", "a1"] `shouldReturn` []
        bashCompletion home ["show", "./a1"] `shouldReturn` ["./a1075db5"]

    it "offers the change addresses too after signmsg" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"] []
        run <- hw home (tabAfter ["signmsg", "17Ki"]) []
        runOut run `shouldBe` "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn\n"

    -- The paid chain pays the first receiving address
    it "offers the addresses that hold coins that can be spent now after --spend-from" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["preparetx", "--spend-from", "1KEn"]) []
        runOut run `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n"

    it "offers largest after --change-back" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["preparetx", "--change-back", "la"]) []
        runOut run `shouldBe` "largest\n"

    it "offers the addresses of the active portfolio after --change-back, and not largest when the word typed does not start it" $
      withChain paidChain $ \home _ -> do
        synced home
        run <- hw home (tabAfter ["preparetx", "--change-back", "1KEn"]) []
        runOut run `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n"

    -- The second receiving address, 1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg, is
    -- given out and paid nothing
    it "does not offer an address without coins that can be spent now after --spend-from" $
      withChain paidChain $ \home _ -> do
        synced home
        _ <- answer home ["receive"] []
        run <- hw home (tabAfter ["preparetx", "--spend-from", "1AVj"]) []
        runOut run `shouldBe` ""

    -- hw stores it as bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u,
    -- and finds it without the prefix
    it "offers a Bitcoin Cash address without its prefix, as bash would split the word at the colon" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        run <- hw home (tabAfter ["label", "q"]) []
        runOut run `shouldBe` "qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u\n"

    -- bash breaks the word at the colon typed, keeps bitcoincash: and
    -- inserts what is offered after it
    it "completes a Bitcoin Cash address typed with its prefix, through the script of bash" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        bashCompletion home ["label", "bitcoincash", ":", "q"] `shouldReturn` ["qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u"]

    -- zsh and fish replace the word whole, so the prefix stays
    it "offers a Bitcoin Cash address typed with its prefix with that prefix, for zsh and fish" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive", "--network", "bch"] []
        run <- hw home ("--bash-completion-enriched" : tabAfter ["label", "bitcoincash:q"]) []
        runOut run `shouldBe` "bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u\n"

    -- bash passes the word after a space as an empty word
    it "offers the indexes of the portfolios after a space, through the script of bash" $
      withHome $ \home -> do
        newTestPortfolio home
        bashCompletion home ["switch", "--portfolio", ""] `shouldReturn` ["0"]

    -- bash breaks --portfolio=0 into --portfolio, = and 0, and inserts the
    -- index in place of the 0
    it "offers the indexes of the portfolios after --portfolio=, which bash breaks at the =, through the script of bash" $
      withHome $ \home -> do
        newTestPortfolio home
        bashCompletion home ["switch", "--portfolio", "=", "0"] `shouldReturn` ["0"]
        bashCompletion home ["switch", "--portfolio", "="] `shouldReturn` ["0"]

    -- The script of optparse-applicative expanded a* to the files of the
    -- directory it matches, axb here
    it "passes a word with a star to hw as typed, and escapes the star of the file offered, through the script of bash" $
      withHome $ \home -> do
        writeFile (home </> "a*b") ""
        createDirectory (home </> "axb")
        bashCompletion home ["importtx", "a*"] `shouldReturn` ["a\\*b"]

    -- bash inserts a word as it is, and would take my savings.psbt for two
    it "escapes a space in the name of a file for bash" $
      withHome $ \home -> do
        writeFile (home </> "my savings.psbt") ""
        bashCompletion home ["importtx", "my"] `shouldReturn` ["my\\ savings.psbt"]

    -- bash inserts the name after the quote, where a space is a space,
    -- and closes the quote itself
    it "offers the name of a file as it is after a double quote, through the script of bash" $
      withHome $ \home -> do
        writeFile (home </> "my savings.psbt") ""
        bashCompletion home ["importtx", "\"my"] `shouldReturn` ["my savings.psbt"]

    it "offers the name of a file as it is after a single quote" $
      withHome $ \home -> do
        writeFile (home </> "my savings.psbt") ""
        bashCompletion home ["importtx", "'my sav"] `shouldReturn` ["my savings.psbt"]

    it "escapes, in a name offered after a double quote, the dollar that bash reads there" $
      withHome $ \home -> do
        writeFile (home </> "pay $5.psbt") ""
        bashCompletion home ["importtx", "\"pay"] `shouldReturn` ["pay \\$5.psbt"]

    it "closes the single quotes around a single quote of a name offered after one" $
      withHome $ \home -> do
        writeFile (home </> "it's mine.psbt") ""
        bashCompletion home ["importtx", "'it"] `shouldReturn` ["it'\\''s mine.psbt"]

    -- bash closes the quote after a directory. The word then holds its
    -- quotes closed, and bash replaces it whole with the word offered.
    it "offers the files of a directory typed between quotes, escaped as a word without quotes" $
      withHome $ \home -> do
        createDirectory (home </> "my docs")
        writeFile (home </> "my docs" </> "my savings.psbt") ""
        bashCompletion home ["importtx", "\"my"] `shouldReturn` ["my docs/"]
        bashCompletion home ["importtx", "\"my docs/\"my"] `shouldReturn` ["my\\ docs/my\\ savings.psbt"]

    -- bash does not expand a ~ between quotes, nor one after a backslash:
    -- the word names a directory ~ of the working directory
    it "offers nothing of the home after a ~/ typed between quotes or after a backslash" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        bashCompletion home ["importtx", "\"~/do"] `shouldReturn` []
        bashCompletion home ["importtx", "\\~/do"] `shouldReturn` []

    -- bash passes ~/do as typed, and expands the ~ when the command runs.
    -- donut.json is in the working directory, not in the home.
    it "offers the files of the home after ~/, with the ~/ that bash expands, through the script of bash" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        writeFile (home </> "doc.json") ""
        createDirectory (home </> "work")
        writeFile (home </> "work" </> "donut.json") ""
        bashCompletionIn home (home </> "work") ["importtx", "~/do"] `shouldReturn` ["~/doc.json", "~/docs/"]

    -- zsh and fish pass ~/do as typed too, and expand the ~ themselves
    it "offers the files of the home after ~/ to zsh and fish, with the ~/" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        run <- hw home ("--bash-completion-enriched" : tabAfter ["importtx", "~/do"]) []
        runOut run `shouldBe` "~/docs/\n"

    -- zsh and fish complete the files themselves, and are offered the
    -- directories
    it "does not escape the name of a directory for zsh and fish, which quote a word themselves" $
      withHome $ \home -> do
        createDirectory (home </> "my docs")
        run <- hw home ("--bash-completion-enriched" : tabAfter ["importtx", "my"]) []
        runOut run `shouldBe` "my docs/\n"

    it "offers a directory with a / for a FILENAME, and a file without, through the script of bash" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        writeFile (home </> "doc.json") ""
        bashCompletion home ["importtx", "doc"] `shouldReturn` ["doc.json", "docs/"]

    it "offers a directory with a / to zsh and fish too" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        run <- hw home ("--bash-completion-enriched" : tabAfter ["importtx", "doc"]) []
        runOut run `shouldBe` "docs/\n"

    it "offers the files after --output of signmsg, through the script of bash" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        writeFile (home </> "doc.json") ""
        bashCompletion home ["signmsg", "--output", "doc"] `shouldReturn` ["doc.json", "docs/"]

    -- zsh and fish keep --output=doc one word
    it "offers the files after --output= of signmsg in the same word, --output= before each" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        writeFile (home </> "doc.json") ""
        run <- hw home ("--bash-completion-enriched" : tabAfter ["signmsg", "--output=doc"]) []
        runOut run `shouldBe` "--output=doc.json\n--output=docs/\n"

    it "offers the addresses after the --output file of signmsg" $
      withHome $ \home -> do
        newTestPortfolio home
        _ <- answer home ["receive"] []
        run <- hw home (tabAfter ["signmsg", "--output", "signed.txt", "1KEn"]) []
        runOut run `shouldBe` "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj\n"

    -- The folder of the link has a space and a command in its name: with
    -- the name pasted in the script as it was, bash would run touch MARK
    it "offers the commands through a name of hw that holds a space and a command, and runs nothing" $
      withHome $ \home -> do
        binary <- hwBinary
        let folder = home </> "my tools $(touch MARK)"
        createDirectory folder
        createFileLink binary (folder </> "hw")
        offered <- bashCompletionBy (folder </> "hw") home home ["prepare"]
        sort offered `shouldBe` ["preparesendall", "preparesweep", "preparetx"]
        doesFileExist (home </> "MARK") `shouldReturn` False

    -- The script of optparse-applicative added a / to any value that
    -- names a directory, a portfolio 0 beside a directory named 0 for
    -- instance
    it "writes a script for fish that offers the lines hw prints, by the name given, as they are" $
      withHome $ \home -> do
        run <- hw home ["--fish-completion-script", "/opt/bin/hw"] []
        runOut run
          `shouldBe` Text.unlines
            [ "function _hw",
              "    set -l words (commandline --tokenize --current-process)",
              "    # The words before the cursor, counted: the index of the one to complete",
              "    set -l index (count (commandline --tokenize --cut-at-cursor --current-process))",
              "    set -l request --bash-completion-enriched --bash-completion-index $index",
              "    for word in $words",
              "        set -a request --bash-completion-word $word",
              "    end",
              "    '/opt/bin/hw' $request",
              "end",
              "",
              "complete --no-files --command hw --arguments '(_hw)'"
            ]

    -- --unit takes the next word for its unit, whatever it starts with.
    -- A script that passed a unit of someone else got a script of bash,
    -- and an exit code of 0, in place of its command.
    it "takes a script option after --unit for the unit, which it refuses, and prints no script" $
      withHome $ \home -> do
        run <- hw home ["--unit", "--bash-completion-script", "--json", "portfolios"] []
        runExit run `shouldBe` ExitFailure 1
        runOut run `shouldBe` ""
        run `shouldSatisfy` printed "Error: option --unit: --bash-completion-script is not a unit hw knows: btc, bch, bit or sat"

    -- The option takes the next word for the name, whatever it starts
    -- with: hw printed the script of optparse-applicative, each line
    -- written as a word to offer
    it "writes its own script for bash with -- as the name to run hw by" $
      withHome $ \home -> do
        run <- hw home ["--bash-completion-script", "--"] []
        runExit run `shouldBe` ExitSuccess
        Text.lines (runOut run) `shouldSatisfy` elem "    done < <('--' \"${request[@]}\")"

    -- The name to run hw by is the user's to type: no line of the script
    -- is a word to offer
    it "offers nothing for the name after --bash-completion-script" $
      withHome $ \home -> do
        run <- hw home (tabAfter ["--bash-completion-script", ""]) []
        runOut run `shouldBe` ""

    -- .hw is the directory of hw in the home. The options of importtx are
    -- offered with the files for an empty word, as for any first argument.
    it "offers a hidden file for a FILENAME only to a word that starts with a dot" $
      withHome $ \home -> do
        createDirectory (home </> "docs")
        run <- hw home (tabAfter ["importtx", ""]) []
        Text.lines (runOut run) `shouldSatisfy` (\offered -> "docs/" `elem` offered && ".hw/" `notElem` offered)
        dotted <- hw home (tabAfter ["importtx", "."]) []
        runOut dotted `shouldBe` ".hw/\n"

    -- A command holds the database from its first statement to its last,
    -- as a sync does while it waits on the store
    it "offers the indexes of the portfolios while a command holds the database" $
      withHome $ \home -> do
        newTestPortfolio home
        held <- newEmptyMVar
        release <- newEmptyMVar
        holder <- async $ runDBWith 100 (home </> ".hw" </> "portfolios.sqlite") $ do
          liftIO $ putMVar held ()
          liftIO $ takeMVar release
        takeMVar held
        run <- hw home (tabAfter ["switch", "--portfolio", ""]) []
        putMVar release ()
        wait holder
        runOut run `shouldBe` "0\n"

    it "leaves the files of hw as they were" $
      withHome $ \home -> do
        newTestPortfolio home
        let database = home </> ".hw" </> "portfolios.sqlite"
        stored <- BS.readFile database
        _ <- hw home (tabAfter ["switch", "--portfolio", ""]) []
        BS.readFile database `shouldReturn` stored
        -- newportfolio left its copies of the database and of the
        -- labels in auto-backups
        sort <$> listDirectory (home </> ".hw") `shouldReturn` ["auto-backups", "config.toml", "portfolios.sqlite"]

    it "offers nothing, and creates nothing, in a home where hw never ran" $
      withHome $ \home -> do
        removeDirectoryRecursive (home </> ".hw")
        run <- hw home (tabAfter ["switch", "--portfolio", ""]) []
        runOut run `shouldBe` ""
        doesDirectoryExist (home </> ".hw") `shouldReturn` False

    -- A database at version 4, which every command refuses
    it "offers nothing from a database of an older version, which it leaves at that version" $
      withHome $ \home -> do
        inDatabaseFile (home </> ".hw" </> "portfolios.sqlite") version4Database
        run <- hw home (tabAfter ["switch", "--portfolio", ""]) []
        runOut run `shouldBe` ""
        runDBWith 100 (home </> ".hw" </> "portfolios.sqlite") storedVersion `shouldReturn` AtVersion 4

  describe "A command that fails" $ do
    it "exits with 1, and tells why" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hw home ["switch", "--portfolio", "7"] []
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printed "wallet0 has no portfolio7: portfolios lists the portfolios"

    -- A script may read the exit code or the JSON: both tell the failure.
    -- hw exited with 0 on an error in JSON before.
    it "exits with 1 with --json too, the error in its JSON" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hw home ["switch", "--portfolio", "7", "--json"] []
        runExit run `shouldBe` ExitFailure 1
        (errorOf <$> hwJson home ["switch", "--portfolio", "7"] []) `shouldReturn` Right "wallet0 has no portfolio7: portfolios lists the portfolios"

    it "refuses an amount, with its reason" $
      withHome $ \home -> do
        newTestPortfolio home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "1.5sat", "--fee-rate", "10"] [])
          `shouldReturn` Right "The amount 1.5sat has decimals, but an amount in sats is whole"

    it "is refused an option it does not know, before the database is touched" $
      withHome $ \home -> do
        run <- hw home ["portfolios", "--unit", "eur"] []
        runExit run `shouldBe` ExitFailure 1
        runErr run `shouldSatisfy` Text.isInfixOf "option --unit: eur is not a unit hw knows: btc, bch, bit or sat"
        doesFileExist (home </> ".hw" </> "portfolios.sqlite") `shouldReturn` False

    -- An output has an index of 32 bits. The index 2^32 wrapped around to
    -- 0, and hw spent the first output of the transaction instead.
    it "is refused a --coin index no output has, rather than spending another coin" $
      withHome $ \home -> do
        let coin = Text.unpack (txHashToHex (fakeTxHash 1)) <> ":4294967296"
        forM_ [["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10"], ["preparesweep", "--sweep-to", textOf (otherAddr 0), "--fee-rate", "10"]] $ \command -> do
          run <- hw home (command <> ["--coin", coin]) []
          runExit run `shouldBe` ExitFailure 1
          unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf ("option --coin: The coin " <> Text.pack coin <> " is not valid: write it TXID:INDEX, ")

    -- A coin to sweep is outside the wallet: coins does not list it, and
    -- it has no short id here. The refusal offered both before.
    it "is refused a --coin of preparesweep that is badly written, told the form without the short id or the listing of coins" $
      withHome $ \home -> do
        run <- hw home ["preparesweep", "--sweep-to", textOf (otherAddr 0), "--fee-rate", "10", "--coin", "a1075db5"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf "option --coin: The coin a1075db5 is not valid: write it TXID:INDEX, with the 64 digits of the txid, a colon, and the index of the coin among the outputs"

    -- Other programs read - as the standard output. hw wrote a file named
    -- -, which is awkward to read and to delete.
    it "is refused - as the name of a file to write, by each command that writes one, and writes no file" $
      withChain paidChain $ \home _ -> do
        synced home
        nosig <- nosigOf =<< txOf =<< answer home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "10", "--output", home </> "payment.psbt"] []
        forM_
          [ ["preparetx", fixedTo (otherAddr 1) "0.0001", "--fee-rate", "10", "--output", "-"],
            ["exporttx", nosig, "-"],
            ["signtx", "--input", home </> "payment.psbt", "--output", "-"],
            ["exportwallet", "-"],
            ["backup", "-"],
            ["portfolios", "--csv", "-"]
          ]
          $ \command -> do
            run <- hw home command []
            runExit run `shouldBe` ExitFailure 1
            run `shouldSatisfy` printedSentence "Error: hw writes files only, not the standard output: give a file name in place of -"
        doesFileExist "-" `shouldReturn` False

    -- The hash and the index were one argument with a space, which needed
    -- quotes; a block explorer writes TXID:INDEX
    it "is refused a --coin written as two words" $
      withHome $ \home -> do
        let hash = Text.unpack (txHashToHex (fakeTxHash 1))
        run <- hw home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--coin", hash, "0", "--fee-rate", "10"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldSatisfy` Text.isInfixOf ("option --coin: The coin " <> Text.pack hash <> " is not valid: write it TXID:INDEX, as coins lists it")

    it "is cancelled when the input ends before the answer, and leaves nothing" $
      withHome $ \home -> do
        (errorOf <$> hwJson home ["newportfolio", "--existing"] [mnemonicWords testMnemonic]) `shouldReturn` Right "Cancelled: the input ended before the answer"
        (portfolioRefsOf <$> hwJson home ["portfolios"] []) `shouldReturn` Right []

    -- A rate of 2^64 wrapped around to zero: preparetx made a transaction
    -- without fee, which signtx refused
    it "refuses a fee rate past 32 bits, rather than wrapping around" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--fee-rate", "18446744073709551616"] [])
          `shouldReturn` Right "The fee rate must be at most 4294967295 satoshis per virtual byte"
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- preparetx takes a change address before it chooses the coins, which
    -- do not cover the 100000 satoshis here. The failure undoes it, with
    -- everything else the command wrote.
    it "leaves nothing of what it wrote before it failed" $
      withChain paidChain $ \home _ -> do
        synced home
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The coins do not cover the amount and the fee: the payment sends 0.00100000 btc, and the coins it may spend hold 0.00050000 btc"
        (addressesOf <$> hwJson home ["addresses", "--change"] []) `shouldReturn` Right []
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []

    -- The store of the test home refuses every connection. hw crashed with
    -- the exception of the web client before, and wrote no JSON. No
    -- network can be synced, so the sync fails with the failure of the
    -- store.
    it "tells when the store is out of reach, in its JSON too" $
      withHome $ \home -> do
        newTestPortfolio home
        (errorOf <$> hwJson home ["sync"] [])
          `shouldReturn` Right "The store at http://127.0.0.1:1/btc/ could not be reached: the connection failed"

    -- The fee rates come from the chain of the network. The home gives
    -- btcreg no server: it is offline.
    it "tells when the network of the command has no server, with the command that sets one" $
      withHome $ \home -> do
        newTestPortfolio home
        setConfigKey home "host-btcreg" "offline"
        (errorOf <$> hwJson home ["fees", "--network", "btcreg"] [])
          `shouldReturn` Right "The network btcreg has no server to ask about its chain. To set one, give the address of a haskoin-store of btcreg:\n  hw setconfig --host btcreg=URL"

    -- The answer is not the JSON hw asked for. hw crashed on such an
    -- answer before, with the error of the reader.
    it "tells when the store gives an answer it cannot read, as a server that is not a haskoin-store does" $
      withServerAnswering "not a store" $ \home url -> do
        newTestPortfolio home
        failed <- errorOf <$> hwJson home ["sync"] []
        failed `shouldSatisfy` either (const False) (Text.isPrefixOf ("The store at " <> Text.pack url <> "btc/ gave an answer hw could not read: "))

    -- The server answers every question with the health check of a
    -- healthy store of btc that has not yet read the mempool of its node
    it "refuses to sync with a store that is still loading its unconfirmed transactions, and says to try again in a few minutes"
      $ withServerAnswering
        (healthAnswer (storeReport "btc" nodeWell blocksWell (mempoolWith False False False False 0 0 0 60) fleetWell))
      $ \home url -> do
        newTestPortfolio home
        (errorOf <$> hwJson home ["sync", "--network", "btc"] [])
          `shouldReturn` Right (Text.pack ("The store at " <> url <> "btc/ is still loading its unconfirmed transactions. Try again in a few minutes"))

    -- 64 MiB is 67108864 bytes. The web client read a body in full: a
    -- store sending one without end filled the memory in seconds.
    it "refuses an answer of the store one byte over 64 MiB, before it decodes it" $
      withServerSending (BL.replicate 67108865 0) $ \home url ->
        (errorOf <$> hwJson home ["fees"] [])
          `shouldReturn` Right (Text.pack ("The store at " <> url <> "btc/ sent an answer of more than 64 MiB, which hw does not read"))

    it "reads an answer of the store of 64 MiB, whatever it then makes of it" $
      withServerSending (BL.replicate 67108864 0) $ \home url ->
        (errorOf <$> hwJson home ["fees"] [])
          `shouldNotReturn` Right (Text.pack ("The store at " <> url <> "btc/ sent an answer of more than 64 MiB, which hw does not read"))

    -- hw crashed with the exception of the system before, and wrote no JSON
    it "tells when a file it reads does not exist, naming it" $
      withHome $ \home -> do
        newTestPortfolio home
        forM_ ["show", "importtx", "importwallet"] $ \command ->
          (errorOf <$> hwJson home [command, home </> "missing.json"] [])
            `shouldReturn` Right (noSuchFile (home </> "missing.json"))

    -- The JSON file of an earlier hw is such a file: this version reads
    -- it no more. show reads files of wallets too, and names them as well
    -- ("Haskoin.Wallet.Workflow.ShowSpec").
    it "tells when a file it reads is no transaction file, naming it and the forms a transaction file takes" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "earlier.json"
        writeFile file "{\"tx\": \"0100000000000000000000\", \"txinputs\": []}\n"
        (errorOf <$> hwJson home ["importtx", file] [])
          `shouldReturn` Right ("The file " <> Text.pack file <> " could not be read: Not a PSBT, in bytes or in base64 text, nor the hexadecimal of a transaction")

    it "tells when a file it writes has no directory to go in, naming it" $
      withHome $ \home -> do
        newTestPortfolio home
        let file = home </> "missing" </> "wallet.jsonl"
        (errorOf <$> hwJson home ["exportwallet", file] [])
          `shouldReturn` Right ("The file " <> Text.pack file <> " could not be written: no such file or directory")

    -- preparetx writes its file last, once the transaction is pending and
    -- its change address taken: the failure undoes both
    it "keeps nothing of a transaction whose file could not be written" $
      withChain paidChain $ \home _ -> do
        synced home
        let file = home </> "missing" </> "unsigned.psbt"
        (errorOf <$> hwJson home ["preparetx", fixedTo (otherAddr 0) "0.0002", "--output", file, "--fee-rate", "10"] [])
          `shouldReturn` Right ("The file " <> Text.pack file <> " could not be written: no such file or directory")
        (txsOf <$> hwJson home ["pendingtxs"] []) `shouldReturn` Right []
        (addressesOf <$> hwJson home ["addresses", "--change"] []) `shouldReturn` Right []

    -- The other command holds the database the whole time: hw waits its
    -- three seconds, then gives up
    it "waits for another command that holds the database, and says so when it does not finish" $
      withHome $ \home -> do
        held <- newEmptyMVar
        release <- newEmptyMVar
        holder <- async $ runDBWith 100 (home </> ".hw" </> "portfolios.sqlite") $ do
          liftIO $ putMVar held ()
          liftIO $ takeMVar release
        takeMVar held
        run <- hw home ["portfolios"] []
        putMVar release ()
        wait holder
        runExit run `shouldBe` ExitFailure 1
        run `shouldSatisfy` printed (Text.pack databaseInUse)

  -- A user with a paper wallet may give its key to any command by mistake.
  -- The error of the command quotes what was typed, on the screen and in the
  -- log of a script, where a key must not be. The key is the one of the
  -- Bitcoin wiki's "Wallet import format" page.
  describe "A private key typed where something else goes" $ do
    forM_ keyMistakes $ \(place, args, refusal) ->
      it ("is not shown by " <> place) $
        withHome $ \home -> do
          newTestPortfolio home
          run <- hw home args []
          runExit run `shouldBe` ExitFailure 1
          run `shouldSatisfy` printedSentence refusal
          run `shouldNotSatisfy` printed "KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617"

    it "is not shown in the error of --json" $
      withHome $ \home -> do
        newTestPortfolio home
        (errorOf <$> hwJson home ["label", "KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617", "paper"] [])
          `shouldReturn` Right "(a private key, not shown) is not an address, a path or the id of a transaction. label takes what to label first, then the label: hw label ADDRESS|TXID|PATH|portfolio|wallet LABEL"

  -- hw prints the master private key with --show-master-key and takes it
  -- in place of the mnemonic, so a user may have it at hand, and the
  -- mnemonic too. The key and the words are those of the test wallet.
  describe "A master private key or a mnemonic typed as an argument" $ do
    it "is not shown by preparetx, as the address of a recipient" $
      withHome $ \home -> do
        newTestPortfolio home
        run <- hw home ["preparetx", Text.unpack testMasterXPrv <> ":0.001", "--fee-rate", "10"] []
        run `shouldSatisfy` printedSentence "The address (a private key, not shown) is not valid on btc"
        run `shouldNotSatisfy` printed testMasterXPrv

    it "is not shown by preparetx in the error of --json" $
      withHome $ \home -> do
        newTestPortfolio home
        (errorOf <$> hwJson home ["preparetx", Text.unpack testMasterXPrv <> ":0.001", "--fee-rate", "10"] [])
          `shouldReturn` Right "The address (a private key, not shown) is not valid on btc"

    it "is not shown by recover, given the words of a mnemonic in one argument" $
      withHome $ \home -> do
        run <- hw home ["recover", Text.unpack (mnemonicWords testMnemonic)] []
        run `shouldSatisfy` printedSentence "\"(a mnemonic, not shown)\" is one argument too many: hw recover takes no argument"
        run `shouldNotSatisfy` printed "snow senior nerve"

  -- A user who keeps the wallet on another disk makes ~/.hw a link to a
  -- directory there
  describe "A directory ~/.hw that links elsewhere" $ do
    it "gets the configuration, the database and its copies in the directory it links to" $
      withHome $ \home -> do
        renameDirectory (home </> ".hw") (home </> "drive")
        createDirectoryLink (home </> "drive") (home </> ".hw")
        newTestPortfolio home
        -- newportfolio left its copies of the database and of the labels
        -- in auto-backups
        sort <$> listDirectory (home </> "drive") `shouldReturn` ["auto-backups", "config.toml", "portfolios.sqlite"]

    -- The drive the link names is not mounted
    it "stops a command when it leads nowhere, says why, and creates nothing" $
      withHome $ \home -> do
        removeDirectoryRecursive (home </> ".hw")
        createDirectoryLink (home </> "drive") (home </> ".hw")
        run <- hw home ["portfolios"] []
        runExit run `shouldBe` ExitFailure 1
        unwrapped (runErr run) `shouldBe` Text.pack ("The directory " <> (home </> ".hw") <> " links to " <> (home </> "drive") <> ", which does not exist. If it is on a drive, mount the drive and try again.")
        doesPathExist (home </> "drive") `shouldReturn` False

  -- hw makes ~/.hw with mode 700, and leaves the mode of one that is
  -- there as it is: it warns at every command while others may open it
  describe "A directory ~/.hw that other users of the computer may open" $ do
    it "gets a warning at a command, with its mode and the command that makes it private" $
      withHome $ \home -> do
        setFileMode (home </> ".hw") 0o755
        run <- hw home ["portfolios"] []
        unwrappedParagraphs (runErr run) `shouldBe` openToOthersIn (home </> ".hw") "755"

    it "gets no warning when its owner alone may open it" $
      withHome $ \home -> do
        setFileMode (home </> ".hw") 0o700
        run <- hw home ["portfolios"] []
        runErr run `shouldBe` ""

    it "gets the warning when its group alone may open it" $
      withHome $ \home -> do
        setFileMode (home </> ".hw") 0o750
        run <- hw home ["portfolios"] []
        unwrappedParagraphs (runErr run) `shouldBe` openToOthersIn (home </> ".hw") "750"

    -- chmod follows a link named on its command line
    it "gets the warning with its own path when it links to a directory others may open" $
      withHome $ \home -> do
        renameDirectory (home </> ".hw") (home </> "drive")
        setFileMode (home </> "drive") 0o755
        createDirectoryLink (home </> "drive") (home </> ".hw")
        run <- hw home ["portfolios"] []
        unwrappedParagraphs (runErr run) `shouldBe` openToOthersIn (home </> ".hw") "755"

-- | The groups of the commands in the help of the program, in their order,
-- as the manual has them
helpGroups :: [Text]
helpGroups = ["Wallets and portfolios", "Addresses", "Coins", "Payments", "Transactions", "Tags", "Sweeps", "Messages", "The wallet"]

-- | Check that each command refuses each option as one it does not have,
-- before it reads anything: hw exits with 1 and names the option. The
-- option comes right after the command, so that nothing else the command
-- misses is told first. The name of the command and of the option go with
-- the check, so that a failure tells which they were.
refusesOptions :: FilePath -> [String] -> [String] -> IO ()
refusesOptions home options commands =
  forM_ commands $ \command -> forM_ options $ \option -> do
    run <- hw home [command, option, "1"] []
    (command, option, runExit run) `shouldBe` (command, option, ExitFailure 1)
    (command, option, Text.isInfixOf (Text.pack ("Error: " <> option <> " is not an option of hw " <> command <> "\n")) (runErr run)) `shouldBe` (command, option, True)

-- A command given a private key in the place of something else, and the
-- refusal it prints
keyMistakes :: [(String, [String], Text)]
keyMistakes =
  [ ("label, as the address", ["label", key, "paper"], "(a private key, not shown) is not an address, a path or the id of a transaction"),
    ("show", ["show", key], "(a private key, not shown) is not a path, an address, a transaction or a coin"),
    ("newcontact, as the address", ["newcontact", key, "paper"], "(a private key, not shown) is not an address"),
    ("signmsg, as the address", ["signmsg", key, "message"], "(a private key, not shown) is not an address or a path"),
    ("tag, as what to tag", ["tag", key, "paper"], "(a private key, not shown) is not an address, a path or the id of a transaction"),
    ("tag, as the tag", ["tag", "/0/0", key], "\"(a private key, not shown)\" is too long: a tag has 32 characters at most"),
    ("deletetx, as the transaction", ["deletetx", key], "The hash (a private key, not shown) is not valid"),
    ("lockcoin, as the coin", ["lockcoin", key <> ":0"], "The coin (a private key, not shown):0 is not valid"),
    ("preparesweep --coin", ["preparesweep", "--coin", key <> ":0", "--sweep-to", "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "--fee-rate", "10"], "option --coin: The coin (a private key, not shown):0 is not valid"),
    ("addresses --after, in a listing", ["addresses", "--after", key], "(a private key, not shown) is not an address: --after takes the address of a row of the listing"),
    ("a command line with the key alone", [key], "\"(a private key, not shown)\" is not a command of hw")
  ]
  where
    key = "KwdMAjGmerYanjeui5SHS7JkmpZvVipYvB2LJGU1ZxJwYvP98617"

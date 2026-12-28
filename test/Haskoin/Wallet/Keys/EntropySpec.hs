{-# LANGUAGE OverloadedStrings #-}

-- | The entropy of a new mnemonic, as "Haskoin.Wallet.Keys.Entropy" makes it:
-- the bits of the dice rolls a user may add, the exclusive or that mixes
-- them into the entropy of the system, and that entropy and the check of
-- its source.
module Haskoin.Wallet.Keys.EntropySpec (spec) where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Bifunctor as Bifunctor
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word8)
import Haskoin.Wallet.Failure (Failure, failureSaying, failureText)
import Haskoin.Wallet.Keys.Entropy
import Haskoin.Wallet.TestUtils (expectRight, fixedSources, goodSample, inScratchDirectory, readingSystemMessage, systemSources)
import Numeric.Natural (Natural)
import System.Directory (createFileLink, doesPathExist)
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

spec :: Spec
spec = do
  diceSpec
  xorSpec
  mixSpec
  systemSpec
  checkSpec
  patternSpec
  newMnemonicSpec
  generateSpec

{- Fixtures -}

-- | Mnemonics of BIP39's official test vectors (vectors.json of
-- trezor/python-mnemonic), named by their first and last words. Their
-- entropies repeat a byte: 0x7f for the first, 0xff for the second.
legalYellow, zooWrong :: Text
legalYellow = "legal winner thank year wave sausage worth useful legal winner thank yellow"
zooWrong = "zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo wrong"

-- | Entropies of 16 bytes that repeat a byte: those of the two mnemonics
-- above, 0x7f and 0xff, and 0x80 and 0x00. Each byte of 0x7f xor 0x80 is
-- 0xff.
entropy7f, entropy80, entropyFf, entropy00 :: BS.ByteString
entropy7f = BS.replicate 16 0x7f
entropy80 = BS.replicate 16 0x80
entropyFf = BS.replicate 16 0xff
entropy00 = BS.replicate 16 0x00

-- | The sizes of entropy, in bytes, that a mnemonic can have
entropySizes :: [Int]
entropySizes = [16, 20, 24, 28, 32]

-- | Random bytes, read from /dev/random once, on 2026-10-26: 32 bytes
randomBytes32 :: BS.ByteString
randomBytes32 =
  BS.pack
    [ 0x8a,
      0x19,
      0x1f,
      0xe9,
      0x25,
      0x26,
      0x35,
      0x0a,
      0x2b,
      0x5d,
      0xe2,
      0xd4,
      0x3d,
      0x8d,
      0xdd,
      0x9f,
      0x6e,
      0xba,
      0xcf,
      0x30,
      0xd8,
      0x26,
      0x75,
      0x9f,
      0xc6,
      0xb5,
      0x7b,
      0xf5,
      0xf8,
      0x34,
      0x3b,
      0x08
    ]

{- The entropy of dice rolls -}

diceSpec :: Spec
diceSpec =
  describe "The entropy of dice rolls" $ do
    it "takes two bits from the faces 6, 1, 2 and 3, and one bit from the faces 4 and 5" $ do
      diceBits [6] `shouldBe` [False, False]
      diceBits [1] `shouldBe` [False, True]
      diceBits [2] `shouldBe` [True, False]
      diceBits [3] `shouldBe` [True, True]
      diceBits [4] `shouldBe` [False]
      diceBits [5] `shouldBe` [True]

    -- A die shows each face with the same chance. So the four faces of two
    -- bits must give each pair of bits once, and the two faces of one bit
    -- each bit once: then every bit is a zero or a one with the same chance.
    it "takes bits that are a zero or a one with the same chance" $ do
      sort (filter ((== 2) . length) (map (diceBits . pure) [1 .. 6]))
        `shouldBe` [[False, False], [False, True], [True, False], [True, True]]
      sort (filter ((== 1) . length) (map (diceBits . pure) [1 .. 6]))
        `shouldBe` [[False], [True]]

    it "takes the bits in the order of the rolls" $
      diceBits [6, 5, 1, 4] `shouldBe` [False, False, True, False, True, False]

    it "is not complete while the rolls give fewer bits than its bytes have" $ do
      diceEntropy 1 [5, 6, 6, 6] `shouldBe` Nothing
      diceEntropy 16 (replicate 63 6) `shouldBe` Nothing

    it "makes a byte of every eight bits, the first one the highest" $ do
      diceEntropy 1 [6, 6, 6, 6] `shouldBe` Just (BS.pack [0x00])
      diceEntropy 1 [6, 6, 6, 1] `shouldBe` Just (BS.pack [0x01])
      diceEntropy 1 [5, 6, 6, 6, 4] `shouldBe` Just (BS.pack [0x80])
      diceEntropy 1 [4, 5, 4, 5, 4, 5, 4, 5] `shouldBe` Just (BS.pack [0x55])
      diceEntropy 1 [3, 3, 3, 3] `shouldBe` Just (BS.pack [0xff])

    it "makes the bytes in the order of the rolls" $
      diceEntropy 2 [1, 1, 1, 1, 3, 3, 3, 3] `shouldBe` Just (BS.pack [0x55, 0xff])

    -- The last roll of 6 gives two zeros: the first ends the byte, the
    -- second is dropped
    it "drops the bits beyond its bytes" $ do
      diceEntropy 1 [3, 3, 3, 3, 1] `shouldBe` Just (BS.pack [0xff])
      diceEntropy 1 [3, 3, 3, 5, 6] `shouldBe` Just (BS.pack [0xfe])

    it "has the 16 bytes of a mnemonic of 12 words after 128 bits" $ do
      diceEntropy 16 (replicate 64 6) `shouldBe` Just entropy00
      diceEntropy 16 (replicate 128 5) `shouldBe` Just entropyFf

    it "has the 32 bytes of a mnemonic of 24 words after 256 bits" $ do
      diceEntropy 32 (replicate 127 6) `shouldBe` Nothing
      diceEntropy 32 (replicate 128 6) `shouldBe` Just (BS.replicate 32 0x00)

    -- hw reads the faces of a line before it takes any bit of them, so no
    -- command reaches this error
    it "stops the program for a face that no die has" $ do
      evaluate (diceBits [0]) `shouldThrow` errorCall "base6ToBool: a die has the faces 1 to 6 only"
      evaluate (diceBits [7]) `shouldThrow` errorCall "base6ToBool: a die has the faces 1 to 6 only"

{- The exclusive or of entropies -}

xorSpec :: Spec
xorSpec = do
  describe "The exclusive or of two entropies" $ do
    it "gives each bit the exclusive or of the two bits" $ do
      xorBytes (BS.pack [0x00]) (BS.pack [0x00]) `shouldBe` BS.pack [0x00]
      xorBytes (BS.pack [0x00]) (BS.pack [0xff]) `shouldBe` BS.pack [0xff]
      xorBytes (BS.pack [0xff]) (BS.pack [0x00]) `shouldBe` BS.pack [0xff]
      xorBytes (BS.pack [0xff]) (BS.pack [0xff]) `shouldBe` BS.pack [0x00]
      xorBytes (BS.pack [0xaa]) (BS.pack [0x55]) `shouldBe` BS.pack [0xff]

    it "goes byte by byte, in order" $ do
      xorBytes (BS.pack [0x55, 0xaa]) (BS.pack [0xaa, 0x55]) `shouldBe` BS.pack [0xff, 0xff]
      xorBytes (BS.pack [0x7a, 0x54]) (BS.pack [0xd3, 0x8e]) `shouldBe` BS.pack [0xa9, 0xda]

    -- Zipping entropies of different lengths would drop bytes, so the
    -- program stops: the callers check the lengths first
    it "stops the program for entropies of different lengths" $ do
      evaluate (xorBytes BS.empty (BS.pack [0x00])) `shouldThrow` errorCall "xorBytes: the entropies do not have the same length"
      evaluate (xorBytes (BS.pack [0x00]) BS.empty) `shouldThrow` errorCall "xorBytes: the entropies do not have the same length"
      evaluate (xorBytes (BS.pack [0x00, 0x00]) (BS.pack [0x00])) `shouldThrow` errorCall "xorBytes: the entropies do not have the same length"
      evaluate (xorBytes (BS.pack [0x00]) (BS.pack [0x00, 0x00])) `shouldThrow` errorCall "xorBytes: the entropies do not have the same length"

{- Dice rolls mixed into the entropy of the system -}

-- | The refusal of dice that do not cover the entropy, byte for byte
diceShort :: Either String a
diceShort = Left "The dice rolls did not give as many bytes as the entropy of the system"

mixSpec :: Spec
mixSpec =
  describe "Dice rolls mixed into the entropy of the system" $ do
    it "leave the values of the system as they are when there are none" $
      mixDice Nothing [BS.pack [0x10, 0x20], BS.pack [0x40]] `shouldBe` Right [BS.pack [0x10, 0x20], BS.pack [0x40]]

    it "go into one value by exclusive or, byte by byte" $
      mixDice (Just (BS.pack [0x01, 0x02])) [BS.pack [0x10, 0x20]] `shouldBe` Right [BS.pack [0x11, 0x22]]

    -- The first two bytes of the dice go into the first value, the third
    -- into the second: 0x10 xor 0x01, 0x20 xor 0x02, then 0x40 xor 0x04
    it "go into several values a piece into each, in order, each byte once" $
      mixDice (Just (BS.pack [0x01, 0x02, 0x04])) [BS.pack [0x10, 0x20], BS.pack [0x40]]
        `shouldBe` Right [BS.pack [0x11, 0x22], BS.pack [0x44]]

    -- Dice for the first value alone would have to go into the second a
    -- second time, as a one-time pad never does
    it "are refused when they have fewer bytes than the values together" $
      mixDice (Just (BS.pack [0x01, 0x02])) [BS.pack [0x10, 0x20], BS.pack [0x40]] `shouldBe` diceShort

    it "are refused when they have more bytes than the values together" $
      mixDice (Just (BS.pack [0x01, 0x02, 0x04, 0x08])) [BS.pack [0x10, 0x20], BS.pack [0x40]] `shouldBe` diceShort

{- The entropy of the system -}

-- | A test that needs a device of the machine, pending where there is none
withDevice :: FilePath -> Expectation -> Expectation
withDevice path test = do
  exists <- doesPathExist path
  if exists then test else pendingWith ("This machine has no " <> path)

-- | The source of entropy read at a path, and the number of its bytes
readAt :: FilePath -> Natural -> IO (Either Failure (Text, Int))
readAt path bytes = fmap (fmap BS.length) <$> runExceptT (entropyAt path bytes)

-- | The refusal of what is not a device at a path
notDevice :: FilePath -> Either Failure a
notDevice path = Left . failureSaying $ path <> " is not a device, so hw does not read it: check this machine before you make a mnemonic on it"

systemSpec :: Spec
systemSpec = do
  describe "The entropy of the system" $ do
    it "has the number of bytes asked for" $
      forM_ entropySizes $ \bytes ->
        (fmap (BS.length . snd) <$> runExceptT (systemEntropy (fromIntegral bytes))) `shouldReturn` Right bytes

    -- Two readings of the same 32 bytes: one chance in 2^256
    it "is new at every reading" $ do
      (_, first) <- expectRight . Bifunctor.first failureText =<< runExceptT (systemEntropy 32)
      (_, second) <- expectRight . Bifunctor.first failureText =<< runExceptT (systemEntropy 32)
      first `shouldNotBe` second

    it "comes from /dev/random where the machine has it" $
      withDevice "/dev/random" $
        (fmap fst <$> runExceptT (systemEntropy 16)) `shouldReturn` Right "/dev/random"

  describe "Entropy read at a path" $ do
    it "comes from the device there" $
      withDevice "/dev/random" $
        readAt "/dev/random" 16 `shouldReturn` Right ("/dev/random", 16)

    it "comes from the entropy package when nothing is there" $
      inScratchDirectory $ \dir ->
        readAt (dir </> "random") 16 `shouldReturn` Right ("System.Entropy.getEntropy", 16)

    -- As a container may set up its /dev/random
    it "comes from the device a link points to, named by the link" $
      withDevice "/dev/random" $
        inScratchDirectory $ \dir -> do
          let link = dir </> "random"
          createFileLink "/dev/random" link
          readAt link 16 `shouldReturn` Right (Text.pack link, 16)

    -- As a container or a chroot may have one at /dev/random: hw read it
    -- before, and gave every mnemonic its bytes
    it "is refused from a plain file" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "random"
        BS.writeFile file (BS.pack [0x00 .. 0x3f])
        readAt file 16 `shouldReturn` notDevice file

    it "is refused from a directory" $
      inScratchDirectory $ \dir ->
        readAt dir 16 `shouldReturn` notDevice dir

    -- A machine whose /dev/random points to nothing needs a look, as one
    -- with a plain file there: hw does not fall back to the package quietly
    it "is refused from a link to nothing, rather than taken from the package" $
      inScratchDirectory $ \dir -> do
        let link = dir </> "random"
        createFileLink (dir </> "nothing") link
        readAt link 16 `shouldReturn` Left (failureSaying (link <> " is a link to nothing, so hw does not read it: check this machine before you make a mnemonic on it"))

    -- /dev/null is a device, but it ends at once
    it "is refused from a device that gives fewer bytes than asked for" $
      withDevice "/dev/null" $
        readAt "/dev/null" 16 `shouldReturn` Left "The operating system gave 0 bytes of entropy, not 16"

    -- /dev/zero is a device that gives zeros only. The bytes of a mnemonic
    -- are taken as they come: refusing some of them would take from the
    -- entropy of all of them. The source is checked apart, on a sample.
    it "takes the bytes of a device as they come, zeros included: the source is checked apart" $
      withDevice "/dev/zero" $
        readAt "/dev/zero" 16 `shouldReturn` Right ("/dev/zero", 16)

{- The check of a source -}

-- | The refusal of a source that gave bytes with a pattern
patterned :: String
patterned = "The operating system gave bytes with a pattern that random bytes about never have: its entropy is broken"

-- | A source that gives the given bytes, whatever the number asked, and
-- notes the number asked
sourceOf :: IORef [Natural] -> BS.ByteString -> Natural -> ExceptT Failure IO (Text, BS.ByteString)
sourceOf asked bytes n = liftIO (modifyIORef asked (<> [n])) >> return ("given", bytes)

checkSpec :: Spec
checkSpec =
  describe "The check of a source of entropy" $ do
    it "reads a sample of 64 bytes, which it throws away" $ do
      asked <- newIORef []
      runExceptT (checkSource (sourceOf asked goodSample)) `shouldReturn` Right ()
      readIORef asked `shouldReturn` [64]

    it "refuses a source whose bytes have a pattern" $ do
      asked <- newIORef []
      runExceptT (checkSource (sourceOf asked (BS.replicate 64 0x00))) `shouldReturn` Left (failureSaying patterned)
      runExceptT (checkSource (sourceOf asked (BS.pack [0x00 .. 0x3f]))) `shouldReturn` Left (failureSaying patterned)

    it "takes the device /dev/random" $
      withDevice "/dev/random" $
        runExceptT (checkSource (entropyAt "/dev/random")) `shouldReturn` Right ()

    it "refuses the device /dev/zero" $
      withDevice "/dev/zero" $
        runExceptT (checkSource (entropyAt "/dev/zero")) `shouldReturn` Left (failureSaying patterned)

    it "fails as the source fails" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "random"
        BS.writeFile file (BS.pack [0x00 .. 0x3f])
        runExceptT (checkSource (entropyAt file)) `shouldReturn` notDevice file

{- Patterns in bytes -}

-- | The first of nine different bytes, each twice in a row
doubled :: Int -> BS.ByteString
doubled n = BS.pack $ concatMap (\b -> [b, b]) (take n [0x3a, 0x91, 0xc4, 0x0e, 0x7b, 0xe2, 0x58, 0xd6, 0xa7])

-- | 54 different bytes, in the order the good sample gives them, with one
-- more at the end
distinctBytes :: [Word8]
distinctBytes =
  [ 0x5d,
    0x51,
    0x10,
    0x86,
    0xbe,
    0x8b,
    0xbf,
    0x2f,
    0xa3,
    0x2c,
    0xdf,
    0x3d,
    0x16,
    0x77,
    0x94,
    0x68,
    0xa6,
    0x1a,
    0x1b,
    0x48,
    0x20,
    0x21,
    0x40,
    0x18,
    0xc8,
    0x8f,
    0x8e,
    0x19,
    0xd1,
    0xe5,
    0xda,
    0x22,
    0x2e,
    0xd6,
    0x6a,
    0xe3,
    0x98,
    0x41,
    0xef,
    0x9b,
    0x01,
    0x6d,
    0x9e,
    0x49,
    0x83,
    0xf4,
    0xe0,
    0xec,
    0xcc,
    0xc9,
    0x4d,
    0x1c,
    0x4f,
    0x02
  ]

-- | 64 bytes: the first n of the different bytes each twice in a row, then
-- the next ones once, so that exactly n of the 63 bytes repeat the one
-- before
repeating :: Int -> BS.ByteString
repeating n = BS.pack (concatMap (\b -> [b, b]) (take n distinctBytes) <> take (64 - 2 * n) (drop n distinctBytes))

-- | The good sample with the byte 0x11 put in the given places
withByteAt :: [Int] -> BS.ByteString
withByteAt places = BS.pack [if i `elem` places then 0x11 else b | (i, b) <- zip [0 :: Int ..] (BS.unpack goodSample)]

-- | Bytes each chosen from the 256 with the same chance. The arbitrary
-- bytes of QuickCheck favour small values, and random bytes do not.
uniformBytes :: Int -> Gen BS.ByteString
uniformBytes size = BS.pack <$> vectorOf size (chooseEnum (0, 255))

patternSpec :: Spec
patternSpec = do
  -- A rule guesses each byte from the ones before, right by chance once in
  -- 256 times for random bytes. In the sample of 64 bytes hw checks, 11
  -- right guesses of the 63 a rule makes are too many, as one byte in 12
  -- of the 64 places. In 16 bytes, 8 of 15 and 9 of 16 are.
  describe "Bytes with a pattern" $ do
    it "are one byte over and over" $ do
      hasPattern (BS.replicate 64 0x00) `shouldBe` True
      hasPattern entropy00 `shouldBe` True
      hasPattern entropyFf `shouldBe` True

    it "are one byte following another over and over" $ do
      hasPattern (BS.pack [0x04, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]) `shouldBe` True
      hasPattern (BS.pack [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01]) `shouldBe` True

    it "count up or down, by any step" $ do
      hasPattern (BS.pack [0x00 .. 0x3f]) `shouldBe` True
      hasPattern (BS.pack [0x00, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0a, 0x0b, 0x0c, 0x0d, 0x0e, 0x0f]) `shouldBe` True
      hasPattern (BS.pack [0x0f, 0x0e, 0x0d, 0x0c, 0x0b, 0x0a, 0x09, 0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01, 0x00]) `shouldBe` True
      hasPattern (BS.pack [0x00, 0x05, 0x0a, 0x0f, 0x14, 0x19, 0x1e, 0x23, 0x28, 0x2d, 0x32, 0x37, 0x3c, 0x41, 0x46, 0x4b]) `shouldBe` True

    it "count past 0xff, back from 0x00" $
      hasPattern (BS.pack [0xf8, 0xf9, 0xfa, 0xfb, 0xfc, 0xfd, 0xfe, 0xff, 0x00, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07]) `shouldBe` True

    it "count in words of several bytes" $ do
      hasPattern (BS.pack [0x00, 0x00, 0x00, 0x01, 0x00, 0x02, 0x00, 0x03, 0x00, 0x04, 0x00, 0x05, 0x00, 0x06, 0x00, 0x07]) `shouldBe` True
      hasPattern (BS.pack [0x01, 0x00, 0x00, 0x00, 0x02, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00, 0x00, 0x04, 0x00, 0x00, 0x00]) `shouldBe` True

    it "repeat a pattern" $ do
      hasPattern (C8.pack "passwordpassword") `shouldBe` True
      hasPattern (BS.pack [0xa7, 0x3c, 0x91, 0x0e, 0xa7, 0x3c, 0x91, 0x0e, 0xa7, 0x3c, 0x91, 0x0e, 0xa7, 0x3c, 0x91, 0x0e]) `shouldBe` True

    it "have one byte in most of their places" $
      hasPattern (BS.pack [0x00, 0x7a, 0x00, 0x00, 0x3c, 0x00, 0x91, 0x00, 0x00, 0xe4, 0x00, 0x5b, 0x00, 0x00, 0xc8, 0x00]) `shouldBe` True

    -- As a source stuck on two values gives: 43 zeros and 21 of 0xff
    it "have two values only, in 64 bytes" $
      hasPattern (BS.concat (replicate 21 (BS.pack [0x00, 0xff, 0x00])) <> BS.pack [0x00]) `shouldBe` True

    -- Random bytes have a byte doubled 11 times in 64 once in 2^45 times
    -- with the 13 tests; 10 times, once in 2^39.7: short of the 2^40 of a
    -- refusal
    it "repeat the byte before 11 times in 64 bytes, but not 10" $ do
      hasPattern (repeating 11) `shouldBe` True
      hasPattern (repeating 10) `shouldBe` False

    -- One byte in 12 of 64 places: once in 2^43 times with the 13 tests;
    -- in 11 places, once in 2^37
    it "have one byte in 12 of 64 places, but not 11" $ do
      hasPattern (withByteAt [1, 5, 9, 14, 20, 27, 33, 38, 44, 51, 57, 62]) `shouldBe` True
      hasPattern (withByteAt [1, 5, 9, 14, 20, 27, 33, 38, 44, 51, 57]) `shouldBe` False

    -- One byte in 9 of 16 places: once in 2^47 times with the 13 tests;
    -- in 8 places, once in 2^38.7
    it "have one byte in 9 of 16 places, but not 8" $ do
      hasPattern (BS.pack [0x00, 0x7a, 0x00, 0x00, 0x3c, 0x00, 0x91, 0xe4, 0x00, 0x5b, 0x00, 0x26, 0x00, 0x00, 0xc8, 0x00]) `shouldBe` True
      hasPattern (BS.pack [0x00, 0x7a, 0x91, 0x00, 0x3c, 0x00, 0x00, 0xe4, 0xb0, 0x5b, 0x00, 0x26, 0x00, 0x00, 0xc8, 0x00]) `shouldBe` False

    -- Each byte doubled: 8 of the 15 guesses of the byte before are right,
    -- once in 2^47.7 times with the 13 tests; 7 of them, once in 2^39.7
    it "repeat the byte before 8 times in 16 bytes, but not 7" $ do
      hasPattern (BS.pack [0x3a, 0x3a, 0x91, 0x91, 0xc4, 0xc4, 0x0e, 0x0e, 0x7b, 0x7b, 0xe2, 0xe2, 0x58, 0x58, 0xd6, 0xd6]) `shouldBe` True
      hasPattern (BS.pack [0x3a, 0x3a, 0x91, 0x91, 0xc4, 0xc4, 0x0e, 0x0e, 0x7b, 0x7b, 0xe2, 0xe2, 0x58, 0x58, 0xd6, 0x17]) `shouldBe` False

    -- In 32 bytes a rule makes 31 guesses: 9 right ones come once in 2^44
    -- times with the 13 tests, 8 once in 2^37.5
    it "repeat the byte before 9 times in 32 bytes, but not 8" $ do
      hasPattern (doubled 9 <> BS.pack [0x3c, 0x19, 0xf0, 0x65, 0x2d, 0x8b, 0x47, 0xb3, 0x5e, 0x70, 0xc9, 0x12, 0xed, 0x84]) `shouldBe` True
      hasPattern (doubled 8 <> BS.pack [0xa7, 0x3c, 0x19, 0xf0, 0x65, 0x2d, 0x8b, 0x47, 0xb3, 0x5e, 0x70, 0xc9, 0x12, 0xed, 0x84, 0x4f]) `shouldBe` False

    -- The pattern of 8 bytes repeats 7 of them: random bytes do so once in
    -- 2^53 times, once in 2^49 with the 13 tests. With 6 of them, once in
    -- 2^43 times, but once in 2^39.5 with the 13 tests: short of the 2^40
    -- of a refusal.
    it "repeat 7 of the 8 bytes before, but not 6" $ do
      hasPattern (BS.pack [0x3a, 0x91, 0xc4, 0x0e, 0x7b, 0xe2, 0x58, 0xd6, 0x3a, 0x91, 0xc4, 0x0e, 0x7b, 0xe2, 0x58, 0x17]) `shouldBe` True
      hasPattern (BS.pack [0x3a, 0x91, 0xc4, 0x0e, 0x7b, 0xe2, 0x58, 0xd6, 0x3a, 0x91, 0xc4, 0x0e, 0x7b, 0xe2, 0xa5, 0x17]) `shouldBe` False

  describe "Random bytes" $ do
    it "have no pattern" $ do
      hasPattern goodSample `shouldBe` False
      hasPattern randomBytes32 `shouldBe` False
      hasPattern (BS.pack [0x8b, 0x8d, 0x1e, 0x7b, 0x36, 0x6f, 0xaf, 0xbe, 0xc9, 0xe4, 0x56, 0xdd, 0x26, 0xeb, 0xf9, 0x09]) `shouldBe` False

    -- One byte twice in a row, and one byte three times: random bytes have
    -- such coincidences often
    it "have no pattern with the coincidences random bytes have" $
      hasPattern (BS.pack [0x3a, 0x3a, 0xc1, 0x7f, 0x08, 0xe2, 0x5d, 0x91, 0xc1, 0x4b, 0x07, 0xc1, 0xee, 0x26, 0xb0, 0x19]) `shouldBe` False

    -- Each byte chosen from the 256 with the same chance; a false alarm
    -- comes once in 2^40 times or less
    modifyMaxSuccess (const 1000) $
      prop "have no pattern, whatever their size" $
        forAll (elements (64 : entropySizes) >>= uniformBytes) $ \bytes ->
          hasPattern bytes `shouldBe` False

{- A new mnemonic from its entropies -}

newMnemonicSpec :: Spec
newMnemonicSpec =
  describe "A new mnemonic from the entropies hw gathered" $ do
    it "is the mnemonic of the entropy of the system without dice rolls" $
      newMnemonic entropy7f Nothing `shouldBe` Right legalYellow

    -- Each byte of 0x7f xor 0x80 is 0xff
    it "mixes the entropy of the dice rolls with the system's by exclusive or" $
      newMnemonic entropy7f (Just entropy80) `shouldBe` Right zooWrong

    it "is refused when the dice rolls do not give as many bytes as the entropy" $ do
      newMnemonic entropy7f (Just (BS.replicate 15 0x80)) `shouldBe` diceShort
      newMnemonic entropy7f (Just (entropy80 <> entropyFf)) `shouldBe` diceShort

    it "is refused for a size of entropy that no mnemonic has, with its size" $
      newMnemonic (BS.replicate 15 0x7f) Nothing `shouldBe` Left "A mnemonic has 16, 20, 24, 28 or 32 bytes of entropy, not 15"

{- Generating a mnemonic -}

-- | A new mnemonic of fixed entropies and dice, with the log of what the
-- sources said and did
fromFixed :: [BS.ByteString] -> Maybe BS.ByteString -> Natural -> IO (Either Failure (Text, Text), [String])
fromFixed entropies diceM bytes = do
  logged <- newIORef []
  sources <- fixedSources logged entropies diceM
  result <- runExceptT (genMnemonic sources bytes)
  (,) result <$> readIORef logged

-- | A new mnemonic of the entropy of the system, without dice rolls
generated :: Int -> IO Text
generated bytes = snd <$> (expectRight . Bifunctor.first failureText =<< runExceptT (genMnemonic systemSources (fromIntegral bytes)))

generateSpec :: Spec
generateSpec =
  describe "A new mnemonic" $ do
    it "has 12, 15, 18, 21 or 24 words for 16, 20, 24, 28 or 32 bytes of entropy" $
      forM_ (zip entropySizes [12, 15, 18, 21, 24]) $ \(bytes, wordCount) -> do
        mnem <- generated bytes
        length (Text.words mnem) `shouldBe` wordCount

    -- BIP39 has three words for every four bytes
    it "is known to have 12 words for 16 bytes and 24 for 32, before it is made" $
      (mnemonicWordCount 16, mnemonicWordCount 32) `shouldBe` (Right 12, Right 24)

    it "has no number of words for an entropy that no mnemonic has" $
      mnemonicWordCount 17 `shouldBe` Left "A mnemonic has 16, 20, 24, 28 or 32 bytes of entropy, not 17"

    -- Two mnemonics of the same 16 random bytes: one chance in 2^128
    it "is new every time" $ do
      first <- generated 16
      second <- generated 16
      first `shouldNotBe` second

    -- hw shows the source with the mnemonic
    it "names the source of its entropy, /dev/random where the machine has it" $
      withDevice "/dev/random" $ do
        (source, _) <- expectRight . Bifunctor.first failureText =<< runExceptT (genMnemonic systemSources 16)
        source `shouldBe` "/dev/random"

    it "names the entropy package as its source where the device is missing" $
      inScratchDirectory $ \dir -> do
        (source, _) <- expectRight . Bifunctor.first failureText =<< runExceptT (genMnemonic systemSources {readSystem = entropyAt (dir </> "random")} 16)
        source `shouldBe` "System.Entropy.getEntropy"

    -- The sources are fixed, so the whole way from them to the mnemonic is
    -- pinned: the sample is checked and thrown away, then the system 0x7f x
    -- 16 xor the dice 0x80 x 16 is 0xff x 16
    it "is the mnemonic of the entropy read after the sample, mixed with the dice rolls" $
      fromFixed [goodSample, entropy7f] (Just entropy80) 16
        `shouldReturn` (Right ("fixed and rolls of a die", zooWrong), [readingSystemMessage, "system 64", "system 16", "dice 16"])

    it "is the mnemonic of the entropy of the system alone without dice" $
      fromFixed [goodSample, entropy7f] Nothing 16
        `shouldReturn` (Right ("fixed", legalYellow), [readingSystemMessage, "system 64", "system 16"])

    it "asks for the dice rolls of its number of bytes" $ do
      asked <- newIORef []
      let rolls bytes = liftIO (modifyIORef asked (<> [bytes])) >> return (BS.replicate (fromIntegral bytes) 0x80)
      _ <- expectRight . Bifunctor.first failureText =<< runExceptT (genMnemonic systemSources {askDice = Just rolls} 24)
      readIORef asked `shouldReturn` [24]

    -- The source is checked on a sample that goes into nothing: the
    -- mnemonic is not made of it, and a bad sample stops hw before it
    -- reads the entropy
    it "is not made when the sample of the source has a pattern" $
      fromFixed [BS.replicate 64 0x00, entropy7f] Nothing 16
        `shouldReturn` (Left (failureSaying patterned), [readingSystemMessage, "system 64"])

    it "is not made when the dice rolls are cancelled" $
      runExceptT (genMnemonic systemSources {askDice = Just (\_ -> throwError "Cancelled: the input ended before the answer")} 16)
        `shouldReturn` Left "Cancelled: the input ended before the answer"

    -- The system gives its bytes before it sees a roll, so it cannot choose
    -- them to cancel the rolls; and a source that fails fails before the
    -- user rolls a die
    it "reads the entropy of the system before it asks for the dice rolls, and tells the user first" $
      inScratchDirectory $ \dir -> do
        let file = dir </> "random"
        BS.writeFile file (BS.pack [0x00 .. 0x3f])
        logged <- newIORef []
        sources <- fixedSources logged [] (Just entropy80)
        runExceptT (genMnemonic sources {readSystem = entropyAt file} 16) `shouldReturn` notDevice file
        readIORef logged `shouldReturn` [readingSystemMessage]

    it "is refused for another size of entropy, before any read or dice roll" $
      forM_ [12, 17, 36] $ \bytes ->
        fromFixed [goodSample, entropy7f] (Just entropy80) bytes
          `shouldReturn` (Left (failureSaying ("A mnemonic has 16, 20, 24, 28 or 32 bytes of entropy, not " <> show bytes)), [])

{-# LANGUAGE OverloadedRecordDot #-}

-- | The version, the lock time and the input sequences of a transaction:
-- those that hw writes, and what those of any transaction mean.
--
-- hw sets them as Bitcoin Core and Electrum set theirs, so that a
-- transaction of hw looks like one of theirs.
--
-- The lock time is the height of the best block the wallet knows. It keeps
-- the transaction out of every block below that height, so a miner cannot
-- take its fee by mining it into a fork of the chain ("fee sniping"). One
-- time in ten, the lock time is up to 99 blocks lower. The time between
-- preparing a transaction and sending it, long when it is signed offline,
-- then does not show in the gap between its lock time and its block. A
-- wallet behind the chain, whose best block was mined more than eight
-- hours ago, writes a lock time of 0 instead, as Core and Electrum do: a
-- stale height would single it out.
--
-- A lock time of 'lockTimeThreshold' or more is a time, and no longer a
-- height. hw never writes one: the store that would report a best block
-- that high is refused ("Haskoin.Wallet.Store"), so the height that hw
-- takes as a lock time is always below it.
--
-- A lock time applies only when the sequence of an input is below the
-- final 0xffffffff. On Bitcoin, 0xfffffffd also marks the transaction
-- replaceable (BIP 125). Bitcoin Cash replaces no transaction, and its
-- wallets write 0xfffffffe, the highest sequence that is not final.
-- Version 2 is what all those wallets write. It matters only to the
-- relative lock times of BIP 68, which both sequences turn off.
--
-- A transaction that hw did not write can hold any sequence. A file to
-- sign is one, and its author chooses when the network takes the payment:
-- a lock time that no sequence lets apply waits for nothing
-- ('lockTimeApplies'), and a low sequence is a lock of its own, on the age
-- of the coin ('relativeLock'). A view says both before the user signs
-- ("Haskoin.Wallet.Cli.PrettyPrinter.Transaction"). hw reads the rules
-- of the chain here, and not those of a node: which versions a node
-- relays is its policy, which changes from one release to the next, so hw
-- refuses no version, and the node that refuses one says so.
module Haskoin.Wallet.Tx.LockTime
  ( txVersion,
    inputSequence,
    withHeader,
    lockTimeFor,
    lockTimeDate,
    staleAfter,
    isStale,
    lockTimeApplies,
    CoinAge (..),
    relativeLock,
    longestLocks,
  )
where

import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word32)
import Haskoin
import Haskoin.Wallet.Network (NetworkRecord)
import Numeric.Natural (Natural)
import System.Random (RandomGen, uniformR)

-- | The version of every transaction hw builds
txVersion :: Word32
txVersion = 2

-- | The sequence of every input of the transactions hw builds: on Bitcoin,
-- 0xfffffffd, which marks the transaction replaceable (BIP 125); on Bitcoin
-- Cash, 0xfffffffe, which does not. Both let the lock time apply.
inputSequence :: (NetworkRecord net) => net -> Word32
inputSequence net
  | net.chain == Bitcoin = 0xfffffffd
  | otherwise = 0xfffffffe

-- | The transaction with the version, the lock time and the sequences of
-- hw, everything else kept: the builder of haskoin writes version 1, final
-- sequences and no lock time
withHeader :: Network n -> Word32 -> Tx n -> Tx n
withHeader net lockTime (Tx _ inputs outputs witness _) =
  Tx txVersion [TxIn input.outpoint input.script (Sequence (inputSequence net)) | input <- inputs] outputs witness (LockTime lockTime)

-- | The lock time of a new transaction, drawn from the height of the best
-- block: the height itself, or one time in ten a height up to 99 blocks
-- below it, never below 0, as Electrum draws it. Without a height, 0.
lockTimeFor :: (RandomGen g) => Maybe BlockHeight -> g -> (Word32, g)
lockTimeFor Nothing gen = (0, gen)
lockTimeFor (Just height) gen
  | draw == 0 = let (back, gen'') = uniformR (0, 99) gen' in (height - min height back, gen'')
  | otherwise = (height, gen')
  where
    (draw, gen') = uniformR (0 :: Int, 9) gen

-- | The time a lock time waits for, when it is a time ('lockTimeThreshold'),
-- and Nothing when it is the height of a block
lockTimeDate :: Word32 -> Maybe UTCTime
lockTimeDate lockTime
  | lockTime >= lockTimeThreshold = Just (posixSecondsToUTCTime (fromIntegral lockTime))
  | otherwise = Nothing

-- | How old the best block may be before the wallet counts as behind the
-- chain: eight hours, as in Bitcoin Core and Electrum
staleAfter :: NominalDiffTime
staleAfter = 8 * 60 * 60

-- | Whether the wallet is behind the chain at the time given: its best
-- block was mined, by its header, more than 'staleAfter' before, or at a
-- time the wallet does not know
isStale :: UTCTime -> Maybe Word32 -> Bool
isStale _ Nothing = True
isStale now (Just blockTime) = addUTCTime staleAfter (posixSecondsToUTCTime (fromIntegral blockTime)) < now

-- | Whether the lock time of a transaction with these input sequences
-- applies: one of them is below the final 0xffffffff. With every input
-- final, the network takes the transaction at once, whatever its lock
-- time says (@IsFinalTx@ of Bitcoin Core).
lockTimeApplies :: [Word32] -> Bool
lockTimeApplies = any (/= maxBound)

-- | How old a coin must be before the network takes a transaction that
-- spends it with a relative lock (BIP 68)
data CoinAge
  = -- | The coin has this many confirmations
    Confirmations !Natural
  | -- | The coin was confirmed this many seconds ago. The chain counts
    -- from the median time of the blocks before the coin's, so the
    -- seconds are near the truth and not exact.
    ConfirmedFor !Natural
  deriving (Eq, Ord, Show)

-- | The relative lock that an input sequence puts on a transaction of the
-- version given, if any (BIP 68, on Bitcoin and on Bitcoin Cash).
--
-- Version 1 has none. Bit 31 of a sequence turns the lock off: it is set
-- in the three sequences that wallets write, 0xffffffff, 0xfffffffe and
-- 0xfffffffd. Otherwise the low 16 bits count blocks, or units of 512
-- seconds when bit 22 is set ('relativeLockView' reads the bits). A count
-- of 0 waits for nothing.
relativeLock :: Word32 -> Word32 -> Maybe CoinAge
relativeLock version inputSeq
  | version < 2 = Nothing
  | otherwise = case relativeLockView (Sequence inputSeq) of
      RelativeBlocks units | units > 0 -> Just (Confirmations (fromIntegral units))
      RelativeTime units | units > 0 -> Just (ConfirmedFor (512 * fromIntegral units))
      _ -> Nothing

-- | The longest relative locks of a transaction of the version given
-- with these input sequences: the highest count of confirmations, then
-- the longest time, each when an input has such a lock. The transaction
-- waits for every lock, so the longest of each sort says how long. The
-- two sorts do not compare: one counts blocks and the other seconds.
longestLocks :: Word32 -> [Word32] -> [CoinAge]
longestLocks version sequences =
  [maximum counts | not (null counts)] <> [maximum times | not (null times)]
  where
    locks = [lock | Just lock <- relativeLock version <$> sequences]
    counts = [lock | lock@(Confirmations _) <- locks]
    times = [lock | lock@(ConfirmedFor _) <- locks]

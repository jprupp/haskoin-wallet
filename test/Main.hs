-- | The test suite: the specs that hspec-discover finds ("Spec").
--
-- Every example is @parallel@: hspec runs as many at once as @--jobs@ says.
-- The default is one, so that a run without the option runs one example at a
-- time, as each process of @haskell-dev@'s split does. An example must then
-- change nothing that belongs to the whole process, such as its environment,
-- its working directory, its encoding or its standard output: the @hw@ it runs
-- takes those from its own command. Each has its own folders, and the ports
-- that the system or testbed gives it. The one thing that all share is the
-- port of the indexer of btcreg, which hw fixes: a run of that indexer holds
-- it under a lock ("Haskoin.Wallet.IndexerUtils").
--
-- No example passes or fails by how fast it ran: a limit of time only ends a
-- hang ('Haskoin.Wallet.TestUtils.unlessHung').
--
-- The umask is set here once, to 022, that of most systems, under which every
-- user can read a new file. The tests of what hw keeps private rest on it.
module Main (main) where

import Spec (spec)
import System.Posix.Files (setFileCreationMask)
import Test.Hspec (parallel)
import Test.Hspec.Runner (Config (..), defaultConfig, hspecWith)

main :: IO ()
main = do
  _ <- setFileCreationMask 0o022
  hspecWith defaultConfig {configConcurrentJobs = Just 1} (parallel spec)

{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where a command works: the accounts and the pools of a portfolio that it
-- covers, and what it keeps of the things the user named.
--
-- A command works in the active portfolio, which the database keeps and
-- switch changes, or in the portfolio that a program names for it with
-- --in-wallet and --in-portfolio. A command asks which one once, before
-- anything else ('workplaceOf'), and hands the answer to what it calls:
-- nothing else reads the active portfolio for it. Inside the portfolio,
-- --network names what the portfolio holds on
-- one network, its pool, and --type one of the two accounts of the pool. A
-- listing covers the whole portfolio unless these options narrow it
-- ('listedAccounts', 'listedPools').
--
-- Some commands find their portfolio by themselves, from what they are
-- given: a transaction, a coin, an address, the destinations of a sweep.
-- When several portfolios are candidates, the active one is taken when it
-- is one of them; otherwise the refusal names them, for the user to switch
-- to the one to use ('poolAmong'). Their answers carry the active
-- portfolio, so that the screen says when the portfolio shown is another
-- one, whose paths and labels the user might take for those of the active
-- one ("Haskoin.Wallet.Cli.Response").
--
-- With a portfolio named, such a command keeps to it. What it is given
-- must be of that portfolio, or the command refuses with nothing changed
-- and the reason 'Haskoin.Wallet.Failure.NotInPortfolio' ('notInNamed', 'heldAt'): an
-- address or a coin of another portfolio, a contact, something that no
-- wallet has. The program that named the portfolio showed it to its user,
-- and a command that worked elsewhere would do what the user did not see.
--
-- A portfolio has accounts on eight networks, and the configuration lists
-- those hw shows ("Haskoin.Wallet.Config"). The others are hidden, not
-- disabled. sync and recover work on every network, and everything else
-- keeps to the shown networks. A listing has no section for a hidden
-- network, and an answer no line. A command that looks for what the user
-- named looks on the shown networks, so that a hidden network is never one
-- of several to tell apart with --network. What the wallet has on hidden
-- networks alone is refused, with the command that shows its network
-- ('shownAmong'): answering that the wallet does not have it would be
-- untrue. A --network that names a hidden network is refused before the
-- command runs ('Haskoin.Wallet.Commands.refusedNetwork').
module Haskoin.Wallet.Commands.Scope
  ( workplaceOf,
    workPortfolioOf,
    notInNamed,
    heldAt,
    ofWorkplace,
    unknownAt,
    listedAccounts,
    shownAmong,
    byNetwork,
    poolAmong,
    listedPools,
  )
where

import Control.Monad.Except (ExceptT (..), throwError)
import Control.Monad.Trans.Class (lift)
import Data.Foldable (for_)
import Data.List (nub)
import Haskoin.Wallet.Config
import Haskoin.Wallet.Database
import Haskoin.Wallet.Database.Account
import Haskoin.Wallet.Database.PendingTx
import Haskoin.Wallet.Database.Portfolio
import Haskoin.Wallet.Failure (Failure, failBecause, failWith, failureBecause, failureSaying, orFail)
import qualified Haskoin.Wallet.Failure as Reason (Reason (..))
import Haskoin.Wallet.Keys
import Haskoin.Wallet.Network (AnyNetwork, On (..), onNetwork)

-- | Where the command works: in the portfolio its command line names
-- ('configInPortfolio'), or else in the active one. A command calls this
-- first, before any question, any secret and any change, in the
-- transaction it works in: what it then does is in the portfolio that
-- the database had at that time, whatever a terminal switches to or
-- deletes meanwhile. A portfolio named that the database does not have
-- is refused here ('Haskoin.Wallet.Failure.UnknownPortfolio').
workplaceOf :: Config -> ExceptT Failure (DB IO) Workplace
workplaceOf cfg = workplace cfg.configInPortfolio

-- | The portfolio the command works in, for a command that needs one:
-- the one that 'workplaceOf' gives, or the refusal of a database without
-- any portfolio
workPortfolioOf :: Config -> ExceptT Failure (DB IO) Portfolio
workPortfolioOf cfg = requireWorkPortfolio =<< workplaceOf cfg

-- | The refusal of what a portfolio named by a program does not have,
-- with the reason a program reads ('Haskoin.Wallet.Failure.NotInPortfolio'). The first
-- text says what was named, as in "The address 1Abc": the sentence says
-- it is not in the portfolio. The second says where it is, when hw
-- knows, as in "it is in portfolio1 of wallet0".
notInNamed :: Portfolio -> String -> Maybe String -> Failure
notInNamed named what whereM =
  failureBecause Reason.NotInPortfolio (what <> " is not in " <> portfolioText named <> maybe "" (": " <>) whereM)

-- | What a command keeps of the things the wallet has for what the user
-- named, given the portfolio of each: all of them in the active
-- portfolio, where such a command works wherever the thing is, and those
-- of the portfolio that a program named. When that portfolio has none,
-- the command is refused, with the portfolios that have one
-- ('notInNamed'); the wallet that has none at all is left to the caller,
-- which refuses in its own words ('unknownAt'). The text says what was
-- named, as in "The coin a1075db5:1".
heldAt :: Workplace -> String -> (a -> PortfolioRef) -> [a] -> ExceptT Failure (DB IO) [a]
heldAt work what portfolioOf held = case namedPortfolio work of
  Just named
    | not (null held), null own -> throwError (notInNamed named what (Just ("it is in " <> intercalateAnd elsewhere)))
  _ -> return own
  where
    own = ofWorkplace work portfolioOf held
    elsewhere = portfolioRefText <$> nub (portfolioOf <$> held)

-- | What a command keeps of things of several portfolios, given the
-- portfolio of each: all of them in the active portfolio, and those of
-- the portfolio that a program named. An answer shows the views of a
-- transaction this way: the program that named a portfolio reads the
-- view of that portfolio, and none of another.
ofWorkplace :: Workplace -> (a -> PortfolioRef) -> [a] -> [a]
ofWorkplace work portfolioOf = maybe id (\named -> filter ((== portfolioRef named) . portfolioOf)) (namedPortfolio work)

-- | The refusal of what no wallet of the database has, in the words of
-- the command. A program that named a portfolio reads the reason of
-- what its portfolio does not have ('Haskoin.Wallet.Failure.NotInPortfolio'): to it,
-- something unknown and something of another portfolio are one case, to
-- ask its user about.
unknownAt :: Workplace -> String -> Failure
unknownAt work sentence = case namedPortfolio work of
  Just _ -> failureBecause Reason.NotInPortfolio sentence
  Nothing -> failureSaying sentence

-- | The accounts of the portfolio a listing covers: every one on the
-- networks hw shows, or only those on --network, or of --type. A type the
-- network does not have is refused. Every other choice keeps an account:
-- a portfolio has every account of every network.
listedAccounts :: Config -> Portfolio -> Maybe AnyNetwork -> Maybe AccountKind -> ExceptT Failure (DB IO) [(DBAccountId, DBAccount)]
listedAccounts cfg portfolio netM kindM = do
  for_ ((,) <$> netM <*> kindM) $ orFail . uncurry checkKindOnNetwork
  accounts <- lift $ portfolioAccountRows portfolio.portfolioId
  return
    [ held
    | held@(_, acc) <- onShownNetworks cfg (accountNetwork . snd) accounts,
      maybe True (== accountNetwork acc) netM,
      maybe True (== accountKind acc) kindM
    ]

-- | What the user named, among where the wallet has it: the elements on
-- the networks hw shows, given the network of each. When the wallet has
-- it on hidden networks alone, the refusal names them, with the command
-- that shows one ('onHiddenNetworks'). Nothing found at all is left to
-- the caller, which says so in its own words. The text says what was
-- named, as in "The coin a1075db5:1".
shownAmong :: Config -> String -> (a -> AnyNetwork) -> [a] -> ExceptT Failure (DB IO) [a]
shownAmong cfg what networkOf found =
  case (onShownNetworks cfg networkOf found, found) of
    ([], _ : _) -> failWith (onHiddenNetworks what (nub (networkOf <$> found)))
    (shown, _) -> return shown

-- | The accounts a listing covers, by network, in the order of the
-- networks of a portfolio: what the portfolio holds on each network is
-- listed together
byNetwork :: [(DBAccountId, DBAccount)] -> [(AnyNetwork, [(DBAccountId, DBAccount)])]
byNetwork accounts =
  [ (net, [held | held@(_, acc) <- accounts, accountNetwork acc == net])
  | net <- nub (accountNetwork . snd <$> accounts)
  ]

-- | The one pool a command works on among those that hold what it names:
-- the destinations of a sweep. The pools are those on the networks hw
-- shows, which the caller narrowed them to ('shownAmong'). They are
-- narrowed to the --network, when given. When what is left is on several
-- networks, as the same key is on each test network, the --network is
-- asked for. The default network does not choose between them: a sweep
-- on the wrong one takes the coins of another chain, and the manual
-- promises a refusal. When it
-- is in several portfolios, the pool of the active portfolio is taken, when
-- it is one of them: the user who switched to a portfolio means that one.
-- Otherwise the refusal names them, for the user to switch to the one to
-- use. With a portfolio named by a program, only its pools count, and the
-- command is refused when it has none of them ('Haskoin.Wallet.Failure.NotInPortfolio').
-- The text says what was named, as in "The destinations of the sweep".
poolAmong :: Workplace -> Maybe AnyNetwork -> String -> [On Pool] -> ExceptT Failure (DB IO) (On Pool)
poolAmong work netM what held = do
  counted <- maybe (return held) ofNamed (namedPortfolio work)
  let fitting = nub (filter (\pool -> maybe True (== onNetwork pool) netM) counted)
      networks = nub (onNetwork <$> fitting)
  case (fitting, netM) of
    ([only], _) -> return only
    ([], Just net) -> failWith (what <> " are on " <> networksText (nub (onNetwork <$> counted)) <> ", not on the --network " <> net.name)
    _
      | length networks > 1 -> failWith (what <> " are on " <> networksText networks <> ": give the --network")
      | [ofActive] <- filter (\(On _ pool) -> Just pool.poolPortfolio == workId work) fitting -> return ofActive
      | otherwise -> do
          places <- placesOf fitting
          failWith (what <> " are in several portfolios, " <> intercalateAnd (placeText <$> places) <> ": switch to the one to use first")
  where
    placesOf :: [On Pool] -> ExceptT Failure (DB IO) [Place]
    placesOf = mapM (\(On _ pool) -> poolPlace pool)
    -- The pools of the portfolio named, of which the command needs one
    ofNamed :: Portfolio -> ExceptT Failure (DB IO) [On Pool]
    ofNamed named = case filter (\(On _ pool) -> pool.poolPortfolio == named.portfolioId) held of
      [] -> do
        places <- placesOf held
        failBecause Reason.NotInPortfolio (what <> " are in " <> intercalateAnd (placeText <$> places) <> ", not in " <> portfolioText named)
      own -> return own

-- | The pools of a portfolio a listing of transactions covers: every
-- network of the portfolio hw shows, or the --network alone
listedPools :: Config -> Portfolio -> Maybe AnyNetwork -> ExceptT Failure (DB IO) [On Pool]
listedPools cfg portfolio netM = do
  pools <- lift $ portfolioPools portfolio.portfolioId
  return [pool | pool <- onShownNetworks cfg onNetwork pools, maybe True (== onNetwork pool) netM]

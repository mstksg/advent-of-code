-- |
-- Module      : AOC2017.Day22
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 22.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day22 (
  day22a,
  day22b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Control.Lens (at, makeClassy, non, use, zoom, (+=), (<<>=))
import Control.Monad (replicateM)
import Control.Monad.Trans.State (State, evalState, state)
import qualified Data.Map as M
import qualified Linear as L

data Flag = FC | FW | FI | FF
  deriving stock (Eq)

data Dir = N | E | S | W
  deriving stock (Enum)

instance Semigroup Dir where
  h <> t = toEnum $ (fromEnum h + fromEnum t) `mod` 4

instance Monoid Dir where
  mempty = N

data St = MkSt
  { _sWorld :: !(M.Map (L.V2 Int) Flag)
  , _sPos :: !(L.V2 Int)
  , _sDir :: !Dir
  }

makeClassy ''St

delta :: Dir -> L.V2 Int
delta = \case
  N -> L.V2 0 1
  E -> L.V2 1 0
  S -> L.V2 0 (-1)
  W -> L.V2 (-1) 0

-- | Lift a 'State Flag Dir' (modify a Flag and produce a direction change)
-- to a 'State St Flag' (modify the simulation state and produce the
-- updated Flag)
step ::
  -- | Modify a Flag and produce a direction change
  State Flag Dir ->
  -- | Modify the state and produce the updated Flag
  State St Flag
step stF = do
  p <- use sPos
  turn <- zoom (sWorld . at p . non FC) stF
  newDir <- sDir <<>= turn
  sPos += delta newDir
  use (sWorld . at p . non FC)

day22 :: State Flag Dir -> Int -> M.Map (L.V2 Int) Flag -> Int
day22 stF n w0 =
  length . filter (== FI) $
    evalState (replicateM n (step stF)) st0
  where
    st0 = MkSt w0 p0 N
    p0 = (`div` 2) <$> fst (M.findMax w0)

day22a :: M.Map (L.V2 Int) Flag :~> Int
day22a =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve = noFail $ day22 partA 1e4
    }
  where
    partA :: State Flag Dir
    partA = state $ \case
      FC -> (W, FI) -- turn left, become Infected
      FI -> (E, FC) -- turn right, become Clean
      _ -> error "Shouldn't happen"

day22b :: M.Map (L.V2 Int) Flag :~> Int
day22b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve = noFail $ day22 partB 1e7
    }
  where
    partB :: State Flag Dir
    partB = state $ \case
      FC -> (W, FW) -- turn left, become Weakened
      FW -> (N, FI) -- no turn, become Infected
      FI -> (E, FF) -- turn right, become Flagged
      FF -> (S, FC) -- turn around, become Clean

parse :: String -> M.Map (L.V2 Int) Flag
parse = M.unions . zipWith mkRow [0 ..] . reverse . lines
  where
    fl = \case
      '#' -> FI
      _ -> FC
    mkRow y = M.fromList . zip ixes . map fl
      where
        ixes = [L.V2 x y | x <- [0 ..]]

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

import AOC.Common.Point (Dir (..), Point, V2 (..), dirPoint)
import AOC.Solver (noFail, type (:~>) (..))
import Control.Lens (at, makeClassy, non, use, zoom, (+=), (<<>=))
import Control.Monad (replicateM)
import Control.Monad.Trans.State (State, evalState, state)
import qualified Data.Map as M

data Flag = FC | FW | FI | FF
  deriving stock (Eq)

data St = MkSt
  { _sWorld :: !(M.Map Point Flag)
  , _sPos :: !Point
  , _sDir :: !Dir
  }

makeClassy ''St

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
  sPos += dirPoint newDir
  use (sWorld . at p . non FC)

day22 :: State Flag Dir -> Int -> M.Map Point Flag -> Int
day22 stF n w0 =
  length . filter (== FI) $
    evalState (replicateM n (step stF)) st0
  where
    st0 = MkSt w0 p0 North
    p0 = (`div` 2) <$> fst (M.findMax w0)

day22a :: M.Map Point Flag :~> Int
day22a =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve = noFail $ day22 partA 1e4
    }
  where
    partA :: State Flag Dir
    partA = state $ \case
      FC -> (West, FI) -- turn left, become Infected
      FI -> (East, FC) -- turn right, become Clean
      _ -> error "Shouldn't happen"

day22b :: M.Map Point Flag :~> Int
day22b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve = noFail $ day22 partB 1e7
    }
  where
    partB :: State Flag Dir
    partB = state $ \case
      FC -> (West, FW) -- turn left, become Weakened
      FW -> (North, FI) -- no turn, become Infected
      FI -> (East, FF) -- turn right, become Flagged
      FF -> (South, FC) -- turn around, become Clean

parse :: String -> M.Map Point Flag
parse = M.unions . zipWith mkRow [0 ..] . reverse . lines
  where
    fl = \case
      '#' -> FI
      _ -> FC
    mkRow y = M.fromList . zip ixes . map fl
      where
        ixes = [V2 x y | x <- [0 ..]]

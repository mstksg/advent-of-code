-- |
-- Module      : AOC2017.Day03
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 3.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day03 (
  day03a,
  day03b,
)
where

import AOC.Common.Point (Point, V2 (..), fullNeighbs, mannNorm)
import AOC.Solver (noFail, type (:~>) (..))
import Control.Monad.Trans.State (State, evalState, state)
import Data.List (find)
import qualified Data.Map as M
import Data.Maybe (mapMaybe)
import Data.Semigroup (stimes)
import Text.Read (readMaybe)

-- | Monoid that composes functions, and aggregates logs that the functions
-- emit
newtype Trail a = Trail {runTrail :: a -> ([a], a)}

instance Semigroup (Trail a) where
  f <> g = Trail $ \x ->
    let (xs, y) = runTrail f x
        (ys, z) = runTrail g y
     in (xs ++ ys, z)

instance Monoid (Trail a) where
  mempty = Trail ([],)

move :: Point -> Trail Point
move p = Trail $ \p0 -> ([p0 + p], p0 + p)

spiral :: Trail Point
spiral =
  move 0
    <> foldMap loop [1 ..]
  where
    loop :: Int -> Trail Point
    loop n =
      stimes (2 * n - 1) (move (V2 1 0))
        <> stimes (2 * n - 1) (move (V2 0 1))
        <> stimes (2 * n) (move (V2 (-1) 0))
        <> stimes (2 * n) (move (V2 0 (-1)))

ulam :: [Point]
ulam = fst $ runTrail spiral 0

day03a :: Int :~> Int
day03a =
  MkSol
    { sParse = readMaybe
    , sShow = show
    , sSolve = \i -> noFail mannNorm $ ulam !! (i - 1)
    }

updateMap :: Point -> State (M.Map Point Int) Int
updateMap p = state $ \m0 ->
  let newPoint =
        sum . mapMaybe (`M.lookup` m0) $ fullNeighbs p
   in (newPoint, M.insertWith (const id) p newPoint m0)

cellNums :: [Int]
cellNums =
  flip evalState (M.singleton 0 1) $
    traverse updateMap ulam

day03b :: Int :~> Int
day03b =
  MkSol
    { sParse = readMaybe
    , sShow = show
    , sSolve = \i -> find (> i) cellNums
    }

-- |
-- Module      : AOC2017.Day05
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 5.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day05 (
  day05a,
  day05b,
)
where

import AOC.Common (iterateMaybe, (!!!))
import AOC.Solver (noFail, type (:~>) (..))
import Control.Monad ((<=<))
import Data.List.PointedList (PointedList (..), next, previous)
import qualified Data.List.PointedList as PL
import Text.Read (readMaybe)

-- | Shifts the Tape to the left or right by a given amount
move :: Int -> PointedList a -> Maybe (PointedList a)
move n = case compare n 0 of
  LT -> (!!! abs n) . iterate (previous =<<) . Just
  EQ -> Just
  GT -> (!!! n) . iterate (next =<<) . Just

-- | Update the focused cell and follow the requested jump, if possible
step ::
  -- | cell update function
  (Int -> Int) ->
  PointedList Int ->
  Maybe (PointedList Int)
step f (PointedList ls x rs) = move x (PointedList ls (f x) rs)

day05a :: PointedList Int :~> Int
day05a =
  MkSol
    { sParse = PL.fromList <=< traverse readMaybe . lines
    , sShow = show
    , sSolve = noFail $ length . iterateMaybe (step succ)
    }

day05b :: PointedList Int :~> Int
day05b =
  MkSol
    { sParse = sParse day05a
    , sShow = show
    , sSolve = noFail $ length . iterateMaybe (step update)
    }
  where
    update x
      | x >= 3 = x - 1
      | otherwise = x + 1

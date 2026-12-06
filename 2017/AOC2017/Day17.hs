-- |
-- Module      : AOC2017.Day17
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 17.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day17 (
  day17a,
  day17b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Data.List (elemIndices)
import Data.List.PointedList (PointedList (..))
import qualified Data.List.PointedList as PL
import qualified Data.List.PointedList.Circular as PLC
import Text.Read (readMaybe)

step :: Int -> PointedList a -> a -> PointedList a
step n t0 x = PL.insertRight x . PLC.moveN n $ t0

day17a :: Int :~> Int
day17a =
  MkSol
    { sParse = readMaybe
    , sShow = show
    , sSolve = \n -> case foldl' (step n) (PL.singleton 0) [1 .. 2017] of
        PointedList _ _ (r : _) -> Just r
        _ -> Nothing
    }

day17b :: Int :~> Int
day17b =
  MkSol
    { sParse = readMaybe
    , sShow = show
    , sSolve = \n ->
        noFail last
          . elemIndices @Int 1
          $ scanl (jump n) 0 [1 .. 5e7]
    }
  where
    jump n i x = ((i + n) `mod` x) + 1

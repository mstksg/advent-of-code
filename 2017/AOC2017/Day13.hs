-- |
-- Module      : AOC2017.Day13
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 13.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day13 (
  day13a,
  day13b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Data.Char (isDigit)
import Data.Foldable (find)

caughtAt ::
  Int -> -- delay
  (Int, Int) -> -- depth, range
  Bool
caughtAt delay (d, r) = triangle (r - 1) (d + delay) == 0
  where
    triangle n x = abs ((x - n) `mod` (n * 2) - n)

parse :: String -> [(Int, Int)]
parse = map parseLine . lines
  where
    parseLine (words -> x : n : _) = (read (filter isDigit x), read n)
    parseLine _ = error "No parse"

day13a :: [(Int, Int)] :~> Int
day13a =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        noFail $
          sum
            . map (uncurry (*))
            . filter (caughtAt 0)
    }

day13b :: [(Int, Int)] :~> Int
day13b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve = \xs -> find (neverCaughtWith xs) [0 ..]
    }
  where
    neverCaughtWith xs delay = all (not . caughtAt delay) xs

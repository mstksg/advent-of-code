-- |
-- Module      : AOC2017.Day04
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 4.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day04 (
  day04a,
  day04b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Data.List (nub, sort)

uniq :: Eq a => [a] -> Bool
uniq xs = length xs == length (nub xs)

day04a :: [[String]] :~> Int
day04a =
  MkSol
    { sParse = noFail $ map words . lines
    , sShow = show
    , sSolve = noFail $ length . filter uniq
    }

day04b :: [[String]] :~> Int
day04b =
  MkSol
    { sParse = sParse day04a
    , sShow = show
    , sSolve = noFail $ length . filter (uniq . map sort)
    }

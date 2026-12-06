-- |
-- Module      : AOC2017.Day01
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 1.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day01 (
  day01a,
  day01b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Data.Char (digitToInt, isDigit)

conseqs :: [a] -> [(a, a)]
conseqs [] = []
conseqs (x : xs) = zip (x : xs) (xs ++ [x])

bisect :: [a] -> ([a], [a])
bisect xs = splitAt (length xs `div` 2) xs

matchings :: Eq a => [(a, a)] -> [a]
matchings = map fst . filter (uncurry (==))

day01a :: [Int] :~> Int
day01a =
  MkSol
    { sParse = noFail $ map digitToInt . filter isDigit
    , sShow = show
    , sSolve = noFail $ sum . matchings . conseqs
    }

day01b :: [Int] :~> Int
day01b =
  MkSol
    { sParse = sParse day01a
    , sShow = show
    , sSolve = noFail $ (* 2) . sum . matchings . uncurry zip . bisect
    }

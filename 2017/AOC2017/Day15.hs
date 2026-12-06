-- |
-- Module      : AOC2017.Day15
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 15.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day15 (
  day15a,
  day15b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Data.Char (isDigit)
import Data.Function (on)
import Data.Word (Word16)
import Text.Read (readMaybe)

generate :: Int -> Int -> Int
generate fac = go
  where
    go = (`mod` 2147483647) . (* fac)

facA, facB :: Int
facA = 16807
facB = 48271

parse :: String -> Maybe (Int, Int)
parse inp = case traverse (readMaybe . filter isDigit) (lines inp) of
  Just (a : b : _) -> Just (a, b)
  _ -> Nothing

day15a :: (Int, Int) :~> Int
day15a =
  MkSol
    { sParse = parse
    , sShow = show
    , sSolve = \(seedA, seedB) ->
        noFail (countFirst 4e7) $
          zip
            (iterate (generate facA) seedA)
            (iterate (generate facB) seedB)
    }

day15b :: (Int, Int) :~> Int
day15b =
  MkSol
    { sParse = parse
    , sShow = show
    , sSolve = \(seedA, seedB) ->
        noFail (countFirst 5e6) $
          zip
            (filter (`divBy` 4) . iterate (generate facA) $ seedA)
            (filter (`divBy` 8) . iterate (generate facB) $ seedB)
    }
  where
    x `divBy` b = x `mod` b == 0

countFirst ::
  Int ->
  [(Int, Int)] ->
  Int
countFirst n =
  length
    . filter (uncurry p)
    . take n
  where
    p = (==) @Word16 `on` fromIntegral

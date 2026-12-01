-- |
-- Module      : AOC2026.Day01
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 1.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day01 (
  day01a,
  day01b,
)
where

import AOC.Common (freqList)
import AOC.Solver (noFail, type (:~>) (..))
import Data.List (sortOn)
import Data.Ord (Down (..))
import Text.Read (readMaybe)

day01a :: [Int] :~> Int
day01a =
  MkSol
    { sParse = traverse readMaybe . lines
    , sShow = show
    , sSolve =
        noFail $
          product . map snd . take 3 . sortOn (Down . fst) . freqList
    }

day01b :: [Int] :~> Int
day01b =
  MkSol
    { sParse = sParse day01a
    , sShow = show
    , sSolve =
        noFail $
          product . map snd . take 3 . sortOn fst . freqList
    }

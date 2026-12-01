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

import AOC.Common (intFreqs, readAll)
import AOC.Solver (noFail, type (:~>) (..))
import qualified Data.IntMap as IM
import Data.List (sortOn)
import Data.Ord (Down (..))

day01a :: [Int] :~> Int
day01a =
  MkSol
    { sParse = readAll . lines
    , sShow = show
    , sSolve =
        noFail $
          product . map fst . take 3 . sortOn (Down . snd) . IM.toList . intFreqs
    }

day01b :: [Int] :~> Int
day01b =
  MkSol
    { sParse = sParse day01a
    , sShow = show
    , sSolve =
        noFail $
          product . map fst . take 3 . sortOn snd . IM.toList . intFreqs
    }

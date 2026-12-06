-- |
-- Module      : AOC2017.Day02
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 2.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day02 (
  day02a,
  day02b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Data.List (sort, tails)
import Data.Maybe (listToMaybe)
import Text.Read (readMaybe)

day02a :: [[Int]] :~> Int
day02a =
  MkSol
    { sParse = traverse (traverse readMaybe . words) . lines
    , sShow = show
    , sSolve = noFail $ sum . map check
    }
  where
    check xs = maximum xs - minimum xs

day02b :: [[Int]] :~> Int
day02b =
  MkSol
    { sParse = sParse day02a
    , sShow = show
    , sSolve = fmap sum . traverse check
    }
  where
    -- a bit of prolog never hurt anyone?
    check xs = listToMaybe $ do
      y : ys <- tails (sort xs)
      (d, 0) <- (`divMod` y) <$> ys
      return d

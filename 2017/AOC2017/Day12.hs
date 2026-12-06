-- |
-- Module      : AOC2017.Day12
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 12.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day12 (
  day12a,
  day12b,
)
where

import AOC.Common (floodFill)
import AOC.Solver (noFail, type (:~>) (..))
import Data.Char (isDigit)
import Data.Graph (stronglyConnComp)
import qualified Data.Map as M
import qualified Data.Set as S

parseLine :: String -> (Int, [Int])
parseLine (words -> n : _ : ns) = (read n, map (read . filter isDigit) ns)
parseLine _ = error "No parse"

day12a :: M.Map Int [Int] :~> Int
day12a =
  MkSol
    { sParse = noFail $ M.fromList . map parseLine . lines
    , sShow = show
    , sSolve = \m -> noFail S.size $ floodFill (S.fromList . (m M.!)) (S.singleton 0)
    }

day12b :: M.Map Int [Int] :~> Int
day12b =
  MkSol
    { sParse = sParse day12a
    , sShow = show
    , sSolve = \m -> noFail length $ stronglyConnComp [(n, n, ns) | (n, ns) <- M.toList m]
    }

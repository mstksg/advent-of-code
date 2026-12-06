-- |
-- Module      : AOC2017.Day11
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 11.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day11 (
  day11a,
  day11b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Data.Char (isAlpha)
import qualified Data.Foldable1 as F1
import qualified Data.List.NonEmpty as NE
import Data.List.Split (splitOn)
import Data.Maybe (fromJust)
import Math.Geometry.Grid (distance, neighbour)
import Math.Geometry.Grid.Hexagonal2 (UnboundedHexGrid (..))
import Math.Geometry.Grid.HexagonalInternal2 (HexDirection (..))

parse :: String -> [HexDirection]
parse = map (parseDir . filter isAlpha) . splitOn ","
  where
    parseDir = \case
      "nw" -> Northwest
      "n" -> North
      "ne" -> Northeast
      "se" -> Southeast
      "s" -> South
      "sw" -> Southwest
      d -> error $ "Bad direction " ++ d

step :: (Int, Int) -> HexDirection -> (Int, Int)
step p = fromJust . neighbour UnboundedHexGrid p

day11a :: [HexDirection] :~> Int
day11a =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        noFail $
          distance UnboundedHexGrid (0, 0)
            . foldl' step (0, 0)
    }

day11b :: [HexDirection] :~> Int
day11b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        noFail $
          F1.maximum
            . fmap (distance UnboundedHexGrid (0, 0))
            . NE.scanl step (0, 0)
    }

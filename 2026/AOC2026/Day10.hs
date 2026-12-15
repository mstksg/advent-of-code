-- |
-- Module      : AOC2026.Day10
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 10.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day10 (
  day10a,
  day10b,
)
where

import AOC.Common (floodFill)
import AOC.Common.Point (Point, allDir, cardinalNeighbsSet, dirPoint, parseAsciiMap)
import AOC.Common.Search (aStar, bfs, bfsDistances)
import AOC.Solver (noFail, type (:~>) (..))
import Control.DeepSeq (NFData)
import Control.Monad (guard)
import Data.Foldable (toList)
import qualified Data.Foldable1 as F1
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.Split (splitOn)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (maybeToList)
import Data.Set (Set)
import qualified Data.Set as S
import qualified Data.Vector as V
import GHC.Generics (Generic)

data Tile = Floor | Start | Finish
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

tileChar :: Map Char Tile
tileChar = M.fromList [('.', Floor), ('@', Start), ('S', Finish)]

data Region = Region {rStart :: Point, rFinish :: Point, rRegion :: Set Point}

day10a :: [Map Point Tile] :~> Int
day10a =
  MkSol
    { sParse =
        noFail $
          map (parseAsciiMap (`M.lookup` tileChar)) . splitOn "\n\n"
    , sShow = show
    , sSolve = fmap product . traverse (fmap sum . traverse go . partition)
    }
  where
    go Region{..} = length <$> bfs (S.intersection rRegion . cardinalNeighbsSet) rStart (== rFinish)

partition :: Map Point Tile -> [Region]
partition mp = do
  (rStart, Start) <- M.toList mp
  let rRegion = floodFill (S.intersection (M.keysSet mp) . cardinalNeighbsSet) (S.singleton rStart)
  (rFinish, rest) <- maybeToList . S.minView $ S.intersection finishes rRegion
  guard $ S.null rest
  pure Region{..}
  where
    finishes = M.keysSet $ M.filter (== Finish) mp

day10b :: [Map Point Tile] :~> Int
day10b =
  MkSol
    { sParse = sParse day10a
    , sShow = show
    , sSolve = fmap product . traverse solveRegion
    }

solveRegion :: Map Point Tile -> Maybe Int
solveRegion mp = do
  fst <$> aStar heuristic walk (V.fromList start) (== V.fromList finish)
  where
    (start, finish, regions) = unzip3 [(rStart, rFinish, rRegion) | Region{..} <- partition mp]
    dists =
      [ bfsDistances (S.intersection r . cardinalNeighbsSet) f
      | f <- finish
      | r <- regions
      ]
    heuristic = F1.maximum . (0 :|) . zipWith (flip (M.findWithDefault 0)) dists . toList
    walk v = M.fromList do
      d <- toList allDir
      let v' = step (dirPoint d) <$> v
      guard $ v' /= v
      pure (v', 1)
    step d p
      | p' `M.member` mp = p'
      | otherwise = p
      where
        p' = p + d

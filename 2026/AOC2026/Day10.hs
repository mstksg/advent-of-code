{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day10
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 10.  See "AOC.Solver" for the types used in this module!
--
-- After completing the challenge, it is recommended to:
--
-- *   Replace "AOC.Prelude" imports to specific modules (with explicit
--     imports) for readability.
-- *   Remove the @-Wno-unused-imports@ and @-Wno-unused-top-binds@
--     pragmas.
-- *   Replace the partial type signatures underscores in the solution
--     types @_ :~> _@ with the actual types of inputs and outputs of the
--     solution.  You can delete the type signatures completely and GHC
--     will recommend what should go in place of the underscores.
module AOC2026.Day10 (
  day10a,
  day10b,
)
where

import AOC.Prelude
import qualified Data.Graph.Inductive as G
import qualified Data.IntMap as IM
import qualified Data.IntMap.NonEmpty as NEIM
import qualified Data.IntSet as IS
import qualified Data.IntSet.NonEmpty as NEIS
import qualified Data.List.NonEmpty as NE
import qualified Data.List.PointedList as PL
import qualified Data.List.PointedList.Circular as PLC
import qualified Data.Map as M
import qualified Data.Map.NonEmpty as NEM
import qualified Data.OrdPSQ as PSQ
import qualified Data.Sequence as Seq
import qualified Data.Sequence.NonEmpty as NESeq
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Linear as L
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

day10a :: _ :~> _
day10a =
  MkSol
    { sParse =
        noFail $
          map (parseAsciiMap \c -> c <$ guard (c `S.member` S.fromList "@.S")) . splitOn "\n\n"
    , sShow = show
    , sSolve =
        fmap product . traverse (fmap sum . (traverse go <=< partition))
    }
  where
    go (start, finish, region) = length <$> bfs (S.intersection region . cardinalNeighbsSet) start (== finish)

partition :: Map Point Char -> Maybe [(Point, Point, Set Point)]
partition mp = sequence do
  start <- M.keys $ M.filter (== '@') mp
  let region = floodFill (S.intersection (M.keysSet mp) . cardinalNeighbsSet) (S.singleton start)
  pure case S.toList $ S.intersection finishes region of
    [finish] -> Just (start, finish, region)
    _ -> Nothing
  where
    finishes = M.keysSet $ M.filter (== 'S') mp

day10b :: _ :~> _
day10b =
  MkSol
    { sParse = sParse day10a
    , sShow = show
    , sSolve =
        fmap product . traverse go
    }
  where
    go mp = do
      (start, finish, regions) <- unzip3 <$> partition mp
      let dists = zipWith (\f r -> bfsDistances (S.intersection r . cardinalNeighbsSet) f) finish regions
          heuristic = maximum . (0 :) . zipWith (\dm p -> M.findWithDefault 0 p dm) dists . toList
      fst <$> aStar heuristic (M.fromSet (const 1) . walk) (V.fromList start) (== V.fromList finish)
      where
        walk v = S.fromList $ do
          d <- toList allDir
          let v' = fmap (step (dirPoint d)) v
          guard $ v' /= v
          pure v'
        step d p
          | p' `M.member` mp = p'
          | otherwise = p
          where
            p' = p + d

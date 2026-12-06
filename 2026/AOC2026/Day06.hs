{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day06
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 6.  See "AOC.Solver" for the types used in this module!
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
module AOC2026.Day06 (
  day06a,
  day06b,
)
where

import AOC.Prelude
import Data.Bitraversable (bitraverse)
import qualified Data.Foldable1 as F1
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
import Linear.V4 (V4 (..))
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

allConns :: IntMap IntSet -> IntMap IntSet
allConns mp = IM.fromListWith (<>) do
  (k, vs) <- IM.toList mp
  v <- IS.toList vs
  [(k, IS.singleton v), (v, IS.singleton k)]

neighbs :: IntMap IntSet -> Int -> Set Int
neighbs conns = foldMap (S.fromList . IS.toList) . flip IM.lookup conns

cornersOf :: IntMap IntSet -> Maybe (V4 Int)
cornersOf = preview _ListV4 . IM.keys . IM.mapMaybe (preview _ListV2 . IS.toList)

day06a :: IntMap IntSet :~> Int
day06a =
  MkSol
    { sParse =
        fmap (IM.fromListWith (<>))
          . traverse
            ( bitraverse readMaybe (fmap IS.fromList . traverse readMaybe . splitOn ",")
                <=< listTup
                . splitOn "-"
            )
          . lines
    , sShow = show
    , sSolve =
        \mp -> do
          let conns = allConns mp
          corners <- S.fromList . toList <$> cornersOf conns
          let dists = floodFillSteps (neighbs conns) corners
          fmap fst . maximumByMay (comparing snd) $ M.toList dists
    }

data Ref a = Ref {r1 :: !a, r2 :: !a, r3 :: !a, rX :: !a}
  deriving stock (Functor, Foldable, Traversable)

day06b :: IntMap IntSet :~> Point
day06b =
  MkSol
    { sParse = sParse day06a
    , sShow = intercalate "," . fmap show . toList
    , sSolve =
        \mp -> do
          let conns = allConns mp
              sideLength = round . sqrt @Double . fromIntegral $ IM.size conns
          corners <- cornersOf conns
          let pathTo x y = (x :) <$> bfs (neighbs conns) x (== y)
              edges = IM.fromListWith (<>) do
                c <- toList corners
                d <- toList corners
                path <- maybeToList $ pathTo c d
                guard $ length path == sideLength
                pure (c, IM.singleton d path)
          (topLeftAndBottomRight, edges') <- IM.minView edges
          (_, bottomRightEdges) <-
            IM.lookupMin $ edges' `IM.difference` topLeftAndBottomRight
          V2 (_, topEdge) (bottomLeft, _) <- preview _ListV2 . IM.toList $ topLeftAndBottomRight
          bottomEdge <- reverse <$> IM.lookup bottomLeft bottomRightEdges
          rows <- zipWithM pathTo topEdge bottomEdge
          let coords = IM.fromList do
                (y, r) <- zip [0 ..] rows
                (x, c) <- zip [0 ..] r
                pure (c, V2 x y)
              lightA, lightB, lightC :: Point
              lightA = V2 (dyno_ "lightAX" 47) (dyno_ "lightAY" 30)
              lightB = V2 (dyno_ "lightBX" 29) (dyno_ "lightBY" 59)
              lightC = V2 (dyno_ "lightCX" 56) (dyno_ "lightCY" 35)
          refCoords <- traverse (`IM.lookup` coords) (Ref 1 2 3 (dyno_ "target" 2026))
          listToMaybe do
            rot <- toList allD8
            let rotted@Ref{r1 = onePos} = orientPoint rot <$> refCoords
                shift = lightA - onePos
                Ref{r2, r3, rX} = (+ shift) <$> rotted
            guard $ r2 == lightB
            guard $ r3 == lightC
            pure rX
    }

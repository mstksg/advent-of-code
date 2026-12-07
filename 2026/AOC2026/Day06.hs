{-# LANGUAGE NamedFieldPuns #-}

-- |
-- Module      : AOC2026.Day06
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 6.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day06 (
  day06a,
  day06b,
)
where

import AOC.Common (floodFillSteps, listTup, _ListV2, _ListV4)
import AOC.Common.Point (Point, allD8, orientPoint)
import AOC.Common.Search (bfsDistancesUntil)
import AOC.Solver (dyno_, type (:~>) (..))
import Control.Lens (preview)
import Control.Monad (guard, (<=<))
import Data.Bitraversable (bitraverse)
import Data.Foldable (find, toList)
import Data.IntMap (IntMap)
import qualified Data.IntMap as IM
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Data.List (intercalate)
import Data.List.Split (splitOn)
import qualified Data.Map as M
import Data.Maybe (listToMaybe)
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as S
import Linear.V2 (V2 (..))
import Linear.V4 (V4 (..))
import Safe.Foldable (maximumByMay)
import Text.Read (readMaybe)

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
              lightA, lightB, lightC :: Point
              lightA = V2 (dyno_ "lightAX" 47) (dyno_ "lightAY" 30)
              lightB = V2 (dyno_ "lightBX" 29) (dyno_ "lightBY" 59)
              lightC = V2 (dyno_ "lightCX" 56) (dyno_ "lightCY" 35)
              pointsOfInterest = Ref 1 2 3 $ dyno_ "target" 2026
              coversInterest = S.isSubsetOf . S.fromList $ toList pointsOfInterest
          topLeft : otherCorners <- toList <$> cornersOf conns
          let distFromTopLeft = bfsDistancesUntil (neighbs conns) topLeft \seen ->
                coversInterest (M.keysSet seen) && any (`M.member` seen) otherCorners
          topRight <- find (elem (sideLength - 1) . (`M.lookup` distFromTopLeft)) otherCorners
          let distFromTopRight =
                bfsDistancesUntil (neighbs conns) topRight $
                  coversInterest . M.keysSet
              coordOf n = do
                dA <- M.lookup n distFromTopLeft
                dB <- M.lookup n distFromTopRight
                let x = (dA - dB + sideLength - 1) `div` 2
                pure $ V2 x (dA - x)
          refCoords <- traverse coordOf pointsOfInterest
          listToMaybe do
            rot <- toList allD8
            let rotted@Ref{r1 = onePos} = orientPoint rot <$> refCoords
                shift = lightA - onePos
                Ref{r2, r3, rX} = (+ shift) <$> rotted
            guard $ r2 == lightB
            guard $ r3 == lightC
            pure rX
    }

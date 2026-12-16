-- |
-- Module      : AOC2026.Day12
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 12.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day12 (
  day12a,
)
where

import AOC.Common ((!?))
import AOC.Common.Point (
  Dir (..),
  Point,
  V2 (..),
  allDir,
  dirPoint',
  parseAsciiMap,
  parseAsciiSet,
  reverseDir,
 )
import AOC.Common.Search (dijkstraDistances)
import AOC.Solver (type (:~>) (..))
import Control.Lens (view)
import Control.Monad (guard)
import Data.Foldable (toList)
import qualified Data.Foldable1 as F1
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.List.Split (chunksOf, splitOn)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Map.NonEmpty (NEMap)
import qualified Data.Map.NonEmpty as NEM
import Data.Maybe (catMaybes, listToMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as S
import Linear (R1 (..), R2 (..))
import Safe (maximumMay)

parseChunk :: [[Char]] -> Maybe (Char, (Map Point Char, Set Point))
parseChunk [kstr, mp1, mp2] = (,(parseAsciiMap Just mp1, parseAsciiSet (== '.') mp2)) <$> k
  where
    k = listToMaybe . drop 1 . dropWhile (/= '"') $ kstr
parseChunk _ = Nothing

-- | Chain of indices at each level, outermost level first
type CoordChain = [Int]

type Links a = NEMap Dir (NEMap CoordChain a)

-- | Map of direction of entry to all coorinates you can enter from in that
-- direction (top-level index first) to all exit points in each different
-- direction and their costs
type Transit = Links (Links Int)

-- | A transit that gets any entrance to any exit in zero steps
unitTransit :: Transit
unitTransit =
  NEM.fromListWith
    (NEM.unionWith (NEM.unionWith NEM.union))
    [ (dIn, NEM.singleton [] . NEM.singleton (dIn <> d) $ NEM.singleton [] 0)
    | dIn <- allDir
    , d <- East :| [South, West]
    ]

recursiveTileCost :: Int -> Map Point Transit -> Maybe Transit
recursiveTileCost width mp =
  NEM.nonEmptyMap . M.fromListWith (NEM.unionWith (NEM.unionWith NEM.union)) $
    [ (dIn, NEM.singleton (i : is) . NEM.singleton dOut $ NEM.singleton (j : js) (dist - 1))
    | dIn <- toList allDir
    , (i, is) <- uncurry (pickOnSide dIn) =<< M.toList mp
    , (((js, dEnter), pOut), dist) <-
        M.toList $ dijkstraDistances (uncurry expand) ((is, dIn), pointAt dIn i)
    , any (\c -> c < 0 || c >= width) pOut
    , let dOut = reverseDir dEnter
          j = coordOn dOut pOut
    , (dIn, i : is) /= (dOut, j : js)
    ]
  where
    pickOnSide :: Dir -> Point -> Transit -> [(Int, CoordChain)]
    pickOnSide d p t = do
      guard $ pointAt d (coordOn d p) == p
      xss <- maybeToList $ NEM.lookup d t
      xs <- toList $ NEM.keys xss
      pure (coordOn d p, xs)
    coordOn = \case
      North -> view _x
      South -> view _x
      West -> view _y
      East -> view _y
    pointAt = \case
      North -> (`V2` 0)
      South -> (`V2` (width - 1))
      West -> V2 0
      East -> V2 (width - 1)
    expand :: (CoordChain, Dir) -> V2 Int -> Map ((CoordChain, Dir), V2 Int) Int
    expand (cs, d) p =
      M.fromList
        [ (((cc', reverseDir d'), p + dirPoint' d'), cost + 1)
        | tr <- maybeToList $ M.lookup p mp
        , ccs <- maybeToList $ NEM.lookup d tr
        , k <- maybeToList $ NEM.lookup cs ccs -- at coordinate
        , (d', ccm) <- toList $ NEM.toList k
        , (cc', cost) <- toList $ NEM.toList ccm
        ]

transitsAt :: Map Char (Map Point Char, Set Point) -> Int -> Maybe (Map Char Transit)
transitsAt bigMap n = iterate step base !? n
  where
    base =
      flip M.mapMaybe bigMap \(_, pts) -> do
        width <- gridWidth $ S.toList pts
        recursiveTileCost width $ M.fromSet (const unitTransit) pts
    step p =
      flip M.mapMaybe bigMap \(mp, _) -> do
        width <- gridWidth $ M.keys mp
        recursiveTileCost width $ M.mapMaybe (`M.lookup` p) mp
    gridWidth = fmap (+ 1) . maximumMay . map (view _x)

day12a :: Map Char (Map Point Char, Set Point) :~> Int
day12a =
  MkSol
    { sParse =
        fmap M.fromList . traverse parseChunk . chunksOf 3 . splitOn "\n\n"
    , sShow = show
    , sSolve = \bigMap -> do
        transits <- M.lookup 'T' =<< transitsAt bigMap 9
        cands <-
          catMaybes
            . toList
            . fmap (fmap F1.minimum . NEM.lookup East . snd)
            . NEM.toList
            <$> NEM.lookup West transits
        F1.minimum <$> NE.nonEmpty cands
    }

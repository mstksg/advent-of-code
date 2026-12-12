{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day12
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 12.  See "AOC.Solver" for the types used in this module!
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
module AOC2026.Day12 (
  day12a,
)
where

import AOC.Prelude
import Data.Fix (Fix (..))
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
import qualified Data.Vector.Sized as SV
import qualified Linear as L
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

-- Room "d":

-- twhcqGhwhBhwhjtThtc
-- FwDcbStSBDBDwVSRcbh
-- BcBbMhCwD2QHwHRMRfc
-- 2Wm2Rw2QCFhbhQgrKwc
-- 2wmbScBcB2RSc9DGwFM
-- brpCwQfpdM2wcCbSGKh
-- hRkpHhrqBwBDhbfkScB
-- cmcTHhcsC2BQmDRkrfH
-- hMhrCsfTJmFhFJfkTc2
-- jwcwmwcjhWHhFhGchcv
-- WfpPVCtgJrVdfqvndCh
-- RkNKcQHwGrCs9QH2Bbh
-- cwShPNHGVqbjsq2wBQh
-- cRkrHD2B2D2vq2wcQNw
-- QShnCcB2cB2DhbkVwvw
-- hwhCwhCvjBD2Rgwbcvq
-- sfTMwGChBwcB2vjWhch
-- wNPTdC2tdrcwchvPnTh
-- cMshchchwtrTrTKhWkh

-- #########.#########
-- #...#.#...#...#.#.#
-- #.#.#.#.#.#.###.#.#
-- #.#.....#.#.....#.#
-- #####.#####.#####.#
-- #...............#.#
-- #.#.#.#.###.#####.#
-- #.#.#.#...#.......#
-- #######.#######.#.#
-- ..#.......#...#.#..
-- #.#####.#.#.#####.#
-- #.#.....#.......#.#
-- #.#####.#.#.#######
-- #.......#.#...#.#.#
-- #########.#.###.#.#
-- #.........#.......#
-- #####.#.#.#.#.#.#.#
-- #.....#.#.#.#.#.#.#
-- #########.#########
-- 1234567890123456789

parseChunk [kstr, mp1, mp2] = (k, (parseAsciiMap Just mp1, parseAsciiSet (== '.') mp2))
  where
    k = head . tail . dropWhile (/= '"') $ kstr

-- type Coord n = SV.Vector n Point

m ! k = case M.lookup k m of
  Just o -> o
  Nothing -> error $ show k

type CoordChain = NonEmpty Int

-- | Map of direction of entry to all coorinates you can enter from in that
-- direction (top-level index first) to all exit points in each different
-- direction and their costs
type Transit = Map Dir (NEMap CoordChain (NEMap (CoordChain, Dir) Int))

mundaneTileCost :: Set Point -> Transit
mundaneTileCost pts =
  M.fromList
    [ ( dIn
      , NEM.singleton (NE.singleton $ n `div` 2) res
      )
    | dIn <- toList allDir
    , let dists = bfsDistances ((`S.intersection` pts) . cardinalNeighbsSet) (pPos dIn)
    , res <-
        maybeToList
          $ NEM.nonEmptyMap
          $ M.fromList
            [ ((NE.singleton $ n `div` 2, dOut), d)
            | dOut <- toList allDir
            , dOut /= dIn
            , d <- maybeToList $ M.lookup (pPos dOut) dists
            ]
    ]
  where
    n = (+ 1) . maximum . map (view _x) $ S.toList pts
    pPos = \case
      North -> V2 (n `div` 2) 0
      South -> V2 (n `div` 2) (n - 1)
      East -> V2 (n - 1) (n `div` 2)
      West -> V2 0 (n `div` 2)

data RecMap
  = RecMapRec (Map Point RecMap)
  | RecMapMun (Set Point)
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

makeBaseFunctor ''RecMap

transitF :: RecMapF Transit -> Transit
transitF = \case
  RecMapMunF a -> mundaneTileCost a
  RecMapRecF mp -> recursiveTileCost mp

unfoldRecMap :: Map Char (Map Point Char, Set Point) -> (Int, Char) -> RecMapF (Int, Char)
unfoldRecMap bigMap (0, c) = RecMapMunF (snd $ bigMap ! c)
unfoldRecMap bigMap (n, c) = RecMapRecF (fmap (n - 1,) . fst $ bigMap ! c)

-- d=1, need (2,West,2,East)
-- (2,West,2,East)
-- * (West,V2 0 2)
-- * fromList [(((2 :| [],North),V2 0 3),4),(((2 :| [],South),V2 0 1),8),(((2 :| [],West),V2 1 2),6)]
-- (North,V2 0 3)
-- fromList [(((2 :| [],West),V2 1 3),4)]
-- * (West,V2 1 2)
-- * fromList [(((2 :| [],North),V2 1 3),4),(((2 :| [],South),V2 1 1),8),(((2 :| [],West),V2 2 2),6)]
-- (South,V2 0 1)
-- fromList [(((2 :| [],West),V2 1 1),4)]
-- (West,V2 1 3)
-- fromList [(((2 :| [],North),V2 1 4),4)]
-- (North,V2 1 3)
-- fromList [(((2 :| [],West),V2 2 3),4)]
-- (North,V2 1 4)
-- fromList []
-- (West,V2 1 1)
-- fromList []
-- * (West,V2 2 2)
-- * fromList [(((2 :| [],North),V2 2 3),4)]
-- (South,V2 1 1)
-- fromList []
-- (West,V2 2 3)
-- fromList [(((2 :| [],North),V2 2 4),4)]
-- * (North,V2 2 3)
-- * fromList [(((2 :| [],West),V2 3 3),4)]
-- (North,V2 2 4)
-- fromList [(((2 :| [],West),V2 3 4),4)]
-- * (West,V2 3 3)
-- * fromList [(((2 :| [],South),V2 3 2),4)]
-- (West,V2 3 4)
-- fromList []
-- * (South,V2 3 2)
-- * fromList [(((2 :| [],West),V2 4 2),4)]
-- [(28,[((2 :| [],West),V2 0 2),((2 :| [],West),V2 1 2),((2 :| [],West),V2 2 2),((2 :| [],North),V2 2 3),((2 :| [],West),V2 3 3),((2 :| [],South),V2 3 2),((2 :| [],West),V2 4 2)])]
recursiveTileCost :: Map Point Transit -> Transit
recursiveTileCost mp =
  M.mapMaybe NEM.nonEmptyMap $
    M.fromList
      [ ( dIn
        , M.mapMaybe NEM.nonEmptyMap $
            M.fromList
              [ ( i NE.<| is
                , M.fromList
                    [ ((j NE.<| js, dOut), oo - 1)
                    | dOut <- toList allDir
                    , (j, js) <- uncurry (pickOnSide dOut) =<< M.toList mp
                    , (i, dIn) /= (i, dOut)
                    , (oo, _) <- 
                    -- , (oo, _) <- traceShowId $ traceShow (i, dIn, j, dOut)
                        maybeToList $
                          aStar
                            (const 0)
                            (uncurry expand)
                            -- (traceShowId . uncurry expand)
                            ((is, dIn), pointAt dIn i)
                            (\((_, d), p) -> d == dOut && p == pointAt dOut j)
                    ]
                )
              | (i, is) <- uncurry (pickOnSide dIn) =<< M.toList mp
              ]
        )
      | dIn <- toList allDir
      ]
  where
    n = (+ 1) . maximum . map (view _x) $ M.keys mp
    pickOnSide :: Dir -> Point -> Transit -> [(Int, CoordChain)]
    pickOnSide = \case
      North -> \(V2 x y) -> \t -> do
        guard (y == 0)
        xss <- maybeToList $ M.lookup North t
        xs <- toList $ NEM.keys xss
        pure (x, xs)
      South -> \(V2 x y) -> \t -> do
        guard (y == n - 1)
        xss <- maybeToList $ M.lookup South t
        xs <- toList $ NEM.keys xss
        pure (x, xs)
      West -> \(V2 x y) -> \t -> do
        guard (x == 0)
        yss <- maybeToList $ M.lookup West t
        ys <- toList $ NEM.keys yss
        pure (y, ys)
      East -> \(V2 x y) -> \t -> do
        guard (x == n - 1)
        yss <- maybeToList $ M.lookup East t
        ys <- toList $ NEM.keys yss
        pure (y, ys)
    pointAt = \case
      North -> \x -> V2 x 0
      South -> \x -> V2 x (n - 1)
      West -> \y -> V2 0 y
      East -> \y -> V2 (n - 1) y
    expand :: (CoordChain, Dir) -> V2 Int -> Map ((CoordChain, Dir), V2 Int) Int
    expand (cs, d) p = case M.lookup p mp of
    -- expand (cs, d) p = traceShow (cs,d,p,M.lookup p mp) $ traceShowId $ case M.lookup p mp of
    -- expand (cs, d) p = traceShow (d, p) $ case M.lookup p mp of
      Nothing -> M.empty
      Just tr -> case M.lookup d tr of    -- enter from side d
        Nothing -> M.empty
        Just ccs -> case NEM.lookup cs ccs of     -- at coordinate
          Nothing -> M.empty
          Just k ->     -- we can exit here
            M.fromList
              [ (((cc', if goneOut then d' else d' <> South), if goneOut then p else p'), cost + 1)
              | ((cc', d'), cost) <- toList $ NEM.toList k
              , let p' = p + dirPoint' d'
                    goneOut = p' `M.notMember`mp
              ]

-- buildBigTransit
-- unfoldRecMap :: Map Char (Map Point Char, Set Point) -> (Int, Char) -> RecMapF (Int, Char)

bigTransitMap :: Map Char (Map Point Char, Set Point) -> Int -> Map Char Transit
bigTransitMap bigMap d = res M.! d
  where
    res = M.fromList
      [ (i, go i <$> bigMap)
        | i <- [0..d]
      ]
    go :: Int -> (Map Point Char, Set Point) -> Transit
    go 0 (_, pts) = mundaneTileCost pts
    go n (mp, _) = recursiveTileCost ((\c -> res M.! (n - 1) M.! c) <$> mp)
        -- (res M.! (n - 1)))

-- type Transit = Map Dir (NEMap CoordChain (NEMap (CoordChain, Dir) Int))

-- expand (d0,p0) = case M.lookup dp0 mp of
--   Nothing -> M.empty
--   Just ts -> case M.lookup d0 ts of
--      Nothing -> M.empty
--      Just qs -> qs

--       -- M.mapMaybe NEM.nonEmptyMap $ M.fromList
--       -- [ ()
--       --   | dIn <- toList allDir
--       -- ]

-- recursiveTileCost
--   :: Map Char (Map Point Char, Set Point)
--   -> Int  -- ^ how deep are we here..
--   -> Char
--   -> Map Dir (NEMap Dir Int)
-- recursiveTileCost bigMap = go
--   where
--     mtc = mundaneTileCost . snd <$> bigMap
--     go 0 t = mtc M.! t

-- -- | A* Search
-- aStar ::
--   forall n p.
--   (Ord n, Ord p, Num p) =>
--   -- | heuristic
--   (n -> p) ->
--   -- | neighborhood
--   (n -> Map n p) ->
--   -- | start
--   n ->
--   -- | target
--   (n -> Bool) ->
--   -- | the shortest path, if it exists, and its cost
--   Maybe (p, [n])

-- 92tt9
-- 2929t
-- TTt2T
-- ttt29
-- 99t9t

-- member :: Map Char (Map Point Char, Set Point) -> Int -> Char -> Point -> Bool
-- member bigMap = go
--   where
--     go 0 t p = p `S.member` snd (bigMap M.! t)
--     go n t p = go (n - 1) t' p1
--       where
--         t' = fst (bigMap M.! t) M.! p0
--         p0 = (`div` 19) <$> p
--         p1 = (`mod` 19) <$> p

day12a :: _ :~> _
day12a =
  MkSol
    { sParse =
        noFail $
          M.fromList . map parseChunk . chunksOf 3 . splitOn "\n\n"
    , sShow = show
    , sSolve = \bigMap -> do
        -- let transits = hylo transitF (unfoldRecMap bigMap) (4, 'T')
        -- traceM "=============================="
        -- traceM $ show transits
        -- traceM "=============================="
        let transits = bigTransitMap bigMap 9 M.! 'T'
        cands <-
          catMaybes
            . toList
            . fmap (NEM.lookup East . NEM.mapKeysWith min snd . snd)
            . NEM.toList
            <$> M.lookup West transits
        F1.minimum <$> NE.nonEmpty cands

        -- let bigMap' = fmap (second mundaneTileCost) bigMap
        --  in -- let bigMap' = fmap (second (tileCost 19)) bigMap
        --     bigMap'
        -- bfs (S.filter (member bigMap 9 'T') . cardinalNeighbsSet) 0 ((>= 19^8) . view _x)
    }

-- -- -- | A* Search
-- -- aStar ::
-- --   forall n p.
-- --   (Ord n, Ord p, Num p) =>
-- --   -- | heuristic
-- --   (n -> p) ->
-- --   -- | neighborhood
-- --   (n -> Map n p) ->
-- --   -- | start
-- --   n ->
-- --   -- | target
-- --   (n -> Bool) ->
-- --   -- | the shortest path, if it exists, and its cost
-- --   Maybe (p, [n])
-- --
-- bfs ::
--   forall n.
--   Ord n =>
--   -- | neighborhood
--   (n -> Set n) ->
--   -- | start
--   n ->
--   -- | target
--   (n -> Bool) ->
--   -- | the shortest path, if it exists
--   Maybe [n]

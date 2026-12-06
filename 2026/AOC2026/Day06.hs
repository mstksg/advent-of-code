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
  day06b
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
import qualified Data.Foldable1 as F1
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Linear as L
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

-- 1452-1468,1354
-- 1250-53,1525,647
-- 325-984

day06a :: _ :~> _
day06a =
  MkSol
    { sParse =
        noFail $
          IM.fromListWith (<>)
              . map ((\case x:y:_ -> (read x, IS.fromList $ map read (splitOn "," y))) . splitOn "-")
              . lines
    , sShow = show
    , sSolve =
        \mp ->
          let allItems = IM.foldMapWithKey (\k xs -> IS.insert k xs) mp
              allConns = IM.fromListWith (<>) do
                  (k, vs) <- IM.toList mp
                  v <- IS.toList vs
                  [(k,IS.singleton v),(v, IS.singleton k)]
              sideLength = round . sqrt . fromIntegral $ IS.size allItems
              -- (seedN, V2 sa sb) = head . IM.toList $ IM.mapMaybe ((\case [x,y] -> Just $ V2 x y; _ -> Nothing) . IS.toList) allConns
              -- seedSet = M.fromList [(0, seedN), (V2 0 1, sa), (V2 1 0, sb)]
              corners = IM.keys $ IM.mapMaybe ((\case [x,y] -> Just $ V2 x y; _ -> Nothing) . IS.toList) allConns
              bbSet :: Set Point
              bbSet = fillBoundingBox (V2 0 (fromIntegral (sideLength - 1)))
              dists = floodFillSteps (foldMap (S.fromList . IS.toList) . flip IM.lookup allConns) (S.fromList corners)
          in listToMaybe . map fst . sortOn (Down . snd) $ M.toList dists
              -- expand :: Map Point Int -> Set (Map Point Int)
              -- expand soFar = traceShow soFar $ case S.lookupMin $ bbSet `S.difference` M.keysSet soFar of
              --   Nothing -> S.empty
              --   Just newPoint ->
              --     let newNeighbs :: Map Point Int
              --         newNeighbs = M.restrictKeys soFar (cardinalNeighbsSet newPoint)
              --         candidateNeighbs :: IntMap IntSet
              --         candidateNeighbs = IM.restrictKeys allConns (IS.fromList $ toList newNeighbs)
              --      in case NE.nonEmpty (toList  candidateNeighbs) of
              --           Nothing -> S.empty
              --           Just p ->
              --             let good = F1.foldr1 IS.intersection p `IS.difference` IS.fromList (toList soFar)
              --              in S.fromList $ flip (M.insert newPoint) soFar <$> IS.toList good
              -- -- (_, filled):_ = execStateT (traverse pickIt (toList bb)) (allConns, IM.empty)
              -- targ = fromIntegral $ (sideLength `div` 2)
              -- -- findCenter = lookup targ . map swap . IM.toList filled
          -- -- in lookup targ $ map swap $ IM.toList filled
           -- -- in Just seedSet
           -- in M.lookup targ . last =<< bfs expand seedSet ((== bbSet) . M.keysSet)
    }
  where
    pickIt :: Point -> StateT (IntMap IntSet, IntMap Point) [] ()
    pickIt here = StateT \(!remaining, !placed) -> do
      (k, links) <- IM.toList remaining
      traceShowM k
      guard $ flip all (IS.toList links) \n ->
          case IM.lookup n placed of
            Nothing -> True
            Just l -> l `S.member` cardinalNeighbsSet here
      pure ((), (IM.delete k remaining, IM.insert k here placed))


-- -- | Breadth-first search, with loop detection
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

-- fillBoundingBox ::
--   (Foldable f, Applicative g, Ord a, Ord (g a), Traversable g, Enum a) =>
--   f (g a) ->
--   Set (g a)
-- fillBoundingBox ps = case boundingBox' ps of
--   Nothing -> S.empty
--   Just (V2 mins maxs) -> S.fromList $ sequenceA $ liftA2 enumFromTo mins maxs

day06b :: _ :~> _
day06b =
  MkSol
    { sParse = sParse day06a
    , sShow = intercalate "," . fmap show . toList
    , sSolve =
        \mp ->
          let allItems = IM.foldMapWithKey (\k xs -> IS.insert k xs) mp
              allConns = IM.fromListWith (<>) do
                  (k, vs) <- IM.toList mp
                  v <- IS.toList vs
                  [(k,IS.singleton v),(v, IS.singleton k)]
              sideLength = round . sqrt . fromIntegral $ IS.size allItems
              -- (seedN, V2 sa sb) = head . IM.toList $ IM.mapMaybe ((\case [x,y] -> Just $ V2 x y; _ -> Nothing) . IS.toList) allConns
              -- seedSet = M.fromList [(0, seedN), (V2 0 1, sa), (V2 1 0, sb)]
              corners = IM.keys $ IM.mapMaybe ((\case [x,y] -> Just $ V2 x y; _ -> Nothing) . IS.toList) allConns
              pathTo x y = (x:) . fromJust $ bfs (foldMap (S.fromList . IS.toList) . flip IM.lookup allConns) x (== y)
              -- Just center = listToMaybe . map fst . sortOn (Down . snd) $ M.toList dists
              edges = M.fromListWith (<>) do
                  c <- corners
                  d <- corners
                  let path = pathTo c d
                  guard $ length path == sideLength
                  pure (c, M.singleton d (pathTo c d))
              (topLeft, [(topRight, topEdge), (bottomLeft, _)]):_ = second M.toList <$> M.toList edges
              bottomRight:_ = filter (`notElem` [topLeft, topRight, bottomLeft]) corners
              bottomEdge = (edges M.! bottomLeft) M.! bottomRight
              rows = zipWith pathTo topEdge bottomEdge
              coords = M.fromList do
                (y, r) <- zip [0..] rows
                (x, c) <- zip [0..] r
                pure (V2 x y, c)
              -- topLeft:otherCorners = corners
              -- bbSet :: Set Point
              -- bbSet = fillBoundingBox (V2 0 (fromIntegral (sideLength - 1)))
              -- dists = floodFillSteps (foldMap (S.fromList . IS.toList) . flip IM.lookup allConns) (S.fromList corners)
              -- cornerDists = M.fromSet (floodFillSteps (foldMap (S.fromList . IS.toList) . flip IM.lookup allConns) . S.singleton) (S.fromList corners)

          -- in Just $ M.lookup 1 <$> cornerDists
          in listToMaybe do
                rot <- toList allD8
                let rotted = M.mapKeys (orientPoint rot) coords
                    -- Just minC = minCorner' (M.keysSet rotted)
                    -- shifted = M.mapKeys (subtract minC) rotted
                    pointPos = M.fromList . map swap $ M.toList rotted
                    onePos = pointPos M.! 1
                    -- shift = V2 11 20 - onePos
                    shift = V2 47 30 - onePos
                    shifted' = M.mapKeys (+ shift) rotted
                    pointPos' = M.fromList . map swap $ M.toList shifted'
                guard $ (pointPos' M.! 2) == V2 29 59
                guard $ (pointPos' M.! 3) == V2 56 35
                maybeToList $ M.lookup 2026 pointPos'
                -- guard $ (pointPos' M.! 2) == V2 10 22
                -- -- guard $ (pointPos' M.! 3) == V2 12 20
                -- traceShowM (rotted, onePos, shift, shifted')
                -- pure $ M.lookup 7 pointPos'
-- minCorner' :: (Foldable f, Applicative g, Ord a) => f (g a) -> Maybe (g a)
-- minCorner' = fmap minCorner . NE.nonEmpty . toList
                -- pure $ (`M.lookup` pointPos') <$> [1,2,3,2026]
              -- expand :: Map Point Int -> Set (Map Point Int)
              -- expand soFar = traceShow soFar $ case S.lookupMin $ bbSet `S.difference` M.keysSet soFar of
              --   Nothing -> S.empty
              --   Just newPoint ->
              --     let newNeighbs :: Map Point Int
              --         newNeighbs = M.restrictKeys soFar (cardinalNeighbsSet newPoint)
              --         candidateNeighbs :: IntMap IntSet
              --         candidateNeighbs = IM.restrictKeys allConns (IS.fromList $ toList newNeighbs)
              --      in case NE.nonEmpty (toList  candidateNeighbs) of
              --           Nothing -> S.empty
              --           Just p ->
              --             let good = F1.foldr1 IS.intersection p `IS.difference` IS.fromList (toList soFar)
              --              in S.fromList $ flip (M.insert newPoint) soFar <$> IS.toList good
              -- -- (_, filled):_ = execStateT (traverse pickIt (toList bb)) (allConns, IM.empty)
              -- targ = fromIntegral $ (sideLength `div` 2)
              -- -- findCenter = lookup targ . map swap . IM.toList filled
          -- -- in lookup targ $ map swap $ IM.toList filled
           -- -- in Just seedSet
           -- in M.lookup targ . last =<< bfs expand seedSet ((== bbSet) . M.keysSet)
    }

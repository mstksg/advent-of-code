{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day09
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 9.  See "AOC.Solver" for the types used in this module!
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
module AOC2026.Day09 (
  day09a,
  day09b,
)
where

import AOC.Prelude
import Data.Char
import qualified Data.Graph.Inductive as G
import Data.Group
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

day09a :: _ :~> _
day09a =
  MkSol
    { sParse =
        noFail $
          parseAsciiMap \case
            '.' -> Just Nothing
            c -> Just $ Just c
    , sShow = show
    , sSolve =
        fmap sum . traverse score . M.toList . M.mapMaybe id <=< fixedPointM propagate . fillBorder
    }

propagate :: Map Point (Maybe Char) -> Maybe (Map Point (Maybe Char))
propagate mp = M.unionWith (<|>) mp <$> newPoints
  where
    newPoints =
      M.fromListWith (<|>) <$> sequence do
        (p, Just _) <- M.toList mp
        d <- toList allDir
        let p' = dirPoint' d + p
            sures =
              sequence $
                M.fromList
                  [ (e, res)
                  | e <- toList allDir
                  , res <- case M.lookup (p' + dirPoint' e) mp of
                      Nothing -> [Just True]
                      Just Nothing -> []
                      Just (Just c') -> [((e <> South) `S.member`) <$> spread c']
                  ]
            newChosen = possibleSpreads =<< sures
        guard $ case M.lookup p' mp of
          Nothing -> False
          Just (Just _) -> False
          Just Nothing -> True
        picked <- for newChosen \nc -> S.lookupMin nc <$ guard (S.size nc == 1)
        pure ((p',) <$> picked)

fixedPointM :: (Monad m, Eq a) => (a -> m a) -> a -> m a
fixedPointM f = go
  where
    go x = do
      y <- f x
      if x == y then pure x else go y

fillBorder :: Map Point (Maybe Char) -> Map Point (Maybe Char)
fillBorder mp = M.unionWith (<|>) mp $ M.fromSet (const (Just '#')) exploded
  where
    exploded = (`S.difference` M.keysSet mp) . foldMap cardinalNeighbsSet $ M.keys mp

spread :: Char -> Maybe (Set Dir)
spread c = M.lookup c spreads
  where
    spreads =
      M.fromList . zip "|-F7LJ#" $
        S.fromList
          <$> [ [North, South]
              , [East, West]
              , [South, East]
              , [South, West]
              , [North, East]
              , [North, West]
              , []
              ]

possibleSpreads :: Map Dir Bool -> Maybe (Set Char)
possibleSpreads mp =
  S.fromList <$> flip filterM "|-F7LJ" \c ->
    spread c <&> \s ->
      all
        (\(d, x) -> S.member d s == x)
        $ M.toList mp

score :: (Point, Char) -> Maybe Int
score (V2 x y, c) = (* (1 + 1000 * x + y)) <$> M.lookup c base
  where
    base = M.fromList $ zip "|-F7LJ#" [2, 3, 5, 7, 11, 13, 0]

day09b :: _ :~> _
day09b =
  MkSol
    { sParse = sParse day09a
    , sShow = show
    , sSolve =
        \mp -> do
          deduced <- (`M.restrictKeys` M.keysSet mp) <$> fixedPointM propagate (fillBorder mp)
          let missing = M.keysSet $ M.filter isNothing deduced
              rocks = M.filter (== Just '#') mp
              expectedSize = M.size deduced - M.size rocks
              solved =
                execStateT
                  (traverse (fillIn expectedSize (M.keysSet deduced)) (toList missing))
                  (M.mapMaybe id deduced)
          fmap sum . traverse score . M.toList =<< listToMaybe solved
    }

fillIn :: Int -> Set Point -> Point -> StateT (Map Point Char) [] ()
fillIn expectedSize boundary p = StateT \mp -> do
  let sures =
        sequence $
          M.fromList
            [ (e, res)
            | e <- toList allDir
            , let p' = p + dirPoint' e
            , res <- case M.lookup p' mp of
                Nothing
                  | p' `S.member` boundary -> []
                  | otherwise -> [Just False]
                Just c' -> [((e <> South) `S.member`) <$> spread c']
            ]
  newChosen <- foldMap S.toList $ possibleSpreads =<< sures
  let mp' = M.insert p newChosen mp
  d0 <- toList $ S.lookupMin =<< spread newChosen
  let isALoop = followLoop mp' p d0
  guard case isALoop of
    Nothing -> True
    Just lp -> S.size lp == expectedSize
  pure ((), M.insert p newChosen mp)

followLoop :: Map Point Char -> Point -> Dir -> Maybe (Set Point)
followLoop mp p0 = go p0
  where
    go p d
      | p' == p0 = Just $ S.singleton p
      | otherwise = do
          c <- M.lookup p' mp
          d' <- S.lookupMin . S.delete (d <> South) =<< spread c
          S.insert p <$> go p' d'
      where
        p' = dirPoint' d + p

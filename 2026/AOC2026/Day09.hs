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
  day09b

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
import Data.Group
import Data.Char
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Linear as L
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

-- data TileState = Sure Char
--                | Unsure

day09a :: _ :~> _
day09a =
  MkSol
    { sParse =
        noFail $
          parseAsciiMap \case
              '.' -> Just Nothing
              c -> Just $ Just c
            -- '#' -> Just S.empty
            -- 'F' -> Just $ S.singleton 'F'
            -- 'L' -> Just $ S.singleton 'L'
            -- 'J' -> Just $ S.singleton 'J'
            -- '7' -> Just $ S.singleton '7'
            -- '|' -> Just $ S.singleton '|'
            -- '-' -> Just $ S.singleton '-'
            -- '.' -> Just $ S.fromList "F7LJ|-"
            -- _ -> Nothing
            -- '#' -> Just S.empty
            -- 'F' -> Just $ S.singleton 'F'
            -- 'L' -> Just $ S.singleton 'L'
            -- 'J' -> Just $ S.singleton 'J'
            -- '7' -> Just $ S.singleton '7'
            -- '|' -> Just $ S.singleton '|'
            -- '-' -> Just $ S.singleton '-'
            -- '.' -> Just $ S.fromList "F7LJ|-"
            -- _ -> Nothing
    , sShow = show
    -- , sShow = displayAsciiMap '.'
    , sSolve =
        noFail $
            sum . map score . M.toList . M.mapMaybe id . fixedPoint propagate . fillBorder
      -- noFail $ \mp0 -> trace (traceMp mp0) $
      --     M.mapMaybe (\p -> if S.null p then Just '#' else S.findMin p <$ guard (S.size p == 1)) . fixedPoint (\mp -> trace (traceMp mp) $ M.mapWithKey (resolve mp) mp) $ mp0
      -- noFail $ sum . map score . M.toList . M.mapMaybe (\p -> S.findMin p <$ guard (S.size p == 1)) . fixedPoint (\mp -> M.mapWithKey (resolve mp) mp)
-- -- | Repeat a function until you get the same result twice.
-- fixedPoint :: Eq a => (a -> a) -> a -> a
    }
  where
            -- flip M.mapWithKey (M.mapMaybe id mp) \p c ->
           -- in 3
    -- pickSingles = fmap $ \p -> case S.size p of 0 -> '#'; 1 -> S.findMin p; c -> intToDigit c
    -- traceMp = displayAsciiMap '.' . pickSingles
    -- resolve :: Map Point (Set Char) -> Point -> Set Char -> Set Char
    -- resolve mp p cs = S.intersection cs possibilities
    --   where
    --     hasDown = any (not . null . (`S.intersection` S.fromList "|JL")) $ M.lookup (p + V2 0 1) mp
    --     hasUp = any (not . null . (`S.intersection` S.fromList "|F7")) $ M.lookup (p - V2 0 1) mp
    --     hasRight = any (not . null . (`S.intersection` S.fromList "-J7")) $ M.lookup (p + V2 1 0) mp
    --     hasLeft = any (not . S.null . (`S.intersection` S.fromList "-FL")) $ M.lookup (p - V2 1 0) mp
    --     possibilities = S.fromList  $
    --         [ '|' | hasDown && hasUp ]
    --         <> [ '-' | hasLeft && hasRight ]
    --         <> [ 'J' | hasUp && hasLeft ]
    --         <> [ 'L' | hasUp && hasRight ]
    --         <> [ 'F' | hasDown && hasRight ]
    --         <> [ '7' | hasDown && hasLeft ]

propagate :: Map Point (Maybe Char) -> Map Point (Maybe Char)
propagate mp = M.unionWith (<|>) mp newPoints
  where
    -- newPoints = traceShowId $ M.fromListWith (<|>) do
    newPoints = M.fromListWith (<|>) do
      (p, Just _) <- M.toList mp
      d <- toList allDir
      -- d <- S.toList $ spread c
      let p' = dirPoint' d + p
          sures = M.fromList
            [ (e, res)
              | e <- toList allDir
            , res <- case M.lookup (p' + dirPoint' e) mp of
                Nothing -> [True]
                Just Nothing -> []
                Just (Just c') -> [(e <> South) `S.member` spread c']
            ]
          newChosen = possibleSpreads sures
      guard $ case M.lookup p' mp of
        Nothing -> False
        Just (Just _) -> False
        Just Nothing -> True
      -- traceM $ show (p', sures, newChosen)
      guard $ S.size newChosen == 1
      pure (p', S.lookupMin newChosen)

fillBorder mp = M.unionWith (<|>) mp $ M.fromSet (const (Just '#')) exploded
  where
    exploded = (`S.difference` M.keysSet mp) . foldMap cardinalNeighbsSet $ M.keys mp

spread :: Char -> Set Dir
spread = \case
    '|' ->  S.fromList [North,South]
    '-' ->  S.fromList [East,West]
    'F' ->  S.fromList [South, East]
    '7' ->  S.fromList [South,West]
    'L' ->  S.fromList [North, East]
    'J' ->  S.fromList [North, West]
    '#' -> S.empty

possibleSpreads :: Map Dir Bool -> Set Char
possibleSpreads mp = S.fromList
  [ c
  | c <- "|-F7LJ"
  , all (\(d, x) -> S.member d (spread c)  == x
            ) $ M.toList mp
  ]


unSpread :: Set Dir -> Char
unSpread s = case M.lookup s mp of
               Nothing -> error $ "Unknown spread: " <> show s
               Just o -> o

  where
    mp = M.fromList
      [ (spread c, c)
        | c <- "|-F7LJ#"
      ]

score :: (Point, Char) -> Int
score (V2 x y, c) = base c * (1 + 1000 * x + y)
  where
  base = \case
    '|' ->  2
    '-' ->  3
    'F' ->  5
    '7' ->  7
    'L' ->  11
    'J' ->  13
    '#' ->  0

-- However, these are only the base print times; to find the actual print time
-- of a tile, you need to multiply the base print time by the tile's position
-- factor. The position factor starts at 1; it goes up by 1 for each tile
-- between this tile and the top edge of the board, and it goes up by 1000 for
-- each tile between this tile and the left edge of the board.

-- So, the print time of a tile in the top-left corner would be multiplied by
-- a position factor of 1 (1 + 0 + 0), whereas the print time of a tile in the
-- bottom-right corner of a board which is 26 tiles tall and 3 tiles wide
-- would be multiplied by a position factor of 2026 (1 + 25 + 2000). (If that
-- bottom-right tile were a J shape, it would take a total of 26338
-- microseconds (13 * 2026) to print that one trace.)

day09b :: _ :~> _
day09b =
  MkSol
    { sParse = sParse day09a
    -- , sShow = displayAsciiMap '.'
    , sShow = show
    , sSolve =
        \mp ->
          let deduced = (`M.restrictKeys` M.keysSet mp) . fixedPoint propagate . fillBorder $ mp
              missing = M.keysSet $ M.filter isNothing deduced
              rocks = M.filter (== Just '#') mp
              expectedSize = M.size deduced - M.size rocks
              solved = execStateT (traverse (fillIn expectedSize (M.keysSet deduced)) (toList missing)) (M.mapMaybe id deduced)
           in sum . map score . M.toList <$> listToMaybe solved
            -- sum . map score . M.toList . M.mapMaybe id . fixedPoint propagate . fillBorder
           -- in M.size $ M.filter isNothing deduced
    }

-- F-7#F7
-- L-JFJ|
-- F--JFJ
-- L--7L7
-- F-7L7|
-- L-J#LJ

fillIn :: Int -> Set Point -> Point -> StateT (Map Point Char) [] ()
fillIn expectedSize boundary p = StateT \mp -> do
    let sures = M.fromList
            [ (e, res)
              | e <- toList allDir
            , let p' = p + dirPoint' e
            , res <- case M.lookup p' mp of
                Nothing
                  | p' `S.member` boundary -> []
                  | otherwise -> [False]
                Just c' -> [(e <> South) `S.member` spread c']
            ]
    newChosen <- S.toList $ possibleSpreads sures
    let mp' = M.insert p newChosen mp
        -- follow p' = case M.lookup p' mp' of
        --   Nothing -> S.empty
        --   Just c -> S.map ((p' +) . dirPoint') $ spread c
        isALoop = followLoop mp' p (S.findMin (spread newChosen))
    guard case isALoop of
      Nothing -> True
      Just lp -> S.size lp == expectedSize
    -- traceM $ show (p,newChosen)
    -- guard $ allContact
    pure ((), M.insert p newChosen mp)
  where

followLoop :: Map Point Char -> Point -> Dir -> Maybe (Set Point)
followLoop mp p0 = go p0
  where
    go p d
        | p' == p0 = Just $ S.singleton p
        | otherwise = do
            c <- M.lookup p' mp
            d' <- S.lookupMin $ S.delete (d <> South) $ spread c
            S.insert p <$> go p' d'
      where
        p' = dirPoint' d + p


--       let p' = dirPoint' d + p
--           sures = M.fromList
--             [ (e, res)
--               | e <- toList allDir
--             , res <- case M.lookup (p' + dirPoint' e) mp of
--                 Nothing -> [True]
--                 Just Nothing -> []
--                 Just (Just c') -> [(e <> South) `S.member` spread c']
--             ]
--           newChosen = possibleSpreads sures
--       guard $ case M.lookup p' mp of
--         Nothing -> False
--         Just (Just _) -> False
--         Just Nothing -> True
--       -- traceM $ show (p', sures, newChosen)
--       guard $ S.size newChosen == 1

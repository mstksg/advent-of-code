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

data Pipe = NE | NS | ES | EW | SW | NW
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data Tile = Rock | Pipe Pipe
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

makePrisms ''Tile

data Cell = Unknown | Known Tile
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

cellTile :: Cell -> Maybe Tile
cellTile = \case
  Unknown -> Nothing
  Known t -> Just t

pipeChar :: Map Char Pipe
pipeChar = M.fromList [('|', NS), ('-', EW), ('F', ES), ('7', SW), ('L', NE), ('J', NW)]

tileChar :: Map Char Tile
tileChar = M.insert '#' Rock $ Pipe <$> pipeChar

cellChar :: Map Char Cell
cellChar = M.insert '.' Unknown $ Known <$> tileChar

day09a :: _ :~> _
day09a =
  MkSol
    { sParse =
        noFail $
          parseAsciiMap (`M.lookup` cellChar)
    , sShow = show
    , sSolve =
        noFail \mp ->
          sum . M.mapWithKey score . M.mapMaybe (preview _Pipe) $
            deduce (M.keysSet mp) (M.mapMaybe cellTile mp)
    }

-- | Propagates out unambiguous deductions from all currently deduced points
deduce :: Set Point -> Map Point Tile -> Map Point Tile
deduce grid mp0 = go mp0 (grid `S.difference` M.keysSet mp0)
  where
    go mp frontier
      | M.null new = mp
      | otherwise = go mp' frontier'
      where
        new =
          M.mapMaybe (fmap Pipe . exactlyOne . possibleSpreads)
            . M.fromSet (sures grid mp)
            $ frontier
        mp' = new <> mp
        frontier' =
          (grid `S.intersection` foldMap cardinalNeighbsSet (M.keysSet new))
            `S.difference` M.keysSet mp'

sures :: Set Point -> Map Point Tile -> Point -> Map Dir Bool
sures grid mp p =
  M.fromList
    [ (e, res)
    | e <- toList allDir
    , let p' = p + dirPoint' e
    , res <- case M.lookup p' mp of
        Nothing
          | p' `S.member` grid -> []
          | otherwise -> [False]
        Just c' -> [reverseDir e `S.member` spread' c']
    ]

spread :: Pipe -> Set Dir
spread =
  S.fromList . \case
    NS -> [North, South]
    EW -> [East, West]
    ES -> [South, East]
    SW -> [South, West]
    NE -> [North, East]
    NW -> [North, West]

spread' :: Tile -> Set Dir
spread' = foldMapOf _Pipe spread

possibleSpreads :: Map Dir Bool -> Set Pipe
possibleSpreads mp =
  S.fromList
    [ c
    | c <- [minBound .. maxBound]
    , and [S.member d (spread c) == x | (d, x) <- M.toList mp]
    ]

score :: Point -> Pipe -> Int
score (V2 x y) c = base c * (1 + 1000 * x + y)
  where
    base = \case
      NS -> 2
      EW -> 3
      ES -> 5
      SW -> 7
      NE -> 11
      NW -> 13

day09b :: _ :~> _
day09b =
  MkSol
    { sParse = sParse day09a
    , sShow = show
    , sSolve =
        \mp -> do
          let grid = M.keysSet mp
              deduced = deduce grid (M.mapMaybe cellTile mp)
              missing = grid `S.difference` M.keysSet deduced
              rocks = M.filter (== Known Rock) mp
              expectedSize = S.size grid - M.size rocks
              solved =
                foldr ((>=>) . fillIn grid expectedSize) pure missing deduced
          sum . M.mapWithKey score . M.mapMaybe (preview _Pipe) <$> listToMaybe solved
    }

fillIn :: Set Point -> Int -> Point -> Map Point Tile -> [Map Point Tile]
fillIn grid expectedSize p mp =
  [ mp'
  | newChosen <- S.toList . possibleSpreads $ sures grid mp p
  , let mp' = M.insert p (Pipe newChosen) mp
  , d0 <- maybeToList . S.lookupMin $ spread newChosen
  , all (== expectedSize) (S.size <$> followLoop mp' p d0)
  ]

followLoop :: Map Point Tile -> Point -> Dir -> Maybe (Set Point)
followLoop mp p0 = go p0
  where
    go p d
      | p' == p0 = Just $ S.singleton p
      | otherwise = do
          c <- M.lookup p' mp
          d' <- S.lookupMin . S.delete (reverseDir d) $ spread' c
          S.insert p <$> go p' d'
      where
        p' = dirPoint' d + p

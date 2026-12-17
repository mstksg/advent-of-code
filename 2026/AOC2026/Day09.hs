-- |
-- Module      : AOC2026.Day09
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 9.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day09 (
  day09a,
  day09b,
)
where

import AOC.Common (exactlyOne, foldAlt)
import AOC.Common.Point (
  Dir (..),
  Point,
  allDir,
  cardinalNeighbsSet,
  dirPoint',
  parseAsciiMap,
  reverseDir,
 )
import AOC.Solver (noFail, type (:~>) (..))
import Control.DeepSeq (NFData)
import Control.Lens (foldMapOf, makePrisms, preview)
import Control.Monad (MonadPlus, guard, unless)
import Control.Monad.Reader (MonadReader, ask, runReaderT)
import Control.Monad.State (MonadState, execStateT, get, modify)
import Data.Foldable (for_, toList, traverse_)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import GHC.Generics (Generic)
import Linear.V2 (V2 (..))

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

day09a :: Map Point Cell :~> Int
day09a =
  MkSol
    { sParse =
        noFail $
          parseAsciiMap (`M.lookup` cellChar)
    , sShow = show
    , sSolve =
        \mp ->
          let loopCells = M.keysSet $ M.filter (/= Known Rock) mp
           in sum . M.mapWithKey score . M.mapMaybe (preview _Pipe)
                <$> execStateT (runReaderT (deduce loopCells) loopCells) (M.mapMaybe cellTile mp)
    }

-- | Propagates out unambiguous deductions from all currently deduced points
deduce ::
  (MonadReader (Set Point) m, MonadState (Map Point Tile) m, MonadPlus m) =>
  Set Point ->
  m ()
deduce frontier0 = do
  loopCells <- ask
  mp <- get
  let frontier = S.filter (\p -> p `S.member` loopCells && p `M.notMember` mp) frontier0
  cands <- sequenceA $ M.fromSet (fmap possibleSpreads . sures) frontier
  guard $ not (any S.null cands)
  let new = M.mapMaybe (fmap Pipe . exactlyOne) cands
  unless (M.null new) do
    modify (new <>)
    traverse_ checkLoop (M.keys new) -- technically not required for part 1
    deduce $ foldMap cardinalNeighbsSet (M.keysSet new)

sures :: (MonadReader (Set Point) m, MonadState (Map Point Tile) m) => Point -> m (Map Dir Bool)
sures p = do
  loopCells <- ask
  mp <- get
  pure $
    M.fromList
      [ (e, res)
      | e <- toList allDir
      , let p' = p + dirPoint' e
      , res <- case M.lookup p' mp of
          Nothing
            | p' `S.member` loopCells -> []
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

day09b :: Map Point Cell :~> Int
day09b =
  MkSol
    { sParse = sParse day09a
    , sShow = show
    , sSolve =
        \mp ->
          let loopCells = M.keysSet $ M.filter (/= Known Rock) mp
           in sum . M.mapWithKey score . M.mapMaybe (preview _Pipe)
                <$> listToMaybe (execStateT (runReaderT search loopCells) (M.mapMaybe cellTile mp))
    }
  where
    search = do
      deduce =<< ask
      fillAll

fillAll ::
  (MonadReader (Set Point) m, MonadState (Map Point Tile) m, MonadPlus m) =>
  m ()
fillAll = do
  loopCells <- ask
  mp <- get
  for_ (S.lookupMin (loopCells `S.difference` M.keysSet mp)) \p -> do
    newChosen <- foldAlt . possibleSpreads =<< sures p
    modify $ M.insert p (Pipe newChosen)
    checkLoop p
    deduce $ cardinalNeighbsSet p
    fillAll

checkLoop ::
  (MonadReader (Set Point) m, MonadState (Map Point Tile) m, MonadPlus m) =>
  Point ->
  m ()
checkLoop p = do
  loopCells <- ask
  mp <- get
  for_ (followLoop mp p) \l ->
    guard $ l == loopCells

followLoop :: Map Point Tile -> Point -> Maybe (Set Point)
followLoop mp p0 = go p0 =<< S.lookupMin . spread' =<< M.lookup p0 mp
  where
    go p d
      | p' == p0 = Just $ S.singleton p
      | otherwise = do
          c <- M.lookup p' mp
          d' <- S.lookupMin . S.delete (reverseDir d) $ spread' c
          S.insert p <$> go p' d'
      where
        p' = dirPoint' d + p

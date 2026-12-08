-- |
-- Module      : AOC2026.Day07
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 7.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day07 (
  day07a,
  day07b,
)
where

import AOC.Common (firstJust)
import AOC.Common.Point (Point, parsePoint)
import AOC.Solver (type (:~>) (..))
import Control.Monad (guard, join)
import Data.Bifunctor (second)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List (intercalate, uncons)
import Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Set.NonEmpty (NESet)
import qualified Data.Set.NonEmpty as NES
import Data.Traversable (for)
import Linear.V2 (V2 (..))

data Con a
  = At Point
  | Halfway a a
  | Relative Point a
  deriving stock (Show, Eq, Ord, Functor, Foldable)

parseConstraint :: String -> Maybe (String, Con String)
parseConstraint str = do
  withKey <- uncons (words str)
  for withKey \case
    ["is", "at", v] -> At <$> parsePoint v
    ["is", "between", q, "and", r] -> Just $ Halfway q r
    ["is", v, "from", q] -> (`Relative` q) <$> parsePoint v
    _ -> Nothing

data Row c a = Row {rowConst :: V2 a, rowCoef :: Map c a}
  deriving stock (Eq, Ord, Show, Functor)

addRow :: (Num a, Ord c) => Row c a -> Row c a -> Row c a
addRow (Row r1 cs1) (Row r2 cs2) = Row (r1 + r2) (M.unionWith (+) cs1 cs2)

killZero :: (Eq a, Num a) => Row c a -> Row c a
killZero r = r{rowCoef = M.filter (/= 0) (rowCoef r)}

coeffs :: Ord c => Con c -> Row c Rational
coeffs = \case
  At r -> Row (fromIntegral <$> r) M.empty
  Halfway a b -> Row 0 $ M.fromList [(a, 1 / 2), (b, 1 / 2)]
  Relative r a -> Row (fromIntegral <$> r) $ M.singleton a 1

addSelf :: (Num a, Ord c) => c -> Row c a -> Row c a
addSelf x r = r{rowCoef = M.insertWith (+) x (-1) $ rowCoef r}

-- | picks out a single privileged row for a key and uses it to reduce
-- everthing else out of it.
reduceVar :: forall c. (Ord c) => c -> [Row c Rational] -> [Row c Rational]
reduceVar k clist = case firstJust (traverse goodRow) (zip [0 ..] clist) of
  Nothing -> clist
  Just (i, r) -> map (applyRow i r) (zip [0 ..] clist)
  where
    goodRow :: Row c Rational -> Maybe (Row c Rational)
    goodRow r = do
      guard (all (== 0) lt)
      x <- eq
      guard $ x /= 0
      pure $ fmap (/ x) r
      where
        (lt, eq, _) = M.splitLookup k (rowCoef r)
    applyRow :: Int -> Row c Rational -> (Int, Row c Rational) -> Row c Rational
    applyRow n g (i, r) = case M.lookup k (rowCoef r) of
      Nothing -> r
      Just 0 -> killZero r
      Just y
        | n == i -> killZero r
        | otherwise -> killZero $ addRow ((* negate y) <$> g) r

day07 :: String -> [(String, Con String)] :~> V2 Int
day07 target =
  MkSol
    { sParse = traverse parseConstraint . lines
    , sShow = intercalate "," . fmap show . toList
    , sSolve =
        \conList ->
          let coefList = map (uncurry addSelf . second coeffs) conList
              allKeys = foldMap (M.keysSet . rowCoef) coefList
              reduced = filter (not . M.null . rowCoef) $ S.foldl' (flip reduceVar) coefList allKeys
           in flip firstJust reduced $ \Row{..} -> do
                guard $ M.keysSet rowCoef == S.singleton target
                x <- M.lookup target rowCoef
                pure (round . (/ negate x) <$> rowConst)
    }

day07a :: Map String (NESet (Con String)) :~> Point
day07a =
  MkSol
    { sParse =
        fmap (M.fromListWith (<>) . map (second NES.singleton)) . traverse parseConstraint . lines
    , sShow = intercalate "," . fmap show . toList
    , sSolve =
        \mp ->
          let res = mp <&> \constr -> S.lookupMin . foldr1 S.intersection =<< traverse go (NES.toList constr)
              look q = join $ M.lookup q res
              go = \case
                At p -> Just $ S.singleton p
                Halfway q r -> S.singleton . fmap (`div` 2) <$> ((+) <$> look q <*> look r)
                Relative v q -> S.singleton . (+ v) <$> look q
           in look "SHOVEL"
    }

day07b :: [(String, Con String)] :~> V2 Int
day07b = day07 "X"

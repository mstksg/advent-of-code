module AOC.Common.Interval (
  integerSingleton,
  halfOpen,
  shiftIset,
  shiftIntegerSet,
  integerWidth,
)
where

import Data.Interval (Extended (..), Interval, (<=..<))
import qualified Data.Interval as IV
import Data.IntervalSet (IntervalSet)
import qualified Data.IntervalSet as IVS

-- | Useful for delaing with integer intervals
--
-- @
-- 'integerSingleton' = 'halfOpen' . 'IV.singleton'
-- @
integerSingleton :: Integral a => a -> Interval a
integerSingleton x = Finite x <=..< Finite (x + 1)

-- | Useful for dealing with integer intervals
halfOpen :: Integral a => Interval a -> Interval a
halfOpen iv = lo <=..< hi
  where
    lo = case IV.lowerBound' iv of
      (Finite l, IV.Open) -> Finite (l + 1)
      (b, _) -> b
    hi = case IV.upperBound' iv of
      (Finite u, IV.Closed) -> Finite (u + 1)
      (b, _) -> b

shiftIset :: (Ord a, Ord b) => (Interval a -> Interval b) -> IntervalSet a -> IntervalSet b
shiftIset f = IVS.fromList . map f . IVS.toList

-- | 'shiftIset' but assuming integer intervals
shiftIntegerSet ::
  (Ord a, Integral b) => (Interval a -> Interval b) -> IntervalSet a -> IntervalSet b
shiftIntegerSet f = shiftIset (halfOpen . f)

-- | Nothing = infinite
integerWidth :: Integral a => Interval a -> Maybe a
integerWidth iv = case (IV.lowerBound' iv, IV.upperBound' iv) of
  ((Finite l, IV.Open), (Finite u, IV.Open)) -> Just $ u - l - 1
  ((Finite l, IV.Closed), (Finite u, IV.Open)) -> Just $ u - l
  ((Finite l, IV.Open), (Finite u, IV.Closed)) -> Just $ u - l
  ((Finite l, IV.Closed), (Finite u, IV.Closed)) -> Just $ u - l + 1
  _ -> Nothing

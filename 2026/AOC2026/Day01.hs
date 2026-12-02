-- |
-- Module      : AOC2026.Day01
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 1.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day01 (
  day01a,
  day01b,
)
where

import AOC.Common (readAll)
import AOC.Solver (noFail, type (:~>) (..))
import Control.Monad (foldM)
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as MVU

-- | Best three (key, item) pairs kept sorted ascending by key
data Best3 = Best3
  { firstKey :: {-# UNPACK #-} !Int
  , firstItem :: {-# UNPACK #-} !Int
  , secondKey :: {-# UNPACK #-} !Int
  , secondItem :: {-# UNPACK #-} !Int
  , thirdKey :: {-# UNPACK #-} !Int
  , thirdItem :: {-# UNPACK #-} !Int
  }

-- | Smaller key wins
better :: Int -> Int -> Int -> Int -> Bool
better k1 i1 k2 i2 = k1 < k2 || (k1 == k2 && i1 < i2)
{-# INLINE better #-}

empty3 :: Best3
empty3 = Best3 maxBound maxBound maxBound maxBound maxBound maxBound

-- | Insert a (key, item) pair, shoving off the lowest
insert3 :: Int -> Int -> Best3 -> Best3
insert3 k x t@Best3{..}
  | not (better k x thirdKey thirdItem) = t
  | not (better k x secondKey secondItem) = t{thirdKey = k, thirdItem = x}
  | not (better k x firstKey firstItem) =
      t{secondKey = k, secondItem = x, thirdKey = secondKey, thirdItem = secondItem}
  | otherwise = Best3 k x firstKey firstItem secondKey secondItem
{-# INLINE insert3 #-}

-- | Insert or move up an item whose key only got better
upsert3 :: Int -> Int -> Best3 -> Best3
upsert3 k x t@Best3{..}
  | x == firstItem = t{firstKey = k}
  | x == secondItem =
      if better k x firstKey firstItem
        then Best3 k x firstKey firstItem thirdKey thirdItem
        else t{secondKey = k}
  | x == thirdItem =
      if
        | better k x firstKey firstItem -> Best3 k x firstKey firstItem secondKey secondItem
        | better k x secondKey secondItem ->
            t{secondKey = k, secondItem = x, thirdKey = secondKey, thirdItem = secondItem}
        | otherwise -> t{thirdKey = k}
  | otherwise = insert3 k x t
{-# INLINE upsert3 #-}

items3 :: Best3 -> [Int]
items3 Best3{..} =
  [ i | (k, i) <- [(firstKey, firstItem), (secondKey, secondItem), (thirdKey, thirdItem)], k /= maxBound
  ]

-- | heh heh heh because the actual values that occur are sparse, we can just
-- allocate a vector where each index is a value an we increment it by one on
-- every sighting. then we can add a folcing function to build up the top 3 as
-- we go along.
--
-- For part 2 we can just give const to not fold anything.
countWith :: (Int -> Int -> a -> a) -> a -> [Int] -> (a, VU.Vector Int)
countWith f z xs = VU.createT do
  mv <- MVU.replicate (maximum xs + 1) 0
  let step acc x = do
        count <- (+ 1) <$> MVU.unsafeRead mv x
        MVU.unsafeWrite mv x count
        pure $! f x count acc
  acc <- foldM step z xs
  pure (acc, mv)
{-# INLINE countWith #-}

day01a :: [Int] :~> Int
day01a =
  MkSol
    { sParse = readAll . lines
    , sShow = show
    , sSolve =
        noFail $
          product . items3 . fst . countWith online empty3
    }
  where
    online x count = upsert3 (negate count) x

day01b :: [Int] :~> Int
day01b =
  MkSol
    { sParse = sParse day01a
    , sShow = show
    , sSolve =
        noFail $
          product . items3 . uncurry (VU.ifoldl' findBest) . countWith (\_ _ t -> t) empty3
    }
  where
    findBest t x count
      | count == 0 = t
      | otherwise = insert3 count x t

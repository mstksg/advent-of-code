-- |
-- Module      : AOC2026.Day03
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 3.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day03 (
  day03a,
  day03b,
)
where

import AOC.Common.Point (parseScanLineSet, scanLineMember)
import AOC.Solver (noFail, type (:~>) (..))
import Control.Monad (guard)
import Data.IntMap (IntMap)
import qualified Data.IntMap as IM
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Data.List (tails)
import Linear.V2 (V2 (..), perp)

day03a :: IntMap IntSet :~> Int
day03a =
  MkSol
    { sParse = noFail $ parseScanLineSet (== '#')
    , sShow = show
    , sSolve =
        noFail \pts -> length do
          (y, xs) <- IM.toList pts
          x : xs' <- tails $ IS.toList xs
          x' <- xs'
          let y' = y + x' - x
          guard $ V2 x y' `scanLineMember` pts
          guard $ V2 x' y' `scanLineMember` pts
    }

day03b :: IntMap IntSet :~> Int
day03b =
  MkSol
    { sParse = sParse day03a
    , sShow = show
    , sSolve =
        noFail \pts ->
          length do
            yxs@((y, xs) : _) <- tails $ IM.toList pts
            x <- IS.toList xs
            let p = V2 x y
            (y', xs') <- yxs
            x' <- IS.toList . snd . IS.split x $ xs'
            let p' = V2 x' y'
                d = perp $ p' - p
            guard $ (p + d) `scanLineMember` pts
            guard $ (p' + d) `scanLineMember` pts
    }

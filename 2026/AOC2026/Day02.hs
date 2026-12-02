-- |
-- Module      : AOC2026.Day02
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 2.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day02 (
  day02a,
  day02b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import qualified Control.Foldl as F
import Data.Finite (Finite, finites)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)

colors :: Map Char (Finite 6)
colors = M.fromList $ zip "roygbv" finites

score :: [Finite 6] -> Int
score xs = sum $ zipWith go (0 : xs) xs
  where
    go prev next = fromIntegral (next - (prev + 1)) + 1

day02a :: [Finite 6] :~> Int
day02a =
  MkSol
    { sParse = traverse (`M.lookup` colors)
    , sShow = show
    , sSolve = noFail score
    }

day02b :: [Int] :~> Int
day02b =
  MkSol
    { sParse = fmap (map fromIntegral) . traverse (`M.lookup` colors)
    , sShow = show
    , sSolve = noFail $ F.fold do
        count <- F.length
        lastItem <- fromMaybe 0 <$> F.prefilter (> 0) F.minimum
        pure $ 6 * (count - 1) + lastItem
    }

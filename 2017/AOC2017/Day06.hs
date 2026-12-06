-- |
-- Module      : AOC2017.Day06
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 6.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day06 (
  day06a,
  day06b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import qualified Data.Map as M
import qualified Data.Vector as V
import Text.Read (readMaybe)

step :: V.Vector Int -> V.Vector Int
step v =
  V.accum
    (+)
    v'
    [ (i `mod` V.length v, 1)
    | i <- [maxIx + 1 .. maxIx + maxBlocks]
    ]
  where
    maxIx = V.maxIndex v
    maxBlocks = v V.! maxIx
    v' = v V.// [(maxIx, 0)]

-- | Returns the location of the first loop, and the length of the loop
findLoop :: Ord a => [a] -> (Int, Int)
findLoop = go 0 M.empty
  where
    go _ _ [] = error "Infinite list expected."
    go n m (x : xs) = case M.lookup x m of
      Just l -> (n, l)
      Nothing -> go (n + 1) (M.insert x 1 m') xs
      where
        m' = succ <$> m

day06a :: V.Vector Int :~> Int
day06a =
  MkSol
    { sParse = fmap V.fromList . traverse readMaybe . words
    , sShow = show
    , sSolve = noFail $ fst . findLoop . iterate step
    }

day06b :: V.Vector Int :~> Int
day06b =
  MkSol
    { sParse = sParse day06a
    , sShow = show
    , sSolve = noFail $ snd . findLoop . iterate step
    }

-- |
-- Module      : AOC2017.Day24
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 24.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day24 (
  day24a,
  day24b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Control.Applicative (Alternative (..))
import Control.Monad.Trans.State (StateT (..), evalStateT)
import Data.Bifunctor (first)
import Data.List.Split (splitOn)
import Data.Ord (Down (..))
import Data.Tuple (swap)

type Comp = (Int, Int)

-- | All possible ways of selecting a single item from a list
select :: [a] -> [(a, [a])]
select = go []
  where
    go _ [] = []
    go xs (y : ys) = (y, xs ++ ys) : go (y : xs) ys

bridge :: Int -> StateT [Comp] [] Int
bridge frm = do
  (x, y) <- StateT select
  next <-
    if
      | x == frm -> return y
      | y == frm -> return x
      | otherwise -> empty
  rest <-
    return 0 -- account for a bridge that ends here
      <|> bridge next -- account for a continued bridge
  return $ x + y + rest

day24a :: [Comp] :~> Int
day24a =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        noFail $
          maximum
            . evalStateT (bridge 0)
    }

day24b :: [Comp] :~> Int
day24b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        noFail $
          snd
            . maximum
            . map (first (Down . length) . swap) -- sort by lowest leftovers
            . runStateT (bridge 0) -- runState gives leftover components
    }

parse :: String -> [Comp]
parse = map parseLine . lines
  where
    parseLine (splitOn "/" -> (x : y : _)) = (read x, read y)
    parseLine _ = error "No parse"

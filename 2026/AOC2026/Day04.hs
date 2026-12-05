-- |
-- Module      : AOC2026.Day04
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 4.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day04 (
  day04a,
  day04b,
)
where

import AOC.Common (slices)
import AOC.Solver (noFail, type (:~>) (..))
import Data.Function (fix)
import Data.List (find)

-- | Checks if @prefix ++ suffix@ can be periodic with period N (the length
-- of the prefix). Backfills all ?s with their solved value N steps back, and
-- any conflict with that value with a '!', then looks for a '!'.
--
-- ie, with prefix "?g?" and suffix "rgy?g?rgb", it would concatenate to get
-- "?g?rgy?g?rgb", then "backfill" the ?s with their values three steps back
-- to get "?g?rgyrgyrgb", and mark the b/y conflict to get "?g?rgyrgyrg!"
--
-- @
-- ?g?rgy?g?rgb
--    r<-^
--      y<-^
-- ?g?rgyrgyrg!
--         ^--^ conflict
-- @
--
-- Lazy and short-circuiting.
goodPrefix :: String -> String -> Bool
goodPrefix prefix suffix = notElem '!' $ fix \res ->
  prefix ++ zipWith pick suffix res
  where
    pick '?' p = p -- backfill please
    pick r p
      | p == r = r -- consistent
      | p == '?' = r -- nothing to conflic with
      | otherwise = '!' -- conflict

bestCost :: String -> Int
bestCost xs =
  maybe (length xs) fst
    . find (uncurry goodPrefix . snd)
    . drop 1
    . zip [0 ..]
    . slices
    $ xs

day04a :: [String] :~> Int
day04a =
  MkSol
    { sParse = noFail lines
    , sShow = show
    , sSolve = noFail $ sum . map bestCost
    }

day04b :: String :~> Int
day04b =
  MkSol
    { sParse = noFail $ concat . lines
    , sShow = show
    , sSolve = noFail bestCost
    }

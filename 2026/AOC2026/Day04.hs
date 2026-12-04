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

-- | Returns @prefix ++ suffix@, but, using the length of the prefix as a
-- period N, replace all ?s with their solved value N steps back.
--
-- ie, with prefix "?g?" and suffix "rgy?g?rgb", it would concatenate to get
-- "?g?rgy?g?rgb", then "backfill" the ?s with their values three steps back
-- to get "?g?rgyrgyrgb"
--
-- @
-- ?g?rgy?g?rgb
--    r<-^
--      y<-^
-- ?g?rgyrgyrgb
-- @
backfill :: String -> String -> String
backfill prefix suffix = fix \res ->
  prefix ++ zipWith pick suffix res
  where
    pick '?' p = p -- backfill please
    pick r _ = r -- no need

-- | Once we backfill, we can just compare the backfilled string to its lagged
-- version, ignoring ?s
goodPrefix :: String -> String -> Bool
goodPrefix prefix suffix = and $ zipWith goodMatch (backfill prefix suffix) suffix
  where
    goodMatch '?' _ = True
    goodMatch _ '?' = True
    goodMatch r c = r == c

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

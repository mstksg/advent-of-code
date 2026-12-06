-- |
-- Module      : AOC2017.Day14
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 14.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day14 (
  day14a,
  day14b,
)
where

import AOC.Common.Point (contiguousRegions)
import AOC.Solver (noFail, type (:~>) (..))
import AOC.Util (strip)
import AOC2017.Common.KnotHash (knothash)
import qualified Data.Set as S
import Linear (V2 (..))
import Text.Printf (printf)

mkGrid :: String -> [[Bool]]
mkGrid k = map mkRow [0 .. 127]
  where
    mkRow :: Int -> [Bool]
    mkRow n =
      map (== '1') . concatMap (printf "%08b") . knothash $
        k ++ "-" ++ show n

day14a :: [[Bool]] :~> Int
day14a =
  MkSol
    { sParse = noFail $ mkGrid . strip
    , sShow = show
    , sSolve = noFail $ length . filter id . concat
    }

day14b :: [[Bool]] :~> Int
day14b =
  MkSol
    { sParse = noFail $ mkGrid . strip
    , sShow = show
    , sSolve = noFail $ S.size . contiguousRegions . litPoints
    }
  where
    litPoints grid =
      S.fromList
        [ V2 x y
        | (y, row) <- zip [0 ..] grid
        , (x, True) <- zip [0 ..] row
        ]

-- |
-- Module      : AOC2017.Day10
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 10.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day10 (
  day10a,
  day10b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import AOC.Util (strip)
import AOC2017.Common.KnotHash (knothash, process)
import Data.List.Split (splitOn)
import qualified Data.Vector.Storable as V
import Data.Word (Word8)
import Text.Printf (printf)
import Text.Read (readMaybe)

day10a :: [Word8] :~> Word8
day10a =
  MkSol
    { sParse = traverse readMaybe . splitOn ","
    , sShow = show
    , sSolve = noFail $ V.product . V.take 2 . process
    }

day10b :: String :~> [Word8]
day10b =
  MkSol
    { sParse = noFail strip
    , sShow = concatMap (printf "%02x")
    , sSolve = noFail knothash
    }

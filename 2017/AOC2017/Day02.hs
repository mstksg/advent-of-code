-- |
-- Module      : AOC2017.Day02
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 2.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day02 (
  day02a,
  day02b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Control.Monad ((<=<))
import qualified Data.Foldable1 as F1
import Data.List (tails)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (listToMaybe)
import Text.Read (readMaybe)

day02a :: [NonEmpty Int] :~> Int
day02a =
  MkSol
    { sParse = traverse (NE.nonEmpty <=< traverse readMaybe . words) . lines
    , sShow = show
    , sSolve = noFail $ sum . map check
    }
  where
    check xs = F1.maximum xs - F1.minimum xs

day02b :: [NonEmpty Int] :~> Int
day02b =
  MkSol
    { sParse = sParse day02a
    , sShow = show
    , sSolve = fmap sum . traverse check
    }
  where
    -- a bit of prolog never hurt anyone?
    check xs = listToMaybe $ do
      y : ys <- tails (NE.toList (NE.sort xs))
      (d, 0) <- (`divMod` y) <$> ys
      return d

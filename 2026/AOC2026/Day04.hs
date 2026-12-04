{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day04
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 4.  See "AOC.Solver" for the types used in this module!
--
-- After completing the challenge, it is recommended to:
--
-- *   Replace "AOC.Prelude" imports to specific modules (with explicit
--     imports) for readability.
-- *   Remove the @-Wno-unused-imports@ and @-Wno-unused-top-binds@
--     pragmas.
-- *   Replace the partial type signatures underscores in the solution
--     types @_ :~> _@ with the actual types of inputs and outputs of the
--     solution.  You can delete the type signatures completely and GHC
--     will recommend what should go in place of the underscores.
module AOC2026.Day04 (
  day04a,
  day04b
)
where

import AOC.Prelude
import qualified Data.Graph.Inductive as G
import qualified Data.IntMap as IM
import qualified Data.IntMap.NonEmpty as NEIM
import qualified Data.IntSet as IS
import qualified Data.IntSet.NonEmpty as NEIS
import qualified Data.List.NonEmpty as NE
import qualified Data.List.PointedList as PL
import qualified Data.List.PointedList.Circular as PLC
import qualified Data.Map as M
import qualified Data.Map.NonEmpty as NEM
import qualified Data.OrdPSQ as PSQ
import qualified Data.Sequence as Seq
import qualified Data.Sequence.NonEmpty as NESeq
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Linear as L
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

-- bg???
-- ?r???
-- ?y?????
-- ????yy??
-- ??yv

candidates :: [(Int, String)]
candidates = [1..8] >>= \n -> (n,) <$> replicateM n "roygbv"
-- ??r??g?

day04a :: _ :~> _
day04a =
  MkSol
    { sParse =
        noFail $
          lines
    , sShow = show
    , sSolve =
        noFail $ sum . map solve
    }

canPrint '?' c = True
canPrint x y = x == y

day04b :: _ :~> _
day04b =
  MkSol
    { sParse = fmap concat . sParse day04a
    , sShow = show
    , sSolve =
        noFail $ \xs ->
          fst . head . filter (extrapolate . snd) . tail . zip [0..] $ zip (inits xs) (tails xs)
    }
  where
    extrapolate (xs, ys) = and $ zipWith canPrint2 ys (cycle xs)

canPrint2 '?' c = True
canPrint2 c '?' = True
canPrint2 x y = x == y


solve str = head
        [ i
          | (i, c) <- candidatesN (length str)
        , and $ zipWith canPrint str (cycle c)
        ]

-- candidatesN :: [(Int, String)]
candidatesN q = [1..q] >>= \n -> (n,) <$> replicateM n "roygbv"
-- ??r??g?


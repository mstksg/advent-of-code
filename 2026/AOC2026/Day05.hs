{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day05
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 5.  See "AOC.Solver" for the types used in this module!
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
module AOC2026.Day05 (
  day05a,
  day05b, runBut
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
import Numeric
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP
 
-- - *`[A]`*: When pressed, appends `A` to the displayed value. (If the
--   displayed value was `0`, it is replaced with `A` instead.) So, if the
--   screen currently shows `0`, pushing `[3]` once would change the value
--   to `3`, and pushing it a second time would change the value to `33`.
-- - *`[*A]`*: When pressed, multiplies the displayed value by `A`. If the
--   screen currently shows `0`, pushing `[*11]` once would leave the value
--   as `0`; if the screen currently shows `123`, pushing `[*11]` would
--   change the value to `1353`.
-- - *`[/A]`*: When pressed, divides the displayed value by `A`, rounded
--   down. If the screen currently shows `118`, pushing `[/7]` would change
--   the value to `16`; pushing `[/7]` again would change the value to `2`.
-- - *`[A->B]`*: When pressed, replaces all instances of `A` in the
--   displayed value with `B`. If the screen currently shows `101`, pushing
--   `[1->8]` would change the value to `808`. If the screen currently
--   shows `0`, pushing `[0->8]` would change the value to `8`.
-- - *`[oct]`*: When pressed, replaces the displayed value with the digits
--   of its [octal](https://en.wikipedia.org/wiki/Octal){target="_blank"}
--   representation. If the screen currently shows `123`, pushing `[oct]`
--   would change the value to `173`; pushing `[oct]` a second time would
--   change the value to `255`.
-- - *`[bksp]`*: When pressed, removes the rightmost digit of the displayed
--   value. (If the displayed value only had one digit, the value becomes
--   `0` instead.) If the screen currently shows `26`, pushing `[bksp]`
--   would change the value to `2`; pushing `[bksp]` a second time would
--   change the value to `0`, and pushing `[bksp]` again would leave the
--   value as `0`.

-- [bksp] [9] [oct] [*6] [8] [/2] [*7] [1->9] [0->5]

runBut :: String -> Int -> Int
runBut = \case
  "bksp" -> (`div` 10)
  "oct" -> read . ($ "") . showIntAtBase 8 intToDigit
  '*':ns -> (* read ns)
  '/':ns -> (`div` read ns)
  c:'-':'>':q:[] -> read . map (\a -> if a == c then q else a) . show
  c -> (+ read c) . (*10)

day05a :: _ :~> _
day05a =
  MkSol
    { sParse =
        noFail $
          map (init . tail) . words
    , sShow = show
    , sSolve =
        noFail \opstr ->
          let ops = runBut <$> opstr
            in sum . nubOrd $ map (($ 0) . foldr (.) id) (replicateM 3 ops)

    }

day05b :: _ :~> _
day05b =
  MkSol
    { sParse = sParse day05a
    , sShow = show
    , sSolve =
        noFail \opstr ->
          let ops = safety . runBut <$> opstr
            in sum $ floodFill (go ops) (S.singleton 0)
            -- sum . nubOrd $ map (($ 0) . foldr (.) id . reverse) (replicateM 4 ops)
    }
  where
    safety f x = if f x > 9999 then x else f x
    go ops x = S.fromList $ ($ x) <$> ops

-- -- | Flood fill from a starting set
-- floodFill ::
--   Ord a =>
--   -- | Expansion (be sure to limit allowed points)
--   (a -> Set a) ->
--   -- | Start points
--   Set a ->
--   -- | Flood filled
--   Set a
-- floodFill f = snd . floodFillCount f


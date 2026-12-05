-- |
-- Module      : AOC2026.Day05
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 5.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day05 (
  day05a,
  day05b,
)
where

import AOC.Common (decimalDigit, floodFill, _Digits)
import AOC.Solver (noFail, type (:~>) (..))
import Control.DeepSeq (NFData)
import Control.Lens (mapped, over, review, view, (^?))
import Control.Monad (replicateM)
import Data.Containers.ListUtils (nubOrd)
import Data.Finite (Finite, weakenN)
import qualified Data.Set as S
import GHC.Generics (Generic)
import Text.Read (readMaybe)

data Button
  = MUL Int
  | DIV Int
  | REPLACE (Finite 10) (Finite 10)
  | APPEND Int
  | OCT
  | BKSP
  deriving stock (Generic)
  deriving anyclass (NFData)

parseButt :: String -> Maybe Button
parseButt = \case
  '*' : ns -> MUL <$> readMaybe ns
  '/' : ns -> DIV <$> readMaybe ns
  c : '-' : '>' : d : [] -> REPLACE <$> c ^? decimalDigit <*> d ^? decimalDigit
  "oct" -> Just OCT
  "bksp" -> Just BKSP
  c -> APPEND <$> readMaybe c

runButt :: Button -> Int -> Int
runButt = \case
  MUL c -> (* c)
  DIV c -> (`div` c)
  REPLACE c d -> over (_Digits @10 . mapped) \r -> if r == c then d else r
  APPEND c -> (+ c) . (* 10)
  OCT -> review (_Digits @10) . map weakenN . view (_Digits @8)
  BKSP -> (`div` 10)

day05a :: [Button] :~> Int
day05a =
  MkSol
    { sParse =
        traverse (parseButt . init . drop 1) . words
    , sShow = show
    , sSolve =
        noFail $
          sum . nubOrd . map (foldr runButt 0) . replicateM 3
    }

day05b :: [Button] :~> Int
day05b =
  MkSol
    { sParse = sParse day05a
    , sShow = show
    , sSolve =
        noFail $
          sum . flip floodFill (S.singleton 0) . go
    }
  where
    go butts x = S.fromList . filter (<= 9999) $ (`runButt` x) <$> butts

-- runBut :: String -> Int -> Int
-- runBut = \case
--   "bksp" -> (`div` 10)
--   "oct" -> read . ($ "") . showIntAtBase 8 intToDigit
--   '*':ns -> (* read ns)
--   '/':ns -> (`div` read ns)
--   c:'-':'>':q:[] -> read . map (\a -> if a == c then q else a) . show
--   c -> (+ read c) . (*10)

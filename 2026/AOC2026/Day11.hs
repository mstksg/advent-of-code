-- |
-- Module      : AOC2026.Day11
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 11.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day11 (
  day11a,
  day11b,
)
where

import AOC.Common.Interval (integerSingleton, integerWidth, shiftIntegerSet)
import AOC.Solver (noFail, type (:~>) (..))
import Control.DeepSeq (NFData)
import Data.ExtendedReal (Extended (..))
import qualified Data.Interval as IV
import qualified Data.IntervalSet as IVS
import Data.List (uncons)
import GHC.Generics (Generic)
import Text.Read (readMaybe)

data Cmd
  = Add Integer
  | SubtractFrom Integer
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

data Cond = Gt Integer | Lt Integer
  deriving stock (Show, Generic)
  deriving anyclass (NFData)

runCmd :: Cmd -> Integer -> Integer
runCmd = \case
  Add x -> (+ x)
  SubtractFrom x -> (x -)

runCond :: Cond -> Integer -> Bool
runCond = \case
  Gt n -> (> n)
  Lt n -> (< n)

parseCmd :: [String] -> Maybe (Cmd, Maybe Cond)
parseCmd ws = case span (/= "if") ws of
  (cmd, cond) -> (,) <$> onCmd cmd <*> traverse (parseCond . snd) (uncons cond)
  where
    onCmd = \case
      ["acc", "+", n] -> Add <$> readMaybe n
      [n, "-", "acc"] -> SubtractFrom <$> readMaybe n
      _ -> Nothing
    parseCond = \case
      ["acc", "<", n] -> Lt <$> readMaybe n
      ["acc", ">", n] -> Gt <$> readMaybe n
      _ -> Nothing

day11a :: [(Cmd, Maybe Cond)] :~> Integer
day11a =
  MkSol
    { sParse =
        traverse (parseCmd . drop 2 . words) . lines
    , sShow = show
    , sSolve =
        noFail $
          foldl' step 2026
    }
  where
    step :: Integer -> (Cmd, Maybe Cond) -> Integer
    step acc (o, Just cond)
      | runCond cond acc = runCmd o acc
      | otherwise = acc
    step acc (o, Nothing) = runCmd o acc

day11b :: [(Cmd, Maybe Cond)] :~> Integer
day11b =
  MkSol
    { sParse = sParse day11a
    , sShow = show
    , sSolve =
        fmap sum
          . traverse integerWidth
          . IVS.toList
          . foldl' stepBack (IVS.singleton $ integerSingleton 2026)
          . reverse
    }
  where
    stepBack i (cmd, Nothing) = shiftIntegerSet (runCmdIVal cmd) i
    stepBack i (cmd, Just c) =
      IVS.intersection (shiftIntegerSet (runCmdIVal cmd) i) (IVS.singleton (condIval c))
        <> IVS.delete (condIval c) i

runCmdIVal :: Cmd -> IV.Interval Integer -> IV.Interval Integer
runCmdIVal = \case
  Add x -> subtract (IV.singleton x)
  SubtractFrom x -> (IV.singleton x -)

condIval :: Cond -> IV.Interval Integer
condIval = \case
  Gt n -> Finite (n + 1) IV.<=..< PosInf
  Lt n -> NegInf IV.<=..< Finite n

{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day11
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 11.  See "AOC.Solver" for the types used in this module!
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
module AOC2026.Day11 (
  day11a,
  day11b,
)
where

import AOC.Prelude
import Data.ExtendedReal
import qualified Data.Graph.Inductive as G
import qualified Data.IntMap as IM
import qualified Data.IntMap.NonEmpty as NEIM
import qualified Data.IntSet as IS
import qualified Data.IntSet.NonEmpty as NEIS
import qualified Data.Interval as IV
import qualified Data.IntervalSet as IVS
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
          . traverse widthMe
          . IVS.toList
          . foldl' stepBack (IVS.singleton $ IV.singleton 2026)
          . reverse
    }
  where
    stepBack i (cmd, Nothing) = shiftIset (runCmdIVal cmd) i
    stepBack i (cmd, Just c) =
      IVS.intersection (shiftIset (runCmdIVal cmd) i) (IVS.singleton (condIval c))
        <> IVS.delete (condIval c) i

runCmdIVal :: Cmd -> IV.Interval Integer -> IV.Interval Integer
runCmdIVal = \case
  Add x -> subtract (IV.singleton x)
  SubtractFrom x -> (IV.singleton x -)

condIval :: Cond -> IV.Interval Integer
condIval = \case
  Gt n -> Finite n IV.<..<= PosInf
  Lt n -> NegInf IV.<=..< Finite n

-- | Hm the mergeGaps is only here because of a shortcoming of data-interval's
-- IntervalSet not being well-defined for discrete values. TODO we should
-- really have an alternate module that doesn't require this
shiftIset ::
  (IV.Interval Integer -> IV.Interval Integer) -> IVS.IntervalSet Integer -> IVS.IntervalSet Integer
shiftIset f = IVS.fromList . mergeGaps . map f . IVS.toList
  where
    mergeGaps [] = []
    mergeGaps [x] = [x]
    mergeGaps (x : y : xs) = case (IV.upperBound' x, IV.lowerBound' y) of
      ((Finite ub, IV.Closed), (Finite lb, IV.Closed))
        | ub + 1 == lb ->
            IV.interval (IV.lowerBound' x) (IV.upperBound' y) : mergeGaps (y : xs)
      _ -> x : mergeGaps (y : xs)

-- | See 'shiftIset': TODO, make a new type that doesn't require this
widthMe :: IV.Interval Integer -> Maybe Integer
widthMe iv = case (IV.lowerBound' iv, IV.upperBound' iv) of
  ((Finite l, IV.Open), (Finite u, IV.Open)) -> Just $ u - l - 1
  ((Finite l, IV.Closed), (Finite u, IV.Open)) -> Just $ u - l
  ((Finite l, IV.Open), (Finite u, IV.Closed)) -> Just $ u - l
  ((Finite l, IV.Closed), (Finite u, IV.Closed)) -> Just $ u - l + 1
  _ -> Nothing


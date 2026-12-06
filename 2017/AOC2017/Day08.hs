-- |
-- Module      : AOC2017.Day08
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 8.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day08 (
  day08a,
  day08b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Data.Foldable (toList)
import Data.List (scanl')
import qualified Data.Map as M

data Instr = Instr
  { _iRegister :: String
  , _iUpdate :: Int
  , _iCondReg :: String
  , _iPredicate :: Int -> Bool
  }

step :: M.Map String Int -> Instr -> M.Map String Int
step m (Instr r u c p)
  | p (M.findWithDefault 0 c m) = M.insertWith (+) r u m
  | otherwise = m

parse :: String -> [Instr]
parse = map parseLine . lines

day08a :: [Instr] :~> Int
day08a =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        noFail $
          maximum
            . foldl' step M.empty
    }

day08b :: [Instr] :~> Int
day08b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        noFail $
          maximum
            . foldMap toList
            . scanl' step M.empty
    }

parseLine :: String -> Instr
parseLine (words -> r : f : u : _ : c : o : x : _) =
  Instr
    { _iRegister = r
    , _iUpdate = f' (read u)
    , _iCondReg = c
    , _iPredicate = (`op` read x)
    }
  where
    f' = case f of
      "dec" -> negate
      _ -> id
    op = case o of
      ">" -> (>)
      ">=" -> (>=)
      "<" -> (<)
      "<=" -> (<=)
      "==" -> (==)
      "!=" -> (/=)
      _ -> error "Invalid op"
parseLine _ = error "No parse"

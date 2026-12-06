-- |
-- Module      : AOC2017.Day07
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 7.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day07 (
  day07a,
  day07b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Control.Applicative ((<|>))
import Data.Char (isAlpha)
import Data.Foldable (toList)
import Data.List (sortOn)
import qualified Data.Map as M
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Tree (Tree (..), unfoldTree)

parseLine :: String -> (String, (Int, S.Set String))
parseLine (words -> p : w : ws) =
  (p, (read w, S.fromList (filter isAlpha <$> drop 1 ws)))
parseLine _ = error "No parse"

-- | Returns the root label and the tree
buildTree ::
  M.Map String (Int, S.Set String) ->
  (String, Tree Int)
buildTree m = (root, result)
  where
    allChildren :: S.Set String
    allChildren = S.unions (snd <$> toList m)
    root :: String
    root = S.findMax $ M.keysSet m `S.difference` allChildren

    result :: Tree Int
    result = flip unfoldTree root $ \p ->
      let (w, cs) = m M.! p
       in (w, toList cs)

-- | Check if any children are bad; otherwise, check yourself
findBad :: Tree Int -> Maybe Int
findBad t0 = listToMaybe badChildren <|> anomaly
  where
    badChildren :: [Int]
    badChildren = mapMaybe findBad $ subForest t0
    weightMap :: M.Map Int [Int]
    weightMap =
      M.fromListWith (++)
        . map (\t -> (sum t, [rootLabel t]))
        $ subForest t0
    anomaly :: Maybe Int
    anomaly = case sortOn (length . snd) (M.toList weightMap) of
      -- end of the line
      [] -> Nothing
      -- all weights match
      [_] -> Nothing
      -- exactly one anomaly
      [(wTot1, [w]), (wTot2, _)] -> Just (w + (wTot2 - wTot1))
      -- should not happen
      _ -> error "More than one anomaly for node"

parse :: String -> (String, Tree Int)
parse = buildTree . M.fromList . map parseLine . lines

day07a :: (String, Tree Int) :~> String
day07a =
  MkSol
    { sParse = noFail parse
    , sShow = id
    , sSolve = noFail fst
    }

day07b :: (String, Tree Int) :~> Int
day07b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve = findBad . snd
    }

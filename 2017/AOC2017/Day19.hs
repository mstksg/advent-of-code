-- |
-- Module      : AOC2017.Day19
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 19.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day19 (
  day19a,
  day19b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Control.Applicative (many)
import Control.Lens (ix, (^?))
import Control.Monad (guard)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State (StateT, evalStateT, get, put)
import Data.Char (isAlpha)
import Data.Maybe (listToMaybe)
import qualified Data.Vector as V
import qualified Linear as L

type Grid = V.Vector (V.Vector Char)
type Point = L.V2 Int

neighborsOf :: Point -> [Point]
neighborsOf p0 = (+ p0) <$> [L.V2 0 1, L.V2 0 (-1), L.V2 1 0, L.V2 (-1) 0]

-- | Expand search by one step
follow :: Grid -> StateT (Point, Point) [] Char
follow g =
  get >>= \(p0, p1) -> do
    -- last position, current position
    Just currChar <- return $ gridAt p1
    p2 <- case currChar of
      '+' -> lift $ neighborsOf p1
      _ -> return $ p1 + (p1 - p0)
    Just nextChar <- return $ gridAt p2
    guard $ p2 /= p0
    guard $ nextChar /= ' '
    put (p1, p2)
    return nextChar
  where
    gridAt (L.V2 x y) = g ^? ix y . ix x

-- | Repeat search many times until a dead end is found, using 'many'
followToTheEnd :: Grid -> StateT (Point, Point) [] String
followToTheEnd g = ('|' :) <$> many (follow g)

day19 :: Grid -> Maybe String
day19 g = do
  x0 <- V.elemIndex '|' =<< (g V.!? 0)
  let p0 = (L.V2 x0 (-1), L.V2 x0 0)
  listToMaybe . flip evalStateT p0 $ followToTheEnd g

day19a :: Grid :~> String
day19a =
  MkSol
    { sParse = noFail parse
    , sShow = id
    , sSolve = fmap (filter isAlpha) . day19
    }

day19b :: Grid :~> Int
day19b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve = fmap length . day19
    }

parse :: String -> Grid
parse = V.fromList . map V.fromList . lines

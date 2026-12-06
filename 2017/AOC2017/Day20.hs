-- |
-- Module      : AOC2017.Day20
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 20.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day20 (
  day20a,
  day20b,
)
where

import AOC.Common (scanlT)
import AOC.Common.Point (Point3, V3 (..), mannNorm)
import AOC.Solver (noFail, type (:~>) (..))
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.List (find)
import Data.List.Split (splitOn)
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Vector as V
import Safe.Foldable (minimumMay)

data Particle a = P
  { _pAcc :: !a
  , _pVel :: !a
  , _pPos :: !a
  }
  deriving stock (Functor, Foldable, Traversable, Show, Eq, Ord)

type System = [Particle Point3]

step :: Num a => Particle a -> Particle a
step = scanlT (+) 0

collide :: System -> System
collide s0 = filter ((`S.notMember` collisions) . _pPos) s0
  where
    collisions :: S.Set Point3
    collisions =
      M.keysSet
        . M.filter @Int (> 1)
        . M.fromListWith (+)
        . map ((,1) . _pPos)
        $ toList s0

day20a :: System :~> Int
day20a =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        noFail $
          V.minIndex
            . V.fromList
            . (map . fmap) mannNorm
    }

day20b :: System :~> Int
day20b =
  MkSol
    { sParse = noFail parse
    , sShow = show
    , sSolve =
        fmap length
          . find stop
          . iterate (collide . map step)
    }
  where
    stop = all (> 1000) . minimumMay . map (mannNorm . _pPos)

parse :: String -> System
parse = map parseLine . lines
  where
    parseLine :: String -> Particle Point3
    parseLine (map (read . filter num) . splitOn "," -> [pX, pY, pZ, vX, vY, vZ, aX, aY, aZ]) =
      P
        { _pAcc = V3 aX aY aZ
        , _pVel = V3 vX vY vZ
        , _pPos = V3 pX pY pZ
        }
    parseLine _ = error "No parse"
    num :: Char -> Bool
    num c = isDigit c || c == '-'

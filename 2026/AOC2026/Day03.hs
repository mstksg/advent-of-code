-- |
-- Module      : AOC2026.Day03
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 3.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day03 (
  day03a,
  day03b,
)
where

import AOC.Common.Point (Point, parseAsciiSet)
import AOC.Solver (noFail, type (:~>) (..))
import Data.Foldable (toList)
import Data.IntMap (IntMap)
import qualified Data.IntMap as IM
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS
import Data.List (tails)
import Data.Set (Set)
import Linear.V2 (V2 (..))

scanLines :: Set Point -> IntMap IntSet
scanLines pts =
  IM.fromListWith
    (<>)
    [ (x, IS.singleton y)
    | V2 x y <- toList pts
    ]

scanMember :: Point -> IntMap IntSet -> Bool
scanMember (V2 x y) = any (y `IS.member`) . IM.lookup x

day03a :: IntMap IntSet :~> Int
day03a =
  MkSol
    { sParse =
        noFail $
          scanLines . parseAsciiSet (== '#')
    , sShow = show
    , sSolve =
        noFail \pts ->
          length
            [ ()
            | (x, ys) <- IM.toList pts
            , y : ys' <- tails $ IS.toList ys
            , y' <- ys'
            , let d = y' - y
            , V2 (x + d) y `scanMember` pts
            , V2 (x + d) (y + d) `scanMember` pts
            ]
    }

day03b :: IntMap IntSet :~> Int
day03b =
  MkSol
    { sParse =
        noFail $
          scanLines . parseAsciiSet (== '#')
    , sShow = show
    , sSolve =
        noFail \pts ->
          length
            [ ()
            | (x, ys) : xys <- tails $ IM.toList pts
            , y : ys' <- tails $ IS.toList ys
            , let p = V2 x y
                  sameLineCandidates, laterLineCandidates :: [Point]
                  sameLineCandidates = V2 x <$> ys'
                  laterLineCandidates = [V2 x' y' | (x', ys'') <- xys, y' <- IS.toList $ IS.dropWhileAntitone (<= y) ys'']
            , p' <- sameLineCandidates ++ laterLineCandidates
            , let V2 dx dy = p' - p
                  d' = V2 (-dy) dx
            , (p + d') `scanMember` pts
            , (p' + d') `scanMember` pts
            ]
    }

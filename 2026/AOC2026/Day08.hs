-- |
-- Module      : AOC2026.Day08
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 8.  See "AOC.Solver" for the types used in this module!
module AOC2026.Day08 (
  day08a,
  day08b,
)
where

import AOC.Common (inverseTriangular, triangleNumber)
import AOC.Solver (noFail, type (:~>) (..))
import Data.Finite (Finite, packFinite)
import Data.List (tails)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Sized as SV
import GHC.TypeNats (KnownNat, natVal)
import Safe (lastMay)
import Text.Read (readMaybe)

-- | for index i, what pos did it come from?
--
-- The algorithm effectively follows:
-- [0],[2,1],[4,3,2],[6,5,4,3],[8,7,6,5,4],[10,9,8,7,6,5]
--
-- So the process is
-- 1. get inverse triangle number to figure out which chunk you are in
-- 2. count back for position within internal triangle number
-- 3. the bottom number is n, so...shift relative to that
backIndex :: Integer -> Integer
backIndex n = (endChun - n - 1) + chun
  where
    chun = inverseTriangular n
    endChun = triangleNumber (chun + 1)

-- | Repeatedly apply 'backIndex' until we reach the index in the size-n seed
followBack ::
  forall n.
  KnownNat n =>
  -- | index to trace
  Integer ->
  -- | ix in seed
  Finite n
followBack i = case packFinite i of
  Just t -> t
  Nothing -> followBack $ backIndex (i - fromIntegral (natVal (Proxy @n)))

day08a :: (String, Int, Int) :~> String
day08a =
  MkSol
    { sParse =
        \inp -> do
          [str, start, len] <- traverse (lastMay . words) (lines inp)
          (str,,) <$> readMaybe @Int start <*> readMaybe @Int len
    , sShow = id
    , sSolve =
        noFail $ \(seed, start, len) ->
          let pw = seed ++ concat (zipWith go [1 ..] (tails pw))
              go i = reverse . take i
           in take len $ drop (start - 1) pw
    }

day08b :: (String, Int, Int) :~> String
day08b =
  MkSol
    { sParse = sParse day08a
    , sShow = id
    , sSolve =
        noFail $ \(seed, start, len) ->
          SV.withSizedList seed $ \v ->
            let ixes = followBack <$> take len [fromIntegral start - 1 + 100000000000000 ..]
             in SV.index v <$> ixes
    }

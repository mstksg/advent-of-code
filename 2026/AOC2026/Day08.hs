{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

-- |
-- Module      : AOC2026.Day08
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 8.  See "AOC.Solver" for the types used in this module!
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
module AOC2026.Day08 (
  day08a,
  day08b, inverseTriangular, backIndex, followBack
)
where

import AOC.Prelude
import qualified Data.Graph.Inductive as G
import qualified Data.IntMap as IM
import qualified Data.IntMap.NonEmpty as NEIM
import GHC.TypeNats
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
import Data.Proxy
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Sized as SV
import qualified Linear as L
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

-- Seed: hgvrmpqj
-- Password start: 1557
-- Password length: 16

-- abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeaccedceacbedeaccbedceacbedeaaacbe"
-- abcdeacbedccaedebcaecdebca
-- xxxxx0214326543876541987651119876
--                     0     210
--
-- 01234567891111111111222222
--           0123456789012345
--
--
-- backChain:
--
-- [0],[2,1],[4,3,2],[6,5,4,3],[8,7,6,5,4]
-- 1. get inverse triangle number
-- 2. count back for position within internal triangle number
-- 3. the bottom number is nth
-- triangleNumber :: Int -> Int
-- triangleNumber n = (n * (n + 1)) `div` 2


inverseTriangular :: Integer -> Integer
inverseTriangular n = (floor $ sqrt (8*fromIntegral n+1)-1) `div` 2

-- | for index i, what pos did it come from?
backIndex :: Integer -> Integer
backIndex n = (endChun - n - 1) + chun
  where
    chun = inverseTriangular n
    endChun = triangleNumber' (chun+1)

followBack
    :: forall n. KnownNat n => Integer  -- ^ index to trace
    -> Finite n   -- ^ ix in seed
followBack n = case packFinite n of
   Just t -> t
   Nothing -> followBack $ backIndex (n - fromIntegral n')
  where
    n' = natVal (Proxy @n)

      
  -- case packFinite n of
  --                Just t -> t
  --                Nothing -> followBack (backIndex n)

triangleNumber' :: Integer -> Integer
triangleNumber' n = (n * (n + 1)) `div` 2


day08a :: _ :~> _
day08a =
  MkSol
    { sParse =
        noFail $
          (\case [str, start, len] -> (str, read @Int start, read @Int len)) . map (last . words) . lines
    , sShow = id
    , sSolve =
        noFail $ \(seed, start, len) ->
          SV.withSizedList seed $ \v ->
            let ixes = followBack  <$> take len [fromIntegral start-1..]
             in SV.index v <$> ixes
          
          -- let pw = seed ++ concat (zipWith go [1..] (tails pw))
          --     go i = reverse . take i
          --  in take len $ drop (start - 1) pw
    }

-- "abcdeacbedccaedebcaccdebceaccdebedeaccdacbedeaccccacbedeacedccacbedeacbedccacbedcaecbedccacbedccaecbe"

day08b :: _ :~> _
day08b =
  MkSol
    { sParse = sParse day08a
    , sShow = id
    , sSolve =
        noFail $ \(seed, start, len) ->
          SV.withSizedList seed $ \v ->
            let ixes = followBack  <$> take len [fromIntegral start-1+100000000000000 ..]
             in SV.index v <$> ixes
          
          -- let pw = zip [0..] seed ++ concat (zipWith go [1..] (tails pw))
          --     -- go i = reverse . zipWith _ $ take i
          --     -- periodicity = firstJust (\(i, (x,y)) -> i <$ guard (x `isPrefixOf` y)) . take 100000000 . drop 1 . zip [0..] $ zip (inits (drop 10000 pw)) (tails (drop 10000 pw))
          --  -- in periodicity
          --  -- in findLoop pw
          --  in take 100 pw
           -- in take 10 $ take 10 <$> chunksOf 10000000 pw
           -- in take len $ drop (start + 100000000000000 - 1) pw
    }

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
  day11b

)
where

import AOC.Prelude
import qualified Data.Graph.Inductive as G
import qualified Data.IntMap as IM
import qualified Data.IntMap.NonEmpty as NEIM
import qualified Data.IntSet as IS
import qualified Data.IntSet.NonEmpty as NEIS
import qualified Data.List.NonEmpty as NE
import qualified Data.List.PointedList as PL
import qualified Data.List.PointedList.Circular as PLC
import qualified Data.Map as M
import qualified Data.Map.NonEmpty as NEM
import qualified Data.OrdPSQ as PSQ
import qualified Data.Interval as IV
import qualified Data.IntervalSet as IVS
import qualified Data.Sequence as Seq
import Data.ExtendedReal
import qualified Data.Sequence.NonEmpty as NESeq
import qualified Data.Set as S
import qualified Data.Set.NonEmpty as NES
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Linear as L
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P
import qualified Text.Megaparsec.Char.Lexer as PP

-- acc = acc + 489556795
-- acc = 17881603514980 - acc if acc > 8669149513259
-- acc = acc + -853993557477 if acc < -30870135014916
-- acc = -65726472070518 - acc
-- acc = acc + 965
-- acc = acc + -5490008134150 if acc < -27833214535603
-- acc = acc + 43974692129182 if acc < -35618174771873
-- acc = -27241788072883 - acc
-- acc = -27241788072906 - acc if acc < -13698606186431
-- acc = 5213 - acc if acc > 2606
--
-- acc = acc + 48 if acc < 460
-- acc = 1538 - acc                           -488
-- acc = 2109 - acc if acc > 1055             2597
-- acc = acc + 513                            3110
-- acc = acc + -8 if acc > 1554               3110
-- acc = 3937 - acc                            827
-- acc = 4773 - acc if acc > 2385             3946
-- acc = acc + 1 if acc > 2380                3946
-- acc = 4765 - acc if acc < 2382             3946
-- acc = acc + -1 if acc < 2384               3946
-- acc = 4769 - acc if acc < 2385             3946
-- acc = acc + -359                           3587
-- [✗] ([2026,2026,-488,2597,3110,3110,827,3946,3946,3946,3946,3946,3587])

data Cmd = Add Integer
         | SubtractFrom Integer
  deriving Show

data Cond = Gt Integer | Lt Integer
  deriving Show

runCmd = \case
    Add x -> (+ x)
    SubtractFrom x -> (x -)

runCond = \case
    Gt n -> (> n)
    Lt n -> (< n)

parseCmd ws = case span (/= "if") ws of
      (cmd, cond) -> (onCmd cmd, parseCond . snd <$> uncons cond)
  where
    onCmd = \case
      ["acc", "+", n] -> Add (read n)
      [n, "-", "acc"] -> SubtractFrom (read n)
    parseCond = \case
      ["acc","<",n] -> Lt (read n)
      ["acc",">",n] -> Gt (read n)

day11a :: _ :~> _
day11a =
  MkSol
    { sParse =
        noFail $
          map (parseCmd . drop 2 . words) . lines
    , sShow = show
    , sSolve =
        noFail $
          foldl' step 2026
    }
  where

runProg cmds = flip (foldl' step) cmds

step acc (o, Just cond) = if runCond cond acc then runCmd o acc else acc
step acc (o, Nothing) = runCmd o acc

day11b :: _ :~> _
day11b =
  MkSol
    { sParse = sParse day11a
    , sShow = show
    , sSolve =
        noFail $
          -- \cmds -> foldl' (\i c -> stepBack' c i) (IVS.singleton $ IV.singleton 2026) $ reverse cmds
          \cmds -> sum . map (widthMe) . IVS.toList $ foldl' (\i c -> stepBack' c i) (IVS.singleton $ IV.singleton 2026) $ reverse cmds
          -- \cmds -> foldl' (\i c -> traceShowId $ stepBack' c i) (IVS.singleton $ 2026 IV.<=..< 2027) $ reverse cmds
    }

-- stepBack :: (Cmd, Maybe Cond) -> Integer -> Set Integer
-- stepBack (cmd, Nothing) i = S.singleton (runCmd' cmd i)
-- stepBack (cmd, Just c) i = 
--   let i' = runCmd' cmd i
--    in S.fromList $ [ i' | runCond c i' ] <> [i | not (runCond c i)]

widthMe :: IV.Interval Integer -> Integer
widthMe iv = case (IV.lowerBound' iv, IV.upperBound' iv) of
  ((Finite l, IV.Open), (Finite u, IV.Open)) -> u - l - 1
  ((Finite l, IV.Closed), (Finite u, IV.Open)) -> u - l
  ((Finite l, IV.Open), (Finite u, IV.Closed)) -> u - l
  ((Finite l, IV.Closed), (Finite u, IV.Closed)) -> u - l + 1

stepBack' :: (Cmd, Maybe Cond) -> IVS.IntervalSet Integer -> IVS.IntervalSet Integer
stepBack' (cmd, Nothing) = shiftIset (runCmdIVal cmd)
stepBack' (cmd, Just c) = \i ->
    IVS.intersection (shiftIset (runCmdIVal cmd) i) (IVS.singleton (condIval c))
      <>
    -- IVS.intersection i (IVS.singleton (condIval' c))
        IVS.delete (condIval c) i
        -- IVS.difference i (IVS.singleton (condIval c))

-- normal :: IV.Interval Integer -> IV.Interval Integer
-- normal i = IV.interval lb ub
--   where
--     lb = case IV.lowerBound' i of
--            (b, IV.Closed) -> (b, IV.Closed)
--            (b, IV.Open) -> (b - 1, IV.Closed)
--     ub = case IV.upperBound' i of
--            -- (b, IV.Closed) -> (b, IV.Closed)
--            -- (b, IV.Open) -> (b + 1, IV.Closed)
--            -- (b, IV.Closed) -> (b, IV.Closed)
--            (b, IV.Closed) -> (b + 1, IV.Open)
--            (b, IV.Open) -> (b, IV.Open)

shiftIset f = IVS.fromList . mergeGaps . map f . IVS.toList
  where
    mergeGaps [] = []
    mergeGaps [x] = [x]
    mergeGaps (x:y:xs) = case (IV.upperBound' x, IV.lowerBound' y) of
      ((Finite ub, IV.Closed), (Finite lb, IV.Closed)) | ub + 1 == lb -> 
        IV.interval (IV.lowerBound' x) (IV.upperBound' y) : mergeGaps (y:xs)
      _ -> x: mergeGaps (y:xs)

-- fromList [Finite 411 <..<= Finite 412,Finite 415 <=..<= Finite 415,Finite 416 <=..< Finite 417,Finite 420 <..<= Finite 421,Finite 422 <=..<= Finite 422,Finite 423 <=..<= Finite 423,Finite 424 <=..< Finite 425,Finite 428 <..<= Finite 429,Finite 430 <=..<= Finite 430,Finite 433 <=..< Finite 434,Finite 437 <..<= Finite 438,Finite 441 <=..<= Finite 441,Finite 442 <=..< Finite 443,Finite 446 <..<= Finite 447,Finite 448 <=..<= Finite 448,Finite 449 <=..<= Finite 449,Finite 450 <=..< Finite 451,Finite 454 <..<= Finite 455,Finite 456 <=..<= Finite 456,Finite 459 <=..<= Finite 460,Finite 463 <=..<= Finite 463,Finite 464 <=..< Finite 465,Finite 468 <..<= Finite 469,Finite 470 <=..<= Finite 470,Finite 471 <=..<= Finite 471,Finite 472 <=..< Finite 473,Finite 476 <..<= Finite 477,Finite 478 <=..<= Finite 478,Finite 481 <=..< Finite 482,Finite 485 <..<= Finite 486,Finite 489 <=..<= Finite 489,Finite 490 <=..< Finite 491,Finite 494 <..<= Finite 495,Finite 496 <=..<= Finite 496,Finite 497 <=..<= Finite 497,Finite 498 <=..< Finite 499,Finite 502 <..<= Finite 503,Finite 504 <=..<= Finite 504,Finite 507 <=..< Finite 508]




runCmd' = \case
    Add x -> subtract $ fromIntegral x
    SubtractFrom x -> (fromIntegral x -)

runCmdIVal = \case
    Add x -> IV.mapMonotonic $ subtract $ fromIntegral x
    SubtractFrom x -> mapAntiMonotonic (fromIntegral x -)
    -- SubtractFrom x -> mapAntiMonotonic (fromIntegral x -)

-- condIval = \case
--     Gt n -> Finite (fromIntegral n + 1) IV.<=..<= PosInf
--     Lt n -> NegInf IV.<=..<= Finite (fromIntegral n - 1)

condIval = \case
    Gt n -> Finite (fromIntegral n + 1) IV.<=..<= PosInf
    Lt n -> NegInf IV.<=..<= Finite (fromIntegral n - 1)

condIval' = \case
    Gt n -> NegInf IV.<=..< Finite (fromIntegral n + 1)
    Lt n -> Finite (fromIntegral n) IV.<=..< PosInf

-- --
-- -- acc = 4769 - acc if acc < 2385
-- --
-- -- y = N - x 
-- --
-- -- acc = 4769 - acc if acc < 2385
-- --
-- -- 2387 -> 2387
-- -- 2386 -> 2386
-- -- 2385 -> 2385
-- -- 2384 -> 2385
-- -- 2383 -> 2386
-- -- 2382 -> 2387


-- --
-- -- acc = 4769 - acc if acc < 2385
-- --
-- -- y = N - x 
-- --
-- -- acc = 4769 - acc if acc < 2385
-- --
-- -- 2387 -> 2387
-- -- 2386 -> 2386
-- -- 2385 -> 2385
-- -- 2384 -> 2385
-- -- 2383 -> 2386
-- -- 2382 -> 2387


-- --
-- -- acc = 4769 - acc if acc < 2385
-- --
-- -- y = N - x 
-- --
-- -- acc = 4769 - acc if acc < 2385
-- --
-- -- 2387 -> 2387
-- -- 2386 -> 2386
-- -- 2385 -> 2385
-- -- 2384 -> 2385
-- -- 2383 -> 2386
-- -- 2382 -> 2387


mapAntiMonotonic :: (Ord a, Ord b) => (a -> b) -> IV.Interval a -> IV.Interval b
mapAntiMonotonic f i
  | IV.null i = IV.empty
  | otherwise = IV.interval (fmap f ub, in2) (fmap f lb, in1)
  where
    (lb, in1) = IV.lowerBound' i
    (ub, in2) = IV.upperBound' i


-- fromList [Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2384 <=..< Finite 2385]
-- fromList [Finite 2384 <=..< Finite 2385]
--
-- fromList [Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2383 <..<= Finite 2384,Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2384 <=..<= Finite 2384,Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2379 <..<= Finite 2380,Finite 2381 <=..<= Finite 2381,Finite 2384 <=..<= Finite 2384,Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2379 <..<= Finite 2380,Finite 2383 <=..<= Finite 2383,Finite 2384 <=..< Finite 2385]
-- fromList [Finite 2379 <..<= Finite 2380,Finite 2383 <=..<= Finite 2383,Finite 2384 <=..< Finite 2385,Finite 2388 <..<= Finite 2389,Finite 2390 <=..<= Finite 2390,Finite 2393 <=..< Finite 2394]
-- fromList [Finite 1543 <..<= Finite 1544,Finite 1547 <=..<= Finite 1547,Finite 1548 <=..< Finite 1549,Finite 1552 <..<= Finite 1553,Finite 1554 <=..<= Finite 1554,Finite 1557 <=..< Finite 1558]
-- fromList [Finite 1543 <..<= Finite 1544,Finite 1547 <=..<= Finite 1547,Finite 1548 <=..< Finite 1549,Finite 1552 <..<= Finite 1553,Finite 1554 <=..<= Finite 1554,Finite 1555 <=..<= Finite 1555,Finite 1556 <=..< Finite 1557,Finite 1560 <..<= Finite 1561,Finite 1562 <=..<= Finite 1562,Finite 1565 <=..< Finite 1566]
-- fromList [Finite 1030 <..<= Finite 1031,Finite 1034 <=..<= Finite 1034,Finite 1035 <=..< Finite 1036,Finite 1039 <..<= Finite 1040,Finite 1041 <=..<= Finite 1041,Finite 1042 <=..<= Finite 1042,Finite 1043 <=..< Finite 1044,Finite 1047 <..<= Finite 1048,Finite 1049 <=..<= Finite 1049,Finite 1052 <=..< Finite 1053]
-- fromList [Finite 1030 <..<= Finite 1031,Finite 1034 <=..<= Finite 1034,Finite 1035 <=..< Finite 1036,Finite 1039 <..<= Finite 1040,Finite 1041 <=..<= Finite 1041,Finite 1042 <=..<= Finite 1042,Finite 1043 <=..< Finite 1044,Finite 1047 <..<= Finite 1048,Finite 1049 <=..<= Finite 1049,Finite 1052 <=..< Finite 1053,Finite 1056 <..<= Finite 1057,Finite 1060 <=..<= Finite 1060,Finite 1061 <=..< Finite 1062,Finite 1065 <..<= Finite 1066,Finite 1067 <=..<= Finite 1067,Finite 1068 <=..<= Finite 1068,Finite 1069 <=..< Finite 1070,Finite 1073 <..<= Finite 1074,Finite 1075 <=..<= Finite 1075,Finite 1078 <=..< Finite 1079]
-- fromList [Finite 459 <..<= Finite 460,Finite 463 <=..<= Finite 463,Finite 464 <=..< Finite 465,Finite 468 <..<= Finite 469,Finite 470 <=..<= Finite 470,Finite 471 <=..<= Finite 471,Finite 472 <=..< Finite 473,Finite 476 <..<= Finite 477,Finite 478 <=..<= Finite 478,Finite 481 <=..< Finite 482,Finite 485 <..<= Finite 486,Finite 489 <=..<= Finite 489,Finite 490 <=..< Finite 491,Finite 494 <..<= Finite 495,Finite 496 <=..<= Finite 496,Finite 497 <=..<= Finite 497,Finite 498 <=..< Finite 499,Finite 502 <..<= Finite 503,Finite 504 <=..<= Finite 504,Finite 507 <=..< Finite 508]
-- fromList [Finite 411 <..<= Finite 412,Finite 415 <=..<= Finite 415,Finite 416 <=..< Finite 417,Finite 420 <..<= Finite 421,Finite 422 <=..<= Finite 422,Finite 423 <=..<= Finite 423,Finite 424 <=..< Finite 425,Finite 428 <..<= Finite 429,Finite 430 <=..<= Finite 430,Finite 433 <=..< Finite 434,Finite 437 <..<= Finite 438,Finite 441 <=..<= Finite 441,Finite 442 <=..< Finite 443,Finite 446 <..<= Finite 447,Finite 448 <=..<= Finite 448,Finite 449 <=..<= Finite 449,Finite 450 <=..< Finite 451,Finite 454 <..<= Finite 455,Finite 456 <=..<= Finite 456,Finite 459 <=..<= Finite 460,Finite 463 <=..<= Finite 463,Finite 464 <=..< Finite 465,Finite 468 <..<= Finite 469,Finite 470 <=..<= Finite 470,Finite 471 <=..<= Finite 471,Finite 472 <=..< Finite 473,Finite 476 <..<= Finite 477,Finite 478 <=..<= Finite 478,Finite 481 <=..< Finite 482,Finite 485 <..<= Finite 486,Finite 489 <=..<= Finite 489,Finite 490 <=..< Finite 491,Finite 494 <..<= Finite 495,Finite 496 <=..<= Finite 496,Finite 497 <=..<= Finite 497,Finite 498 <=..< Finite 499,Finite 502 <..<= Finite 503,Finite 504 <=..<= Finite 504,Finite 507 <=..< Finite 508]

-- fromList [Finite 2385 <=..< Finite 2386]
-- fromList [Finite 2382 <=..< Finite 2386]
-- fromList [Finite 2383 <=..< Finite 2386]
-- fromList [Finite 2378 <=..< Finite 2382,Finite 2383 <=..< Finite 2386]
-- fromList [Finite 2378 <=..< Finite 2381,Finite 2382 <=..< Finite 2385]
-- fromList [Finite 2378 <=..< Finite 2381,Finite 2382 <=..< Finite 2385,Finite 2387 <=..< Finite 2396]
-- fromList [Finite 1540 <=..< Finite 1560]
-- fromList [Finite 1540 <=..< Finite 1568]
-- fromList [Finite 1027 <=..< Finite 1055]
-- fromList [Finite 1027 <=..< Finite 1055,Finite 1055 <..< Finite 1083]
-- fromList [Finite 454 <=..< Finite 512]
-- fromList [Finite 406 <=..< Finite 512]


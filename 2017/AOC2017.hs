{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- |
-- Module      : AOC2017
-- Copyright   : (c) Justin Le 2021
-- License     : BSD3
--
-- Maintainer  : justin@jle.im
-- Stability   : experimental
-- Portability : non-portable
--
-- Gather together all challenges and collect them into a single map.
module AOC2017 (
  module AOC,
  challengeBundle2017,
)
where

import AOC.Discover
import AOC.Run
import AOC.Run.Interactive
import AOC2017.Day01 as AOC
import AOC2017.Day02 as AOC
import AOC2017.Day03 as AOC
import AOC2017.Day04 as AOC
import AOC2017.Day05 as AOC
import AOC2017.Day06 as AOC
import AOC2017.Day07 as AOC
import AOC2017.Day08 as AOC
import AOC2017.Day09 as AOC
import AOC2017.Day10 as AOC
import AOC2017.Day11 as AOC
import AOC2017.Day12 as AOC
import AOC2017.Day13 as AOC
import AOC2017.Day14 as AOC
import AOC2017.Day15 as AOC
import AOC2017.Day16 as AOC
import AOC2017.Day17 as AOC
import AOC2017.Day18 as AOC
import AOC2017.Day19 as AOC
import AOC2017.Day20 as AOC
import AOC2017.Day21 as AOC
import AOC2017.Day22 as AOC
import AOC2017.Day23 as AOC
import AOC2017.Day24 as AOC
import AOC2017.Day25 as AOC

challengeBundle2017 :: ChallengeBundle
challengeBundle2017 = CB 2017 $ mkChallengeMap $$(solutionList)

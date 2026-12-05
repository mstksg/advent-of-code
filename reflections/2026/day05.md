Advent of Parsing Instructions today heh. But overall not too bad.

```haskell
parseButt :: String -> Int -> Int
parseButt = \case
  ['*', n] -> (* digitToInt n)
  ['/', n] -> (`div` digitToInt n)
  [c, '-', '>', d] -> read . map (\r -> if r == c then d else r) . show
  "oct" -> read . flip (showIntAtBase 8 intToDigit) ""
  "bksp" -> (`div` 10)
  c -> (+ read c) . (* 10)

parseButts :: String -> [Int -> Int]
parseButts = map (parseButt . tail . init) . words
```

The typical "try N combinations of all things" is `replicateM` for lists:

```haskell
part1 :: String -> Int
part1 = sum . nubOrd . map (foldr ($) 0) . replicateM 3 . parseButts
```

For part 2 I pulled out my pre-written flood fill algorithm: we are basically
"flood filling" all of the numbers reachable from 0 with buttons.

```haskell
floodFill :: Ord a => a -> (a -> [a]) -> Set a
floodFill x0 f = go S.empty (S.singleton x0)
  where
    go innr outr
      | S.null outr' = innr'
      | otherwise = go innr' outr'
      where
        innr' = S.union innr outr
        outr' = foldMap (S.fromList . f) outr `S.difference` innr'
```

This works nicely with `sequence :: [Int -> Int] -> Int -> [Int]`, so `sequence
. parseButts` is literally the expander function (once we add the `9999`
cutoff) for our flood fill.

```haskell
part2 :: String -> Int
part2 = sum . floodFill 0 . rmap (filter (<= 9999)) . sequence . parseButts
```

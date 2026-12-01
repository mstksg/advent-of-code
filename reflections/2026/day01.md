Wow am I washed :) Some silly mistakes I made:

1. Parsed as `Double` instead of `Int` even though Double never shows up in
   Advent of Code.
2. Calculated the sum of the first three frequencies instead of the product
3. Found the product of the three least common instead of the three most
   common.

All of these silly mistakes motivate me to get back in practice haha. The
struggle is real.

Anyway in Haskell this is pretty simple, it reads the same in bash or any other
text processing language probably. Parsing is `lines`, and you can
find the freq list using `Data.Map.fromListWith (+)`. And the difference
between Part 1 and Part 2 is just the order that you sort the frequencies
before you sum them.

```haskell
import Data.Map qualified as M

-- | List of codes and their frequencies
freqList :: String -> [(String, Int)]
freqList = M.toList . M.fromListWith (+) . map (,1) . lines

part1 :: String -> Int
part1 = product . map (read . fst) . take 3 . sortOn (Down . snd) . freqList

part2 :: String -> Int
part2 = product . map (read . fst) . take 3 . sortOn snd . freqList
```

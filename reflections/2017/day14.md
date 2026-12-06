Part 1 is a simple application of the "knot hash" function we wrote:
different inputs.  We can make a row of a grid by running `knothash :: String
-> [Word8]` on the seed, using `printf` to format things as a binary string,
and then using `map (== '1')` to convert our binary string into a list of
`Bool`s.  These represent a list of "on" or "off" cells.

```haskell
mkRow :: String -> Int -> [Bool]
mkRow seed n = map (== '1') . concatMap (printf "%08b") . knothash
             $ seed ++ "-" ++ show n
```

Our grid is then just running this function for every row, to get a grid of
on/off cells:

```haskell
mkGrid :: String -> [[Bool]]
mkGrid seed = map (mkRow seed) [0..127]
```

The actual challenge is then just counting all of the `True`s:

```haskell
day14a :: String -> Int
day14a = length . filter id . concat . mkGrid
```

For Part 2, we can actually re-use the same `Disjoints` monoid that we used for
Day 12.  We'll just add in sets of neighboring lit points, and count how many
disjoint sets come out at the end.

We're going to leverage `Data.Ix`, to let us enumerate over all cells in a grid
with `range :: ((Int, Int), (Int, Int)) -> [(Int, Int)]`.  `Data.Ix` also gives
us `index :: (Int, Int) -> Int`, which allows us to "encode" a coordinate as an
`Int`, so we can use it with the `IntSet` that we wrote earlier.  (You could
just as easily use a `Set (Int, Int)` instead of an `IntSet` under `index`, but
it's significantly less performant)

```haskell
litGroups :: [[Bool]] -> Disjoints
litGroups grid = foldMap go (range r)
  where
    r = ((0,0),(127,127))
    isLit (x,y) = grid !! y !! x
    go p | isLit p   = D . S.singleton . IS.fromList
                     . map (index r) . (p:) . filter isLit
                     $ neighbors p
         | otherwise = mempty

neighbors :: (Int, Int) -> [(Int, Int)]
neighbors (x,y) = [ (x+dx, y+dy) | (dx, dy) <- [(0,1),(0,-1),(1,0),(-1,0)]
                                 , inBounds (x + dx) && inBounds (y + dy)
                  ]
  where
    inBounds z = z >= 0 && z < 128
```

So part 2 is just running `litGroups` and counting the resulting number of
disjoint groups:

```haskell
day14b :: String -> Int
day14b = S.size . getD . litGroups . mkGrid
```

Day 6 is yet another simulation of a virtual machine.  There might be an
analytic way to do things, but input size is small enough that you can just
directly simulate the machine in a reasonable time.

### Step

At the most basic level, we need to write a function to advance the simulation
one step in time:

```haskell
step :: V.Vector Int -> V.Vector Int
step v = V.accum (+) v' ((,1) <$> indices)
  where
    maxIx     = V.maxIndex v
    numBlocks = v V.! maxIx
    v'        = v V.// [(maxIx, 0)]
    indices   = (`mod` V.length v) <$> [maxIx + 1 .. maxIx + numBlocks]
```

`V.accum (+) v' ((,1) <$> indices)` will increment all indices in `indices` in
the vector by 1 -- potentially more than once times if it shows up in `indices`
multiple times.  For example, if `indices` is `[4,7,1,2,4]` will increment the
numbers at indices 4, 7, 1, 2, and 4 again (so the number at position 4 will be
incremented twice).

All that's left is generating `indices`.  We know we need an entry for every
place we want to "drop a block".  We get the starting index using `V.maxIndex`,
and so get the number of blocks to drop using `v V.! maxIx`.  Our list of
indices is just `[maxIx + 1 .. maxIx + numBlocks]`, but all `mod`'d by by the
size of `v` so we cycle through the indices.

We must remember to re-set the starting position's value to `0` before we
start.

Thanks to [glguy][] for the idea to use `accum`!

[glguy]: https://twitter.com/glguy

### Loop

We can now just `iterate step :: [V.Vector Int]`, which just contains an
infinite list of steps.  We want to now find the loops.

To do this, we can scan across `iterate step`.  We keep track of a `m :: Map a
Int`, which stores all of the previously seen states (as keys), along with *how
long ago* they were seen. We also keep track of the number of steps we have
taken so far (`n`)

```haskell
findLoop :: Ord a => [a] -> (Int, Int)
findLoop = go 0 M.empty
  where
    go _ _ []     = error "We expect an infinite list"
    go n m (x:xs) = case M.lookup x m of
        Just l  -> (n, l)
        Nothing -> go (n + 1) (M.insert x 1 m') xs
      where
        m' = succ <$> m
```

At every step, if the `Map` *does* include the previously seen state as a key,
then we're done.  We return the associated value (how long ago it was seen) and
the number of steps we have taken so far.

Otherwise, insert the new state into the `Map`, update all of the old
"last-time-seen" values (by fmapping `succ`), and move on.

### All Together

We have our whole challenge:

```haskell
day06 :: V.Vector Int -> (Int, Int)
day06 = findLoop . iterate step
```

Part 1 is the `fst` of that, and Part 2 is the `snd` of that.

We can parse the input using `V.fromList . map read . words :: String ->
V.Vector Int`.

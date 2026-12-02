Day 2 can be pretty clean with some modular arithmetic, which is where the
*finite-typelits* library comes in handy.

We can parse the colors into our `Finite 6`, which is `{0,1,2,3,4,5}`:

```haskell
colors :: Map Char (Finite 6)
colors = M.fromList $ zip "roygbv" [0..]

parse :: String -> [Finite 6]
parse = map (colors M.!)
```

Now, if we are currently on 2 (yellow) and need to get to 5 (violet), the cost
is `5 - 3` (since we start from `3` green, the spot after yellow). So the
formula for the cost of moving from `prev` to `next` is `next - (prev + 1)`.
And, if we are using `Finite 6`, the wrap-around works out.

So part 1 is just the step-by-step difference, starting from 0 (red):

```haskell
part1 :: [Finite 6] -> Int
part1 xs = sum $ zipWith go (0 : xs) xs
  where
    go prev next = fromIntegral (next - prev) + 1
```

Part 2 actually works out well for modular arithmetic too: from every step, the
optimal step is the _previous_ color from where we are, starting from red, so
we ideally want all `0`s, all `5`s, all `4`s, all `3`s, etc. in that order. For
modular arithmetic, that's just `sortOn negate`.

```haskell
part2 :: [Finite 6] -> Int
part2 = part1 . sortOn negate
```

Neat!

However, we can do even better.  We know that the cost of going from one color
to the next spot of the same color is 6. So, if all things are the same color,
that's just `6 * count`. But, we do have the situation where we de-advance
color, so we need to subtract that from our total. If you work out the
arithmetic it ends up as `6 * (count - 1) + lastItem`. This is a closed form
that we can gather in one pass, and the *foldl* library makes it easy:

```haskell
part2 :: [Int] -> Int
part2 = F.fold do
    count <- F.length
    lastItem <- fromMaybe 0 <$> F.prefilter (> 0) F.minimum
    pure $ 6 * (count - 1) + lastItem
```

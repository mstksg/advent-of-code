
One nice structure for this is an `IntMap IntSet`, where points are listed by
their `y` values first, then their `x` values. This is because most of the
lookups we will be doing involve iterating along a row, so it's nice to have
each row be separated out. Parsing it:

```haskell
scanLines :: String -> IntMap IntSet
scanLines =
  IM.fromAscList
    . filter (not . IS.null . snd)
    . zip [0 ..]
    . map (IS.fromList . map fst . filter ((== '#') . snd) . zip [0 ..])
    . lines
  where
    go (i, '#') = Just i
    go _ = Nothing
```

Now for both parts we can use the `tails` iteration trick, which lets us pick
out each item and the "rest" of the items: `tails [1,2,3,4]` gives us
`1:[2,3,4]`, `2:[3,4]`, `3:[4]` and `4:[]`. When used on an `IntSet`/`IntMap`,
they are sorted, so we can easily pick out each "value and all values greater
than it". So the loop is:

1. Iterate over each row
2. For each row, iterate over each item-and-all-items-after
3. Treat those two items as the top corners of a square, and check for the
   other corners.

```haskell
scanLineMember :: V2 Int -> IntMap IntSet -> Bool
scanLineMember (V2 x y) = any (x `IS.member`) . IM.lookup y

part1 :: IntMap Set -> Int
part1 pts = length do
    (y, xs) <- IM.toList pts
    x : xs' <- tails $ IS.toList xs
    x' <- xs'
    let y' = y + x' - x
    guard $ V2 x y' `scanLineMember` pts
    guard $ V2 x' y' `scanLineMember` pts
```

Using the *linear* library's `data V2 a = V2 a a` as a nice tuple.

For part 2 we can do the similar thing, but the "candidate second corner"
doesn't necessarily exist on the same line. Instead, we search through the rest
of the rows as well, only caring about the items with an `x` value after our
candidate first corner. This isn't as insta-efficient as our `tails` in part 1,
but we can at least get O(log n) splitting with `split`. We can use the
*linear* library's `perp :: V2 Int -> V2 Int` function to find the
perpendicular direction from the first to second corner to find the candidate
third and fourth corners.

```haskell
part2 :: IntMap Set -> Int
part2 pts = length do
    yxs@((y, xs) : _) <- tails $ IM.toList pts
    x <- IS.toList xs
    let p = V2 x y
    (y', xs') <- yxs
    x' <- IS.toList . snd . IS.split x $ xs'
    let p' = V2 x' y'
        d = perp $ p' - p
    guard $ (p + d) `scanLineMember` pts
    guard $ (p' + d) `scanLineMember` pts
```

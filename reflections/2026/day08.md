Well Part 1's solution is a bit of clean knot-tying in Haskell:

```haskell
part1 :: String -> Int -> Int -> String
part1 seed start len = take len . drop (start - 1) $ pw
  where
   pw = seed ++ concat (zipWith go [1 ..] (tails pw))
   go i = reverse . take i
```


But unfortunately that O(n) sol doesn't quite scale for part 2. So we have to
be a little smarter.

One thing I noticed is tracing where each index comes from. If you use the
example:

```
-- 0 1 2 3 4 5 6 7 8 9 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2  <- index
--                     0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5
-- a b c d e a c b e d c c a e d e b c a e c d e b c a
-- x x x x x 0 2 1 4 3 2 6 5 4 3 8 7 6 5 4 1 9 8 7 6 5  <- where it came from
--                                         0
```

Uhh i made the numbers vertical. but the first birow is the index in the
original string, and the second birow is the index where that character came
from in the algorithm.

So the pattern is: the first new item comes from `0`, then the next two from
from `2,1`, then the next three from from `4,3,2`, then the enxt four from
`6,5,4,3`, then the next five from `8,7,6,5,4`. You can group them up like:

```
[0],[2,1],[4,3,2],[6,5,4,3],[8,7,6,5,4],[10,9,8,7,6,5], ...
```

Each region starts at the triangular number index. ie, each triangle region
starts at 0, 1, 3, 6, 10, 15, etc.. And within each region, the last number is
the index of the region you are in (0, 1, 2, 3, 4, etc.), so you can compute
your "source index" by just tracing your index from the last index in your
region.

So the trick is: (for example, where does index 7 come from?)

1.  Find which triangle region you are in: 
2.  If you're in region `i`, the last index in that region is `i`, so find your
    current index relative to the position of that `i` and count up from there.
3.  Repeat until you end up back at the original string.

This is pretty much:

```haskell
triangleNumber :: Integer -> Integer
triangleNumber n = (n * (n + 1)) `div` 2

inverseTriangular :: Integer -> Integer
inverseTriangular n = floor (sqrt (8 * fromIntegral n + 1) - 1) `div` 2

backIndex :: Integer -> Integer
backIndex n = (endChun - n - 1) + chun
  where
    chun = inverseTriangular n
    endChun = triangleNumber (chun + 1)

followBack :: forall n. KnownNat n => Integer -> Finite n
followBack i = case packFinite i of
  Just t -> t
  Nothing -> followBack $ backIndex (i - fromIntegral (natVal (Proxy @n)))
```

We can use `Finite n` to represent a valid index into an original string.
`packFinite` will return `Nothing` until we are in the valid range of `0` to
`n-1`.

And so the final sol is, once we used `SV.withSizedList` from *vector-sized* to
pull out the size of the initial string into the type level:

```haskell
part1 :: String -> Int -> Int -> String
part2 seed start len =
    SV.withSizedList seed $ \v ->
      let ixes = followBack <$> take len [fromIntegral start - 1 + 100000000000000 ..]
       in SV.index v <$> ixes
```

In this context we can think of `followBack` as iterating the backjumps until
we reach a valid index of `Vector n Char`, `n` the type-level length of our
seed.

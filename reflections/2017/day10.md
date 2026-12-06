*([stream][d10s])*

[d10s]: https://www.twitch.tv/videos/208287550

I feel like I actually had a shot today, if it weren't for a couple of silly
mistakes! :(  First I forgot to add a number, then I had a stray newline in my
input for some reason.  For Day 9, I struggled to get an idea of what's going
on, but once I had a clear plan, the rest was easy.  For Day 10, the clear idea
was fast, but the many minor lapses along the way were what probably delayed me
the most :)

Our solution today revolves around this state type:

```haskell
data HashState = HS { _hsVec  :: V.Vector Int
                    , _hsPos  :: Word8
                    , _hsSkip :: Word8
                    }
```

Interesting note -- this `Vector, Int` pairing is actually something that has
come up *a lot* over the previous Advent of Code puzzles.  It's basically a
vector attached with some "index" (or "focus").  It's actually a manifestation
of the [*Store* Comonad][store].  Something like this really would have made a
lot of the previous puzzles really simple, or at least would have been very
suitable for their implementations.

[store]: http://hackage.haskell.org/package/comonad-5.0.2/docs/Control-Comonad-Store.html

### Part 1

Anyway, most of the algorithm boils down to a `foldl` with this state on some
list of inputs:

```haskell
step :: HashState -> Word8 -> HashState
step (HS v0 p0 s0) n = HS v1 p1 s1
  where
    ixes = fromIntegral . (+ p0) <$> init [0 .. n]
    vals = (v0 V.!) <$> ixes
    v1   = v0 V.// zip ixes (reverse vals)
    p1   = p0 + n + s0
    s1   = s0 + 1
```

Our updating function is somewhat of a direct translation of the requirements.
All of the indices to update are enumerated using `[0 .. n]`.  But, we only
want the first `n` items (we don't want to actually include `n`, just `n - 1`),
so we can take the `init` of it.  We shift their positions by `+ p0`.

The "trick" to the cyclic vector is that `Word8` addition is modular
arithmetic, so this will actually cause overflows to wrap around like we
require.  For example, `(+ 253) <$> [0..5]` is `[253,254,255,0,1,2]`

We also need the *values* at each of the indices, so we map `(v0 V.!)` over our
list of indices.

Finally, we use `(//) :: Vector a -> [(Int, a)] -> Vector a` to
update all of the items necessary.  `//` replaces all of the indices in the
list with the values they are paired up with.  For us, we want to put the items
back in the list in reverse order, so we zip `ixes` and `reverse vals`, so that
the indices at `ixes` are set to be the values `reverse vals`.

Our new position is `p0 + n + s0` -- the current position plus the length plus
the skip count.  Again, because of `Word8` arithmetic, this wraps around at
`255`, so it has the behavior we want.

Now we can iterate this using `foldl'`

```haskell
process :: [Word8] -> V.Vector Int
process = _hsVec . foldl' step hs0
  where
    hs0 = HS (V.generate 256 id) 0 0
```

From here, we can write our Part 1:

```haskell
day10a :: [Int] -> Int
day10a = product . V.take 2 . process
```

We can parse our input using `map read . splitOn "," :: String -> [Int]`,
`splitOn` from the *[split][]* library.

[split]: http://hackage.haskell.org/package/split

### Part 2

Part 2 is pretty straightforward in that the *logic* is extremely simple, just
do a series of transformations.

First we can make the "knot hash" itself:

```haskell
knothash :: String -> [Word8]
knothash = map (foldr xor 0) . chunksOf 16 . V.toList . process
         . concat . replicate 64 . (++ salt)
         . map (fromIntegral . ord)
  where
    salt  = [17, 31, 73, 47, 23]
```

We:

1.  Append the salt bytes at the end
2.  `concat . replicate 64 :: [a] -> [a]`, replicate the list of inputs 64 times
3.  `process` things like how we did in Part 1
4.  Break into chunks of 16 (using `chunksOf` from the *[split][]* library)
5.  `foldr` each chunk of 16 using `xor`

And our actual `day10b` is then just applying this and printing this as hex:

```haskell
day10b :: [Word8] -> String
day10b = concatMap (printf "%02x") . knothash
```

We leverage the `printf` formatter from `Text.Printf` to generate the hex,
being careful to ensure we pad the result.

Not super complicated, it's just that there are so many steps
described in the puzzle!

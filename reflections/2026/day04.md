Here is a chance to do some neat knot-tying.

Let's say that we want to evaluate if `?g?rgy?g?rgb` can be filled at cost 3.
That means that that initial `?g?` string has to be tiled at period 3. To get
anywhere with this, we'll have to fill in the `?`s consistently. We can just
jump back 3 from each one until we get a valid letter.

```
?g?rgy?g?rgb
   r<-^
     y<-^
?g?rgyrgyrgb
```

Once we backfill the `?` we can just literally compare the suffix with the
whole backfilled string, ignoring `?`s:

```haskell
goodPrefix :: String -> String -> Bool
goodPrefix prefix suffix = and $ zipWith goodMatch (backfill prefix suffix) suffix
  where
    goodMatch r c = r == '?' || c == '?' || r == c
```

```
?g?rgyrgyrgb
rgyrgyrgb...
^^^^^^^^x
```

And we can see that the tiling has a failure! It tries to unify `y` with `b`.
And note that we need the backfilling to see this, because otherwise it is not
obvious if we leave those as `?`s:

```
?g?rgy?g?rgb
rgy?g?rgb...
^^^^^^^^!
```

One nice way to back-fill this is to just zip the result with a lagged version of
itself (in this case, three steps back) and take the lagged version if you are
at a `?`. The knot tying is: "assume you have the correct back-filled list
already `res`, how would you compute lagged items of it?"

```haskell
backfill :: String -> String -> String
backfill prefix suffix = res
  where
    res = prefix ++ zipWith pick suffix res   -- recursively refer it itself
    pick '?' p = p -- backfill please
    pick r _ = r -- no need
```

And yeah that should be it. Use `inits` and `tails` to iterate over the
possible prefixes-suffixes, starting with the shorter prefixes.

```haskell
bestCost :: String -> Int
bestCost xs =
  maybe (length xs) fst . find (uncurry goodPrefix . snd)
    . drop 1 . zip [0 ..]
    $ zip (inits xs) (tails xs)

part1 :: String -> Int
part1 = sum . map bestCost . lines

part2 :: String -> Int
part2 = bestCost . concat . lines
```

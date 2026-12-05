Here is a chance to do some neat knot-tying.

Let's say that we want to evaluate if `?g?rgy?g?rgb` can be filled at cost 3.
That means that that initial `?g?` string has to be tiled at period 3: every
letter has to agree with the letter 3 steps back. We can step through the
string lagged with itself 3 steps.

The tricky thing is the `?`s which need to be filled _consistently_. To do
this, we will build a back-filled string that is compared with itself lagged by
3 steps.

-   If the current position is `?`, our backfilled value is the value three
    items back in the backfilled string.
-   If the current position is non-`?`, we can check the conflict:
    -   If it's the same as the value 3 steps back in the backfilled string,
        we're fine
    *   Otherwise, we have an inconsistency, and we can mark it with a special
        value like `!`.

By doing this, "bad cycles" and "inconsistent `?`"s both resolve themselves,
since `?`s solidify in the backfilled string as we step through.

```
?g?rgy?g?rgb
   r<-^
     y<-^
?g?rgyrgyrg!
        ^--^ conflict
```

```haskell
goodPrefix :: String -> String -> Bool
goodPrefix prefix suffix = '!' `notElem` res
  where
    res = prefix ++ zipWith pick suffix res   -- recursively refer it itself
    pick '?' p = p -- backfill please
    pick r p
      | r == p = r -- consistent
      | p == '?' = r -- nothing to conflic with
      | otherwise = '!' -- conflict
```

As a final check, we can check if we have any `!` conflicts. And, `notElem` is
short-circuiting via laziness so we only check and fill as far as we need until
we find the first conflict.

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

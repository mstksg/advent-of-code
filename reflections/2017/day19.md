Ever since discovering how fun `many` is in Day 18, I felt inspired to abuse it
again in Day 19.

In Day 19 we can use the search monad, `[]`, and combine it with `StateT` to
make what I call the "effectful search" monad, `StateT s []`.  I go over this a
bit in an [old blog post][statetlist] of mine.  An action in `StateT s []` is
an exploration down several paths, where each step could modify an internal `s`
state kept during the search.

[statetlist]: https://blog.jle.im/entry/unique-sample-drawing-searches-with-list-and-statet.html

In our case we are going to be searching through the cells of a grid, and our
state will be our current position and previous position.

I'm going to be using the *[linear][]* library's `V2 Int` type to represent a
point, mostly because it gives us a `Num` instance we can use (to add and
subtract points).

[linear]: http://hackage.haskell.org/package/linear

Any, here is our single search step:

```haskell
type Grid  = V.Vector (V.Vector Char)
type Point = L.V2 Int

neighborsOf :: Point -> [Point]
neighborsOf p0 = (+ p0) <$> [ L.V2 0 1, L.V2 0 (-1), L.V2 1 0, L.V2 (-1) 0 ]

follow :: Grid -> StateT (Point, Point) [] Char
follow g = get >>= \(p0, p1) -> do      -- last position, current position
    Just currChar <- return $ gridAt p1
    p2 <- case currChar of
        '+' -> lift $ neighbors p1
        _   -> return $ p1 + (p1 - p0)
    Just nextChar <- return $ gridAt p2
    guard $ p2       /= p0
    guard $ nextChar /= ' '
    put (p1, p2)
    return nextChar
  where
    gridAt (L.V2 x y) = (V.!? x) =<< g V.!? y
```

At each step, we:

1.  Get our current position
2.  Lookup the character at that position, which might fail if the coordinate
    is not in our grid.  If it fails, close off this branch.
3.  If it succeeds, fork into a branch for every potential new point:
    *   If the current character is `'+'`, we need to turn!  Fork off a new
        branch for every direction/neighbor.
    *   If the current character is anything else, we just move in a straight
        line.  Continue down one single branch with the new next point, in
        straight-line fashion. (Thanks, [Verlet][])
4.  Get the character at the new position.  Kill off the fork if the new
    character is out of bounds.
4.  Now kill off the current fork if:
    *   The new point is our previous location.  We don't want to go backwards.
    *   The new character is a blank line.  This means we reached a dead end.
5.  If we're still alive, update our state.
6.  Return the new character!

[Verlet]: https://en.wikipedia.org/wiki/Verlet_integration

And that's it!  One step!

And now, we can repeat this single step multiple times until we fail, using
`many :: Alternative f => f a -> f [a]`.  `many` will *repeat* the step as many
times as possible, *collect* all of the results, and *return* them in a list.
If we `many (follow g)`, we repeat `follow g` until we reach a dead end, and
then return all of the `Char`s that `follow g` emitted along the way.

```haskell
followToTheEnd :: Grid -> StateT (Point, Point) [] String
followToTheEnd g = ('|':) <$> many (follow g)
```

We add `('|':)` to the beginning of the result so we can account for the first
position's character.

And that's our full Day 19.  We can use `evalStateT :: StateT (Point, Point) []
a -> (Point, Point) -> [a]`, to get all of the successful paths (paths that are
followed to the end, using `many` in our case).  We get the first result using
`head`.  The result is a list of all characters emitted by the successful path.

```haskell
day19 :: Grid -> [Char]
day19 g = head . flip evalStateT p0 $ followToTheEnd g
  where
    p0      = (L.V2 x0 (-1), L.V2 x0 0)
    Just x0 = V.elemIndex '|' (g V.! 0)
```

Now all that is left is parsing and extracting the answers.

```haskell
day19a :: String -> String
day19a = filter isAlpha . day19 . parse

day19b :: String -> Int
day19b = length . day19 . parse

parse :: String -> V.Vector (V.Vector Char)
parse = V.fromList . map V.fromList . lines
```

Nothing too interesting here!  Just a straightforward application of the great
*[grid][]* library.

[grid]: https://hackage.haskell.org/package/grid

We barely need to wrap its `neighbor` function (which lets us move in a given
direction) for our usage:

```haskell
step :: (Int, Int) -> HexDirection -> (Int, Int)
step p = fromJust . neighbour UnboundedHexGrid p

day11a :: [HexDireciton] -> Int
day11a = distance UnboundedHexGrid (0,0) . foldl' step (0,0)
```

It's just a `foldl` of `neighbor`, and then finding the distance at the final
point.

And, like day 8's solution, all we need for Part 2 is to switch `foldl'` to
`scanl`:

```haskell
day11a :: [HexDireciton] -> Int
day11b = maximum . map (distance UnboundedHexGrid (0,0)) . scanl step (0,0)
```

`foldl` gives us the final position, but `scanl` gives us the intermediate
ones.  We just map our distance function onto all of the intermediate positions
to get a list of intermediate distances, and take the maximum of those.

The most time consuming part was probably writing the parsing function:

```haskell
parse :: String -> [HexDirection]
parse = map (parseDir . filter isAlpha) . splitOn ","
  where
    parseDir = \case
      "nw" -> Northwest
      "n"  -> North
      "ne" -> Northeast
      "se" -> Southeast
      "s"  -> South
      "sw" -> Southwest
      d    -> error $ "Bad direction " ++ d
```

Much thanks to [Amy de Buitléir][mhwombat] for the library, which does most of
the heavy lifting :)

[mhwombat]: https://github.com/mhwombat

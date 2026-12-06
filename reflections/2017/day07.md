We can just build the tree in Haskell.  We have basically a simple rose tree of
`Int`s, so we can use `Tree Int` from `Data.Tree` (from the *containers*
package).

### Part 1

Our input is essentially `M.Map String (Int, S.Set String)`, a map of string
labels to their weights and the labels of their leaves.

```haskell
-- | Returns the root label and the tree
buildTree
    :: M.Map String (Int, S.Set String)
    -> (String, Tree Int)
buildTree m = (root, result)
  where
    allChildren :: S.Set String
    allChildren = S.unions (snd <$> toList m)
    root :: String
    root = S.findMax $ M.keysSet m `S.difference` allChildren

    result :: Tree Int
    result = flip unfoldTree root $ \p ->
      let (w, cs) = m M.! p
      in  (w, toList cs)

```

Building a tree is pretty simple with `unfoldTree :: (a -> [b] -> (a,[b])) -> b
-> Tree a`.  Given an initial seed value, and a way to give a "result" (node
content) and all new seeds, it can unfold out a tree for us.  The initial seed
is the root node, and the unfolding process looks up the weights and all of the
children of the given label.

The only complication now is finding the "root" of the entire tree.  This is
simply the only symbol that is not in the union of all children sets.

We technically don't need the strings in the tree, but we do need it for Part
1, so we can return it as a second input using a tuple.

```haskell
day07a :: M.Map String (Int, S.Set String) -> String
day07a = fst . buildTree
```

One nice thing about using a tree is that we can actually visualize it using
`drawTree :: Tree String -> String` from *containers*!  It's kind of big though
so it's difficult to inspect for our actual input, but it's nice for being able
to check the sample input.

### Part 2

Time to find the bad node.

```haskell
findBad :: Tree Int -> Maybe Int
findBad t0 = listToMaybe badChildren <|> anomaly
  where
    badChildren :: [Int]
    badChildren = mapMaybe findBad $ subForest t0
    weightMap :: M.Map Int [Int]
    weightMap = M.fromListWith (++)
              . map (\t -> (sum t, [rootLabel t]))
              $ subForest t0
    anomaly :: Maybe Int
    anomaly = case sortOn (length . snd) (M.toList weightMap) of
      -- end of the line
      []                       -> Nothing
      -- all weights match
      [_]                      -> Nothing
      -- exactly one anomaly
      [(wTot1, [w]),(wTot2,_)] -> Just (w + (wTot2 - wTot1))
      -- should not happen
      _                        -> error "More than one anomaly for node"
```

At the heart of it all, we check if *any of the children* are bad, before
checking if the current node itself is bad.  This is because any anomaly on the
level of our current node is not fixable if there are any errors in children
nodes.

To isolate bad nodes, I built a `Map Int [Int]`, which is a map of unique
"total weight" to a list of all of the immediate child weights that have that
total weight.  We can build a total weight by just using `sum :: Tree Int ->
Int`, which adds up all of the weights of all of the child nodes.

If this map is empty, it means that there are no children.  `Nothing`, no
anomaly.

If this map has one item, it means that there is only one unique total weight
amongst all of the child nodes.  `Nothing`, no anomaly.

If the map has two items, it means that there are two distinct total weights,
and one of those should have exactly *one* corresponding child node.  (We can
sort the list to ensure that that anomaly node is the first one in the list)

From here we can compute what that anomaly node's weight (`w1`) should *really*
be, and return `Just` that.

Any other cases don't make sense (more than two distinct total weights, or a
situation where there isn't exactly one odd node)

```haskell
day07b :: M.Map String (Int, S.Set String) -> Int
day07b = fromJust . findBad . snd . buildTree
```

### Parsing

Parsing is straightforward but not trivial.

```haskell
parseLine :: String -> (String, (Int, S.Set String))
parseLine (words->p:w:ws) =
    (p, (read w, S.fromList (filter isAlpha <$> drop 1 ws)))
parseLine _ = error "No parse"

parse :: String -> M.Map String (Int, S.Set String)
parse = M.fromList . map parseLine . lines
```

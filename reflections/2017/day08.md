Happy to see that Day 8, like day 7, is another problem that is very suitable
for Haskell! :)

I decided to make an ADT to encode each instruction

```haskell
data Instr = Instr { _iRegister  :: String
                   , _iUpdate    :: Int
                   , _iCondReg   :: String
                   , _iPredicate :: Int -> Bool
                   }
```

It includes a register to update, an update amount, a register to check for a
condition, and a predicate to apply to see whether or not to apply an update.

So something like

```
b inc 5 if a > 1
```

would be parsed as

```haskell
Instr { _iRegister  = "b"
      , _iUpdate    = 5
      , _iCondReg   = "a"
      , _iPredicate = (> 1)
      }
```

From this, our updating function `step` is basically following the logic of the
puzzle's update process:

```haskell
step :: M.Map String Int -> Instr -> M.Map String Int
step m (Instr r u c p)
  | p (M.findWithDefault 0 c m) = M.insertWith (+) r u m
  | otherwise                   = m
```

### Part 1

So this makes Part 1 basically a simple `foldl`, to produce the final `Map` of
all the registers.  Then we use `maximum :: Ord v => Map k v -> v` to get the
maximum register value.

```haskell
day08a :: [Instr] -> Int
day08a = maximum . foldl' step M.empty
```

Note that this might potentially give the wrong answer if all register values
in the `Map` are negative.  Then `maximum` of our `Map` would be negative, but
there are still registers that exist with `0` that aren't in our `Map`.

### Part 2

Part 2 is basically a simple `scanl`.

```haskell
day08b :: [Instr] -> Int
day08b = maximum . foldMap toList . scanl' step M.empty
```

`foldl` gave us the *final* `Map`, but `scanl` gives us *all the intermediate*
`Map`s that were formed along the way.

We want the maximum value that was ever seen, so we use `foldMap toList :: [Map
k v] -> [v]` to get a list of all values ever seen, and `maximum` that list.
There are definitely more efficient ways to do this!  The same caveat
(situation where all registers are always negative) applies here.

By the way, isn't it neat that switching between Part 1 and Part 2 is just
switching between `foldl` and `scanl`?  (Observation thanks to [cocreature][])
Higher order functions and purity are the best!

[cocreature]: https://twitter.com/cocreature

### Parsing

Again, parsing an `Instr` is straightforward but non-trivial.

```haskell
parseLine :: String -> Instr
parseLine (words->r:f:u:_:c:o:x:_) =
    Instr { _iRegister  = r
          , _iUpdate    = f' (read u)
          , _iCondReg   = c
          , _iPredicate = (`op` read x)
          }
  where
    f' = case f of
      "dec" -> negate
      _     -> id
    op = case o of
      ">"  -> (>)
      ">=" -> (>=)
      "<"  -> (<)
      "<=" -> (<=)
      "==" -> (==)
      "!=" -> (/=)
      _    -> error "Invalid op"
parseLine _ = error "No parse"
```

Care has to be taken to ensure that `dec 5`, for instance, is parsed as an
update of `-5`.

It is interesting to note that -- as a consequence of laziness -- `read u` and
`f'` might never be evaluated, and `u` and `f` might never be parsed.  This is
because if the condition is found to be negative for a line, the `_iUpdate`
field is never used, so we can throw away `u` and `f` without ever evaluating
them!

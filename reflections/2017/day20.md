Day 20 starts out as a simple physics simulator/numerical integrator:

```haskell
type Point = L.V3 Int

data Particle a = P { _pAcc :: !a
                    , _pVel :: !a
                    , _pPos :: !a
                    }
  deriving (Functor, Foldable, Traversable, Show, Eq, Ord)

type System = [Particle Point]
```

Using the *[linear][]* package again, for `V3`, a 3-vector.  It's also
convenient to decide a `Particle` to contain a description of its acceleration,
velocity, and position.  Our whole system will be a list of `Particle Point`s.
Note that we parameterize `Particle` so that we can give useful higher-kinded
instances like `Functor` and `Traversable`.

Stepping the simulation ends up being just stepping every particle.
Interestingly enough, we can actually use `scanl (+) 0` (for `Traversable`) to
do the integration step:

```haskell
-- | scanl generalized to work on all Traversable
scanlT :: Traversable t => (b -> a -> b) -> b -> t a -> t b
scanlT = -- implementatation left as exercise, but I really wish this was
         -- already in base :|

step :: Num a => Particle a -> Particle a
step = scanlT (+) 0
```

This is because it replaces `_pAcc` with `0 + _pAcc`, and then it replaces
`_pVel` with `0 + _pAcc + _pVel`, and then finally replaces `_pPos` with `0 +
_pAcc + _pVel + _pPos` -- just like the problem asks!

For part 1, we can just `map step` a `System` several points, and then find
closest point:

```haskell
norm :: Point -> Int
norm = sum . fmap abs

day20a :: System -> Int
day20a = V.minIndex . V.fromList    -- hijacking minIndex from Vector
       . map (norm . _pPos)
       . (!! 1000)
       . iterate (map step)
```

However, we are really just looking for the asymptotic behavior.  In the long
run, the distance is dominated by the `|a| t^2` term, so we really just need
to look for the particle with the highest normed initial acceleration.

```haskell
day20a :: System -> Int
day20a = V.minIndex . V.fromList
       . (map . fmap) norm      -- [Particle Point] -> [Particle Int]
       . parse
```

The `Ord` instance of `Particle Int` is such that it sorts first by the `_pAcc`
field, then the `_pVel` field, then the `_pPos` field.  So it'll find first the
highest normed acceleration, and break ties using the highest normed velocity.
However, this tie breaking isn't actually sound -- there are situations where
this won't be true.  However, there were no ties in my data set so this method
was ok :)

For part 2, we can define a function that takes out all "duplicated" points,
using a frequency map and filtering for frequencies greater than 1:

```haskell
collide :: System -> System
collide s0 = filter ((`S.notMember` collisions) . _pPos) s0
  where
    collisions :: S.Set Point
    collisions = M.keysSet . M.filter @Int (> 1)
               . M.fromListWith (+)
               . map ((,1) . _pPos)
               $ toList s0
```

Now we just iterate `collide . map step`.

We can pick the thousandth element again, like we might have for part 1.
However, we can be a little smart with a stopping condition:

```haskell
day20b :: Challenge
day20b = show . length . fromJust . find stop
       . iterate (collide . map step)
       . parse
  where
    stop = (> 1000) . minimum . map (norm . _sPos)
```

Here, we iterate until the particle *closest* to the origin is greater than
a 1000-cube away from the origin.  Essentially, this is waiting until all of
the points clear a 2000-wide cube around the origin.  Thinking about the input,
there will be some particles that start out near the origin and start heading
*towards* the origin.  This condition will wait until the last of those
particles exits the origin cube, and check for the number of collisions then.

### Parsing

We can parse into `System` using really silly view patterns :)

```haskell
parse :: String -> System
parse = map parseLine . lines
  where
    parseLine :: String -> Particle Point
    parseLine (map(read.filter num).splitOn","->[pX,pY,pZ,vX,vY,vZ,aX,aY,aZ])
                = P { _pAcc = L.V3 aX aY aZ
                    , _pVel = L.V3 vX vY vZ
                    , _pPos = L.V3 pX pY pZ
                    }
    parseLine _ = error "No parse"
    num :: Char -> Bool
    num c = isDigit c || c == '-'
```

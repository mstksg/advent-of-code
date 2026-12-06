Today I actually decided to [live stream][d9s] my leader board attempt!
Admittedly I was in a new and noisy environment, so adding live streaming to
that only made my attempt a bit more complicated :)

[d9s]: https://www.twitch.tv/videos/207969022

Anyway, our solution today involves the AST `Tree`:

```haskell
data Tree = Garbage String
          | Group [Tree]
```

Getting the score is a simple recursive traversal:

```haskell
treeScore :: Tree -> Int
treeScore = go 1
  where
    go _ (Garbage _ ) = 0
    go n (Group   ts) = n + sum (go (n + 1) <$> ts)

```

Getting the total amount of garbage is, as well:

```haskell
treeGarbage :: Tree -> Int
treeGarbage (Garbage n ) = length n
treeGarbage (Group   ts) = sum (treeGarbage <$> ts)
```

And so that's essentially our entire solution:

```haskell
day09a :: Tree -> Int
day09a = treeScore

day09b :: Tree -> Int
day09b = treeGarbage
```

### Parsing

Parsing was simpler than I originally thought it would be.  We can use the
*megaparsec* library's parser combinators:

```haskell
parseTree :: Parser Tree
parseTree = P.choice [ Group   <$> parseGroup
                     , Garbage <$> parseGarbage
                     ]
  where
    parseGroup :: Parser [Tree]
    parseGroup = P.between (P.char '{') (P.char '}') $
        parseTree `P.sepBy` P.char ','
    parseGarbage :: Parser String
    parseGarbage = P.between (P.char '<') (P.char '>') $
        catMaybes <$> many garbageChar
      where
        garbageChar :: Parser (Maybe Char)
        garbageChar = P.choice
          [ Nothing <$ (P.char '!' *> P.anyChar)
          , Just    <$> P.noneOf ">"
          ]
```

Our final `Tree` is either a `Group` (parsed with `parseGroup`) or `Garbage`
(parsed with `parseGarbage`).

*   `parseGroup` parses `Tree`s separated by `,`, between curly brackets.
*   `parseGarbage`  parses many consecutive valid garbage tokens (Which may or
    may not contain a valid garbage character, `Maybe Char`), between angled
    brackets.  It `catMaybe`s the contents of all of the tokens to get all
    actual garbage characters.

    Thanks to [rafl][] for the idea of using `many` and `between` for
    `parseGarbage` instead of my original explicitly recursive solution!

[rafl]: https://github.com/rafl

And so we have:

```haskell
parse :: String -> Tree
parse = either (error . show) id . P.runParser parseTree ""
```

We do need to handle the case where the parser doesn't succeed, since
`runParser` returns an `Either`.

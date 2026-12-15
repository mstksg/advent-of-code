---
name: total-pass
description: Make a solved AoC day module total — replace every partial function (head, fromJust, findMin, !, read, error, incomplete patterns, ...) with a total version, propagating failure through Maybe so sSolve returns Nothing. Use when the user says "turn partial functions total", "totality pass", "make day N total", etc.
---

# Totality pass for a solved AoC day

**Goal: totality only.** A total function returns a result for every input and
never crashes. That is the whole goal. Do not aim for anything beyond it (better
error reporting, distinguishing failure kinds, "more correct" handling of
invalid input).

**The pass must be mechanical.** Each change is a local substitution at a
partial call site (swap in the total variant, wrap a return type in `Maybe`)
plus the minimum plumbing that forces on its callers. If making something total
would require designing anything — choosing a new library, abstraction, or
structure — that's not mechanical; don't do it.

Only touch a day the user names, and only after they've solved it.

## Find the partial spots

Read the whole file. List every place that can crash:

- partial functions: `head`, `tail`, `last`, `init`, `!!`, `V.!`, `M.!`,
  `fromJust`, `S.findMin`/`findMax`, `M.findMin`, `maximum`/`minimum` on any
  non-`NonEmpty` type (even `maximum (0 : xs)` — write
  `F1.maximum (0 :| xs)`), `read`, `error`, `undefined`, `div`/`mod` by a
  possibly-zero value
- incomplete pattern matches (`case`, `\case`, lambdas, let-patterns) — a
  `_` case that is already there and returns something sensible is fine

## Fix each one, minimally

- Swap in the total variant: `S.lookupMin`, `M.lookup`, `listToMaybe`,
  `readMaybe`, `V.!?`, `maybe` patterns, etc.
- If a helper can fail, change its return type to `Maybe` (e.g.
  `Char -> Maybe (Set Dir)` with `_ -> Nothing`). **Never** invent a fallback
  value (`_ -> S.empty`, `_ -> 0`) to avoid the `Maybe`.
- Propagate with the monad the code *already uses*:
  - in `Maybe`: `=<<`, `<$>`, `traverse`/`for`, `sequence`, do-notation
  - in the list monad: turn a `Maybe` into branches with `maybeToList` /
    `foldMap S.toList` (a `Nothing` just becomes no branches — that is total)
  - make `sSolve` return `Maybe` at the top (`noFail` dropped if needed)
- **Do not change the monad stack.** No `LogicT`, `MaybeT`, `ExceptT` or other
  new transformers. If code is in `StateT s []`, it stays in `StateT s []`.
- No new libraries or imports beyond the total variants themselves
  (e.g. `listToMaybe`, `readMaybe`). When base/containers has no total
  variant, use the `safe` library (`headMay`, `maximumMay`, `atMay`, ...).
- No new types/ADTs, no restructuring, no renames beyond what a clash forces.
- No inline type annotations (`(x :: T)`).
- Prefer `for xs \x -> ...` over `traverse (\x -> ...) xs`; `flip filterM xs
  \x -> ...` likewise.
- Keep every comment. Edit by hand with the Edit tool, never with scripts.

## Verify

```sh
nix develop -c cabal build aoc<YEAR>-lib 2>&1 | grep -A10 "Day<NN>.hs:"
nix develop -c cabal run aoc<YEAR> -- test <N>
```

Build must be warning-free for the module, and all example tests and real-input
answers must be unchanged. Hide answers when showing output. Don't commit unless
asked.

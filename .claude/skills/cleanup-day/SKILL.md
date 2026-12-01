---
name: cleanup-day
description: Post-solve cleanup of an Advent of Code day module (e.g. AOC2026/Day01.hs) — replace the AOC.Prelude + qualified-import scaffolding with minimal explicit imports, drop the scaffold pragmas and "after completing" haddock note, fill in partial type signatures, then format and build. Use when the user says "clean up day N", "post-prepare", "explicit imports for day N", etc.
---

# Clean up a solved AoC day

**The source of truth is the checklist in the day file's own module haddock**,
the paragraph starting `-- After completing the challenge, it is recommended to:`
(it comes from `template/DayXX.hs.template`). Read it from the file you are
cleaning and carry out every bullet. If the template's checklist ever changes,
follow the file, not this skill. The steps below explain how to do the current
bullets in this repo's style.

Scope is what the checklist covers: **imports, pragmas, header, and type
signatures**. Do not change solution logic, parsing, or naming unless the user
asks for it.

## Locate the file

`<YEAR>/AOC<YEAR>/Day<NN>.hs`, e.g. `2026/AOC2026/Day01.hs`. If the user doesn't
give a year, use the latest year directory. Read the whole file first, including
the checklist.

## Edits

1. **Remove scaffold pragmas** at the top:
   ```haskell
   {-# OPTIONS_GHC -Wno-unused-imports #-}
   {-# OPTIONS_GHC -Wno-unused-top-binds #-}
   ```
   (Leave any other pragmas the user added.)

2. **Trim the module haddock** once every bullet in the checklist is done:
   delete the `-- After completing the challenge, it is recommended to:`
   paragraph and its bullet list (plus the blank `--` line before it). Keep the
   header ending at
   `-- Day N.  See "AOC.Solver" for the types used in this module!`

3. **Export list**: diff-friendly, trailing comma on every entry, no blank lines:
   ```haskell
   module AOC2026.Day01 (
     day01a,
     day01b,
   )
   where
   ```
   If a part is still unsolved (`day01b` is just a stub), keep exporting it.

4. **Replace imports.** Delete `import AOC.Prelude` and every unused
   `import qualified ...` line from the template. Then add explicit imports for
   exactly what the module uses:
   - Unqualified names get an explicit import list:
     `import Data.List (sortOn)`, `import Data.Ord (Down (..))`,
     `import Text.Read (readMaybe)`.
   - The solver types always come from
     `import AOC.Solver (noFail, type (:~>) (..))` — include `noFail` only if
     used; add `dyno_` etc. if used.
   - Helpers from this repo (`freqList`, `countTrue`, `parseAsciiMap`,
     `Point`, ...) come from `AOC.Common` / `AOC.Common.*`, imported explicitly.
     Find where a name lives with `grep -rn "^name ::" common core`.
   - Keep qualified imports (`qualified Data.Map as M`, `qualified Data.Set as S`,
     ...) only if the qualifier is actually used; import the *type* unqualified
     separately when it appears in signatures: `import Data.Map (Map)`.
   - Constructors / record fields: `Type (..)` or `Type (Con)`; operators in
     parens: `((<=<))`; type operators with the `type` keyword.
   - One import per module, sorted alphabetically by module name (fourmolu
     will finalize ordering).
   - `AOC.Prelude` re-exports a lot (base, containers, lens, linear, finite,
     split, safe, ...). If unsure where a name comes from, check
     `common/AOC/Prelude.hs` or ask GHC (see Verify).

5. **Fill partial type signatures**: replace `_ :~> _` with concrete types.
   If unclear, temporarily keep the underscores and read GHC's
   `-Wpartial-type-signatures` suggestion from the build output.

## Format and verify

```sh
fourmolu -i <file>
cabal build aoc<YEAR>-lib 2>&1 | grep -A8 "Day<NN>"
```

The build must be warning-free for that module (no unused imports, no
not-in-scope errors, no partial signatures). Iterate until clean. Optionally
`cabal run aoc<YEAR> -- test <N>` to confirm answers still match.

Don't commit unless asked; if asked, the user's message style is
`cleaned up sol` / `clean up day N`.

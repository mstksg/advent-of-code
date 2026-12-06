-- |
-- Module      : AOC2017.Day09
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Day 9.  See "AOC.Solver" for the types used in this module!
module AOC2017.Day09 (
  day09a,
  day09b,
)
where

import AOC.Solver (noFail, type (:~>) (..))
import Control.Applicative (many)
import Data.Maybe (catMaybes)
import Data.Void (Void)
import qualified Text.Megaparsec as P
import qualified Text.Megaparsec.Char as P

data Tree
  = Garbage String
  | Group [Tree]

type Parser = P.Parsec Void String

parseTree :: Parser Tree
parseTree =
  P.choice
    [ Group <$> parseGroup
    , Garbage <$> parseGarbage
    ]
  where
    parseGroup :: Parser [Tree]
    parseGroup =
      P.between (P.char '{') (P.char '}') $
        parseTree `P.sepBy` P.char ','
    parseGarbage :: Parser String
    parseGarbage =
      P.between (P.char '<') (P.char '>') $
        catMaybes <$> many garbageTok
      where
        garbageTok :: Parser (Maybe Char)
        garbageTok =
          P.choice
            [ Nothing <$ (P.char '!' *> P.anySingle)
            , Just <$> P.noneOf ['>']
            ]

treeScore :: Tree -> Int
treeScore = go 1
  where
    go _ (Garbage _) = 0
    go n (Group ts) = n + sum (go (n + 1) <$> ts)

treeGarbage :: Tree -> Int
treeGarbage (Garbage n) = length n
treeGarbage (Group ts) = sum (treeGarbage <$> ts)

day09a :: Tree :~> Int
day09a =
  MkSol
    { sParse = P.parseMaybe parseTree
    , sShow = show
    , sSolve = noFail treeScore
    }

day09b :: Tree :~> Int
day09b =
  MkSol
    { sParse = P.parseMaybe parseTree
    , sShow = show
    , sSolve = noFail treeGarbage
    }

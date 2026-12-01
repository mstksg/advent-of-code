#!/usr/bin/env nix-shell
#!nix-shell --pure -i runghc -p "haskellPackages.ghcWithPackages (pkgs: [ pkgs.text pkgs.template pkgs.optparse-applicative ])"

{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wall #-}

import Control.Monad
import Data.Foldable (traverse_)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.IO as TL
import Data.Text.Template
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import qualified Options.Applicative as O
import System.Directory
import System.Exit
import System.FilePath
import Text.Printf

data Opts = Opts
  { oYear :: Integer
  , oDays :: Int
  , oForce :: Bool
  , oCheck :: Bool
  }

parseOpts :: O.Parser Opts
parseOpts =
  Opts
    <$> O.argument O.auto (O.metavar "YEAR" <> O.help "Year to initialize")
    <*> O.option
      O.auto
      ( O.long "days"
          <> O.short 'd'
          <> O.metavar "COUNT"
          <> O.value 12
          <> O.showDefault
          <> O.help "Number of challenge days"
      )
    <*> O.switch (O.long "force" <> O.short 'f' <> O.help "Overwrite existing day modules")
    <*> O.switch (O.long "check" <> O.help "Check year wiring without writing files")

main :: IO ()
main = do
  setLocaleEncoding utf8
  opts@Opts{..} <-
    O.execParser $
      O.info
        (parseOpts O.<**> O.helper)
        (O.fullDesc <> O.progDesc "Initialize or check an Advent of Code year")
  when (oDays < 1 || oDays > 25) $ die "--days must be between 1 and 25"
  dayTemplate <- template <$> T.readFile "template/DayXX.hs.template"
  partBTemplate <- template <$> T.readFile "template/DayXXb.hs.template"
  let values = withYear oYear
      imports = dayLines "import AOC%d.Day%02d as AOC" oYear oDays
      modules = dayLines "    AOC%d.Day%02d" oYear oDays
  yearBody <- renderFile "template/AOCYYYY.hs.template" $ values [(Imports, imports)]
  appBody <- renderFile "template/Main.hs.template" $ values [(Module, "Runner"), (Runner, "mainFor")]
  testBody <- renderFile "template/Main.hs.template" $ values [(Module, "Spec"), (Runner, "specFor")]
  benchBody <-
    renderFile "template/Main.hs.template" $ values [(Module, "Bench"), (Runner, "benchFor")]
  cabalBody <- renderFile "template/cabal-year.template" $ values [(Modules, modules)]
  problems <-
    concat
      <$> sequence
        [ syncDays opts dayTemplate partBTemplate
        , syncWiring opts yearBody appBody testBody benchBody
        , syncCabal opts cabalBody
        , syncFlake opts
        , syncReadme opts
        ]
  unless (null problems) do
    putStrLn "Year bootstrap is not synchronized:"
    traverse_ (putStrLn . ("  - " <>)) problems
    exitFailure

syncDays :: Opts -> Template -> Template -> IO [String]
syncDays Opts{..} dayTemplate partBTemplate = fmap concat . forM [1 .. oDays] $ \day -> do
  let fp = show oYear </> ("AOC" <> show oYear) </> printf "Day%02d.hs" day
      values = dayCtx oYear day
      finalDay = day == oDays
  partB <-
    if finalDay
      then pure ""
      else renderTemplate "Day part B template" partBTemplate values
  let dayValues =
        M.insert PartB (TL.toStrict partB) $
          M.insert PartBExport (if finalDay then "" else T.pack $ printf "\n  -- day%02db" day) values
  body <- renderTemplate "Day template" dayTemplate dayValues
  exists <- doesFileExist fp
  if oCheck
    then pure [fp <> " is missing" | not exists]
    else
      if exists && not oForce
        then [] <$ printf "%s exists, preserving it\n" fp
        else [] <$ writeLazy fp body

syncWiring :: Opts -> T.Text -> T.Text -> T.Text -> T.Text -> IO [String]
syncWiring opts@Opts{..} yearBody appBody testBody benchBody =
  concat
    <$> sequence
      [ syncYearModule opts yearBody
      , syncText opts ("app" </> exe <> ".hs") appBody
      , syncText opts ("test" </> exe <> "-test.hs") testBody
      , syncText opts ("bench" </> exe <> "-bench.hs") benchBody
      ]
  where
    y = show oYear
    exe = "aoc" <> y

syncYearModule :: Opts -> T.Text -> IO [String]
syncYearModule Opts{..} wanted = do
  exists <- doesFileExist fp
  body <- if exists then readFile fp else pure ""
  let missing = filter (not . (`isInfixOf` body)) needles
  if null missing
    then pure []
    else
      if oCheck
        then pure [fp <> if exists then " is missing generated imports or bundle wiring" else " is missing"]
        else [] <$ writeText fp wanted
  where
    fp = show oYear </> ("AOC" <> show oYear <> ".hs")
    needles =
      [printf "import AOC%d.Day%02d as AOC" oYear day | day <- [1 .. oDays]]
        <> ["challengeBundle" <> show oYear <> " = CB " <> show oYear <> " $ mkChallengeMap $$(solutionList)"]

syncText :: Opts -> FilePath -> T.Text -> IO [String]
syncText Opts{..} fp wanted = do
  exists <- doesFileExist fp
  actual <- if exists then T.readFile fp else pure ""
  if actual == wanted
    then pure []
    else
      if oCheck
        then pure [fp <> if exists then " differs from generated wiring" else " is missing"]
        else [] <$ writeText fp wanted

syncCabal :: Opts -> T.Text -> IO [String]
syncCabal Opts{..} wanted = do
  body <- readFile fp
  if marker `isInfixOf` body
    then
      pure
        [ fp <> " is missing " <> snippet
        | snippet <- requiredCabalSnippets oYear oDays
        , not (snippet `isInfixOf` body)
        ]
    else
      if oCheck
        then pure [fp <> " has no stanza for " <> show oYear]
        else [] <$ T.appendFile fp wanted
  where
    fp = "advent-of-code.cabal"
    marker = "library aoc" <> show oYear <> "-lib"

syncFlake :: Opts -> IO [String]
syncFlake Opts{..} = do
  body <- readFile fp
  if wanted `isInfixOf` body
    then pure []
    else
      if oCheck
        then pure [fp <> " does not select aoc" <> show oYear <> " as the default package"]
        else do
          let replace line
                | "default = advent-of-code.components.exes.aoc" `isInfixOf` line =
                    takeWhile (== ' ') line <> wanted
                | otherwise = line
          writeFile fp . unlines . map replace $ lines body
          pure []
  where
    fp = "flake.nix"
    wanted = "default = advent-of-code.components.exes.aoc" <> show oYear <> ";"

-- | Make sure README.md links to this year's wiki reflections, appending the
-- line to the (contiguous) block of existing reflection links.
syncReadme :: Opts -> IO [String]
syncReadme Opts{..} = do
  body <- T.readFile fp
  let ls = T.lines body
      isReflLine l = "*   [" `T.isPrefixOf` l && "/wiki/Reflections-" `T.isInfixOf` l
      (pre, rest) = break isReflLine ls
      (refls, post) = span isReflLine rest
  if wanted `elem` ls
    then pure []
    else
      if oCheck || null refls
        then pure [fp <> " does not link " <> y <> " reflections"]
        else [] <$ writeText fp (T.unlines (pre <> refls <> [wanted] <> post))
  where
    fp = "README.md"
    y = show oYear
    wanted =
      T.pack $
        printf
          "*   [%s Reflections](https://github.com/mstksg/advent-of-code/wiki/Reflections-%s)"
          y
          y

writeText :: FilePath -> T.Text -> IO ()
writeText fp body =
  createDirectoryIfMissing True (takeDirectory fp) *> T.writeFile fp body *> putStrLn ("wrote " <> fp)

writeLazy :: FilePath -> TL.Text -> IO ()
writeLazy fp body =
  createDirectoryIfMissing True (takeDirectory fp)
    *> TL.writeFile fp body
    *> putStrLn ("wrote " <> fp)

data Var
  = Year
  | Day
  | DayShort
  | Imports
  | Module
  | Runner
  | Modules
  | PartBExport
  | PartB
  deriving (Eq, Ord)

type TemplateValues = M.Map Var T.Text

dayCtx :: Integer -> Int -> TemplateValues
dayCtx year day =
  withYear
    year
    [ (Day, T.pack $ printf "%02d" day)
    , (DayShort, tshow day)
    ]

renderFile :: FilePath -> TemplateValues -> IO T.Text
renderFile fp values = do
  temp <- template <$> T.readFile fp
  TL.toStrict <$> renderTemplate fp temp values

renderTemplate :: String -> Template -> TemplateValues -> IO TL.Text
renderTemplate name temp values =
  maybe (die $ name <> " contains an unknown placeholder") pure $
    renderA temp (lookupValue values)

lookupValue :: TemplateValues -> T.Text -> Maybe T.Text
lookupValue values name = varFromText name >>= (`M.lookup` values)

varFromText :: T.Text -> Maybe Var
varFromText = (`M.lookup` vars)

vars :: M.Map T.Text Var
vars =
  M.fromList
    [ ("year", Year)
    , ("day", Day)
    , ("day_short", DayShort)
    , ("imports", Imports)
    , ("module", Module)
    , ("runner", Runner)
    , ("modules", Modules)
    , ("part_b_export", PartBExport)
    , ("part_b", PartB)
    ]

withYear :: Integer -> [(Var, T.Text)] -> TemplateValues
withYear year = M.insert Year (tshow year) . M.fromList

tshow :: Show a => a -> T.Text
tshow = T.pack . show

dayLines :: String -> Integer -> Int -> T.Text
dayLines format year days =
  T.unlines [T.pack $ printf format year day | day <- [1 .. days]]

requiredCabalSnippets :: Integer -> Int -> [String]
requiredCabalSnippets year days =
  [ "library aoc" <> y <> "-lib"
  , "executable aoc" <> y
  , "test-suite aoc" <> y <> "-test"
  , "benchmark aoc" <> y <> "-bench"
  ]
    <> [printf "AOC%d.Day%02d" year day | day <- [1 .. days]]
  where
    y = show year

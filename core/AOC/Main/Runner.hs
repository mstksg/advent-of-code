{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module AOC.Main.Runner (mainFor) where

import AOC.Discover
import AOC.Run
import AOC.Run.Config
import AOC.Run.GenTests
import AOC.Util
import Advent.Types
import Control.Applicative
import Control.DeepSeq
import Control.Exception
import Control.Monad
import Control.Monad.Except
import Control.Monad.IO.Class
import Data.Char
import Data.IORef
import qualified Data.List as L
import qualified Data.Map as M
import Data.Maybe
import qualified Data.Text as T
import Lens.Micro
import Options.Applicative
import qualified System.Console.ANSI as ANSI
import System.IO.Error
import Text.Printf
import Text.Read

data Mode
  = MRun MainRunOpts
  | MView MainViewOpts
  | MSubmit MainSubmitOpts
  | MCheck MainCheckOpts
  | MGenTests ChallengeSpec (Maybe String) Bool
  | MList

data Opts = O
  { _oMode :: !Mode
  , _oConfig :: !(Maybe FilePath)
  }

mainFor :: ChallengeBundle -> IO ()
mainFor cb@CB{..} = do
  inputCache <- newIORef Nothing
  O{..} <-
    execParser $
      info
        (parseOpts inputCache <**> helper)
        ( fullDesc
            <> header "aoc-dev - Advent of Code interactive development environment"
            <> progDesc
              ( "Run, test, bench, challenges from Advent of Code, and view prompts. Available days: "
                  ++ availableDays
              )
        )
  cfg <- configFile $ fromMaybe defConfPath _oConfig
  out <- runExceptT $ case _oMode of
    MRun mro -> void $ mainRun cb cfg mro
    MView mvo -> void $ mainView cb cfg mvo
    MSubmit mso -> void $ mainSubmit cb cfg mso
    MCheck mco -> void $ mainCheck cb cfg mco
    MGenTests spec mmodel overwrite -> do
      model <-
        maybeToEither ["No --model given and no test-model in config"] $
          mmodel <|> _cfgTestModel cfg
      written <- genTests (T.pack model) overwrite (_cfgSession cfg) _cbYear spec
      forM_ written $ liftIO . printf "Wrote %s\n"
    MList -> liftIO . putStrLn $ concat ["[", availableDays, "]"]
  forOf_ _Left out $ \e -> do
    withColor ANSI.Vivid ANSI.Red $
      putStrLn "[ERROR]"
    mapM_ putStrLn e
  where
    availableDays =
      L.intercalate ", "
        . map (show . dayInt)
        . M.keys
        $ _cbChallengeMap

-- ---------

-- | Parsers
-- ---------
readDay :: ReadM Day
readDay = eitherReader $ \s -> do
  n <- maybe (Left "Invalid day") Right $ readMaybe s
  maybe (Left "Day out of range") Right $ mkDay n

readPart :: ReadM Part
readPart = eitherReader $ \case
  "" -> Left "No part"
  "a" -> Right Part1
  "b" -> Right Part2
  _ -> Left "Invalid part (not 'a' or 'b')"

parseChallengeSpec :: Parser ChallengeSpec
parseChallengeSpec = do
  d <-
    argument
      pDay
      ( metavar "DAY"
          <> help "Day of challenge (1 - 25)"
      )
  p <-
    argument
      pPart
      ( metavar "PART"
          <> help "Challenge part (a, b, c, etc.)"
      )
  pure $ CS d p
  where
    pDay = readDay
    pPart = readPart

parseTestSpec :: Parser TestSpec
parseTestSpec = do
  d <-
    argument
      pDay
      ( metavar "DAY"
          <> help "Day of challenge (1 - 25), or \"all\""
      )
  p <-
    optional $
      argument
        pPart
        ( metavar "PART"
            <> help "Challenge part (a, b, c, etc.)"
        )
  pure $ case d of
    Just d' -> case p of
      Just p' -> TSPart (CS d' p')
      Nothing -> TSDay d'
    Nothing -> TSAll
  where
    pDay =
      asum
        [ Nothing <$ maybeReader (guard . (== "all") . map toLower)
        , Just <$> readDay
        ]
    pPart = readPart

parseOpts ::
  IORef (Maybe (Maybe (Day, String))) ->
  Parser Opts
parseOpts inputCache = do
  _oConfig <-
    optional . strOption . mconcat $
      [ long "config"
      , metavar "PATH"
      , help $ printf "Path to configuration file (default: %s)" defConfPath
      ]
  _oMode <-
    subparser . mconcat $
      [ command "run" $
          info (MRun <$> parseRun <**> helper) (progDesc "Run, test, and benchmark challenges")
      , command "view" $
          info (MView <$> parseView <**> helper) (progDesc "View a prompt for a given challenge")
      , command "submit" $
          info (MSubmit <$> parseSubmit <**> helper) (progDesc "Test and submit answers for challenges")
      , command "check" $
          info
            (MCheck <$> parseCheck <**> helper)
            (progDesc "Check locally-recorded answers against the accepted ones on Advent of Code")
      , command "test" $
          info (MRun <$> parseTest <**> helper) (progDesc "Alias for run --test")
      , command "bench" $
          info (MRun <$> parseBench <**> helper) (progDesc "Alias for run --bench")
      , command "countdown" $
          info (MView <$> parseCountdown <**> helper) (progDesc "Alias for view --countdown")
      , command "gen-tests" $
          info
            (parseGenTests <**> helper)
            (progDesc "Generate test data from the prompt's stated examples, using a local ollama model")
      , command "list" $
          info (pure MList) (progDesc "Show available days")
      ]
  pure O{..}
  where
    parseRun :: Parser MainRunOpts
    parseRun = do
      _mroSpec <- parseTestSpec
      _mroActual <-
        fmap not . switch . mconcat $
          [ long "skip"
          , short 's'
          , help "Do not run the actual input, but still run tests or benchmarks"
          ]
      _mroTest <-
        switch . mconcat $
          [ long "test"
          , short 't'
          , help "Run sample tests"
          ]
      _mroBench <-
        switch . mconcat $
          [ long "bench"
          , short 'b'
          , help "Run benchmarks"
          ]
      _mroLock <-
        switch . mconcat $
          [ long "lock"
          , short 'l'
          , help "Lock in results as \"correct\" answers"
          ]
      takeStdin <-
        switch . mconcat $
          [ long "stdin"
          , help "Take first input from stdin instead of input directory"
          ]
      pure $
        let _mroInput
              | takeStdin = \(CS d _) -> pullStdin inputCache d
              | otherwise = \_ -> pure Nothing
         in MRO{..}
    parseGenTests :: Parser Mode
    parseGenTests = do
      spec <- parseChallengeSpec
      model <-
        optional . strOption . mconcat $
          [ long "model"
          , short 'm'
          , metavar "MODEL"
          , help "ollama model to use (default: test-model from config)"
          ]
      overwrite <-
        switch . mconcat $
          [ long "force"
          , short 'f'
          , help "Overwrite existing test data"
          ]
      pure $ MGenTests spec model overwrite
    parseView :: Parser MainViewOpts
    parseView = do
      _mvoSpec <- parseTestSpec
      _mvoWait <-
        switch . mconcat $
          [ long "countdown"
          , short 'c'
          , help "Countdown until release if not yet available"
          ]
      pure MVO{..}
    parseSubmit :: Parser MainSubmitOpts
    parseSubmit = do
      _msoSpec <- parseChallengeSpec
      _msoTest <-
        fmap not . switch . mconcat $
          [ long "skip-tests"
          , short 's'
          , help "Skip running tests before submission"
          ]
      _msoForce <-
        switch . mconcat $
          [ long "force"
          , short 'f'
          , help "Always submit, even if tests fail"
          ]
      _msoLock <-
        fmap not . switch . mconcat $
          [ long "no-lock"
          , short 'n'
          , help "Do not lock in answer, even if correct submission was received"
          ]
      pure MSO{..}
    parseCheck :: Parser MainCheckOpts
    parseCheck = do
      _mcoSpec <- parseTestSpec
      _mcoWrite <-
        switch . mconcat $
          [ long "write"
          , short 'w'
          , help "Fill in missing answers and correct wrong ones on disk"
          ]
      _mcoMissingOnly <-
        switch . mconcat $
          [ long "missing-only"
          , short 'm'
          , help "Skip days where every part already has a local answer on file"
          ]
      pure MCO{..}
    parseTest :: Parser MainRunOpts
    parseTest = parseRun & mapped . mroTest .~ True
    parseBench :: Parser MainRunOpts
    parseBench = parseRun & mapped . mroBench .~ True
    parseCountdown :: Parser MainViewOpts
    parseCountdown = parseView & mapped . mvoWait .~ True

pullStdin ::
  -- | Nothing: first time; Just Nothing: failed forever.
  IORef (Maybe (Maybe (Day, String))) ->
  Day ->
  IO (Maybe String)
pullStdin inputCache d =
  readIORef inputCache >>= \case
    Nothing -> do
      out <-
        fmap eitherToMaybe . tryJust (guard . isEOFError) $
          evaluate . force =<< getContents
      writeIORef inputCache . Just $ (d,) <$> out
      pure out
    Just old -> pure . firstJust (\(d', o) -> o <$ guard (d == d')) $ old

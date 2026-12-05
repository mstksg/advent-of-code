{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : AOC.Run.GenTests
-- License     : BSD3
--
-- Stability   : experimental
-- Portability : non-portable
--
-- Generate test data from a prompt's worked examples, using a local ollama
-- model.  Only transcribes answers stated in the prompt.
module AOC.Run.GenTests (
  defaultTestModel,
  extractTests,
  genTests,
)
where

import AOC.Discover (ChallengeSpec)
import AOC.Run (withColor)
import AOC.Run.Load
import Control.Monad (when)
import Control.Monad.Except
import Control.Monad.IO.Class
import Data.Aeson (FromJSON, eitherDecode)
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import GHC.Generics (Generic)
import Ollama
import qualified System.Console.ANSI as ANSI

-- | one worked example from the prompt
data Example = Example
  { input :: Text
  , answer :: Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromJSON, ToSchema, ToJsonType)

newtype Examples = Examples {examples :: [Example]}
  deriving stock (Generic, Show)
  deriving anyclass (FromJSON, ToSchema)

defaultTestModel :: Text
defaultTestModel = "qwen3-coder:30b"

instructions :: Text
instructions =
  T.unlines
    [ "Below is an Advent of Code puzzle description. Extract every example"
    , "puzzle input whose final answer is stated explicitly in the text."
    , "Copy each input verbatim, preserving newlines exactly. Copy each answer"
    , "verbatim. Only include answers stated in the text; never compute one."
    , "Include both the full example and any individual sub-examples whose"
    , "answers are stated."
    , ""
    , "---"
    ]

-- | Ask a local model for the prompt's worked examples
extractTests ::
  -- | model
  Text ->
  -- | prompt markdown
  Text ->
  ExceptT [String] IO [(String, TestMeta)]
extractTests model prompt = do
  client <- liftIO defaultClient
  let req =
        (generateRequest (ModelName model) (instructions <> prompt))
          { genFormat = Just (formatFor @Examples)
          , genOptions = Just defaultOptions{optTemperature = Just 0}
          , genThink = Just ThinkDisabled
          }
  resp <- liftEither . either (Left . pure . show) Right =<< liftIO (generate client req)
  Examples xs <-
    liftEither . either (\e -> Left [e, T.unpack (grResponse resp)]) Right $
      eitherDecode (TLE.encodeUtf8 . TL.fromStrict $ grResponse resp)
  pure
    [ (T.unpack (T.stripEnd i), TM (Just (T.unpack (T.strip a))) M.empty)
    | Example i a <- xs
    ]

-- | Generate test data for a challenge from its prompt, printing it.  Writes
-- it to the test-data file if there isn't one yet (or if forced); otherwise
-- warns, saying whether it matches the existing file.  Returns the path if
-- written
genTests ::
  -- | model
  Text ->
  -- | overwrite existing test data
  Bool ->
  -- | session key, for fetching the prompt
  Maybe String ->
  Integer ->
  ChallengeSpec ->
  ExceptT [String] IO (Maybe FilePath)
genTests model force sess yr spec = do
  let CP{..} = challengePaths yr spec
  CD{..} <- liftIO $ challengeData sess yr spec
  prompt <- liftEither _cdPrompt
  tests <- extractTests model prompt
  when (null tests) $ throwError ["No stated examples found in prompt"]
  let out = printTests tests <> "\n"
  liftIO $ T.putStr out
  existing <- liftIO $ fmap T.pack <$> readFileMaybe _cpTests
  case existing of
    Just old
      | not force -> do
          liftIO . withColor ANSI.Vivid ANSI.Yellow . putStrLn $
            if old == out
              then "[WARNING] Test data already exists at " <> _cpTests <> " (matches; not overwritten)"
              else
                "[WARNING] Test data already exists at "
                  <> _cpTests
                  <> " (differs; not overwritten, use force to overwrite)"
          pure Nothing
    _ -> Just _cpTests <$ liftIO (T.writeFile _cpTests out)

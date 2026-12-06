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
  extractTests,
  genTests,
)
where

import AOC.Discover (ChallengeSpec (..))
import AOC.Run (withColor)
import AOC.Run.Load
import Advent (Part (..))
import Control.Monad (when)
import Control.Monad.Except
import Control.Monad.IO.Class
import Data.Aeson (FromJSON, eitherDecode)
import Data.Function (on)
import qualified Data.List as L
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

instructions :: Text
instructions =
  T.unlines
    [ "Below is an Advent of Code puzzle description. Extract every example"
    , "puzzle input whose final answer is stated explicitly in the text."
    , "Copy each input verbatim, preserving newlines exactly. Copy each answer"
    , "verbatim. Only include answers stated in the text; never compute one."
    , "If the text states intermediate values on the way to an answer (for"
    , "example, \"the largest are A, B and C; multiplying them gives D\"), the"
    , "answer is the final value (D). An answer may also be stated in words"
    , "(for example, \"these each contain one square\" gives 1 for each)."
    , "A sub-example with its own stated answer is still a separate example,"
    , "even if its answer is later combined into the full example's answer."
    , "Include both the full example and any individual sub-examples whose"
    , "answers are stated."
    , ""
    , "The text may begin with CONTEXT from an earlier part (its example"
    , "inputs, or its description), followed by the part marked EXTRACT. Only"
    , "extract examples whose answers are stated in the EXTRACT part. Such an"
    , "example may reuse an input from the CONTEXT; copy that input verbatim."
    , "Never use prose as an input."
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
  promptB <- liftEither _cdPrompt
  -- part 2 prompts don't include part 1's examples: use part 1's test
  -- inputs if there are any, otherwise its prompt
  (prompt, testsA) <- case _csPart spec of
    Part1 -> pure (promptB, [])
    Part2 -> do
      CD{_cdPrompt = promptA, _cdTests = testsA} <-
        liftIO $ challengeData sess yr spec{_csPart = Part1}
      context <- case testsA of
        [] -> liftEither promptA
        _ -> pure . T.intercalate "\n\n" $ [T.pack ("```\n" <> i <> "\n```") | (i, _) <- testsA]
      pure ("CONTEXT:\n\n" <> context <> "\n\nEXTRACT:\n\n" <> promptB, testsA)
  tests0 <- extractTests model prompt
  -- drop examples the model copied from part 1's tests
  let leaked (i, TM a _) = any (\(i', TM a' _) -> i == i' && a == a') testsA
      -- one input can't have two answers: keep the last one stated
      lastPerInput = reverse . L.nubBy ((==) `on` fst) . reverse
      tests = lastPerInput $ filter (not . leaked) tests0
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

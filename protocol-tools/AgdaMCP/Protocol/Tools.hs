{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Protocol.Tools (
  CounterGetRequest (..),
  CounterGetResponse (..),
  CounterIncrementRequest (..),
  CounterIncrementResponse (..),
  LoadRequest (..),
  renderCounterGetResponse,
  renderCounterIncrementResponse,
) where

import Autodocodec (
  HasCodec (..),
  object,
  optionalFieldWithOmittedDefault,
  requiredField,
  (.=),
 )
import Data.Text (Text)
import Data.Text qualified as Text

data CounterGetRequest = CounterGetRequest
  deriving (Eq, Show)

newtype CounterGetResponse = CounterGetResponse {count :: Int}
  deriving (Eq, Show)

newtype CounterIncrementRequest = CounterIncrementRequest {incrementBy :: Int}
  deriving (Eq, Show)

newtype CounterIncrementResponse = CounterIncrementResponse {newCount :: Int}
  deriving (Eq, Show)

data LoadRequest = LoadRequest
  { loadPath :: FilePath
  , loadArguments :: [Text]
  }
  deriving (Eq, Show)

instance HasCodec CounterGetRequest where
  codec = object "CounterGetRequest" $ pure CounterGetRequest

instance HasCodec CounterGetResponse where
  codec =
    object "CounterGetResponse" $
      CounterGetResponse
        <$> requiredField "count" "The counter's value." .= count

instance HasCodec CounterIncrementRequest where
  codec =
    object "CounterIncrementRequest" $
      CounterIncrementRequest
        <$> optionalFieldWithOmittedDefault
          "by"
          1
          "How much to add to the counter."
          .= incrementBy

instance HasCodec CounterIncrementResponse where
  codec =
    object "CounterIncrementResponse" $
      CounterIncrementResponse
        <$> requiredField "new_count" "The counter's value after adding."
          .= newCount

instance HasCodec LoadRequest where
  codec =
    object "LoadRequest" $
      LoadRequest
        <$> requiredField "path" "The Agda source file to load." .= loadPath
        <*> optionalFieldWithOmittedDefault
          "arguments"
          []
          "Agda command-line arguments for this load."
          .= loadArguments

renderCounterGetResponse :: CounterGetResponse -> Text
renderCounterGetResponse = renderCounter . count

renderCounterIncrementResponse :: CounterIncrementResponse -> Text
renderCounterIncrementResponse = renderCounter . newCount

renderCounter :: Int -> Text
renderCounter value =
  "The counter is at " <> Text.pack (show value) <> "."

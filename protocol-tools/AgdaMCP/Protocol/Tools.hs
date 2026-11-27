{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Protocol.Tools (
  CounterGetRequest (..),
  CounterGetResponse (..),
  CounterIncrementRequest (..),
  CounterIncrementResponse (..),
  LoadRequest (..),
  LoadResponse (..),
  LoadReport (..),
  LoadId (..),
  renderCounterGetResponse,
  renderCounterIncrementResponse,
) where

import Autodocodec (
  HasCodec (..),
  JSONCodec,
  JSONObjectCodec,
  dimapCodec,
  discriminatedUnionCodec,
  listCodec,
  mapToDecoder,
  mapToEncoder,
  object,
  optionalField,
  optionalFieldWith,
  optionalFieldWithOmittedDefault,
  pureCodec,
  requiredField,
  requiredFieldWith,
  textCodec,
  (.=),
 )
import Data.HashMap.Strict qualified as HashMap
import Data.Text (Text)
import Data.Text qualified as Text

import AgdaMCP.Model (
  ContextEntry (..),
  Error (..),
  Goal (..),
  GoalId (..),
  GoalShape (..),
  HiddenMetavariable (..),
  NonFatalError (..),
  Position (..),
  Span (..),
  Warning (..),
 )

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

data LoadResponse
  = LoadResponseOk LoadReport
  | LoadResponseError Error
  | LoadResponseStale
  deriving (Eq, Show)

data LoadReport = LoadReport
  { loadReportId :: LoadId
  , loadReportPath :: FilePath
  , loadReportGoals :: [(Goal, [ContextEntry])]
  , loadReportHiddenMetavariables :: [HiddenMetavariable]
  , loadReportWarnings :: [Warning]
  , loadReportNonFatalErrors :: [NonFatalError]
  }
  deriving (Eq, Show)

newtype LoadId = LoadId Text
  deriving (Eq, Ord, Show)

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
          "Agda command-line arguments for this load." -- TODO(jackson)
          .= loadArguments

instance HasCodec LoadResponse where
  codec =
    object "LoadResponse" $
      discriminatedUnionCodec "kind" encoder $
        HashMap.fromList
          [ ("ok", ("LoadResponseOk", mapToDecoder LoadResponseOk loadReportCodec))
          , ("error", ("LoadResponseError", mapToDecoder LoadResponseError errorCodec))
          , ("stale", ("LoadResponseStale", pureCodec LoadResponseStale))
          ]
   where
    encoder (LoadResponseOk report) = ("ok", mapToEncoder report loadReportCodec)
    encoder (LoadResponseError failure) = ("error", mapToEncoder failure errorCodec)
    encoder LoadResponseStale = ("stale", pureCodec ())

loadReportCodec :: JSONObjectCodec LoadReport
loadReportCodec =
  LoadReport
    <$> requiredFieldWith "load_id" loadIdCodec "The ID of this load." -- TODO(jackson)
      .= loadReportId
    <*> requiredField "path" "The file that was loaded." .= loadReportPath -- TODO(jackson)
    <*> requiredFieldWith "goals" (listCodec goalCodec) "The file's goals." -- TODO(jackson)
      .= loadReportGoals
    <*> requiredFieldWith
      "hidden_metavariables"
      (listCodec hiddenMetavariableCodec)
      "The unsolved metavariables that are not goals." -- TODO(jackson)
      .= loadReportHiddenMetavariables
    <*> requiredFieldWith "warnings" (listCodec warningCodec) "The warnings." -- TODO(jackson)
      .= loadReportWarnings
    <*> requiredFieldWith
      "non_fatal_errors"
      (listCodec nonFatalErrorCodec)
      "The errors that did not stop the load." -- TODO(jackson)
      .= loadReportNonFatalErrors

loadIdCodec :: JSONCodec LoadId
loadIdCodec = dimapCodec LoadId (\(LoadId text) -> text) textCodec

-- Model

goalCodec :: JSONCodec (Goal, [ContextEntry])
goalCodec =
  object "Goal" $
    (,)
      <$> goal .= fst
      <*> requiredFieldWith
        "context"
        (listCodec contextEntryCodec)
        "The goal's context, outermost binding first." -- TODO(jackson)
        .= snd
 where
  goal :: JSONObjectCodec Goal
  goal =
    Goal
      <$> requiredFieldWith "id" goalIdCodec "The goal's ID." .= goalId -- TODO(jackson)
      <*> requiredFieldWith "span" spanCodec "Where the goal is in the file." -- TODO(jackson)
        .= goalSpan
      <*> requiredFieldWith "shape" goalShapeCodec "What the goal asks for." -- TODO(jackson)
        .= goalShape

goalIdCodec :: JSONCodec GoalId
goalIdCodec = dimapCodec GoalId (\(GoalId number) -> number) codec

goalShapeCodec :: JSONCodec GoalShape
goalShapeCodec =
  object "GoalShape" $
    discriminatedUnionCodec "kind" encoder $
      HashMap.fromList
        [ ("type", ("GoalOfType", mapToDecoder GoalOfType ofType))
        , ("sort", ("GoalSort", pureCodec GoalSort))
        ]
 where
  encoder (GoalOfType type') = ("type", mapToEncoder type' ofType)
  encoder GoalSort = ("sort", pureCodec ())

  ofType :: JSONObjectCodec Text
  ofType = requiredField "type" "The type a term given for the goal must have." -- TODO(jackson)

hiddenMetavariableCodec :: JSONCodec HiddenMetavariable
hiddenMetavariableCodec =
  object "HiddenMetavariable" $
    HiddenMetavariable
      <$> requiredField "name" "Agda's name for the metavariable."
        .= hiddenMetavariableName
      <*> optionalFieldWith "span" spanCodec "Where the metavariable arose." -- TODO(jackson)
        .= hiddenMetavariableSpan
      <*> requiredFieldWith
        "shape"
        goalShapeCodec
        "What the metavariable stands for." -- TODO(jackson)
        .= hiddenMetavariableShape

contextEntryCodec :: JSONCodec ContextEntry
contextEntryCodec =
  object "ContextEntry" $
    ContextEntry
      <$> requiredField "original_name" "The name the binding was written with." -- TODO(jackson)
        .= contextEntryOriginalName
      <*> requiredField
        "reified_name"
        "The original name, or a fresh variant of it when it is shadowed."
        .= contextEntryReifiedName
      <*> requiredField
        "original_in_scope"
        "Whether the original name is in scope."
        .= contextEntryOriginalInScope
      <*> requiredField
        "reified_in_scope"
        "Whether the reified name is in scope."
        .= contextEntryReifiedInScope
      <*> requiredField "type" "The binding's type." .= contextEntryType
      <*> optionalField "let_value" "The binding's value, for a let binding." -- TODO(jackson)
        .= contextEntryLetValue
      <*> requiredField
        "is_instance"
        "Whether instance search considers the binding." -- TODO(jackson)
        .= contextEntryIsInstance
      <*> optionalField "cohesion" "The binding's cohesion."
        .= contextEntryCohesion
      <*> optionalField "polarity" "The binding's polarity."
        .= contextEntryPolarity
      <*> requiredField "erased" "Whether the binding is erased."
        .= contextEntryErased
      <*> optionalField "relevance" "The binding's relevance."
        .= contextEntryRelevance

errorCodec :: JSONObjectCodec Error
errorCodec =
  Error
    <$> requiredField "message" "Agda's error message." .= errorMessage
    <*> optionalFieldWith "location" locationCodec "Where the error is." -- TODO(jackson)
      .= errorPathSpan
    <*> requiredFieldWith
      "warnings"
      (listCodec warningCodec)
      "The warnings raised before the error." -- TODO(jackson)
      .= errorWarnings

warningCodec :: JSONCodec Warning
warningCodec =
  object "Warning" $
    dimapCodec Warning (\(Warning warning) -> warning) locatedMessageCodec

nonFatalErrorCodec :: JSONCodec NonFatalError
nonFatalErrorCodec =
  object "NonFatalError" $
    dimapCodec
      NonFatalError
      (\(NonFatalError failure) -> failure)
      locatedMessageCodec

locatedMessageCodec :: JSONObjectCodec (Maybe (FilePath, Span), Text)
locatedMessageCodec =
  (,)
    <$> optionalFieldWith "location" locationCodec "Where the message is about." -- TODO(jackson)
      .= fst
    <*> requiredField "message" "Agda's message." .= snd -- TODO(jackson)

locationCodec :: JSONCodec (FilePath, Span)
locationCodec =
  object "Location" $
    (,)
      <$> requiredField "path" "The file." .= fst -- TODO(jackson)
      <*> requiredFieldWith "span" spanCodec "The part of the file." .= snd -- TODO(jackson)

spanCodec :: JSONCodec Span
spanCodec =
  object "Span" $
    Span
      <$> requiredFieldWith "start" positionCodec "The first position, inclusive." -- TODO(jackson)
        .= spanStart
      <*> requiredFieldWith "end" positionCodec "The last position, exclusive." -- TODO(jackson)
        .= spanEnd

positionCodec :: JSONCodec Position
positionCodec =
  object "Position" $
    Position
      <$> requiredField "offset" "Zero-based offset in code points."
        .= positionOffset
      <*> requiredField "line" "One-based line." .= positionLine
      <*> requiredField "column" "One-based column." .= positionColumn

renderCounterGetResponse :: CounterGetResponse -> Text
renderCounterGetResponse = renderCounter . count

renderCounterIncrementResponse :: CounterIncrementResponse -> Text
renderCounterIncrementResponse = renderCounter . newCount

renderCounter :: Int -> Text
renderCounter value =
  "The counter is at " <> Text.pack (show value) <> "."

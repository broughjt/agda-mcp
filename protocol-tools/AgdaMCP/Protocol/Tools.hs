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
  SnapshotRefusal (..),
  GiveRequest (..),
  GiveItem (..),
  GiveItemAction (..),
  GiveResponse (..),
  GiveRejection (..),
  GiveRejectionReason (..),
  GiveEdit (..),
  GiveEditKind (..),
  renderCounterGetResponse,
  renderCounterIncrementResponse,
  renderLoadResponse,
  renderLoadId,
  parseLoadId,
  renderGiveResponse,
  renderSpan,
  renderShape,
  renderContextEntry,
  renderWarning,
  renderGoalId,
  renderUnknownGoal,
  renderAgdaError,
  renderReadOnlyTimeout,
  renderEditingTimeout,
  blocks,
  section,
  indent,
) where

import Autodocodec (
  HasCodec (..),
  JSONCodec,
  JSONObjectCodec,
  bimapCodec,
  dimapCodec,
  discriminatedUnionCodec,
  listCodec,
  mapToDecoder,
  mapToEncoder,
  nonEmptyCodec,
  object,
  optionalField,
  optionalFieldWith,
  optionalFieldWithOmittedDefault,
  optionalFieldWithOmittedDefaultWith,
  pureCodec,
  requiredField,
  requiredFieldWith,
  stringConstCodec,
  textCodec,
  (.=),
 )
import Control.Monad (guard)
import Data.HashMap.Strict qualified as HashMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Numeric.Natural (Natural)
import Text.Printf (printf)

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

data LoadId = LoadId
  { loadIdNonce :: Natural
  , loadIdCount :: Natural
  }
  deriving (Eq, Ord, Show)

data SnapshotRefusal
  = SnapshotRefusalUnknownLoadId
  | SnapshotRefusalSourceChanged
  | SnapshotRefusalSourceUnreadable Text
  deriving (Eq, Show)

data GiveRequest = GiveRequest
  { giveLoadId :: LoadId
  , giveItems :: NonEmpty GiveItem
  }
  deriving (Eq, Show)

data GiveItem = GiveItem
  { giveItemGoalId :: GoalId
  , giveItemAction :: GiveItemAction
  , giveItemExpression :: Text
  }
  deriving (Eq, Show)

-- TODO: Decide whether to add elaborate-give and intro
data GiveItemAction = GiveItemActionGive | GiveItemActionRefine
  deriving (Eq, Show)

data GiveResponse
  = GiveResponseRefused SnapshotRefusal
  | GiveResponseRejected GiveRejection
  | GiveResponseWriteFailed Text
  | GiveResponseApplied [GiveEdit] LoadResponse
  deriving (Eq, Show)

data GiveRejection = GiveRejection
  { giveRejectionGoalId :: GoalId
  , giveRejectionItemIndex :: Int
  , giveRejectionItemCount :: Int
  , giveRejectionReason :: GiveRejectionReason
  }
  deriving (Eq, Show)

data GiveRejectionReason
  = GiveRejectionReasonUnknownGoal
  | GiveRejectionReasonRepeatedGoal
  | GiveRejectionReasonBlankExpression
  | GiveRejectionReasonError Span Error
  deriving (Eq, Show)

data GiveEdit = GiveEdit
  { giveEditGoalId :: GoalId
  , giveEditSpan :: Span
  , giveEditText :: Text
  , giveEditKind :: GiveEditKind
  }
  deriving (Eq, Show)

data GiveEditKind
  = GiveEditKindVerbatim
  | GiveEditKindParentheses
  | GiveEditKindComputed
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
loadIdCodec = bimapCodec parseLoadId renderLoadId textCodec

parseLoadId :: Text -> Either String LoadId
parseLoadId text =
  case Text.splitOn "-" text of
    [nonce, count]
      | Right (nonce', "") <- Text.Read.hexadecimal nonce
      , Right (count', "") <- Text.Read.decimal count ->
          Right $ LoadId nonce' count'
    _ ->
      Left $ "expected a load ID such as \"a41f3c-12\", but got " <> show text

snapshotRefusalCodec :: JSONCodec SnapshotRefusal
snapshotRefusalCodec =
  object "SnapshotRefusal" $
    discriminatedUnionCodec "kind" encoder $
      HashMap.fromList
        [
          ( "unknown_load_id"
          ,
            ( "SnapshotRefusalUnknownLoadId"
            , pureCodec SnapshotRefusalUnknownLoadId
            )
          )
        ,
          ( "source_changed"
          ,
            ( "SnapshotRefusalSourceChanged"
            , pureCodec SnapshotRefusalSourceChanged
            )
          )
        ,
          ( "source_unreadable"
          ,
            ( "SnapshotRefusalSourceUnreadable"
            , mapToDecoder SnapshotRefusalSourceUnreadable message
            )
          )
        ]
 where
  encoder SnapshotRefusalUnknownLoadId = ("unknown_load_id", pureCodec ())
  encoder SnapshotRefusalSourceChanged = ("source_changed", pureCodec ())
  encoder (SnapshotRefusalSourceUnreadable message') =
    ("source_unreadable", mapToEncoder message' message)

  message :: JSONObjectCodec Text
  message = requiredField "message" "Why the file could not be read." -- TODO(jackson)

instance HasCodec GiveRequest where
  codec =
    object "GiveRequest" $
      GiveRequest
        <$> requiredFieldWith "load_id" loadIdCodec "The load whose goals to fill." -- TODO(jackson)
          .= giveLoadId
        <*> requiredFieldWith
          "gives"
          (nonEmptyCodec item)
          "The goals to fill, in order." -- TODO(jackson)
          .= giveItems
   where
    item :: JSONCodec GiveItem
    item =
      object "GiveItem" $
        GiveItem
          <$> requiredFieldWith "goal" goalIdCodec "The goal to fill." -- TODO(jackson)
            .= giveItemGoalId
          <*> optionalFieldWithOmittedDefaultWith
            "action"
            action
            GiveItemActionGive
            "Whether to give the expression or refine the goal with it." -- TODO(jackson)
            .= giveItemAction
          <*> requiredField "expression" "The Agda expression to write into the goal." -- TODO(jackson)
            .= giveItemExpression

    action :: JSONCodec GiveItemAction
    action =
      stringConstCodec $
        (GiveItemActionGive, "give") :| [(GiveItemActionRefine, "refine")]

instance HasCodec GiveResponse where
  codec =
    object "GiveResponse" $
      discriminatedUnionCodec "kind" encoder $
        HashMap.fromList
          [ ("refused", ("GiveResponseRefused", mapToDecoder GiveResponseRefused refusal))
          ,
            ( "rejected"
            , ("GiveResponseRejected", mapToDecoder GiveResponseRejected rejection)
            )
          ,
            ( "write_failed"
            , ("GiveResponseWriteFailed", mapToDecoder GiveResponseWriteFailed message)
            )
          ,
            ( "applied"
            , ("GiveResponseApplied", mapToDecoder (uncurry GiveResponseApplied) applied)
            )
          ]
   where
    encoder (GiveResponseRefused refusal') = ("refused", mapToEncoder refusal' refusal)
    encoder (GiveResponseRejected rejection') = ("rejected", mapToEncoder rejection' rejection)
    encoder (GiveResponseWriteFailed message') = ("write_failed", mapToEncoder message' message)
    encoder (GiveResponseApplied edits reload) = ("applied", mapToEncoder (edits, reload) applied)

    refusal :: JSONObjectCodec SnapshotRefusal
    refusal =
      requiredFieldWith "refusal" snapshotRefusalCodec "Why the load ID was refused." -- TODO(jackson)
    rejection :: JSONObjectCodec GiveRejection
    rejection =
      GiveRejection
        <$> requiredFieldWith "goal" goalIdCodec "The goal of the rejected item." -- TODO(jackson)
          .= giveRejectionGoalId
        <*> requiredField "item_index" "The zero-based index of the rejected item." -- TODO(jackson)
          .= giveRejectionItemIndex
        <*> requiredField "item_count" "How many items the request held." -- TODO(jackson)
          .= giveRejectionItemCount
        <*> requiredFieldWith "reason" rejectionReason "Why the item was rejected." -- TODO(jackson)
          .= giveRejectionReason

    rejectionReason :: JSONCodec GiveRejectionReason
    rejectionReason =
      object "GiveRejectionReason" $
        discriminatedUnionCodec "kind" reasonEncoder $
          HashMap.fromList
            [
              ( "unknown_goal"
              , ("GiveRejectionReasonUnknownGoal", pureCodec GiveRejectionReasonUnknownGoal)
              )
            ,
              ( "repeated_goal"
              , ("GiveRejectionReasonRepeatedGoal", pureCodec GiveRejectionReasonRepeatedGoal)
              )
            ,
              ( "blank_expression"
              ,
                ( "GiveRejectionReasonBlankExpression"
                , pureCodec GiveRejectionReasonBlankExpression
                )
              )
            ,
              ( "error"
              ,
                ( "GiveRejectionReasonError"
                , mapToDecoder (uncurry GiveRejectionReasonError) failure
                )
              )
            ]

    reasonEncoder GiveRejectionReasonUnknownGoal = ("unknown_goal", pureCodec ())
    reasonEncoder GiveRejectionReasonRepeatedGoal = ("repeated_goal", pureCodec ())
    reasonEncoder GiveRejectionReasonBlankExpression = ("blank_expression", pureCodec ())
    reasonEncoder (GiveRejectionReasonError hole failure') =
      ("error", mapToEncoder (hole, failure') failure)

    failure :: JSONObjectCodec (Span, Error)
    failure =
      (,)
        <$> requiredFieldWith "span" spanCodec "The goal the item was filling." -- TODO(jackson)
          .= fst
        <*> requiredFieldWith "error" (object "Error" errorCodec) "Agda's error." -- TODO(jackson)
          .= snd

    message :: JSONObjectCodec Text
    message = requiredField "message" "Why the file could not be written." -- TODO(jackson)
    applied :: JSONObjectCodec ([GiveEdit], LoadResponse)
    applied =
      (,)
        <$> requiredFieldWith "edits" (listCodec edit) "The edits written to the file." -- TODO(jackson)
          .= fst
        <*> requiredField "reload" "The load of the file after the edits." -- TODO(jackson)
          .= snd

    edit :: JSONCodec GiveEdit
    edit =
      object "GiveEdit" $
        GiveEdit
          <$> requiredFieldWith "goal" goalIdCodec "The goal that was filled." -- TODO(jackson)
            .= giveEditGoalId
          <*> requiredFieldWith "span" spanCodec "The part of the file that was replaced." -- TODO(jackson)
            .= giveEditSpan
          <*> requiredField "text" "The text that was written." -- TODO(jackson)
            .= giveEditText
          <*> requiredFieldWith
            "kind"
            editKind
            "How the written text relates to the expression." -- TODO(jackson)
            .= giveEditKind

    editKind :: JSONCodec GiveEditKind
    editKind =
      stringConstCodec $
        (GiveEditKindVerbatim, "verbatim")
          :| [ (GiveEditKindParentheses, "parentheses")
             , (GiveEditKindComputed, "computed")
             ]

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

renderLoadId :: LoadId -> Text
renderLoadId (LoadId nonce count) = Text.pack $ printf "%06x-%d" nonce count

renderLoadResponse :: LoadResponse -> Text
renderLoadResponse (LoadResponseOk report) =
  blocks $
    [ Text.intercalate
        "\n"
        [ verb <> countGoals (length $ loadReportGoals report)
        , "Load ID: " <> renderLoadId (loadReportId report)
        , "File: " <> Text.pack (loadReportPath report)
        ]
    ]
      <> map (uncurry renderGoal) (loadReportGoals report)
      <> section
        "Unsolved metavariables:"
        (map renderHiddenMetavariable $ loadReportHiddenMetavariables report)
      <> section "Warnings:" (map renderWarning $ loadReportWarnings report)
      <> section
        "Non-fatal errors:"
        (map renderNonFatalError $ loadReportNonFatalErrors report)
 where
  -- Non-fatal errors change the verb, but metavariable and warning sections do
  -- not alter what "succeeded" means.
  verb
    | null (loadReportNonFatalErrors report) = "Load succeeded: "
    | otherwise = "Load succeeded with errors: "
renderLoadResponse (LoadResponseError failure) =
  blocks $
    ["Load failed:", indent $ errorMessage failure]
      <> section "Warnings:" (map renderWarning $ errorWarnings failure)
renderLoadResponse LoadResponseStale =
  "Load did not finish: the file changed on disk while it was being checked. \
  \Load it again."

countGoals :: Int -> Text
countGoals 0 = "no goals"
countGoals 1 = "1 goal"
countGoals n = Text.pack (show n) <> " goals"

renderGoal :: Goal -> [ContextEntry] -> Text
renderGoal goal entries =
  Text.intercalate "\n" $
    renderGoalId (goalId goal)
      <> " at "
      <> renderSpan (goalSpan goal)
      -- We reverse context entries so they are listed innermost-first.
      : map (indent . renderContextEntry) (reverse entries)
        <> [indent $ "⊢ " <> renderShape (goalShape goal)]

renderHiddenMetavariable :: HiddenMetavariable -> Text
renderHiddenMetavariable metavariable =
  indent $
    hiddenMetavariableName metavariable
      <> maybe "" ((" at " <>) . renderSpan) (hiddenMetavariableSpan metavariable)
      <> " : "
      <> renderShape (hiddenMetavariableShape metavariable)

renderNonFatalError :: NonFatalError -> Text
renderNonFatalError (NonFatalError (_, message)) =
  -- Like warnings, the structural location beside the message is not rendered:
  -- the message embeds its own location.
  indent message

renderSnapshotRefusal :: SnapshotRefusal -> Text
renderSnapshotRefusal SnapshotRefusalUnknownLoadId =
  "Unknown load ID. The server that issued it may have restarted, or a give \
  \may have replaced that load. Load the file again, then use the load ID and \
  \goal IDs from that load result."
renderSnapshotRefusal SnapshotRefusalSourceChanged =
  "The file on disk no longer matches the source Agda checked. Load the file \
  \again, then use the load ID and goal IDs from that load result."
renderSnapshotRefusal (SnapshotRefusalSourceUnreadable message) =
  blocks
    [ "Could not read the file to check it still matches the source Agda \
      \checked. Load the file again once it is readable, then use the load ID \
      \and goal IDs from that load result."
    , indent message
    ]

renderGiveResponse :: GiveResponse -> Text
renderGiveResponse (GiveResponseRefused refusal) = renderSnapshotRefusal refusal
renderGiveResponse (GiveResponseRejected rejection) =
  blocks $ header : reason
 where
  header =
    "Rejected at "
      <> renderGoalId (giveRejectionGoalId rejection)
      <> position
      <> ". No edits were written, and the load ID and its goal IDs are still \
         \valid."
  position
    | giveRejectionItemCount rejection == 1 = ""
    | otherwise =
        " (item "
          <> Text.pack (show $ giveRejectionItemIndex rejection + 1)
          <> " of "
          <> Text.pack (show $ giveRejectionItemCount rejection)
          <> ")"
  reason = case giveRejectionReason rejection of
    GiveRejectionReasonUnknownGoal ->
      [ indent
          "There is no such goal in this load. Check the goal IDs in the \
          \result that issued the load ID." -- TODO(jackson)
      ]
    GiveRejectionReasonRepeatedGoal ->
      [ indent
          "This goal appears earlier in the same request. Each goal may \
          \appear at most once." -- TODO(jackson)
      ]
    GiveRejectionReasonBlankExpression ->
      [indent "The expression is blank. Give an Agda expression to write."]
    GiveRejectionReasonError _ failure ->
      indent (errorMessage failure)
        : section "Warnings:" (map renderWarning $ errorWarnings failure)
renderGiveResponse (GiveResponseWriteFailed message) =
  blocks
    [ "Could not write the file, so it was not modified. The load ID and its \
      \goal IDs are still valid."
    , indent message
    ]
renderGiveResponse (GiveResponseApplied edits reload) =
  blocks $
    section
      ( "Applied "
          <> Text.pack (show $ length edits)
          <> if length edits == 1 then " edit:" else " edits:"
      )
      (map renderEdit edits)
      <> [renderLoadResponse reload]
 where
  renderEdit :: GiveEdit -> Text
  renderEdit edit =
    indent $ renderGoalId (giveEditGoalId edit) <> " = " <> giveEditText edit

-- Rendering

{- | Either "n:a-b" if the start and end lines are the same, or "n:a-m:b"
otherwise.
-}
renderSpan :: Span -> Text
renderSpan s
  | positionLine start == positionLine end =
      renderPosition start <> "-" <> Text.pack (show $ positionColumn end)
  | otherwise = renderPosition start <> "-" <> renderPosition end
 where
  start = spanStart s
  end = spanEnd s

renderPosition :: Position -> Text
renderPosition (Position _ l c) =
  -- Offsets are not rendered
  Text.pack (show l) <> ":" <> Text.pack (show c)

renderShape :: GoalShape -> Text
renderShape (GoalOfType t) = t
renderShape GoalSort = "Sort"

{- | Follows @prettyResponseContext@ (EmacsTop.hs), minus its @align 10@
padding. We render cohesion as a prefix, the three-form name rule, one
comma-separated attribute group in Agda's order appended after the type, and
a let value on its own line.
-}
renderContextEntry :: ContextEntry -> Text
renderContextEntry entry =
  case contextEntryLetValue entry of
    Nothing -> typed
    Just value -> typed <> "\n" <> name <> " = " <> value
 where
  typed = nameWithMaybeCohesion <> " : " <> contextEntryType entry <> attributeGroup
  nameWithMaybeCohesion = maybe name (<> (" " <> name)) $ contextEntryCohesion entry
  name
    | not (contextEntryOriginalInScope entry) = contextEntryReifiedName entry
    | contextEntryOriginalName entry == contextEntryReifiedName entry =
        contextEntryOriginalName entry
    | otherwise =
        contextEntryOriginalName entry <> " = " <> contextEntryReifiedName entry
  attributeGroup
    | null attributes = ""
    | otherwise = " (" <> Text.intercalate ", " attributes <> ")"
  attributes =
    catMaybes
      [ "not in scope" <$ guard (not $ contextEntryReifiedInScope entry)
      , "erased" <$ guard (contextEntryErased entry)
      , contextEntryRelevance entry
      , contextEntryPolarity entry
      , "instance" <$ guard (contextEntryIsInstance entry)
      ]

renderWarning :: Warning -> Text
renderWarning (Warning (_, message)) =
  -- The structural location beside the message is not rendered. The message
  -- embeds its own location, so printing both would print it twice.
  indent message

renderGoalId :: GoalId -> Text
renderGoalId (GoalId n) = "?" <> Text.pack (show n)

renderUnknownGoal :: GoalId -> Text
renderUnknownGoal unknownId =
  "No goal "
    <> renderGoalId unknownId
    <> " in the current load. Check the goal IDs in the most recent result."

renderAgdaError :: Text -> Error -> Text
renderAgdaError headline e =
  blocks $
    [headline, indent $ errorMessage e]
      <> section "Warnings:" (map renderWarning $ errorWarnings e)

renderReadOnlyTimeout :: Int -> Text
renderReadOnlyTimeout seconds =
  "The call ran longer than its timeout of "
    <> renderSeconds seconds
    <> " and was canceled. Nothing was modified, and the file loaded before \
       \the call is still the current one, so its load ID and goal IDs remain \
       \valid. Retry with a larger `timeout` if the work needs longer."

renderEditingTimeout :: Int -> Text
renderEditingTimeout seconds =
  "The call ran longer than its timeout of "
    <> renderSeconds seconds
    <> " and was canceled. If it had already written its edits, the file on \
       \disk has changed but has not been checked, and the other tools refuse \
       \to work against the earlier load until you call `load` again. Load the \
       \file to see where it stands, and retry with a larger `timeout` if the \
       \work needs longer."

renderSeconds :: Int -> Text
renderSeconds 1 = "1 second"
renderSeconds seconds = Text.pack (show seconds) <> " seconds"

-- | Blocks are separated by one blank line.
blocks :: [Text] -> Text
blocks = Text.intercalate "\n\n"

-- | A titled section around its already-indented items, or the empty string.
section :: Text -> [Text] -> [Text]
section _ [] = []
section title items = [title <> "\n" <> blocks items]

-- | Every line, so multi-line payloads keep their own internal indentation.
indent :: Text -> Text
indent = Text.intercalate "\n" . map ("  " <>) . Text.splitOn "\n"

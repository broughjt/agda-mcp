{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Protocol.Tools (
  Tool (..),
  loadTool,
  giveTool,
  goalTool,
  checkTool,
  inferTool,
  computeTool,
  caseSplitTool,
  loadPathHelp,
  loadArgumentsHelp,
  loadIdHelp,
  goalHelp,
  scopeHelp,
  giveExpressionHelp,
  checkExpressionHelp,
  inferExpressionHelp,
  computeExpressionHelp,
  normalizationHelp,
  defaultNormalization,
  computeModeHelp,
  defaultComputeMode,
  timeoutHelp,
  defaultTimeout,
  TimedRequest (..),
  TimedResponse (..),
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
  GoalRequest (..),
  GoalResponse (..),
  CheckRequest (..),
  CheckResponse (..),
  InferRequest (..),
  InferResponse (..),
  InferReport (..),
  ComputeRequest (..),
  ComputeResponse (..),
  CaseSplitRequest (..),
  CaseSplitResponse (..),
  CaseSplitRejection (..),
  CaseSplitRejectionReason (..),
  CaseSplitEdit (..),
  ClauseLayout (..),
  layoutClauses,
  parseVariable,
  renderLoadResponse,
  renderLoadId,
  parseLoadId,
  renderGiveResponse,
  renderGoalResponse,
  renderCheckResponse,
  renderInferResponse,
  renderComputeResponse,
  renderCaseSplitResponse,
  renderNormalization,
  parseNormalization,
  renderComputeMode,
  parseComputeMode,
  renderSpan,
  renderShape,
  renderContextEntry,
  renderWarning,
  renderGoalId,
  parseGoalId,
  renderUnknownGoal,
  renderAgdaError,
  blocks,
  section,
  indent,
) where

import Autodocodec (
  HasCodec (..),
  HasObjectCodec (..),
  JSONCodec,
  JSONObjectCodec,
  bimapCodec,
  dimapCodec,
  discriminatedUnionCodec,
  disjointEitherCodec,
  listCodec,
  mapToDecoder,
  mapToEncoder,
  named,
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
import Data.Foldable (find, toList)
import Data.HashMap.Strict qualified as HashMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Numeric.Natural (Natural)
import Text.Printf (printf)

import AgdaMCP.Model (
  ComputeMode (..),
  ContextEntry (..),
  Error (..),
  Goal (..),
  GoalId (..),
  GoalReport (..),
  GoalShape (..),
  Have (..),
  HiddenMetavariable (..),
  MakeCaseVariant (..),
  NonFatalError (..),
  Normalization (..),
  Position (..),
  Span (..),
  Warning (..),
 )

data TimedRequest request = TimedRequest
  { timedRequestTimeout :: Natural
  -- ^ In seconds.
  , timedRequestRequest :: request
  }
  deriving (Eq, Show)

data TimedResponse response
  = TimedResponseTimedOut Natural
  | TimedResponseFinished response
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
  | GiveResponseApplied [GiveEdit] (TimedResponse LoadResponse)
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

data GoalRequest = GoalRequest
  { goalRequestLoadId :: LoadId
  , goalRequestGoalId :: GoalId
  , goalRequestNormalization :: Normalization
  }
  deriving (Eq, Show)

data GoalResponse
  = GoalResponseRefused SnapshotRefusal
  | GoalResponseUnknownGoal GoalId
  | GoalResponseError Error
  | GoalResponseOk GoalId Normalization GoalReport
  deriving (Eq, Show)

data CheckRequest = CheckRequest
  { checkRequestLoadId :: LoadId
  , checkRequestGoalId :: GoalId
  , checkRequestNormalization :: Normalization
  , checkRequestExpression :: Text
  }
  deriving (Eq, Show)

data CheckResponse
  = CheckResponseRefused SnapshotRefusal
  | CheckResponseUnknownGoal GoalId
  | CheckResponseBlankExpression
  | CheckResponseError GoalId Error
  | CheckResponseOk GoalId Text
  deriving (Eq, Show)

data InferRequest = InferRequest
  { inferRequestLoadId :: LoadId
  , inferRequestGoalId :: Maybe GoalId
  -- ^ @Nothing@ is the top level of the file.
  , inferRequestNormalization :: Normalization
  , inferRequestExpression :: Text
  }
  deriving (Eq, Show)

data InferResponse
  = InferResponseRefused SnapshotRefusal
  | InferResponseUnknownGoal GoalId
  | InferResponseBlankExpression
  | InferResponseError (Maybe GoalId) Error
  | InferResponseOk (Maybe GoalId) InferReport
  deriving (Eq, Show)

data InferReport = InferReport
  { inferReportExpression :: Text
  , inferReportHave :: Have
  , inferReportGoalBoundary :: [Text]
  }
  deriving (Eq, Show)

data ComputeRequest = ComputeRequest
  { computeRequestLoadId :: LoadId
  , computeRequestGoalId :: Maybe GoalId
  -- ^ @Nothing@ is the top level of the file.
  , computeRequestMode :: ComputeMode
  , computeRequestExpression :: Text
  }
  deriving (Eq, Show)

data ComputeResponse
  = ComputeResponseRefused SnapshotRefusal
  | ComputeResponseUnknownGoal GoalId
  | ComputeResponseBlankExpression
  | ComputeResponseError (Maybe GoalId) Error
  | ComputeResponseOk (Maybe GoalId) ComputeMode Text
  deriving (Eq, Show)

data CaseSplitRequest = CaseSplitRequest
  { caseSplitRequestLoadId :: LoadId
  , caseSplitRequestGoalId :: GoalId
  , caseSplitRequestVariables :: [Text]
  -- ^ Empty introduces the clause's remaining arguments.
  }
  deriving (Eq, Show)

data CaseSplitResponse
  = CaseSplitResponseRefused SnapshotRefusal
  | CaseSplitResponseRejected CaseSplitRejection
  | CaseSplitResponseWriteFailed Text
  | CaseSplitResponseApplied CaseSplitEdit (TimedResponse LoadResponse)
  deriving (Eq, Show)

data CaseSplitRejection = CaseSplitRejection
  { caseSplitRejectionGoalId :: GoalId
  , caseSplitRejectionReason :: CaseSplitRejectionReason
  }
  deriving (Eq, Show)

data CaseSplitRejectionReason
  = CaseSplitRejectionReasonUnknownGoal
  | CaseSplitRejectionReasonError Error
  deriving (Eq, Show)

data CaseSplitEdit = CaseSplitEdit
  { caseSplitEditGoalId :: GoalId
  , caseSplitEditSpan :: Span
  , caseSplitEditVariant :: MakeCaseVariant
  , caseSplitEditLayout :: ClauseLayout
  , caseSplitEditClauses :: [Text]
  , caseSplitEditCollapsesWhere :: Bool
  }
  deriving (Eq, Show)

data ClauseLayout = OnePerLine | Inline
  deriving (Eq, Show)

-- Tools

data Tool request response = Tool
  { toolName :: Text
  , toolSummary :: Text
  , toolDescription :: Text
  , toolRender :: response -> Text
  }

loadTool :: Tool (TimedRequest LoadRequest) (TimedResponse LoadResponse)
loadTool =
  Tool
    { toolName = "load"
    , toolSummary = "Load and type-check an Agda file."
    , toolDescription =
        "Load and type-check an Agda source file. On success, reports a load ID and each open goal with its local context and type, followed by any unsolved metavariables that are not goals, warnings, and non-fatal errors. On failure, prints the error and associated warnings. Other tools take the generated load ID to reference the checked state of the file. They refuse when the file has changed on disk or has been loaded again, so reload after editing the file manually."
    , toolRender = renderTimedResponse renderLoadResponse
    }

giveTool :: Tool (TimedRequest GiveRequest) (TimedResponse GiveResponse)
giveTool =
  Tool
    { toolName = "give"
    , toolSummary = "Fill goals with expressions."
    , toolDescription =
        "Fill open goals of a loaded file by writing expressions into them. The goals are filled in order, and are either all accepted or all rejected. On failure, nothing is written and the load ID and corresponding goal IDs stay valid. On success, the file is rewritten and loaded again, and a new load ID and goal IDs replace the old ones. The written expressions may differ from the input expressions (parenthesized, or computed by a refine)."
    , toolRender = renderEditingTimedResponse renderGiveResponse
    }

goalTool :: Tool (TimedRequest GoalRequest) (TimedResponse GoalResponse)
goalTool =
  Tool
    { toolName = "goal"
    , toolSummary = "Show a goal's type and context."
    , toolDescription =
        "Inspect an open goal of a loaded file without modifying anything. Reports the type of the goal, its local context, its cubical boundary when there is one, and any unsolved constraints mentioning the goal. Types are rendered at the requested normalization."
    , toolRender = renderTimedResponse renderGoalResponse
    }

checkTool :: Tool (TimedRequest CheckRequest) (TimedResponse CheckResponse)
checkTool =
  Tool
    { toolName = "check"
    , toolSummary = "Check an expression against a goal's type."
    , toolDescription =
        "Check an expression against the type of an open goal. Nothing is modified, so this may be used as a dry run before give. The response states whether the expression checks, and on success reports the elaborated expression. The elaboration is rendered at the requested normalization."
    , toolRender = renderTimedResponse renderCheckResponse
    }

inferTool :: Tool (TimedRequest InferRequest) (TimedResponse InferResponse)
inferTool =
  Tool
    { toolName = "infer"
    , toolSummary = "Infer the type of an expression."
    , toolDescription =
        "Infer the type of an expression, either in the scope of an open goal or, when no goal is given, at the top level of the file. Nothing is modified. Types are rendered at the requested normalization."
    , toolRender = renderTimedResponse renderInferResponse
    }

computeTool ::
  Tool (TimedRequest ComputeRequest) (TimedResponse ComputeResponse)
computeTool =
  Tool
    { toolName = "compute"
    , toolSummary = "Compute the normal form of an expression."
    , toolDescription =
        "Compute the normal form of an expression, either in the scope of an open goal or, when no goal is given, at the top level of the file. Nothing is modified."
    , toolRender = renderTimedResponse renderComputeResponse
    }

caseSplitTool ::
  Tool (TimedRequest CaseSplitRequest) (TimedResponse CaseSplitResponse)
caseSplitTool =
  Tool
    { toolName = "case-split"
    , toolSummary = "Split a goal's clause into cases."
    , toolDescription =
        "Split an open goal into cases, replacing the clause containing the goal with one clause per case. Pass the pattern variables to split on, or the empty list to introduce the clause's remaining arguments. A variable not currently in scope is revealed as a visible pattern rather than split on."
    , toolRender = renderEditingTimedResponse renderCaseSplitResponse
    }

timeoutHelp :: Text
timeoutHelp =
  "How long the call may run, in seconds, before it is canceled. Time spent waiting for other calls is not counted."

defaultTimeout :: Natural
defaultTimeout = 120

instance (HasObjectCodec request) => HasCodec (TimedRequest request) where
  codec =
    object "TimedRequest" $
      flip TimedRequest
        <$> objectCodec .= timedRequestRequest
        <*> optionalFieldWithOmittedDefault "timeout" defaultTimeout timeoutHelp
          .= timedRequestTimeout

instance (HasCodec response) => HasCodec (TimedResponse response) where
  codec =
    dimapCodec
      (either TimedResponseTimedOut TimedResponseFinished)
      toEither
      $ disjointEitherCodec timedOut codec
   where
    toEither (TimedResponseTimedOut seconds) = Left seconds
    toEither (TimedResponseFinished response) = Right response

    timedOut :: JSONCodec Natural
    timedOut =
      object "TimedOut" $
        discriminatedUnionCodec
          "kind"
          (\seconds -> ("timed_out", mapToEncoder seconds timeout))
          (HashMap.singleton "timed_out" ("TimedOut", mapToDecoder id timeout))

    timeout :: JSONObjectCodec Natural
    timeout = requiredField "timeout" "The timeout the call ran past, in seconds."

loadPathHelp :: Text
loadPathHelp = "The Agda source file to load."

loadArgumentsHelp :: Text
loadArgumentsHelp =
  "Agda command-line options for the load, such as `--safe` or `--include-path=src`."

instance HasObjectCodec LoadRequest where
  objectCodec =
    LoadRequest
      <$> requiredField "path" loadPathHelp .= loadPath
      <*> optionalFieldWithOmittedDefault "arguments" [] loadArgumentsHelp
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
    <$> requiredFieldWith
      "load_id"
      loadIdCodec
      "An ID for referencing the checked state produced by a load."
      .= loadReportId
    <*> requiredField "path" "The path that was loaded." .= loadReportPath
    <*> requiredFieldWith
      "goals"
      (listCodec goalCodec)
      "The list of open goals in the file."
      .= loadReportGoals
    <*> requiredFieldWith
      "hidden_metavariables"
      (listCodec hiddenMetavariableCodec)
      "The unsolved metavariables that are not goals."
      .= loadReportHiddenMetavariables
    <*> requiredFieldWith "warnings" (listCodec warningCodec) "A list of warnings."
      .= loadReportWarnings
    <*> requiredFieldWith
      "non_fatal_errors"
      (listCodec nonFatalErrorCodec)
      "A list of errors that did not prevent the load."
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
  message = requiredField "message" "The reason the file could not be read."

refusalCodec :: JSONObjectCodec SnapshotRefusal
refusalCodec =
  requiredFieldWith
    "refusal"
    snapshotRefusalCodec
    "The reason the load ID was refused."

loadIdHelp :: Text
loadIdHelp = "The load ID returned for the file."

goalHelp :: Text
goalHelp = "The goal ID, such as `0` for `?0`."

scopeHelp :: Text
scopeHelp =
  "With a goal, such as `0` or `?0`, the scope in which to read the expression. Without a goal, the expression is read at the top level of the file."

giveExpressionHelp :: Text
giveExpressionHelp = "The Agda expression to write into the goal."

instance HasObjectCodec GiveRequest where
  objectCodec =
    GiveRequest
      <$> requiredFieldWith "load_id" loadIdCodec loadIdHelp
        .= giveLoadId
      <*> requiredFieldWith
        "gives"
        (nonEmptyCodec codec)
        "The goals to fill, in order. Each goal may appear at most once."
        .= giveItems

instance HasCodec GiveItem where
  codec =
    object "GiveItem" $
      GiveItem
        <$> requiredFieldWith "goal" goalIdCodec goalHelp
          .= giveItemGoalId
        <*> optionalFieldWithOmittedDefaultWith
          "action"
          action
          GiveItemActionGive
          "`give` checks the expression against the goal and writes it. `refine` applies it and leaves new goals for its missing arguments. Defaults to `give`."
          .= giveItemAction
        <*> requiredField "expression" giveExpressionHelp
          .= giveItemExpression
   where
    action :: JSONCodec GiveItemAction
    action =
      stringConstCodec $
        (GiveItemActionGive, "give") :| [(GiveItemActionRefine, "refine")]

instance HasCodec GiveResponse where
  codec =
    object "GiveResponse" $
      discriminatedUnionCodec "kind" encoder $
        HashMap.fromList
          [
            ( "refused"
            , ("GiveResponseRefused", mapToDecoder GiveResponseRefused refusalCodec)
            )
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
    encoder (GiveResponseRefused refusal') = ("refused", mapToEncoder refusal' refusalCodec)
    encoder (GiveResponseRejected rejection') = ("rejected", mapToEncoder rejection' rejection)
    encoder (GiveResponseWriteFailed message') = ("write_failed", mapToEncoder message' message)
    encoder (GiveResponseApplied edits reload) = ("applied", mapToEncoder (edits, reload) applied)

    rejection :: JSONObjectCodec GiveRejection
    rejection =
      GiveRejection
        <$> requiredFieldWith "goal" goalIdCodec "The goal of the rejected give item."
          .= giveRejectionGoalId
        <*> requiredField "item_index" "The zero-based index of the rejected give item."
          .= giveRejectionItemIndex
        <*> requiredField "item_count" "The number of give items the request contained."
          .= giveRejectionItemCount
        <*> requiredFieldWith
          "reason"
          rejectionReason
          "The reason the give item was rejected."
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
        <$> requiredFieldWith "span" spanCodec "The goal of the give item."
          .= fst
        <*> requiredFieldWith
          "error"
          (object "Error" errorCodec)
          "The error preventing the give."
          .= snd

    message :: JSONObjectCodec Text
    message = requiredField "message" "The reason the file could not be written."
    applied :: JSONObjectCodec ([GiveEdit], TimedResponse LoadResponse)
    applied =
      (,)
        <$> requiredFieldWith "edits" (listCodec edit) "The edits written to the file."
          .= fst
        <*> requiredField "reload" "The result of loading the file after the edits."
          .= snd

    edit :: JSONCodec GiveEdit
    edit =
      object "GiveEdit" $
        GiveEdit
          <$> requiredFieldWith "goal" goalIdCodec "The goal that was filled."
            .= giveEditGoalId
          <*> requiredFieldWith "span" spanCodec "The part of the file that was replaced."
            .= giveEditSpan
          <*> requiredField "text" "The written text."
            .= giveEditText
          <*> requiredFieldWith
            "kind"
            editKind
            "Whether the expression was written verbatim, had parentheses added, or was computed by Agda."
            .= giveEditKind

    editKind :: JSONCodec GiveEditKind
    editKind =
      stringConstCodec $
        (GiveEditKindVerbatim, "verbatim")
          :| [ (GiveEditKindParentheses, "parentheses")
             , (GiveEditKindComputed, "computed")
             ]

normalizationHelp :: Text
normalizationHelp =
  "The degree to which to normalize reported types. Defaults to `simplified`, which is what Agda's interactive goal display shows, but which does not unfold definitions. The `normalized` option unfolds definitions all the way, while `asis` reports types exactly as written."

-- Agda's Emacs mode displays goals simplified unless given a prefix argument
-- (@agda2-maybe-normalised@, agda2-mode.el).
defaultNormalization :: Normalization
defaultNormalization = Simplified

normalizationCodec :: JSONCodec Normalization
normalizationCodec =
  stringConstCodec $
    fmap
      (\normalization -> (normalization, renderNormalization normalization))
      normalizations

normalizations :: NonEmpty Normalization
normalizations = AsIs :| [Instantiated, HeadNormal, Simplified, Normalized]

parseNormalization :: Text -> Either String Normalization
parseNormalization = parseOneOf renderNormalization normalizations

computeModeHelp :: Text
computeModeHelp =
  "The degree to which to compute the expression. Defaults to `normal`, which computes the normal form. The `head` option stops at weak head normal form, while `ignore_abstract` computes the normal form and also unfolds abstract and non-terminating definitions."

defaultComputeMode :: ComputeMode
defaultComputeMode = DefaultCompute

computeModeCodec :: JSONCodec ComputeMode
computeModeCodec =
  stringConstCodec $ fmap (\mode -> (mode, renderComputeMode mode)) computeModes

computeModes :: NonEmpty ComputeMode
computeModes = DefaultCompute :| [HeadCompute, IgnoreAbstract]

parseComputeMode :: Text -> Either String ComputeMode
parseComputeMode = parseOneOf renderComputeMode computeModes

parseOneOf :: (a -> Text) -> NonEmpty a -> Text -> Either String a
parseOneOf render choices text =
  maybe
    ( Left $
        "expected one of "
          <> Text.unpack (Text.intercalate ", " . map render $ toList choices)
          <> ", but got "
          <> show text
    )
    Right
    $ find ((== text) . render) choices

unknownGoalCodec :: JSONObjectCodec GoalId
unknownGoalCodec =
  requiredFieldWith
    "goal"
    goalIdCodec
    "The goal ID that names no goal of the load."

instance HasObjectCodec GoalRequest where
  objectCodec =
    GoalRequest
      <$> requiredFieldWith "load_id" loadIdCodec loadIdHelp
        .= goalRequestLoadId
      <*> requiredFieldWith "goal" goalIdCodec goalHelp .= goalRequestGoalId
      <*> optionalFieldWithOmittedDefaultWith
        "normalization"
        normalizationCodec
        defaultNormalization
        normalizationHelp
        .= goalRequestNormalization

instance HasCodec GoalResponse where
  codec =
    object "GoalResponse" $
      discriminatedUnionCodec "kind" encoder $
        HashMap.fromList
          [
            ( "refused"
            , ("GoalResponseRefused", mapToDecoder GoalResponseRefused refusalCodec)
            )
          ,
            ( "unknown_goal"
            ,
              ( "GoalResponseUnknownGoal"
              , mapToDecoder GoalResponseUnknownGoal unknownGoalCodec
              )
            )
          , ("error", ("GoalResponseError", mapToDecoder GoalResponseError errorCodec))
          ,
            ( "ok"
            ,
              ( "GoalResponseOk"
              , mapToDecoder
                  (\(goalId', normalization, report) -> GoalResponseOk goalId' normalization report)
                  ok
              )
            )
          ]
   where
    encoder (GoalResponseRefused refusal) = ("refused", mapToEncoder refusal refusalCodec)
    encoder (GoalResponseUnknownGoal unknownId) =
      ("unknown_goal", mapToEncoder unknownId unknownGoalCodec)
    encoder (GoalResponseError failure) = ("error", mapToEncoder failure errorCodec)
    encoder (GoalResponseOk goalId' normalization report) =
      ("ok", mapToEncoder (goalId', normalization, report) ok)

    ok :: JSONObjectCodec (GoalId, Normalization, GoalReport)
    ok =
      (,,)
        <$> requiredFieldWith "goal" goalIdCodec "The goal that was inspected."
          .= (\(goalId', _, _) -> goalId')
        <*> requiredFieldWith
          "normalization"
          normalizationCodec
          "The degree to which the reported types were normalized."
          .= (\(_, normalization, _) -> normalization)
        <*> goalReport .= (\(_, _, report) -> report)

    goalReport :: JSONObjectCodec GoalReport
    goalReport =
      GoalReport
        <$> requiredFieldWith "shape" goalShapeCodec "Whether the goal is a type or a sort."
          .= goalReportShape
        <*> requiredField
          "boundary"
          "The faces of the goal's cubical boundary, empty when there is none."
          .= goalReportBoundary
        <*> requiredFieldWith
          "context"
          (listCodec contextEntryCodec)
          "The goal's context, with the outermost bindings first."
          .= goalReportContext
        <*> requiredField
          "constraints"
          "The unsolved constraints that mention the goal."
          .= goalReportConstraints

checkExpressionHelp :: Text
checkExpressionHelp = "The Agda expression to check against the goal."

goalErrorCodec :: JSONObjectCodec (GoalId, Error)
goalErrorCodec =
  (,)
    <$> requiredFieldWith "goal" goalIdCodec "The goal the expression was tried at."
      .= fst
    <*> errorCodec .= snd

scopeCodec :: JSONObjectCodec (Maybe GoalId)
scopeCodec =
  optionalFieldWith
    "goal"
    goalIdCodec
    "The goal in whose scope the expression was read. Absent at the top level."

scopeErrorCodec :: JSONObjectCodec (Maybe GoalId, Error)
scopeErrorCodec = (,) <$> scopeCodec .= fst <*> errorCodec .= snd

instance HasObjectCodec CheckRequest where
  objectCodec =
    CheckRequest
      <$> requiredFieldWith "load_id" loadIdCodec loadIdHelp
        .= checkRequestLoadId
      <*> requiredFieldWith "goal" goalIdCodec goalHelp .= checkRequestGoalId
      <*> optionalFieldWithOmittedDefaultWith
        "normalization"
        normalizationCodec
        defaultNormalization
        normalizationHelp
        .= checkRequestNormalization
      <*> requiredField "expression" checkExpressionHelp
        .= checkRequestExpression

instance HasCodec CheckResponse where
  codec =
    object "CheckResponse" $
      discriminatedUnionCodec "kind" encoder $
        HashMap.fromList
          [
            ( "refused"
            , ("CheckResponseRefused", mapToDecoder CheckResponseRefused refusalCodec)
            )
          ,
            ( "unknown_goal"
            ,
              ( "CheckResponseUnknownGoal"
              , mapToDecoder CheckResponseUnknownGoal unknownGoalCodec
              )
            )
          ,
            ( "blank_expression"
            , ("CheckResponseBlankExpression", pureCodec CheckResponseBlankExpression)
            )
          ,
            ( "error"
            , ("CheckResponseError", mapToDecoder (uncurry CheckResponseError) goalErrorCodec)
            )
          , ("ok", ("CheckResponseOk", mapToDecoder (uncurry CheckResponseOk) ok))
          ]
   where
    encoder (CheckResponseRefused refusal) = ("refused", mapToEncoder refusal refusalCodec)
    encoder (CheckResponseUnknownGoal unknownId) =
      ("unknown_goal", mapToEncoder unknownId unknownGoalCodec)
    encoder CheckResponseBlankExpression = ("blank_expression", pureCodec ())
    encoder (CheckResponseError goalId' failure) =
      ("error", mapToEncoder (goalId', failure) goalErrorCodec)
    encoder (CheckResponseOk goalId' elaborated) =
      ("ok", mapToEncoder (goalId', elaborated) ok)

    ok :: JSONObjectCodec (GoalId, Text)
    ok =
      (,)
        <$> requiredFieldWith "goal" goalIdCodec "The goal the expression checks at."
          .= fst
        <*> requiredField
          "elaboration"
          "The elaborated expression at the requested normalization."
          .= snd

inferExpressionHelp :: Text
inferExpressionHelp = "The Agda expression to infer the type of."

instance HasObjectCodec InferRequest where
  objectCodec =
    InferRequest
      <$> requiredFieldWith "load_id" loadIdCodec loadIdHelp
        .= inferRequestLoadId
      <*> optionalFieldWith "goal" goalIdCodec scopeHelp .= inferRequestGoalId
      <*> optionalFieldWithOmittedDefaultWith
        "normalization"
        normalizationCodec
        defaultNormalization
        normalizationHelp
        .= inferRequestNormalization
      <*> requiredField "expression" inferExpressionHelp
        .= inferRequestExpression

instance HasCodec InferResponse where
  codec =
    object "InferResponse" $
      discriminatedUnionCodec "kind" encoder $
        HashMap.fromList
          [
            ( "refused"
            , ("InferResponseRefused", mapToDecoder InferResponseRefused refusalCodec)
            )
          ,
            ( "unknown_goal"
            ,
              ( "InferResponseUnknownGoal"
              , mapToDecoder InferResponseUnknownGoal unknownGoalCodec
              )
            )
          ,
            ( "blank_expression"
            , ("InferResponseBlankExpression", pureCodec InferResponseBlankExpression)
            )
          ,
            ( "error"
            ,
              ( "InferResponseError"
              , mapToDecoder (uncurry InferResponseError) scopeErrorCodec
              )
            )
          , ("ok", ("InferResponseOk", mapToDecoder (uncurry InferResponseOk) ok))
          ]
   where
    encoder (InferResponseRefused refusal) = ("refused", mapToEncoder refusal refusalCodec)
    encoder (InferResponseUnknownGoal unknownId) =
      ("unknown_goal", mapToEncoder unknownId unknownGoalCodec)
    encoder InferResponseBlankExpression = ("blank_expression", pureCodec ())
    encoder (InferResponseError goalId' failure) =
      ("error", mapToEncoder (goalId', failure) scopeErrorCodec)
    encoder (InferResponseOk goalId' report) =
      ("ok", mapToEncoder (goalId', report) ok)

    ok :: JSONObjectCodec (Maybe GoalId, InferReport)
    ok = (,) <$> scopeCodec .= fst <*> inferReport .= snd

    inferReport :: JSONObjectCodec InferReport
    inferReport =
      InferReport
        <$> requiredField "expression" "The expression whose type was inferred."
          .= inferReportExpression
        <*> have .= inferReportHave
        <*> requiredField
          "goal_boundary"
          "The faces of the goal's cubical boundary, empty when there is none or at the top level."
          .= inferReportGoalBoundary

    have :: JSONObjectCodec Have
    have =
      Have
        <$> requiredField
          "type"
          "The inferred type, at the requested normalization."
          .= haveType
        <*> requiredField
          "boundary"
          "The faces of the expression's cubical boundary, empty when there is none."
          .= haveBoundary

computeExpressionHelp :: Text
computeExpressionHelp = "The Agda expression to compute."

instance HasObjectCodec ComputeRequest where
  objectCodec =
    ComputeRequest
      <$> requiredFieldWith "load_id" loadIdCodec loadIdHelp
        .= computeRequestLoadId
      <*> optionalFieldWith "goal" goalIdCodec scopeHelp
        .= computeRequestGoalId
      <*> optionalFieldWithOmittedDefaultWith
        "mode"
        computeModeCodec
        defaultComputeMode
        computeModeHelp
        .= computeRequestMode
      <*> requiredField "expression" computeExpressionHelp
        .= computeRequestExpression

instance HasCodec ComputeResponse where
  codec =
    object "ComputeResponse" $
      discriminatedUnionCodec "kind" encoder $
        HashMap.fromList
          [
            ( "refused"
            , ("ComputeResponseRefused", mapToDecoder ComputeResponseRefused refusalCodec)
            )
          ,
            ( "unknown_goal"
            ,
              ( "ComputeResponseUnknownGoal"
              , mapToDecoder ComputeResponseUnknownGoal unknownGoalCodec
              )
            )
          ,
            ( "blank_expression"
            , ("ComputeResponseBlankExpression", pureCodec ComputeResponseBlankExpression)
            )
          ,
            ( "error"
            ,
              ( "ComputeResponseError"
              , mapToDecoder (uncurry ComputeResponseError) scopeErrorCodec
              )
            )
          ,
            ( "ok"
            ,
              ( "ComputeResponseOk"
              , mapToDecoder
                  (\(goalId', mode, value) -> ComputeResponseOk goalId' mode value)
                  ok
              )
            )
          ]
   where
    encoder (ComputeResponseRefused refusal) = ("refused", mapToEncoder refusal refusalCodec)
    encoder (ComputeResponseUnknownGoal unknownId) =
      ("unknown_goal", mapToEncoder unknownId unknownGoalCodec)
    encoder ComputeResponseBlankExpression = ("blank_expression", pureCodec ())
    encoder (ComputeResponseError goalId' failure) =
      ("error", mapToEncoder (goalId', failure) scopeErrorCodec)
    encoder (ComputeResponseOk goalId' mode value) =
      ("ok", mapToEncoder (goalId', mode, value) ok)

    ok :: JSONObjectCodec (Maybe GoalId, ComputeMode, Text)
    ok =
      (,,)
        <$> scopeCodec .= (\(goalId', _, _) -> goalId')
        <*> requiredFieldWith
          "mode"
          computeModeCodec
          "The degree to which the expression was computed."
          .= (\(_, mode, _) -> mode)
        <*> requiredField "value" "The computed expression."
          .= (\(_, _, value) -> value)

instance HasObjectCodec CaseSplitRequest where
  objectCodec =
    CaseSplitRequest
      <$> requiredFieldWith "load_id" loadIdCodec loadIdHelp
        .= caseSplitRequestLoadId
      <*> requiredFieldWith "goal" goalIdCodec goalHelp
        .= caseSplitRequestGoalId
      <*> requiredFieldWith
        "variables"
        (listCodec $ bimapCodec parseVariable id textCodec)
        "The pattern variables to split on, by name. An empty list instead introduces the clause's remaining arguments."
        .= caseSplitRequestVariables

parseVariable :: Text -> Either String Text
parseVariable name
  | name == "." =
      Left
        "expected a pattern variable name, but got \".\", which Agda reads as \
        \the ellipsis of a with-clause rather than as a variable"
  | Text.words name == [name] = Right name
  | null (Text.words name) =
      Left $ "expected a pattern variable name, but got " <> show name
  | length (Text.words name) == 1 =
      Left $
        "expected a pattern variable name with no surrounding whitespace, but \
        \got "
          <> show name
  | otherwise =
      Left $
        "expected a single pattern variable name, but got "
          <> show name
          <> ", which is "
          <> show (length $ Text.words name)
          <> " names; send each as its own entry"

instance HasCodec CaseSplitResponse where
  codec =
    object "CaseSplitResponse" $
      discriminatedUnionCodec "kind" encoder $
        HashMap.fromList
          [
            ( "refused"
            , ("CaseSplitResponseRefused", mapToDecoder CaseSplitResponseRefused refusalCodec)
            )
          ,
            ( "rejected"
            , ("CaseSplitResponseRejected", mapToDecoder CaseSplitResponseRejected rejection)
            )
          ,
            ( "write_failed"
            ,
              ( "CaseSplitResponseWriteFailed"
              , mapToDecoder CaseSplitResponseWriteFailed message
              )
            )
          ,
            ( "applied"
            ,
              ( "CaseSplitResponseApplied"
              , mapToDecoder (uncurry CaseSplitResponseApplied) applied
              )
            )
          ]
   where
    encoder (CaseSplitResponseRefused refusal) = ("refused", mapToEncoder refusal refusalCodec)
    encoder (CaseSplitResponseRejected rejection') = ("rejected", mapToEncoder rejection' rejection)
    encoder (CaseSplitResponseWriteFailed message') = ("write_failed", mapToEncoder message' message)
    encoder (CaseSplitResponseApplied edit' reload) = ("applied", mapToEncoder (edit', reload) applied)

    rejection :: JSONObjectCodec CaseSplitRejection
    rejection =
      CaseSplitRejection
        <$> requiredFieldWith "goal" goalIdCodec "The goal that was not split."
          .= caseSplitRejectionGoalId
        <*> requiredFieldWith "reason" rejectionReason "The reason the split was rejected."
          .= caseSplitRejectionReason

    rejectionReason :: JSONCodec CaseSplitRejectionReason
    rejectionReason =
      object "CaseSplitRejectionReason" $
        discriminatedUnionCodec "kind" reasonEncoder $
          HashMap.fromList
            [
              ( "unknown_goal"
              ,
                ( "CaseSplitRejectionReasonUnknownGoal"
                , pureCodec CaseSplitRejectionReasonUnknownGoal
                )
              )
            ,
              ( "error"
              ,
                ( "CaseSplitRejectionReasonError"
                , mapToDecoder CaseSplitRejectionReasonError failure
                )
              )
            ]

    reasonEncoder CaseSplitRejectionReasonUnknownGoal = ("unknown_goal", pureCodec ())
    reasonEncoder (CaseSplitRejectionReasonError failure') =
      ("error", mapToEncoder failure' failure)

    failure :: JSONObjectCodec Error
    failure =
      requiredFieldWith
        "error"
        (object "Error" errorCodec)
        "The error preventing the split."

    message :: JSONObjectCodec Text
    message = requiredField "message" "The reason the file could not be written."

    applied :: JSONObjectCodec (CaseSplitEdit, TimedResponse LoadResponse)
    applied =
      (,)
        <$> requiredFieldWith "edit" edit "The edit written to the file."
          .= fst
        <*> requiredField "reload" "The result of loading the file after the edit."
          .= snd

    edit :: JSONCodec CaseSplitEdit
    edit =
      object "CaseSplitEdit" $
        CaseSplitEdit
          <$> requiredFieldWith "goal" goalIdCodec "The goal that was split."
            .= caseSplitEditGoalId
          <*> requiredFieldWith "span" spanCodec "The part of the file that was replaced."
            .= caseSplitEditSpan
          <*> requiredFieldWith
            "variant"
            ( stringConstCodec $
                (MakeCaseFunction, "function")
                  :| [(MakeCaseExtendedLambda, "extended_lambda")]
            )
            "Whether the clause belongs to a function definition or to a pattern-matching lambda."
            .= caseSplitEditVariant
          <*> requiredFieldWith
            "layout"
            ( stringConstCodec $
                (OnePerLine, "one_per_line") :| [(Inline, "inline")]
            )
            "Whether the clauses were written one per line or on one line separated by semicolons."
            .= caseSplitEditLayout
          <*> requiredField "clauses" "The clauses that replaced the split clause."
            .= caseSplitEditClauses
          <*> requiredField
            "collapses_where"
            "Whether a `where` block that followed the split clause now belongs to the last new clause alone."
            .= caseSplitEditCollapsesWhere

layoutClauses :: ClauseLayout -> [Text] -> Text
layoutClauses OnePerLine = Text.intercalate "\n"
layoutClauses Inline = Text.intercalate " ; "

-- Model

goalCodec :: JSONCodec (Goal, [ContextEntry])
goalCodec =
  named "Goal" . object "Goal" $
    (,)
      <$> goal .= fst
      <*> requiredFieldWith
        "context"
        (listCodec contextEntryCodec)
        "The goal's context, with the outermost bindings first."
        .= snd
 where
  goal :: JSONObjectCodec Goal
  goal =
    Goal
      <$> requiredFieldWith "id" goalIdCodec "The goal's ID." .= goalId
      <*> requiredFieldWith "span" spanCodec "The location of the goal in the file."
        .= goalSpan
      <*> requiredFieldWith "shape" goalShapeCodec "Whether the goal is a type or a sort."
        .= goalShape

goalIdCodec :: JSONCodec GoalId
goalIdCodec = dimapCodec GoalId (\(GoalId number) -> number) codec

goalShapeCodec :: JSONCodec GoalShape
goalShapeCodec =
  named "GoalShape" . object "GoalShape" $
    discriminatedUnionCodec "kind" encoder $
      HashMap.fromList
        [ ("type", ("GoalOfType", mapToDecoder GoalOfType ofType))
        , ("sort", ("GoalSort", pureCodec GoalSort))
        ]
 where
  encoder (GoalOfType type') = ("type", mapToEncoder type' ofType)
  encoder GoalSort = ("sort", pureCodec ())

  ofType :: JSONObjectCodec Text
  ofType = requiredField "type" "The required type of the goal."

hiddenMetavariableCodec :: JSONCodec HiddenMetavariable
hiddenMetavariableCodec =
  named "HiddenMetavariable" . object "HiddenMetavariable" $
    HiddenMetavariable
      <$> requiredField "name" "Agda's name for the metavariable."
        .= hiddenMetavariableName
      <*> optionalFieldWith
        "span"
        spanCodec
        "The location of the metavariable in the file."
        .= hiddenMetavariableSpan
      <*> requiredFieldWith
        "shape"
        goalShapeCodec
        "Whether the metavariable is a type or a sort."
        .= hiddenMetavariableShape

contextEntryCodec :: JSONCodec ContextEntry
contextEntryCodec =
  named "ContextEntry" . object "ContextEntry" $
    ContextEntry
      <$> requiredField "original_name" "The user's name for the binding."
        .= contextEntryOriginalName
      <*> requiredField
        "reified_name"
        "The user's original name for the binding, or a fresh variant of it when it is shadowed."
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
      <*> optionalField "let_value" "The value when this is a let binding."
        .= contextEntryLetValue
      <*> requiredField
        "is_instance"
        "Whether instance search considers the binding."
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
    <*> optionalFieldWith
      "location"
      locationCodec
      "The location of the error in the file."
      .= errorPathSpan
    <*> requiredFieldWith
      "warnings"
      (listCodec warningCodec)
      "The warnings raised together with the error."
      .= errorWarnings

warningCodec :: JSONCodec Warning
warningCodec =
  named "Warning" . object "Warning" $
    dimapCodec Warning (\(Warning warning) -> warning) locatedMessageCodec

nonFatalErrorCodec :: JSONCodec NonFatalError
nonFatalErrorCodec =
  named "NonFatalError" . object "NonFatalError" $
    dimapCodec
      NonFatalError
      (\(NonFatalError failure) -> failure)
      locatedMessageCodec

locatedMessageCodec :: JSONObjectCodec (Maybe (FilePath, Span), Text)
locatedMessageCodec =
  (,)
    <$> optionalFieldWith
      "location"
      locationCodec
      "The location in the file the message is referencing."
      .= fst
    <*> requiredField "message" "Agda's message." .= snd

locationCodec :: JSONCodec (FilePath, Span)
locationCodec =
  named "Location" . object "Location" $
    (,)
      <$> requiredField "path" "The path." .= fst
      <*> requiredFieldWith "span" spanCodec "The location in the file." .= snd

spanCodec :: JSONCodec Span
spanCodec =
  named "Span" . object "Span" $
    Span
      <$> requiredFieldWith "start" positionCodec "The first position, inclusive."
        .= spanStart
      <*> requiredFieldWith "end" positionCodec "The last position, exclusive."
        .= spanEnd

positionCodec :: JSONCodec Position
positionCodec =
  named "Position" . object "Position" $
    Position
      <$> requiredField "offset" "Zero-based offset in code points."
        .= positionOffset
      <*> requiredField "line" "One-based line." .= positionLine
      <*> requiredField "column" "One-based column." .= positionColumn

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
  "Unknown load ID. The server that issued it may have restarted, or a later \
  \load or give of the same file may have replaced it. Load the file again, \
  \then use the load ID and goal IDs from that load result."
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
          \result that issued the load ID."
      ]
    GiveRejectionReasonRepeatedGoal ->
      [ indent
          "This goal appears earlier in the same request. Each goal may \
          \appear at most one time."
      ]
    GiveRejectionReasonBlankExpression ->
      [indent "The expression is blank. Give an Agda expression to write."]
    GiveRejectionReasonError _ failure ->
      indent (errorMessage failure)
        : section "Warnings:" (map renderWarning $ errorWarnings failure)
renderGiveResponse (GiveResponseWriteFailed message) = renderWriteFailed message
renderGiveResponse (GiveResponseApplied edits reload) =
  blocks $
    section
      ( "Applied "
          <> Text.pack (show $ length edits)
          <> if length edits == 1 then " edit:" else " edits:"
      )
      (map renderEdit edits)
      <> [renderReload reload]
 where
  renderEdit :: GiveEdit -> Text
  renderEdit edit =
    indent $ renderGoalId (giveEditGoalId edit) <> " = " <> giveEditText edit

renderNormalization :: Normalization -> Text
renderNormalization AsIs = "asis"
renderNormalization Instantiated = "instantiated"
renderNormalization HeadNormal = "headnormal"
renderNormalization Simplified = "simplified"
renderNormalization Normalized = "normalized"

renderComputeMode :: ComputeMode -> Text
renderComputeMode DefaultCompute = "normal"
renderComputeMode HeadCompute = "head"
renderComputeMode IgnoreAbstract = "ignore_abstract"

renderGoalResponse :: GoalResponse -> Text
renderGoalResponse (GoalResponseRefused refusal) = renderSnapshotRefusal refusal
renderGoalResponse (GoalResponseUnknownGoal unknownId) = renderUnknownGoal unknownId
renderGoalResponse (GoalResponseError failure) =
  renderAgdaError "Goal query failed:" failure
renderGoalResponse (GoalResponseOk goalId' normalization report) =
  blocks $
    [ Text.intercalate "\n" $
        renderGoalId goalId'
          <> " ("
          <> renderNormalization normalization
          <> ")"
          -- We reverse context entries so they are listed innermost-first.
          : map (indent . renderContextEntry) (reverse $ goalReportContext report)
            <> [indent $ "⊢ " <> renderShape (goalReportShape report)]
    ]
      <> section "Boundary:" (map indent $ goalReportBoundary report)
      <> section "Constraints:" (map indent $ goalReportConstraints report)

renderCheckResponse :: CheckResponse -> Text
renderCheckResponse (CheckResponseRefused refusal) = renderSnapshotRefusal refusal
renderCheckResponse (CheckResponseUnknownGoal unknownId) = renderUnknownGoal unknownId
renderCheckResponse CheckResponseBlankExpression =
  "The expression is blank. Give an Agda expression to check."
renderCheckResponse (CheckResponseError goalId' failure) =
  renderAgdaError
    ("The expression does not check at " <> renderGoalId goalId' <> ":")
    failure
renderCheckResponse (CheckResponseOk goalId' elaborated) =
  blocks $
    ["The expression checks at " <> renderGoalId goalId' <> "."]
      <> section "Elaborates to:" [indent elaborated]

renderInferResponse :: InferResponse -> Text
renderInferResponse (InferResponseRefused refusal) = renderSnapshotRefusal refusal
renderInferResponse (InferResponseUnknownGoal unknownId) = renderUnknownGoal unknownId
renderInferResponse InferResponseBlankExpression =
  "The expression is blank. Give an Agda expression to infer the type of."
renderInferResponse (InferResponseError goalId' failure) =
  renderAgdaError
    ( "Could not infer the type of the expression at "
        <> renderScope goalId'
        <> ":"
    )
    failure
renderInferResponse (InferResponseOk goalId' report) =
  blocks $
    section
      ("Have at " <> renderScope goalId' <> ":")
      [ indent (inferReportExpression report)
          <> "\n"
          <> indent (indent $ ": " <> haveType (inferReportHave report))
      ]
      <> section
        ("Boundary expected by " <> renderScope goalId' <> ":")
        (map indent $ inferReportGoalBoundary report)
      <> section
        "Boundary of the expression:"
        (map indent . haveBoundary $ inferReportHave report)

renderComputeResponse :: ComputeResponse -> Text
renderComputeResponse (ComputeResponseRefused refusal) = renderSnapshotRefusal refusal
renderComputeResponse (ComputeResponseUnknownGoal unknownId) = renderUnknownGoal unknownId
renderComputeResponse ComputeResponseBlankExpression =
  "The expression is blank. Give an Agda expression to compute."
renderComputeResponse (ComputeResponseError goalId' failure) =
  renderAgdaError
    ("Could not compute the expression at " <> renderScope goalId' <> ":")
    failure
renderComputeResponse (ComputeResponseOk goalId' mode value) =
  form <> " at " <> renderScope goalId' <> ":\n" <> indent value
 where
  -- See @Info_NormalForm@ (EmacsTop.hs)
  form
    | mode == HeadCompute = "Head normal form"
    | otherwise = "Normal form"

renderWriteFailed :: Text -> Text
renderWriteFailed message =
  blocks
    [ "Could not write the file, so it was not modified. The load ID and its \
      \goal IDs are still valid."
    , indent message
    ]

renderReload :: TimedResponse LoadResponse -> Text
renderReload (TimedResponseTimedOut seconds) =
  "Loading the file again ran past the timeout of "
    <> renderSeconds seconds
    <> " and was canceled, so the file has not been checked since the edits \
       \were written. Load it again with a larger timeout."
renderReload (TimedResponseFinished response) = renderLoadResponse response

renderCaseSplitResponse :: CaseSplitResponse -> Text
renderCaseSplitResponse (CaseSplitResponseRefused refusal) =
  renderSnapshotRefusal refusal
renderCaseSplitResponse (CaseSplitResponseRejected rejection) =
  blocks $ header : reason
 where
  header =
    "Cannot split "
      <> renderGoalId (caseSplitRejectionGoalId rejection)
      <> ". No edits were written, and the load ID and its goal IDs are still \
         \valid."
  reason = case caseSplitRejectionReason rejection of
    CaseSplitRejectionReasonUnknownGoal ->
      [ indent
          "There is no such goal in the current load. Check the goal IDs in \
          \the most recent result."
      ]
    CaseSplitRejectionReasonError failure ->
      indent (errorMessage failure)
        : section "Warnings:" (map renderWarning $ errorWarnings failure)
renderCaseSplitResponse (CaseSplitResponseWriteFailed message) =
  renderWriteFailed message
renderCaseSplitResponse (CaseSplitResponseApplied edit reload) =
  blocks $
    section
      ( "Replaced the clause at "
          <> renderGoalId (caseSplitEditGoalId edit)
          <> " with "
          <> countClauses (length $ caseSplitEditClauses edit)
          <> ":"
      )
      [ indent $
          layoutClauses (caseSplitEditLayout edit) (caseSplitEditClauses edit)
      ]
      <> ( if caseSplitEditCollapsesWhere edit
             then
               [ "Warning: the `where` block that followed the clause you \
                 \split now belongs to the last of the new clauses alone, so \
                 \the earlier clauses cannot see its bindings. If they use \
                 \those bindings, the reload below reports the errors. Lift \
                 \the bindings to the enclosing module or give each clause \
                 \its own `where` block."
               ]
             else mempty
         )
      <> [renderReload reload]
 where
  countClauses :: Int -> Text
  countClauses 1 = "1 clause"
  countClauses n = Text.pack (show n) <> " clauses"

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

renderScope :: Maybe GoalId -> Text
renderScope = maybe "the top level" renderGoalId

parseGoalId :: Text -> Either String GoalId
parseGoalId text =
  case Text.Read.decimal $ fromMaybe text (Text.stripPrefix "?" text) of
    Right (n, "") -> Right $ GoalId n
    _ -> Left $ "expected a goal ID such as \"?0\" or \"0\", but got " <> show text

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

renderTimedResponse :: (response -> Text) -> TimedResponse response -> Text
renderTimedResponse _ (TimedResponseTimedOut seconds) = renderTimedOut seconds
renderTimedResponse render (TimedResponseFinished response) = render response

renderEditingTimedResponse ::
  (response -> Text) -> TimedResponse response -> Text
renderEditingTimedResponse _ (TimedResponseTimedOut seconds) =
  renderTimedOut seconds
    <> " No edits were written, and the load ID and its goal IDs are still \
       \valid."
renderEditingTimedResponse render (TimedResponseFinished response) =
  render response

renderTimedOut :: Natural -> Text
renderTimedOut seconds =
  "The call ran longer than its timeout of "
    <> renderSeconds seconds
    <> " and was canceled. Time spent waiting for other calls is not counted. \
       \Retry with a larger timeout if the work needs longer."

renderSeconds :: Natural -> Text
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

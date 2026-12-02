{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Tools (
  ToolState (..),
  Snapshot (..),
  ToolM,
  newToolState,
  timed,
  load,
  give,
  goal,
  check,
  infer,
  compute,
  caseSplit,
  agdaVersion,
) where

import Control.Exception (Exception, throwIO)
import Control.Monad (when)
import Control.Monad.Except (ExceptT, liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (
  StateT (..),
  evalStateT,
  gets,
  lift,
  modify',
 )
import Data.Bifunctor (bimap, first)
import Data.Char (isSpace)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTime)
import Numeric.Natural (Natural)
import System.Random.Stateful (globalStdGen, uniformRM)
import System.Timeout (timeout)

import AgdaMCP.Interaction (
  InteractionM,
  InteractionState,
  agdaVersion,
  newInteractionState,
 )
import AgdaMCP.Interaction.Commands.Compute qualified as Interaction.Compute
import AgdaMCP.Interaction.Commands.ComputeToplevel qualified as Interaction.ComputeToplevel
import AgdaMCP.Interaction.Commands.Context qualified as Context
import AgdaMCP.Interaction.Commands.Give qualified as Interaction.Give
import AgdaMCP.Interaction.Commands.Goal qualified as Interaction.Goal
import AgdaMCP.Interaction.Commands.GoalCheck qualified as Interaction.GoalCheck
import AgdaMCP.Interaction.Commands.GoalInfer qualified as Interaction.GoalInfer
import AgdaMCP.Interaction.Commands.InferToplevel qualified as Interaction.InferToplevel
import AgdaMCP.Interaction.Commands.Load qualified as Interaction.Load
import AgdaMCP.Interaction.Commands.MakeCase (
  MakeCaseError (..),
  MakeCaseReport (..),
  Split (..),
 )
import AgdaMCP.Interaction.Commands.MakeCase qualified as Interaction.MakeCase
import AgdaMCP.Interaction.Commands.Refine qualified as Interaction.Refine
import AgdaMCP.Model (
  ContextEntry,
  GiveAction (..),
  GiveError (..),
  Goal (..),
  GoalError (..),
  GoalId,
  GoalReport (..),
  Have (..),
  MetasReport (..),
  NoLoadedFile (..),
  Normalization (..),
  Position (..),
  Span (..),
 )
import AgdaMCP.Protocol.Tools (
  CaseSplitEdit (..),
  CaseSplitRejection (..),
  CaseSplitRejectionReason (..),
  CaseSplitRequest (..),
  CaseSplitResponse (..),
  CheckRequest (..),
  CheckResponse (..),
  ClauseLayout (..),
  ComputeRequest (..),
  ComputeResponse (..),
  GiveEdit (..),
  GiveEditKind (..),
  GiveItem (..),
  GiveItemAction (..),
  GiveRejection (..),
  GiveRejectionReason (..),
  GiveRequest (..),
  GiveResponse (..),
  GoalRequest (..),
  GoalResponse (..),
  InferReport (..),
  InferRequest (..),
  InferResponse (..),
  LoadId (..),
  LoadReport (..),
  LoadRequest (..),
  LoadResponse (..),
  SnapshotRefusal (..),
  TimedRequest (..),
  TimedResponse (..),
  layoutClauses,
 )
import AgdaMCP.Tools.Snapshots (Snapshot (..), Snapshots)
import AgdaMCP.Tools.Snapshots qualified as Snapshots
import AgdaMCP.Tools.Source (
  SourceRefusal (..),
  SourceUnwritable (..),
  checkClauseSpan,
  checkHole,
  commitEdits,
  readChecked,
 )

data ToolState = ToolState
  { toolInteractionState :: !InteractionState
  , toolSnapshots :: !Snapshots
  , toolNonce :: !Natural
  , toolLoadsIssued :: !Natural
  }

type ToolM = StateT ToolState IO

newToolState :: [Text] -> IO (Either Text ToolState)
newToolState arguments = do
  -- Having a nonce prevents load IDs from other daemons from accidentally
  -- referencing snapshots from this daemon.
  nonce <- uniformRM (0, 0xffffff) globalStdGen
  fmap (\state -> ToolState state Snapshots.empty nonce 0)
    <$> newInteractionState arguments

timed ::
  (request -> ToolM response) ->
  TimedRequest request ->
  ToolM (TimedResponse response)
timed tool (TimedRequest seconds request) =
  maybe (TimedResponseTimedOut seconds) TimedResponseFinished
    <$> withTimeout (fromIntegral seconds) (tool request)

load :: LoadRequest -> ToolM LoadResponse
load (LoadRequest path arguments) = do
  response <-
    liftInteraction $
      Interaction.Load.load
        Interaction.Load.Request
          { Interaction.Load.requestPath = path
          , Interaction.Load.requestArguments = arguments
          }
  case response of
    Interaction.Load.ResponseOk file metasReport -> do
      goals <- traverse withContext $ metasReportGoals metasReport
      loadId <- issueLoadId file
      pure $
        LoadResponseOk
          LoadReport
            { loadReportId = loadId
            , loadReportPath = Interaction.Load.loadedFilePath file
            , loadReportGoals = goals
            , loadReportHiddenMetavariables = metasReportHiddenMetavariables metasReport
            , loadReportWarnings = metasReportWarnings metasReport
            , loadReportNonFatalErrors = metasReportNonFatalErrors metasReport
            }
    Interaction.Load.ResponseError failure -> pure $ LoadResponseError failure
    Interaction.Load.ResponseStale -> pure LoadResponseStale
 where
  -- Agda's load command does not report contexts, so we call the context
  -- wrapper for each reported goal.
  withContext :: Goal -> ToolM (Goal, [ContextEntry])
  withContext goal' = do
    entries <-
      liftInteractionWithLoadedFile $
        Context.context
          Context.Request
            { Context.requestNormalization = AsIs
            , Context.requestGoalId = goalId goal'
            }
    case entries of
      Left failure ->
        liftIO . throwIO $ LoadContextUnavailable (goalId goal') failure
      Right entries' -> pure (goal', entries')

  issueLoadId :: Interaction.Load.LoadedFile -> ToolM LoadId
  issueLoadId file = do
    issued <- gets $ (1 +) . toolLoadsIssued
    nonce <- gets toolNonce
    let loadId = LoadId nonce issued
    modify' $ \state ->
      state
        { toolSnapshots =
            Snapshots.insert
              loadId
              Snapshot
                { snapshotInteractionState = toolInteractionState state
                , snapshotPath = Interaction.Load.loadedFilePath file
                , snapshotSourceHash = Interaction.Load.loadedFileSourceHash file
                , snapshotArguments = arguments
                }
              $ toolSnapshots state
        , toolLoadsIssued = issued
        }
    pure loadId

give :: TimedRequest GiveRequest -> ToolM (TimedResponse GiveResponse)
give (TimedRequest seconds (GiveRequest loadId items)) = do
  start <- liftIO getMonotonicTime
  giveResult <- withTimeout (fromIntegral seconds) $ do
    snapshotResult <- checkedSnapshot loadId
    case snapshotResult of
      Left refusal -> pure $ Left $ GiveResponseRefused refusal
      Right (snapshot, original) -> do
        -- The items run on a copy of the snapshot's state, which is discarded,
        -- so a rejected batch leaves the snapshot as it was.
        outcome <-
          liftIO $
            evalStateT
              ( runExceptT $
                  (liftEither $ traverse_ validateItem indexedItems)
                    *> traverse runItem indexedItems
              )
              (snapshotInteractionState snapshot)
        pure $ bimap GiveResponseRejected (snapshot,original,) outcome
  case giveResult of
    Nothing -> pure $ TimedResponseTimedOut seconds
    Just (Left response) -> pure $ TimedResponseFinished response
    Just (Right (snapshot, original, edits)) -> do
      -- The hash matched, so the text on disk is the text Agda checked, and
      -- the span of a goal from the load is a hole in it.
      --
      -- It is possible to get a @SpliceViolation@ from @checkHole@ through
      -- @spliceEdits@ if an agent guesses the goal ID that will be produced
      -- by an earlier refine in the batch and then gives into it later in
      -- the batch. The range for the guessed hole will not match a hole in
      -- the original text, causing @spliceEdits@ to throw. We check for
      -- this case in @validateItem@ below.
      liftIO $
        either throwIO pure $
          traverse_ (checkHole original . giveEditSpan) edits
      TimedResponseFinished
        . either GiveResponseWriteFailed (GiveResponseApplied edits)
        <$> writeAndReload
          start
          seconds
          snapshot
          original
          (map (\edit -> (giveEditSpan edit, giveEditText edit)) edits)
 where
  indexedItems :: [(Int, GiveItem)]
  indexedItems = zip [0 ..] $ toList items

  -- Agda's give does nothing with a blank expression, and it accepts a second
  -- give into a goal that an earlier item solved, so we make sure to reject
  -- both before any item runs.
  validateItem :: (Int, GiveItem) -> Either GiveRejection ()
  validateItem (index, GiveItem goalId' _ expression) = do
    when (Text.null $ Text.strip expression) $
      Left $
        rejectionAt index goalId' GiveRejectionReasonBlankExpression
    when (goalId' `elem` map giveItemGoalId (take index $ toList items)) $
      Left $
        rejectionAt index goalId' GiveRejectionReasonRepeatedGoal

  runItem :: (Int, GiveItem) -> ExceptT GiveRejection InteractionM GiveEdit
  runItem (index, GiveItem goalId' action expression) = do
    response <- lift $ case action of
      GiveItemActionGive ->
        Interaction.Give.give
          Interaction.Give.Request
            { Interaction.Give.requestForce = False
            , Interaction.Give.requestGoalId = goalId'
            , Interaction.Give.requestExpression = expression
            }
      GiveItemActionRefine ->
        Interaction.Refine.refine
          Interaction.Refine.Request
            { Interaction.Refine.requestGoalId = goalId'
            , Interaction.Refine.requestExpression = expression
            }
    case response of
      Left NoLoadedFile -> liftIO $ throwIO LoadedFileMissing
      Right (Left (GiveUnknownId unknownId)) ->
        throwError $ rejectionAt index unknownId GiveRejectionReasonUnknownGoal
      Right (Left (GiveFailed hole failure)) ->
        throwError $
          rejectionAt index goalId' $
            GiveRejectionReasonError hole failure
      Right (Right (hole, giveAction)) ->
        pure $ toEdit goalId' expression hole giveAction

  rejectionAt :: Int -> GoalId -> GiveRejectionReason -> GiveRejection
  rejectionAt index rejectedGoalId reason =
    GiveRejection
      { giveRejectionGoalId = rejectedGoalId
      , giveRejectionItemIndex = index
      , giveRejectionItemCount = length items
      , giveRejectionReason = reason
      }

  toEdit :: GoalId -> Text -> Span -> GiveAction -> GiveEdit
  toEdit goalId' expression hole (GiveVerbatim False) =
    GiveEdit goalId' hole expression GiveEditKindVerbatim
  toEdit goalId' expression hole (GiveVerbatim True) =
    GiveEdit goalId' hole ("(" <> expression <> ")") GiveEditKindParentheses
  toEdit goalId' _ hole (GiveComputed computed) =
    GiveEdit goalId' hole computed GiveEditKindComputed

goal :: GoalRequest -> ToolM GoalResponse
goal (GoalRequest loadId goalId' normalization) = do
  snapshotResult <- checkedSnapshot loadId
  case snapshotResult of
    Left refusal -> pure $ GoalResponseRefused refusal
    Right (snapshot, _) -> do
      response <-
        runFromSnapshot snapshot $
          Interaction.Goal.goal
            Interaction.Goal.Request
              { Interaction.Goal.requestNormalization = normalization
              , Interaction.Goal.requestGoalId = goalId'
              }
      pure $ case response of
        Left (GoalUnknownId unknownId) -> GoalResponseUnknownGoal unknownId
        Left (GoalFailed failure) -> GoalResponseError failure
        Right report -> GoalResponseOk goalId' normalization report

check :: CheckRequest -> ToolM CheckResponse
check (CheckRequest loadId goalId' normalization expression) = do
  snapshotResult <- checkedSnapshot loadId
  case snapshotResult of
    Left refusal -> pure $ CheckResponseRefused refusal
    Right (snapshot, _)
      | Text.null $ Text.strip expression -> pure CheckResponseBlankExpression
      | otherwise -> do
          response <-
            runFromSnapshot snapshot $
              Interaction.GoalCheck.goalCheck
                Interaction.GoalCheck.Request
                  { Interaction.GoalCheck.requestNormalization = normalization
                  , Interaction.GoalCheck.requestGoalId = goalId'
                  , Interaction.GoalCheck.requestExpression = expression
                  }
          pure $ case response of
            Left (GoalUnknownId unknownId) -> CheckResponseUnknownGoal unknownId
            Left (GoalFailed failure) -> CheckResponseError goalId' failure
            Right (_, elaborated) -> CheckResponseOk goalId' elaborated

infer :: InferRequest -> ToolM InferResponse
infer (InferRequest loadId goalId' normalization expression) = do
  snapshotResult <- checkedSnapshot loadId
  case snapshotResult of
    Left refusal -> pure $ InferResponseRefused refusal
    Right (snapshot, _)
      | Text.null $ Text.strip expression -> pure InferResponseBlankExpression
      | otherwise -> runFromSnapshot snapshot $ case goalId' of
          Nothing ->
            fmap
              ( either
                  (InferResponseError Nothing)
                  (\type' -> InferResponseOk Nothing $ InferReport expression (Have type' []) [])
              )
              <$> Interaction.InferToplevel.inferToplevel
                Interaction.InferToplevel.Request
                  { Interaction.InferToplevel.requestNormalization = normalization
                  , Interaction.InferToplevel.requestExpression = expression
                  }
          Just goalId'' ->
            fmap atGoal
              <$> Interaction.GoalInfer.goalInfer
                Interaction.GoalInfer.Request
                  { Interaction.GoalInfer.requestNormalization = normalization
                  , Interaction.GoalInfer.requestGoalId = goalId''
                  , Interaction.GoalInfer.requestExpression = expression
                  }
 where
  atGoal :: Interaction.GoalInfer.Response -> InferResponse
  atGoal (Left (GoalUnknownId unknownId)) = InferResponseUnknownGoal unknownId
  atGoal (Left (GoalFailed failure)) = InferResponseError goalId' failure
  atGoal (Right (report, have)) =
    InferResponseOk goalId' $
      InferReport
        { inferReportExpression = expression
        , inferReportHave = have
        , inferReportGoalBoundary = goalReportBoundary report
        }

compute :: ComputeRequest -> ToolM ComputeResponse
compute (ComputeRequest loadId goalId' mode expression) = do
  snapshotResult <- checkedSnapshot loadId
  case snapshotResult of
    Left refusal -> pure $ ComputeResponseRefused refusal
    Right (snapshot, _)
      | Text.null $ Text.strip expression -> pure ComputeResponseBlankExpression
      | otherwise -> runFromSnapshot snapshot $ case goalId' of
          Nothing ->
            fmap (either (ComputeResponseError Nothing) (ComputeResponseOk Nothing mode))
              <$> Interaction.ComputeToplevel.computeToplevel
                Interaction.ComputeToplevel.Request
                  { Interaction.ComputeToplevel.requestMode = mode
                  , Interaction.ComputeToplevel.requestExpression = expression
                  }
          Just goalId'' ->
            fmap atGoal
              <$> Interaction.Compute.compute
                Interaction.Compute.Request
                  { Interaction.Compute.requestMode = mode
                  , Interaction.Compute.requestGoalId = goalId''
                  , Interaction.Compute.requestExpression = expression
                  }
 where
  atGoal :: Interaction.Compute.Response -> ComputeResponse
  atGoal (Left (GoalUnknownId unknownId)) = ComputeResponseUnknownGoal unknownId
  atGoal (Left (GoalFailed failure)) = ComputeResponseError goalId' failure
  atGoal (Right value) = ComputeResponseOk goalId' mode value

caseSplit ::
  TimedRequest CaseSplitRequest -> ToolM (TimedResponse CaseSplitResponse)
caseSplit (TimedRequest seconds (CaseSplitRequest loadId goalId' variables)) = do
  start <- liftIO getMonotonicTime
  checked <- withTimeout (fromIntegral seconds) $ do
    snapshotResult <- checkedSnapshot loadId
    case snapshotResult of
      Left refusal -> pure $ Left $ CaseSplitResponseRefused refusal
      Right (snapshot, original) -> do
        response <-
          runFromSnapshot snapshot $
            Interaction.MakeCase.makeCase
              Interaction.MakeCase.Request
                { Interaction.MakeCase.requestGoalId = goalId'
                , Interaction.MakeCase.requestSplit =
                    maybe IntroduceArgumentsOrSplitResult SplitVariables $
                      nonEmpty variables
                }
        pure $ case response of
          Left MakeCaseUnknownId {} ->
            Left $ rejected CaseSplitRejectionReasonUnknownGoal
          Left (MakeCaseFailed failure) ->
            Left $ rejected $ CaseSplitRejectionReasonError failure
          Right report -> Right (snapshot, original, report)
  case checked of
    Nothing -> pure $ TimedResponseTimedOut seconds
    Just (Left response) -> pure $ TimedResponseFinished response
    Just (Right (snapshot, original, report)) -> do
      let span' = makeCaseReportSpan report
          layout = clauseLayout original span'
          clauses = makeCaseReportClauses report
          edit =
            CaseSplitEdit
              { caseSplitEditGoalId = goalId'
              , caseSplitEditSpan = span'
              , caseSplitEditVariant = makeCaseReportVariant report
              , caseSplitEditLayout = layout
              , caseSplitEditClauses = clauses
              , caseSplitEditCollapsesWhere = makeCaseReportCollapsesWhere report
              }
      liftIO $ either throwIO pure $ checkClauseSpan original span'
      TimedResponseFinished
        . either CaseSplitResponseWriteFailed (CaseSplitResponseApplied edit)
        <$> writeAndReload
          start
          seconds
          snapshot
          original
          [(span', layoutClauses layout clauses)]
 where
  rejected :: CaseSplitRejectionReason -> CaseSplitResponse
  rejected = CaseSplitResponseRejected . CaseSplitRejection goalId'

  -- Emacs decides the layout by scanning backwards from the hole for a @;@ or
  -- an opening brace (@agda2-make-case-action-extendlam@, agda2-mode.el). We
  -- have the span, so the same question is whether it starts at its line's
  -- first non-whitespace column. That covers ordinary function clauses,
  -- @λ where@ and @λ { }@ alike, so the report's variant does not decide the
  -- layout.
  clauseLayout :: Text -> Span -> ClauseLayout
  clauseLayout source span'
    | Text.all isSpace linePrefix = OnePerLine
    | otherwise = Inline
   where
    linePrefix =
      Text.takeWhileEnd (/= '\n') $
        Text.take (positionOffset $ spanStart span') source

writeAndReload ::
  Double ->
  Natural ->
  Snapshot ->
  Text ->
  [(Span, Text)] ->
  ToolM (Either Text (TimedResponse LoadResponse))
writeAndReload start seconds snapshot original edits = do
  written <- liftIO $ commitEdits (snapshotPath snapshot) original edits
  case written of
    Left unwritable -> pure . Left $ sourceUnwritableMessage unwritable
    Right () -> do
      elapsed <- liftIO $ subtract start <$> getMonotonicTime
      reload <-
        withTimeout (fromIntegral seconds - elapsed) $
          load (LoadRequest (snapshotPath snapshot) (snapshotArguments snapshot))
      pure . Right $
        maybe (TimedResponseTimedOut seconds) TimedResponseFinished reload

checkedSnapshot :: LoadId -> ToolM (Either SnapshotRefusal (Snapshot, Text))
checkedSnapshot loadId = do
  found <- gets $ Snapshots.lookup loadId . toolSnapshots
  case found of
    Nothing -> pure $ Left SnapshotRefusalUnknownLoadId
    Just snapshot -> do
      source <-
        liftIO $
          readChecked (snapshotPath snapshot) (snapshotSourceHash snapshot)
      pure $ case source of
        Left (RefusalUnreadable message) ->
          Left $ SnapshotRefusalSourceUnreadable message
        Left RefusalChanged -> Left SnapshotRefusalSourceChanged
        Right text -> Right (snapshot, text)

runFromSnapshot :: Snapshot -> InteractionM (Either NoLoadedFile a) -> ToolM a
runFromSnapshot snapshot action =
  liftIO $
    evalStateT action (snapshotInteractionState snapshot)
      >>= either (\NoLoadedFile -> throwIO LoadedFileMissing) pure

withTimeout :: Double -> ToolM a -> ToolM (Maybe a)
withTimeout seconds action = StateT $ \state ->
  maybe (Nothing, state) (first Just)
    <$> timeout microseconds (runStateT action state)
 where
  -- A negative argument would make @timeout@ wait forever.
  microseconds :: Int
  microseconds = round . max 0 $ seconds * 1000000

liftInteraction :: InteractionM a -> ToolM a
liftInteraction action = do
  (result, interactionState) <-
    liftIO . runStateT action =<< gets toolInteractionState
  modify' $ \state -> state {toolInteractionState = interactionState}
  pure result

liftInteractionWithLoadedFile :: InteractionM (Either NoLoadedFile a) -> ToolM a
liftInteractionWithLoadedFile action =
  liftInteraction action
    >>= either (\NoLoadedFile -> liftIO $ throwIO LoadedFileMissing) pure

-- Bug: a successful load left the interaction layer with no loaded file.
data LoadedFileMissing = LoadedFileMissing
  deriving (Show)

instance Exception LoadedFileMissing

-- Bug: a goal reported by the load that just completed failed to resolve its
-- context. The goal IDs come from the same interaction-point table the context
-- query reads, so this means our mental model of Agda is wrong.
data LoadContextUnavailable = LoadContextUnavailable GoalId GoalError
  deriving (Show)

instance Exception LoadContextUnavailable

{-# LANGUAGE OverloadedStrings #-}

-- | What each tool does, apart from any executable that offers it.
module AgdaMCP.Tools (
  counterGet,
  counterIncrement,
  ToolState (..),
  Snapshot (..),
  ToolM,
  newToolState,
  load,
) where

import Control.Exception (Exception, throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State (StateT (..), gets, modify)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import System.Random (randomRIO)
import Text.Printf (printf)

import AgdaMCP.Interaction (
  InteractionM,
  InteractionState,
  newInteractionState,
 )
import AgdaMCP.Interaction.Commands.Context qualified as Context
import AgdaMCP.Interaction.Commands.Load qualified as Interaction.Load
import AgdaMCP.Interaction.Source (SourceHash)
import AgdaMCP.Model (
  ContextEntry,
  Goal (..),
  GoalError,
  GoalId,
  MetasReport (..),
  NoLoadedFile (..),
  Normalization (..),
 )
import AgdaMCP.Protocol.Tools (
  CounterGetRequest (..),
  CounterGetResponse (..),
  CounterIncrementRequest (..),
  CounterIncrementResponse (..),
  LoadId (..),
  LoadReport (..),
  LoadRequest (..),
  LoadResponse (..),
 )

data ToolState = ToolState
  { toolInteractionState :: InteractionState
  , toolSnapshots :: Map LoadId Snapshot
  , toolNonce :: Text
  , toolLoadsIssued :: Natural
  }

data Snapshot = Snapshot
  { snapshotInteractionState :: InteractionState
  , snapshotPath :: FilePath
  , snapshotSourceHash :: SourceHash
  , snapshotArguments :: [Text]
  }

type ToolM = StateT ToolState IO

newToolState :: [Text] -> IO (Either Text ToolState)
newToolState arguments = do
  -- Having a nonce prevents load IDs from other daemons from accidentally
  -- referencing snapshots from this daemon.
  nonce <- randomRIO (0, 0xffffff :: Int)
  fmap (\state -> ToolState state Map.empty (Text.pack $ printf "%06x" nonce) 0)
    <$> newInteractionState arguments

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
  withContext goal = do
    entries <-
      liftInteractionWithLoadedFile $
        Context.context
          Context.Request
            { Context.requestNormalization = AsIs
            , Context.requestGoalId = goalId goal
            }
    case entries of
      Left failure ->
        liftIO . throwIO $ LoadContextUnavailable (goalId goal) failure
      Right entries' -> pure (goal, entries')

  issueLoadId :: Interaction.Load.LoadedFile -> ToolM LoadId
  issueLoadId file = do
    issued <- gets $ (1 +) . toolLoadsIssued
    nonce <- gets toolNonce
    let loadId = LoadId $ nonce <> "-" <> Text.pack (show issued)
    modify $ \state ->
      state
        { toolSnapshots =
            Map.insert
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

liftInteraction :: InteractionM a -> ToolM a
liftInteraction action = StateT $ \state -> do
  (result, interactionState) <- runStateT action $ toolInteractionState state
  pure (result, state {toolInteractionState = interactionState})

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

counterGet :: CounterGetRequest -> CounterGetResponse
counterGet CounterGetRequest = CounterGetResponse 0

counterIncrement :: CounterIncrementRequest -> CounterIncrementResponse
counterIncrement _ = CounterIncrementResponse 0

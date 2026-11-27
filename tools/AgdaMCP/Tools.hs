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

import Control.Monad.State (StateT)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Numeric.Natural (Natural)

import AgdaMCP.Interaction (InteractionState)
import AgdaMCP.Interaction.Source (SourceHash)
import AgdaMCP.Protocol.Tools (
  CounterGetRequest (..),
  CounterGetResponse (..),
  CounterIncrementRequest (..),
  CounterIncrementResponse (..),
  LoadId,
  LoadRequest,
  LoadResponse,
 )

data ToolState = ToolState
  { toolInteractionState :: InteractionState
  , toolSnapshots :: Map LoadId Snapshot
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
newToolState = error "not implemented"

load :: LoadRequest -> ToolM LoadResponse
load = error "not implemented"

counterGet :: IORef Int -> CounterGetRequest -> IO CounterGetResponse
counterGet counter CounterGetRequest = CounterGetResponse <$> readIORef counter

counterIncrement ::
  IORef Int -> CounterIncrementRequest -> IO CounterIncrementResponse
counterIncrement counter request =
  CounterIncrementResponse
    <$> atomicModifyIORef'
      counter
      (\current -> let new = current + incrementBy request in (new, new))

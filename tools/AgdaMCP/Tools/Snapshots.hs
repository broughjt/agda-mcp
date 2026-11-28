module AgdaMCP.Tools.Snapshots (
  Snapshot (..),
  Snapshots,
  empty,
  lookup,
  insert,
) where

import Prelude hiding (lookup)

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

import AgdaMCP.Interaction (InteractionState)
import AgdaMCP.Interaction.Source (SourceHash)
import AgdaMCP.Protocol.Tools (LoadId)

data Snapshot = Snapshot
  { snapshotInteractionState :: !InteractionState
  , snapshotPath :: !FilePath
  , snapshotSourceHash :: !SourceHash
  , snapshotArguments :: ![Text]
  }

data Snapshots = Snapshots
  { byLoadId :: !(Map LoadId Snapshot)
  , byPath :: !(Map FilePath LoadId)
  }

empty :: Snapshots
empty = Snapshots {byLoadId = Map.empty, byPath = Map.empty}

lookup :: LoadId -> Snapshots -> Maybe Snapshot
lookup loadId = Map.lookup loadId . byLoadId

insert :: LoadId -> Snapshot -> Snapshots -> Snapshots
insert loadId snapshot (Snapshots loadIds paths) =
  Snapshots
    { byLoadId =
        Map.insert loadId snapshot $
          maybe loadIds (flip Map.delete loadIds) $
            Map.lookup path paths
    , byPath = Map.insert path loadId paths
    }
 where
  path = snapshotPath snapshot

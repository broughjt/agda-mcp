module AgdaMCP.Interaction (
  InteractionState,
  InteractionM,
  newInteractionState,
  agdaVersion,
) where

import Agda.Version qualified as Agda
import Data.Text (Text)
import Data.Text qualified as Text

import AgdaMCP.Interaction.Internal (
  InteractionM,
  InteractionState,
  newInteractionState,
 )

agdaVersion :: Text
agdaVersion = Text.pack Agda.version

module AgdaMCP.Interaction.Commands.Refine (
  Request (..),
  Response,
  refine,
  refineInternal,
) where

import Agda.Interaction.Base (UseForce (..))
import Agda.Interaction.Command (CommandM)
import Agda.Interaction.InteractionTop (GiveRefine (..))
import Data.Bifunctor (bimap)
import Data.Text (Text)

import AgdaMCP.Interaction.Commands.Give (Response)
import AgdaMCP.Interaction.GiveFamily (giveGen', withResolvedHole)
import AgdaMCP.Interaction.Internal (
  InteractionM,
  runCommandMWithLoadedFile,
 )
import AgdaMCP.Model (GiveError (..), GoalId, NoLoadedFile)

{- | Refine always sets the force parameter to false, so we do not include it
here.
-}
data Request = Request
  { requestGoalId :: GoalId
  , requestExpression :: Text
  }

refine :: Request -> InteractionM (Either NoLoadedFile Response)
refine = runCommandMWithLoadedFile . refineInternal

refineInternal :: Request -> CommandM Response
refineInternal (Request goalId' expression) =
  withResolvedHole GiveUnknownId goalId' $ \goalId range holeSpan ->
    bimap (GiveFailed holeSpan) (holeSpan,)
      <$> giveGen' WithoutForce Refine goalId range expression

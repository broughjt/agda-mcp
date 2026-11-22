module AgdaMCP.Interaction.Commands.Goal (
  Request (..),
  Response,
  goal,
) where

import Agda.Interaction.Command (CommandM, liftLocalState)
import Control.Monad.State (lift)

import AgdaMCP.Interaction.Extract (
  classifyInteractionError,
  extractGoalReport,
  toInteractionId,
  toRewrite,
 )
import AgdaMCP.Interaction.Internal (
  InteractionM,
  catchTCErr,
  runCommandMWithLoadedFile,
 )
import AgdaMCP.Model (
  GoalError (..),
  GoalId,
  GoalReport (..),
  NoLoadedFile,
  Normalization,
 )

data Request = Request
  { requestNormalization :: Normalization
  , requestGoalId :: GoalId
  }
  deriving (Eq, Show)

type Response = Either GoalError GoalReport

goal :: Request -> InteractionM (Either NoLoadedFile Response)
goal = runCommandMWithLoadedFile . goalInternal

goalInternal :: Request -> CommandM Response
goalInternal (Request normalization goalId) =
  -- @interpret Cmd_goal_type_context@ (InteractionTop.hs) with
  -- @GoalOnly@. Like the context command we run the query under
  -- @liftLocalState@ since a display command should not modify @TCState@.
  ( Right
      <$> liftLocalState
        (extractGoalReport (toRewrite normalization) (toInteractionId goalId))
  )
    `catchTCErr` (fmap Left . lift . classifyInteractionError GoalUnknownId GoalFailed)

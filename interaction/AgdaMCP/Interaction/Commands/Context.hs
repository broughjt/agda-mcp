module AgdaMCP.Interaction.Commands.Context (
  Request (..),
  Response,
  context,
) where

import Agda.Interaction.Command (CommandM, liftLocalState)
import Control.Monad.State (lift)

import AgdaMCP.Interaction.Extract (
  classifyInteractionError,
  extractContext,
  toInteractionId,
  toRewrite,
 )
import AgdaMCP.Interaction.Internal (
  InteractionM,
  catchTCErr,
  runCommandMWithLoadedFile,
 )
import AgdaMCP.Model (
  ContextEntry (..),
  GoalError (..),
  GoalId,
  NoLoadedFile,
  Normalization,
 )

data Request = Request
  { requestNormalization :: Normalization
  , requestGoalId :: GoalId
  }
  deriving (Eq, Show)

type Response = Either GoalError [ContextEntry]

context :: Request -> InteractionM (Either NoLoadedFile Response)
context = runCommandMWithLoadedFile . contextInternal

contextInternal :: Request -> CommandM Response
contextInternal (Request normalization goalId) =
  -- The meat of @interpret Cmd_context@ (InteractionTop.hs) is
  -- @getResponseContext@. We run the query under @liftLocalState@, the idea
  -- being that display commands should not modify @TCState@ (apparently
  -- reification can allocate metavariables, etc.). The Emacs renderer runs
  -- under @localTCState@ for the same reason (EmacsTop.hs). A non-existent
  -- id is classified by @classifyInteractionError@; any other @TCErr@ becomes
  -- @GoalFailed@.
  ( Right
      <$> liftLocalState
        (extractContext (toRewrite normalization) (toInteractionId goalId))
  )
    `catchTCErr` (fmap Left . lift . classifyInteractionError GoalUnknownId GoalFailed)

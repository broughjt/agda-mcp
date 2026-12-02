module AgdaMCP.Interaction.Commands.Compute (
  Request (..),
  Response,
  compute,
) where

import Agda.Interaction.BasicOps (
  computeIgnoreAbstract,
  evalInCurrent,
  parseExprIn,
 )
import Agda.Interaction.Command (CommandM, liftLocalState)
import Agda.Syntax.Abstract.Pretty (prettyATop)
import Agda.Syntax.Common.Pretty (render)
import Agda.TypeChecking.Monad (
  allowNonTerminatingReductions,
  ignoreAbstractMode,
  withInteractionId,
 )
import Agda.TypeChecking.Monad.MetaVars (getInteractionRange)
import Control.Monad.State (lift)
import Data.Function (applyWhen)
import Data.Text (Text)
import Data.Text qualified as Text

import AgdaMCP.Interaction.Extract (
  classifyInteractionError,
  toComputeMode,
  toInteractionId,
 )
import AgdaMCP.Interaction.Internal (
  InteractionM,
  catchTCErr,
  runCommandMWithLoadedFile,
 )
import AgdaMCP.Model (
  ComputeMode,
  GoalError (..),
  GoalId,
  NoLoadedFile,
 )

data Request = Request
  { requestMode :: ComputeMode
  , requestGoalId :: GoalId
  , requestExpression :: Text
  }
  deriving (Eq, Show)

type Response = Either GoalError Text

compute :: Request -> InteractionM (Either NoLoadedFile Response)
compute = runCommandMWithLoadedFile . computeInternal

computeInternal :: Request -> CommandM Response
computeInternal (Request mode' goalId' expression) =
  -- See @interpret Cmd_compute@ (InteractionTop.hs)
  ( fmap (Right . Text.pack . render) . liftLocalState $ do
      -- Agda runs @syncInteractionRange@ here because frontends might have more
      -- up to date information about ranges, but we are working with goal IDs
      -- directly, so we run @getInteractionRange@ directly, which is one of the
      -- cases in @syncInteractionRange@.
      range <- getInteractionRange goalId
      -- Because we got rid of @UseShowInstance@ we can avoid the call to
      -- @computeWrapInput@ that Agda makes here, which is just a wrapper to
      -- handle the show case
      parsed <- parseExprIn goalId range $ Text.unpack expression
      withInteractionId goalId $
        -- For rendering, the @showComputed@ call in the @Goal_NormalForm@ case
        -- of @lispifyGoalSpecificDisplayInfo@ (EmacsTop.hs) is just a special
        -- case for @UseShowInstance@, which we got rid of, and @prettyATop@
        -- otherwise, so we can just use @prettyATop@ directly.
        applyWhen
          (computeIgnoreAbstract mode)
          (allowNonTerminatingReductions . ignoreAbstractMode)
          (evalInCurrent mode parsed)
          >>= prettyATop
  )
    `catchTCErr` (fmap Left . lift . classifyInteractionError GoalUnknownId GoalFailed)
 where
  mode = toComputeMode mode'
  goalId = toInteractionId goalId'

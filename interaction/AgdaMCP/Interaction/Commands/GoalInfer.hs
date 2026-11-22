module AgdaMCP.Interaction.Commands.GoalInfer (
  Request (..),
  Response,
  goalInfer,
) where

import Agda.Interaction.BasicOps (parseExprIn, typeAndFacesInMeta)
import Agda.Interaction.Command (CommandM, liftLocalState)
import Agda.Syntax.Abstract.Pretty (prettyATop)
import Agda.Syntax.Common.Pretty (pretty, render)
import Agda.TypeChecking.Monad (withInteractionId)
import Agda.TypeChecking.Monad.MetaVars (getInteractionRange)
import Control.Monad.State (lift)
import Data.Text (Text)
import Data.Text qualified as Text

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
  GoalReport,
  Have (..),
  NoLoadedFile,
  Normalization,
 )

data Request = Request
  { requestNormalization :: Normalization
  , requestGoalId :: GoalId
  , requestExpression :: Text
  }
  deriving (Eq, Show)

{- | Success pairs the goal report with the inferred "Have" of the user's
expression.
-}
type Response = Either GoalError (GoalReport, Have)

goalInfer :: Request -> InteractionM (Either NoLoadedFile Response)
goalInfer = runCommandMWithLoadedFile . goalInferInternal

goalInferInternal :: Request -> CommandM Response
goalInferInternal (Request normalization' goalId' expression) =
  ( do
      -- @interpret Cmd_goal_type_context_infer@ (InteractionTop.hs),
      -- with the blank-expression fallback to @Cmd_goal_type_context@
      -- purposefully left out. The idea is that this wrapper always infers, and
      -- we can leave policy decisions about what to do with an empty
      -- expressions to the layer above.
      (inferredType, faces) <-
        liftLocalState $ withInteractionId goalId $ do
          range <- getInteractionRange goalId
          parsed <- parseExprIn goalId range $ Text.unpack expression
          typeAndFacesInMeta goalId normalization parsed
      -- Rendered at display scope (no @withInteractionId@), matching EmacsTop's
      -- @auxDoc@: @prettyATop@ the type, plain @pretty@ each face.
      have <-
        liftLocalState $ do
          typeDoc <- prettyATop inferredType
          pure $
            Have
              (Text.pack $ render typeDoc)
              (map (Text.pack . render . pretty) faces)
      report <- liftLocalState $ extractGoalReport normalization goalId
      pure $ Right (report, have)
  )
    `catchTCErr` (fmap Left . lift . classifyInteractionError GoalUnknownId GoalFailed)
 where
  normalization = toRewrite normalization'
  goalId = toInteractionId goalId'

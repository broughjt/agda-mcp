module AgdaMCP.Interaction.Commands.GoalCheck (
  Request (..),
  Response,
  goalCheck,
) where

import Agda.Interaction.Base (OutputConstraint_boot (..), Rewrite (..))
import Agda.Interaction.BasicOps (normalForm, parseExprIn, typeOfMeta)
import Agda.Interaction.Command (CommandM, liftLocalState)
import Agda.Syntax.Abstract (Expr)
import Agda.Syntax.Abstract.Pretty (prettyATop)
import Agda.Syntax.Common (InteractionId)
import Agda.Syntax.Common.Pretty (render)
import Agda.Syntax.Translation.InternalToAbstract (reify)
import Agda.TypeChecking.Monad (withInteractionId)
import Agda.TypeChecking.Monad.MetaVars (getInteractionRange)
import Agda.TypeChecking.Rules.Term (checkExpr, isType_)
import Control.Exception (Exception, throwIO)
import Control.Monad.IO.Class (liftIO)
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
  NoLoadedFile,
  Normalization,
 )

data Request = Request
  { requestNormalization :: Normalization
  , requestGoalId :: GoalId
  , requestExpression :: Text
  }
  deriving (Eq, Show)

-- | Success pairs the goal report with the elaborated ("Elaborates to:") term.
type Response = Either GoalError (GoalReport, Text)

goalCheck :: Request -> InteractionM (Either NoLoadedFile Response)
goalCheck = runCommandMWithLoadedFile . goalCheckInternal

goalCheckInternal :: Request -> CommandM Response
goalCheckInternal (Request normalization' goalId' expression) =
  ( do
      -- @interpret Cmd_goal_type_context_check@ (InteractionTop.hs).
      -- Parses the expression, checks it against the goal type (queried @AsIs@,
      -- deliberately), and normalizes/reifies the elaborated term.
      elaborated <-
        liftLocalState $ withInteractionId goalId $ do
          range <- getInteractionRange goalId
          expression' <- parseExprIn goalId range $ Text.unpack expression
          goalType <- typeOfMeta AsIs goalId
          term <- case goalType of
            OfType _ ty -> checkExpr expression' =<< isType_ ty
            -- Agda asserts @__IMPOSSIBLE__@s here. A term cannot be
            -- checked against a sort-shaped goal. Otherwise our mental model of
            -- Agda is wrong, so we die loudly, signaling a bug.
            _ -> liftIO $ throwIO $ CannotCheckAgainstNonType goalId
          reify =<< normalForm normalization term
      -- Render matching EmacsTop's @auxDoc@.
      have <- liftLocalState $ Text.pack . render <$> prettyATop (elaborated :: Expr)
      report <- liftLocalState $ extractGoalReport normalization goalId
      pure $ Right (report, have)
  )
    `catchTCErr` (fmap Left . lift . classifyInteractionError GoalUnknownId GoalFailed)
 where
  normalization = toRewrite normalization'
  goalId = toInteractionId goalId'

newtype GoalCheckBug = CannotCheckAgainstNonType InteractionId
  deriving (Show)

instance Exception GoalCheckBug

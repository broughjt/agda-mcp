module AgdaMCP.Interaction.Commands.ComputeToplevel (
  Request (..),
  Response,
  computeToplevel,
) where

import Agda.Interaction.BasicOps (
  computeIgnoreAbstract,
  evalInCurrent,
 )
import Agda.Interaction.Command (CommandM)
import Agda.Interaction.InteractionTop (parseAndDoAtToplevel)
import Agda.Syntax.Abstract.Pretty (prettyATop)
import Agda.Syntax.Common.Pretty (render)
import Agda.TypeChecking.Monad (
  allowNonTerminatingReductions,
  ignoreAbstractMode,
 )
import Control.Monad ((<=<))
import Control.Monad.State (lift)
import Data.Function (applyWhen)
import Data.Text (Text)
import Data.Text qualified as Text

import AgdaMCP.Interaction.Extract (extractError, toComputeMode)
import AgdaMCP.Interaction.Internal (
  InteractionM,
  catchTCErr,
  runCommandMWithLoadedFile,
 )
import AgdaMCP.Model (ComputeMode, Error, NoLoadedFile)

data Request = Request
  { requestMode :: ComputeMode
  , requestExpression :: Text
  }
  deriving (Eq, Show)

type Response = Either Error Text

computeToplevel :: Request -> InteractionM (Either NoLoadedFile Response)
computeToplevel = runCommandMWithLoadedFile . computeToplevelInternal

computeToplevelInternal :: Request -> CommandM Response
computeToplevelInternal (Request mode' expression) =
  -- See @interpret Cmd_compute_toplevel@ (InteractionTop.hs)
  ( Right . Text.pack . render . snd
      <$> parseAndDoAtToplevel
        -- See comment in Compute.hs about rendering here
        ( applyWhen
            (computeIgnoreAbstract mode)
            (allowNonTerminatingReductions . ignoreAbstractMode)
            . (prettyATop <=< evalInCurrent mode)
        )
        (Text.unpack expression)
  )
    `catchTCErr` (fmap Left . lift . extractError)
 where
  mode = toComputeMode mode'

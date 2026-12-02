module AgdaMCP.Interaction.Commands.InferToplevel (
  Request (..),
  Response,
  inferToplevel,
) where

import Agda.Interaction.BasicOps (typeInCurrent)
import Agda.Interaction.Command (CommandM)
import Agda.Interaction.InteractionTop (parseAndDoAtToplevel)
import Agda.Syntax.Abstract.Pretty (prettyA)
import Agda.Syntax.Common.Pretty (render)
import Control.Monad ((<=<))
import Control.Monad.State (lift)
import Data.Text (Text)
import Data.Text qualified as Text

import AgdaMCP.Interaction.Extract (extractError, toRewrite)
import AgdaMCP.Interaction.Internal (
  InteractionM,
  catchTCErr,
  runCommandMWithLoadedFile,
 )
import AgdaMCP.Model (Error, NoLoadedFile, Normalization)

data Request = Request
  { requestNormalization :: Normalization
  , requestExpression :: Text
  }
  deriving (Eq, Show)

type Response = Either Error Text

inferToplevel :: Request -> InteractionM (Either NoLoadedFile Response)
inferToplevel = runCommandMWithLoadedFile . inferToplevelInternal

inferToplevelInternal :: Request -> CommandM Response
inferToplevelInternal (Request normalization expression) =
  -- See @interpret Cmd_infer_toplevel@ (InteractionTop.hs)
  ( Right . Text.pack . render . snd
      <$> parseAndDoAtToplevel
        (prettyA <=< typeInCurrent (toRewrite normalization))
        (Text.unpack expression)
  )
    `catchTCErr` (fmap Left . lift . extractError)

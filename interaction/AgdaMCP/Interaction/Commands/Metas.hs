module AgdaMCP.Interaction.Commands.Metas (
  Request (..),
  Response,
  metas,
) where

import Agda.Interaction.Command (CommandM)
import Control.Monad.State (lift)

import AgdaMCP.Interaction.Extract (extractError, extractMetas, toRewrite)
import AgdaMCP.Interaction.Internal (
  InteractionM,
  catchTCErr,
  runCommandMWithLoadedFile,
 )
import AgdaMCP.Model (
  Error,
  MetasReport (..),
  NoLoadedFile,
  Normalization,
 )

-- | @Cmd_metas@ takes the degree of normalization to render goal types at.
data Request = Request {requestNormalization :: Normalization}
  deriving (Eq, Show)

type Response = Either Error MetasReport

metas :: Request -> InteractionM (Either NoLoadedFile Response)
metas = runCommandMWithLoadedFile . metasInternal

metasInternal :: Request -> CommandM Response
metasInternal (Request normalization) =
  (Right <$> lift (extractMetas $ toRewrite normalization))
    `catchTCErr` (fmap Left . lift . extractError)

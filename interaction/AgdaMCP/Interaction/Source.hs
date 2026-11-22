module AgdaMCP.Interaction.Source (
  Source (..),
  SourceHash,
  SourceUnreadable (..),
  readSource,
) where

import Agda.Utils.Hash (hashText)
import Agda.Utils.IO.UTF8 qualified as UTF8
import Control.Exception (
  Exception,
  Handler (..),
  IOException,
  catches,
  displayException,
 )
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Text.Lazy

import AgdaMCP.Interaction.Internal (SourceHash (..))

data Source = Source
  { sourceText :: Text
  , sourceHash :: SourceHash
  }
  deriving (Eq, Show)

newtype SourceUnreadable = SourceUnreadable {sourceUnreadableMessage :: Text}
  deriving (Eq, Show)

-- | Read source text and compute a hash the same way Agda does.
readSource :: FilePath -> IO (Either SourceUnreadable Source)
readSource path =
  (Right <$> readSourceFile)
    `catches` [Handler unreadableIO, Handler unreadableDecoding]
 where
  readSourceFile :: IO Source
  readSourceFile = do
    lazy <- UTF8.readTextFile path
    pure $ Source (Text.Lazy.toStrict lazy) (SourceHash $ hashText lazy)

  unreadableIO :: IOException -> IO (Either SourceUnreadable Source)
  unreadableIO = pure . Left . rendered

  unreadableDecoding :: UTF8.ReadException -> IO (Either SourceUnreadable Source)
  unreadableDecoding = pure . Left . rendered

  rendered :: (Exception e) => e -> SourceUnreadable
  rendered = SourceUnreadable . Text.pack . displayException

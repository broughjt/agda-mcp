{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Tools.Source (
  SourceRefusal (..),
  SourceUnwritable (..),
  SpliceViolation (..),
  readChecked,
  writeSource,
  commitEdits,
  spliceEdits,
  checkHole,
  checkClauseSpan,
  reindent,
) where

import Control.Exception (
  Exception,
  IOException,
  displayException,
  throwIO,
  try,
 )
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import System.AtomicWrite.Writer.ByteString.Binary (atomicWriteFile)

import AgdaMCP.Interaction.Source (
  Source (..),
  SourceHash,
  SourceUnreadable (..),
  readSource,
 )
import AgdaMCP.Model (Position (..), Span (..), spanText)

newtype SourceUnwritable = SourceUnwritable {sourceUnwritableMessage :: Text}
  deriving (Eq, Show)

data SourceRefusal
  = RefusalUnreadable Text
  | RefusalChanged
  deriving (Eq, Show)

readChecked :: FilePath -> SourceHash -> IO (Either SourceRefusal Text)
readChecked path expected = do
  found <- readSource path
  pure $ case found of
    Left unreadable ->
      Left $ RefusalUnreadable $ sourceUnreadableMessage unreadable
    Right file
      | sourceHash file == expected -> Right $ sourceText file
      | otherwise -> Left RefusalChanged

-- TODO: This normalizes CRLFs to LFs. Doing better than that is a future me
-- problem.
writeSource :: FilePath -> Text -> IO (Either SourceUnwritable ())
writeSource path text =
  first failed
    <$> ( try (atomicWriteFile path (Text.Encoding.encodeUtf8 text)) ::
            IO (Either IOException ())
        )
 where
  failed = SourceUnwritable . Text.pack . displayException

commitEdits ::
  FilePath -> Text -> [(Span, Text)] -> IO (Either SourceUnwritable ())
commitEdits path original edits =
  either throwIO (writeSource path) (spliceEdits original edits)

spliceEdits :: Text -> [(Span, Text)] -> Either SpliceViolation Text
spliceEdits source edits = do
  let descending = sortOn (Down . positionOffset . spanStart . fst) edits
  checkDisjoint (map fst descending)
  traverse_ (validate . fst) descending
  pure $ foldl' apply source descending
 where
  checkDisjoint :: [Span] -> Either SpliceViolation ()
  checkDisjoint (later : earlier : rest) = do
    unless (positionOffset (spanEnd earlier) <= positionOffset (spanStart later)) $
      Left (SpansOverlap earlier later)
    checkDisjoint (earlier : rest)
  checkDisjoint _ = Right ()

  validate :: Span -> Either SpliceViolation ()
  validate span' = do
    let start = positionOffset (spanStart span')
        end = positionOffset (spanEnd span')
    unless (0 <= start && start <= end && end <= Text.length source) $
      Left (SpanOutOfBounds span' (Text.length source))

  apply :: Text -> (Span, Text) -> Text
  apply text (hole, replacement) =
    Text.take (positionOffset (spanStart hole)) text
      <> reindent (positionColumn (spanStart hole) - 1) replacement
      <> Text.drop (positionOffset (spanEnd hole)) text

checkHole :: Text -> Span -> Either SpliceViolation ()
checkHole source hole =
  unless (isHole toBeReplaced) $ Left (SpanNotHole hole toBeReplaced)
 where
  toBeReplaced = spanText source hole

checkClauseSpan :: Text -> Span -> Either SpliceViolation ()
checkClauseSpan source span' =
  unless (containsHole replaced) $ Left (SpanNotClause span' replaced)
 where
  replaced = spanText source span'
  containsHole text = "?" `Text.isInfixOf` text || "{!" `Text.isInfixOf` text

isHole :: Text -> Bool
isHole text =
  text == "?"
    || ( Text.isPrefixOf "{!" text
           && Text.isSuffixOf "!}" text
           && Text.length text >= 4
       )

reindent :: Int -> Text -> Text
reindent column text =
  case Text.splitOn "\n" text of
    [] -> text
    firstLine : rest -> Text.intercalate "\n" $ firstLine : map pad rest
 where
  pad line
    | Text.null line = line
    | otherwise = Text.replicate column " " <> line

data SpliceViolation
  = SpanOutOfBounds Span Int
  | SpanNotHole Span Text
  | SpanNotClause Span Text
  | SpansOverlap Span Span
  deriving (Eq, Show)

instance Exception SpliceViolation

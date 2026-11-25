{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Autodocodec (Bounds (..), HasCodec, parseJSONViaCodec)
import Autodocodec.Schema (
  JSONSchema (..),
  KeyRequirement (..),
  ObjectSchema (..),
  jsonSchemaViaCodec,
 )
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (Exception, catch, throwIO)
import Data.Aeson (Object, ToJSON, Value (Object, String), (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Functor (void)
import Data.IORef (IORef, newIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import GHC.IO.Encoding (
  setFileSystemEncoding,
  setForeignEncoding,
  setLocaleEncoding,
 )
import MCP.Server (
  Content (..),
  Error (..),
  McpServerHandlers (..),
  McpServerInfo (..),
  Outcome (..),
  Schema (..),
  SchemaType (..),
  ToolCallHandler,
  ToolListHandler,
  ToolResult (..),
  mkToolDefinition,
  noHandlers,
  runMcpServerStdio,
  toolResult,
 )
import Options.Applicative (
  ParserInfo,
  execParser,
  forwardOptions,
  helper,
  info,
  many,
  metavar,
  progDesc,
  strArgument,
 )
import System.Exit (exitFailure)
import System.IO (
  BufferMode (..),
  hSetBuffering,
  hSetEncoding,
  mkTextEncoding,
  stderr,
  stdin,
  stdout,
 )

import AgdaMCP.Interaction (newInteractionState)
import AgdaMCP.Protocol.Tools (
  CounterGetRequest,
  CounterGetResponse,
  CounterIncrementRequest,
  CounterIncrementResponse,
  LoadRequest,
  renderCounterGetResponse,
  renderCounterIncrementResponse,
 )
import AgdaMCP.Tools qualified as Tools

main :: IO ()
main = do
  -- The mcp-server package's stdio transport leaves stdin with whatever the
  -- locale's encoding is, so under a non-UTF-8 locale the first non-ASCII
  -- request kills the server. This seems like an upstream bug.
  utf8 <- mkTextEncoding "UTF-8//ROUNDTRIP"
  setFileSystemEncoding utf8
  setForeignEncoding utf8
  setLocaleEncoding utf8
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]

  hSetBuffering stderr LineBuffering

  agdaArguments <- execParser parserInformation
  run agdaArguments `catch` \(StartupError message) -> do
    Text.IO.hPutStrLn stderr $ "agda-mcp: " <> message
    exitFailure

run :: [String] -> IO ()
run agdaArguments = do
  -- TODO (later): Placeholder for when we'll actually need the
  -- interaction-layer state
  void $
    newInteractionState (map Text.pack agdaArguments)
      >>= either (throwIO . StartupError) pure

  server <- newServer
  runMcpServerStdio serverInfo $ handlers server

-- Command line parsing

parserInformation :: ParserInfo [String]
parserInformation =
  info
    (helper <*> many (strArgument (metavar "AGDA-ARGUMENT...")))
    ( forwardOptions
        <> progDesc
          "Check out this sweet counter MCP server."
    )

-- Startup

newtype StartupError = StartupError Text
  deriving (Show)

instance Exception StartupError

-- Server

serverInfo :: McpServerInfo
serverInfo =
  McpServerInfo
    { serverName = "agda-mcp"
    , serverVersion = "0.1.0.0"
    , serverInstructions = instructions
    }

-- TODO (later):
instructions :: Text
instructions = "Check out this sweet counter MCP server."

handlers :: Server -> McpServerHandlers
handlers server = noHandlers {tools = Just (listTools, callTool)}
 where
  listTools :: ToolListHandler
  listTools _ =
    pure
      [ mkToolDefinition
          "counter-get"
          "Get the value of the counter."
          (codecSchema @CounterGetRequest)
      , mkToolDefinition
          "counter-increment"
          "Increment the value of the counter."
          (codecSchema @CounterIncrementRequest)
      , mkToolDefinition
          "load"
          "Load and type-check an Agda source file."
          (codecSchema @LoadRequest)
      ]

  callTool :: ToolCallHandler
  callTool _clientContext name arguments = case name of
    "counter-get" -> call counterGet renderCounterGetResponse
    "counter-increment" -> call counterIncrement renderCounterIncrementResponse
    _ -> pure $ Left $ UnknownTool name
   where
    call ::
      (HasCodec request) =>
      (request -> IO response) ->
      (response -> Text) ->
      IO (Either Error (Outcome ToolResult))
    call tool renderText =
      case parseEither parseJSONViaCodec $ Object $ KeyMap.fromMapText arguments of
        Left message -> pure $ Left $ InvalidParams $ Text.pack message
        Right request ->
          -- We purposefully avoid @structuredContent@ and output schemas,
          -- because Claude Code currently gives the model the JSON from
          -- @structuredContent@ in place of the text (instead of together with
          -- the text) whenever it is present (see
          -- https://github.com/anthropics/claude-code/issues/79944). Reconsider
          -- if that is resolved so that the model sees the text.
          Right . Complete . toolResult . (: []) . ContentText . renderText
            <$> (withToolLock $ tool request)

  counterGet :: CounterGetRequest -> IO CounterGetResponse
  counterGet = Tools.counterGet $ serverCounter server

  counterIncrement :: CounterIncrementRequest -> IO CounterIncrementResponse
  counterIncrement = Tools.counterIncrement $ serverCounter server

  withToolLock :: IO a -> IO a
  withToolLock = withMVar (serverToolLock server) . const

-- TODO (later): Not the final state management: with load, the lock and the
-- state will probably become one MVar the tools run against.
data Server = Server
  { serverToolLock :: MVar ()
  -- ^ Held by the one tool call that is running.
  , serverCounter :: IORef Int
  -- ^ Scaffolding: the counter stands in for the Agda tools.
  }

newServer :: IO Server
newServer = Server <$> newMVar () <*> newIORef 0

-- Schema conversion

-- Alright, you, like me when I was looking into this, might need a short primer
-- on JSON Schemas to make sense of the following mess.
--
-- JSON Schema is a standard maintained here: https://json-schema.org/. Roughly
-- (I only looked into this enough to write this and not any more than that), a
-- JSON Schema is itself a JSON object that contains key-value pairs that
-- describe the expected shape of some set of JSON values. The keys in the
-- schema object are called "keywords". Apparently there are many kinds
-- (https://json-schema.org/draft/2020-12/json-schema-core#name-json-schema-objects-and-key),
-- but the ones we care about are:
--
-- - assertions, which constrain a value. Examples include @type@, @const@,
--   @enum@, @maximum@, @required@.
-- - applicators, which apply a schema to a part of a value. Examples include
--   @properties@, @items@, @additionalProperties@, @anyOf@, @oneOf@, @allOf@,
--   @$ref@.
-- - annotations, which only provide information and do not affect validation.
--   Examples include @description@, @title@, @default@, @examples@.
--
-- An MCP server provides the MCP client with a name, description, and input
-- schema (using JSON Schema) for each tool. The client then presents these to
-- the model. Inside the input schema, the @description@ keyword is used for
-- each parameter's documentation.
--
-- Okay great. The autodocodec-schema package we're using has a conversion from
-- a codec to @JSONSchema@, which works totally fine. However, its conversion
-- from @JSONSchema@ to JSON turns the documentation included in the codec into
-- the @$comment@ keyword, and the JSON Schema spec tells consumers not to use
-- @$comment@ for anything externally.
--
-- So, as a result, we need to write our own conversion from @JSONSchema@ to the
-- MCP package's @Schema@ type. Our conversion makes sure that documentation
-- becomes the @description@ annotation keyword and also makes sure that default
-- parameters become @default@ annotation keywords, since autodocodec-schema
-- leaves those out (there is a "TODO deal with the default value somehow"
-- comment in the source).
--
-- That's it, nothing worse than that, but probably this is more detail than you
-- wanted to know. A bit like this:
-- https://youtu.be/LIb3L4vKZ7U?si=hGbA_7Q-Cfnib8IL&t=872. "Every knowledge
-- about near and far ends up on your face".

codecSchema :: forall a. (HasCodec a) => Schema
codecSchema =
  Schema Nothing . SchemaRaw . schemaKeywords $ jsonSchemaViaCodec @a

-- This roughly tracks the conversion from @JSONSchema@ to JSON here:
-- https://hackage.haskell.org/package/autodocodec-schema-0.2.0.1/docs/src/Autodocodec.Schema.html#line-87
schemaKeywords :: JSONSchema -> Object
schemaKeywords AnySchema = mempty
schemaKeywords NullSchema = "type" .= String "null"
schemaKeywords BoolSchema = "type" .= String "boolean"
schemaKeywords StringSchema = "type" .= String "string"
schemaKeywords (IntegerSchema bounds) = "type" .= String "integer" <> boundsKeywords bounds
schemaKeywords (NumberSchema bounds) = "type" .= String "number" <> boundsKeywords bounds
schemaKeywords (ArraySchema items) =
  "type" .= String "array" <> "items" .= schemaKeywords items
schemaKeywords (MapSchema values) =
  "type" .= String "object" <> "additionalProperties" .= schemaKeywords values
schemaKeywords (ObjectSchema fields) = objectKeywords fields
schemaKeywords (ValueSchema value) = "const" .= value
schemaKeywords (AnyOfSchema choices) = "anyOf" .= fmap schemaKeywords choices
schemaKeywords (OneOfSchema choices) = "oneOf" .= fmap schemaKeywords choices
schemaKeywords (CommentSchema outer (CommentSchema inner schema)) =
  schemaKeywords $ CommentSchema (outer <> "\n" <> inner) schema
schemaKeywords (CommentSchema comment schema) =
  "description" .= comment <> schemaKeywords schema
schemaKeywords (RefSchema name) = "$ref" .= ("#/$defs/" <> name)
schemaKeywords (WithDefSchema definitions schema) =
  "$defs" .= fmap schemaKeywords definitions <> schemaKeywords schema

objectKeywords :: ObjectSchema -> Object
objectKeywords fields = "type" .= String "object" <> keywords
 where
  keywords = case (objectKeys fields, fields) of
    (Just keys, _) ->
      let required = [key | (key, Required, _, _) <- keys]
       in "properties" .= foldMap property keys
            <> if null required then mempty else "required" .= required
    (Nothing, ObjectAnyOfSchema choices) -> "anyOf" .= fmap objectKeywords choices
    (Nothing, ObjectOneOfSchema choices) -> "oneOf" .= fmap objectKeywords choices
    (Nothing, ObjectAllOfSchema parts) -> "allOf" .= fmap objectKeywords parts
    (Nothing, _) -> mempty

  property :: (Text, KeyRequirement, JSONSchema, Maybe Text) -> Object
  property (key, requirement, schema, documentation) =
    Key.fromText key
      .= ( defaultKeyword requirement
             <> schemaKeywords (maybe id CommentSchema documentation schema)
         )

  defaultKeyword :: KeyRequirement -> Object
  defaultKeyword Required = mempty
  defaultKeyword (Optional value) = foldMap ("default" .=) value

-- The keys of an object whose shape is fixed, which become one @properties@
-- keyword. An object holding a choice has no such list.
objectKeys ::
  ObjectSchema -> Maybe [(Text, KeyRequirement, JSONSchema, Maybe Text)]
objectKeys ObjectAnySchema = Just []
objectKeys (ObjectKeySchema key requirement schema documentation) =
  Just [(key, requirement, schema, documentation)]
objectKeys (ObjectAllOfSchema parts) = concat <$> traverse objectKeys parts
objectKeys (ObjectAnyOfSchema _) = Nothing
objectKeys (ObjectOneOfSchema _) = Nothing

boundsKeywords :: (ToJSON a) => Bounds a -> Object
boundsKeywords bounds =
  foldMap ("minimum" .=) (boundsLower bounds)
    <> foldMap ("maximum" .=) (boundsUpper bounds)

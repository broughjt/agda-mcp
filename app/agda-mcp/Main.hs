{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Autodocodec (HasCodec, parseJSONViaCodec)
import Autodocodec.Schema (jsonSchemaViaCodec)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (Exception, catch, throwIO)
import Data.Aeson (Value (Object), toJSON)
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
  ToolDefinition (..),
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
      [ toolDefinition
          counterGet
          "counter-get"
          "Get the value of the counter."
      , toolDefinition
          counterIncrement
          "counter-increment"
          "Increment the value of the counter."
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

-- Helpers

toolDefinition ::
  forall request response.
  (HasCodec request) =>
  (request -> IO response) ->
  Text ->
  Text ->
  ToolDefinition
toolDefinition _ name description =
  mkToolDefinition name description $ codecSchema @request

codecSchema :: forall a. (HasCodec a) => Schema
codecSchema = Schema Nothing $ SchemaRaw $ case toJSON $ jsonSchemaViaCodec @a of
  Object keywords -> keywords
  _ -> KeyMap.empty

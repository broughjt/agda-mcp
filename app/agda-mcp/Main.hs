{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Autodocodec (HasCodec, parseJSONViaCodec)
import Autodocodec.Schema (jsonSchemaViaCodec)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (Exception, catch, throwIO)
import Control.Monad.State.Strict (runStateT)
import Data.Aeson (Value (Object))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Data.Tuple (swap)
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

import AgdaMCP.Protocol.Tools (
  GiveRequest,
  LoadRequest,
  renderGiveResponse,
  renderLoadResponse,
 )
import AgdaMCP.Protocol.Tools.Schema (schemaKeywords)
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
  toolState <-
    Tools.newToolState (map Text.pack agdaArguments)
      >>= either (throwIO . StartupError) pure
      >>= newMVar
  runMcpServerStdio serverInfo $ handlers toolState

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

handlers :: MVar Tools.ToolState -> McpServerHandlers
handlers toolState = noHandlers {tools = Just (listTools, callTool)}
 where
  listTools :: ToolListHandler
  listTools _ =
    pure
      [ mkToolDefinition
          "load"
          "Load and type-check an Agda source file."
          (codecSchema @LoadRequest)
      , mkToolDefinition
          "give"
          "Fill goals of a loaded Agda file by writing expressions into them. The gives are all-or-nothing and run in order. If one is rejected, no edits are written and the load ID stays valid. If all are accepted, the file is rewritten and reloaded, and the reload issues a new load ID with fresh goal IDs." -- TODO(jackson)
          (codecSchema @GiveRequest)
      ]

  callTool :: ToolCallHandler
  callTool _clientContext name arguments = case name of
    "load" -> call (runTool . Tools.load) renderLoadResponse
    "give" -> call (runTool . Tools.give) renderGiveResponse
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
            <$> tool request

  -- The state is held by the current tool call, so that only one runs at a
  -- time, and a call that throws leaves the state as it was before the call.
  runTool :: Tools.ToolM a -> IO a
  runTool action = modifyMVar toolState $ fmap swap . runStateT action

-- Schema conversion

codecSchema :: forall a. (HasCodec a) => Schema
codecSchema =
  Schema Nothing . SchemaRaw . schemaKeywords $ jsonSchemaViaCodec @a

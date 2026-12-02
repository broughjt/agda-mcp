{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Autodocodec (HasCodec, parseJSONViaCodec)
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
import Data.Version (showVersion)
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
  ToolAnnotations (..),
  ToolCallHandler,
  ToolDefinition (..),
  ToolListHandler,
  ToolResult (..),
  defaultToolAnnotations,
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
  simpleVersioner,
  strArgument,
 )
import Paths_agda_mcp (version)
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
  CaseSplitRequest,
  CheckRequest,
  ComputeRequest,
  GiveRequest,
  GoalRequest,
  InferRequest,
  LoadRequest,
  TimedRequest,
  Tool (..),
  caseSplitTool,
  checkTool,
  computeTool,
  giveTool,
  goalTool,
  inferTool,
  loadTool,
 )
import AgdaMCP.Protocol.Tools.Schema qualified as JSONSchema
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
    ( helper
        <*> simpleVersioner versionText
        <*> many (strArgument (metavar "AGDA-ARGUMENT..."))
    )
    ( forwardOptions
        <> progDesc (Text.unpack instructions)
    )
 where
  versionText =
    "agda-mcp "
      <> showVersion version
      <> " (Agda "
      <> Text.unpack Tools.agdaVersion
      <> ")"

-- Startup

newtype StartupError = StartupError Text
  deriving (Show)

instance Exception StartupError

-- Server

serverInfo :: McpServerInfo
serverInfo =
  McpServerInfo
    { serverName = "agda-mcp"
    , serverVersion = Text.pack $ showVersion version
    , serverInstructions = instructions
    }

-- TODO (later):
instructions :: Text
instructions = "Tools for using Agda interactively."

handlers :: MVar Tools.ToolState -> McpServerHandlers
handlers toolState = noHandlers {tools = Just (listTools, callTool)}
 where
  listTools :: ToolListHandler
  listTools _ =
    pure
      [ ( mkToolDefinition
            (toolName loadTool)
            (toolDescription loadTool)
            (codecSchema @(TimedRequest LoadRequest))
        )
          { toolDefinitionAnnotations =
              Just
                defaultToolAnnotations
                  { toolReadOnlyHint = Just True
                  , toolOpenWorldHint = Just False
                  }
          }
      , ( mkToolDefinition
            (toolName giveTool)
            (toolDescription giveTool)
            (codecSchema @(TimedRequest GiveRequest))
        )
          { toolDefinitionAnnotations =
              Just
                defaultToolAnnotations
                  { toolReadOnlyHint = Just False
                  , toolDestructiveHint = Just True
                  , toolIdempotentHint = Just False
                  , toolOpenWorldHint = Just False
                  }
          }
      , ( mkToolDefinition
            (toolName goalTool)
            (toolDescription goalTool)
            (codecSchema @(TimedRequest GoalRequest))
        )
          { toolDefinitionAnnotations =
              Just
                defaultToolAnnotations
                  { toolReadOnlyHint = Just True
                  , toolIdempotentHint = Just True
                  , toolOpenWorldHint = Just False
                  }
          }
      , ( mkToolDefinition
            (toolName checkTool)
            (toolDescription checkTool)
            (codecSchema @(TimedRequest CheckRequest))
        )
          { toolDefinitionAnnotations =
              Just
                defaultToolAnnotations
                  { toolReadOnlyHint = Just True
                  , toolIdempotentHint = Just True
                  , toolOpenWorldHint = Just False
                  }
          }
      , ( mkToolDefinition
            (toolName inferTool)
            (toolDescription inferTool)
            (codecSchema @(TimedRequest InferRequest))
        )
          { toolDefinitionAnnotations =
              Just
                defaultToolAnnotations
                  { toolReadOnlyHint = Just True
                  , toolIdempotentHint = Just True
                  , toolOpenWorldHint = Just False
                  }
          }
      , ( mkToolDefinition
            (toolName computeTool)
            (toolDescription computeTool)
            (codecSchema @(TimedRequest ComputeRequest))
        )
          { toolDefinitionAnnotations =
              Just
                defaultToolAnnotations
                  { toolReadOnlyHint = Just True
                  , toolIdempotentHint = Just True
                  , toolOpenWorldHint = Just False
                  }
          }
      , ( mkToolDefinition
            (toolName caseSplitTool)
            (toolDescription caseSplitTool)
            (codecSchema @(TimedRequest CaseSplitRequest))
        )
          { toolDefinitionAnnotations =
              Just
                defaultToolAnnotations
                  { toolReadOnlyHint = Just False
                  , toolDestructiveHint = Just True
                  , toolIdempotentHint = Just False
                  , toolOpenWorldHint = Just False
                  }
          }
      ]

  callTool :: ToolCallHandler
  callTool _clientContext name arguments
    | name == toolName loadTool =
        call loadTool $ runTool . Tools.timed Tools.load
    | name == toolName giveTool = call giveTool $ runTool . Tools.give
    | name == toolName goalTool =
        call goalTool $ runTool . Tools.timed Tools.goal
    | name == toolName checkTool =
        call checkTool $ runTool . Tools.timed Tools.check
    | name == toolName inferTool =
        call inferTool $ runTool . Tools.timed Tools.infer
    | name == toolName computeTool =
        call computeTool $ runTool . Tools.timed Tools.compute
    | name == toolName caseSplitTool =
        call caseSplitTool $ runTool . Tools.caseSplit
    | otherwise = pure $ Left $ UnknownTool name
   where
    call ::
      (HasCodec request) =>
      Tool request response ->
      (request -> IO response) ->
      IO (Either Error (Outcome ToolResult))
    call tool action =
      case parseEither parseJSONViaCodec $ Object $ KeyMap.fromMapText arguments of
        Left message -> pure $ Left $ InvalidParams $ Text.pack message
        Right request ->
          -- We purposefully avoid @structuredContent@ and output schemas,
          -- because Claude Code currently gives the model the JSON from
          -- @structuredContent@ in place of the text (instead of together with
          -- the text) whenever it is present (see
          -- https://github.com/anthropics/claude-code/issues/79944). Reconsider
          -- if that is resolved so that the model sees the text.
          Right . Complete . toolResult . (: []) . ContentText . toolRender tool
            <$> action request

  -- The state is held by the current tool call, so that only one runs at a
  -- time, and a call that throws leaves the state as it was before the call.
  runTool :: Tools.ToolM a -> IO a
  runTool action = modifyMVar toolState $ fmap swap . runStateT action

-- Schema conversion

codecSchema :: forall a. (HasCodec a) => Schema
codecSchema = Schema Nothing . SchemaRaw $ JSONSchema.codecSchema @a

{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP (
  handlers,
  serverInfo,
) where

import Data.Text (Text)
import MCP.Server (
  McpServerHandlers,
  McpServerInfo (..),
  noHandlers,
 )

serverInfo :: McpServerInfo
serverInfo =
  McpServerInfo
    { serverName = "agda-mcp"
    , serverVersion = "0.1.0.0"
    , serverInstructions = instructions
    }

instructions :: Text
instructions =
  "Tools for developing Agda proofs interactively. Use `load` to type-check a file and see its open goals, inspect them with `goal`, try expressions against them with `check` and `infer`, and fill them with `give` and `case_split`. Agda keeps only one file loaded at a time, and each load reports a load ID that the other tools require. `goal`, `check`, and `infer` do not modify anything, while `give` and `case_split` modify the file on disk and reload it, which issues a new load ID and fresh goal ID assignments."

handlers :: McpServerHandlers
handlers = noHandlers

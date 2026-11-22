module Main (main) where

import MCP.Server (runMcpServerStdio)
import System.IO (BufferMode (..), hSetBuffering, stderr)

import AgdaMCP (handlers, serverInfo)

main :: IO ()
main = do
  hSetBuffering stderr LineBuffering
  runMcpServerStdio serverInfo handlers

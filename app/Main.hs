module Main (main) where

import Data.Text.IO qualified as Text.IO
import MCP.Server (runMcpServerStdio)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (..), hSetBuffering, stderr)

import AgdaMCP (handlers, serverInfo)
import AgdaMCP.Tools.Options (Outcome (Helped, Parsed, Rejected), parseOptions)

main :: IO ()
main = do
  hSetBuffering stderr LineBuffering
  arguments <- getArgs
  case parseOptions arguments of
    Parsed _ -> pure ()
    Helped text -> do
      Text.IO.putStrLn text
      exitSuccess
    Rejected problem -> do
      Text.IO.hPutStrLn stderr problem
      exitFailure
  runMcpServerStdio serverInfo handlers

{-# LANGUAGE OverloadedStrings #-}

-- | The @agda-mcp-daemon@ executable: its command line and entry point.
module AgdaMCP.Daemon (
  Options (..),
  parseOptions,
  main,
) where

import Control.Exception (IOException, catch)
import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Options.Applicative (
  Parser,
  ParserResult (CompletionInvoked, Failure, Success),
  auto,
  defaultPrefs,
  execParserPure,
  forwardOptions,
  help,
  helper,
  info,
  long,
  many,
  metavar,
  option,
  progDesc,
  renderFailure,
  strArgument,
  strOption,
 )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (BufferMode (..), hFlush, hSetBuffering, stderr, stdout)

import AgdaMCP.Interaction (newInteractionState)
import AgdaMCP.Protocol (BuildIdentity (..), daemonName)
import AgdaMCP.Protocol.Paths (pathsIn)
import AgdaMCP.Protocol.Server (AlreadyServed (..), Server (..), serve)

data Options = Options
  { optionsRoot :: FilePath
  , optionsDirectory :: FilePath
  -- ^ Where the socket, the log and the locks go.
  , optionsIdleTimeout :: Int
  -- ^ Seconds.
  , optionsBuild :: BuildIdentity
  -- ^ What the client that started this daemon found the executable to be.
  , optionsAgdaArguments :: [String]
  -- ^ Every argument that is not one of the daemon's own, in order.
  }
  deriving (Eq, Show)

-- | Parse argv, answering the text to print and the exit code otherwise.
parseOptions :: [String] -> Either (Text, ExitCode) Options
parseOptions arguments =
  case execParserPure defaultPrefs information arguments of
    Success options -> Right options
    Failure failure ->
      let (text, code) = renderFailure failure daemonName
       in Left (Text.strip $ Text.pack text, code)
    CompletionInvoked _ ->
      Left (Text.pack daemonName <> " provides no shell completion.", ExitFailure 1)
 where
  information =
    info
      (helper <*> optionsParser)
      ( forwardOptions
          <> progDesc
            "Serve one project's Agda requests on a Unix socket. Clients start this themselves; arguments other than the options below are Agda's, and every load starts from them."
      )

optionsParser :: Parser Options
optionsParser =
  Options
    <$> strOption (long "root" <> metavar "DIRECTORY" <> help "the project root")
    <*> strOption
      ( long "directory"
          <> metavar "DIRECTORY"
          <> help "where the socket, the log and the locks go"
      )
    <*> option
      auto
      ( long "idle-timeout"
          <> metavar "SECONDS"
          <> help "exit after this long without a request"
      )
    <*> ( BuildIdentity
            <$> strOption
              ( long "build-executable"
                  <> metavar "PATH"
                  <> help "the executable the client started"
              )
            <*> option
              auto
              (long "build-size" <> metavar "BYTES" <> help "its size")
            <*> option
              auto
              ( long "build-modified"
                  <> metavar "SECONDS"
                  <> help "its modification time"
              )
        )
    <*> many (strArgument (metavar "AGDA-ARGUMENT..."))

main :: IO ()
main = do
  hSetBuffering stderr LineBuffering
  arguments <- getArgs
  options <- either (uncurry failWith) pure $ parseOptions arguments
  -- Nothing runs in the session yet; creating it rejects bad Agda arguments
  -- before the daemon says it is ready.
  _ <-
    newInteractionState (map Text.pack $ optionsAgdaArguments options)
      >>= either (`failWith` ExitFailure 1) pure
  serve
    Server
      { serverRoot = optionsRoot options
      , serverPaths = pathsIn $ optionsDirectory options
      , serverBuild = optionsBuild options
      , serverIdleTimeout = optionsIdleTimeout options
      , serverReady = announceReady
      , serverHandler = unknownRequest
      }
    `catch` \(AlreadyServed root) ->
      failWith
        (Text.pack $ "another " <> daemonName <> " already serves " <> root)
        (ExitFailure 2)

failWith :: Text -> ExitCode -> IO a
failWith text code = Text.IO.hPutStrLn stderr text >> exitWith code

-- | There are no requests yet, so every one is refused.
unknownRequest :: Value -> IO Value
unknownRequest _ =
  pure $
    object
      [ "kind" .= ("unknown_request" :: Text)
      , "message" .= ("unknown request" :: Text)
      ]

{- | Tell the client that started this daemon that the socket is listening. A
client that gave up, or was interrupted, while waiting has closed its end of
the pipe; the daemon it started is still wanted by the next client, so a failed
write is not a reason to exit.
-}
announceReady :: IO ()
announceReady =
  (putStrLn "ready" >> hFlush stdout) `catch` \(_ :: IOException) -> pure ()

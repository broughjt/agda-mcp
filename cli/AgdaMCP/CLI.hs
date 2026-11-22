{-# LANGUAGE OverloadedStrings #-}

-- | The @agdai@ command line: its grammar, exit mapping and entry point.
module AgdaMCP.CLI (
  Command (..),
  Invocation (..),
  defaultIdleTimeout,
  Outcome (..),
  parseCommandLine,
  Stream (..),
  Exit (..),
  helped,
  rejected,
  plumbing,
  main,
) where

import Control.Exception (catch)
import Data.Aeson (Value, eitherDecodeStrict)
import Data.Aeson.Text (encodeToLazyText)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as Text.IO
import Data.Text.Lazy qualified as Text.Lazy
import Options.Applicative (
  Parser,
  ParserInfo,
  ParserResult (CompletionInvoked, Failure, Success),
  ReadM,
  argument,
  command,
  eitherReader,
  execParserPure,
  fullDesc,
  header,
  help,
  info,
  long,
  metavar,
  noBacktrack,
  option,
  prefs,
  progDesc,
  renderFailure,
  short,
  subparser,
  value,
 )
import Options.Applicative.Extra (helperWith)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)

import AgdaMCP.Protocol (daemonName)
import AgdaMCP.Protocol qualified as Protocol
import AgdaMCP.Protocol.Client (
  Plumbing (..),
  locateDaemon,
  request,
  status,
  stop,
  withDaemon,
  withRunning,
 )
import AgdaMCP.Protocol.Paths (findDaemonDirectory, findProjectRoot)

data Command
  = -- | Send a JSON value to the daemon as a request, starting one if needed.
    Request Value
  | Status
  | Stop
  deriving (Eq, Show)

-- | Seconds without a request after which the daemon exits.
defaultIdleTimeout :: Int
defaultIdleTimeout = 2 * 60 * 60

data Invocation = Invocation
  { invocationIdleTimeout :: Int
  -- ^ Seconds; passed to a daemon this invocation starts.
  , invocationCommand :: Command
  }
  deriving (Eq, Show)

data Outcome
  = Parsed Invocation
  | Helped Text
  | Rejected Text
  deriving (Eq, Show)

parseCommandLine :: [String] -> Outcome
parseCommandLine arguments =
  -- Without backtracking, a verb's parser must consume everything after the
  -- verb, so a global flag placed after it is rejected rather than handed
  -- back to the outer parser.
  case execParserPure (prefs noBacktrack) information arguments of
    Success invocation -> Parsed invocation
    Failure failure -> case renderFailure failure programName of
      (text, ExitSuccess) -> Helped $ trimmed text
      (text, _) -> Rejected $ trimmed text
    CompletionInvoked _ ->
      Rejected $ Text.pack programName <> " provides no shell completion."
 where
  trimmed = Text.strip . Text.pack

programName :: String
programName = "agdai"

information :: ParserInfo Invocation
information =
  info
    (helper <*> invocationParser)
    ( fullDesc
        <> header (programName <> " - use Agda interactively from the shell")
    )

helper :: Parser (a -> a)
helper = helperWith $ long "help" <> short 'h' <> help "show this help text"

invocationParser :: Parser Invocation
invocationParser =
  Invocation
    <$> option
      duration
      ( long "idle-timeout"
          <> metavar "DURATION"
          <> value defaultIdleTimeout
          <> help
            "how long a daemon this command starts stays up without a request, as 30s, 90m or 2h (default 2h)"
      )
    <*> commandParser

-- | An integer with a unit: @s@, @m@ or @h@.
duration :: ReadM Int
duration = eitherReader $ \text ->
  case span isDigit text of
    (digits@(_ : _), [unit])
      | Just multiplier <- lookup unit [('s', 1), ('m', 60), ('h', 3600)] ->
          Right $ read digits * multiplier
    _ -> Left "expected a duration with a unit, such as 30s, 90m or 2h"

commandParser :: Parser Command
commandParser =
  subparser $
    metavar "VERB"
      <> verb
        "request"
        "Send a JSON value to this directory's daemon as a request, starting the daemon if none is running, and print its answer."
        (Request <$> argument json (metavar "JSON"))
      <> verb
        "status"
        "Report whether a daemon is serving this directory's project."
        (pure Status)
      <> verb
        "stop"
        "Ask the daemon to exit once its in-flight requests finish."
        (pure Stop)
 where
  verb name summary parser =
    command name $ info (helper <*> parser) (progDesc summary)

json :: ReadM Value
json = eitherReader $ eitherDecodeStrict . encodeUtf8 . Text.pack

-- Exit mapping

data Stream = Stdout | Stderr
  deriving (Eq, Show)

-- | How an invocation ends: what it prints, where, and the exit code.
data Exit = Exit
  { exitText :: Text
  , exitStream :: Stream
  , exitCode :: ExitCode
  }
  deriving (Eq, Show)

-- | Help text: stdout, exit 0.
helped :: Text -> Exit
helped text = Exit text Stdout ExitSuccess

-- | Argv rejected by the parser: stderr, exit 1.
rejected :: Text -> Exit
rejected text = Exit text Stderr (ExitFailure 1)

-- | The daemon could not be reached or did not answer: stderr, exit 2.
plumbing :: Text -> Exit
plumbing text = Exit text Stderr (ExitFailure 2)

-- Entry point

main :: IO ()
main = do
  hSetBuffering stderr LineBuffering
  arguments <- getArgs
  case parseCommandLine arguments of
    Helped text -> exit $ helped text
    Rejected text -> exit $ rejected text
    Parsed invocation ->
      run invocation `catch` \(Plumbing text) -> exit $ plumbing text

run :: Invocation -> IO ()
run invocation = do
  root <- findProjectRoot =<< getCurrentDirectory
  let none =
        Exit
          (Text.pack $ "no " <> daemonName <> " is serving " <> root)
          Stdout
          ExitSuccess
  case invocationCommand invocation of
    Request body -> do
      daemon <- locateDaemon root $ invocationIdleTimeout invocation
      answer <- withDaemon daemon (`request` body)
      exit $
        Exit (Text.Lazy.toStrict $ encodeToLazyText answer) Stdout ExitSuccess
    Status -> do
      directory <- findDaemonDirectory root
      running <- withRunning directory status
      exit $ maybe none describe running
    Stop -> do
      directory <- findDaemonDirectory root
      stopped <- withRunning directory stop
      exit $ maybe none (\Protocol.Stopping -> stopping root) stopped
 where
  describe running =
    Exit
      ( Text.pack $
          daemonName
            <> " is serving "
            <> Protocol.statusRoot running
            <> " (pid "
            <> show (Protocol.statusPid running)
            <> ")"
      )
      Stdout
      ExitSuccess
  stopping root =
    Exit
      (Text.pack $ "stopping the " <> daemonName <> " serving " <> root)
      Stdout
      ExitSuccess

exit :: Exit -> IO a
exit (Exit text stream code) = do
  Text.IO.hPutStrLn (case stream of Stdout -> stdout; Stderr -> stderr) text
  exitWith code

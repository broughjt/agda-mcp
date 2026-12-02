{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Autodocodec (
  HasCodec (..),
  nonEmptyCodec,
  object,
  parseJSONVia,
  requiredField,
  toJSONViaCodec,
  (.=),
 )
import Control.Applicative (optional, (<|>))
import Control.Exception (
  Exception,
  Handler (..),
  IOException,
  bracket,
  bracketOnError,
  catchJust,
  catches,
  displayException,
  handle,
  throwIO,
  try,
  tryJust,
 )
import Control.Monad (guard, void, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson (Object, eitherDecodeStrict)
import Data.Aeson.Text (encodeToLazyText)
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Data.Text.Lazy qualified as Text.Lazy
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Version (showVersion)
import GHC.Foreign qualified
import GHC.IO.Encoding (
  getFileSystemEncoding,
  setFileSystemEncoding,
  setForeignEncoding,
  setLocaleEncoding,
 )
import Network.Socket (
  Family (AF_UNIX),
  SockAddr (SockAddrUnix),
  Socket,
  SocketType (Stream),
  bind,
  close,
  connect,
  defaultProtocol,
  listen,
  maxListenQueue,
  socket,
  socketToHandle,
 )
import Options.Applicative (
  CommandFields,
  Mod,
  Parser,
  ParserInfo,
  argument,
  auto,
  command,
  eitherReader,
  execParser,
  failureCode,
  flag,
  flag',
  footerDoc,
  fullDesc,
  header,
  help,
  helper,
  info,
  long,
  many,
  metavar,
  option,
  progDesc,
  showDefault,
  showDefaultWith,
  simpleVersioner,
  strArgument,
  subparser,
  switch,
  value,
 )
import Options.Applicative.Help.Pretty qualified as Pretty
import Paths_agda_mcp (version)
import System.Directory (
  XdgDirectory (XdgCache),
  canonicalizePath,
  createDirectoryIfMissing,
  findExecutable,
  getCurrentDirectory,
  getFileSize,
  getModificationTime,
  getXdgDirectory,
  listDirectory,
  makeAbsolute,
  removeFile,
 )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.IO (
  BufferMode (..),
  Handle,
  IOMode (AppendMode, ReadWriteMode),
  hClose,
  hSetBuffering,
  hSetEncoding,
  mkTextEncoding,
  stderr,
  stdin,
  stdout,
  withFile,
 )
import System.IO.Error (isDoesNotExistError)
import System.Info (os)
import System.Process (
  CreateProcess (..),
  StdStream (UseHandle),
  createProcess,
  proc,
 )
import Text.Printf (printf)

import JSONRPC (JSONRPCErrorInfo (JSONRPCErrorInfo))

import AgdaMCP.Protocol (
  CaseSplitRequest (..),
  CaseSplitResponse,
  CheckRequest (..),
  CheckResponse,
  ComputeRequest (..),
  ComputeResponse,
  GiveItem (..),
  GiveItemAction (..),
  GiveRequest (..),
  GiveResponse,
  GoalRequest (..),
  GoalResponse,
  InferRequest (..),
  InferResponse,
  LoadId,
  LoadRequest (..),
  LoadResponse,
  StatusRequest (..),
  StatusResponse (..),
  StopRequest (..),
  TimedRequest (..),
  TimedResponse,
  Tool (..),
  caseSplitTool,
  checkExpressionHelp,
  checkTool,
  codecSchema,
  computeExpressionHelp,
  computeModeHelp,
  computeTool,
  defaultComputeMode,
  defaultNormalization,
  defaultTimeout,
  giveExpressionHelp,
  giveTool,
  goalHelp,
  goalTool,
  inferExpressionHelp,
  inferTool,
  loadArgumentsHelp,
  loadIdHelp,
  loadPathHelp,
  loadTool,
  normalizationHelp,
  parseComputeMode,
  parseGoalId,
  parseLoadId,
  parseNormalization,
  parseVariable,
  renderComputeMode,
  renderNormalization,
  scopeHelp,
  timeoutHelp,
 )
import AgdaMCP.Protocol.Client qualified as Client
import Data.Bool (bool)

main :: IO ()
main = do
  utf8 <- mkTextEncoding "UTF-8//ROUNDTRIP"
  setFileSystemEncoding utf8
  setForeignEncoding utf8
  setLocaleEncoding utf8
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]

  hSetBuffering stderr LineBuffering

  (output, outcome) <-
    (execParser parserInformation >>= runCommand)
      `catches` [ Handler $ \(DaemonError text) ->
                    -- No daemon could be found, started, or connected to.
                    pure (text, Unreachable)
                , Handler $ \(failure :: Client.TransportError) ->
                    -- Able to connect to the daemon, but communication broke
                    -- protocol.
                    pure
                      ( Text.pack (displayException failure)
                      , Unreachable
                      )
                , Handler $ \(Client.ProtocolError (JSONRPCErrorInfo code message _)) ->
                    -- The daemon answered with a protocol-level (JSON-RPC) error.
                    pure
                      ( daemonName
                          <> " refused the request: "
                          <> message
                          <> " (JSON-RPC error "
                          <> Text.pack (show code)
                          <> ")"
                      , Refused
                      )
                ]
  let destination = outcomeHandle outcome
  Text.IO.hPutStrLn destination $
    if destination == stderr then "agdai: " <> output else output
  exitWith $ outcomeExitCode outcome

runCommand :: Invocation -> IO (Text, Outcome)
runCommand (Invocation json command') =
  case command' of
    Load (TimedRequest timeout request) -> do
      daemon <- findProjectDaemon
      -- Our current working directory and the daemon's working directory are
      -- not going to be the same, so we need to make relative paths absolute to
      -- avoid basing relative paths from the wrong directory.
      path <- makeAbsolute $ loadPath request
      (,Success) . render (toolRender loadTool) json
        <$> withDaemon
          daemon
          (flip Client.load $ TimedRequest timeout request {loadPath = path})
    Give (TimedRequest timeout (loadId, input)) -> do
      daemon <- findProjectDaemon
      items <- case input of
        GiveInputItem item -> pure $ Right $ item :| []
        GiveInputStdin ->
          (>>= parseEither (parseJSONVia $ nonEmptyCodec codec)) . eitherDecodeStrict
            <$> ByteString.getContents
      case items of
        Left message ->
          pure
            ( "the gives on standard input are not valid: " <> Text.pack message
            , Usage
            )
        Right items' ->
          (,Success) . render (toolRender giveTool) json
            <$> withDaemon
              daemon
              (flip Client.give . TimedRequest timeout $ GiveRequest loadId items')
    Goal request -> do
      daemon <- findProjectDaemon
      (,Success) . render (toolRender goalTool) json
        <$> withDaemon daemon (flip Client.goal request)
    Check request -> do
      daemon <- findProjectDaemon
      (,Success) . render (toolRender checkTool) json
        <$> withDaemon daemon (flip Client.check request)
    Infer request -> do
      daemon <- findProjectDaemon
      (,Success) . render (toolRender inferTool) json
        <$> withDaemon daemon (flip Client.infer request)
    Compute request -> do
      daemon <- findProjectDaemon
      (,Success) . render (toolRender computeTool) json
        <$> withDaemon daemon (flip Client.compute request)
    CaseSplit request -> do
      daemon <- findProjectDaemon
      (,Success) . render (toolRender caseSplitTool) json
        <$> withDaemon daemon (flip Client.caseSplit request)
    Status -> do
      daemon <- findProjectDaemon
      response <- withRunningDaemon daemon (flip Client.status StatusRequest)
      let status =
            StatusOutput
              { statusOutputRoot = daemonRoot daemon
              , statusOutputPid = statusPid <$> response
              , statusOutputAgdaVersion = statusAgdaVersion <$> response
              }
      pure
        ( render renderStatusOutput json status
        , bool NoDaemon Success $ isJust response
        )
    Stop -> do
      daemon <- findProjectDaemon
      (,Success)
        . render renderStopOutput json
        . StopOutput (daemonRoot daemon)
        . isJust
        <$> withRunningDaemon daemon (flip Client.stop StopRequest)
    Schema subject ->
      pure (Text.Lazy.toStrict . encodeToLazyText $ subjectSchema subject, Success)
 where
  findProjectDaemon = locateDaemon =<< findProjectRoot =<< getCurrentDirectory

-- Command line parsing

-- "Envisioning the hereafter, listenin' to Steve Wonder"
data Invocation = Invocation
  { invocationJson :: Bool
  , invocationCommand :: Command
  }
  deriving (Eq, Show)

data Command
  = Load (TimedRequest LoadRequest)
  | Give (TimedRequest (LoadId, GiveInput))
  | Goal (TimedRequest GoalRequest)
  | Check (TimedRequest CheckRequest)
  | Infer (TimedRequest InferRequest)
  | Compute (TimedRequest ComputeRequest)
  | CaseSplit (TimedRequest CaseSplitRequest)
  | Status
  | Stop
  | Schema SchemaSubject
  deriving (Eq, Show)

data SchemaSubject
  = SchemaLoad
  | SchemaGive
  | SchemaGoal
  | SchemaCheck
  | SchemaInfer
  | SchemaCompute
  | SchemaCaseSplit
  | SchemaStatus
  | SchemaStop
  deriving (Eq, Show)

data GiveInput
  = GiveInputItem GiveItem
  | GiveInputStdin
  deriving (Eq, Show)

parserInformation :: ParserInfo Invocation
parserInformation =
  info
    ( helper
        <*> simpleVersioner ("agdai " <> showVersion version)
        <*> invocationParser
    )
    ( fullDesc
        <> header "agdai - use Agda interactively on the command line"
        <> footerDoc
          ( Just $
              Pretty.vsep
                [ "Output:"
                , Pretty.indent 2 . Pretty.fillSep . map Pretty.pretty $
                    Text.words
                      "By default, agdai prints plain text formatted similarly to the Agda Emacs interface. With --json, it prints a JSON object instead. The JSON Schemas for these objects can be viewed with `agdai schema <subcommand>`."
                , mempty
                , "Exit status:"
                , Pretty.indent 2 . Pretty.vsep $
                    map
                      ( \(code, text) ->
                          Pretty.pretty code
                            Pretty.<+> Pretty.align (Pretty.fillSep . map Pretty.pretty $ Text.words text)
                      )
                      [
                        ( outcomeInt Success
                        , "The response was received, regardless of the application-level outcome (e.g. load succeeded or load failed)." ::
                            Text
                        )
                      , (outcomeInt NoDaemon, "There is no daemon running for the project.")
                      ,
                        ( outcomeInt Usage
                        , "The command line did not parse, or no daemon could be found, started, or reached, or the daemon broke the JSON-RPC protocol."
                        )
                      , (outcomeInt Refused, "The daemon refused the request with a JSON-RPC error.")
                      ]
                ]
          )
        <> failureCode (outcomeInt Usage)
    )

invocationParser :: Parser Invocation
invocationParser =
  -- `--json` is accepted both before and after the subcommand.
  (\json (Invocation json' command') -> Invocation (json || json') command')
    <$> jsonSwitch
    <*> subparser
      ( metavar "SUBCOMMAND"
          <> toolSubcommand
            loadTool
            [ "agdai load src/Foo.agda"
            , "agdai load src/Foo.agda -- --safe --include-path=src"
            ]
            ( fmap Load . timedParser $
                LoadRequest
                  <$> strArgument (metavar "PATH" <> help (Text.unpack loadPathHelp))
                  <*> many
                    ( strArgument $
                        metavar "AGDA_ARGUMENTS..."
                          <> help (Text.unpack loadArgumentsHelp)
                    )
            )
          <> toolSubcommand
            giveTool
            [ "agdai give 0b7da0-6 0 'suc (m + n)'"
            , "agdai give 0b7da0-6 1 --refine suc"
            , "echo '[{\"goal\": 0, \"expression\": \"zero\"},"
            , "       {\"goal\": 1, \"action\": \"refine\", \"expression\": \"suc\"}]' |"
            , "  agdai give 0b7da0-6 --stdin"
            ]
            ( fmap Give . timedParser $
                (,)
                  <$> loadIdArgument
                  <*> ( flag'
                          GiveInputStdin
                          ( long "stdin"
                              <> help
                                "Read the goals to fill from standard input, as a JSON array of objects with a goal, an expression, and an optional action."
                          )
                          <|> fmap
                            GiveInputItem
                            ( GiveItem
                                <$> goalArgument
                                <*> flag
                                  GiveItemActionGive
                                  GiveItemActionRefine
                                  ( long "refine"
                                      <> help
                                        "Replace the goal with an expression that has new holes for any missing arguments."
                                  )
                                <*> strArgument
                                  ( metavar "EXPRESSION"
                                      <> help (Text.unpack giveExpressionHelp)
                                  )
                            )
                      )
            )
          <> toolSubcommand
            goalTool
            [ "agdai goal 0b7da0-6 0"
            , "agdai goal 0b7da0-6 0 --normalization normalized"
            ]
            ( fmap Goal . timedParser $
                GoalRequest
                  <$> loadIdArgument
                  <*> goalArgument
                  <*> normalizationOption
            )
          <> toolSubcommand
            checkTool
            [ "agdai check 0b7da0-6 0 'suc (m + n)'"
            , "agdai check 0b7da0-6 0 'suc (m + n)' --normalization normalized"
            ]
            ( fmap Check . timedParser $
                CheckRequest
                  <$> loadIdArgument
                  <*> goalArgument
                  <*> normalizationOption
                  <*> strArgument
                    ( metavar "EXPRESSION"
                        <> help (Text.unpack checkExpressionHelp)
                    )
            )
          <> toolSubcommand
            inferTool
            [ "agdai infer 0b7da0-6 '_+_'"
            , "agdai infer 0b7da0-6 'm + n' --goal 0"
            , "agdai infer 0b7da0-6 'm + n' --goal 0 --normalization normalized"
            ]
            ( fmap Infer . timedParser $
                InferRequest
                  <$> loadIdArgument
                  <*> scopeOption
                  <*> normalizationOption
                  <*> strArgument
                    ( metavar "EXPRESSION"
                        <> help (Text.unpack inferExpressionHelp)
                    )
            )
          <> toolSubcommand
            computeTool
            [ "agdai compute 0b7da0-6 '2 + 2'"
            , "agdai compute 0b7da0-6 'm + suc n' --goal 0"
            , "agdai compute 0b7da0-6 'm + suc n' --goal 0 --mode head"
            ]
            ( fmap Compute . timedParser $
                ComputeRequest
                  <$> loadIdArgument
                  <*> scopeOption
                  <*> option
                    (eitherReader $ parseComputeMode . Text.pack)
                    ( long "mode"
                        <> metavar "MODE"
                        <> value defaultComputeMode
                        <> showDefaultWith (Text.unpack . renderComputeMode)
                        <> help (Text.unpack computeModeHelp)
                    )
                  <*> strArgument
                    ( metavar "EXPRESSION"
                        <> help (Text.unpack computeExpressionHelp)
                    )
            )
          <> toolSubcommand
            caseSplitTool
            [ "agdai case-split 0b7da0-6 0 n"
            , "agdai case-split 0b7da0-6 0 m n"
            , "agdai case-split 0b7da0-6 0"
            ]
            ( fmap CaseSplit . timedParser $
                CaseSplitRequest
                  <$> loadIdArgument
                  <*> goalArgument
                  <*> many
                    ( argument
                        (eitherReader $ parseVariable . Text.pack)
                        ( metavar "VARIABLE..."
                            <> help
                              "A pattern variable to split on. With no variables, the clause's remaining arguments are introduced."
                        )
                    )
            )
          <> subcommand
            "status"
            "Report whether the daemon is running."
            Nothing
            (pure Status)
          <> subcommand
            "stop"
            "Ask the daemon to exit."
            Nothing
            (pure Stop)
          <> subcommand
            "schema"
            "Print the JSON Schema for the --json output of a subcommand."
            Nothing
            ( Schema
                <$> argument
                  (eitherReader parseSchemaSubject)
                  (metavar "SUBCOMMAND" <> help "The subcommand whose output to describe.")
            )
      )
 where
  subcommand ::
    String ->
    String ->
    Maybe Pretty.Doc ->
    Parser Command ->
    Mod CommandFields Invocation
  subcommand name summary footer parser =
    command name $
      info
        (helper <*> (Invocation <$> jsonSwitch <*> parser))
        (progDesc summary <> footerDoc footer)
  toolSubcommand ::
    Tool request response ->
    [Text] ->
    Parser Command ->
    Mod CommandFields Invocation
  toolSubcommand tool examples =
    subcommand
      (Text.unpack $ toolName tool)
      (Text.unpack $ toolSummary tool)
      ( Just . Pretty.vsep $
          [ Pretty.fillSep . map Pretty.pretty . Text.words $ toolDescription tool
          , mempty
          , "Examples:"
          , Pretty.indent 2 . Pretty.vsep $ map Pretty.pretty examples
          ]
      )
  timedParser :: Parser request -> Parser (TimedRequest request)
  timedParser request =
    TimedRequest
      <$> option
        auto
        ( long "timeout"
            <> metavar "SECONDS"
            <> value defaultTimeout
            <> showDefault
            <> help (Text.unpack timeoutHelp)
        )
      <*> request
  loadIdArgument =
    argument
      (eitherReader $ parseLoadId . Text.pack)
      (metavar "LOAD_ID" <> help (Text.unpack loadIdHelp))
  goalArgument =
    argument
      (eitherReader $ parseGoalId . Text.pack)
      (metavar "GOAL" <> help (Text.unpack goalHelp))
  scopeOption =
    optional $
      option
        (eitherReader $ parseGoalId . Text.pack)
        (long "goal" <> metavar "GOAL" <> help (Text.unpack scopeHelp))
  normalizationOption =
    option
      (eitherReader $ parseNormalization . Text.pack)
      ( long "normalization"
          <> metavar "NORMALIZATION"
          <> value defaultNormalization
          <> showDefaultWith (Text.unpack . renderNormalization)
          <> help (Text.unpack normalizationHelp)
      )
  jsonSwitch =
    switch $
      long "json"
        <> help "Print the output as JSON"

parseSchemaSubject :: String -> Either String SchemaSubject
parseSchemaSubject "load" = Right SchemaLoad
parseSchemaSubject "give" = Right SchemaGive
parseSchemaSubject "goal" = Right SchemaGoal
parseSchemaSubject "check" = Right SchemaCheck
parseSchemaSubject "infer" = Right SchemaInfer
parseSchemaSubject "compute" = Right SchemaCompute
parseSchemaSubject "case-split" = Right SchemaCaseSplit
parseSchemaSubject "status" = Right SchemaStatus
parseSchemaSubject "stop" = Right SchemaStop
parseSchemaSubject name = Left $ "no subcommand named " <> name <> " has JSON output"

subjectSchema :: SchemaSubject -> Object
subjectSchema SchemaLoad = codecSchema @(TimedResponse LoadResponse)
subjectSchema SchemaGive = codecSchema @(TimedResponse GiveResponse)
subjectSchema SchemaGoal = codecSchema @(TimedResponse GoalResponse)
subjectSchema SchemaCheck = codecSchema @(TimedResponse CheckResponse)
subjectSchema SchemaInfer = codecSchema @(TimedResponse InferResponse)
subjectSchema SchemaCompute = codecSchema @(TimedResponse ComputeResponse)
subjectSchema SchemaCaseSplit = codecSchema @(TimedResponse CaseSplitResponse)
subjectSchema SchemaStatus = codecSchema @StatusOutput
subjectSchema SchemaStop = codecSchema @StopOutput

-- Output

data Outcome
  = Success
  | -- | @status@ found no daemon serving the project.
    NoDaemon
  | -- | The command line arguments did not parse.
    Usage
  | -- | No daemon could be found, started, or connected to.
    Unreachable
  | -- | The daemon answered with a JSON-RPC error.
    Refused
  deriving (Eq, Show)

outcomeInt :: Outcome -> Int
outcomeInt Success = 0
outcomeInt NoDaemon = 1
outcomeInt Usage = 2
outcomeInt Unreachable = 2
outcomeInt Refused = 3

outcomeExitCode :: Outcome -> ExitCode
outcomeExitCode Success = ExitSuccess
outcomeExitCode outcome = ExitFailure $ outcomeInt outcome

outcomeHandle :: Outcome -> Handle
outcomeHandle Success = stdout
outcomeHandle NoDaemon = stdout
outcomeHandle Usage = stderr
outcomeHandle Unreachable = stderr
outcomeHandle Refused = stderr

data StatusOutput = StatusOutput
  { statusOutputRoot :: FilePath
  , statusOutputPid :: Maybe Int
  , statusOutputAgdaVersion :: Maybe Text
  }
  deriving (Eq, Show)

data StopOutput = StopOutput
  { stopOutputRoot :: FilePath
  , stopOutputStopping :: Bool
  }
  deriving (Eq, Show)

instance HasCodec StatusOutput where
  codec =
    object "StatusOutput" $
      StatusOutput
        <$> requiredField "root" "The project root." .= statusOutputRoot
        <*> requiredField "pid" "The serving daemon's process ID if the daemon was found."
          .= statusOutputPid
        <*> requiredField
          "agda_version"
          "The serving daemon's Agda version if the daemon was found."
          .= statusOutputAgdaVersion

instance HasCodec StopOutput where
  codec =
    object "StopOutput" $
      StopOutput
        <$> requiredField "root" "The project root." .= stopOutputRoot
        <*> requiredField "stopping" "Whether a daemon was asked to stop."
          .= stopOutputStopping

render :: (HasCodec response) => (response -> Text) -> Bool -> response -> Text
render renderText =
  bool renderText (Text.Lazy.toStrict . encodeToLazyText . toJSONViaCodec)

renderStatusOutput :: StatusOutput -> Text
renderStatusOutput (StatusOutput root (Just pid) (Just agdaVersion)) =
  daemonName
    <> " is serving "
    <> Text.pack root
    <> " (pid "
    <> Text.pack (show pid)
    <> ", Agda "
    <> agdaVersion
    <> ")"
renderStatusOutput (StatusOutput root _ _) = renderNoDaemon root

renderStopOutput :: StopOutput -> Text
renderStopOutput (StopOutput root stopping)
  | stopping =
      "stopping the " <> daemonName <> " serving " <> Text.pack root
  | otherwise = renderNoDaemon root

renderNoDaemon :: FilePath -> Text
renderNoDaemon root = "no " <> daemonName <> " is serving " <> Text.pack root

-- Daemon

-- | Run an action against the daemon, starting one if none is listening.
withDaemon :: Daemon -> (Handle -> IO a) -> IO a
withDaemon daemon body = do
  createDirectoryIfMissing True $ daemonDirectory daemon
  bracket (connectOrSpawn daemon) hClose body

{- | Run an action on a fresh connection to the daemon if one is listening, and
return @Nothing@ without starting one otherwise.
-}
withRunningDaemon :: Daemon -> (Handle -> IO a) -> IO (Maybe a)
withRunningDaemon daemon body =
  bracket (tryConnect daemon) (mapM_ hClose) $ traverse body

locateDaemon :: FilePath -> IO Daemon
locateDaemon root = do
  executable <-
    findExecutable (Text.unpack daemonName)
      >>= maybe
        (throwIO $ DaemonError $ daemonName <> " is not on PATH")
        pure
  directory <- findDaemonDirectory root =<< identifyBuild executable
  let socketPath = directory </> socketFile
  size <- ByteString.length <$> fileSystemBytes socketPath
  when (size >= socketPathLimit) $
    throwIO $
      DaemonError $
        "the socket path "
          <> Text.pack socketPath
          <> " is "
          <> Text.pack (show size)
          <> " bytes, and a Unix socket's path must be shorter than "
          <> Text.pack (show socketPathLimit)
          <> "; set XDG_RUNTIME_DIR to a shorter directory"
  pure
    Daemon
      { daemonRoot = root
      , daemonExecutable = executable
      , daemonDirectory = directory
      }

daemonName :: Text
daemonName = "agdai-daemon"

logFile :: FilePath
logFile = "log"

spawnLockFile :: FilePath
spawnLockFile = "spawn.lock"

socketFile :: FilePath
socketFile = "socket"

-- | No daemon could be found, started, or connected to.
newtype DaemonError = DaemonError Text
  deriving (Show)

instance Exception DaemonError

data Daemon = Daemon
  { daemonRoot :: FilePath
  , daemonExecutable :: FilePath
  , daemonDirectory :: FilePath
  }

{- |
 * Try to connect
 * Failing that, take the spawn lock and try to connect again (since the lock's
   previous holder may have started a daemon)
 * Still failing, start a daemon
-}
connectOrSpawn :: Daemon -> IO Handle
connectOrSpawn daemon =
  tryConnect daemon
    >>= maybe
      ( withFileLock (daemonDirectory daemon </> spawnLockFile) Exclusive $
          const $
            tryConnect daemon >>= maybe (startDaemon daemon) pure
      )
      pure

tryConnect :: Daemon -> IO (Maybe Handle)
tryConnect daemon =
  either (const Nothing) Just
    <$> tryJust
      (guard . noDaemon)
      (openConnection $ daemonDirectory daemon </> socketFile)

openConnection :: FilePath -> IO Handle
openConnection path =
  handle
    ( \(exception :: IOException) ->
        if noDaemon exception
          then throwIO exception
          else
            throwIO $
              DaemonError $
                "could not connect to "
                  <> Text.pack path
                  <> ": "
                  <> Text.pack (displayException exception)
    )
    $ bracketOnError (socket AF_UNIX Stream defaultProtocol) close
    $ \connection ->
      (connect connection $ SockAddrUnix path)
        *> socketToHandle connection ReadWriteMode

noDaemon :: IOException -> Bool
noDaemon = isDoesNotExistError

startDaemon :: Daemon -> IO Handle
startDaemon daemon = do
  let path = daemonDirectory daemon </> socketFile
  catchJust (guard . isDoesNotExistError) (removeFile path) (const $ pure ())
  listener <- listenOn path
  bracketOnError (openConnection path) hClose $ \connection -> do
    inherited <- socketToHandle listener ReadWriteMode
    void $
      withFile (daemonDirectory daemon </> logFile) AppendMode $ \logHandle ->
        createProcess
          (proc (daemonExecutable daemon) ["--root", daemonRoot daemon])
            { cwd = Just $ daemonRoot daemon
            , new_session = True
            , std_in = UseHandle inherited
            , std_out = UseHandle logHandle
            , std_err = UseHandle logHandle
            , close_fds = True
            }
    pure connection

listenOn :: FilePath -> IO Socket
listenOn path = do
  bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \listener -> do
    bind listener $ SockAddrUnix path
    listen listener maxListenQueue
    pure listener

-- Paths

{- | Find the project root, which is marked by a @.agda-lib@ file, walking up
from @directory@. When the filesystem root or a directory that cannot be read is
reached, return @directory@ canonicalized.
-}
findProjectRoot :: FilePath -> IO FilePath
findProjectRoot directory = do
  start <- canonicalizePath directory
  let walk candidate = do
        entries <- try $ listDirectory candidate
        case entries of
          Left (_ :: IOException) -> pure start
          Right names
            | any ((== ".agda-lib") . takeExtension) names -> pure candidate
            | parent == candidate -> pure start
            | otherwise -> walk parent
           where
            parent = takeDirectory candidate
  walk start

data BuildIdentity = BuildIdentity
  { buildExecutable :: FilePath
  , buildSize :: Integer
  , buildModified :: Integer
  -- ^ Modification time as POSIX seconds.
  }
  deriving (Eq, Show)

identifyBuild :: FilePath -> IO BuildIdentity
identifyBuild executable = do
  size <- getFileSize executable
  modified <- getModificationTime executable
  pure
    BuildIdentity
      { buildExecutable = executable
      , buildSize = size
      , buildModified = floor $ utcTimeToPOSIXSeconds modified
      }

findDaemonDirectory :: FilePath -> BuildIdentity -> IO FilePath
findDaemonDirectory root build = do
  digest <-
    SHA256.hash . ByteString.intercalate "\0"
      <$> traverse
        fileSystemBytes
        [ root
        , buildExecutable build
        , show $ buildSize build
        , show $ buildModified build
        ]
  let name = concatMap (printf "%02x") $ ByteString.unpack $ ByteString.take 8 digest
  (</> name) <$> findRuntimeDirectory

findRuntimeDirectory :: IO FilePath
findRuntimeDirectory = do
  runtimeMaybe <- lookupEnv "XDG_RUNTIME_DIR"
  case runtimeMaybe of
    Just runtime | not (null runtime) -> pure $ runtime </> "agdai"
    _ -> getXdgDirectory XdgCache "agdai"

-- Helpers

-- | A path as the bytes the operating system sees.
fileSystemBytes :: FilePath -> IO ByteString
fileSystemBytes path = do
  encoding <- getFileSystemEncoding
  GHC.Foreign.withCStringLen encoding path ByteString.packCStringLen

-- | The size of @sun_path@, which holds the path and its terminating NUL.
socketPathLimit :: Int
socketPathLimit = if os == "linux" then 108 else 104

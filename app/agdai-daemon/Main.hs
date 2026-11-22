{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_)
import Control.Concurrent.MVar (
  MVar,
  newEmptyMVar,
  newMVar,
  takeMVar,
  tryPutMVar,
  withMVar,
 )
import Control.Concurrent.STM (
  atomically,
  modifyTVar',
  newTVarIO,
  readTVar,
  writeTVar,
 )
import Control.Exception (
  Exception,
  IOException,
  bracket_,
  catch,
  catchJust,
  finally,
  throwIO,
  try,
 )
import Control.Monad (guard, void)
import Data.IORef (IORef, newIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import GHC.Clock (getMonotonicTime)
import GHC.IO.Encoding (
  setFileSystemEncoding,
  setForeignEncoding,
  setLocaleEncoding,
 )
import Network.Socket (
  SockAddr (SockAddrUnix),
  Socket,
  close,
  getSocketName,
  mkSocket,
  setNonBlockIfNeeded,
  withFdSocket,
 )
import Options.Applicative (
  Parser,
  ParserInfo,
  execParser,
  forwardOptions,
  help,
  helper,
  info,
  long,
  many,
  metavar,
  progDesc,
  strArgument,
  strOption,
 )
import System.Directory (removeFile)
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
import System.IO.Error (isDoesNotExistError)
import System.Posix.Process (getProcessID)

import AgdaMCP.Interaction (newInteractionState)
import AgdaMCP.Protocol (
  Method (..),
  StatusResponse (..),
  StopResponse (..),
 )
import AgdaMCP.Protocol.Server qualified as Server
import AgdaMCP.Tools qualified as Tools

main :: IO ()
main = do
  utf8 <- mkTextEncoding "UTF-8//ROUNDTRIP"
  setFileSystemEncoding utf8
  setForeignEncoding utf8
  setLocaleEncoding utf8
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]

  hSetBuffering stderr LineBuffering

  options <- execParser parserInformation
  run options `catch` \(StartupError message) -> do
    Text.IO.hPutStrLn stderr $ "agdai-daemon: " <> message
    exitFailure

run :: Options -> IO ()
run options = do
  (listener, path) <- inheritListener
  -- TODO (later): Placeholder for when we'll actually need the
  -- interaction-layer state
  void $
    newInteractionState (map Text.pack $ optionsAgdaArguments options)
      >>= either (throwIO . StartupError) pure
  daemon <- newDaemon $ optionsRoot options
  (Layer idle, waitIdle) <- idleShutdown idleTimeout
  Server.serve
    listener
    (idle $ handler daemon)
    (race_ waitIdle (takeMVar $ daemonStop daemon) >> removeFileIfExists path)
    `finally` close listener

handler :: Daemon -> Server.Handler
handler daemon method request = case method of
  Stop -> StopResponse <$ tryPutMVar (daemonStop daemon) ()
  Status -> do
    pid <- getProcessID
    pure
      StatusResponse
        { statusRoot = daemonRoot daemon
        , statusPid = fromIntegral pid
        }
  CounterGet -> withToolLock $ Tools.counterGet (daemonCounter daemon) request
  CounterIncrement ->
    withToolLock $ Tools.counterIncrement (daemonCounter daemon) request
 where
  withToolLock :: IO a -> IO a
  withToolLock = withMVar (daemonToolLock daemon) . const

-- Command line parsing

data Options = Options
  { optionsRoot :: FilePath
  , optionsAgdaArguments :: [String]
  }
  deriving (Eq, Show)

parserInformation :: ParserInfo Options
parserInformation =
  info
    (helper <*> optionsParser)
    ( forwardOptions
        <> progDesc
          -- TODO(jackson): Write a better help doc
          "Serve one project's Agda requests on the listening Unix socket given as stdin. Clients start this themselves; arguments other than the options below are Agda's, and every load starts from them."
    )

optionsParser :: Parser Options
optionsParser =
  Options
    <$> strOption (long "root" <> metavar "DIRECTORY" <> help "the project root")
    <*> many (strArgument (metavar "AGDA-ARGUMENT..."))

-- Startup

newtype StartupError = StartupError Text
  deriving (Show)

instance Exception StartupError

{- | Ensure that stdin is a listening socket handed to us by @agdai@, and then
return that socket and the path it is bound to.
-}
inheritListener :: IO (Socket, FilePath)
inheritListener = do
  listener <- mkSocket 0
  name <- try $ getSocketName listener
  case name of
    Right (SockAddrUnix path) -> do
      -- Only set O_NONBLOCK if we know stdin is definitely a socket. It is
      -- possible the user starts agdai-daemon themselves in their shell, and if
      -- we set O_NONBLOCK on stdin in that case then we'll be setting it on
      -- their shell, and their shell will break after running our command.
      withFdSocket listener setNonBlockIfNeeded
      pure (listener, path)
    Right _ -> throwIO notASocket
    Left (_ :: IOException) -> throwIO notASocket
 where
  notASocket = StartupError "expected a listening Unix socket as stdin"

data Daemon = Daemon
  { daemonRoot :: FilePath
  , daemonStop :: MVar ()
  -- ^ Signal to shut down.
  , -- TODO: Not the final state management: with load, the lock and the state
    -- will probably become one MVar the tools run against.
    daemonToolLock :: MVar ()
  -- ^ Lock held by the current tool call to ensure only one runs at a given time.
  , daemonCounter :: IORef Int
  }

newDaemon :: FilePath -> IO Daemon
newDaemon root = Daemon root <$> newEmptyMVar <*> newMVar () <*> newIORef 0

-- Idle shutdown

-- | Handler middleware, following the Rust tower library's @Layer@.
newtype Layer = Layer (Server.Handler -> Server.Handler)

{- | The number of seconds after which, without a tool call, the daemon will
exit.
-}
idleTimeout :: Int
idleTimeout = 30 * 60

{- | A layer that records each tool call, and an action that returns once no
tool call has run for the timeout (which is given in seconds). The @status@ and
@stop@ methods are not recorded, mostly so that polling @status@ does not keep
the daemon alive.
-}
idleShutdown :: Int -> IO (Layer, IO ())
idleShutdown timeout = do
  running <- newTVarIO (0 :: Int)
  latest <- newTVarIO =<< getMonotonicTime
  let enter = atomically $ modifyTVar' running (+ 1)
      leave = do
        now <- getMonotonicTime
        atomically $ do
          modifyTVar' running (subtract 1)
          writeTVar latest now
      layer = Layer $ \inner method request ->
        if doesCount method
          then bracket_ enter leave $ inner method request
          else inner method request
      -- The clock is read again after every sleep, so a call that arrives
      -- while sleeping pushes the deadline out.
      waitIdle = do
        now <- getMonotonicTime
        (calls, end) <- atomically $ (,) <$> readTVar running <*> readTVar latest
        let deadline = end + fromIntegral timeout
        if calls == 0 && now >= deadline
          then pure ()
          else do
            threadDelay $ max 100000 $ ceiling $ (deadline - now) * 1000000
            waitIdle
  pure (layer, waitIdle)
 where
  doesCount :: Method request response -> Bool
  doesCount Stop = False
  doesCount Status = False
  doesCount CounterGet = True
  doesCount CounterIncrement = True

-- Helpers

removeFileIfExists :: FilePath -> IO ()
removeFileIfExists path =
  catchJust (guard . isDoesNotExistError) (removeFile path) (const $ pure ())

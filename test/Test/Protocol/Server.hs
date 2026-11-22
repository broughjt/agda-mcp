{-# LANGUAGE OverloadedStrings #-}

-- | The serve loop, run in-process on a temporary socket.
module Test.Protocol.Server (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (
  Async,
  forConcurrently_,
  poll,
  race,
  wait,
  waitCatch,
  withAsync,
 )
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (
  atomically,
  modifyTVar',
  newTVarIO,
  readTVar,
  readTVarIO,
  writeTVar,
 )
import Control.Exception (bracket, bracket_, try)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import System.Directory (doesFileExist)
import System.FileLock (SharedExclusive (..), tryLockFile, unlockFile)
import System.IO (Handle, hClose)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Process (getProcessID)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import AgdaMCP.Protocol (
  BuildIdentity (..),
  HelloRequest (..),
  HelloResponse (..),
  Status (..),
  Stopping (..),
  protocolVersion,
  receive,
  send,
 )
import AgdaMCP.Protocol.Client (hello, openConnection, request, status, stop)
import AgdaMCP.Protocol.Paths (Paths (..), pathsIn)
import AgdaMCP.Protocol.Server (AlreadyServed (..), Server (..), serve)

tests :: TestTree
tests =
  testGroup
    "Server"
    [ testCase "a request is answered by the handler" $
        withServer 60 (pure . wrap) $ \running -> do
          answered <- call running (Aeson.String "ping")
          answered @?= wrap (Aeson.String "ping")
    , testCase "another build's hello is refused with the server's build" $
        withServer 60 pure $ \running ->
          withConnection running $ \connection -> do
            reply <- hello connection thisBuild {buildSize = 1}
            reply @?= Just (BuildMismatch thisBuild)
            after <- receive connection :: IO (Maybe Value)
            after @?= Nothing
    , testCase "another protocol version's hello is refused with the server's" $
        withServer 60 pure $ \running ->
          withConnection running $ \connection -> do
            send connection $ HelloBuild (protocolVersion + 1) thisBuild
            reply <- receive connection
            reply @?= Just (ProtocolMismatch protocolVersion)
            after <- receive connection :: IO (Maybe Value)
            after @?= Nothing
    , testCase "status names the root, the process and the build" $
        withServer 60 pure $ \running -> do
          pid <- getProcessID
          answered <- withConnection running status
          answered @?= Status root (fromIntegral pid) thisBuild
    , testCase "stop finishes the server and cleans up its files" $
        withServer 60 pure $ \running -> do
          answered <- withConnection running stop
          answered @?= Stopping
          finished <- timeout (seconds 10) (wait $ runningThread running)
          finished @?= Just ()
          socketLeft <- doesFileExist (socketPath $ runningPaths running)
          socketLeft @?= False
          lock <- tryLockFile (daemonLockPath $ runningPaths running) Exclusive
          case lock of
            Nothing -> assertFailure "the daemon lock is still held"
            Just held -> unlockFile held
    , testCase "a client that vanishes mid-request does not take the server with it" $ do
        handled <- newEmptyMVar
        withServer 60 (\body -> body <$ putMVar handled ()) $ \running -> do
          withConnection running $ \connection -> do
            reply <- hello connection thisBuild
            reply @?= Just HelloOk
            send connection (Aeson.String "ping")
          settled <- timeout (seconds 10) $ takeMVar handled
          settled @?= Just ()
          alive <- poll (runningThread running)
          assertBool "the server exited" (maybe True (const False) alive)
          again <- call running (Aeson.String "ping")
          again @?= Aeson.String "ping"
    , testCase "an idle server exits by itself" $
        withServer 1 pure $ \running -> do
          finished <- timeout (seconds 10) (wait $ runningThread running)
          finished @?= Just ()
    , testCase "no two requests are handled at once" $ do
        active <- newTVarIO (0 :: Int)
        most <- newTVarIO (0 :: Int)
        let enter = atomically $ do
              now <- (+ 1) <$> readTVar active
              writeTVar active now
              modifyTVar' most (max now)
            leave = atomically $ modifyTVar' active (subtract 1)
            handler body = bracket_ enter leave $ body <$ threadDelay 50000
        withServer 60 handler $ \running ->
          forConcurrently_ [1 .. 4 :: Int] $ \n ->
            call running (Aeson.toJSON n)
        readTVarIO most >>= (@?= 1)
    , testCase "status is answered while a request is being handled" $ do
        release <- newEmptyMVar
        withServer 60 (\body -> body <$ takeMVar release) $ \running ->
          withAsync (call running (Aeson.String "slow")) $ \slow -> do
            answered <- timeout (seconds 10) $ withConnection running status
            statusRoot <$> answered @?= Just root
            putMVar release ()
            finished <- timeout (seconds 10) $ wait slow
            finished @?= Just (Aeson.String "slow")
    , testCase "a second server on the same paths refuses to start" $
        withServer 60 pure $ \running -> do
          second <- try $ serve $ server (runningPaths running) 60 pure (pure ())
          case second of
            Left (AlreadyServed served) -> served @?= root
            Right () -> assertFailure "the second server ran"
    ]
 where
  wrap body = Aeson.object ["echo" Aeson..= body]

data Running = Running
  { runningPaths :: Paths
  , runningThread :: Async ()
  }

root :: FilePath
root = "/work/proj"

-- | The build the test server runs as; any other build is a mismatch.
thisBuild :: BuildIdentity
thisBuild =
  BuildIdentity
    { buildExecutable = "/test/agda-mcp-daemon"
    , buildSize = 100
    , buildModified = 1
    }

server :: Paths -> Int -> (Value -> IO Value) -> IO () -> Server
server paths idleTimeout handler ready =
  Server
    { serverRoot = root
    , serverPaths = paths
    , serverBuild = thisBuild
    , serverIdleTimeout = idleTimeout
    , serverReady = ready
    , serverHandler = handler
    }

{- | Serve on a socket under a temporary directory, hand the server to the
action once readiness has been signalled, and cancel it on the way out.
-}
withServer :: Int -> (Value -> IO Value) -> (Running -> IO a) -> IO a
withServer idleTimeout handler k =
  withSystemTempDirectory "agda-mcp-server" $ \directory -> do
    let paths = pathsIn directory
    ready <- newEmptyMVar
    withAsync (serve $ server paths idleTimeout handler (putMVar ready ())) $
      \thread -> do
        started <- race (waitCatch thread) (takeMVar ready)
        case started of
          Left outcome ->
            assertFailure $ "the server exited before readiness: " <> show outcome
          Right () -> pure ()
        k Running {runningPaths = paths, runningThread = thread}

withConnection :: Running -> (Handle -> IO a) -> IO a
withConnection running = bracket (openConnection $ runningPaths running) hClose

-- | One request over one connection, as a client of the same build.
call :: Running -> Value -> IO Value
call running body =
  withConnection running $ \connection -> do
    reply <- hello connection thisBuild
    reply @?= Just HelloOk
    request connection body

seconds :: Int -> Int
seconds = (* 1000000)

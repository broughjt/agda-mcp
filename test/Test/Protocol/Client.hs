{-# LANGUAGE OverloadedStrings #-}

{- | The connect protocol, against the real daemon executable in a temporary
directory.
-}
module Test.Protocol.Client (tests) where

import Control.Exception (finally)
import Control.Monad (void)
import Data.Aeson qualified as Aeson
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Directory (canonicalizePath, findExecutable)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import AgdaMCP.Protocol (
  BuildIdentity (..),
  Status (..),
  daemonName,
  identifyBuild,
 )
import AgdaMCP.Protocol.Client (
  Daemon (..),
  request,
  status,
  stop,
  withDaemon,
  withRunning,
 )

tests :: TestTree
tests =
  testGroup
    "Client"
    [ testCase "the first request starts a daemon, which answers" $
        withDaemonIn $ \daemon notices -> do
          answered <- withDaemon daemon (`request` Aeson.String "ping")
          answered
            @?= Aeson.object
              [ "kind" Aeson..= Aeson.String "unknown_request"
              , "message" Aeson..= Aeson.String "unknown request"
              ]
          running <- withRunning (daemonDirectory daemon) status
          statusRoot <$> running @?= Just (daemonRoot daemon)
          statusBuild <$> running @?= Just (daemonBuild daemon)
          started <- notices
          assertStarted (daemonRoot daemon) started
    , testCase "a second request reuses the daemon" $
        withDaemonIn $ \daemon notices -> do
          first <- pidAfterRequest daemon
          second <- pidAfterRequest daemon
          second @?= first
          said <- notices
          length said @?= 1
    , testCase "a daemon of another build is replaced" $
        withDaemonIn $ \daemon notices -> do
          let build = daemonBuild daemon
              rebuilt = daemon {daemonBuild = build {buildSize = buildSize build + 1}}
          first <- pidAfterRequest daemon
          second <- pidAfterRequest rebuilt
          assertBool "the same daemon answered" (second /= first)
          running <- withRunning (daemonDirectory daemon) status
          statusBuild <$> running @?= Just (daemonBuild rebuilt)
          said <- notices
          length said @?= 3
    , testCase "nothing is running before the first request" $
        withDaemonIn $ \daemon _ -> do
          running <- withRunning (daemonDirectory daemon) status
          running @?= Nothing
    ]

{- | A daemon addressed in a temporary directory, with a temporary project
root, and the notices the client gave about it so far. Whatever daemon is left
running is stopped on the way out.
-}
withDaemonIn :: (Daemon -> IO [Text] -> IO a) -> IO a
withDaemonIn k =
  withSystemTempDirectory "agda-mcp-client" $ \temporary -> do
    directory <- canonicalizePath temporary
    executable <-
      findExecutable daemonName
        >>= maybe (assertFailure $ daemonName <> " is not on PATH") pure
    build <- identifyBuild executable
    said <- newIORef []
    let daemon =
          Daemon
            { daemonRoot = directory
            , daemonDirectory = directory </> "daemon"
            , daemonExecutable = executable
            , daemonBuild = build
            , daemonIdleTimeout = 60
            , daemonNotice = \notice -> modifyIORef said (<> [notice])
            }
    k daemon (readIORef said)
      `finally` void (withRunning (daemonDirectory daemon) stop)

pidAfterRequest :: Daemon -> IO Int
pidAfterRequest daemon = do
  _ <- withDaemon daemon (`request` Aeson.String "ping")
  running <- withRunning (daemonDirectory daemon) status
  maybe (assertFailure "no daemon is running") (pure . statusPid) running

assertStarted :: FilePath -> [Text] -> IO ()
assertStarted root notices = case notices of
  [notice] ->
    assertBool (show notice) $
      ("started " <> Text.pack daemonName <> " for " <> Text.pack root)
        `Text.isPrefixOf` notice
  _ -> assertFailure $ "expected one notice, but got " <> show notices

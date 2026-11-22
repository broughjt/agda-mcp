{-# LANGUAGE OverloadedStrings #-}

module Test.Protocol (tests) where

import Data.Aeson (FromJSON, ToJSON, Value)
import Data.Aeson qualified as Aeson
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

import AgdaMCP.Protocol (
  BuildIdentity (..),
  Control (..),
  HelloRequest (..),
  HelloResponse (..),
  Status (..),
  Stopping (..),
 )
import Test.Protocol.Client qualified as Client
import Test.Protocol.Paths qualified as Paths
import Test.Protocol.Server qualified as Server

tests :: TestTree
tests =
  testGroup "Protocol" [wireTests, Paths.tests, Server.tests, Client.tests]

wireTests :: TestTree
wireTests =
  testGroup
    "wire"
    [ testCase "a build identity is an object of its three fields" $
        encodesTo
          build
          ( Aeson.object
              [ "executable" Aeson..= ("/nix/store/abc/bin/agda-mcp-daemon" :: String)
              , "size" Aeson..= (123456 :: Integer)
              , "modified" Aeson..= (1 :: Integer)
              ]
          )
    , testCase "a hello carries the protocol version and the build" $
        encodesTo
          (HelloBuild 1 build)
          ( Aeson.object
              [ "protocol" Aeson..= (1 :: Int)
              , "build" Aeson..= Aeson.toJSON build
              ]
          )
    , testCase "a stop control" $
        encodesTo
          (HelloControl ControlStop)
          (Aeson.object ["control" Aeson..= ("stop" :: String)])
    , testCase "a status control" $
        encodesTo
          (HelloControl ControlStatus)
          (Aeson.object ["control" Aeson..= ("status" :: String)])
    , testCase "an accepted hello" $
        encodesTo HelloOk (Aeson.object ["hello" Aeson..= ("ok" :: String)])
    , testCase "a build mismatch names the daemon's build" $
        encodesTo
          (BuildMismatch build)
          ( Aeson.object
              [ "hello" Aeson..= ("build_mismatch" :: String)
              , "daemon" Aeson..= Aeson.toJSON build
              ]
          )
    , testCase "a protocol mismatch names the daemon's version" $
        encodesTo
          (ProtocolMismatch 2)
          ( Aeson.object
              [ "hello" Aeson..= ("protocol_mismatch" :: String)
              , "daemon" Aeson..= (2 :: Int)
              ]
          )
    , testCase "the answer to stop" $
        encodesTo
          Stopping
          (Aeson.object ["control" Aeson..= ("stopping" :: String)])
    , testCase "the answer to status" $
        encodesTo
          (Status "/work/proj" 4242 build)
          ( Aeson.object
              [ "root" Aeson..= ("/work/proj" :: String)
              , "pid" Aeson..= (4242 :: Int)
              , "build" Aeson..= Aeson.toJSON build
              ]
          )
    ]

build :: BuildIdentity
build =
  BuildIdentity
    { buildExecutable = "/nix/store/abc/bin/agda-mcp-daemon"
    , buildSize = 123456
    , buildModified = 1
    }

-- | The value encodes to exactly this JSON, and decodes back from it.
encodesTo :: (ToJSON a, FromJSON a, Eq a, Show a) => a -> Value -> Assertion
encodesTo value expected = do
  Aeson.toJSON value @?= expected
  Aeson.fromJSON expected @?= Aeson.Success value

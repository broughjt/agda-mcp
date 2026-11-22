{-# LANGUAGE OverloadedStrings #-}

module Test.CLI (tests) where

import Data.Aeson qualified as Aeson
import Data.Text qualified as Text
import System.Exit (ExitCode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import AgdaMCP.CLI (
  Command (..),
  Exit (..),
  Invocation (..),
  Outcome (..),
  Stream (..),
  defaultIdleTimeout,
  helped,
  parseCommandLine,
  plumbing,
  rejected,
 )

tests :: TestTree
tests =
  testGroup
    "CLI"
    [ testCase "no verb is rejected" $
        expectRejected $
          parseCommandLine []
    , testCase "status" $
        parseCommandLine ["status"] @?= parsed defaultIdleTimeout Status
    , testCase "stop" $
        parseCommandLine ["stop"] @?= parsed defaultIdleTimeout Stop
    , testCase "request takes a JSON value" $
        parseCommandLine ["request", "{\"a\": 1}"]
          @?= parsed
            defaultIdleTimeout
            (Request $ Aeson.object ["a" Aeson..= (1 :: Int)])
    , testCase "request rejects what is not JSON" $
        expectRejected $
          parseCommandLine ["request", "{"]
    , testCase "the idle timeout takes a unit" $
        parseCommandLine ["--idle-timeout", "90m", "status"]
          @?= parsed 5400 Status
    , testCase "an idle timeout without a unit is rejected" $
        expectRejected $
          parseCommandLine ["--idle-timeout", "90", "status"]
    , testCase "a global flag after the verb is rejected" $
        expectRejected $
          parseCommandLine ["status", "--idle-timeout", "90m"]
    , testCase "--help is help, not a rejection" $
        case parseCommandLine ["--help"] of
          Helped text ->
            assertBool "the help names the verbs" $ "status" `Text.isInfixOf` text
          other -> assertFailure $ "expected help, but got " <> show other
    , testCase "help goes to stdout with exit 0" $
        helped "text" @?= Exit "text" Stdout ExitSuccess
    , testCase "a rejection goes to stderr with exit 1" $
        rejected "text" @?= Exit "text" Stderr (ExitFailure 1)
    , testCase "a plumbing failure goes to stderr with exit 2" $
        plumbing "text" @?= Exit "text" Stderr (ExitFailure 2)
    ]
 where
  parsed idleTimeout = Parsed . Invocation idleTimeout
  expectRejected outcome = case outcome of
    Rejected _ -> pure ()
    other -> assertFailure $ "expected a rejection, but got " <> show other

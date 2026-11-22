module Test.Daemon (tests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import AgdaMCP.Daemon (Options (..), parseOptions)
import AgdaMCP.Protocol (BuildIdentity (..))

tests :: TestTree
tests =
  testGroup
    "Daemon"
    [ testCase "the daemon's own options" $
        parseOptions own @?= Right (options [])
    , testCase "every other argument is Agda's, in order" $
        parseOptions (["--library-file=/x/libraries"] <> own <> ["--safe", "-i", "src"])
          @?= Right (options ["--library-file=/x/libraries", "--safe", "-i", "src"])
    , testCase "a missing option of its own is rejected" $
        case parseOptions ["--root", "/work/proj"] of
          Left _ -> pure ()
          Right parsed -> assertFailure $ "expected a rejection, but got " <> show parsed
    ]
 where
  own =
    [ "--root"
    , "/work/proj"
    , "--directory"
    , "/run/user/1000/agda-mcp/38dd6a70bf4c880f"
    , "--idle-timeout"
    , "7200"
    , "--build-executable"
    , "/nix/store/abc/bin/agda-mcp-daemon"
    , "--build-size"
    , "123456"
    , "--build-modified"
    , "1"
    ]
  options agdaArguments =
    Options
      { optionsRoot = "/work/proj"
      , optionsDirectory = "/run/user/1000/agda-mcp/38dd6a70bf4c880f"
      , optionsIdleTimeout = 7200
      , optionsBuild =
          BuildIdentity
            { buildExecutable = "/nix/store/abc/bin/agda-mcp-daemon"
            , buildSize = 123456
            , buildModified = 1
            }
      , optionsAgdaArguments = agdaArguments
      }

{-# LANGUAGE OverloadedStrings #-}

module Test.Protocol.Paths (tests) where

import System.Directory (canonicalizePath, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import AgdaMCP.Protocol.Paths (
  Paths (..),
  daemonDirectoryFor,
  findProjectRoot,
  pathsIn,
  rootHash,
  runtimeDirectoryFor,
 )

tests :: TestTree
tests = testGroup "Paths" [rootTests, pathTests]

rootTests :: TestTree
rootTests =
  testGroup
    "findProjectRoot"
    [ testCase "the nearest ancestor holding an .agda-lib file is the root" $
        withProject $ \top -> do
          let cwd = top </> "src" </> "Deep"
          createDirectoryIfMissing True cwd
          root <- findProjectRoot cwd
          root @?= top
    , testCase "a directory that itself holds the file is its own root" $
        withProject $ \top -> do
          root <- findProjectRoot top
          root @?= top
    , testCase "with no library file anywhere the directory is the root" $
        withSystemTempDirectory "agda-mcp-paths" $ \directory -> do
          expected <- canonicalizePath directory
          root <- findProjectRoot directory
          root @?= expected
    ]
 where
  withProject :: (FilePath -> IO a) -> IO a
  withProject k =
    withSystemTempDirectory "agda-mcp-paths" $ \directory -> do
      top <- canonicalizePath directory
      writeFile (top </> "project.agda-lib") "name: project\ninclude: src\n"
      k top

pathTests :: TestTree
pathTests =
  testGroup
    "paths"
    [ testCase "the hash is FNV-1a 64 of the root as sixteen hex digits" $
        rootHash "/work/proj" @?= "38dd6a70bf4c880f"
    , testCase "the runtime directory is under XDG_RUNTIME_DIR when set" $
        runtimeDirectoryFor (Just "/run/user/1000") 1000
          @?= "/run/user/1000/agda-mcp"
    , testCase "the runtime directory falls back to a per-user directory in /tmp" $
        runtimeDirectoryFor Nothing 1000 @?= "/tmp/agda-mcp-1000"
    , testCase "an empty XDG_RUNTIME_DIR counts as unset" $
        runtimeDirectoryFor (Just "") 1000 @?= "/tmp/agda-mcp-1000"
    , testCase "a daemon's directory is named by the hash of its root" $
        daemonDirectoryFor "/run/user/1000/agda-mcp" "/work/proj"
          @?= "/run/user/1000/agda-mcp/38dd6a70bf4c880f"
    , testCase "every file lives in the daemon's directory" $
        pathsIn "/run/user/1000/agda-mcp/38dd6a70bf4c880f"
          @?= Paths
            { socketPath = "/run/user/1000/agda-mcp/38dd6a70bf4c880f/socket"
            , logPath = "/run/user/1000/agda-mcp/38dd6a70bf4c880f/log"
            , spawnLockPath = "/run/user/1000/agda-mcp/38dd6a70bf4c880f/spawn.lock"
            , daemonLockPath = "/run/user/1000/agda-mcp/38dd6a70bf4c880f/daemon.lock"
            }
    ]

module Test.Tool (tests) where

import Test.Tasty (TestTree, testGroup)

import Test.Tool.Source qualified as Source

tests :: TestTree
tests = testGroup "Tool" [Source.tests]

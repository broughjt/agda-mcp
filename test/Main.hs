module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import Test.Interaction qualified as Interaction
import Test.Model qualified as Model
import Test.Tools.Source qualified as Source

main :: IO ()
main =
  defaultMain $
    testGroup
      "agda-mcp"
      [ Model.tests
      , Source.tests
      , Interaction.tests
      ]

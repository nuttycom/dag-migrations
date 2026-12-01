module Main (main) where

import Database.DagMigrations.GraphSpec qualified as GraphSpec
import Test.Hspec (describe, hspec)

main :: IO ()
main = hspec $ do
  describe "Graph" GraphSpec.spec

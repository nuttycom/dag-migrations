module Main (main) where

import Database.DagMigrations.GraphSpec qualified as GraphSpec
import Database.DagMigrations.PlanSpec qualified as PlanSpec
import Test.Hspec (describe, hspec)

main :: IO ()
main = hspec $ do
  describe "Graph" GraphSpec.spec
  describe "Plan" PlanSpec.spec

module Main (main) where

import Database.DagMigrations.GraphSpec qualified as GraphSpec
import Database.DagMigrations.PlanSpec qualified as PlanSpec
import Database.DagMigrations.RunSpec qualified as RunSpec
import Test.Hspec (describe, hspec)

main :: IO ()
main = hspec $ do
  describe "Graph" GraphSpec.spec
  describe "Plan" PlanSpec.spec
  describe "Run" RunSpec.spec

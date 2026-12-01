module Main (main) where

import Database.DagMigrations.Conformance (adapterConformance)
import Database.DagMigrations.Conformance.InMemory (inMemoryFixture)
import Test.Hspec (hspec)

main :: IO ()
main = hspec (adapterConformance inMemoryFixture)

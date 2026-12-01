module Main (main) where

import Database.DagMigrations.Error ()
import Database.DagMigrations.Migration ()
import Database.DagMigrations.Progress ()
import Test.Hspec (hspec)

main :: IO ()
main = hspec (pure ())

module Wasp.Cli.Command.Show.TableTest where

import Data.List (findIndex, isPrefixOf)
import Test.Hspec
import Wasp.Cli.Command.Show.Table (renderEntriesAsTables)
import Wasp.Inspectable (InspectionEntry (InspectionEntry))

spec_ShowTable :: Spec
spec_ShowTable = do
  describe "renderEntriesAsTables" $ do
    it "preserves emitted row order within a category" $ do
      let rendered =
            renderEntriesAsTables
              [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date")],
                InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-")],
                InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Running")],
                InspectionEntry "Dev status" [("Component", "Database"), ("Status", "Up to date")]
              ]
          rowIndex label = findIndex (("  " ++ label) `isPrefixOf`) (lines rendered)
      rowIndex "Compilation" `shouldBe` Just 2
      rowIndex "Client" `shouldBe` Just 3
      rowIndex "Server" `shouldBe` Just 4
      rowIndex "Database" `shouldBe` Just 5

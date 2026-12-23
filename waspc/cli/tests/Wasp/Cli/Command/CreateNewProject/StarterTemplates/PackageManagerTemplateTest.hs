module Wasp.Cli.Command.CreateNewProject.StarterTemplates.PackageManagerTemplateTest where

import Control.Monad (filterM)
import Data.List (isInfixOf)
import Data.Text qualified as T
import System.Directory (doesFileExist, listDirectory)
import Test.Hspec
import Wasp.Cli.Command.CreateNewProject.StarterTemplates.PackageManagerTemplate (appendPackageJsonFields)

spec_appendPackageJsonFields :: Spec
spec_appendPackageJsonFields = do
  let packageJson = T.unlines ["{", "  \"name\": \"app\",", "  \"type\": \"module\"", "}"]

  it "adds the fields after the existing ones and keeps the formatting" $
    appendPackageJsonFields packageJson (T.unlines ["{", "  \"allowScripts\": {", "    \"prisma\": true", "  }", "}"])
      `shouldBe` T.unlines
        [ "{",
          "  \"name\": \"app\",",
          "  \"type\": \"module\",",
          "  \"allowScripts\": {",
          "    \"prisma\": true",
          "  }",
          "}"
        ]

  it "changes nothing when the package.json already has one of the fields" $
    appendPackageJsonFields packageJson "{ \"type\": \"commonjs\", \"allowScripts\": {} }" `shouldBe` packageJson

  it "changes nothing when there are no fields to add" $
    appendPackageJsonFields packageJson "{}" `shouldBe` packageJson

spec_bunTemplate :: Spec
spec_bunTemplate =
  it "exempts all Wasp packages from the minimum release age" $ do
    bunfig <- readFile "data/Cli/starters/package-managers/bun/bunfig.toml"
    -- Projects don't install the app runner.
    packageDirNames <- filter (/= "wasp-app-runner") <$> listPackageDirNames
    filter (\name -> not $ show ("@wasp/" ++ name) `isInfixOf` bunfig) packageDirNames `shouldBe` []
  where
    listPackageDirNames = listDirectory "../packages" >>= filterM (\name -> doesFileExist $ "../packages/" ++ name ++ "/package.json")

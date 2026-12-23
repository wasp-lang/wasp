module Wasp.Cli.Command.CreateNewProject.PackageManagerSetup.ConversionTest where

import Data.Text qualified as T
import Test.Hspec
import Wasp.Cli.Command.CreateNewProject.PackageManagerSetup.Conversion
  ( addDevEnginesVersion,
    getAllowScriptsPackageNames,
    makePnpmWorkspaceFileContent,
    removeAllowScriptsField,
    useCommandsOfPackageManager,
  )
import Wasp.Node.PackageManager (bunPackageManager, pnpmPackageManager)
import Wasp.SemanticVersion qualified as SV

spec_getAllowScriptsPackageNames :: Spec
spec_getAllowScriptsPackageNames = do
  it "gives only the packages that are allowed to run their scripts" $ do
    getAllowScriptsPackageNames "{\"allowScripts\": {\"prisma\": true, \"core-js\": false}}"
      `shouldBe` ["prisma"]

  it "gives nothing without the field" $ do
    getAllowScriptsPackageNames "{\"name\": \"app\"}" `shouldBe` []

spec_addDevEnginesVersion :: Spec
spec_addDevEnginesVersion = do
  let versionRange = SV.backwardsCompatibleWith $ SV.releaseVersion 12 24 0

  it "adds the version range next to the package manager's name" $ do
    addDevEnginesVersion
      pnpmPackageManager
      versionRange
      ( T.unlines
          [ "{",
            "  \"name\": \"pnpm\",",
            "  \"devEngines\": {",
            "    \"packageManager\": {",
            "      \"name\": \"pnpm\"",
            "    }",
            "  }",
            "}"
          ]
      )
      `shouldBe` T.unlines
        [ "{",
          "  \"name\": \"pnpm\",",
          "  \"devEngines\": {",
          "    \"packageManager\": {",
          "      \"name\": \"pnpm\",",
          "      \"version\": \"^12.24.0\"",
          "    }",
          "  }",
          "}"
        ]

  it "changes nothing when the package.json doesn't name the package manager" $ do
    let packageJsonText = "{\n  \"name\": \"app\"\n}\n"
    addDevEnginesVersion pnpmPackageManager versionRange packageJsonText `shouldBe` packageJsonText

spec_removeAllowScriptsField :: Spec
spec_removeAllowScriptsField = do
  it "removes the field when it is the last one, with the comma before it" $ do
    removeAllowScriptsField
      ( T.unlines
          [ "{",
            "  \"name\": \"app\",",
            "  \"devDependencies\": {",
            "    \"vite\": \"^8.1.0\"",
            "  },",
            "  \"allowScripts\": {",
            "    \"prisma\": true,",
            "    \"esbuild\": true",
            "  }",
            "}"
          ]
      )
      `shouldBe` T.unlines
        [ "{",
          "  \"name\": \"app\",",
          "  \"devDependencies\": {",
          "    \"vite\": \"^8.1.0\"",
          "  }",
          "}"
        ]

  it "removes the field when another one follows" $ do
    removeAllowScriptsField
      ( T.unlines
          [ "{",
            "  \"allowScripts\": {",
            "    \"prisma\": true",
            "  },",
            "  \"name\": \"app\"",
            "}"
          ]
      )
      `shouldBe` T.unlines ["{", "  \"name\": \"app\"", "}"]

  it "changes nothing when it can't find the field in the expected shape" $ do
    let withoutField = T.unlines ["{", "  \"name\": \"app\"", "}"]
    let onOneLine = "{ \"allowScripts\": { \"prisma\": true }, \"name\": \"app\" }"
    removeAllowScriptsField withoutField `shouldBe` withoutField
    removeAllowScriptsField onOneLine `shouldBe` onOneLine

spec_makePnpmWorkspaceFileContent :: Spec
spec_makePnpmWorkspaceFileContent = do
  it "allows the scripts of the given packages" $ do
    lines (makePnpmWorkspaceFileContent ["prisma", "@prisma/engines"])
      `shouldContain` ["allowBuilds:", "  \"prisma\": true", "  \"@prisma/engines\": true"]

spec_useCommandsOfPackageManager :: Spec
spec_useCommandsOfPackageManager = do
  it "turns npm's commands into the package manager's" $ do
    useCommandsOfPackageManager pnpmPackageManager "Run `npm install`, then `npm run wasp -- db migrate-dev` and `npm run dev`."
      `shouldBe` "Run `pnpm install`, then `pnpm run wasp db migrate-dev` and `pnpm run dev`."
    useCommandsOfPackageManager bunPackageManager "Run `npm run wasp -- compile`."
      `shouldBe` "Run `bun run wasp compile`."

  it "drops the arguments separator when the arguments are a placeholder" $ do
    useCommandsOfPackageManager pnpmPackageManager "Run Wasp with `npm run wasp -- <command>`."
      `shouldBe` "Run Wasp with `pnpm run wasp <command>`."

  it "leaves the commands that create a project alone" $ do
    useCommandsOfPackageManager pnpmPackageManager "npx @wasp/cli@latest new <project-name>"
      `shouldBe` "npx @wasp/cli@latest new <project-name>"

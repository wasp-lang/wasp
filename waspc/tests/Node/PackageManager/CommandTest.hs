module Node.PackageManager.CommandTest where

import Test.Hspec
import Wasp.Node.PackageManager.Command (DependencyType (..), PackageManagerCommand (..), makeAddExactPackagesCommand, makeAddPackagesCommand, makeInstallCommand, makeLockedInstallCommand, makeRunScriptCommand, showPackageManagerCommand)
import Wasp.Node.PackageManager.PackageManager (bunPackageManager, npmPackageManager, pnpmPackageManager, yarnBerryPackageManager)

{- HLINT ignore spec_Node_PackageManager_Command "Avoid npm and npx" -}

spec_Node_PackageManager_Command :: Spec
spec_Node_PackageManager_Command = do
  describe "makeInstallCommand" $ do
    it "uses the package manager's executable" $ do
      makeInstallCommand npmPackageManager `shouldBe` command "npm" ["install"]
      makeInstallCommand pnpmPackageManager `shouldBe` command "pnpm" ["install"]
      makeInstallCommand yarnBerryPackageManager `shouldBe` command "yarn" ["install"]
      makeInstallCommand bunPackageManager `shouldBe` command "bun" ["install"]

  describe "makeLockedInstallCommand" $ do
    it "installs from the lockfile only" $ do
      makeLockedInstallCommand npmPackageManager `shouldBe` command "npm" ["ci"]
      makeLockedInstallCommand pnpmPackageManager `shouldBe` command "pnpm" ["install", "--frozen-lockfile"]
      makeLockedInstallCommand yarnBerryPackageManager `shouldBe` command "yarn" ["install", "--immutable"]
      makeLockedInstallCommand bunPackageManager `shouldBe` command "bun" ["install", "--frozen-lockfile"]

  describe "makeAddPackagesCommand" $ do
    it "adds runtime dependencies" $ do
      makeAddPackagesCommand npmPackageManager RuntimeDependency ["zod@^4.0.0"] `shouldBe` command "npm" ["install", "zod@^4.0.0"]
      makeAddPackagesCommand pnpmPackageManager RuntimeDependency ["zod@^4.0.0"] `shouldBe` command "pnpm" ["add", "zod@^4.0.0"]
      makeAddPackagesCommand yarnBerryPackageManager RuntimeDependency ["zod@^4.0.0"] `shouldBe` command "yarn" ["add", "zod@^4.0.0"]
      makeAddPackagesCommand bunPackageManager RuntimeDependency ["zod@^4.0.0"] `shouldBe` command "bun" ["add", "zod@^4.0.0"]

    it "adds development dependencies" $ do
      makeAddPackagesCommand npmPackageManager DevelopmentDependency ["vitest", "jsdom"] `shouldBe` command "npm" ["install", "--save-dev", "vitest", "jsdom"]
      makeAddPackagesCommand pnpmPackageManager DevelopmentDependency ["vitest", "jsdom"] `shouldBe` command "pnpm" ["add", "--save-dev", "vitest", "jsdom"]
      makeAddPackagesCommand yarnBerryPackageManager DevelopmentDependency ["vitest", "jsdom"] `shouldBe` command "yarn" ["add", "--dev", "vitest", "jsdom"]
      makeAddPackagesCommand bunPackageManager DevelopmentDependency ["vitest", "jsdom"] `shouldBe` command "bun" ["add", "--dev", "vitest", "jsdom"]

  describe "makeAddExactPackagesCommand" $ do
    it "adds the packages at their exact versions" $ do
      makeAddExactPackagesCommand npmPackageManager ["@wasp/wasp@0.27.0"] `shouldBe` command "npm" ["install", "--save-exact", "@wasp/wasp@0.27.0"]
      makeAddExactPackagesCommand pnpmPackageManager ["@wasp/wasp@0.27.0"] `shouldBe` command "pnpm" ["add", "--save-exact", "@wasp/wasp@0.27.0"]
      makeAddExactPackagesCommand bunPackageManager ["@wasp/wasp@0.27.0"] `shouldBe` command "bun" ["add", "--exact", "@wasp/wasp@0.27.0"]

  describe "makeRunScriptCommand" $ do
    it "separates the script's arguments from npm's own" $ do
      makeRunScriptCommand npmPackageManager "wasp" ["db", "migrate-dev"] `shouldBe` command "npm" ["run", "wasp", "--", "db", "migrate-dev"]

    it "needs no separator for the other package managers" $ do
      makeRunScriptCommand pnpmPackageManager "wasp" ["db", "migrate-dev"] `shouldBe` command "pnpm" ["run", "wasp", "db", "migrate-dev"]
      makeRunScriptCommand yarnBerryPackageManager "wasp" ["db", "migrate-dev"] `shouldBe` command "yarn" ["run", "wasp", "db", "migrate-dev"]
      makeRunScriptCommand bunPackageManager "wasp" ["db", "migrate-dev"] `shouldBe` command "bun" ["run", "wasp", "db", "migrate-dev"]

    it "adds no separator when there are no arguments" $ do
      makeRunScriptCommand npmPackageManager "dev" [] `shouldBe` command "npm" ["run", "dev"]
      makeRunScriptCommand pnpmPackageManager "dev" [] `shouldBe` command "pnpm" ["run", "dev"]
      makeRunScriptCommand yarnBerryPackageManager "dev" [] `shouldBe` command "yarn" ["run", "dev"]
      makeRunScriptCommand bunPackageManager "dev" [] `shouldBe` command "bun" ["run", "dev"]

  describe "showPackageManagerCommand" $ do
    it "shows the command as the user would type it" $ do
      showPackageManagerCommand (command "npm" ["run", "wasp", "--", "db", "migrate-dev"]) `shouldBe` "npm run wasp -- db migrate-dev"
      showPackageManagerCommand (command "pnpm" ["install"]) `shouldBe` "pnpm install"
  where
    command = PackageManagerCommand

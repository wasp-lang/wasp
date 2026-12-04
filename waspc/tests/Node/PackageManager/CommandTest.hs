module Node.PackageManager.CommandTest where

import Test.Hspec
import Wasp.Node.PackageManager.Command (DependencyType (..), makeAddPackagesCommand, makeInstallCommand, makeLockedInstallCommand, makeRunScriptCommand)
import Wasp.Node.PackageManager.PackageManager (bunPackageManager, npmPackageManager, pnpmPackageManager, yarnBerryPackageManager)

{- HLINT ignore spec_Node_PackageManager_Command "Avoid npm and npx" -}

spec_Node_PackageManager_Command :: Spec
spec_Node_PackageManager_Command = do
  describe "makeInstallCommand" $ do
    it "uses the package manager's name" $ do
      makeInstallCommand npmPackageManager `shouldBe` "npm install"
      makeInstallCommand pnpmPackageManager `shouldBe` "pnpm install"
      makeInstallCommand yarnBerryPackageManager `shouldBe` "yarn install"
      makeInstallCommand bunPackageManager `shouldBe` "bun install"

  describe "makeLockedInstallCommand" $ do
    it "installs from the lockfile only" $ do
      makeLockedInstallCommand npmPackageManager `shouldBe` "npm ci"
      makeLockedInstallCommand pnpmPackageManager `shouldBe` "pnpm install --frozen-lockfile"
      makeLockedInstallCommand yarnBerryPackageManager `shouldBe` "yarn install --immutable"
      makeLockedInstallCommand bunPackageManager `shouldBe` "bun install --frozen-lockfile"

  describe "makeAddPackagesCommand" $ do
    it "adds runtime dependencies" $ do
      makeAddPackagesCommand npmPackageManager RuntimeDependency ["zod@^4.0.0"] `shouldBe` "npm install zod@^4.0.0"
      makeAddPackagesCommand pnpmPackageManager RuntimeDependency ["zod@^4.0.0"] `shouldBe` "pnpm add zod@^4.0.0"
      makeAddPackagesCommand yarnBerryPackageManager RuntimeDependency ["zod@^4.0.0"] `shouldBe` "yarn add zod@^4.0.0"
      makeAddPackagesCommand bunPackageManager RuntimeDependency ["zod@^4.0.0"] `shouldBe` "bun add zod@^4.0.0"

    it "adds development dependencies" $ do
      makeAddPackagesCommand npmPackageManager DevelopmentDependency ["vitest", "jsdom"] `shouldBe` "npm install --save-dev vitest jsdom"
      makeAddPackagesCommand pnpmPackageManager DevelopmentDependency ["vitest", "jsdom"] `shouldBe` "pnpm add --save-dev vitest jsdom"
      makeAddPackagesCommand yarnBerryPackageManager DevelopmentDependency ["vitest", "jsdom"] `shouldBe` "yarn add --dev vitest jsdom"
      makeAddPackagesCommand bunPackageManager DevelopmentDependency ["vitest", "jsdom"] `shouldBe` "bun add --dev vitest jsdom"

  describe "makeRunScriptCommand" $ do
    it "separates the script's arguments from npm's own" $ do
      makeRunScriptCommand npmPackageManager "wasp" ["db", "migrate-dev"] `shouldBe` "npm run wasp -- db migrate-dev"

    it "needs no separator for the other package managers" $ do
      makeRunScriptCommand pnpmPackageManager "wasp" ["db", "migrate-dev"] `shouldBe` "pnpm run wasp db migrate-dev"
      makeRunScriptCommand yarnBerryPackageManager "wasp" ["db", "migrate-dev"] `shouldBe` "yarn run wasp db migrate-dev"
      makeRunScriptCommand bunPackageManager "wasp" ["db", "migrate-dev"] `shouldBe` "bun run wasp db migrate-dev"

    it "adds no separator when there are no arguments" $ do
      makeRunScriptCommand npmPackageManager "dev" [] `shouldBe` "npm run dev"
      makeRunScriptCommand pnpmPackageManager "dev" [] `shouldBe` "pnpm run dev"
      makeRunScriptCommand yarnBerryPackageManager "dev" [] `shouldBe` "yarn run dev"
      makeRunScriptCommand bunPackageManager "dev" [] `shouldBe` "bun run dev"

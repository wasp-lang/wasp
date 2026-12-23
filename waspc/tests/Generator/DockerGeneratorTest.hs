module Generator.DockerGeneratorTest where

import Data.Aeson qualified as Aeson
import Data.Text (Text)
import NeatInterpolation (trimming)
import Test.Hspec
import Wasp.Generator.DockerGenerator (makeInstallPackageManagerCommand)
import Wasp.Node.PackageManager (bunPackageManager, npmPackageManager, pnpmPackageManager)

spec_makeInstallPackageManagerCommand :: Spec
spec_makeInstallPackageManagerCommand = do
  it "keeps the npm of the Node.js image when package.json asks for no version" $
    commandFor npmPackageManager [trimming|{ "devEngines": { "packageManager": { "name": "npm" } } }|]
      `shouldBe` Nothing

  it "installs the npm version that package.json asks for" $
    commandFor npmPackageManager [trimming|{ "devEngines": { "packageManager": { "name": "npm", "version": "^11.0.0" } } }|]
      `shouldBe` Just "npm install --global 'npm@^11.0.0'"

  it "installs the latest version of another package manager when package.json asks for none" $
    commandFor bunPackageManager [trimming|{ "devEngines": { "packageManager": { "name": "bun" } } }|]
      `shouldBe` Just "npm install --global bun"

  it "installs the version range from the devEngines field" $
    commandFor pnpmPackageManager [trimming|{ "devEngines": { "packageManager": { "name": "pnpm", "version": ">=11 <13" } } }|]
      `shouldBe` Just "npm install --global 'pnpm@>=11 <13'"

  it "prefers the version from the packageManager field, without its hash" $
    commandFor pnpmPackageManager [trimming|{ "packageManager": "pnpm@12.24.0+sha512.abc", "devEngines": { "packageManager": { "name": "pnpm", "version": "^11" } } }|]
      `shouldBe` Just "npm install --global 'pnpm@12.24.0'"

  it "ignores the versions of other package managers" $
    commandFor pnpmPackageManager [trimming|{ "packageManager": "bun@1.4.0", "devEngines": { "packageManager": [{ "name": "bun", "version": "^1" }] } }|]
      `shouldBe` Just "npm install --global pnpm"
  where
    commandFor packageManager (packageJsonText :: Text) =
      makeInstallPackageManagerCommand packageManager
        $ either error id
        $ Aeson.eitherDecodeStrictText packageJsonText

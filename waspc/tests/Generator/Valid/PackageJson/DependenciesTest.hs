module Generator.Valid.PackageJson.DependenciesTest where

import qualified Data.Map as M
import Test.Hspec
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.Generator.OptionalFeature.Common (OptionalFeature (..))
import Wasp.Generator.Valid.PackageJson.Dependencies (optionalFeatureNpmDepsValidator)
import Wasp.Node.PackageManager (npmPackageManager, pnpmPackageManager)
import qualified Wasp.Validator as V

spec_optionalFeatureNpmDepsValidator :: Spec
spec_optionalFeatureNpmDepsValidator = do
  describe "optionalFeatureNpmDepsValidator" $ do
    it "succeeds when the project lists every package of the feature" $ do
      validate (packageJsonWith [("mailer", "^1.0.0")] [("@types/mailer", "^1.0.0")]) `shouldBe` []

    it "accepts a package in either dependency field" $ do
      validate (packageJsonWith [("@types/mailer", "^1.0.0")] [("mailer", "^1.0.0")]) `shouldBe` []

    it "doesn't check the versions, since the package manager does" $ do
      validate (packageJsonWith [("mailer", "0.0.1")] [("@types/mailer", "0.0.1")]) `shouldBe` []

    it "says how to install the missing packages" $ do
      validate (packageJsonWith [] [])
        `shouldBe` [ "Your app is missing packages for email."
                       ++ " Run `npm install mailer@^1.0.0` and `npm install --save-dev @types/mailer@^1.0.0`."
                   ]

    it "names the command of the project's package manager" $ do
      validateWith pnpmPackageManager (packageJsonWith [] [])
        `shouldBe` [ "Your app is missing packages for email."
                       ++ " Run `pnpm add mailer@^1.0.0` and `pnpm add --save-dev @types/mailer@^1.0.0`."
                   ]

    it "only installs what is missing" $ do
      validate (packageJsonWith [("mailer", "^1.0.0")] [])
        `shouldBe` ["Your app is missing packages for email. Run `npm install --save-dev @types/mailer@^1.0.0`."]
  where
    validate = validateWith npmPackageManager

    validateWith packageManager = map (.message) . V.execValidator (optionalFeatureNpmDepsValidator packageManager waspPeerDependencies emailFeature)

    emailFeature =
      OptionalFeature
        { description = "email",
          isFeatureUsed = const True,
          dependencies = ["mailer"],
          devDependencies = ["@types/mailer"]
        }

    waspPeerDependencies = M.fromList [("mailer", "^1.0.0"), ("@types/mailer", "^1.0.0")]

    packageJsonWith deps devDeps =
      P.PackageJson
        { P.name = Just "test-app",
          P.dependencies = M.fromList deps,
          P.devDependencies = M.fromList devDeps,
          P.peerDependencies = M.empty,
          P.workspaces = Nothing,
          P.packageManager = Nothing,
          P.devEngines = Nothing,
          P.version = Nothing
        }

module Generator.InstalledNpmDepsTest where

import Data.Maybe (fromJust)
import Fixtures.AppSpec qualified as Fixtures
import StrongPath qualified as SP
import System.Directory (canonicalizePath, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldReturn)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.EmailSender qualified as AS.EmailSender
import Wasp.AppSpec.Core.Decl qualified as AS.Decl
import Wasp.Generator.InstalledNpmDeps (findNotInstalledNpmDeps)
import Wasp.Generator.OptionalFeature (getUsedOptionalFeaturesWithNpmDeps)
import Wasp.Generator.OptionalFeature.Common (getAllNpmDepsOfOptionalFeature)

spec_findNotInstalledNpmDeps :: Spec
spec_findNotInstalledNpmDeps =
  describe "findNotInstalledNpmDeps" $ do
    it "finds a feature's packages in the project's node_modules" $
      withWorkspace $ \_ projectDir -> do
        installFeaturePackages projectDir
        findNotInstalledNpmDeps (appSpecIn projectDir) `shouldReturn` []
    it "finds a feature's packages hoisted to a parent dir's node_modules" $
      withWorkspace $ \workspaceDir projectDir -> do
        installFeaturePackages workspaceDir
        findNotInstalledNpmDeps (appSpecIn projectDir) `shouldReturn` []
    it "reports a feature's packages when no node_modules has them" $
      withWorkspace $ \_ projectDir ->
        findNotInstalledNpmDeps (appSpecIn projectDir) `shouldReturn` featurePackageNames
  where
    -- An npm workspace with the Wasp project in `apps/web`.
    withWorkspace test =
      withSystemTempDirectory "wasp-installed-npm-deps-test" $ \tempDir' -> do
        workspaceDir <- canonicalizePath tempDir'
        let projectDir = workspaceDir </> "apps" </> "web"
        createDirectoryIfMissing True projectDir
        test workspaceDir projectDir

    installFeaturePackages dir =
      mapM_ (\packageName -> createDirectoryIfMissing True $ dir </> "node_modules" </> packageName) featurePackageNames

    featurePackageNames = concatMap getAllNpmDepsOfOptionalFeature $ getUsedOptionalFeaturesWithNpmDeps (appSpecIn "/")

    appSpecIn projectDir =
      Fixtures.basicAppSpec
        { AS.waspProjectDir = fromJust $ SP.parseAbsDir projectDir,
          AS.decls = [AS.Decl.makeDecl appWithEmailSender]
        }

    -- The email sender is the only feature, so its packages are the only ones it looks for.
    appWithEmailSender =
      AS.App.App
        { AS.App.name = "TestApp",
          AS.App.title = "Test App",
          AS.App.deployment = Nothing,
          AS.App.db = Nothing,
          AS.App.server = Nothing,
          AS.App.client = Nothing,
          AS.App.auth = Nothing,
          AS.App.head = Nothing,
          AS.App.emailSender =
            Just AS.EmailSender.EmailSender {AS.EmailSender.provider = AS.EmailSender.SMTP, AS.EmailSender.defaultFrom = Nothing},
          AS.App.webSocket = Nothing,
          AS.App.mcp = Nothing
        }

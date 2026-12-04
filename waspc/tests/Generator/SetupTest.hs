module Generator.SetupTest where

import Control.Exception (ErrorCall (..), throwIO, try)
import Data.List (inits, nub)
import Data.Maybe (fromJust)
import StrongPath (Abs, Dir, Dir', Path', reldir, relfile, (</>))
import qualified StrongPath as SP
import System.Directory (createDirectoryIfMissing)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.SdkGenerator (buildSdkAndRecordSuccess, forgetSdkBuild, isSdkBuilt)
import Wasp.Generator.Setup
import qualified Wasp.Util.IO as IOUtil

spec_resolveSetupSteps :: Spec
spec_resolveSetupSteps =
  describe "resolveSetupSteps" $ do
    it "prepares the Prisma CLI" $
      resolveSetupSteps [PrismaCliReady] `shouldBe` [InstallNpmDeps, FormatPrismaSchema]
    it "builds the SDK and the Prisma client it imports" $
      resolveSetupSteps [SdkReady] `shouldBe` [InstallNpmDeps, FormatPrismaSchema, GeneratePrismaClient, BuildSdk]
    it "runs shared prerequisites once for multiple goals" $
      resolveSetupSteps [SdkReady, PrismaCliReady] `shouldBe` [InstallNpmDeps, FormatPrismaSchema, GeneratePrismaClient, BuildSdk]
    it "runs every step for all goals" $
      resolveSetupSteps allSetupGoals `shouldBe` allSetupSteps
    it "runs each step after its prerequisites" $
      map (: []) allSetupGoals
        `shouldSatisfy` all (runsEachStepAfterItsPrerequisites . resolveSetupSteps)
  where
    runsEachStepAfterItsPrerequisites steps =
      and
        [ all (`elem` stepsBefore) (prerequisites step)
        | (step, stepsBefore) <- zip steps (inits steps)
        ]

spec_prerequisites :: Spec
spec_prerequisites =
  describe "prerequisites" $ do
    it "have no cycles" $
      allSetupSteps `shouldSatisfy` all (\step -> step `notElem` transitivePrerequisites step)
  where
    -- Expands the prerequisites a bounded number of times, so a cycle fails
    -- the test instead of looping forever.
    transitivePrerequisites step =
      iterate (\steps -> nub $ steps ++ concatMap prerequisites steps) (prerequisites step)
        !! length allSetupSteps

spec_isSdkBuildInput :: Spec
spec_isSdkBuildInput =
  describe "isSdkBuildInput" $ do
    it "includes SDK files" $
      isSdkBuildInput (Left [relfile|sdk/wasp/server/index.ts|]) `shouldBe` True
    it "includes SDK dirs" $
      isSdkBuildInput (Right [reldir|sdk/wasp/server/operations|]) `shouldBe` True
    it "excludes files outside the SDK" $
      isSdkBuildInput (Left [relfile|server/src/server.ts|]) `shouldBe` False

spec_isSdkBuilt :: Spec
spec_isSdkBuilt =
  describe "isSdkBuilt" $ do
    it "is false before the SDK is built for the first time" $
      withGeneratedAppDir $ \generatedAppDir ->
        isSdkBuilt generatedAppDir `shouldReturn` False
    it "is true after a successful build" $
      withGeneratedAppDir $ \generatedAppDir -> do
        buildSdkAndRecordSuccess (fakeBuild generatedAppDir) generatedAppDir `shouldReturn` Right ()
        isSdkBuilt generatedAppDir `shouldReturn` True
    it "is false after the build is forgotten" $
      withGeneratedAppDir $ \generatedAppDir -> do
        buildSdkAndRecordSuccess (fakeBuild generatedAppDir) generatedAppDir `shouldReturn` Right ()
        forgetSdkBuild generatedAppDir
        isSdkBuilt generatedAppDir `shouldReturn` False
    it "is false after the build fails" $
      withGeneratedAppDir $ \generatedAppDir -> do
        buildSdkAndRecordSuccess (fakeBuild generatedAppDir) generatedAppDir `shouldReturn` Right ()
        buildSdkAndRecordSuccess (return $ Left "Failed") generatedAppDir `shouldReturn` Left "Failed"
        isSdkBuilt generatedAppDir `shouldReturn` False
    it "is false after the build is interrupted" $
      withGeneratedAppDir $ \generatedAppDir -> do
        buildSdkAndRecordSuccess (fakeBuild generatedAppDir) generatedAppDir `shouldReturn` Right ()
        (try (buildSdkAndRecordSuccess (throwIO $ ErrorCall "Interrupted") generatedAppDir) :: IO (Either ErrorCall (Either String ())))
          `shouldReturn` Left (ErrorCall "Interrupted")
        isSdkBuilt generatedAppDir `shouldReturn` False
    it "is false after the build output is deleted" $
      withGeneratedAppDir $ \generatedAppDir -> do
        buildSdkAndRecordSuccess (fakeBuild generatedAppDir) generatedAppDir `shouldReturn` Right ()
        IOUtil.removeDirectory $ sdkOutputDir generatedAppDir
        isSdkBuilt generatedAppDir `shouldReturn` False
  where
    withGeneratedAppDir :: (Path' Abs (Dir GeneratedAppDir) -> IO a) -> IO a
    withGeneratedAppDir action =
      withSystemTempDirectory "wasp-setup-test" $ action . fromJust . SP.parseAbsDir

    -- Stands in for `tsc`, which creates the output dir.
    fakeBuild :: Path' Abs (Dir GeneratedAppDir) -> IO (Either String ())
    fakeBuild generatedAppDir = do
      createDirectoryIfMissing True $ SP.fromAbsDir $ sdkOutputDir generatedAppDir
      IOUtil.writeFile (sdkOutputDir generatedAppDir </> [relfile|index.js|]) ""
      return $ Right ()

    sdkOutputDir :: Path' Abs (Dir GeneratedAppDir) -> Path' Abs Dir'
    sdkOutputDir generatedAppDir = generatedAppDir </> [reldir|sdk/wasp/dist|]

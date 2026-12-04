module Wasp.Generator.Setup
  ( SetupGoal (..),
    allSetupGoals,
    setUpGeneratedApp,
    runSetup,
    SetupStep (..), -- Exported for testing.
    allSetupSteps, -- Exported for testing.
    resolveSetupSteps, -- Exported for testing.
    prerequisites, -- Exported for testing.
    isSdkBuildInput, -- Exported for testing.
  )
where

import Control.Monad (forM_, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Writer.Strict (WriterT, runWriterT)
import Data.Either (fromLeft)
import Data.List (isPrefixOf, nub)
import StrongPath (Abs, Dir, Path')
import qualified StrongPath as SP
import System.Exit (ExitCode (..))
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec as AS
import Wasp.Generator.Common (GeneratedAppDir)
import qualified Wasp.Generator.DbGenerator as DbGenerator
import Wasp.Generator.Monad (GeneratorError (..), GeneratorWarning (..))
import qualified Wasp.Generator.NodeCommand as NodeCommand
import qualified Wasp.Generator.NodeCommands as NodeCommands
import Wasp.Generator.NpmInstall (installNpmDependenciesWithInstallRecord)
import qualified Wasp.Generator.SdkGenerator as SdkGenerator
import qualified Wasp.Generator.SdkGenerator.Common as SdkGenerator.Common
import Wasp.Generator.WriteFileDrafts (ChangedGeneratedAppPath)
import qualified Wasp.Job as J
import qualified Wasp.Message as Msg

-- | Something a command needs from the generated app, after code generation.
data SetupGoal
  = PrismaCliReady
  | SdkReady
  | UserCodeTypeChecked
  deriving (Eq, Show, Enum, Bounded)

-- | What running or building the generated app needs.
allSetupGoals :: [SetupGoal]
allSetupGoals = [minBound .. maxBound]

-- | Setup steps that a goal might need post code generation.
data SetupStep
  = InstallNpmDeps
  | FormatPrismaSchema
  | GeneratePrismaClient
  | BuildSdk
  | TypeCheckUserCode
  deriving (Eq, Show, Enum, Bounded)

allSetupSteps :: [SetupStep]
allSetupSteps = [minBound .. maxBound]

-- | The prerequisite steps that must run before the provided step.
--
-- 'InstallNpmDeps' installs the node modules of the whole project (user project,
-- SDK, generated server), so the steps that use installed packages depend on it.
-- 'FormatPrismaSchema' matters for the steps that compare schema checksums.
prerequisites :: SetupStep -> [SetupStep]
prerequisites InstallNpmDeps = []
prerequisites FormatPrismaSchema = [InstallNpmDeps]
prerequisites GeneratePrismaClient = [InstallNpmDeps, FormatPrismaSchema]
-- Runs `tsc`, and the SDK imports the Prisma client.
prerequisites BuildSdk = [InstallNpmDeps, GeneratePrismaClient]
-- Runs `tsc`, and the user code imports the SDK.
prerequisites TypeCheckUserCode = [InstallNpmDeps, BuildSdk]

type Setup = ExceptT [GeneratorError] (WriterT [GeneratorWarning] IO)

-- | Runs the setup steps the goals need, each after its prerequisites.
-- Stops at the first step that fails.
--
-- The SDK build is skipped while nothing it depends on changed since it last
-- succeeded (see 'SdkGenerator.isSdkBuilt'). We forget it as soon as one of its
-- inputs changes (SDK code here, packages in 'installDependencies' and
-- 'generatePrismaClient'), instead of checking for changes in 'buildSdk',
-- because this setup might not reach that step (e.g., `wasp db migrate-dev`
-- doesn't build the SDK, or an earlier step fails). The next setup wouldn't see
-- these changes anymore.
setUpGeneratedApp ::
  [SetupGoal] ->
  AppSpec ->
  Path' Abs (Dir GeneratedAppDir) ->
  [ChangedGeneratedAppPath] ->
  Msg.SendMessage ->
  Setup ()
setUpGeneratedApp goals spec generatedAppDir changedGeneratedAppPaths sendMessage = do
  liftIO $ when (any isSdkBuildInput changedGeneratedAppPaths) $ SdkGenerator.forgetSdkBuild generatedAppDir
  forM_ (resolveSetupSteps goals) $ \step ->
    runSetupStep step spec generatedAppDir sendMessage

-- | Whether the SDK build depends on the generated app path, i.e. it is SDK code.
isSdkBuildInput :: ChangedGeneratedAppPath -> Bool
isSdkBuildInput path = SP.fromRelDir SdkGenerator.Common.sdkRootDirInGeneratedAppDir `isPrefixOf` pathString
  where
    pathString = either SP.fromRelFile SP.fromRelDir path

runSetup :: Setup a -> IO ([GeneratorWarning], [GeneratorError])
runSetup setupAction = do
  (result, warnings) <- runWriterT $ runExceptT setupAction
  return (warnings, fromLeft [] result)

-- | The steps the goals need, in correct execution order.
resolveSetupSteps :: [SetupGoal] -> [SetupStep]
resolveSetupSteps = withPrerequisites . concatMap stepsForGoal

stepsForGoal :: SetupGoal -> [SetupStep]
stepsForGoal PrismaCliReady = [InstallNpmDeps, FormatPrismaSchema]
stepsForGoal SdkReady = [BuildSdk]
stepsForGoal UserCodeTypeChecked = [TypeCheckUserCode]

-- | The steps with all their prerequisites. Each step comes after its
-- prerequisites, and appears once.
withPrerequisites :: [SetupStep] -> [SetupStep]
withPrerequisites = nub . concatMap prerequisitesThenStep
  where
    prerequisitesThenStep step = concatMap prerequisitesThenStep (prerequisites step) ++ [step]

runSetupStep :: SetupStep -> AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> Setup ()
runSetupStep step spec generatedAppDir sendMessage = case step of
  InstallNpmDeps -> installDependencies spec generatedAppDir sendMessage
  FormatPrismaSchema -> formatPrismaSchema generatedAppDir
  GeneratePrismaClient -> generatePrismaClient spec generatedAppDir sendMessage
  -- todo(filip): Should we consider building SDK as part of code generation?
  BuildSdk -> buildSdk generatedAppDir sendMessage
  TypeCheckUserCode -> typeCheckUserCode spec sendMessage

installDependencies :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> Setup ()
installDependencies spec generatedAppDir sendMessage = do
  result <- liftIO $ installNpmDependenciesWithInstallRecord spec generatedAppDir
  case result of
    Left npmInstallError -> throwError [npmInstallError]
    Right didInstall -> liftIO $ do
      -- The SDK compiles against the installed packages.
      when didInstall $ SdkGenerator.forgetSdkBuild generatedAppDir
      sendMessage $ Msg.Success "Successfully completed npm install."

formatPrismaSchema :: Path' Abs (Dir GeneratedAppDir) -> Setup ()
formatPrismaSchema generatedAppDir = do
  result <- liftIO $ DbGenerator.formatPrismaSchema generatedAppDir
  case result of
    Just generatorError -> throwError [generatorError]
    Nothing -> return ()

generatePrismaClient :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> Setup ()
generatePrismaClient spec generatedAppDir sendMessage = do
  result <- liftIO $ do
    sendMessage $ Msg.Start "Generating Prisma client..."
    DbGenerator.generatePrismaClient spec generatedAppDir
  case result of
    Left generatorError -> throwError [generatorError]
    Right didGenerate -> liftIO $ do
      -- The SDK compiles against the Prisma client.
      when didGenerate $ SdkGenerator.forgetSdkBuild generatedAppDir
      sendMessage $ Msg.Success "Prisma client is up to date."

-- | Builds the SDK, unless it is already built and its inputs didn't change
-- since (see 'setUpGeneratedApp').
buildSdk :: Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> Setup ()
buildSdk generatedAppDir sendMessage = do
  isBuilt <- liftIO $ SdkGenerator.isSdkBuilt generatedAppDir
  if isBuilt
    then liftIO $ sendMessage $ Msg.Success "SDK is up to date."
    else do
      result <- liftIO $ do
        sendMessage $ Msg.Start "Building SDK..."
        SdkGenerator.buildSdk generatedAppDir
      case result of
        Left errorMessage -> throwError [GenericGeneratorError errorMessage]
        Right () -> liftIO $ sendMessage $ Msg.Success "SDK built successfully."

typeCheckUserCode :: AppSpec -> Msg.SendMessage -> Setup ()
typeCheckUserCode spec sendMessage = do
  exitCode <- liftIO $ do
    sendMessage $ Msg.Start "Type-checking user code..."
    J.run $ J.prefixWith J.Wasp typeCheck
  case exitCode of
    ExitSuccess -> liftIO $ sendMessage $ Msg.Success "User code type-checked successfully."
    ExitFailure code ->
      throwError [GenericGeneratorError $ "User code type-check failed with exit code: " ++ show code]
  where
    typeCheck :: J.Job ExitCode
    typeCheck =
      J.fromProc $
        NodeCommand.proc
          (AS.waspProjectDir spec)
          (NodeCommands.typeCheckUserCode $ AS.srcTsConfigPath spec)

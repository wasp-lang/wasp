{-# LANGUAGE RankNTypes #-}

module Wasp.Generator.Setup
  ( SetupGoal (..),
    allSetupGoals,
    setUpGeneratedApp,
    RunTask,
    runSetup,
    SetupStep (..), -- Exported for testing.
    allSetupSteps, -- Exported for testing.
    resolveSetupSteps, -- Exported for testing.
    prerequisites, -- Exported for testing.
  )
where

import Control.Monad (forM_)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Writer.Strict (WriterT, runWriterT)
import Data.Either (fromLeft)
import Data.List (nub)
import StrongPath (Abs, Dir, Path')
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
import qualified Wasp.Job as J
import Wasp.Util.IO.Process (WriteOutput)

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

-- | Runs a step of work and tells the user how it goes. It takes the text to
-- show while the step runs and the text to show once it succeeds. A step that
-- fails says nothing of its own, and its error passes on unchanged.
--
-- It gives the compiler a way to report its progress without being able to
-- say anything else.
type RunTask = forall m a. (MonadIO m) => String -> String -> m a -> m a

-- | Runs the setup steps the goals need, each after its prerequisites.
-- Stops at the first step that fails.
setUpGeneratedApp :: [SetupGoal] -> AppSpec -> Path' Abs (Dir GeneratedAppDir) -> RunTask -> WriteOutput -> Setup ()
setUpGeneratedApp goals spec generatedAppDir runTask writeOutput =
  forM_ (resolveSetupSteps goals) $ \step ->
    runSetupStep step spec generatedAppDir runTask writeOutput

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

runSetupStep :: SetupStep -> AppSpec -> Path' Abs (Dir GeneratedAppDir) -> RunTask -> WriteOutput -> Setup ()
runSetupStep step spec generatedAppDir runTask writeOutput = case step of
  InstallNpmDeps -> installDependencies spec generatedAppDir runTask writeOutput
  FormatPrismaSchema -> formatPrismaSchema generatedAppDir
  GeneratePrismaClient -> generatePrismaClient spec generatedAppDir runTask writeOutput
  -- todo(filip): Should we consider building SDK as part of code generation?
  -- todo(filip): Avoid building on each setup if we don't need to.
  BuildSdk -> buildSdk generatedAppDir runTask writeOutput
  TypeCheckUserCode -> typeCheckUserCode spec runTask writeOutput

installDependencies :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> RunTask -> WriteOutput -> Setup ()
installDependencies spec generatedAppDir runTask writeOutput =
  runTask "Installing npm dependencies..." "Successfully completed npm install." $ do
    result <- liftIO $ installNpmDependenciesWithInstallRecord writeOutput spec generatedAppDir
    either (throwError . pure) return result

formatPrismaSchema :: Path' Abs (Dir GeneratedAppDir) -> Setup ()
formatPrismaSchema generatedAppDir = do
  result <- liftIO $ DbGenerator.formatPrismaSchema generatedAppDir
  case result of
    Just generatorError -> throwError [generatorError]
    Nothing -> return ()

generatePrismaClient :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> RunTask -> WriteOutput -> Setup ()
generatePrismaClient spec generatedAppDir runTask writeOutput =
  runTask "Generating Prisma client..." "Prisma client is up to date." $ do
    maybeGeneratorError <- liftIO $ DbGenerator.generatePrismaClient writeOutput spec generatedAppDir
    forM_ maybeGeneratorError $ throwError . pure

buildSdk :: Path' Abs (Dir GeneratedAppDir) -> RunTask -> WriteOutput -> Setup ()
buildSdk generatedAppDir runTask writeOutput =
  runTask "Building SDK..." "SDK built successfully." $ do
    result <- liftIO $ SdkGenerator.buildSdk writeOutput generatedAppDir
    either (throwError . pure . GenericGeneratorError) return result

typeCheckUserCode :: AppSpec -> RunTask -> WriteOutput -> Setup ()
typeCheckUserCode spec runTask writeOutput =
  runTask "Type-checking user code..." "User code type-checked successfully." $ do
    exitCode <- liftIO $ J.run writeOutput $ J.prefixWith J.Wasp typeCheck
    case exitCode of
      ExitSuccess -> return ()
      ExitFailure code ->
        throwError [GenericGeneratorError $ "User code type-check failed with exit code: " ++ show code]
  where
    typeCheck :: J.Job ExitCode
    typeCheck =
      J.fromProc $
        NodeCommand.proc
          (AS.waspProjectDir spec)
          (NodeCommands.typeCheckUserCode $ AS.srcTsConfigPath spec)

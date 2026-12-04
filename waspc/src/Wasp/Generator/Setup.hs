module Wasp.Generator.Setup
  ( SetupGoal (..),
    allSetupGoals,
    setUpGeneratedApp,
    runSetup,
    SetupStep (..), -- Exported for testing.
    allSetupSteps, -- Exported for testing.
    resolveSetupSteps, -- Exported for testing.
    prerequisites, -- Exported for testing.
  )
where

import Control.Monad (forM_, unless)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Writer.Strict (WriterT, runWriterT)
import Data.Either (fromLeft)
import Data.List (intercalate, nub)
import StrongPath (Abs, Dir, Path')
import System.Exit (ExitCode (..))
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec as AS
import Wasp.Generator.Common (GeneratedAppDir)
import qualified Wasp.Generator.DbGenerator as DbGenerator
import Wasp.Generator.InstalledNpmDeps (findNotInstalledNpmDeps)
import Wasp.Generator.Monad (GeneratorError (..), GeneratorWarning (..))
import qualified Wasp.Generator.NodeCommand as NodeCommand
import qualified Wasp.Generator.NodeCommands as NodeCommands
import qualified Wasp.Generator.SdkGenerator as SdkGenerator
import qualified Wasp.Job as J
import qualified Wasp.Message as Msg
import Wasp.Node.PackageManager (makeInstallCommand, showPackageManagerCommand)
import Wasp.NpmPackageNames (waspNpmPackageName)
import Wasp.Project.WaspNpmPackage (WaspNpmPackageScript (WaspDependencyLinksScript), waspNpmPackageScriptCommand)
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
  = CheckNpmDepsInstalled
  | LinkWaspDependencies
  | FormatPrismaSchema
  | GeneratePrismaClient
  | BuildSdk
  | TypeCheckUserCode
  deriving (Eq, Show, Enum, Bounded)

allSetupSteps :: [SetupStep]
allSetupSteps = [minBound .. maxBound]

-- | The prerequisite steps that must run before the provided step.
--
-- 'CheckNpmDepsInstalled' makes sure the project has the packages the
-- generated code needs, and 'LinkWaspDependencies' makes the generated code
-- find them, so the steps that use installed packages depend on both.
-- 'FormatPrismaSchema' matters for the steps that compare schema checksums.
prerequisites :: SetupStep -> [SetupStep]
prerequisites CheckNpmDepsInstalled = []
prerequisites LinkWaspDependencies = [CheckNpmDepsInstalled]
prerequisites FormatPrismaSchema = [LinkWaspDependencies]
prerequisites GeneratePrismaClient = [LinkWaspDependencies, FormatPrismaSchema]
-- Runs `tsc`, and the SDK imports the Prisma client.
prerequisites BuildSdk = [LinkWaspDependencies, GeneratePrismaClient]
-- Runs `tsc`, and the user code imports the SDK.
prerequisites TypeCheckUserCode = [LinkWaspDependencies, BuildSdk]

type Setup = ExceptT [GeneratorError] (WriterT [GeneratorWarning] IO)

-- | Runs the setup steps the goals need, each after its prerequisites.
-- Stops at the first step that fails.
setUpGeneratedApp :: [SetupGoal] -> AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> WriteOutput -> Setup ()
setUpGeneratedApp goals spec generatedAppDir sendMessage writeOutput =
  forM_ (resolveSetupSteps goals) $ \step ->
    runSetupStep step spec generatedAppDir sendMessage writeOutput

runSetup :: Setup a -> IO ([GeneratorWarning], [GeneratorError])
runSetup setupAction = do
  (result, warnings) <- runWriterT $ runExceptT setupAction
  return (warnings, fromLeft [] result)

-- | The steps the goals need, in correct execution order.
resolveSetupSteps :: [SetupGoal] -> [SetupStep]
resolveSetupSteps = withPrerequisites . concatMap stepsForGoal

stepsForGoal :: SetupGoal -> [SetupStep]
stepsForGoal PrismaCliReady = [LinkWaspDependencies, FormatPrismaSchema]
stepsForGoal SdkReady = [BuildSdk]
stepsForGoal UserCodeTypeChecked = [TypeCheckUserCode]

-- | The steps with all their prerequisites. Each step comes after its
-- prerequisites, and appears once.
withPrerequisites :: [SetupStep] -> [SetupStep]
withPrerequisites = nub . concatMap prerequisitesThenStep
  where
    prerequisitesThenStep step = concatMap prerequisitesThenStep (prerequisites step) ++ [step]

runSetupStep :: SetupStep -> AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> WriteOutput -> Setup ()
runSetupStep step spec generatedAppDir sendMessage writeOutput = case step of
  CheckNpmDepsInstalled -> checkNpmDepsInstalled spec
  LinkWaspDependencies -> linkWaspDependencies spec writeOutput
  FormatPrismaSchema -> formatPrismaSchema generatedAppDir
  GeneratePrismaClient -> generatePrismaClient spec generatedAppDir sendMessage writeOutput
  -- todo(filip): Should we consider building SDK as part of code generation?
  -- todo(filip): Avoid building on each setup if we don't need to.
  BuildSdk -> buildSdk generatedAppDir sendMessage writeOutput
  TypeCheckUserCode -> typeCheckUserCode spec sendMessage writeOutput

-- | Fails when a package the generated code needs isn't installed. Wasp
-- leaves installing to the user.
checkNpmDepsInstalled :: AppSpec -> Setup ()
checkNpmDepsInstalled spec = do
  notInstalledPackageNames <- liftIO $ findNotInstalledNpmDeps spec
  unless (null notInstalledPackageNames) $
    throwError
      [ GenericGeneratorError $
          "Your project lists these packages, but they are not installed: "
            ++ intercalate ", " notInstalledPackageNames
            ++ ". Run `"
            ++ showPackageManagerCommand (makeInstallCommand $ AS.packageManager spec)
            ++ "`."
      ]

-- | The generated code imports the packages that come with \@wasp/wasp. Only
-- some package managers put them where the generated code finds them, so
-- \@wasp/wasp links them into the generated app dir.
linkWaspDependencies :: AppSpec -> WriteOutput -> Setup ()
linkWaspDependencies spec writeOutput = do
  exitCode <- liftIO $ J.run writeOutput $ J.prefixWith J.Wasp $ J.fromProc linkProcess
  case exitCode of
    ExitSuccess -> return ()
    ExitFailure code ->
      throwError [GenericGeneratorError $ "Linking the packages of " ++ waspNpmPackageName ++ " into the generated code failed with exit code: " ++ show code]
  where
    linkProcess =
      NodeCommand.proc (AS.waspProjectDir spec) $
        waspNpmPackageScriptCommand WaspDependencyLinksScript []

formatPrismaSchema :: Path' Abs (Dir GeneratedAppDir) -> Setup ()
formatPrismaSchema generatedAppDir = do
  result <- liftIO $ DbGenerator.formatPrismaSchema generatedAppDir
  case result of
    Just generatorError -> throwError [generatorError]
    Nothing -> return ()

generatePrismaClient :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> WriteOutput -> Setup ()
generatePrismaClient spec generatedAppDir sendMessage writeOutput = do
  result <- liftIO $ do
    sendMessage $ Msg.Start "Generating Prisma client..."
    DbGenerator.generatePrismaClient writeOutput spec generatedAppDir
  case result of
    Just generatorError -> throwError [generatorError]
    Nothing -> liftIO $ sendMessage $ Msg.Success "Prisma client is up to date."

buildSdk :: Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> WriteOutput -> Setup ()
buildSdk generatedAppDir sendMessage writeOutput = do
  result <- liftIO $ do
    sendMessage $ Msg.Start "Building SDK..."
    SdkGenerator.buildSdk writeOutput generatedAppDir
  case result of
    Left errorMessage -> throwError [GenericGeneratorError errorMessage]
    Right () -> liftIO $ sendMessage $ Msg.Success "SDK built successfully."

typeCheckUserCode :: AppSpec -> Msg.SendMessage -> WriteOutput -> Setup ()
typeCheckUserCode spec sendMessage writeOutput = do
  exitCode <- liftIO $ do
    sendMessage $ Msg.Start "Type-checking user code..."
    J.run writeOutput $ J.prefixWith J.Wasp typeCheck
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

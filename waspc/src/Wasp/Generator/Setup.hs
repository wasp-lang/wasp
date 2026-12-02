module Wasp.Generator.Setup
  ( SetupGoal (..),
    allSetupGoals,
    setUpGeneratedApp,
    runSetup,
    SetupStep (..), -- Exported for testing.
    allSetupSteps, -- Exported for testing.
    resolveSetupSteps, -- Exported for testing.
    prerequisites, -- Exported for testing.
    SetupContext (..), -- Exported for testing.
    SetupStepOutcome (..), -- Exported for testing.
    initialSetupContext, -- Exported for testing.
    recordStepOutcome, -- Exported for testing.
    didStepRun, -- Exported for testing.
    isPrismaSchemaFormatNeeded, -- Exported for testing.
  )
where

import Control.Monad (foldM_)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Writer.Strict (WriterT, runWriterT, tell)
import Data.Either (fromLeft)
import Data.List (nub)
import Data.Maybe (maybeToList)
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
import Wasp.Generator.WriteFileDrafts (ChangedGeneratedAppPath)
import qualified Wasp.Job as J
import qualified Wasp.Message as Msg
import Wasp.Project.Db.Dev (devDatabaseEnvVars, findDevDatabaseUrl)

-- | Something a command needs from the generated app, after code generation.
data SetupGoal
  = PrismaCliReady
  | DbMigrationsChecked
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
  | WarnIfDbNeedsMigration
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
prerequisites WarnIfDbNeedsMigration = [InstallNpmDeps, FormatPrismaSchema]
prerequisites GeneratePrismaClient = [InstallNpmDeps, FormatPrismaSchema]
-- Runs `tsc`, and the SDK imports the Prisma client.
prerequisites BuildSdk = [InstallNpmDeps, GeneratePrismaClient]
-- Runs `tsc`, and the user code imports the SDK.
prerequisites TypeCheckUserCode = [InstallNpmDeps, BuildSdk]

type Setup = ExceptT [GeneratorError] (WriterT [GeneratorWarning] IO)

-- | What a setup step knows about the current compile, so it can skip work
-- that is already done.
data SetupContext = SetupContext
  { -- | The generated app paths that code generation wrote or deleted.
    _changedGeneratedAppPaths :: [ChangedGeneratedAppPath],
    -- | The earlier steps of this setup that ran, in order.
    _stepsThatRan :: [SetupStep]
  }
  deriving (Eq, Show)

-- | Whether a setup step did its work, or skipped it because it was already done.
data SetupStepOutcome = StepRan | StepSkipped
  deriving (Eq, Show)

initialSetupContext :: [ChangedGeneratedAppPath] -> SetupContext
initialSetupContext changedGeneratedAppPaths =
  SetupContext
    { _changedGeneratedAppPaths = changedGeneratedAppPaths,
      _stepsThatRan = []
    }

recordStepOutcome :: SetupStep -> SetupStepOutcome -> SetupContext -> SetupContext
recordStepOutcome step StepRan context = context {_stepsThatRan = _stepsThatRan context ++ [step]}
recordStepOutcome _ StepSkipped context = context

didStepRun :: SetupStep -> SetupContext -> Bool
didStepRun step context = step `elem` _stepsThatRan context

-- | Runs the setup steps the goals need, each after its prerequisites.
-- Stops at the first step that fails.
setUpGeneratedApp ::
  [SetupGoal] ->
  AppSpec ->
  Path' Abs (Dir GeneratedAppDir) ->
  [ChangedGeneratedAppPath] ->
  Msg.SendMessage ->
  Setup ()
setUpGeneratedApp goals spec generatedAppDir changedGeneratedAppPaths sendMessage =
  foldM_ runStepAndRecordOutcome (initialSetupContext changedGeneratedAppPaths) (resolveSetupSteps goals)
  where
    runStepAndRecordOutcome context step = do
      outcome <- runSetupStep step context spec generatedAppDir sendMessage
      return $ recordStepOutcome step outcome context

runSetup :: Setup a -> IO ([GeneratorWarning], [GeneratorError])
runSetup setupAction = do
  (result, warnings) <- runWriterT $ runExceptT setupAction
  return (warnings, fromLeft [] result)

-- | The steps the goals need, in correct execution order.
resolveSetupSteps :: [SetupGoal] -> [SetupStep]
resolveSetupSteps = withPrerequisites . concatMap stepsForGoal

stepsForGoal :: SetupGoal -> [SetupStep]
stepsForGoal PrismaCliReady = [InstallNpmDeps, FormatPrismaSchema]
stepsForGoal DbMigrationsChecked = [WarnIfDbNeedsMigration]
stepsForGoal SdkReady = [BuildSdk]
stepsForGoal UserCodeTypeChecked = [TypeCheckUserCode]

-- | The steps with all their prerequisites. Each step comes after its
-- prerequisites, and appears once.
withPrerequisites :: [SetupStep] -> [SetupStep]
withPrerequisites = nub . concatMap prerequisitesThenStep
  where
    prerequisitesThenStep step = concatMap prerequisitesThenStep (prerequisites step) ++ [step]

runSetupStep :: SetupStep -> SetupContext -> AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> Setup SetupStepOutcome
runSetupStep step context spec generatedAppDir sendMessage = case step of
  InstallNpmDeps -> installDependencies spec generatedAppDir sendMessage
  FormatPrismaSchema -> formatPrismaSchema context generatedAppDir
  -- A production build is deployed elsewhere, so there is no local database
  -- to check for pending migrations.
  WarnIfDbNeedsMigration
    | AS.isDevelopment spec -> warnIfDbNeedsMigration spec generatedAppDir
    | otherwise -> return StepSkipped
  GeneratePrismaClient -> generatePrismaClient spec generatedAppDir sendMessage
  -- todo(filip): Should we consider building SDK as part of code generation?
  -- todo(filip): Avoid building on each setup if we don't need to.
  BuildSdk -> buildSdk generatedAppDir sendMessage
  TypeCheckUserCode -> typeCheckUserCode spec sendMessage

installDependencies :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> Setup SetupStepOutcome
installDependencies spec generatedAppDir sendMessage = do
  result <- liftIO $ installNpmDependenciesWithInstallRecord spec generatedAppDir
  case result of
    Left npmInstallError -> throwError [npmInstallError]
    Right didInstall -> do
      liftIO $ sendMessage $ Msg.Success "Successfully completed npm install."
      return $ if didInstall then StepRan else StepSkipped

warnIfDbNeedsMigration :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Setup SetupStepOutcome
warnIfDbNeedsMigration spec generatedAppDir = do
  warning <- liftIO $ do
    envVars <- devDatabaseEnvVars <$> findDevDatabaseUrl spec
    DbGenerator.warnIfDbNeedsMigration envVars spec generatedAppDir
  tell $ maybeToList warning
  return StepRan

formatPrismaSchema :: SetupContext -> Path' Abs (Dir GeneratedAppDir) -> Setup SetupStepOutcome
formatPrismaSchema context generatedAppDir = do
  isFormatted <- liftIO $ DbGenerator.isPrismaSchemaFormatted generatedAppDir
  if isPrismaSchemaFormatNeeded context isFormatted
    then do
      result <- liftIO $ DbGenerator.formatPrismaSchema generatedAppDir
      case result of
        Just generatorError -> throwError [generatorError]
        Nothing -> return StepRan
    else return StepSkipped

-- | Whether to format the Prisma schema, given whether it is unchanged since
-- it was last formatted.
isPrismaSchemaFormatNeeded :: SetupContext -> Bool -> Bool
isPrismaSchemaFormatNeeded context isFormatted =
  -- A newly installed Prisma version might format the schema differently.
  not isFormatted || didStepRun InstallNpmDeps context

generatePrismaClient :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> Setup SetupStepOutcome
generatePrismaClient spec generatedAppDir sendMessage = do
  result <- liftIO $ do
    sendMessage $ Msg.Start "Generating Prisma client..."
    DbGenerator.generatePrismaClient spec generatedAppDir
  case result of
    Left generatorError -> throwError [generatorError]
    Right didGenerate -> do
      liftIO $ sendMessage $ Msg.Success "Prisma client is up to date."
      return $ if didGenerate then StepRan else StepSkipped

buildSdk :: Path' Abs (Dir GeneratedAppDir) -> Msg.SendMessage -> Setup SetupStepOutcome
buildSdk generatedAppDir sendMessage = do
  result <- liftIO $ do
    sendMessage $ Msg.Start "Building SDK..."
    SdkGenerator.buildSdk generatedAppDir
  case result of
    Left errorMessage -> throwError [GenericGeneratorError errorMessage]
    Right () -> do
      liftIO $ sendMessage $ Msg.Success "SDK built successfully."
      return StepRan

typeCheckUserCode :: AppSpec -> Msg.SendMessage -> Setup SetupStepOutcome
typeCheckUserCode spec sendMessage = do
  exitCode <- liftIO $ do
    sendMessage $ Msg.Start "Type-checking user code..."
    J.run $ J.prefixWith J.Wasp typeCheck
  case exitCode of
    ExitSuccess -> do
      liftIO $ sendMessage $ Msg.Success "User code type-checked successfully."
      return StepRan
    ExitFailure code ->
      throwError [GenericGeneratorError $ "User code type-check failed with exit code: " ++ show code]
  where
    typeCheck :: J.Job ExitCode
    typeCheck =
      J.fromProc $
        NodeCommand.proc
          (AS.waspProjectDir spec)
          (NodeCommands.typeCheckUserCode $ AS.srcTsConfigPath spec)

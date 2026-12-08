-- | "Project" here stands for a Wasp source project, and this module offers
-- logic for operating on and processing a Wasp source project, as a whole.
module Wasp.Project
  ( WaspProjectDir,
    CompileResult (..),
    compileResultWarningsAndErrors,
    compile,
    CompileError,
    CompileWarning,
    analyzeWaspProject,
    checkDbMigrationStatus,
    warnIfDbNeedsMigration,
    compileAndRenderDockerfile,
  )
where

import Control.Arrow (ArrowChoice (left))
import Data.Either (fromLeft)
import Data.List.NonEmpty (toList)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import StrongPath (Abs, Dir, Path')
import qualified Wasp.AppSpec as AS
import Wasp.CompileOptions (CompileOptions (sendMessage, setupGoals, writeJobOutput))
import qualified Wasp.Generator as Generator
import qualified Wasp.Generator.DbGenerator as DbGenerator
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus, dbMigrationWarning)
import qualified Wasp.Generator.DockerGenerator as DockerGenerator
import Wasp.Generator.WriteFileDrafts (ChangedGeneratedAppPath)
import Wasp.Project.Analyze (analyzeWaspProject)
import Wasp.Project.Common (CompileError, CompileWarning, WaspProjectDir)
import Wasp.Project.Db.Dev (devDatabaseEnvVars, findDevDatabaseUrl)
import qualified Wasp.Project.Env as Project.Env
import Wasp.Util.IO.Process (WriteOutput)

data CompileResult = CompileResult
  { _compileWarnings :: [CompileWarning],
    _compileOutcome :: Either [CompileError] AS.AppSpec,
    _compileChangedGeneratedAppPaths :: [ChangedGeneratedAppPath]
  }

compileResultWarningsAndErrors :: CompileResult -> ([CompileWarning], [CompileError])
compileResultWarningsAndErrors compileResult = (_compileWarnings compileResult, fromLeft [] $ _compileOutcome compileResult)

compile ::
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir Generator.GeneratedAppDir) ->
  CompileOptions ->
  IO CompileResult
compile waspDir outDir options = do
  compileResult <-
    analyzeWaspProject waspDir options >>= \case
      (Left analyzerErrors, analyzerWarnings) ->
        return
          CompileResult
            { _compileWarnings = analyzerWarnings,
              _compileOutcome = Left analyzerErrors,
              _compileChangedGeneratedAppPaths = []
            }
      (Right appSpec, analyzerWarnings) -> do
        generateResult <- generateCode appSpec outDir options
        return
          generateResult
            { _compileWarnings = _compileWarnings generateResult <> analyzerWarnings
            }
  dotEnvWarnings <- maybeToList <$> Project.Env.warnIfTheDotEnvPresent waspDir
  return compileResult {_compileWarnings = _compileWarnings compileResult <> dotEnvWarnings}

generateCode ::
  AS.AppSpec ->
  Path' Abs (Dir Generator.GeneratedAppDir) ->
  CompileOptions ->
  IO CompileResult
generateCode appSpec outDir options = do
  (generatorWarnings, generatorErrors, changedGeneratedAppPaths) <-
    Generator.writeWebAppCode appSpec outDir (sendMessage options) (writeJobOutput options) (setupGoals options)
  return
    CompileResult
      { _compileWarnings = show <$> generatorWarnings,
        _compileOutcome = if null generatorErrors then Right appSpec else Left $ show <$> generatorErrors,
        _compileChangedGeneratedAppPaths = changedGeneratedAppPaths
      }

-- | Checks whether the dev database needs a migration, returning both the
-- structured status and any corresponding warning.
-- Needs 'PrismaCliReady'.
checkDbMigrationStatus ::
  WriteOutput ->
  AS.AppSpec ->
  Path' Abs (Dir Generator.GeneratedAppDir) ->
  IO (DbMigrationStatus, [CompileWarning])
checkDbMigrationStatus writeOutput appSpec outDir = do
  envVars <- devDatabaseEnvVars <$> findDevDatabaseUrl appSpec
  dbMigrationStatus <- DbGenerator.checkDbMigrationStatus writeOutput envVars appSpec outDir
  return (dbMigrationStatus, map show $ maybeToList $ dbMigrationWarning dbMigrationStatus)

-- | Warns if the dev database needs a migration.
-- Needs 'PrismaCliReady'.
warnIfDbNeedsMigration :: WriteOutput -> AS.AppSpec -> Path' Abs (Dir Generator.GeneratedAppDir) -> IO [CompileWarning]
warnIfDbNeedsMigration writeOutput appSpec outDir =
  snd <$> checkDbMigrationStatus writeOutput appSpec outDir

compileAndRenderDockerfile :: Path' Abs (Dir WaspProjectDir) -> CompileOptions -> IO (Either [CompileError] Text)
compileAndRenderDockerfile waspDir compileOptions = do
  (appSpecOrAnalyzerErrors, _analyzerWarnings) <- analyzeWaspProject waspDir compileOptions
  case appSpecOrAnalyzerErrors of
    Left errors -> return $ Left errors
    Right appSpec -> do
      dockerfileOrGeneratorErrors <- DockerGenerator.compileAndRenderDockerfile appSpec
      return $ Control.Arrow.left (map show . toList) dockerfileOrGeneratorErrors

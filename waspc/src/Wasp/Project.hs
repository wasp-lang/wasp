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
import Wasp.AppSpec qualified as AS
import Wasp.CompileOptions (CompileOptions (reporter, setupGoals))
import Wasp.Generator qualified as Generator
import Wasp.Generator.DbGenerator qualified as DbGenerator
import Wasp.Generator.DockerGenerator qualified as DockerGenerator
import Wasp.Generator.Monad (generatorErrorToProblem, generatorWarningToProblem)
import Wasp.Generator.WriteFileDrafts (ChangedGeneratedAppPath)
import Wasp.Project.Analyze (analyzeWaspProject)
import Wasp.Project.Common (CompileError, CompileWarning, WaspProjectDir)
import Wasp.Project.Db.Dev (devDatabaseEnvVars, findDevDatabaseUrl)
import Wasp.Project.Env qualified as Project.Env

data CompileResult = CompileResult
  { compileWarnings :: [CompileWarning],
    compileOutcome :: Either [CompileError] AS.AppSpec,
    compileChangedGeneratedAppPaths :: [ChangedGeneratedAppPath]
  }

compileResultWarningsAndErrors :: CompileResult -> ([CompileWarning], [CompileError])
compileResultWarningsAndErrors compileResult = (compileResult.compileWarnings, fromLeft [] compileResult.compileOutcome)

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
            { compileWarnings = analyzerWarnings,
              compileOutcome = Left analyzerErrors,
              compileChangedGeneratedAppPaths = []
            }
      (Right appSpec, analyzerWarnings) -> do
        generateResult <- generateCode appSpec outDir options
        return
          generateResult
            { compileWarnings = generateResult.compileWarnings <> analyzerWarnings
            }
  dotEnvWarnings <- maybeToList <$> Project.Env.warnIfTheDotEnvPresent waspDir
  return compileResult {compileWarnings = compileResult.compileWarnings <> dotEnvWarnings}

generateCode ::
  AS.AppSpec ->
  Path' Abs (Dir Generator.GeneratedAppDir) ->
  CompileOptions ->
  IO CompileResult
generateCode appSpec outDir options = do
  (generatorWarnings, generatorErrors, changedGeneratedAppPaths) <-
    Generator.writeWebAppCode appSpec outDir options.reporter options.setupGoals
  return
    CompileResult
      { compileWarnings = generatorWarningToProblem <$> generatorWarnings,
        compileOutcome = if null generatorErrors then Right appSpec else Left $ generatorErrorToProblem <$> generatorErrors,
        compileChangedGeneratedAppPaths = changedGeneratedAppPaths
      }

-- | Warns if the dev database needs a migration.
-- Needs 'PrismaCliReady'.
warnIfDbNeedsMigration :: AS.AppSpec -> Path' Abs (Dir Generator.GeneratedAppDir) -> IO [CompileWarning]
warnIfDbNeedsMigration appSpec outDir = do
  envVars <- devDatabaseEnvVars <$> findDevDatabaseUrl appSpec
  map generatorWarningToProblem . maybeToList <$> DbGenerator.warnIfDbNeedsMigration envVars appSpec outDir

compileAndRenderDockerfile :: Path' Abs (Dir WaspProjectDir) -> CompileOptions -> IO (Either [CompileError] Text)
compileAndRenderDockerfile waspDir compileOptions = do
  (appSpecOrAnalyzerErrors, _analyzerWarnings) <- analyzeWaspProject waspDir compileOptions
  case appSpecOrAnalyzerErrors of
    Left errors -> return $ Left errors
    Right appSpec -> do
      dockerfileOrGeneratorErrors <- DockerGenerator.compileAndRenderDockerfile appSpec
      return $ Control.Arrow.left (map generatorErrorToProblem . toList) dockerfileOrGeneratorErrors

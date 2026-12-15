module Wasp.Cli.Command.Compile
  ( CompileResult (..),
    compileIO,
    compileCommand,
    compile,
    compileWithOptions,
    compileIOWithOptions,
    defaultCompileOptions,
    withSetupGoals,
    reportCompilationResult,
    reportWarningsAndErrorsIfAny,
    analyze,
    analyzeWithOptions,
  )
where

import Control.Monad (unless, void, when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (intercalate)
import StrongPath (Abs, Dir, Path', (</>))
import StrongPath qualified as SP
import Wasp.AppSpec qualified as AS
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Message (runTaskC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Command.Require.WaspSpecAvailable (WaspSpecAvailable (WaspSpecAvailable))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.ProjectLock qualified as ProjectLock
import Wasp.CompileOptions (CompileOptions (..))
import Wasp.Generator qualified
import Wasp.Generator.Setup (SetupGoal, allSetupGoals)
import Wasp.Generator.WaspInfo qualified as WaspInfo
import Wasp.Message qualified as Msg
import Wasp.Project (CompileError, CompileResult (..), CompileWarning, WaspProjectDir, compileResultWarningsAndErrors)
import Wasp.Project qualified
import Wasp.Project.BuildType qualified as BuildType
import Wasp.Project.Common (generatedAppDirInWaspProjectDir)
import Wasp.Reporter (Reporter (..))
import Wasp.Util.IO (doesDirectoryExist, removeDirectory)

-- | Meant for the standalone `wasp compile` command: commands that hold the
-- project lock themselves should call 'compile' instead.
compileCommand :: Command ()
compileCommand = void $ ProjectLock.acquireExclusive compile

-- | Same like 'compileWithOptions', but with default compile options.
compile :: Command ([CompileWarning], AS.AppSpec)
compile = do
  -- TODO: Consider a way to remove the redundancy of finding the project root
  -- here and in compileWithOptions. One option could be to add this to defaultCompileOptions
  -- add make externalCodeDirPath a helper function, along with any others we typically need.
  InWaspProject waspProjectDir <- require
  WaspSpecAvailable <- require
  console <- getConsole
  compileWithOptions $ defaultCompileOptions console waspProjectDir

-- | Compiles Wasp project that the current working directory is part of.
-- Does all the steps, from analysis to generation, and at the end writes generated code
-- to the disk, to the .wasp dir.
-- At the end, prints a report on how compilation went (by printing warnings, errors,
-- success/failure message, ...).
-- Finally, throws if there was a compile error, otherwise returns any compile warnings
-- along with the AppSpec it compiled.
compileWithOptions :: CompileOptions -> Command ([CompileWarning], AS.AppSpec)
compileWithOptions options = do
  ValidNodeAndProjectPackageManager <- require
  InWaspProject waspProjectDir <- require

  let outDir = waspProjectDir </> generatedAppDirInWaspProjectDir

  generatedAppIsCompatible <-
    liftIO $ options.buildType `WaspInfo.isCompatibleWithExistingBuildAt` outDir

  outDirExists <- liftIO $ doesDirectoryExist outDir

  when (outDirExists && not generatedAppIsCompatible)
    $ runTaskC
      ("Clearing the content of the " ++ SP.fromRelDir generatedAppDirInWaspProjectDir ++ " directory...")
      ("Successfully cleared the contents of the " ++ SP.fromRelDir generatedAppDirInWaspProjectDir ++ " directory.")
      ("Failed to clear the " ++ SP.fromRelDir generatedAppDirInWaspProjectDir ++ " directory")
    $ liftIO
    $ removeDirectory outDir

  (warnings, appSpec) <-
    runTaskC "Compiling wasp project..." successfulCompileText "Compilation failed" $ do
      compileResult <- liftIO $ compileIOWithOptions options waspProjectDir outDir
      let (warnings, errors) = compileResultWarningsAndErrors compileResult
      case compileResult.compileOutcome of
        Right appSpec -> return (warnings, appSpec)
        Left compileErrors -> do
          console <- getConsole
          liftIO $ reportCompilationResult console.reporter (warnings, errors)
          throwError
            $ CommandError "Compilation of wasp project failed"
            $ show (length compileErrors) ++ " errors found"
  console <- getConsole
  liftIO $ reportWarningsIfAny console.reporter warnings
  return (warnings, appSpec)

-- | Given any compile warnings and errors, prints information about how compilation went:
-- reports it as success if there was no errors, or if a failure if there were errors,
-- also shows any warnings (and errors), ... .
-- Normally you will want to call this function after compile step is done and you want
-- to report to user how it went.
--
-- Don't call it for a successful compile that runs as a task with
-- 'successfulCompileText' as its success text: the task says that itself, so
-- the line would show up twice.
--
-- FIXME: Find a better system for enforcing this.
reportCompilationResult :: Reporter -> ([CompileWarning], [CompileError]) -> IO ()
reportCompilationResult reporter (warns, errs) = do
  if null errs
    then reporter.send $ Msg.Success successfulCompileText
    else reportErrorsIfAny reporter errs
  reportWarningsIfAny reporter warns

successfulCompileText :: String
successfulCompileText = "Your wasp project has successfully compiled."

reportWarningsAndErrorsIfAny :: Reporter -> ([CompileWarning], [CompileError]) -> IO ()
reportWarningsAndErrorsIfAny reporter (warns, errs) = do
  reportWarningsIfAny reporter warns
  reportErrorsIfAny reporter errs

reportWarningsIfAny :: Reporter -> [CompileWarning] -> IO ()
reportWarningsIfAny reporter warns = do
  unless (null warns)
    $ reporter.send
    $ Msg.Warning compilationWarningsTitle
    $ formatErrorOrWarningMessages warns

reportErrorsIfAny :: Reporter -> [CompileError] -> IO ()
reportErrorsIfAny reporter errs = do
  unless (null errs)
    $ reporter.send
    $ Msg.Failure "Your wasp project failed to compile"
    $ formatErrorOrWarningMessages errs

formatErrorOrWarningMessages :: [String] -> String
formatErrorOrWarningMessages = intercalate "\n" . map ("- " ++)

compilationWarningsTitle :: String
compilationWarningsTitle = "Your wasp project reported following warnings during compilation"

analysisErrorsTitle :: [CompileError] -> String
analysisErrorsTitle errors = "Analyzing wasp project failed, " <> show (length errors) <> " errors found"

-- | Compiles Wasp source code in waspProjectDir directory and generates a project
--   in given outDir directory.
compileIO ::
  Console ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir Wasp.Generator.GeneratedAppDir) ->
  IO CompileResult
compileIO console waspProjectDir outDir =
  compileIOWithOptions (defaultCompileOptions console waspProjectDir) waspProjectDir outDir

compileIOWithOptions ::
  CompileOptions ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir Wasp.Generator.GeneratedAppDir) ->
  IO CompileResult
compileIOWithOptions options waspProjectDir outDir =
  Wasp.Project.compile waspProjectDir outDir options

defaultCompileOptions :: Console -> Path' Abs (Dir WaspProjectDir) -> CompileOptions
defaultCompileOptions console waspProjectDir =
  CompileOptions
    { waspProjectDir,
      buildType = BuildType.Development,
      reporter = console.reporter,
      writeJobOutput = console.writeRawOutput,
      setupGoals = allSetupGoals
    }

withSetupGoals :: [SetupGoal] -> CompileOptions -> CompileOptions
withSetupGoals goals options = options {setupGoals = goals}

analyze :: Path' Abs (Dir WaspProjectDir) -> Command AS.AppSpec
analyze waspProjectDir = do
  console <- getConsole
  analyzeWithOptions waspProjectDir $ defaultCompileOptions console waspProjectDir

-- | Analyzes Wasp project that the current working directory is a part of and returns
-- AppSpec. So same like compilation, but it stops before any code generation.
-- Throws if there were any compilation errors.
analyzeWithOptions :: Path' Abs (Dir WaspProjectDir) -> CompileOptions -> Command AS.AppSpec
analyzeWithOptions waspProjectDir options = do
  (appSpecOrErrors, warnings) <- liftIO $ Wasp.Project.analyzeWaspProject waspProjectDir options
  console <- getConsole
  liftIO $ reportWarningsIfAny console.reporter warnings
  case appSpecOrErrors of
    Left errors ->
      throwError $
        CommandError (analysisErrorsTitle errors) (formatErrorOrWarningMessages errors)
    Right spec -> return spec

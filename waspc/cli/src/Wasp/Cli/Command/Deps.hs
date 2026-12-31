module Wasp.Cli.Command.Deps
  ( deps,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Wasp.AppSpec (AppSpec)
import Wasp.Cli.Command (Command, getConsole, require, singleProblemError)
import Wasp.Cli.Command.Compile (defaultCompileOptions)
import Wasp.Cli.Command.Message (cliWriteLineC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.WaspSpecAvailable (WaspSpecAvailable (WaspSpecAvailable))
import Wasp.Cli.Console (Console (..))
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.NpmDependencies qualified as N
import Wasp.Generator.ServerGenerator qualified as ServerGenerator
import Wasp.Problem (describeProblem)
import Wasp.Project (analyzeWaspProject)
import Wasp.Util.TextStyle qualified as TextStyle

deps :: Command ()
deps = do
  InWaspProject waspProjectDir <- require
  WaspSpecAvailable <- require
  console <- getConsole
  (appSpecOrAnalyzerErrors, _analyzerWarnings) <-
    liftIO $ analyzeWaspProject waspProjectDir (defaultCompileOptions console.reporter waspProjectDir)
  appSpec <-
    either
      (throwError . singleProblemError "Determining dependencies failed due to a compilation error in your Wasp project" . unwords . map describeProblem)
      return
      appSpecOrAnalyzerErrors

  cliWriteLineC $ depsMessage appSpec

depsMessage :: AppSpec -> String
depsMessage appSpec =
  unlines $
    [ "",
      TextStyle.styleStrong "Below are listed the dependencies that Wasp uses in your project. You can import and use these directly in the code as if you specified them yourself, but you can't change their versions.",
      ""
    ]
      ++ printDeps
        "Server dependencies:"
        (ServerGenerator.npmDepsFromWasp appSpec).fromWasp.dependencies
      ++ [""]
      ++ printDeps
        "Server devDependencies:"
        (ServerGenerator.npmDepsFromWasp appSpec).fromWasp.devDependencies

printDeps :: String -> [Npm.Dependency.Dependency] -> [String]
printDeps dependenciesTitle dependencies =
  TextStyle.styleTitle dependenciesTitle : map printDep dependencies

printDep :: Npm.Dependency.Dependency -> String
printDep dep =
  styleDependencyName dep.name
    ++ "@"
    ++ styleDependencyVersion dep.version
  where
    styleDependencyName = TextStyle.applyStyles [TextStyle.Cyan]
    styleDependencyVersion = TextStyle.applyStyles [TextStyle.Yellow]

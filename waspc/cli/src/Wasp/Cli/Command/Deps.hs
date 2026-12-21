module Wasp.Cli.Command.Deps
  ( deps,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Set qualified as Set
import Wasp.AppSpec (AppSpec)
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Compile (defaultCompileOptions)
import Wasp.Cli.Command.Message (cliWriteLineC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.WaspSpecAvailable (WaspSpecAvailable (WaspSpecAvailable))
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.NpmDependencies qualified as N
import Wasp.Generator.ServerGenerator qualified as ServerGenerator
import Wasp.Generator.WaspLibs.AvailableLibs qualified as AvailableLibs
import Wasp.Generator.WaspLibs.WaspLib qualified as WaspLib
import Wasp.Project (analyzeWaspProject)
import Wasp.Util.TextStyle qualified as TextStyle

deps :: Command ()
deps = do
  InWaspProject waspProjectDir <- require
  WaspSpecAvailable <- require
  console <- getConsole
  (appSpecOrAnalyzerErrors, _analyzerWarnings) <-
    liftIO $ analyzeWaspProject waspProjectDir (defaultCompileOptions console waspProjectDir)
  appSpec <-
    either
      (throwError . CommandError "Determining dependencies failed due to a compilation error in your Wasp project" . unwords)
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
        (filterOutWaspLibDeps (ServerGenerator.npmDepsFromWasp appSpec).fromWasp.dependencies)
      ++ [""]
      ++ printDeps
        "Server devDependencies:"
        (filterOutWaspLibDeps (ServerGenerator.npmDepsFromWasp appSpec).fromWasp.devDependencies)
  where
    waspLibPackageNames = Set.fromList $ map WaspLib.packageName AvailableLibs.waspLibs
    filterOutWaspLibDeps = filter ((`Set.notMember` waspLibPackageNames) . Npm.Dependency.name)

printDeps :: String -> [Npm.Dependency.Dependency] -> [String]
printDeps dependenciesTitle dependencies =
  TextStyle.styleTitle dependenciesTitle : map printDep dependencies

printDep :: Npm.Dependency.Dependency -> String
printDep dep =
  styleDependencyName dep.name
    ++ "@"
    ++ styleDependencyVersion dep.version

styleDependencyName :: String -> String
styleDependencyName = TextStyle.applyStyles [TextStyle.Cyan]

styleDependencyVersion :: String -> String
styleDependencyVersion = TextStyle.applyStyles [TextStyle.Yellow]

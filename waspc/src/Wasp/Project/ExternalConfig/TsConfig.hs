module Wasp.Project.ExternalConfig.TsConfig
  ( parseAndValidateTsConfigFile,
    sdkImportAliasValidator,
    specImportAliasValidator,
    -- Exported only for testing
    validateTsConfig,
  )
where

import Control.Arrow (left)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, withExceptT)
import Data.Either.Extra (maybeToEither)
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust)
import StrongPath (Abs, Dir, File, Path', Rel, fromRelFile, toFilePath, (</>))
import StrongPath qualified as SP
import System.Exit (ExitCode (..))
import System.Process qualified as P
import Validation (Validation (..), eitherToValidation)
import Wasp.ExternalConfig.TsConfig (TsConfigFile)
import Wasp.ExternalConfig.TsConfig qualified as T
import Wasp.Generator.NodeCommand qualified as NodeCommand
import Wasp.Generator.SdkGenerator.Common (sdkRootDirInGeneratedAppDir)
import Wasp.Job.CreateProcess qualified as J
import Wasp.NpmPackageNames (waspNpmPackageName)
import Wasp.Project.Common (CompileError, WaspProjectDir, findFileInWaspProjectDir, generatedAppDirInWaspProjectDir)
import Wasp.Project.WaspNpmPackage (WaspNpmPackageScript (WaspTsConfigReaderScript), waspNpmPackageScriptCommand)
import Wasp.Util (indent)
import Wasp.Util.Aeson (decodeFromString)
import Wasp.Validator qualified as V

parseAndValidateTsConfigFile ::
  (TsConfigFile f) =>
  V.Validator T.TsConfig ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' (Rel WaspProjectDir) (File f) ->
  IO (Validation [CompileError] T.TsConfig)
parseAndValidateTsConfigFile validator waspDir tsConfigPathInProject =
  fmap eitherToValidation . runExceptT $ do
    absTsConfigPath <- withExceptT (: []) $ ExceptT absTsConfigPathOrError
    tsConfigContents <- withExceptT (: []) $ ExceptT $ readTsConfigFile waspDir absTsConfigPath
    case validateTsConfig validator tsConfigFileName tsConfigContents of
      [] -> return tsConfigContents
      errors -> liftEither $ Left errors
  where
    absTsConfigPathOrError = maybeToEither fileNotFoundMessage <$> findFileInWaspProjectDir waspDir tsConfigPathInProject
    fileNotFoundMessage = "Couldn't find " ++ tsConfigFileName ++ " in the " ++ toFilePath waspDir ++ " directory"
    tsConfigFileName = fromRelFile tsConfigPathInProject

-- | Reads the tsconfig with everything it extends applied, so it doesn't matter
-- in which file the user sets an option. TypeScript ignores the letter case of
-- options like `target`, so they come in lowercase.
readTsConfigFile :: Path' Abs (Dir WaspProjectDir) -> Path' Abs (File f) -> IO (Either String T.TsConfig)
readTsConfigFile waspDir tsConfigFile = do
  createProcess <- J.asCreateProcess $ NodeCommand.proc waspDir readerCommand
  (exitCode, output, errorOutput) <- P.readCreateProcessWithExitCode createProcess ""
  return $ left ((errorMessagePrefix ++) . indent 2) $ case exitCode of
    ExitSuccess -> decodeFromString output
    ExitFailure _ -> Left errorOutput
  where
    readerCommand = waspNpmPackageScriptCommand WaspTsConfigReaderScript [SP.fromAbsFile tsConfigFile]
    errorMessagePrefix = "Failed to read '" ++ fromRelFile (SP.basename tsConfigFile) ++ "':\n"

-- | The generated SDK isn't a package in `node_modules`, so TypeScript finds
-- the `wasp/*` imports through `paths`. \@wasp/wasp comes with a tsconfig that
-- sets them.
--
-- TypeScript doesn't merge the `paths` of several tsconfigs, the last ones
-- replace the others. So a tsconfig with its own `paths` has to repeat the one
-- for the SDK.
sdkImportAliasValidator :: V.Validator T.CompilerOptions
sdkImportAliasValidator = V.inField ("paths", T.paths) $ \paths ->
  if (paths >>= M.lookup sdkImportPattern) == Just [sdkDistGlobInProjectDir]
    then V.success
    else
      V.failure $
        "TypeScript can't find the `wasp/*` imports. Extend "
          ++ show importAliasesTsConfigPath
          ++ ". If you set your own `paths`, they replace the ones from there, so also add "
          ++ (show sdkImportPattern ++ ": " ++ show ["./" ++ sdkDistGlobInProjectDir])
          ++ " to them."
  where
    sdkImportPattern = "wasp/*"
    -- Keep in sync with @packages/wasp/tsconfig.paths.json@.
    sdkDistGlobInProjectDir = sdkRootDirInProjectDir ++ "dist/*"
    sdkRootDirInProjectDir =
      SP.fromRelDirP . fromJust . SP.relDirToPosix $
        generatedAppDirInWaspProjectDir </> sdkRootDirInGeneratedAppDir

-- | \@wasp/wasp comes with a tsconfig that maps the Wasp Spec imports to the
-- package's own files. Those are in a different place under each package
-- manager, so there is no `paths` entry the user could repeat.
specImportAliasValidator :: V.Validator T.CompilerOptions
specImportAliasValidator = V.inField ("paths", T.paths) $ \paths ->
  if maybe False (M.member "wasp/spec") paths
    then V.success
    else
      V.failure $
        "TypeScript can't find the `wasp/spec` import. Extend "
          ++ show importAliasesTsConfigPath
          ++ " and don't set your own `paths` here, because they replace the ones from there."

importAliasesTsConfigPath :: String
importAliasesTsConfigPath = waspNpmPackageName ++ "/tsconfig.paths.json"

validateTsConfig :: V.Validator T.TsConfig -> String -> T.TsConfig -> [CompileError]
validateTsConfig validator tsConfigFileName tsConfigContents =
  show <$> V.execValidator (V.withFileName tsConfigFileName validator) tsConfigContents

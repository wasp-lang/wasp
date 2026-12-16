module Wasp.Project.ExternalConfig.TsConfig
  ( parseAndValidateTsConfigFile,
    extendsImportAliasesValidator,
    sdkImportAliasValidator,
    noCustomPathsValidator,
    -- Exported only for testing
    validateTsConfig,
  )
where

import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, withExceptT)
import Data.Either.Extra (maybeToEither)
import Data.Map.Strict qualified as M
import Data.Maybe (isJust)
import StrongPath (Abs, Dir, File, Path', Rel, fromRelFile, toFilePath)
import Validation (Validation (..), eitherToValidation)
import Wasp.ExternalConfig.TsConfig (TsConfigFile, parseTsConfigFile)
import Wasp.ExternalConfig.TsConfig qualified as T
import Wasp.NpmPackageNames (waspNpmPackageName)
import Wasp.Project.Common (CompileError, WaspProjectDir, findFileInWaspProjectDir)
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
    tsConfigContents <- withExceptT (: []) $ ExceptT $ parseTsConfigFile absTsConfigPath
    case validateTsConfig validator tsConfigFileName tsConfigContents of
      [] -> return tsConfigContents
      errors -> liftEither $ Left errors
  where
    absTsConfigPathOrError = maybeToEither fileNotFoundMessage <$> findFileInWaspProjectDir waspDir tsConfigPathInProject
    fileNotFoundMessage = "Couldn't find " ++ tsConfigFileName ++ " in the " ++ toFilePath waspDir ++ " directory"
    tsConfigFileName = fromRelFile tsConfigPathInProject

-- | The generated SDK and the Wasp Spec aren't packages in `node_modules`, so
-- TypeScript finds the `wasp/*` imports through `paths`. \@wasp/wasp comes
-- with a tsconfig that sets them.
extendsImportAliasesValidator :: V.Validator T.TsConfig
extendsImportAliasesValidator =
  V.inField ("extends", fmap T.extendedConfigPaths . T.extends)
    $ V.requiredWith ("Must extend " ++ show importAliasesTsConfigPath ++ ", so TypeScript can find the `wasp/*` imports.")
    $ V.containsAll [importAliasesTsConfigPath]
  where
    importAliasesTsConfigPath = waspNpmPackageName ++ "/tsconfig.paths.json"

-- | TypeScript doesn't merge `paths` with the extended config's, it replaces
-- them. So a tsconfig with its own `paths` has to repeat the one for the SDK.
-- It doesn't need the ones for the Wasp Spec, which only `*.wasp.ts` files
-- import, and those belong to the other tsconfig.
sdkImportAliasValidator :: V.Validator T.TsConfig
sdkImportAliasValidator tsConfig = case tsConfig.compilerOptions >>= (.paths) of
  Nothing -> extendsImportAliasesValidator tsConfig
  Just paths
    | M.lookup sdkImportPattern paths `elem` map Just [[sdkPath], [sdkPathWithConfigDir]] -> V.success
    | otherwise ->
        V.withFieldName "compilerOptions" . V.withFieldName "paths" . V.failure $
          "Your `paths` replace the ones that come with Wasp, so they must contain "
            ++ (show sdkImportPattern ++ ": " ++ show [sdkPath])
            ++ " for TypeScript to find the `wasp/*` imports."
  where
    sdkImportPattern = "wasp/*"
    sdkPath = "./" ++ sdkDistGlobInProjectDir
    -- Means the same in a tsconfig in the project's dir.
    sdkPathWithConfigDir = "${configDir}/" ++ sdkDistGlobInProjectDir
    sdkDistGlobInProjectDir = ".wasp/out/sdk/wasp/dist/*"

-- | For the tsconfigs whose `paths` Wasp has no single entry to ask for.
noCustomPathsValidator :: V.Validator T.CompilerOptions
noCustomPathsValidator = V.inField ("paths", T.paths) $ \paths ->
  if isJust paths
    then V.failure "Wasp doesn't support custom `paths` here, because they would replace the ones that map the `wasp/*` imports."
    else V.success

validateTsConfig :: V.Validator T.TsConfig -> String -> T.TsConfig -> [CompileError]
validateTsConfig validator tsConfigFileName tsConfigContents =
  show <$> V.execValidator (V.withFileName tsConfigFileName validator) tsConfigContents

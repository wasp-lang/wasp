module Wasp.Project.ExternalConfig.WaspTsConfig
  ( parseAndValidateWaspTsConfig,

    -- * Exported for testing only
    waspTsConfigValidator,
  )
where

import StrongPath (Abs, Dir, File, Path', Rel)
import Validation (Validation (..))
import qualified Wasp.ExternalConfig.TsConfig as T
import Wasp.Project.Common (CompileError, WaspProjectDir, WaspTsConfigFile, waspTsFilesGlob)
import Wasp.Project.ExternalConfig.TsConfig (extendsImportAliasesValidator, noCustomPathsValidator, parseAndValidateTsConfigFile)
import qualified Wasp.Validator as V

parseAndValidateWaspTsConfig ::
  Path' Abs (Dir WaspProjectDir) ->
  Path' (Rel WaspProjectDir) (File WaspTsConfigFile) ->
  IO (Validation [CompileError] T.TsConfig)
parseAndValidateWaspTsConfig = parseAndValidateTsConfigFile waspTsConfigValidator

waspTsConfigValidator :: V.Validator T.TsConfig
waspTsConfigValidator =
  V.all
    [ extendsImportAliasesValidator,
      V.inField ("include", T.include) $ V.required $ V.containsAll [waspTsFilesGlob, ".wasp/out/types/spec"],
      V.inField ("compilerOptions", T.compilerOptions) $ V.required compilerOptionsValidator
    ]
  where
    compilerOptionsValidator :: V.Validator T.CompilerOptions
    compilerOptionsValidator =
      V.all
        [ V.inField ("target", T.target) $ V.eqJust "ES2025",
          V.inField ("module", T._module) $ V.eqJust "esnext",
          V.inField ("moduleResolution", T.moduleResolution) $ V.eqJust "bundler",
          V.inField ("jsx", T.jsx) $ V.eqJust "preserve",
          V.inField ("strict", T.strict) $ V.eqJust True,
          V.inField ("isolatedModules", T.isolatedModules) $ V.eqJust True,
          V.inField ("moduleDetection", T.moduleDetection) $ V.eqJust "force",
          V.inField ("skipLibCheck", T.skipLibCheck) $ V.eqJust True,
          V.inField ("allowJs", T.allowJs) $ V.eqJust True,
          V.inField ("noEmit", T.noEmit) $ V.eqJust True,
          V.inField ("lib", T.lib) $ V.eqJust ["ES2025"],
          -- From TypeScript 6 onwards, we need to manually specify which
          -- packages' globals we want to load.
          V.inField ("types", T.types) $ V.required $ V.containsAll ["node"],
          noCustomPathsValidator
        ]

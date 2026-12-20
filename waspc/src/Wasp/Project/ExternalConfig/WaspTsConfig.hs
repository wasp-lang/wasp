module Wasp.Project.ExternalConfig.WaspTsConfig
  ( parseAndValidateWaspTsConfig,

    -- * Exported for testing only
    waspTsConfigValidator,
  )
where

import StrongPath (Abs, Dir, File, Path', Rel)
import Validation (Validation (..))
import Wasp.ExternalConfig.TsConfig qualified as T
import Wasp.Project.Common (CompileError, WaspProjectDir, WaspTsConfigFile, waspTsFilesGlob)
import Wasp.Project.ExternalConfig.TsConfig (parseAndValidateTsConfigFile)
import Wasp.Validator qualified as V

parseAndValidateWaspTsConfig ::
  Path' Abs (Dir WaspProjectDir) ->
  Path' (Rel WaspProjectDir) (File WaspTsConfigFile) ->
  IO (Validation [CompileError] T.TsConfig)
parseAndValidateWaspTsConfig = parseAndValidateTsConfigFile waspTsConfigValidator

waspTsConfigValidator :: V.Validator T.TsConfig
waspTsConfigValidator =
  V.all
    [ V.inField ("include", T.include) $ V.required $ V.containsAll [waspTsFilesGlob, ".wasp/out/types/spec"],
      V.inField ("compilerOptions", T.compilerOptions) $ V.required compilerOptionsValidator
    ]
  where
    compilerOptionsValidator :: V.Validator T.CompilerOptions
    compilerOptionsValidator =
      V.all
        [ V.inField ("target", T.target) $ V.eqJustIgnoringCase "ES2025",
          V.inField ("module", T._module) $ V.eqJustIgnoringCase "esnext",
          V.inField ("moduleResolution", T.moduleResolution) $ V.eqJustIgnoringCase "bundler",
          V.inField ("jsx", T.jsx) $ V.eqJustIgnoringCase "preserve",
          V.inField ("strict", T.strict) $ V.eqJust True,
          V.inField ("isolatedModules", T.isolatedModules) $ V.eqJust True,
          V.inField ("moduleDetection", T.moduleDetection) $ V.eqJustIgnoringCase "force",
          V.inField ("skipLibCheck", T.skipLibCheck) $ V.eqJust True,
          V.inField ("allowJs", T.allowJs) $ V.eqJust True,
          V.inField ("noEmit", T.noEmit) $ V.eqJust True,
          V.inField ("lib", T.lib) $ V.eqJustListIgnoringCase ["ES2025"],
          -- From TypeScript 6 onwards, we need to manually specify which
          -- packages' globals we want to load.
          V.inField ("types", T.types) $ V.required $ V.containsAll ["node"]
        ]

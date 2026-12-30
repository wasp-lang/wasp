module Wasp.Project.WaspFile.TypeScript
  ( analyzeWaspTsFile,
  )
where

import Control.Arrow (left)
import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import StrongPath
  ( Abs,
    File,
    Path',
    Rel,
    fromAbsDir,
    fromAbsFile,
    fromRelFile,
    relfile,
    (</>),
  )
import StrongPath qualified as SP
import System.IO (hClose)
import System.IO.Temp (withTempFile)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Core.Decl.JSON ()
import Wasp.AppSpec.Entity qualified as Entity
import Wasp.CompileOptions (CompileOptions)
import Wasp.CompileOptions qualified as CompileOptions
import Wasp.Job qualified as Job
import Wasp.NodePackageFFI (InstallablePackage (WaspSpecPackage), getInstallablePackageScriptInProject)
import Wasp.Problem (problem, problemWithToolOutput)
import Wasp.Project.BuildType qualified as BuildType
import Wasp.Project.Common
  ( CompileError,
    DotWaspDir,
    TsConfigPaths (..),
    WaspProjectDir,
    WaspTsConfigFile,
    WaspTsFile,
    dotWaspDirInWaspProjectDir,
    tsConfigPaths,
  )
import Wasp.Psl.Ast.Model qualified as Psl.Schema.Model
import Wasp.Psl.Ast.Schema qualified as Psl.Schema
import Wasp.Psl.Ast.WithCtx qualified as Psl.WithCtx
import Wasp.Util (isBlank)
import Wasp.Util.Aeson (encodeToString)
import Wasp.Util.IO qualified as IOUtil
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)

analyzeWaspTsFile ::
  CompileOptions ->
  Psl.Schema.Schema ->
  Path' Abs (File WaspTsFile) ->
  IO (Either [CompileError] [AS.Decl])
analyzeWaspTsFile compileOptions prismaSchemaAst waspFilePath = do
  specResultOrErrors <-
    withSpecResultFile compileOptions $
      runWaspSpecAnalyzer compileOptions prismaSchemaAst waspTsConfigFile waspFilePath
  return $ case specResultOrErrors of
    Left errs -> Left errs
    Right (SpecAnalysisError specErrorMessage) ->
      Left [problem $ formatSpecAnalysisError specErrorMessage]
    Right (SpecAnalysisOk specDecls) -> Right $ Entity.makeEntityDecls prismaSchemaAst ++ specDecls
  where
    waspTsConfigFile = fromJust tsConfigPaths.waspTsConfig

    formatSpecAnalysisError specErrorMessage
      | isBlank specErrorMessage = "Error while analyzing spec (" ++ styleLiteral "*.wasp.ts" ++ ") files."
      | otherwise = "Error while analyzing spec (" ++ styleLiteral "*.wasp.ts" ++ ") files:\n\n" ++ specErrorMessage

data SpecResultFile

-- | Gives each analysis its own result file, so analyses running at the same
-- time (e.g. `wasp show spec` next to `wasp dev`) don't conflict. The file
-- is deleted afterwards.
withSpecResultFile :: CompileOptions -> (Path' Abs (File SpecResultFile) -> IO a) -> IO a
withSpecResultFile compileOptions action =
  withTempFile
    (fromAbsDir dotWaspDir)
    (fromRelFile specResultFileTemplate)
    $ \specResultFilePath' specResultFileHandle -> do
      -- We don't use the handle anymore, the given action will open the file
      -- itself when it needs it.
      hClose specResultFileHandle
      specResultFilePath <- SP.parseAbsFile specResultFilePath'
      action specResultFilePath
  where
    dotWaspDir = compileOptions.waspProjectDir </> dotWaspDirInWaspProjectDir

    -- 'withTempFile' will insert a unique suffix before the extension.
    specResultFileTemplate :: Path' (Rel DotWaspDir) (File SpecResultFile)
    specResultFileTemplate = [relfile|spec-result.json|]

runWaspSpecAnalyzer ::
  CompileOptions ->
  Psl.Schema.Schema ->
  Path' (Rel WaspProjectDir) (File WaspTsConfigFile) ->
  Path' Abs (File WaspTsFile) ->
  Path' Abs (File SpecResultFile) ->
  IO (Either [CompileError] SpecAnalysisResult)
runWaspSpecAnalyzer compileOptions prismaSchemaAst waspTsConfigFile waspFilePath absSpecResultFile = do
  -- We invoke the script directly via `node` instead of `npx` because
  -- `npx` requires the bin file to be executable, and `cabal install`
  -- strips executable permissions from data files.
  analyzerResult <-
    Job.runCapturingToolOutput "@wasp/spec analyze"
      $ Job.fromProc
      $ Job.addEnvVarsOverride
        [ -- `NODE_ENV` is a convention which allows code to assume what environment it's running in.
          -- Not related to `node` itself, so we have to set it manually.
          -- It enables users to write environment specific code in the TS config.
          -- NOTE: Some consider it an antipattern, but other frameworks/tools (Next.js, Nuxt, Vite)
          --       also provide the `NODE_ENV` values for the "configuration runtime".
          --       Maybe consider using a different key, e.g. `WASP_MODE`?
          ("NODE_ENV", nodeEnvForBuildType compileOptions.buildType)
        ]
      $ Job.setCwd compileOptions.waspProjectDir
      $ Job.proc
        "node"
        [ fromRelFile $ getInstallablePackageScriptInProject WaspSpecPackage,
          "analyze",
          fromAbsFile waspFilePath,
          fromAbsFile (compileOptions.waspProjectDir </> waspTsConfigFile),
          fromAbsDir compileOptions.waspProjectDir,
          fromAbsFile absSpecResultFile,
          -- When the user is coding main.wasp.ts, TypeScript must know about
          -- all the available entities to warn the user if they use an
          -- entity that doesn't exist.
          encodeToString allowedEntityNames
        ]

  case analyzerResult of
    Left analyzerOutput -> return $ Left [problemWithToolOutput ("Error while analyzing the " ++ styleLiteral "*.wasp.ts" ++ " file.") analyzerOutput]
    Right () -> readSpecResultFile
  where
    allowedEntityNames = Psl.Schema.Model.getName . Psl.WithCtx.getNode <$> Psl.Schema.getModels prismaSchemaAst

    nodeEnvForBuildType :: BuildType.BuildType -> String
    nodeEnvForBuildType BuildType.Development = "development"
    nodeEnvForBuildType BuildType.Production = "production"

    readSpecResultFile :: IO (Either [CompileError] SpecAnalysisResult)
    readSpecResultFile = do
      contents <- IOUtil.readFileBytes absSpecResultFile
      return
        $ left (\err -> [problem $ "Error while reading the spec result from JSON: " ++ err])
        $ Aeson.eitherDecode contents

-- | The result handed back by the spec analyzer subprocess. Mirrors the
-- @SpecResult@ type in @waspc.sh/spec; keep them in sync.
data SpecAnalysisResult
  = SpecAnalysisOk [AS.Decl]
  | SpecAnalysisError String

instance Aeson.FromJSON SpecAnalysisResult where
  parseJSON = Aeson.withObject "SpecAnalysisResult" $ \o -> do
    status <- o Aeson..: "status"
    case status :: String of
      "ok" -> SpecAnalysisOk <$> o Aeson..: "value"
      "error" -> SpecAnalysisError <$> o Aeson..: "error"
      _ -> fail $ "Unknown spec result status: " <> styleUserProvidedValue status

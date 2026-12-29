module Wasp.Project.Analyze
  ( analyzeWaspProject,
    analyzePrismaSchema,
  )
where

import Control.Arrow (ArrowChoice (left))
import StrongPath
  ( Abs,
    Dir,
    File,
    File',
    Path',
    Rel,
    fromAbsDir,
  )
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Core.Decl.JSON ()
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.CompileOptions (CompileOptions)
import Wasp.CompileOptions qualified as CompileOptions
import Wasp.Problem (problem)
import Wasp.Project.Common
  ( CompileError,
    CompileWarning,
    SrcTsConfigFile,
    WaspProjectDir,
    findFileInWaspProjectDir,
    prismaSchemaFileInWaspProjectDir,
    srcTsConfig,
    tsConfigPaths,
  )
import Wasp.Project.Db.Migrations (findMigrationsDir)
import Wasp.Project.Deployment (loadUserDockerfileContents)
import Wasp.Project.Env (readDotEnvClient, readDotEnvServer)
import Wasp.Project.ExternalConfig qualified as EC
import Wasp.Project.WaspFile (analyzeWaspFile, findWaspFile)
import Wasp.Psl.Ast.Schema qualified as Psl.Schema
import Wasp.Psl.Parser.Schema qualified as Psl.Parser
import Wasp.Psl.Valid qualified as PslV
import Wasp.Util.IO qualified as IOUtil
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)
import Wasp.Valid (ValidationError)
import Wasp.Valid qualified as Valid

analyzeWaspProject ::
  Path' Abs (Dir WaspProjectDir) ->
  CompileOptions ->
  IO (Either [CompileError] AS.AppSpec, [CompileWarning])
analyzeWaspProject waspDir compileOptions = do
  waspFilePathOrError <- left (\err -> [problem err]) <$> findWaspFile waspDir

  case waspFilePathOrError of
    Left err -> return (Left err, [])
    Right waspFilePath ->
      analyzePrismaSchema waspDir >>= \case
        (Left prismaSchemaErrors, prismaSchemaWarnings) -> return (Left prismaSchemaErrors, prismaSchemaWarnings)
        -- NOTE: we are ignoring prismaSchemaWarnings if the schema was parsed successfully
        (Right prismaSchemaAst, _) -> do
          EC.parseAndValidateExternalConfigs waspDir tsConfigPaths >>= \case
            Left externalConfigErrors -> return (Left externalConfigErrors, [])
            Right externalConfigs ->
              analyzeWaspFile compileOptions prismaSchemaAst waspFilePath >>= \case
                Left errors -> return (Left errors, [])
                Right declarations ->
                  constructAppSpec
                    waspDir
                    compileOptions
                    externalConfigs
                    prismaSchemaAst
                    declarations
                    tsConfigPaths.srcTsConfig

constructAppSpec ::
  Path' Abs (Dir WaspProjectDir) ->
  CompileOptions ->
  EC.ExternalConfigs ->
  Psl.Schema.Schema ->
  [AS.Decl] ->
  Path' (Rel WaspProjectDir) (File SrcTsConfigFile) ->
  IO (Either [CompileError] AS.AppSpec, [CompileWarning])
constructAppSpec waspDir compileOptions externalConfigs parsedPrismaSchema decls srcTsConfigPath = do
  maybeMigrationsDir <- findMigrationsDir waspDir
  maybeUserDockerfileContents <- loadUserDockerfileContents waspDir
  serverEnvVars <- readDotEnvServer waspDir
  clientEnvVars <- readDotEnvClient waspDir

  let appSpec =
        AS.AppSpec
          { AS.decls,
            AS.prismaSchema = parsedPrismaSchema,
            AS.waspProjectDir = waspDir,
            AS.migrationsDir = maybeMigrationsDir,
            AS.devEnvVarsServer = serverEnvVars,
            AS.devEnvVarsClient = clientEnvVars,
            AS.buildType = compileOptions.buildType,
            AS.userDockerfileContents = maybeUserDockerfileContents,
            AS.packageJson = externalConfigs.packageJson,
            AS.srcTsConfigPath
          }

  return $ runValidation ASV.validateAppSpec appSpec

analyzePrismaSchema :: Path' Abs (Dir WaspProjectDir) -> IO (Either [CompileError] Psl.Schema.Schema, [CompileWarning])
analyzePrismaSchema waspProjectDir = do
  findPrismaSchemaFile waspProjectDir >>= \case
    Just pathToPrismaSchemaFile -> do
      prismaSchemaContent <- IOUtil.readFile pathToPrismaSchemaFile

      case Psl.Parser.parsePrismaSchema prismaSchemaContent of
        Left err ->
          return (Left [problem $ couldntParsePrismaSchemaMessage ++ "\n\n" ++ err], [])
        Right parsedPrismaSchema -> return $ runValidation PslV.validatePrismaSchema parsedPrismaSchema
    Nothing -> return (Left [problem couldntFindPrismaSchemaMessage], [])
  where
    couldntParsePrismaSchemaMessage = "Wasp couldn't parse your " ++ styleLiteral "schema.prisma" ++ " file, please check if you have any errors in it."

    -- NOTE: linking here to migration docs because I think it's the most common reason why schema.prisma file is missing.
    -- After people mostly start using 0.14.0+ they will have schema.prisma file, so this message will be less relevant.
    -- If we see that this message is still relevant, we can change it to be more general.
    couldntFindPrismaSchemaMessage = "Couldn't find the " ++ styleLiteral "schema.prisma" ++ " file in the " ++ styleUserProvidedValue (fromAbsDir waspProjectDir) ++ " directory.\nRead more: " ++ styleLiteral "https://wasp.sh/docs/migrate-from-0-13-to-0-14#migrate-to-the-new-schemaprisma-file"

runValidation :: (result -> [ValidationError]) -> result -> (Either [CompileError] result, [CompileWarning])
runValidation getErrorsAndWarnings result =
  if null errors
    then (Right result, warnings)
    else (Left errors, warnings)
  where
    errors = showErrorsBy Valid.isValidationError errsAndWarns
    warnings = showErrorsBy Valid.isValidationWarning errsAndWarns
    errsAndWarns = getErrorsAndWarnings result
    showErrorsBy predicate = map (problem . show) . filter predicate

findPrismaSchemaFile :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe (Path' Abs File'))
findPrismaSchemaFile waspProjectDir = findFileInWaspProjectDir waspProjectDir prismaSchemaFileInWaspProjectDir

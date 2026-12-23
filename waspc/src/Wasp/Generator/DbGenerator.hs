module Wasp.Generator.DbGenerator
  ( genDb,
    formatPrismaSchema,
    warnIfDbNeedsMigration,
    generatePrismaClient,
    getEntitiesForPrismaSchema,
  )
where

import Data.Aeson (object, (.=))
import Data.List (find)
import Data.Maybe (maybeToList)
import Data.Text qualified as T
import StrongPath (Abs, Dir, File, Path', Rel, (</>))
import Wasp.AppSpec (AppSpec, getEntities)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.Auth
import Wasp.AppSpec.App.Db qualified as AS.Db
import Wasp.AppSpec.Entity qualified as AS.Entity
import Wasp.AppSpec.Util (hasEntities)
import Wasp.AppSpec.Valid (getApp)
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Env (EnvVar)
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.DbGenerator.Auth qualified as DbAuth
import Wasp.Generator.DbGenerator.Common
  ( DbSchemaChecksumFile,
    DbSchemaChecksumOnLastDbConcurrenceFile,
    PrismaDbSchema,
    dbMigrationsDirInDbRootDir,
    dbRootDirInGeneratedAppDir,
    dbSchemaChecksumOnLastDbConcurrenceFileInGeneratedAppDir,
    dbSchemaChecksumOnLastGenerateFileInGeneratedAppDir,
    dbSchemaFileInDbTemplatesDir,
    dbSchemaFileInGeneratedAppDir,
    dbSchemaFileInNodeModulesDir,
    dbTemplatesDirInTemplatesDir,
  )
import Wasp.Generator.DbGenerator.Mcp qualified as DbMcp
import Wasp.Generator.DbGenerator.Operations qualified as DbOps
import Wasp.Generator.FileDraft (FileDraft, createCopyDirFileDraft, createTemplateFileDraft)
import Wasp.Generator.FileDraft.CopyDirFileDraft (CopyDirFileDraftDstDirStrategy (RemoveExistingDstDir))
import Wasp.Generator.Monad
  ( Generator,
    GeneratorError (..),
    GeneratorWarning (GeneratorNeedsMigrationWarning),
    logAndThrowGeneratorError,
  )
import Wasp.Project.Db (validDbUrlExprForPrismaSchema)
import Wasp.Psl.Ast.Argument qualified as Psl.Argument
import Wasp.Psl.Ast.ConfigBlock qualified as Psl.Ast.ConfigBlock
import Wasp.Psl.Ast.Schema qualified as Psl.Schema
import Wasp.Psl.Ast.WithCtx qualified as Psl.WithCtx
import Wasp.Psl.Db qualified as Pls.Db
import Wasp.Psl.Generator.Schema qualified as Psl.Generator.Schema
import Wasp.Psl.Generator.WithCtx (generateWithCtx)
import Wasp.Util (checksumFromFilePath, hexToString, ifM, (<:>))
import Wasp.Util.IO qualified as IOUtil
import Wasp.Util.TextStyle (styleCode, styleLiteral)

genDb :: AppSpec -> Generator [FileDraft]
genDb spec =
  genPrismaSchema spec
    <:> (maybeToList <$> genMigrationsDir spec)

genPrismaSchema ::
  AppSpec ->
  Generator FileDraft
genPrismaSchema spec = do
  (datasourceProvider :: String) <- case dbSystem of
    AS.Db.PostgreSQL -> return Pls.Db.dbProviderPostgresqlStringLiteral
    AS.Db.SQLite ->
      if AS.isProduction spec
        then logAndThrowGeneratorError $ GenericGeneratorError $ "SQLite (a default database) is not supported in production. To build your Wasp app for production, switch to a different database. Switching to PostgreSQL: " ++ styleLiteral "https://wasp.sh/docs/features/data/databases#migrating-from-sqlite-to-postgresql" ++ " ."
        else return Pls.Db.dbProviderSqliteStringLiteral

  entities <- getEntitiesForPrismaSchema spec

  let templateData =
        object
          [ "modelSchemas" .= (entityToPslModelSchema <$> entities),
            "enumSchemas" .= enumSchemas,
            "viewSchemas" .= viewSchemas,
            "typeSchemas" .= typeSchemas,
            "datasourceSchema" .= generateConfigBlockSchema (getDatasource datasourceProvider),
            "generatorSchemas" .= (generateConfigBlockSchema <$> generators)
          ]

  return $ createTemplateFileDraft Wasp.Generator.DbGenerator.Common.dbSchemaFileInGeneratedAppDir tmplSrcPath (Just templateData)
  where
    tmplSrcPath = Wasp.Generator.DbGenerator.Common.dbTemplatesDirInTemplatesDir </> Wasp.Generator.DbGenerator.Common.dbSchemaFileInDbTemplatesDir
    dbSystem = ASV.getValidDbSystem spec

    enumSchemas = generateWithCtx (Psl.Generator.Schema.generateSchemaBlock . Psl.Schema.EnumBlock) <$> Psl.Schema.getEnums prismaSchemaAst

    viewSchemas = generateWithCtx (Psl.Generator.Schema.generateSchemaBlock . Psl.Schema.ViewBlock) <$> Psl.Schema.getViews prismaSchemaAst

    typeSchemas = generateWithCtx (Psl.Generator.Schema.generateSchemaBlock . Psl.Schema.TypeBlock) <$> Psl.Schema.getTypes prismaSchemaAst

    generateConfigBlockSchema = Psl.Generator.Schema.generateSchemaBlock . Psl.Schema.ConfigBlock

    getDatasource datasourceProvider =
      Psl.Ast.ConfigBlock.overrideKeyValuePairs
        [("provider", Psl.Argument.StringExpr datasourceProvider), ("url", validDbUrlExprForPrismaSchema)]
        (Psl.WithCtx.getNode theOnlyDatasource)

    -- We validated the Prisma schema so we know there is exactly one datasource block.
    theOnlyDatasource = case Psl.Schema.getDatasources prismaSchemaAst of
      [datasource] -> datasource
      _ -> error "Prisma schema doesn't have exactly one datasource block."

    generators =
      -- We are not overriding any values for now in the generator blocks.
      Psl.Ast.ConfigBlock.overrideKeyValuePairs [] . Psl.WithCtx.getNode <$> Psl.Schema.getGenerators prismaSchemaAst

    entityToPslModelSchema :: AS.Entity.Entity -> String
    entityToPslModelSchema =
      Psl.Generator.Schema.generateSchemaBlock . Psl.Schema.ModelBlock . AS.Entity.getPslModel

    prismaSchemaAst = spec.prismaSchema

-- | Returns a list of entities that should be included in the Prisma schema.
-- We put user defined entities as well as inject auth entities (and, with
-- app.mcp, MCP entities) into the Prisma schema.
getEntitiesForPrismaSchema :: AppSpec -> Generator [AS.Entity.Entity]
getEntitiesForPrismaSchema spec = case maybeUserEntity of
  Nothing -> return userDefinedEntities
  Just userEntity -> do
    entitiesWithAuth <- DbAuth.injectAuth userDefinedEntities userEntity
    if ASV.isMcpEnabled spec
      then DbMcp.injectMcp entitiesWithAuth
      else return entitiesWithAuth
  where
    userDefinedEntities = getEntities spec

    maybeUserEntity :: Maybe AS.Entity.Entity
    maybeUserEntity = do
      auth <- (getApp spec).auth
      let userEntityName = AS.refName auth.userEntity
      find ((== userEntityName) . AS.Entity.getName) userDefinedEntities

genMigrationsDir :: AppSpec -> Generator (Maybe FileDraft)
genMigrationsDir spec = return $ createCopyDirFileDraft RemoveExistingDstDir genProjectMigrationsDir <$> spec.migrationsDir
  where
    genProjectMigrationsDir = Wasp.Generator.DbGenerator.Common.dbRootDirInGeneratedAppDir </> Wasp.Generator.DbGenerator.Common.dbMigrationsDirInDbRootDir

-- | One of the checks we perform is to compare the Wasp generated schema.prisma file
-- and the schema.prisma file in the node_modules. Prisma formats the schema in node_modules
-- automatically, so we have to do the same to be able to compare them.
formatPrismaSchema :: Path' Abs (Dir GeneratedAppDir) -> IO (Maybe GeneratorError)
formatPrismaSchema generatedAppDir =
  either (Just . GeneratorToolError "Formatting the Prisma schema failed.") (const Nothing) <$> DbOps.formatSchema generatedAppDir

-- | Checks if user needs to run `wasp db migrate-dev` due to changes in schema.prisma, and if so, returns a warning.
-- When doing this, it looks at schema.prisma in the generated project.
--
-- This function makes following assumptions:
--  - schema.prisma will exist in the generated project even if no Entities were defined.
--    Due to how Prisma itself works, this assumption is currently fulfilled.
--  - schema.prisma.wasp-last-db-concurrence-checksum contains the checksum of the schema.prisma as it was when we last ensured it matched the DB.
--
-- Given that, there are two cases in which we wish to warn the user to run `wasp db migrate-dev`:
-- (1) If schema.prisma.wasp-last-db-concurrence-checksum exists, but is not equal to checksum(schema.prisma), we know there were changes to schema.prisma and they should migrate.
-- (2) If schema.prisma.wasp-last-db-concurrence-checksum does not exist, but the user has entities defined in schema.prisma (and thus, AppSpec).
--     This could imply they have never migrated locally, or that they have but are simply missing their generated project dir.
--     Common scenarios for the second warning include:
--       - After a fresh checkout, or after `wasp clean`.
--       - When they previously had no entities and just added their first.
--     In either of those scenarios, validate against DB itself to avoid redundant warnings.
--
--     NOTE: As one final optimization, if they do not have a schema.prisma.wasp-last-db-concurrence-checksum but the schema is
--     in sync with the database and all migrations are applied, we generate that file to avoid future checks.
warnIfDbNeedsMigration :: [EnvVar] -> AppSpec -> Path' Abs (Dir GeneratedAppDir) -> IO (Maybe GeneratorWarning)
warnIfDbNeedsMigration envVars spec generatedAppDir = do
  dbSchemaChecksumFileExists <- IOUtil.doesFileExist dbSchemaChecksumFp
  if dbSchemaChecksumFileExists
    then warnIfSchemaDiffersFromChecksum dbSchemaFp dbSchemaChecksumFp
    else
      if entitiesExist
        then warnIfProjectDoesNotMatchDb envVars generatedAppDir
        else return Nothing
  where
    dbSchemaFp = generatedAppDir </> Wasp.Generator.DbGenerator.Common.dbSchemaFileInGeneratedAppDir
    dbSchemaChecksumFp = generatedAppDir </> Wasp.Generator.DbGenerator.Common.dbSchemaChecksumOnLastDbConcurrenceFileInGeneratedAppDir
    entitiesExist = hasEntities spec

warnIfSchemaDiffersFromChecksum ::
  Path' Abs (File Wasp.Generator.DbGenerator.Common.PrismaDbSchema) ->
  Path' Abs (File Wasp.Generator.DbGenerator.Common.DbSchemaChecksumOnLastDbConcurrenceFile) ->
  IO (Maybe GeneratorWarning)
warnIfSchemaDiffersFromChecksum dbSchemaFileAbs dbschemachecksumfile =
  ifM
    (checksumFileMatchesSchema dbSchemaFileAbs dbschemachecksumfile)
    (return Nothing)
    ( return . Just $
        makeNeedsMigrationWarning
          ("Your Prisma schema has changed, please run " ++ styleCode "wasp db migrate-dev" ++ " when ready.")
    )

-- | Checks if the project (schema and migrations) matches the DB state.
-- Returns Nothing if it matches, and Just warning if e.g.
-- they differ, or the DB does not exist yet, etc.
warnIfProjectDoesNotMatchDb :: [EnvVar] -> Path' Abs (Dir GeneratedAppDir) -> IO (Maybe GeneratorWarning)
warnIfProjectDoesNotMatchDb envVars generatedAppDir = do
  schemaDbMatch <- DbOps.checkIfSchemaMatchesDb envVars generatedAppDir
  case schemaDbMatch of
    DbOps.SchemaMatchesDb ->
      DbOps.areAllMigrationsAppliedToDb envVars generatedAppDir >>= \case
        Right () -> do
          -- NOTE: Since we know schema == db and all migrations are applied,
          -- we can write this file to prevent future redundant Prisma checks.
          DbOps.writeDbSchemaChecksumToFile generatedAppDir Wasp.Generator.DbGenerator.Common.dbSchemaChecksumOnLastDbConcurrenceFileInGeneratedAppDir
          return Nothing
        Left migrateStatusOutput ->
          return . Just $
            GeneratorNeedsMigrationWarning
              ("You have unapplied migrations. Please run " ++ styleCode "wasp db migrate-dev" ++ " when ready.")
              (Just migrateStatusOutput)
    DbOps.SchemaDiffersFromDb ->
      return . Just . makeNeedsMigrationWarning $
        "Your Prisma schema does not match your database, please run " ++ styleCode "wasp db migrate-dev" ++ "."
    -- DB not yet existing is not an error but a common case, i.e. when app is
    -- run for the first time on a new machine.
    DbOps.DbDoesNotExist ->
      return . Just . makeNeedsMigrationWarning $
        "Your database has not been created yet, please run " ++ styleCode "wasp db migrate-dev" ++ " to create it."
    -- If db match check failed we don't really know what is the issue so we
    -- suggest they call db migrate-dev and get more info.
    DbOps.SchemaDbMatchCheckFailed migrateDiffOutput ->
      return . Just $
        GeneratorNeedsMigrationWarning
          ( "Wasp was unable to verify your database is up to date."
              <> " Running "
              <> styleCode "wasp db migrate-dev"
              <> " may fix this and will provide more info."
          )
          (Just migrateDiffOutput)

makeNeedsMigrationWarning :: String -> GeneratorWarning
makeNeedsMigrationWarning warning = GeneratorNeedsMigrationWarning warning Nothing

generatePrismaClient :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> IO (Maybe GeneratorError)
generatePrismaClient spec generatedAppDir = do
  isGeneratedPrismaClientValid <- and <$> sequence [isCurrentSchemaUpToDate, isNodeModulesSchemaSameAsProjectSchema]
  if not isGeneratedPrismaClientValid
    then generatePrismaClientIfEntitiesExist
    else return Nothing
  where
    isCurrentSchemaUpToDate :: IO Bool
    isCurrentSchemaUpToDate =
      checksumFileExistsAndMatchesSchema
        generatedAppDir
        Wasp.Generator.DbGenerator.Common.dbSchemaFileInGeneratedAppDir

    -- If the generated client's schema doesn't match the current Wasp schema.prisma,
    -- we should regenerate the client.
    -- This can happen if the user runs `npx prisma generate` manually.
    isNodeModulesSchemaSameAsProjectSchema :: IO Bool
    isNodeModulesSchemaSameAsProjectSchema =
      checksumFileExistsAndMatchesSchema
        generatedAppDir
        Wasp.Generator.DbGenerator.Common.dbSchemaFileInNodeModulesDir

    generatePrismaClientIfEntitiesExist :: IO (Maybe GeneratorError)
    generatePrismaClientIfEntitiesExist
      | entitiesExist =
          either (Just . GeneratorToolError "Generating the Prisma client failed.") (const Nothing) <$> DbOps.generatePrismaClient generatedAppDir
      | otherwise = return Nothing

    entitiesExist = hasEntities spec

checksumFileExistsAndMatchesSchema ::
  Path' Abs (Dir GeneratedAppDir) ->
  Path' (Rel GeneratedAppDir) (File PrismaDbSchema) ->
  IO Bool
checksumFileExistsAndMatchesSchema generatedAppDir schemaFileInProjectDir =
  ifM
    (IOUtil.doesFileExist checksumFileAbs)
    (checksumFileMatchesSchema dbSchemaFileAbs checksumFileAbs)
    (return False)
  where
    dbSchemaFileAbs = generatedAppDir </> schemaFileInProjectDir
    checksumFileAbs = generatedAppDir </> Wasp.Generator.DbGenerator.Common.dbSchemaChecksumOnLastGenerateFileInGeneratedAppDir

checksumFileMatchesSchema :: (Wasp.Generator.DbGenerator.Common.DbSchemaChecksumFile f) => Path' Abs (File Wasp.Generator.DbGenerator.Common.PrismaDbSchema) -> Path' Abs (File f) -> IO Bool
checksumFileMatchesSchema dbSchemaFileAbs dbSchemaChecksumFileAbs =
  ifM
    (IOUtil.doesFileExist dbSchemaFileAbs)
    (schemaFileHasChecksum dbSchemaFileAbs)
    (return False)
  where
    schemaFileHasChecksum :: Path' Abs (File Wasp.Generator.DbGenerator.Common.PrismaDbSchema) -> IO Bool
    schemaFileHasChecksum schemaFile = do
      -- Read file strictly as the checksum may be later overwritten.
      dbChecksumFileContents <- IOUtil.readFileStrict dbSchemaChecksumFileAbs
      dbSchemaFileChecksum <- T.pack . hexToString <$> checksumFromFilePath schemaFile
      return $ dbSchemaFileChecksum == dbChecksumFileContents

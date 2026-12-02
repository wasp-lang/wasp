module Wasp.Generator.DbGenerator
  ( genDb,
    formatPrismaSchema,
    isPrismaSchemaFormatted,
    warnIfDbNeedsMigration,
    generatePrismaClient,
    getEntitiesForPrismaSchema,
  )
where

import Data.Aeson (object, (.=))
import Data.Bifunctor (bimap)
import Data.List (find)
import Data.Maybe (maybeToList)
import qualified Data.Text as T
import StrongPath (Abs, Dir, File, Path', Rel, (</>))
import Wasp.AppSpec (AppSpec, getEntities)
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Auth as AS.Auth
import qualified Wasp.AppSpec.App.Db as AS.Db
import qualified Wasp.AppSpec.Entity as AS.Entity
import Wasp.AppSpec.Util (hasEntities)
import Wasp.AppSpec.Valid (getApp)
import qualified Wasp.AppSpec.Valid as ASV
import Wasp.Env (EnvVar)
import Wasp.Generator.Common (GeneratedAppDir)
import qualified Wasp.Generator.DbGenerator.Auth as DbAuth
import Wasp.Generator.DbGenerator.Common
  ( DbSchemaChecksumFile,
    DbSchemaChecksumOnLastDbConcurrenceFile,
    PrismaDbSchema,
    dbMigrationsDirInDbRootDir,
    dbRootDirInGeneratedAppDir,
    dbSchemaChecksumOnLastDbConcurrenceFileInGeneratedAppDir,
    dbSchemaChecksumOnLastFormatFileInGeneratedAppDir,
    dbSchemaChecksumOnLastGenerateFileInGeneratedAppDir,
    dbSchemaFileInDbTemplatesDir,
    dbSchemaFileInGeneratedAppDir,
    dbSchemaFileInNodeModulesDir,
    dbTemplatesDirInTemplatesDir,
  )
import qualified Wasp.Generator.DbGenerator.Operations as DbOps
import Wasp.Generator.FileDraft (FileDraft, createCopyDirFileDraft, createTemplateFileDraft)
import Wasp.Generator.FileDraft.CopyDirFileDraft (CopyDirFileDraftDstDirStrategy (RemoveExistingDstDir))
import Wasp.Generator.Monad
  ( Generator,
    GeneratorError (..),
    GeneratorWarning (GeneratorNeedsMigrationWarning),
    logAndThrowGeneratorError,
  )
import Wasp.Project.Db (validDbUrlExprForPrismaSchema)
import qualified Wasp.Psl.Ast.Argument as Psl.Argument
import qualified Wasp.Psl.Ast.ConfigBlock as Psl.Ast.ConfigBlock
import qualified Wasp.Psl.Ast.Schema as Psl.Schema
import qualified Wasp.Psl.Ast.WithCtx as Psl.WithCtx
import qualified Wasp.Psl.Db as Pls.Db
import qualified Wasp.Psl.Generator.Schema as Psl.Generator.Schema
import Wasp.Psl.Generator.WithCtx (generateWithCtx)
import Wasp.Util (checksumFromFilePath, hexToString, ifM, (<:>))
import qualified Wasp.Util.IO as IOUtil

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
        then logAndThrowGeneratorError $ GenericGeneratorError "SQLite (a default database) is not supported in production. To build your Wasp app for production, switch to a different database. Switching to PostgreSQL: https://wasp.sh/docs/features/data/databases#migrating-from-sqlite-to-postgresql ."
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
      _ -> error "Prisma schema doesn't have exactly one datasource block. This is probably a bug in the Wasp compiler, please report it."

    generators =
      -- We are not overriding any values for now in the generator blocks.
      Psl.Ast.ConfigBlock.overrideKeyValuePairs [] . Psl.WithCtx.getNode <$> Psl.Schema.getGenerators prismaSchemaAst

    entityToPslModelSchema :: AS.Entity.Entity -> String
    entityToPslModelSchema =
      Psl.Generator.Schema.generateSchemaBlock . Psl.Schema.ModelBlock . AS.Entity.getPslModel

    prismaSchemaAst = AS.prismaSchema spec

-- | Returns a list of entities that should be included in the Prisma schema.
-- We put user defined entities as well as inject auth entities into the Prisma schema.
getEntitiesForPrismaSchema :: AppSpec -> Generator [AS.Entity.Entity]
getEntitiesForPrismaSchema spec = maybe (return userDefinedEntities) (DbAuth.injectAuth userDefinedEntities) maybeUserEntity
  where
    userDefinedEntities = getEntities spec

    maybeUserEntity :: Maybe AS.Entity.Entity
    maybeUserEntity = do
      auth <- AS.App.auth $ getApp spec
      let userEntityName = AS.refName . AS.Auth.userEntity $ auth
      find ((== userEntityName) . AS.Entity.getName) userDefinedEntities

genMigrationsDir :: AppSpec -> Generator (Maybe FileDraft)
genMigrationsDir spec = return $ createCopyDirFileDraft RemoveExistingDstDir genProjectMigrationsDir <$> AS.migrationsDir spec
  where
    genProjectMigrationsDir = Wasp.Generator.DbGenerator.Common.dbRootDirInGeneratedAppDir </> Wasp.Generator.DbGenerator.Common.dbMigrationsDirInDbRootDir

-- | One of the checks we perform is to compare the Wasp generated schema.prisma file
-- and the schema.prisma file in the node_modules. Prisma formats the schema in node_modules
-- automatically, so we have to do the same to be able to compare them.
formatPrismaSchema :: Path' Abs (Dir GeneratedAppDir) -> IO (Maybe GeneratorError)
formatPrismaSchema generatedAppDir =
  either (Just . GenericGeneratorError) (const Nothing) <$> DbOps.formatSchema generatedAppDir

-- | Checks if schema.prisma is unchanged since 'formatPrismaSchema' last formatted it.
--
-- Code generation doesn't rewrite schema.prisma when its contents would stay the same,
-- so on most compiles it is still formatted from the previous one.
isPrismaSchemaFormatted :: Path' Abs (Dir GeneratedAppDir) -> IO Bool
isPrismaSchemaFormatted generatedAppDir =
  checksumFileExistsAndMatchesSchema
    generatedAppDir
    Wasp.Generator.DbGenerator.Common.dbSchemaFileInGeneratedAppDir
    Wasp.Generator.DbGenerator.Common.dbSchemaChecksumOnLastFormatFileInGeneratedAppDir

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
        GeneratorNeedsMigrationWarning
          "Your Prisma schema has changed, please run `wasp db migrate-dev` when ready."
    )

-- | Checks if the project (schema and migrations) matches the DB state.
-- Returns Nothing if it matches, and Just warning if e.g.
-- they differ, or the DB does not exist yet, etc.
warnIfProjectDoesNotMatchDb :: [EnvVar] -> Path' Abs (Dir GeneratedAppDir) -> IO (Maybe GeneratorWarning)
warnIfProjectDoesNotMatchDb envVars generatedAppDir = do
  schemaDbMatch <- DbOps.checkIfSchemaMatchesDb envVars generatedAppDir
  case schemaDbMatch of
    DbOps.SchemaMatchesDb -> do
      allMigrationsAppliedToDb <- DbOps.areAllMigrationsAppliedToDb envVars generatedAppDir
      if allMigrationsAppliedToDb == Just True
        then do
          -- NOTE: Since we know schema == db and all migrations are applied,
          -- we can write this file to prevent future redundant Prisma checks.
          DbOps.writeDbSchemaChecksumToFile generatedAppDir Wasp.Generator.DbGenerator.Common.dbSchemaChecksumOnLastDbConcurrenceFileInGeneratedAppDir
          return Nothing
        else
          return . Just . GeneratorNeedsMigrationWarning $
            "You have unapplied migrations. Please run `wasp db migrate-dev` when ready."
    DbOps.SchemaDiffersFromDb ->
      return . Just . GeneratorNeedsMigrationWarning $
        "Your Prisma schema does not match your database, please run `wasp db migrate-dev`."
    -- DB not yet existing is not an error but a common case, i.e. when app is
    -- run for the first time on a new machine.
    DbOps.DbDoesNotExist ->
      return . Just . GeneratorNeedsMigrationWarning $
        "Your database has not been created yet, please run `wasp db migrate-dev` to create it."
    -- If db match check failed we don't really know what is the issue so we
    -- suggest they call db migrate-dev and get more info.
    DbOps.SchemaDbMatchCheckFailed ->
      return . Just . GeneratorNeedsMigrationWarning $
        "Wasp was unable to verify your database is up to date."
          <> " Running `wasp db migrate-dev` may fix this and will provide more info."

-- | Generates the Prisma client, unless it is up to date or there are no entities.
-- Returns whether it generated it.
generatePrismaClient :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> IO (Either GeneratorError Bool)
generatePrismaClient spec generatedAppDir = do
  isGeneratedPrismaClientValid <- and <$> sequence [isCurrentSchemaUpToDate, isNodeModulesSchemaSameAsProjectSchema]
  if isGeneratedPrismaClientValid || not entitiesExist
    then return $ Right False
    else bimap GenericGeneratorError (const True) <$> DbOps.generatePrismaClient generatedAppDir
  where
    isCurrentSchemaUpToDate :: IO Bool
    isCurrentSchemaUpToDate =
      checksumFileExistsAndMatchesSchema
        generatedAppDir
        Wasp.Generator.DbGenerator.Common.dbSchemaFileInGeneratedAppDir
        Wasp.Generator.DbGenerator.Common.dbSchemaChecksumOnLastGenerateFileInGeneratedAppDir

    -- If the generated client's schema doesn't match the current Wasp schema.prisma,
    -- we should regenerate the client.
    -- This can happen if the user runs `npx prisma generate` manually.
    isNodeModulesSchemaSameAsProjectSchema :: IO Bool
    isNodeModulesSchemaSameAsProjectSchema =
      checksumFileExistsAndMatchesSchema
        generatedAppDir
        Wasp.Generator.DbGenerator.Common.dbSchemaFileInNodeModulesDir
        Wasp.Generator.DbGenerator.Common.dbSchemaChecksumOnLastGenerateFileInGeneratedAppDir

    entitiesExist = hasEntities spec

checksumFileExistsAndMatchesSchema ::
  (DbSchemaChecksumFile f) =>
  Path' Abs (Dir GeneratedAppDir) ->
  Path' (Rel GeneratedAppDir) (File PrismaDbSchema) ->
  Path' (Rel GeneratedAppDir) (File f) ->
  IO Bool
checksumFileExistsAndMatchesSchema generatedAppDir schemaFileInProjectDir checksumFileInProjectDir =
  ifM
    (IOUtil.doesFileExist checksumFileAbs)
    (checksumFileMatchesSchema dbSchemaFileAbs checksumFileAbs)
    (return False)
  where
    dbSchemaFileAbs = generatedAppDir </> schemaFileInProjectDir
    checksumFileAbs = generatedAppDir </> checksumFileInProjectDir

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

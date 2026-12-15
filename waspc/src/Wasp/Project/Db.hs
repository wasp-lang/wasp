module Wasp.Project.Db
  ( databaseUrlEnvVarName,
    validDbUrlInPrismaSchema,
    validDbUrlExprForPrismaSchema,
    getDbSystemFromPrismaSchema,
    isDbUrlInPrismaSchemaValid,
    DbSystemParseError (..),
  )
where

import Wasp.AppSpec.App.Db qualified as AS.Db
import Wasp.Psl.Ast.Argument qualified as Psl.Argument
import Wasp.Psl.Ast.ConfigBlock qualified as Psl.ConfigBlock
import Wasp.Psl.Ast.Schema qualified as Psl.Schema
import Wasp.Psl.Ast.WithCtx qualified as Psl.WithCtx
import Wasp.Psl.Db qualified as Psl.Db
import Wasp.Psl.Generator.Argument (generateExpression)
import Wasp.Psl.Util (findPrismaConfigBlockKeyValuePair)

databaseUrlEnvVarName :: String
databaseUrlEnvVarName = "DATABASE_URL"

-- | Datasource block in Prisma schema should have a `url` key with a value of `env("DATABASE_URL")`.
-- This is validatd in Wasp.Psl.Valid where we check if the `url` key has the correct value.
validDbUrlExprForPrismaSchema :: Psl.Argument.Expression
validDbUrlExprForPrismaSchema = Psl.Argument.FuncExpr "env" [Psl.Argument.ArgUnnamed $ Psl.Argument.StringExpr databaseUrlEnvVarName]

validDbUrlInPrismaSchema :: String
validDbUrlInPrismaSchema = generateExpression validDbUrlExprForPrismaSchema

data DbSystemParseError = UnsupportedDbSystem String | MissingDbSystem
  deriving (Eq, Show)

getDbSystemFromPrismaSchema :: Psl.Schema.Schema -> Either DbSystemParseError AS.Db.DbSystem
getDbSystemFromPrismaSchema prismaSchema =
  case getDbProviderFromPrismaSchema prismaSchema of
    Just (Psl.Argument.StringExpr provider)
      | provider == Psl.Db.dbProviderPostgresqlStringLiteral -> Right AS.Db.PostgreSQL
      | provider == Psl.Db.dbProviderSqliteStringLiteral -> Right AS.Db.SQLite
    Just anyOtherExpression -> Left $ UnsupportedDbSystem $ generateExpression anyOtherExpression
    Nothing -> Left MissingDbSystem

isDbUrlInPrismaSchemaValid :: Psl.Schema.Schema -> Bool
isDbUrlInPrismaSchemaValid =
  (Just validDbUrlExprForPrismaSchema ==)
    . getDbUrlFromPrismaSchema

getDbProviderFromPrismaSchema :: Psl.Schema.Schema -> Maybe Psl.Argument.Expression
getDbProviderFromPrismaSchema =
  findPrismaConfigBlockKeyValuePair "provider"
    . getAllDatasourceKeyValuePairs

getDbUrlFromPrismaSchema :: Psl.Schema.Schema -> Maybe Psl.Argument.Expression
getDbUrlFromPrismaSchema =
  findPrismaConfigBlockKeyValuePair "url"
    . getAllDatasourceKeyValuePairs

-- As per Prisma's docs there can be only ONE datasource block in the schema.
-- But we are still handling the case where there are multiple datasource blocks.
-- https://www.prisma.io/docs/orm/reference/prisma-schema-reference#remarks
getAllDatasourceKeyValuePairs :: Psl.Schema.Schema -> [Psl.ConfigBlock.KeyValuePair]
getAllDatasourceKeyValuePairs =
  concatMap ((\(Psl.ConfigBlock.ConfigBlock _type _name keyValuePairs) -> keyValuePairs) . Psl.WithCtx.getNode) . Psl.Schema.getDatasources

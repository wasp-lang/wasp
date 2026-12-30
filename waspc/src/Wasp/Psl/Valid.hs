module Wasp.Psl.Valid
  ( validatePrismaSchema,
    getValidDbSystemFromPrismaSchema,
  )
where

import Wasp.AppSpec.App.Db qualified as AS
import Wasp.Project.Db
  ( DbSystemParseError (..),
    getDbSystemFromPrismaSchema,
    isDbUrlInPrismaSchemaValid,
    validDbUrlInPrismaSchema,
  )
import Wasp.Psl.Ast.Argument qualified as Psl.Argument
import Wasp.Psl.Ast.ConfigBlock qualified as Psl.ConfigBlock
import Wasp.Psl.Ast.Schema as Psl.Schema
import Wasp.Psl.Ast.WithCtx qualified as Psl.WithCtx
import Wasp.Psl.Db qualified as Psl.Db
import Wasp.Psl.Util (findPrismaConfigBlockKeyValuePair)
import Wasp.Util (isBlank)
import Wasp.Util.TextStyle (styleCode, styleLiteral, styleUserProvidedValue)
import Wasp.Valid (ValidationError (..))
import Wasp.Valid qualified as Valid

-- Wasp expects the Prisma schema to be written in certain way:

-- * The DB providers that Wasp supports are PostgreSQL and SQLite.

-- * The DB url must be provided via the DATABASE_URL environment variable.

-- Also, there are Prisma specific requirements:

-- * The Prisma schema must have exactly one datasource block.

-- And some more Wasp specific requirements:

-- * The Prisma schema must have at least one generator block with the provider set to "prisma-client-js" (Wasp limitation).

-- The `validatePrismaSchema` makes sure that Prisma schema meets these requirements.
-- If it doesn't, it returns a list of validation errors.

validatePrismaSchema :: Psl.Schema.Schema -> [Valid.ValidationError]
validatePrismaSchema schema =
  concat
    [ -- Validating the DB related fields only if there are no other datasource validation errors,
      -- to avoid showing DB related errors if there are other more important errors.
      if null datasourceValidationErrors
        then
          concat
            [ validateDbProvider schema,
              validateDbUrl schema
            ]
        else datasourceValidationErrors,
      validateGenerators schema
    ]
  where
    datasourceValidationErrors = validateDatasources schema

validateGenerators :: Psl.Schema.Schema -> [ValidationError]
validateGenerators = validate . map Psl.WithCtx.getNode . Psl.Schema.getGenerators
  where
    validate :: [Psl.ConfigBlock.ConfigBlock] -> [ValidationError]
    validate [] = [GenericValidationError $ "Prisma schema should have at least one " ++ styleLiteral "generator" ++ " defined."]
    validate generators' =
      if not isTherePrismaClientJsGenerator
        then [GenericValidationError $ "Prisma schema should have at least one " ++ styleLiteral "generator" ++ " with the " ++ styleLiteral "provider" ++ " set to " ++ styleUserProvidedValue "prisma-client-js" ++ "."]
        else []
      where
        isTherePrismaClientJsGenerator =
          any
            ( \(Psl.ConfigBlock.ConfigBlock _type _name keyValues) ->
                findPrismaConfigBlockKeyValuePair "provider" keyValues == Just (Psl.Argument.StringExpr "prisma-client-js")
            )
            generators'

validateDatasources :: Psl.Schema.Schema -> [ValidationError]
validateDatasources = validate . map Psl.WithCtx.getNode . Psl.Schema.getDatasources
  where
    -- As per Prisma's docs there can be only ONE datasource block in the schema.
    -- https://www.prisma.io/docs/orm/reference/prisma-schema-reference#remarks
    validate :: [Psl.ConfigBlock.ConfigBlock] -> [ValidationError]
    validate [_anyDataSource] = []
    validate _ = [GenericValidationError $ "Prisma schema must have exactly one " ++ styleLiteral "datasource" ++ " defined."]

validateDbProvider :: Psl.Schema.Schema -> [ValidationError]
validateDbProvider = validate . getDbSystemFromPrismaSchema
  where
    validate :: Either DbSystemParseError a -> [ValidationError]
    validate (Right _dbSystem) = []
    validate (Left MissingDbSystem) =
      [ GenericValidationError $
          "You need to specify the " ++ styleLiteral "provider" ++ " field in the " ++ styleLiteral "datasource" ++ " block in your Prisma schema."
      ]
    validate
      (Left (UnsupportedDbSystem unsupportedDbSystem))
        -- The value comes with the quotes it has in the schema.
        | isBlank (filter (/= '"') unsupportedDbSystem) =
            [ GenericValidationError $
                "The database provider in the "
                  ++ styleLiteral "schema.prisma"
                  ++ " file can't be empty. Wasp supports "
                  ++ styleUserProvidedValue Psl.Db.dbProviderPostgresqlStringLiteral
                  ++ " and "
                  ++ styleUserProvidedValue Psl.Db.dbProviderSqliteStringLiteral
                  ++ "."
            ]
    validate
      (Left (UnsupportedDbSystem unsupportedDbSystem)) =
        [ GenericValidationError $
            "Wasp doesn't support the database provider "
              ++ styleLiteral unsupportedDbSystem
              ++ " specified in the "
              ++ styleLiteral "schema.prisma"
              ++ " file."
        ]

validateDbUrl :: Psl.Schema.Schema -> [ValidationError]
validateDbUrl schema =
  if isDbUrlInPrismaSchemaValid schema
    then []
    else [GenericValidationError $ "The " ++ styleLiteral "url" ++ " field in the " ++ styleLiteral "datasource" ++ " block in your Prisma schema must be set to " ++ styleCode validDbUrlInPrismaSchema ++ "."]

-- | Returns the database system specified in the Prisma schema file.
-- Using this function assumes that the Prisma schema file has
-- been validated with the `validatePrismaSchema` function.
getValidDbSystemFromPrismaSchema :: Psl.Schema.Schema -> AS.DbSystem
getValidDbSystemFromPrismaSchema schema =
  case getDbSystemFromPrismaSchema schema of
    Right dbSystem -> dbSystem
    Left _ -> error "Unable to get valid DB system from Prisma schema."

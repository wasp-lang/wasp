{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Generator.DbGenerator.DbMigrationStatus
  ( DbMigrationStatus (..),
    DbMigrationReason (..),
    dbMigrationWarning,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Wasp.Generator.Monad (GeneratorWarning (GeneratorNeedsMigrationWarning))

data DbMigrationStatus
  = DbUpToDate
  | DbNeedsMigration DbMigrationReason
  | DbMigrationCheckFailed
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data DbMigrationReason
  = SchemaChanged
  | UnappliedMigrations
  | SchemaDiffersFromDb
  | DbDoesNotExist
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

dbMigrationWarning :: DbMigrationStatus -> Maybe GeneratorWarning
dbMigrationWarning DbUpToDate = Nothing
dbMigrationWarning DbMigrationCheckFailed =
  Just
    $ GeneratorNeedsMigrationWarning
    $ "Wasp was unable to verify your database is up to date."
      <> " Running `wasp db migrate-dev` may fix this and will provide more info."
dbMigrationWarning (DbNeedsMigration reason) =
  Just $ GeneratorNeedsMigrationWarning $ case reason of
    SchemaChanged ->
      "Your Prisma schema has changed, please run `wasp db migrate-dev` when ready."
    UnappliedMigrations ->
      "You have unapplied migrations. Please run `wasp db migrate-dev` when ready."
    SchemaDiffersFromDb ->
      "Your Prisma schema does not match your database, please run `wasp db migrate-dev`."
    DbDoesNotExist ->
      "Your database has not been created yet, please run `wasp db migrate-dev` to create it."

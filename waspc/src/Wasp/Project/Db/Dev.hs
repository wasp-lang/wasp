-- | This module captures how Wasp finds the dev database it manages for an app.
module Wasp.Project.Db.Dev
  ( DevDatabase (..),
    CustomDatabaseSource (..),
    findDevDatabase,
    findDevDatabaseUrl,
    devDatabaseEnvVars,
  )
where

import System.Environment (lookupEnv)
import Wasp.AppSpec (AppSpec (..))
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Db as AS.Db
import qualified Wasp.AppSpec.Valid as ASV
import Wasp.Env (EnvVar)
import Wasp.Project.Db (databaseUrlEnvVarName, directUrlEnvVarName)
import qualified Wasp.Project.Db.Dev.Postgres as DevPostgres
import qualified Wasp.Project.Db.Dev.Sqlite as DevSqlite

-- | The database the app uses in development.
data DevDatabase
  = -- | The user configured a database of their own, by setting the database URL.
    CustomDatabase CustomDatabaseSource
  | ManagedSqliteDatabase
  | ManagedPostgresDatabase

-- | Where the user set the database URL.
data CustomDatabaseSource = InEnvironment | InDotEnvServer

findDevDatabase :: AppSpec -> IO DevDatabase
findDevDatabase spec =
  lookupEnv databaseUrlEnvVarName >>= \case
    Just _ -> return $ CustomDatabase InEnvironment
    Nothing
      | isDbUrlInDotEnvServer -> return $ CustomDatabase InDotEnvServer
      | otherwise -> return $ case ASV.getValidDbSystem spec of
          AS.Db.SQLite -> ManagedSqliteDatabase
          AS.Db.PostgreSQL -> ManagedPostgresDatabase
  where
    isDbUrlInDotEnvServer = any ((== databaseUrlEnvVarName) . fst) spec.devEnvVarsServer

-- | Connection URL of the database Wasp passes to the app and to Prisma in
-- development:
--
-- * For the dev database Wasp manages, its URL. 'Nothing' if it's not running.
--
-- * When the user set @DATABASE_URL@ in the environment but not @DIRECT_URL@,
--   the @DATABASE_URL@ from the environment. Passing it on also sets
--   @DIRECT_URL@ (see 'devDatabaseEnvVars'), so a @DIRECT_URL@ in .env.server
--   can't make Prisma run migrations against a different database.
--
-- * Otherwise, 'Nothing', since the app and Prisma get the database URLs from
--   the environment or from .env.server themselves.
findDevDatabaseUrl :: AppSpec -> IO (Maybe String)
findDevDatabaseUrl spec =
  findDevDatabase spec >>= \case
    CustomDatabase InEnvironment ->
      lookupEnv directUrlEnvVarName >>= \case
        Just _ -> return Nothing
        Nothing -> lookupEnv databaseUrlEnvVarName
    CustomDatabase InDotEnvServer -> return Nothing
    ManagedSqliteDatabase -> return $ Just DevSqlite.defaultDevDbFile
    ManagedPostgresDatabase ->
      fmap DevPostgres.getDevConnectionUrl
        <$> DevPostgres.discoverProjectsRunningDevDb spec.waspProjectDir (ASV.getApp spec).name

-- | Sets both @DATABASE_URL@ and @DIRECT_URL@ to the given URL, so Prisma runs
-- migrations against the same database the app uses.
devDatabaseEnvVars :: Maybe String -> [EnvVar]
devDatabaseEnvVars Nothing = []
devDatabaseEnvVars (Just devDatabaseUrl) =
  [ (databaseUrlEnvVarName, devDatabaseUrl),
    (directUrlEnvVarName, devDatabaseUrl)
  ]

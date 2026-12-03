-- | Runtime checks look at the compiled project together with what's running
-- on the dev machine (e.g. the dev database), unlike compilation, which only
-- depends on the project's files.
module Wasp.Project.RuntimeCheck
  ( RuntimeCheckWarning,
    runRuntimeChecks,
  )
where

import Data.Maybe (maybeToList)
import StrongPath (Abs, Dir, Path')
import qualified Wasp.AppSpec as AS
import qualified Wasp.Generator as Generator
import qualified Wasp.Generator.DbGenerator as DbGenerator
import Wasp.Project.Db.Dev (devDatabaseEnvVars, findDevDatabaseUrl)

type RuntimeCheckWarning = String

-- | Needs 'PrismaCliReady'.
runRuntimeChecks :: AS.AppSpec -> Path' Abs (Dir Generator.GeneratedAppDir) -> IO [RuntimeCheckWarning]
runRuntimeChecks = warnIfDbNeedsMigration

-- | Warns if the dev database needs a migration.
-- Needs 'PrismaCliReady'.
warnIfDbNeedsMigration :: AS.AppSpec -> Path' Abs (Dir Generator.GeneratedAppDir) -> IO [RuntimeCheckWarning]
warnIfDbNeedsMigration appSpec outDir = do
  envVars <- devDatabaseEnvVars <$> findDevDatabaseUrl appSpec
  map show . maybeToList <$> DbGenerator.warnIfDbNeedsMigration envVars appSpec outDir

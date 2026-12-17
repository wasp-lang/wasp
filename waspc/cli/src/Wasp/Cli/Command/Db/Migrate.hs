module Wasp.Cli.Command.Db.Migrate
  ( migrateDev,
    migrateArgsParser,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Options.Applicative qualified as Opt
import StrongPath (Abs, Dir, Path', (</>))
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Db (makeDbCommand)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.DevDb.ArgumentsParser (DevDbOptions, withDevDbOptions)
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Env (EnvVar)
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.DbGenerator.Common (MigrateArgs (..))
import Wasp.Generator.DbGenerator.Operations qualified as DbOps
import Wasp.Generator.ServerGenerator.RunConfig qualified as ServerGenerator
import Wasp.Generator.Setup (SetupGoal (PrismaCliReady))
import Wasp.Message qualified as Msg
import Wasp.Project.Common (dotWaspDirInWaspProjectDir, generatedAppDirInDotWaspDir)
import Wasp.Project.Db.Migrations (DbMigrationsDir, dbMigrationsDirInWaspProjectDir)

-- | NOTE(shayne): Performs database schema migration (based on current schema) in the generated project.
-- This assumes the wasp project migrations dir was copied from wasp source project by a previous compile.
-- The migrate function takes care of copying migrations from the generated project back to the source code.
migrateDev :: (MigrateArgs, DevDbOptions) -> Command ()
migrateDev (migrateArgs, devDbOptions) = makeDbCommand devDbOptions [PrismaCliReady] $ \_appSpec projectRunConfig -> do
  InWaspProject waspProjectDir <- require
  ValidNodeAndProjectPackageManager _ <- require
  let waspDbMigrationsDir = waspProjectDir </> dbMigrationsDirInWaspProjectDir
  let generatedAppDir =
        waspProjectDir
          </> dotWaspDirInWaspProjectDir
          </> generatedAppDirInDotWaspDir

  migrateDatabase (ServerGenerator.makeEnvVars projectRunConfig) migrateArgs generatedAppDir waspDbMigrationsDir

migrateDatabase :: [EnvVar] -> MigrateArgs -> Path' Abs (Dir GeneratedAppDir) -> Path' Abs (Dir DbMigrationsDir) -> Command ()
migrateDatabase envVars migrateArgs generatedAppDir dbMigrationsDir = do
  console <- getConsole
  cliSendMessageC $ Msg.Start "Starting database migration..."
  liftIO (DbOps.migrateDevAndCopyToSource console.writeRawOutput envVars dbMigrationsDir generatedAppDir migrateArgs) >>= \case
    Left err -> throwError $ CommandError "Migrate dev failed" err
    Right () -> cliSendMessageC $ Msg.Success "Database successfully migrated."

migrateArgsParser :: ArgsParser (MigrateArgs, DevDbOptions)
migrateArgsParser =
  withDevDbOptions
    $ ArgsParser "wasp db migrate-dev"
    $ MigrateArgs
      <$> Opt.optional (Opt.strOption (Opt.long "name" <> Opt.metavar "NAME" <> Opt.help "Migration name"))
      <*> Opt.switch (Opt.long "create-only" <> Opt.help "Create the migration without applying it")

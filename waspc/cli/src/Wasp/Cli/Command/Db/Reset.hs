module Wasp.Cli.Command.Db.Reset
  ( reset,
    ResetArgs (..),
    resetArgsParser,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Options.Applicative qualified as Opt
import StrongPath ((</>))
import Wasp.Cli.Command (Command, CommandError (..), getConsole, require)
import Wasp.Cli.Command.Db (makeDbCommand)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.DevDb.ArgumentsParser (DevDbOptions, withDevDbOptions)
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Generator.DbGenerator.Common (ResetArgs (..))
import Wasp.Generator.DbGenerator.Operations (dbReset)
import Wasp.Generator.ServerGenerator.RunConfig qualified as ServerGenerator
import Wasp.Generator.Setup (SetupGoal (PrismaCliReady))
import Wasp.Message qualified as Msg
import Wasp.Project.Common (dotWaspDirInWaspProjectDir, generatedAppDirInDotWaspDir)

reset :: (ResetArgs, DevDbOptions) -> Command ()
reset (resetArgs, devDbOptions) = makeDbCommand devDbOptions [PrismaCliReady] $ \_appSpec projectRunConfig -> do
  InWaspProject waspProjectDir <- require
  ValidNodeAndProjectPackageManager _ <- require
  let genProjectDir =
        waspProjectDir
          </> dotWaspDirInWaspProjectDir
          </> generatedAppDirInDotWaspDir

  console <- getConsole
  cliSendMessageC $ Msg.Start "Resetting the database..."
  liftIO (dbReset console.writeRawOutput (ServerGenerator.makeEnvVars projectRunConfig) genProjectDir resetArgs) >>= \case
    Left errorMsg -> throwError $ CommandError "Database reset failed" errorMsg
    Right () -> cliSendMessageC $ Msg.Success "Database reset successfully!"

resetArgsParser :: ArgsParser (ResetArgs, DevDbOptions)
resetArgsParser =
  withDevDbOptions
    $ ArgsParser "wasp db reset"
    $ ResetArgs
      <$> Opt.switch
        ( Opt.long "force"
            <> Opt.help "Skip the confirmation prompt"
        )

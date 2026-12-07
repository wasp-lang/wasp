module Wasp.Cli.Command.Db.Reset
  ( reset,
    ResetArgs (..),
    resetArgsParser,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Options.Applicative as Opt
import StrongPath ((</>))
import Wasp.Cli.Command (Command, getConsole, require, singleProblemError)
import Wasp.Cli.Command.Db (makeDbCommand)
import Wasp.Cli.Command.Message (handOverTerminalC, runTaskC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.DevDb.ArgumentsParser (DevDbOptions, withDevDbOptions)
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Generator.DbGenerator.Common (ResetArgs (..))
import Wasp.Generator.DbGenerator.Operations (dbReset)
import qualified Wasp.Generator.ServerGenerator.RunConfig as ServerGenerator
import Wasp.Generator.Setup (SetupGoal (PrismaCliReady))
import Wasp.Project.Common (dotWaspDirInWaspProjectDir, generatedAppDirInDotWaspDir)

reset :: (ResetArgs, DevDbOptions) -> Command ()
reset (resetArgs, devDbOptions) = makeDbCommand devDbOptions [PrismaCliReady] $ \_appSpec projectRunConfig -> do
  InWaspProject waspProjectDir <- require
  ValidNodeAndProjectPackageManager <- require
  let genProjectDir =
        waspProjectDir
          </> dotWaspDirInWaspProjectDir
          </> generatedAppDirInDotWaspDir

  console <- getConsole
  runTaskC "Resetting the database..." "Database reset successfully!" "Failed to reset the database" . handOverTerminalC $
    liftIO (dbReset console.writeRawOutput (ServerGenerator.makeEnvVars projectRunConfig) genProjectDir resetArgs)
      >>= either (throwError . singleProblemError "Database reset failed") return

resetArgsParser :: ArgsParser (ResetArgs, DevDbOptions)
resetArgsParser =
  withDevDbOptions
    $ ArgsParser "wasp db reset"
    $ ResetArgs
      <$> Opt.switch
        ( Opt.long "force"
            <> Opt.help "Skip the confirmation prompt"
        )

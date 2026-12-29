module Wasp.Cli.Command.Show.Status
  ( statusShowSubcommand,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Wasp.Cli.Command (Command, CommandError (..), require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Show.Subcommand (ShowSubcommand (..))
import Wasp.Cli.DevStatus (DevStatus, DevStatusReadError (..))
import Wasp.Cli.DevStatus qualified as DevStatus

statusShowSubcommand :: ShowSubcommand
statusShowSubcommand =
  ShowSubcommand
    { name = "status",
      description = "Information about the running `wasp dev` session.",
      getData = getDevStatus
    }

getDevStatus :: Command DevStatus
getDevStatus = do
  InWaspProject waspProjectDir <- require
  liftIO (DevStatus.readDevStatus waspProjectDir) >>= \case
    Right devStatus -> return devStatus
    Left DevSessionNotRunning -> throwError noDevSessionError
    Left DevStatusUnavailable -> throwError devStatusUnavailableError
  where
    noDevSessionError = CommandError "No dev session running" "`wasp dev` is not running for this project."
    devStatusUnavailableError =
      CommandError
        "Dev status unavailable"
        "`wasp dev` appears to be running, but its status file could not be read. Try again in a moment."

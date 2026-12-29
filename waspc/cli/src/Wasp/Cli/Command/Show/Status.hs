module Wasp.Cli.Command.Show.Status
  ( statusShowSubcommand,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Wasp.Cli.Command (Command, CommandError (..), require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Show.Subcommand (ShowSubcommand (..))
import Wasp.Cli.DevStatus (DevStatus)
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
  liftIO (DevStatus.readDevStatus waspProjectDir)
    >>= maybe (throwError noDevSessionError) return
  where
    noDevSessionError = CommandError "No dev session running" "`wasp dev` is not running for this project."

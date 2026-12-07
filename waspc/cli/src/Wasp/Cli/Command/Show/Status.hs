module Wasp.Cli.Command.Show.Status
  ( statusShowSubcommand,
  )
where

import Control.Monad.Except (throwError)
import Wasp.Cli.Command (Command, CommandError (..))
import Wasp.Cli.Command.Show.Subcommand (ShowSubcommand (..))
import Wasp.Cli.DevStatus (DevStatus)
import qualified Wasp.Cli.DevStatus as DevStatus

statusShowSubcommand :: ShowSubcommand
statusShowSubcommand =
  ShowSubcommand
    { name = "status",
      description = "Information about the running `wasp dev` session.",
      getData = getDevStatus
    }

getDevStatus :: Command DevStatus
getDevStatus =
  DevStatus.read >>= maybe (throwError noDevSessionError) return
  where
    noDevSessionError = CommandError "No dev session running" "`wasp dev` is not running for this project."

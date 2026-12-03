module Wasp.Cli.Command.Show.Status
  ( statusShowSubcommand,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Wasp.Cli.Command (Command, CommandError (..), require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Show.Subcommand (ShowSubcommand (..))
import Wasp.Cli.DevStatus.Data (DevStatus)
import Wasp.Cli.DevStatus.File (readDevStatusFile)
import Wasp.Cli.ProjectLock (isProjectLocked)

statusShowSubcommand :: ShowSubcommand
statusShowSubcommand =
  ShowSubcommand
    { name = "status",
      description = "Information about the running `wasp start` session.",
      getData = getDevStatus
    }

-- | The dev status file outlives its `wasp start` session if that one crashed,
-- and `wasp start` holds the project lock while it runs, so we ignore the file
-- while the project is unlocked. Any Wasp command can hold the lock though, so
-- a file left by a crashed session is still shown while e.g. `wasp build` runs.
getDevStatus :: Command DevStatus
getDevStatus = do
  InWaspProject waspProjectDir <- require
  isLocked <- liftIO $ isProjectLocked waspProjectDir
  maybeDevStatus <- liftIO $ readDevStatusFile waspProjectDir
  case (isLocked, maybeDevStatus) of
    (True, Just devStatus) -> return devStatus
    _noDevSession -> throwError $ CommandError "No dev session running" "`wasp start` is not running for this project."

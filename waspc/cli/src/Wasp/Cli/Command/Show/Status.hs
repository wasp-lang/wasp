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
import Wasp.Cli.DevStatus.File (readDevStatusFile, readDevStatusOfLockHolder)
import qualified Wasp.Cli.ProjectLock as ProjectLock

statusShowSubcommand :: ShowSubcommand
statusShowSubcommand =
  ShowSubcommand
    { name = "status",
      description = "Information about the running `wasp start` session.",
      getData = getDevStatus
    }

getDevStatus :: Command DevStatus
getDevStatus = do
  InWaspProject waspProjectDir <- require
  -- A crashed `wasp start` leaves its file behind, so we only read the file
  -- while something holds the project lock.
  isProjectLockHeld <- ProjectLock.isHeld
  maybeDevStatus <-
    if isProjectLockHeld
      then ProjectLock.readHolder >>= liftIO . readDevStatus waspProjectDir
      else return Nothing
  maybe (throwError noDevSessionError) return maybeDevStatus
  where
    -- We can't tell who holds the lock on Windows, where a locked file can't
    -- be read.
    readDevStatus waspProjectDir Nothing = readDevStatusFile waspProjectDir
    readDevStatus waspProjectDir (Just lockHolder) = readDevStatusOfLockHolder waspProjectDir lockHolder

    noDevSessionError = CommandError "No dev session running" "`wasp start` is not running for this project."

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
  ProjectLock.acquire $ \case
    -- A crashed `wasp start` leaves its file behind, so we only read the file
    -- while something holds the project lock.
    Right _unlockedProject -> throwError noDevSessionError
    Left maybeLockHolder -> liftIO (readDevStatus waspProjectDir maybeLockHolder) >>= maybe (throwError noDevSessionError) return
  where
    -- We can't tell who holds the lock on Windows, where a locked file can't
    -- be read.
    readDevStatus waspProjectDir Nothing = readDevStatusFile waspProjectDir
    readDevStatus waspProjectDir (Just lockHolder) = readDevStatusOfLockHolder waspProjectDir lockHolder

    noDevSessionError = CommandError "No dev session running" "`wasp start` is not running for this project."

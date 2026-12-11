module Wasp.Cli.ProjectLock
  ( ProjectLock,
    acquireExclusive,
    acquireExclusiveWithLock,
    acquire,
    WaspProcessId,
    describeLockHolder,
    WaspProjectLockfile,
    projectLockFileInWaspProjectDir,
  )
where

import Control.Monad.Catch (bracket)
import Control.Monad.Error.Class (throwError)
import Control.Monad.IO.Class (liftIO)
import Wasp.Cli.Command (Command, CommandError (CommandError), require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.ProjectLock.Data (ProjectLockData (..), WaspProcessId)
import Wasp.Cli.ProjectLock.Handle
  ( ProjectLock,
    WaspProjectLockfile,
    acquireProjectLock,
    projectLockFileInWaspProjectDir,
    releaseProjectLock,
  )

-- | Runs the given action while holding an exclusive lock, so no other Wasp
-- process can run at the same time. Throws a 'CommandError' if another process
-- already holds the lock.
acquireExclusive :: Command a -> Command a
acquireExclusive = acquireExclusiveWithLock . const

-- | Like 'acquireExclusive', but passes the 'ProjectLock' to the action so
-- callers can prove they hold the lock.
acquireExclusiveWithLock :: (ProjectLock -> Command a) -> Command a
acquireExclusiveWithLock action =
  acquire $ \case
    Left maybeProjectLockData -> throwError $ makeLockedProjectError maybeProjectLockData
    Right projectLock -> action projectLock

-- | Runs the given action with the result of 'acquireProjectLock'. If we got
-- the lock, it's released once the action finishes.
acquire ::
  (Either (Maybe ProjectLockData) ProjectLock -> Command b) ->
  Command b
acquire action = do
  InWaspProject waspProjectDir <- require

  bracket
    (liftIO $ acquireProjectLock waspProjectDir)
    (liftIO . mapM_ releaseProjectLock)
    action

makeLockedProjectError :: Maybe ProjectLockData -> CommandError
makeLockedProjectError maybeProjectLockData =
  CommandError "Wasp project is already in use" $
    describeLockHolder ((.pid) <$> maybeProjectLockData)
      ++ " is already running for this project. Wait for it, or stop it and try again."

-- | Names the Wasp process holding the project lock, for messages to the user.
-- In the future, this function might provide more detailed information about
-- the lock holder, such as the command being run or the time it acquired the
-- lock.
describeLockHolder :: Maybe WaspProcessId -> String
describeLockHolder (Just pid) = "A Wasp command (PID " ++ show pid ++ ")"
describeLockHolder Nothing = "A Wasp command"

-- | The PostgreSQL dev database that Wasp runs in Docker for a project.
module E2E.DevDb
  ( startDevDb,
    DevDbDockerNames (..),
    getDevDbDockerNames,
    removeDevDbContainerAndVolume,
    waitUntilDevDbContainerIsGone,
    dockerWithinWait,
    devDbStartingMessage,
  )
where

import Data.Text qualified as T
import E2E.Command (Command (..), waspCli)
import E2E.Docker (dockerCleanup, dockerCommand)
import E2E.Process (ProcessResult, RunningProcess, run, startInBackground, stdoutLines, waitForOutput)
import E2E.TestM (TestM)
import E2E.Wait (settleTimeoutSeconds, waitUntil)
import E2E.Wasp (getProjectDirAndAppName)
import Wasp.Db.Postgres (defaultPostgresPort)
import Wasp.Project.Db.Dev.Postgres qualified as Dev.Postgres

-- | Runs @wasp db start@ with extra arguments, and returns once the database is
-- ready. `wasp db start` runs it in the foreground until it's stopped.
startDevDb :: [String] -> TestM RunningProcess
startDevDb arguments = do
  devDb <- startInBackground . waspCli $ ["db", "start"] ++ arguments
  waitForOutput devDb "PostgreSQL dev database is ready" devDbReadyTimeoutSeconds
  return devDb

-- | Pulling the image, creating the volume, and PostgreSQL's first start.
devDbReadyTimeoutSeconds :: Int
devDbReadyTimeoutSeconds = 3 * 60

-- | The names of the dev database's Docker container and volume, which Wasp
-- derives from the project.
data DevDbDockerNames = DevDbDockerNames
  { containerName :: String,
    volumeName :: String
  }

-- | Derives the names like Wasp does, so that the test can register their
-- cleanup before anything creates them.
getDevDbDockerNames :: TestM DevDbDockerNames
getDevDbDockerNames = do
  (projectDir, appName) <- getProjectDirAndAppName
  -- The names don't depend on the port.
  let devDbSpec = Dev.Postgres.makeDevPostgresDbSpec projectDir appName defaultPostgresPort
  return DevDbDockerNames {containerName = devDbSpec.dockerContainerName, volumeName = devDbSpec.dockerVolumeName}

-- | For when the test fails before Wasp removes the container or before the
-- test removes the volume. Otherwise they're already gone, which is fine.
removeDevDbContainerAndVolume :: DevDbDockerNames -> TestM ()
removeDevDbContainerAndVolume devDbDockerNames = do
  dockerCleanup ["rm", "--force", devDbDockerNames.containerName]
  dockerCleanup ["volume", "rm", "--force", devDbDockerNames.volumeName]

-- | Docker removes the container a moment after Wasp stops the database.
waitUntilDevDbContainerIsGone :: DevDbDockerNames -> TestM ()
waitUntilDevDbContainerIsGone devDbDockerNames =
  waitUntil "the dev database container is gone" settleTimeoutSeconds $
    null . stdoutLines <$> dockerWithinWait ["ps", "--all", "--quiet", "--filter", "volume=" ++ devDbDockerNames.volumeName]

-- | For the conditions of 'waitUntil', which only checks its deadline between
-- checks: a hung `docker` command mustn't outlast the wait.
dockerWithinWait :: [String] -> TestM ProcessResult
dockerWithinWait arguments = run (dockerCommand arguments) {timeoutSeconds = settleTimeoutSeconds}

-- | What a Wasp command prints when it starts the dev database, and not when it
-- uses one that's already running.
devDbStartingMessage :: T.Text
devDbStartingMessage = "Starting a PostgreSQL dev database"

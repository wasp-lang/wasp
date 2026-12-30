module Wasp.Cli.DevDb
  ( startPostgresDevDb,
    withDevDbIfNeeded,
    throwCustomDatabaseInUseError,
  )
where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (async, cancel, race, wait)
import Control.Monad.Catch (bracket)
import Control.Monad.Except qualified as E
import Control.Monad.IO.Class (liftIO)
import Data.List (intercalate)
import Network.Socket (PortNumber)
import StrongPath (Abs, Dir, File', Path', Rel, fromRelFile)
import System.Exit (ExitCode)
import Text.Printf (printf)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Cli.Command (Command, getConsole, singleProblemError)
import Wasp.Cli.Command.Common (throwIfExeIsNotAvailable)
import Wasp.Cli.Command.Message (cliSendMessageC, runTaskC)
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.DevDb.ArgumentsParser (DevDbOptions (..))
import Wasp.Cli.Port (resolvePort)
import Wasp.Db.Postgres (defaultPostgresPort)
import Wasp.Job qualified as Job
import Wasp.Message qualified as Msg
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.Db (databaseUrlEnvVarName)
import Wasp.Project.Db.Dev (CustomDatabaseSource (..), DevDatabase (..), findDevDatabase)
import Wasp.Project.Db.Dev.Postgres qualified as Dev.Postgres
import Wasp.Project.Env (dotEnvServer)
import Wasp.Util (checkExitSuccess, indent, isBlank)
import Wasp.Util.Docker qualified as Docker
import Wasp.Util.IO.Process (WriteOutput)
import Wasp.Util.TextStyle (styleLiteral)

startPostgresDevDb :: Path' Abs (Dir WaspProjectDir) -> String -> DevDbOptions -> Command ()
startPostgresDevDb waspProjectDir appName devDbOptions =
  liftIO (Dev.Postgres.discoverProjectsRunningDevDb waspProjectDir appName) >>= \case
    Just runningDb -> throwDbIsAlreadyRunningError runningDb
    Nothing ->
      withNewPostgresDevDbContainer waspProjectDir appName devDbOptions $ \waitForDbExit -> do
        cliSendMessageC $ Msg.Info "Press Ctrl+C to stop it."
        waitForDbExit
  where
    throwDbIsAlreadyRunningError :: Dev.Postgres.DevDbSpec -> Command ()
    throwDbIsAlreadyRunningError devDbSpec =
      E.throwError
        $ singleProblemError ("Your PostgreSQL dev database is already running on port " ++ styleLiteral (show devDbSpec.port))
        $ showFacts
        $ connectionFacts devDbSpec

-- | Runs the action with the database the app uses in development available:
-- Wasp starts its managed PostgreSQL database if it isn't running yet.
withDevDbIfNeeded :: AS.AppSpec -> DevDbOptions -> Command a -> Command a
withDevDbIfNeeded appSpec devDbOptions action =
  liftIO (findDevDatabase appSpec) >>= \case
    CustomDatabase _ -> action
    ManagedSqliteDatabase -> action
    -- Runs the action with the project's PostgreSQL dev database: the one that's
    -- already running, or a new one that is stopped and removed when the action
    -- finishes.
    ManagedPostgresDatabase ->
      liftIO (Dev.Postgres.discoverProjectsRunningDevDb waspProjectDir appName) >>= \case
        Just runningDb -> do
          throwUnlessDevDbAcceptsConnections =<< liftIO (Dev.Postgres.waitUntilDevDbAcceptsConnections runningDb)
          action
        Nothing -> withNewPostgresDevDbContainer waspProjectDir appName devDbOptions $ const action
  where
    waspProjectDir = appSpec.waspProjectDir
    appName = (ASV.getApp appSpec).name

-- | Starts the project's PostgreSQL dev database, and runs the action once the
-- database accepts connections. The action gets a way to wait for the database
-- to exit. The database is stopped and removed when the action finishes.
withNewPostgresDevDbContainer :: forall a. Path' Abs (Dir WaspProjectDir) -> String -> DevDbOptions -> (Command () -> Command a) -> Command a
withNewPostgresDevDbContainer waspProjectDir appName devDbOptions action = do
  throwIfDockerIsNotAvailable
  startDbOnPort =<< resolveDevDbPort
  where
    resolveDevDbPort :: Command PortNumber
    resolveDevDbPort =
      resolvePort
        devDbOptions.dbPort
        defaultPostgresPort
        []
        ("Choose a different port with " ++ styleLiteral "--db-port" ++ ", or free up this one.")
        ("Free at least one of those ports by exiting the program listening on it, or choose the port yourself with " ++ styleLiteral "--db-port" ++ ".")

    startDbOnPort :: PortNumber -> Command a
    startDbOnPort port = do
      console <- getConsole
      let devDbSpec = Dev.Postgres.makeDevPostgresDbSpec waspProjectDir appName port
      -- Cancelling the database job stops the container, which `docker run --rm`
      -- then removes.
      -- The job waits for this signal so that its output can't come before the
      -- task's start message.
      startMessageShown <- liftIO newEmptyMVar
      let runDbJobAfterStartMessage = takeMVar startMessageShown >> runDbJob console.writeRawOutput devDbSpec
      bracket (liftIO $ async runDbJobAfterStartMessage) (liftIO . cancel) $ \dbJob -> do
        let waitForDbExit = do
              exitCode <- liftIO $ wait dbJob
              throwIfDbFailed exitCode
        runTaskC "Getting the PostgreSQL dev database ready" $ do
          cliSendMessageC $ Msg.Info $ indent 2 $ showFacts $ connectionFacts devDbSpec ++ dockerRunFacts
          liftIO $ putMVar startMessageShown ()
          liftIO (race (wait dbJob) (Dev.Postgres.waitUntilDevDbAcceptsConnections devDbSpec)) >>= \case
            Right connectionCheck -> throwUnlessDevDbAcceptsConnections connectionCheck
            Left _exitCode -> throwDbError "The database stopped before accepting connections."
        action waitForDbExit

    runDbJob :: WriteOutput -> Dev.Postgres.DevDbSpec -> IO ExitCode
    runDbJob writeOutput devDbSpec =
      Job.run writeOutput
        $ Job.prefixWith Job.Db
        $ Dev.Postgres.runDevPostgresDb devDbSpec devDbOptions.dbImage devDbOptions.dbVolumeMountPath

    throwIfDbFailed :: ExitCode -> Command ()
    throwIfDbFailed exitCode =
      either throwDbError return $
        checkExitSuccess "Running the PostgreSQL dev database" exitCode

    -- These lines describe what `docker run` is about to use, so we print them
    -- only when starting the database: an already running container might have
    -- been started with a different image or mount path than the current
    -- invocation's arguments.
    dockerRunFacts :: [(String, String)]
    dockerRunFacts =
      [ ("Docker image", devDbOptions.dbImage),
        ("Volume mount path", devDbOptions.dbVolumeMountPath)
      ]

throwUnlessDevDbAcceptsConnections :: Dev.Postgres.ConnectionCheck -> Command ()
throwUnlessDevDbAcceptsConnections = \case
  Dev.Postgres.AcceptsConnections -> return ()
  Dev.Postgres.UnableToCheckConnection ->
    throwDbError "Unable to check the database connection. Check that the database Docker image is a valid PostgreSQL image."

throwDbError :: String -> Command a
throwDbError = E.throwError . singleProblemError "Dev database failed"

throwIfDockerIsNotAvailable :: Command ()
throwIfDockerIsNotAvailable = do
  throwIfExeIsNotAvailable
    "docker"
    ("To run PostgreSQL dev database, Wasp needs " ++ styleLiteral "docker" ++ " installed and in " ++ styleLiteral "PATH" ++ ".")
  throwIfDockerDaemonIsNotReachable
  where
    throwIfDockerDaemonIsNotReachable :: Command ()
    throwIfDockerDaemonIsNotReachable =
      liftIO Docker.checkDockerDaemonConnection >>= \case
        Right () -> return ()
        Left dockerError ->
          E.throwError $
            singleProblemError
              "Couldn't connect to the Docker daemon"
              ( "To run PostgreSQL dev database, Wasp needs Docker to be running."
                  <> " Make sure Docker is started (e.g. by opening Docker Desktop) and try again."
                  <> describeDockerError dockerError
              )

    describeDockerError dockerError
      | isBlank dockerError = ""
      | otherwise = "\n\nDocker reported:\n" <> dockerError

connectionFacts :: Dev.Postgres.DevDbSpec -> [(String, String)]
connectionFacts devDbSpec =
  [ ("Connection URL", Dev.Postgres.getDevConnectionUrl devDbSpec),
    ("Docker volume", devDbSpec.dockerVolumeName)
  ]

-- | Shows each fact on its own line, as "name: value", with the values lined
-- up.
showFacts :: [(String, String)] -> String
showFacts facts = intercalate "\n" $ map showFact facts
  where
    showFact (name, value) = padToLength labelLength (name ++ ":") ++ " " ++ styleLiteral value
    padToLength targetLength text = text ++ replicate (targetLength - length text) ' '
    labelLength = maximum $ map ((+ 1) . length . fst) facts

throwCustomDatabaseInUseError :: CustomDatabaseSource -> Command a
throwCustomDatabaseInUseError =
  E.throwError . singleProblemError "You are using custom database already" . \case
    InEnvironment ->
      "Wasp has detected existing "
        <> databaseUrlEnvVarName
        <> " var in your environment.\n"
        <> "To have Wasp run the dev database for you, make sure you remove that env var first."
    InDotEnvServer ->
      printf
        ( "Wasp has detected that you have defined %s env var in your %s file.\n"
            <> "To have Wasp run the dev database for you, make sure you remove that env var first."
        )
        databaseUrlEnvVarName
        (fromRelFile (dotEnvServer :: Path' (Rel WaspProjectDir) File'))

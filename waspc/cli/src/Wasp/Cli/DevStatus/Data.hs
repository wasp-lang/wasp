{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Data
  ( DevStatus (..),
    makeInitialDevStatus,
    isServerUpToDate,
    recordDevUrls,
    recordWatcherEvent,
    recordServerStatus,
    recordDbMigrationStatus,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..), startingGeneratedAppStatus)
import Wasp.Cli.DevStatus.Urls (DevUrls)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.WatcherEvent (WatcherEvent (..), generatedAppStatusAfter)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerStatus (..), initialServerStatus)
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..))

-- | State of the running `wasp dev` session, written to `dev-status.json` for
-- other Wasp commands (`wasp db`, `wasp show status`) to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    -- | 'Nothing' until the initial compile finishes.
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus,
    server :: ServerStatus,
    -- | 'Nothing' until the initial database migration check finishes.
    database :: Maybe DbMigrationStatus,
    -- | 'Nothing' until the first successful recompile.
    lastSuccessfulCompileStartedAt :: Maybe UTCTime
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      urls = Nothing,
      generatedApp = startingGeneratedAppStatus,
      server = initialServerStatus,
      database = Nothing,
      lastSuccessfulCompileStartedAt = Nothing
    }

isServerUpToDate :: DevStatus -> Bool
isServerUpToDate devStatus = case devStatus.server of
  ServerRunning serverCompileStartTime ->
    devStatus.generatedApp == UpToDate
      && maybe True (serverCompileStartTime >=) devStatus.lastSuccessfulCompileStartedAt
  _ -> False

recordDevUrls :: DevUrls -> DevStatus -> DevStatus
recordDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

recordWatcherEvent :: WatcherEvent -> DevStatus -> DevStatus
recordWatcherEvent watcherEvent devStatus = case watcherEvent of
  Compiled (SuccessfulCompile _ compileChanges) ->
    withGeneratedAppStatus {lastSuccessfulCompileStartedAt = Just $ _compileStartTime compileChanges}
  DbMigrationChecked dbMigrationStatus ->
    devStatus {database = Just dbMigrationStatus}
  _ -> withGeneratedAppStatus
  where
    withGeneratedAppStatus = case generatedAppStatusAfter watcherEvent of
      Just generatedAppStatus -> devStatus {generatedApp = generatedAppStatus}
      Nothing -> devStatus

recordServerStatus :: ServerStatus -> DevStatus -> DevStatus
recordServerStatus serverStatus devStatus = devStatus {server = serverStatus}

recordDbMigrationStatus :: DbMigrationStatus -> DevStatus -> DevStatus
recordDbMigrationStatus dbMigrationStatus devStatus = devStatus {database = Just dbMigrationStatus}

{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatus.Internal
  ( -- * Data types
    DevStatus (..),
    GeneratedAppStatus (..),
    CompileVersion (..),
    DevUrls (..),
    DevStatusFile,
    DevStatusHandle,

    -- * Pure constructors, queries & transitions
    makeInitialDevStatus,
    initialGeneratedAppStatus,
    makeDevUrls,
    isServerUpToDate,
    setDevUrls,
    setGeneratedAppStatus,
    setCompileSucceeded,
    setServerStatus,
    setDbMigrationStatus,

    -- * Handle lifecycle & recording
    withDevStatusReportingInDir,
    readDevStatusInDir,
    recordDevUrls,
    recordGeneratedAppStatus,
    recordCompileSucceeded,
    recordServerStatus,
    recordDbMigrationStatus,

    -- * Status file I/O (exported for tests)
    devStatusFileInWaspProjectDir,
    writeDevStatusFile,
    readDevStatusFile,
    removeDevStatusFile,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception (IOException, try)
import Control.Monad (when)
import Control.Monad.Catch (MonadMask, bracket_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson (FromJSON, ToJSON)
import Data.Aeson qualified as Aeson
import GHC.Generics (Generic)
import Network.URI (URI)
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import StrongPath qualified as SP
import System.Directory qualified as Directory
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
import Wasp.Cli.ProjectLock.Handle qualified as ProjectLock.Handle
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.ServerStatus (CompileStartTime, ServerStatus (..), initialServerStatus)
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Util.IO qualified as IOUtil

-- | State of a running `wasp dev` session, for other Wasp commands to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus,
    server :: ServerStatus,
    database :: Maybe DbMigrationStatus
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data GeneratedAppStatus
  = Compiling
  | UpToDate CompileVersion
  | CompilationFailed
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data CompileVersion
  = InitialCompile
  | RecompiledAt CompileStartTime
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data DevUrls = DevUrls
  { client :: URI,
    server :: URI
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      -- 'Nothing' until the initial compile finishes.
      urls = Nothing,
      generatedApp = initialGeneratedAppStatus,
      server = initialServerStatus,
      -- 'Nothing' until the initial database migration check finishes.
      database = Nothing
    }

initialGeneratedAppStatus :: GeneratedAppStatus
initialGeneratedAppStatus = Compiling

makeDevUrls :: ProjectRunConfig -> DevUrls
makeDevUrls projectRunConfig =
  DevUrls
    { client = projectRunConfig.clientUrl,
      server = projectRunConfig.serverUrl
    }

isServerUpToDate :: DevStatus -> Bool
isServerUpToDate devStatus = case (devStatus.generatedApp, devStatus.server) of
  (UpToDate InitialCompile, ServerRunning _) -> True
  (UpToDate (RecompiledAt compileStartTime), ServerRunning serverCompileStartTime) ->
    serverCompileStartTime >= compileStartTime
  _ -> False

setDevUrls :: DevUrls -> DevStatus -> DevStatus
setDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

setGeneratedAppStatus :: GeneratedAppStatus -> DevStatus -> DevStatus
setGeneratedAppStatus generatedAppStatus devStatus = devStatus {generatedApp = generatedAppStatus}

setCompileSucceeded :: CompileStartTime -> DbMigrationStatus -> DevStatus -> DevStatus
setCompileSucceeded compileStartTime dbMigrationStatus devStatus =
  devStatus
    { generatedApp = UpToDate $ RecompiledAt compileStartTime,
      database = Just dbMigrationStatus
    }

setServerStatus :: ServerStatus -> DevStatus -> DevStatus
setServerStatus serverStatus DevStatus {pid, urls, generatedApp, database} =
  DevStatus {pid, urls, generatedApp, server = serverStatus, database}

setDbMigrationStatus :: DbMigrationStatus -> DevStatus -> DevStatus
setDbMigrationStatus dbMigrationStatus devStatus = devStatus {database = Just dbMigrationStatus}

-- | Mirrors the 'DevStatus' of the running `wasp dev` session, for other
-- processes to read. It only exists while `wasp dev` runs.
data DevStatusFile

devStatusFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File DevStatusFile)
devStatusFileInWaspProjectDir = dotWaspDirInWaspProjectDir </> [relfile|dev-status.json|]

writeDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> DevStatus -> IO ()
writeDevStatusFile waspProjectDir devStatus = do
  Directory.createDirectoryIfMissing True $ SP.fromAbsDir $ SP.parent filePath
  IOUtil.writeFileBytesAtomically filePath $ Aeson.encode devStatus
  where
    filePath = waspProjectDir </> devStatusFileInWaspProjectDir

readDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatusFile waspProjectDir =
  try (IOUtil.readFileBytes $ waspProjectDir </> devStatusFileInWaspProjectDir) >>= \case
    Left (_ :: IOException) -> return Nothing
    Right contents -> return $ Aeson.decode contents

removeDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> IO ()
removeDevStatusFile waspProjectDir =
  IOUtil.deleteFileIfExists $ waspProjectDir </> devStatusFileInWaspProjectDir

data DevStatusHandle = DevStatusHandle
  { waspProjectDir :: Path' Abs (Dir WaspProjectDir),
    devStatusMVar :: MVar DevStatus
  }

-- | Writes the initial dev status file and removes it once the action finishes.
--
-- Requires holding the 'ProjectLock' so no other Wasp command can write to the
-- status file concurrently.
withDevStatusReportingInDir ::
  (MonadIO m, MonadMask m) =>
  ProjectLock ->
  Path' Abs (Dir WaspProjectDir) ->
  WaspProcessId ->
  (DevStatusHandle -> m a) ->
  m a
withDevStatusReportingInDir projectLock waspProjectDir pid action =
  withStatusFile $
    ProjectLock.Handle.withDevLock projectLock $ do
      devStatusMVar <- liftIO $ newMVar initialDevStatus
      action $ DevStatusHandle waspProjectDir devStatusMVar
  where
    initialDevStatus = makeInitialDevStatus pid
    withStatusFile =
      bracket_
        (liftIO $ writeDevStatusFile waspProjectDir initialDevStatus)
        (liftIO $ removeDevStatusFile waspProjectDir)

recordDevUrls :: DevStatusHandle -> DevUrls -> IO ()
recordDevUrls devStatusHandle = updateDevStatus devStatusHandle . setDevUrls

recordGeneratedAppStatus :: DevStatusHandle -> GeneratedAppStatus -> IO ()
recordGeneratedAppStatus devStatusHandle = updateDevStatus devStatusHandle . setGeneratedAppStatus

recordCompileSucceeded :: DevStatusHandle -> CompileStartTime -> DbMigrationStatus -> IO ()
recordCompileSucceeded devStatusHandle compileStartTime =
  updateDevStatus devStatusHandle . setCompileSucceeded compileStartTime

recordServerStatus :: DevStatusHandle -> ServerStatus -> IO ()
recordServerStatus devStatusHandle = updateDevStatus devStatusHandle . setServerStatus

recordDbMigrationStatus :: DevStatusHandle -> DbMigrationStatus -> IO ()
recordDbMigrationStatus devStatusHandle = updateDevStatus devStatusHandle . setDbMigrationStatus

updateDevStatus :: DevStatusHandle -> (DevStatus -> DevStatus) -> IO ()
updateDevStatus devStatusHandle updateStatus =
  -- Holding the 'MVar' while writing the file keeps concurrent updates from
  -- overwriting each other's changes, in the value and in the file.
  modifyMVar_ devStatusHandle.devStatusMVar $ \devStatus -> do
    let updatedDevStatus = updateStatus devStatus
    when (updatedDevStatus /= devStatus) $
      writeDevStatusFile devStatusHandle.waspProjectDir updatedDevStatus
    return updatedDevStatus

readDevStatusInDir :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatusInDir waspProjectDir = do
  isWaspDevRunning <- ProjectLock.Handle.isDevLockHeld waspProjectDir
  if isWaspDevRunning
    then readDevStatusFile waspProjectDir
    else return Nothing

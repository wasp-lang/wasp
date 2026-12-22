{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatus.Internal
  ( DevStatus (..),
    GeneratedAppStatus (..),
    CompileVersion (..),
    DevUrls (..),
    DevStatusFile,
    DevStatusReporter (..),
    withDevStatusReportingInDir,
    readDevStatusInDir,
    makeInitialDevStatus,
    initialGeneratedAppStatus,
    makeDevUrls,
    isServerUpToDate,
    setDevUrls,
    setGeneratedAppStatus,
    setInitialCompileSucceeded,
    setRecompileSucceeded,
    setCompileFailed,
    setServerStatus,
    setDbMigrationStatus,
    -- Exported for tests
    devStatusFileInWaspProjectDir,
    writeDevStatusFile,
    readDevStatusFile,
    removeDevStatusFile,
  )
where

import Control.Concurrent.MVar (modifyMVar, modifyMVar_, newMVar)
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
import Wasp.Cli.Util.Claimable (Claimable (..), claim, latest)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationStatus)
import Wasp.Generator.ServerGenerator.ServerStatus (CompileStartTime, ServerStatus (..), initialServerStatus)
import Wasp.Project.Common (CompileError, CompileWarning, WaspProjectDir, dotWaspDirInWaspProjectDir)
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
  | UpToDate CompileVersion [CompileWarning]
  | CompilationFailed [CompileWarning] [CompileError]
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

data DevStatusReporter = DevStatusReporter
  { recordDevUrls :: DevUrls -> IO (),
    recordDbMigrationStatus :: DbMigrationStatus -> IO (),
    recordCompileStarted :: IO (),
    recordInitialCompileSucceeded :: [CompileWarning] -> IO (),
    recordRecompileSucceeded :: CompileStartTime -> [CompileWarning] -> DbMigrationStatus -> IO (),
    recordCompileFailed :: [CompileWarning] -> [CompileError] -> IO (),
    recordServerStatus :: ServerStatus -> IO (),
    claimDevStatus :: IO (Maybe DevStatus)
  }

-- | Writes the initial dev status file, marks the held 'ProjectLock' as a live
-- `wasp dev` session for the duration of the action, and clears the dev lock
-- before removing the status file on exit.
withDevStatusReportingInDir ::
  (MonadIO m, MonadMask m) =>
  ProjectLock ->
  Path' Abs (Dir WaspProjectDir) ->
  WaspProcessId ->
  (DevStatusReporter -> m a) ->
  m a
withDevStatusReportingInDir projectLock waspProjectDir pid action =
  withStatusFile $
    ProjectLock.Handle.withDevLock projectLock $ do
      devStatusMVar <- liftIO $ newMVar $ Claimed initialDevStatus
      let updateState update =
            -- Holding the 'MVar' while writing the file keeps concurrent updates from
            -- overwriting each other's changes, in the value and in the file.
            modifyMVar_ devStatusMVar $ \state -> do
              let updatedState = update state
              when (latest updatedState /= latest state)
                $ writeDevStatusFile waspProjectDir
                $ latest updatedState
              return updatedState
          updateDevStatus updateStatus = updateState (fmap updateStatus)
          recordCompileResult updateStatus = updateState (Unclaimed . updateStatus . latest)
          claimStatus =
            modifyMVar devStatusMVar $ \state ->
              let (claimed, updatedState) = claim state
               in return (updatedState, claimed)
      action
        DevStatusReporter
          { recordDevUrls = updateDevStatus . setDevUrls,
            recordDbMigrationStatus = updateDevStatus . setDbMigrationStatus,
            recordCompileStarted = updateDevStatus $ setGeneratedAppStatus Compiling,
            recordInitialCompileSucceeded = recordCompileResult . setInitialCompileSucceeded,
            recordRecompileSucceeded = \compileStartTime warnings dbMigrationStatus ->
              recordCompileResult $ setRecompileSucceeded compileStartTime warnings dbMigrationStatus,
            recordCompileFailed = \warnings errors ->
              recordCompileResult $ setCompileFailed warnings errors,
            recordServerStatus = updateDevStatus . setServerStatus,
            claimDevStatus = claimStatus
          }
  where
    initialDevStatus = makeInitialDevStatus pid
    withStatusFile =
      bracket_
        (liftIO $ writeDevStatusFile waspProjectDir initialDevStatus)
        (liftIO $ removeDevStatusFile waspProjectDir)

readDevStatusInDir :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatusInDir waspProjectDir = do
  isWaspDevRunning <- ProjectLock.Handle.isDevLockHeld waspProjectDir
  if isWaspDevRunning
    then readDevStatusFile waspProjectDir
    else return Nothing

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
  (UpToDate InitialCompile _, ServerRunning _) -> True
  (UpToDate (RecompiledAt compileStartTime) _, ServerRunning serverCompileStartTime) ->
    serverCompileStartTime >= compileStartTime
  _ -> False

setDevUrls :: DevUrls -> DevStatus -> DevStatus
setDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

setGeneratedAppStatus :: GeneratedAppStatus -> DevStatus -> DevStatus
setGeneratedAppStatus generatedAppStatus devStatus = devStatus {generatedApp = generatedAppStatus}

setInitialCompileSucceeded :: [CompileWarning] -> DevStatus -> DevStatus
setInitialCompileSucceeded warnings devStatus =
  devStatus {generatedApp = UpToDate InitialCompile warnings}

setRecompileSucceeded :: CompileStartTime -> [CompileWarning] -> DbMigrationStatus -> DevStatus -> DevStatus
setRecompileSucceeded compileStartTime warnings dbMigrationStatus devStatus =
  devStatus
    { generatedApp = UpToDate (RecompiledAt compileStartTime) warnings,
      database = Just dbMigrationStatus
    }

setCompileFailed :: [CompileWarning] -> [CompileError] -> DevStatus -> DevStatus
setCompileFailed warnings errors devStatus =
  devStatus {generatedApp = CompilationFailed warnings errors}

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

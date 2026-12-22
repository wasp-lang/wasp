{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Internal
  ( -- * Data types
    DevStatus (..),
    GeneratedAppStatus (..),
    DevUrls (..),
    DevStatusFile,
    DevStatusReporter (..),

    -- * Pure constructors & transitions
    makeInitialDevStatus,
    initialGeneratedAppStatus,
    makeDevUrls,
    setDevUrls,
    setGeneratedAppStatus,

    -- * Reporting lifecycle & reading
    withDevStatusReportingInDir,
    readDevStatusInDir,

    -- * Status file I/O (exported for tests)
    devStatusFileInWaspProjectDir,
    writeDevStatusFile,
    readDevStatusFile,
    removeDevStatusFile,
  )
where

import Control.Concurrent.MVar (modifyMVar_, newMVar)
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
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Util.IO qualified as IOUtil

-- | State of a running `wasp dev` session, for other Wasp commands to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    urls :: Maybe DevUrls,
    generatedApp :: GeneratedAppStatus
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data GeneratedAppStatus
  = Compiling
  | UpToDate
  | CompilationFailed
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
      generatedApp = initialGeneratedAppStatus
    }

initialGeneratedAppStatus :: GeneratedAppStatus
initialGeneratedAppStatus = Compiling

makeDevUrls :: ProjectRunConfig -> DevUrls
makeDevUrls projectRunConfig =
  DevUrls
    { client = projectRunConfig.clientUrl,
      server = projectRunConfig.serverUrl
    }

setDevUrls :: DevUrls -> DevStatus -> DevStatus
setDevUrls devUrls devStatus = devStatus {urls = Just devUrls}

setGeneratedAppStatus :: GeneratedAppStatus -> DevStatus -> DevStatus
setGeneratedAppStatus generatedAppStatus devStatus = devStatus {generatedApp = generatedAppStatus}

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

data DevStatusReporter = DevStatusReporter
  { recordDevUrls :: DevUrls -> IO (),
    recordGeneratedAppStatus :: GeneratedAppStatus -> IO ()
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
  (DevStatusReporter -> m a) ->
  m a
withDevStatusReportingInDir projectLock waspProjectDir pid action =
  withStatusFile $
    ProjectLock.Handle.withDevLock projectLock $ do
      devStatusMVar <- liftIO $ newMVar initialDevStatus
      let updateDevStatus updateStatus =
            -- Holding the 'MVar' while writing the file keeps concurrent updates from
            -- overwriting each other's changes, in the value and in the file.
            modifyMVar_ devStatusMVar $ \devStatus -> do
              let updatedDevStatus = updateStatus devStatus
              when (updatedDevStatus /= devStatus) $
                writeDevStatusFile waspProjectDir updatedDevStatus
              return updatedDevStatus
      action
        DevStatusReporter
          { recordDevUrls = updateDevStatus . setDevUrls,
            recordGeneratedAppStatus = updateDevStatus . setGeneratedAppStatus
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

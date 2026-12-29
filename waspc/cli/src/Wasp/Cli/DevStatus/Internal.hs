{-# LANGUAGE DeriveAnyClass #-}

module Wasp.Cli.DevStatus.Internal
  ( DevStatus (..),
    GeneratedAppStatus (..),
    DevUrls (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    withDevStatusReporting,
    readDevStatus,
    makeInitialDevStatus,
    makeDevUrls,
    -- Exported for tests
    applyEvent,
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
import System.Process (getCurrentPid)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
import Wasp.Cli.ProjectLock.Handle qualified as ProjectLock.Handle
import Wasp.Cli.Util.Claimable (Claimable (..), claim, latest)
import Wasp.Project.Common (CompileError, CompileWarning, WaspProjectDir, dotWaspDirInWaspProjectDir)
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
  | UpToDate [CompileWarning]
  | CompilationFailed [CompileWarning] [CompileError]
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data DevUrls = DevUrls
  { client :: URI,
    server :: URI
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

data DevStatusEvent
  = DevUrlsUpdated DevUrls
  | CompileStarted
  | CompileSucceeded [CompileWarning]
  | CompileFailed [CompileWarning] [CompileError]
  deriving (Show, Eq)

data DevStatusReporter = DevStatusReporter
  { recordEvent :: DevStatusEvent -> IO (),
    claimDevStatus :: IO (Maybe DevStatus)
  }

-- | Writes the initial dev status file, marks the held 'ProjectLock' as a live
-- `wasp dev` session for the duration of the action, and clears the dev lock
-- before removing the status file on exit.
withDevStatusReporting ::
  (MonadIO m, MonadMask m) =>
  ProjectLock ->
  Path' Abs (Dir WaspProjectDir) ->
  (DevStatusReporter -> m a) ->
  m a
withDevStatusReporting projectLock waspProjectDir action = do
  processId <- liftIO getCurrentPid
  let initialDevStatus = makeInitialDevStatus $ fromIntegral processId
      withStatusFile =
        bracket_
          (liftIO $ writeDevStatusFile waspProjectDir initialDevStatus)
          (liftIO $ removeDevStatusFile waspProjectDir)
  withStatusFile $
    ProjectLock.Handle.withDevLock projectLock $ do
      devStatusMVar <- liftIO $ newMVar $ Claimed initialDevStatus
      action
        DevStatusReporter
          { recordEvent = \event ->
              -- Holding the 'MVar' while writing the file keeps concurrent updates from
              -- overwriting each other's changes, in the value and in the file.
              modifyMVar_ devStatusMVar $ \claimableDevStatus -> do
                let updatedClaimableDevStatus = applyEvent event claimableDevStatus
                    updatedDevStatus = latest updatedClaimableDevStatus
                when (updatedDevStatus /= latest claimableDevStatus) $
                  writeDevStatusFile waspProjectDir updatedDevStatus
                return updatedClaimableDevStatus,
            claimDevStatus = modifyMVar devStatusMVar (return . claim)
          }

readDevStatus :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatus waspProjectDir = do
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
      generatedApp = Compiling
    }

makeDevUrls :: ProjectRunConfig -> DevUrls
makeDevUrls projectRunConfig =
  DevUrls
    { client = projectRunConfig.clientUrl,
      server = projectRunConfig.serverUrl
    }

applyEvent :: DevStatusEvent -> Claimable DevStatus -> Claimable DevStatus
applyEvent = \case
  DevUrlsUpdated devUrls ->
    keepClaimState $ \devStatus -> devStatus {urls = Just devUrls}
  CompileStarted ->
    keepClaimState $ \devStatus -> devStatus {generatedApp = Compiling}
  CompileSucceeded warnings ->
    markUnclaimed $ \devStatus -> devStatus {generatedApp = UpToDate warnings}
  CompileFailed warnings errors ->
    markUnclaimed $ \devStatus -> devStatus {generatedApp = CompilationFailed warnings errors}
  where
    keepClaimState = fmap
    markUnclaimed f = Unclaimed . f . latest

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

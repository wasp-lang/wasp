{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatus
  ( DevStatus (..),
    CompilationStatus (..),
    ClientStatus (..),
    ServerStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    DevStatusReadError (..),
    withDevStatusReporting,
    readDevStatus,
  )
where

import Control.Concurrent.MVar (modifyMVar, modifyMVar_, newMVar)
import Control.Exception (IOException, try)
import Control.Monad (when)
import Control.Monad.Catch (MonadMask, bracket_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.List (intercalate)
import Data.Maybe (catMaybes)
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
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.Common (CompileError, CompileWarning, WaspProjectDir, dotWaspDirInWaspProjectDir)
import Wasp.Util.IO qualified as IOUtil
import Wasp.Util.Network.URI (showUri)

-- | State of a running `wasp dev` session, for other Wasp commands to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    compilation :: CompilationStatus,
    client :: ClientStatus,
    server :: ServerStatus
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data CompilationStatus
  = Compiling
  | CompilationUpToDate [CompileWarning]
  | CompilationFailed [CompileWarning] [CompileError]
  deriving (Show, Eq)

instance ToJSON CompilationStatus where
  toJSON = \case
    Compiling ->
      object ["status" .= ("Compiling" :: String)]
    CompilationUpToDate warnings ->
      object
        [ "status" .= ("UpToDate" :: String),
          "warnings" .= warnings
        ]
    CompilationFailed warnings errors ->
      object
        [ "status" .= ("Failed" :: String),
          "warnings" .= warnings,
          "errors" .= errors
        ]

instance FromJSON CompilationStatus where
  parseJSON = withObject "CompilationStatus" $ \o -> do
    status :: String <- o .: "status"
    case status of
      "Compiling" -> return Compiling
      "UpToDate" -> CompilationUpToDate <$> o .: "warnings"
      "Failed" -> CompilationFailed <$> o .: "warnings" <*> o .: "errors"
      other -> fail $ "Unknown compilation status: " ++ other

newtype ClientStatus = ClientStatus
  { url :: Maybe URI
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

newtype ServerStatus = ServerStatus
  { url :: Maybe URI
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

instance Inspectable DevStatus where
  inspect devStatus =
    [ compilationRow devStatus.compilation,
      componentRow "Client" "-" (showUri <$> devStatus.client.url),
      componentRow "Server" "-" (showUri <$> devStatus.server.url)
    ]
      ++ diagnosticTables devStatus.compilation
    where
      compilationRow :: CompilationStatus -> InspectionEntry
      compilationRow = \case
        Compiling -> componentRow "Compilation" "Compiling" Nothing
        CompilationUpToDate warnings -> componentRow "Compilation" "Up to date" $ formatDiagnosticSummary warnings []
        CompilationFailed warnings errors -> componentRow "Compilation" "Failed" $ formatDiagnosticSummary warnings errors

      formatDiagnosticSummary :: [a] -> [b] -> Maybe String
      formatDiagnosticSummary warnings errors =
        case catMaybes [formatCount (length errors) "error", formatCount (length warnings) "warning"] of
          [] -> Nothing
          parts -> Just $ intercalate ", " parts
        where
          formatCount 0 _ = Nothing
          formatCount 1 noun = Just $ "1 " ++ noun
          formatCount n noun = Just $ show n ++ " " ++ noun ++ "s"

      diagnosticTables :: CompilationStatus -> [InspectionEntry]
      diagnosticTables Compiling = []
      diagnosticTables (CompilationUpToDate warnings) =
        diagnosticEntries "Compilation warnings" warnings
      diagnosticTables (CompilationFailed warnings errors) =
        diagnosticEntries "Compilation errors" errors
          ++ diagnosticEntries "Compilation warnings" warnings

      diagnosticEntries :: String -> [String] -> [InspectionEntry]
      diagnosticEntries heading =
        zipWith (\idx msg -> InspectionEntry heading [("#", show idx), ("Message", msg)]) [1 :: Int ..]

      componentRow :: String -> String -> Maybe String -> InspectionEntry
      componentRow component status maybeDetails =
        InspectionEntry "Dev status" $
          [("Component", component), ("Status", status)]
            ++ maybe [] (\details -> [("Details", details)]) maybeDetails

data DevStatusEvent
  = UrlsUpdated {clientUrl :: URI, serverUrl :: URI}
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
          { recordEvent = recordEvent devStatusMVar,
            claimDevStatus = claimDevStatus devStatusMVar
          }
  where
    recordEvent devStatusMVar event =
      -- Holding the 'MVar' while writing the file keeps concurrent updates from
      -- overwriting each other's changes, in the value and in the file.
      modifyMVar_ devStatusMVar $ \claimableDevStatus -> do
        let updatedClaimableDevStatus = applyEvent event claimableDevStatus
            updatedDevStatus = latest updatedClaimableDevStatus
        when (updatedDevStatus /= latest claimableDevStatus) $
          writeDevStatusFile waspProjectDir updatedDevStatus
        return updatedClaimableDevStatus

    claimDevStatus devStatusMVar =
      modifyMVar devStatusMVar (return . claim)

data DevStatusReadError
  = DevSessionNotRunning
  | DevStatusUnavailable
  deriving (Show, Eq)

readDevStatus :: Path' Abs (Dir WaspProjectDir) -> IO (Either DevStatusReadError DevStatus)
readDevStatus waspProjectDir = do
  isWaspDevRunning <- ProjectLock.Handle.isDevLockHeld waspProjectDir
  if isWaspDevRunning
    then maybe (Left DevStatusUnavailable) Right <$> readDevStatusFile waspProjectDir
    else return $ Left DevSessionNotRunning

makeInitialDevStatus :: WaspProcessId -> DevStatus
makeInitialDevStatus pid =
  DevStatus
    { pid,
      compilation = Compiling,
      -- URLs are 'Nothing' until the initial compile finishes.
      client = ClientStatus Nothing,
      server = ServerStatus Nothing
    }

applyEvent :: DevStatusEvent -> Claimable DevStatus -> Claimable DevStatus
applyEvent = \case
  UrlsUpdated {clientUrl, serverUrl} ->
    keepClaimState $ \devStatus ->
      devStatus
        { client = ClientStatus $ Just clientUrl,
          server = ServerStatus $ Just serverUrl
        }
  CompileStarted ->
    keepClaimState $ \devStatus -> devStatus {compilation = Compiling}
  CompileSucceeded warnings ->
    markUnclaimed $ \devStatus -> devStatus {compilation = CompilationUpToDate warnings}
  CompileFailed warnings errors ->
    markUnclaimed $ \devStatus -> devStatus {compilation = CompilationFailed warnings errors}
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

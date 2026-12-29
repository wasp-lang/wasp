{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.Cli.DevStatus.Internal
  ( DevStatus (..),
    CompilationStatus (..),
    ClientStatus (..),
    ServerDevStatus (..),
    ServerState (..),
    DatabaseStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    withDevStatusReporting,
    readDevStatus,
    makeInitialDevStatus,
    -- Exported for tests
    DevSessionState (..),
    makeInitialDevSessionState,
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
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Pair, Parser)
import Data.List (intercalate)
import Data.Maybe (catMaybes)
import GHC.Generics (Generic)
import Network.URI (URI)
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import StrongPath qualified as SP
import System.Directory qualified as Directory
import System.Exit (ExitCode (..))
import System.Process (getCurrentPid)
import Wasp.Cli.ProjectLock.Data (WaspProcessId)
import Wasp.Cli.ProjectLock.Handle (ProjectLock)
import Wasp.Cli.ProjectLock.Handle qualified as ProjectLock.Handle
import Wasp.Cli.Util.Claimable (Claimable (..), claim, latest)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (CompileStartTime, ServerDownReason (..), ServerStatus (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.Common (CompileError, CompileWarning, WaspProjectDir, dotWaspDirInWaspProjectDir)
import Wasp.Util.IO qualified as IOUtil
import Wasp.Util.Network.URI (showUri)

-- | State of a running `wasp dev` session, for other Wasp commands to read.
data DevStatus = DevStatus
  { pid :: WaspProcessId,
    compilation :: CompilationStatus,
    client :: ClientStatus,
    server :: ServerDevStatus,
    database :: DatabaseStatus
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data CompilationStatus
  = Compiling
  | UpToDate [CompileWarning]
  | CompilationFailed [CompileWarning] [CompileError]
  deriving (Show, Eq)

instance ToJSON CompilationStatus where
  toJSON = \case
    Compiling ->
      object ["status" .= ("Compiling" :: String)]
    UpToDate warnings ->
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
      "UpToDate" -> UpToDate <$> o .: "warnings"
      "Failed" -> CompilationFailed <$> o .: "warnings" <*> o .: "errors"
      other -> fail $ "Unknown compilation status: " ++ other

newtype ClientStatus = ClientStatus
  { url :: Maybe URI
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data ServerDevStatus = ServerDevStatus
  { url :: Maybe URI,
    state :: ServerState,
    upToDate :: Bool
  }
  deriving (Show, Eq)

data ServerState
  = Running
  | Updating
  | Down ServerDownReason
  deriving (Show, Eq)

instance ToJSON ServerDevStatus where
  toJSON serverStatus =
    object $
      ("url" .= serverStatus.url)
        : statePairs serverStatus.state
        ++ ["upToDate" .= serverStatus.upToDate]
    where
      statePairs :: ServerState -> [Pair]
      statePairs = \case
        Running -> ["status" .= ("Running" :: String)]
        Updating -> ["status" .= ("Updating" :: String)]
        Down downReason -> ("status" .= ("Down" :: String)) : downReasonPairs downReason

      downReasonPairs :: ServerDownReason -> [Pair]
      downReasonPairs = \case
        ServerCompilationFailed -> ["reason" .= ("CompilationFailed" :: String)]
        ServerBundlingFailed -> ["reason" .= ("BundlingFailed" :: String)]
        ServerProcessExited ExitSuccess -> ["reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int)]
        ServerProcessExited (ExitFailure code) -> ["reason" .= ("ProcessExited" :: String), "exitCode" .= code]

instance FromJSON ServerDevStatus where
  parseJSON = withObject "ServerDevStatus" $ \o -> do
    url <- o .: "url"
    status :: String <- o .: "status"
    state <- case status of
      "Running" -> return Running
      "Updating" -> return Updating
      "Down" -> Down <$> parseDownReason o
      other -> fail $ "Unknown server status: " ++ other
    upToDate <- o .: "upToDate"
    return ServerDevStatus {url, state, upToDate}
    where
      parseDownReason :: Aeson.Object -> Parser ServerDownReason
      parseDownReason o = do
        reason :: String <- o .: "reason"
        case reason of
          "CompilationFailed" -> return ServerCompilationFailed
          "BundlingFailed" -> return ServerBundlingFailed
          "ProcessExited" -> do
            code :: Int <- o .: "exitCode"
            return $ ServerProcessExited $ if code == 0 then ExitSuccess else ExitFailure code
          other -> fail $ "Unknown server down reason: " ++ other

data DatabaseStatus
  = DatabasePending
  | DatabaseChecked DbMigrationStatus
  deriving (Show, Eq)

instance ToJSON DatabaseStatus where
  toJSON = \case
    DatabasePending -> object ["status" .= ("Pending" :: String)]
    DatabaseChecked DbUpToDate -> object ["status" .= ("UpToDate" :: String)]
    DatabaseChecked (DbNeedsMigration reason) ->
      object ["status" .= ("NeedsMigration" :: String), "reason" .= reason]
    DatabaseChecked DbMigrationCheckFailed -> object ["status" .= ("CheckFailed" :: String)]

instance FromJSON DatabaseStatus where
  parseJSON = withObject "DatabaseStatus" $ \o -> do
    status :: String <- o .: "status"
    case status of
      "Pending" -> return DatabasePending
      "UpToDate" -> return $ DatabaseChecked DbUpToDate
      "NeedsMigration" -> DatabaseChecked . DbNeedsMigration <$> o .: "reason"
      "CheckFailed" -> return $ DatabaseChecked DbMigrationCheckFailed
      other -> fail $ "Unknown database status: " ++ other

instance Inspectable DevStatus where
  inspect devStatus =
    [ compilationRow devStatus.compilation,
      componentRow "Client" "-" (showUri <$> devStatus.client.url),
      serverRow devStatus.server,
      databaseRow devStatus.database
    ]
      ++ diagnosticTables devStatus.compilation
    where
      compilationRow :: CompilationStatus -> InspectionEntry
      compilationRow = \case
        Compiling -> componentRow "Compilation" "Compiling" Nothing
        UpToDate warnings -> componentRow "Compilation" "Up to date" $ formatDiagnosticSummary warnings []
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

      serverRow :: ServerDevStatus -> InspectionEntry
      serverRow serverStatus = case serverStatus.state of
        Running ->
          componentRow "Server" "Running" $ runningServerDetails serverStatus
        Updating ->
          componentRow "Server" "Updating" Nothing
        Down downReason ->
          componentRow "Server" "Down" $ Just $ showServerDownReason downReason

      runningServerDetails :: ServerDevStatus -> Maybe String
      runningServerDetails serverStatus = case (showUri <$> serverStatus.url, serverStatus.upToDate) of
        (Just url, True) -> Just url
        (Just url, False) -> Just $ url ++ " (out of date)"
        (Nothing, True) -> Nothing
        (Nothing, False) -> Just "out of date"

      showServerDownReason ServerCompilationFailed = "Compilation failed"
      showServerDownReason ServerBundlingFailed = "Bundling failed"
      showServerDownReason (ServerProcessExited ExitSuccess) = "Process exited"
      showServerDownReason (ServerProcessExited (ExitFailure code)) = "Process exited with code " ++ show code

      databaseRow :: DatabaseStatus -> InspectionEntry
      databaseRow DatabasePending = componentRow "Database" "Pending" Nothing
      databaseRow (DatabaseChecked DbUpToDate) = componentRow "Database" "Up to date" Nothing
      databaseRow (DatabaseChecked (DbNeedsMigration reason)) =
        componentRow "Database" "Needs migration" $ Just $ showDbMigrationReason reason
      databaseRow (DatabaseChecked DbMigrationCheckFailed) =
        componentRow "Database" "Check failed" $ Just "Unable to verify database (run `wasp db migrate-dev`)"

      showDbMigrationReason reason = reasonText reason ++ " (run `wasp db migrate-dev`)"
        where
          reasonText SchemaChanged = "Schema changed"
          reasonText UnappliedMigrations = "Unapplied migrations"
          reasonText SchemaDiffersFromDb = "Schema does not match database"
          reasonText DbDoesNotExist = "Database has not been created yet"

      diagnosticTables :: CompilationStatus -> [InspectionEntry]
      diagnosticTables Compiling = []
      diagnosticTables (UpToDate warnings) =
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
  = DevUrlsUpdated {clientUrl :: URI, serverUrl :: URI}
  | DbMigrationChecked DbMigrationStatus
  | CompileStarted
  | InitialCompileSucceeded [CompileWarning]
  | RecompileSucceeded CompileStartTime [CompileWarning] DbMigrationStatus
  | CompileFailed [CompileWarning] [CompileError]
  | ServerStatusChanged ServerStatus
  deriving (Show, Eq)

data DevStatusReporter = DevStatusReporter
  { recordEvent :: DevStatusEvent -> IO (),
    claimDevStatus :: IO (Maybe DevStatus)
  }

data CompileVersion
  = InitialCompile
  | RecompiledAt CompileStartTime
  deriving (Show, Eq)

-- | Internal reporter state combining the persisted 'DevStatus' with
-- non-persisted compile timestamps used to derive 'ServerDevStatus.upToDate'.
data DevSessionState = DevSessionState
  { devStatus :: DevStatus,
    latestCompileVersion :: Maybe CompileVersion,
    serverCompileStartTime :: Maybe CompileStartTime
  }
  deriving (Show, Eq)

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
  let initialState = makeInitialDevSessionState $ fromIntegral processId
      withStatusFile =
        bracket_
          (liftIO $ writeDevStatusFile waspProjectDir initialState.devStatus)
          (liftIO $ removeDevStatusFile waspProjectDir)
  withStatusFile $
    ProjectLock.Handle.withDevLock projectLock $ do
      sessionMVar <- liftIO $ newMVar $ Claimed initialState
      action
        DevStatusReporter
          { recordEvent = \event ->
              -- Holding the 'MVar' while writing the file keeps concurrent updates from
              -- overwriting each other's changes, in the value and in the file.
              modifyMVar_ sessionMVar $ \claimableState -> do
                let updatedClaimableState = applyEvent event claimableState
                    updatedDevStatus = (latest updatedClaimableState).devStatus
                when (updatedDevStatus /= (latest claimableState).devStatus) $
                  writeDevStatusFile waspProjectDir updatedDevStatus
                return updatedClaimableState,
            claimDevStatus = modifyMVar sessionMVar $ \claimableState -> do
              let (nextState, claimed) = claim claimableState
              return (nextState, (.devStatus) <$> claimed)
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
      compilation = Compiling,
      -- 'Nothing' until the initial compile finishes.
      client = ClientStatus Nothing,
      server = ServerDevStatus {url = Nothing, state = Updating, upToDate = False},
      -- 'DatabasePending' until the initial database migration check finishes.
      database = DatabasePending
    }

makeInitialDevSessionState :: WaspProcessId -> DevSessionState
makeInitialDevSessionState pid =
  DevSessionState
    { devStatus = makeInitialDevStatus pid,
      latestCompileVersion = Nothing,
      serverCompileStartTime = Nothing
    }

applyEvent :: DevStatusEvent -> Claimable DevSessionState -> Claimable DevSessionState
applyEvent event = fmap refreshServerUpToDate . apply event
  where
    apply = \case
      DevUrlsUpdated {clientUrl, serverUrl} ->
        keepClaimState $ \sessionState ->
          updateDevStatus
            sessionState
            ( \devStatus ->
                devStatus
                  { client = ClientStatus $ Just clientUrl,
                    server =
                      ServerDevStatus
                        { url = Just serverUrl,
                          state = devStatus.server.state,
                          upToDate = devStatus.server.upToDate
                        }
                  }
            )
      DbMigrationChecked dbStatus ->
        keepClaimState $ \sessionState ->
          updateDevStatus sessionState (\devStatus -> devStatus {database = DatabaseChecked dbStatus})
      CompileStarted ->
        keepClaimState $ \sessionState ->
          sessionState
            { devStatus = sessionState.devStatus {compilation = Compiling},
              latestCompileVersion = Nothing
            }
      InitialCompileSucceeded warnings ->
        markUnclaimed $ \sessionState ->
          sessionState
            { devStatus = sessionState.devStatus {compilation = UpToDate warnings},
              latestCompileVersion = Just InitialCompile
            }
      RecompileSucceeded compileStartTime warnings dbStatus ->
        markUnclaimed $ \sessionState ->
          sessionState
            { devStatus =
                sessionState.devStatus
                  { compilation = UpToDate warnings,
                    database = DatabaseChecked dbStatus
                  },
              latestCompileVersion = Just $ RecompiledAt compileStartTime
            }
      CompileFailed warnings errors ->
        markUnclaimed $ \sessionState ->
          sessionState
            { devStatus = sessionState.devStatus {compilation = CompilationFailed warnings errors},
              latestCompileVersion = Nothing
            }
      ServerStatusChanged serverStatus ->
        keepClaimState $ \sessionState ->
          let (newServerState, newServerCompileStartTime) = case serverStatus of
                ServerRunning compileStartTime -> (Running, Just compileStartTime)
                ServerUpdating -> (Updating, Nothing)
                ServerDown downReason -> (Down downReason, Nothing)
           in sessionState
                { devStatus = sessionState.devStatus {server = sessionState.devStatus.server {state = newServerState}},
                  serverCompileStartTime = newServerCompileStartTime
                }

    keepClaimState = fmap
    markUnclaimed f = Unclaimed . f . latest
    updateDevStatus sessionState f = sessionState {devStatus = f sessionState.devStatus}

refreshServerUpToDate :: DevSessionState -> DevSessionState
refreshServerUpToDate sessionState =
  sessionState
    { devStatus =
        sessionState.devStatus
          { server =
              sessionState.devStatus.server
                { upToDate = computeServerUpToDate sessionState.latestCompileVersion sessionState.serverCompileStartTime
                }
          }
    }

computeServerUpToDate :: Maybe CompileVersion -> Maybe CompileStartTime -> Bool
computeServerUpToDate (Just InitialCompile) (Just _) = True
computeServerUpToDate (Just (RecompiledAt compileStartTime)) (Just serverStartTime) =
  serverStartTime >= compileStartTime
computeServerUpToDate _ _ = False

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

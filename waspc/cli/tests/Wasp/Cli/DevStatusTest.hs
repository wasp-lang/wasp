module Wasp.Cli.DevStatusTest where

import Control.Exception (IOException, try)
import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Network.URI (parseURI)
import StrongPath (relfile, (</>))
import StrongPath qualified as SP
import System.Directory qualified as Directory
import System.Exit (ExitCode (..))
import System.Process (getCurrentPid)
import Test.Hspec
import Wasp.Cli.DevStatus
  ( ClientStatus (..),
    CompilationStatus (..),
    DatabaseStatus (..),
    DevStatus (..),
    DevStatusEvent (..),
    DevStatusReadError (..),
    DevStatusReporter (..),
    ServerState (..),
    ServerStatus (..),
    readDevStatus,
    withDevStatusReporting,
  )
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (ProjectLock, tryWithProjectLock)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..))
import Wasp.Generator.ServerGenerator.ServerStatus qualified as ServerGenerator
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)
import Wasp.Util.IO qualified as IOUtil

spec_DevStatus :: Spec
spec_DevStatus = do
  currentPid <- runIO $ fromIntegral <$> getCurrentPid
  let initialDevStatus = makeTestDevStatus currentPid

  describe "withDevStatusReporting" $ do
    it "writes initial status while running and removes it on normal exit" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        withDevStatusReporting projectLock waspProjectDir $ \_ ->
          readStatusFile waspProjectDir `shouldReturn` Just initialDevStatus
        readStatusFile waspProjectDir `shouldReturn` Nothing

    it "removes status when the action throws" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        withDevStatusReporting projectLock waspProjectDir (\_ -> error "boom") `shouldThrow` anyErrorCall
        readStatusFile waspProjectDir `shouldReturn` Nothing

    it "overwrites a stale dev status file from a previous crashed session" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        writeStatusFile waspProjectDir (makeTestDevStatus 999) {compilation = CompilationUpToDate []}
        withDevStatusReporting projectLock waspProjectDir $ \_ ->
          readStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

    it "derives server upToDate and updates database status across compile and server events" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReporting projectLock waspProjectDir $ \reporter -> do
          reporter.recordEvent $ UrlsUpdated clientUrl serverUrl
          reporter.recordEvent $ DbMigrationChecked DbUpToDate
          reporter.recordEvent $ InitialCompileSucceeded []
          reporter.recordEvent $ ServerStatusChanged $ ServerGenerator.ServerRunning t1
          let runningUpToDate =
                initialDevStatus
                  { compilation = CompilationUpToDate [],
                    client = ClientStatus $ Just clientUrl,
                    server = ServerStatus {url = Just serverUrl, state = Running, upToDate = True},
                    database = DatabaseChecked DbUpToDate
                  }
          readStatusFile waspProjectDir `shouldReturn` Just runningUpToDate

          let dbNeedsMigration = DbNeedsMigration SchemaChanged
          reporter.recordEvent $ RecompileSucceeded t2 [] dbNeedsMigration
          let afterRecompile =
                runningUpToDate
                  { server = runningUpToDate.server {upToDate = False},
                    database = DatabaseChecked dbNeedsMigration
                  }
          readStatusFile waspProjectDir `shouldReturn` Just afterRecompile

          reporter.recordEvent $ ServerStatusChanged $ ServerGenerator.ServerRunning t2
          readStatusFile waspProjectDir
            `shouldReturn` Just afterRecompile {server = runningUpToDate.server}

          reporter.recordEvent CompileStarted
          readStatusFile waspProjectDir
            `shouldReturn` Just afterRecompile {compilation = Compiling}

    it "claims each compile outcome once and preserves claim state across non-outcome events" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReporting projectLock waspProjectDir $ \reporter -> do
          reporter.claimDevStatus `shouldReturn` Nothing

          reporter.recordEvent CompileStarted
          reporter.claimDevStatus `shouldReturn` Nothing

          reporter.recordEvent $ DbMigrationChecked $ DbNeedsMigration SchemaChanged
          reporter.recordEvent $ InitialCompileSucceeded ["warn 1"]
          reporter.recordEvent $ ServerStatusChanged $ ServerGenerator.ServerRunning t1
          let expectedUpToDate =
                initialDevStatus
                  { compilation = CompilationUpToDate ["warn 1"],
                    server = ServerStatus {url = Nothing, state = Running, upToDate = True},
                    database = DatabaseChecked $ DbNeedsMigration SchemaChanged
                  }
          reporter.claimDevStatus `shouldReturn` Just expectedUpToDate
          reporter.claimDevStatus `shouldReturn` Nothing

          reporter.recordEvent $ CompileFailed ["warn 1"] ["err 1"]
          reporter.recordEvent CompileStarted
          reporter.claimDevStatus
            `shouldReturn` Just
              expectedUpToDate
                { compilation = Compiling,
                  server = expectedUpToDate.server {upToDate = False}
                }
          reporter.claimDevStatus `shouldReturn` Nothing

  describe "readDevStatus" $ do
    it "returns DevSessionNotRunning when no lock is held, even if a status file exists" $
      withTempDir $ \waspProjectDir -> do
        writeStatusFile waspProjectDir initialDevStatus
        readDevStatus waspProjectDir `shouldReturn` Left DevSessionNotRunning

  describe "Inspectable" $ do
    it "renders all four components in natural order" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                compilation = CompilationUpToDate [],
                client = ClientStatus $ Just clientUrl,
                server = ServerStatus {url = Just serverUrl, state = Running, upToDate = True},
                database = DatabaseChecked $ DbNeedsMigration SchemaChanged
              }
      inspect devStatus
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-"), ("Details", "http://localhost:3000")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Running"), ("Details", "http://localhost:3001")],
                     InspectionEntry "Dev status" [("Component", "Database"), ("Status", "Needs migration"), ("Details", "Schema changed (run `wasp db migrate-dev`)")]
                   ]

    it "renders Pending database and omits Details at startup" $ do
      let devStatus = makeTestDevStatus 42
      inspect devStatus
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Compiling")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Updating")],
                     InspectionEntry "Dev status" [("Component", "Database"), ("Status", "Pending")]
                   ]

    it "renders out-of-date and down server details" $ do
      let staleServer = (makeTestDevStatus 42) {server = ServerStatus {url = Just serverUrl, state = Running, upToDate = False}}
          downServer = (makeTestDevStatus 42) {server = ServerStatus {url = Nothing, state = Down (ServerProcessExited (ExitFailure 1)), upToDate = False}}
      inspect staleServer
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Running"), ("Details", "http://localhost:3001 (out of date)")]]
      inspect downServer
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Down"), ("Details", "Process exited with code 1")]]

    it "renders up-to-date and check-failed database states" $ do
      let upToDateDb = (makeTestDevStatus 42) {database = DatabaseChecked DbUpToDate}
          failedDbCheck = (makeTestDevStatus 42) {database = DatabaseChecked DbMigrationCheckFailed}
      inspect upToDateDb
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Database"), ("Status", "Up to date")]]
      inspect failedDbCheck
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Database"), ("Status", "Check failed"), ("Details", "Unable to verify database (run `wasp db migrate-dev`)")]]

    it "summarizes diagnostics in Dev status and emits separate error and warning tables" $ do
      let devStatus = (makeTestDevStatus 42) {compilation = CompilationFailed ["warn 1", "warn 2"] ["err 1"]}
          entries = inspect devStatus
      entries `shouldContain` [InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Failed"), ("Details", "1 error, 2 warnings")]]
      entries
        `shouldContain` [ InspectionEntry "Compilation errors" [("#", "1"), ("Message", "err 1")],
                          InspectionEntry "Compilation warnings" [("#", "1"), ("Message", "warn 1")],
                          InspectionEntry "Compilation warnings" [("#", "2"), ("Message", "warn 2")]
                        ]

    it "emits compilation warnings when up to date and omits empty sections" $ do
      let withWarnings = (makeTestDevStatus 42) {compilation = CompilationUpToDate ["warn 1"]}
          withoutWarnings = (makeTestDevStatus 42) {compilation = CompilationUpToDate []}
      inspect withWarnings
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date"), ("Details", "1 warning")]]
      inspect withWarnings
        `shouldContain` [InspectionEntry "Compilation warnings" [("#", "1"), ("Message", "warn 1")]]
      filter (\(InspectionEntry h _) -> h == "Compilation warnings") (inspect withoutWarnings)
        `shouldBe` []

  describe "JSON encoding" $ do
    it "encodes and roundtrips a running server and up-to-date database" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                compilation = CompilationUpToDate ["deprecated field"],
                client = ClientStatus $ Just clientUrl,
                server = ServerStatus {url = Just serverUrl, state = Running, upToDate = True},
                database = DatabaseChecked DbUpToDate
              }
      toJSON devStatus
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= (["deprecated field"] :: [String])],
            "client" .= object ["url" .= ("http://localhost:3000" :: String)],
            "server" .= object ["url" .= ("http://localhost:3001" :: String), "status" .= ("Running" :: String), "upToDate" .= True],
            "database" .= object ["status" .= ("UpToDate" :: String)]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

    it "encodes and roundtrips Pending database and null URLs at startup" $ do
      let devStatus = makeTestDevStatus 42
      toJSON devStatus
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("Compiling" :: String)],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null, "status" .= ("Updating" :: String), "upToDate" .= False],
            "database" .= object ["status" .= ("Pending" :: String)]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

    it "encodes and roundtrips CompilationFailed with warnings and errors" $ do
      let devStatus = (makeTestDevStatus 42) {compilation = CompilationFailed ["some warning"] ["Unknown entity 'Tak'"]}
      toJSON devStatus
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation"
              .= object
                [ "status" .= ("Failed" :: String),
                  "warnings" .= (["some warning"] :: [String]),
                  "errors" .= (["Unknown entity 'Tak'"] :: [String])
                ],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null, "status" .= ("Updating" :: String), "upToDate" .= False],
            "database" .= object ["status" .= ("Pending" :: String)]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

    it "encodes and roundtrips database NeedsMigration and CheckFailed" $ do
      let needsMigration = (makeTestDevStatus 42) {database = DatabaseChecked $ DbNeedsMigration SchemaChanged}
          checkFailed = (makeTestDevStatus 42) {database = DatabaseChecked DbMigrationCheckFailed}
      toJSON needsMigration.database
        `shouldBe` object ["status" .= ("NeedsMigration" :: String), "reason" .= ("SchemaChanged" :: String)]
      Aeson.decode (Aeson.encode needsMigration) `shouldBe` Just needsMigration
      toJSON checkFailed.database
        `shouldBe` object ["status" .= ("CheckFailed" :: String)]
      Aeson.decode (Aeson.encode checkFailed) `shouldBe` Just checkFailed

    describe "encodes and roundtrips a down server for each reason" $
      mapM_
        ( \(downReason, expectedServerJson) -> it (show downReason) $ do
            let devStatus =
                  (makeTestDevStatus 42)
                    { compilation = CompilationUpToDate [],
                      server = ServerStatus {url = Nothing, state = Down downReason, upToDate = False}
                    }
            toJSON devStatus.server `shouldBe` expectedServerJson
            Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus
        )
        [ (ServerCompilationFailed, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("CompilationFailed" :: String), "upToDate" .= False]),
          (ServerBundlingFailed, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("BundlingFailed" :: String), "upToDate" .= False]),
          (ServerProcessExited ExitSuccess, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int), "upToDate" .= False]),
          (ServerProcessExited (ExitFailure 1), object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (1 :: Int), "upToDate" .= False])
        ]
  where
    clientUrl = fromJust $ parseURI "http://localhost:3000"
    serverUrl = fromJust $ parseURI "http://localhost:3001"
    t1 = UTCTime (fromGregorian 2026 1 1) 10
    t2 = UTCTime (fromGregorian 2026 1 1) 20

    makeTestDevStatus pid =
      DevStatus
        { pid,
          compilation = Compiling,
          client = ClientStatus Nothing,
          server = ServerStatus {url = Nothing, state = Updating, upToDate = False},
          database = DatabasePending
        }

    devStatusFilePath waspProjectDir =
      waspProjectDir </> dotWaspDirInWaspProjectDir </> [relfile|dev-status.json|]

    -- Reads the status file directly because Haskell doesn't allow the same
    -- process to open `.projectlock` twice while holding it, so `readDevStatus`
    -- can only see a running session from another process.
    readStatusFile :: SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO (Maybe DevStatus)
    readStatusFile waspProjectDir =
      try (IOUtil.readFileBytes $ devStatusFilePath waspProjectDir) >>= \case
        Left (_ :: IOException) -> return Nothing
        Right contents -> return $ Aeson.decode contents

    writeStatusFile waspProjectDir devStatus = do
      let filePath = devStatusFilePath waspProjectDir
      Directory.createDirectoryIfMissing True $ SP.fromAbsDir $ SP.parent filePath
      Aeson.encodeFile (SP.fromAbsFile filePath) devStatus

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    tryWithProjectLock waspProjectDir $ \case
      Right projectLock -> action projectLock waspProjectDir
      Left _ -> error "Expected to acquire project lock in fresh temp dir"

module Wasp.Cli.DevStatusTest where

import Control.Exception (ErrorCall (..), try)
import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Network.URI (parseURI)
import StrongPath qualified as SP
import System.Exit (ExitCode (..))
import System.Process (getCurrentPid)
import Test.Hspec
import Wasp.Cli.DevStatus
  ( ClientStatus (..),
    CompilationStatus (..),
    DevStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    ServerDevStatus (..),
    ServerState (..),
    readDevStatus,
    withDevStatusReporting,
  )
import Wasp.Cli.DevStatus.Internal
  ( DevSessionState (..),
    applyEvent,
    makeInitialDevSessionState,
    makeInitialDevStatus,
    readDevStatusFile,
    removeDevStatusFile,
    writeDevStatusFile,
  )
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Handle (ProjectLock, tryWithProjectLock)
import Wasp.Cli.Util.Claimable (Claimable (..), latest)
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatus :: Spec
spec_DevStatus = do
  initialSession <- runIO $ makeInitialDevSessionState . fromIntegral <$> getCurrentPid
  let initialDevStatus = initialSession.devStatus

  describe "DevStatus JSON encoding" $ do
    it "encodes and roundtrips a running server and component URLs" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                compilation = UpToDate ["deprecated field"],
                client = ClientStatus $ Just clientUrl,
                server = ServerDevStatus {url = Just serverUrl, state = Running, upToDate = True}
              }
      toJSON devStatus
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= (["deprecated field"] :: [String])],
            "client" .= object ["url" .= ("http://localhost:3000" :: String)],
            "server" .= object ["url" .= ("http://localhost:3001" :: String), "status" .= ("Running" :: String), "upToDate" .= True]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

    it "encodes and roundtrips unresolved URLs as null at startup" $ do
      let devStatus = makeInitialDevStatus 42
      toJSON devStatus
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("Compiling" :: String)],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null, "status" .= ("Updating" :: String), "upToDate" .= False]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

    it "encodes and roundtrips compilation failure with warnings and errors" $ do
      let devStatus = (makeInitialDevStatus 42) {compilation = CompilationFailed ["some warning"] ["Unknown entity 'Tak'"]}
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
            "server" .= object ["url" .= Null, "status" .= ("Updating" :: String), "upToDate" .= False]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

    describe "encodes and roundtrips a down server for each reason" $
      mapM_
        ( \(downReason, expectedServerJson) -> it (show downReason) $ do
            let devStatus =
                  DevStatus
                    { pid = 42,
                      compilation = UpToDate [],
                      client = ClientStatus Nothing,
                      server = ServerDevStatus {url = Nothing, state = Down downReason, upToDate = False}
                    }
            toJSON devStatus
              `shouldBe` object
                [ "pid" .= (42 :: Int),
                  "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= ([] :: [String])],
                  "client" .= object ["url" .= Null],
                  "server" .= expectedServerJson
                ]
            Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus
        )
        [ (ServerCompilationFailed, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("CompilationFailed" :: String), "upToDate" .= False]),
          (ServerBundlingFailed, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("BundlingFailed" :: String), "upToDate" .= False]),
          (ServerProcessExited ExitSuccess, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int), "upToDate" .= False]),
          (ServerProcessExited (ExitFailure 1), object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (1 :: Int), "upToDate" .= False])
        ]

  describe "DevStatus Inspectable" $ do
    it "renders components in natural order" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                compilation = UpToDate [],
                client = ClientStatus $ Just clientUrl,
                server = ServerDevStatus {url = Just serverUrl, state = Running, upToDate = True}
              }
      inspect devStatus
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-"), ("Details", "http://localhost:3000")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Running"), ("Details", "http://localhost:3001")]
                   ]

    it "omits Details when no component has details" $ do
      let devStatus = makeInitialDevStatus 42
      inspect devStatus
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Compiling")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Updating")]
                   ]

    it "summarizes diagnostics in Dev status and emits separate error and warning tables" $ do
      let devStatus = (makeInitialDevStatus 42) {compilation = CompilationFailed ["warn 1", "warn 2"] ["err 1"]}
          entries = inspect devStatus
      entries `shouldContain` [InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Failed"), ("Details", "1 error, 2 warnings")]]
      entries
        `shouldContain` [ InspectionEntry "Compilation errors" [("#", "1"), ("Message", "err 1")],
                          InspectionEntry "Compilation warnings" [("#", "1"), ("Message", "warn 1")],
                          InspectionEntry "Compilation warnings" [("#", "2"), ("Message", "warn 2")]
                        ]

    it "emits compilation warnings for UpToDate and omits empty sections" $ do
      let withWarnings = (makeInitialDevStatus 42) {compilation = UpToDate ["warn 1"]}
          withoutWarnings = (makeInitialDevStatus 42) {compilation = UpToDate []}
      inspect withWarnings
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date"), ("Details", "1 warning")]]
      inspect withWarnings
        `shouldContain` [InspectionEntry "Compilation warnings" [("#", "1"), ("Message", "warn 1")]]
      filter (\(InspectionEntry h _) -> h == "Compilation warnings") (inspect withoutWarnings)
        `shouldBe` []

  describe "applyEvent" $ do
    it "derives server upToDate across compile and server events" $ do
      let afterInitial =
            applyEvent (ServerStatusChanged $ ServerRunning t1) $
              applyEvent (InitialCompileSucceeded []) (Claimed initialSession)
      (latest afterInitial).devStatus.server.upToDate `shouldBe` True

      let afterNewerRecompile = applyEvent (RecompileSucceeded t2 []) afterInitial
      (latest afterNewerRecompile).devStatus.server.upToDate `shouldBe` False

      let afterServerCatchesUp = applyEvent (ServerStatusChanged $ ServerRunning t2) afterNewerRecompile
      (latest afterServerCatchesUp).devStatus.server.upToDate `shouldBe` True

      let afterCompileStarts = applyEvent CompileStarted afterServerCatchesUp
      (latest afterCompileStarts).devStatus.server.upToDate `shouldBe` False

  describe "withDevStatusReporting" $ do
    it "writes the initial dev status file" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReporting projectLock waspProjectDir $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

    it "removes the file once the action finishes" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        withDevStatusReporting projectLock waspProjectDir $ \_ -> return ()
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "removes the file when the action throws" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        result <- try $ withDevStatusReporting projectLock waspProjectDir $ \_ -> error "boom"
        case result of
          Left (ErrorCall _) -> return ()
          Right () -> expectationFailure "Expected action to throw"
        readDevStatusFile waspProjectDir `shouldReturn` Nothing

    it "overwrites a stale dev status file from a previous crashed session" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir -> do
        let staleStatus = (makeInitialDevStatus 999) {compilation = UpToDate []}
        writeDevStatusFile waspProjectDir staleStatus
        withDevStatusReporting projectLock waspProjectDir $ \_ ->
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus

  describe "recordEvent" $ do
    it "rewrites the file with the updated dev status" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReporting projectLock waspProjectDir $ \devStatusReporter -> do
          devStatusReporter.recordEvent $ InitialCompileSucceeded []
          readDevStatusFile waspProjectDir `shouldReturn` Just initialDevStatus {compilation = UpToDate []}

    it "doesn't rewrite the file when the dev status doesn't change" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReporting projectLock waspProjectDir $ \devStatusReporter -> do
          removeDevStatusFile waspProjectDir
          devStatusReporter.recordEvent CompileStarted
          readDevStatusFile waspProjectDir `shouldReturn` Nothing

  describe "claimDevStatus" $ do
    it "returns Nothing initially, returns Just once after a compile outcome, then Nothing" $
      withLockedWaspProjectDir $ \projectLock waspProjectDir ->
        withDevStatusReporting projectLock waspProjectDir $ \devStatusReporter -> do
          devStatusReporter.claimDevStatus `shouldReturn` Nothing
          devStatusReporter.recordEvent $ InitialCompileSucceeded ["warn"]
          devStatusReporter.claimDevStatus `shouldReturn` Just initialDevStatus {compilation = UpToDate ["warn"]}
          devStatusReporter.claimDevStatus `shouldReturn` Nothing

  describe "readDevStatus" $ do
    it "returns Nothing when no lock is held, even if a stale status file exists" $
      withTempDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir initialDevStatus
        readDevStatus waspProjectDir `shouldReturn` Nothing
  where
    clientUrl = fromJust $ parseURI "http://localhost:3000"
    serverUrl = fromJust $ parseURI "http://localhost:3001"
    t1 = UTCTime (fromGregorian 2026 1 1) 10
    t2 = UTCTime (fromGregorian 2026 1 1) 20

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    tryWithProjectLock waspProjectDir $ \case
      Right projectLock -> action projectLock waspProjectDir
      Left _ -> error "Expected to acquire project lock in fresh temp dir"

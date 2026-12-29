module Wasp.Cli.DevStatusTest where

import Control.Exception (ErrorCall (..), bracket, try)
import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import StrongPath qualified as SP
import System.Process (getCurrentPid)
import Test.Hspec
import Wasp.Cli.DevStatus
  ( ClientStatus (..),
    CompilationStatus (..),
    DevStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    ServerDevStatus (..),
    readDevStatus,
    withDevStatusReporting,
  )
import Wasp.Cli.DevStatus.Internal
  ( applyEvent,
    makeInitialDevStatus,
    readDevStatusFile,
    removeDevStatusFile,
    writeDevStatusFile,
  )
import Wasp.Cli.FileSystem (withTempDir)
import Wasp.Cli.ProjectLock.Data qualified as ProjectLock.Data
import Wasp.Cli.ProjectLock.Handle (ProjectLock, acquireProjectLock, releaseProjectLock)
import Wasp.Cli.Util.Claimable (Claimable (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.Common (WaspProjectDir)

spec_DevStatus :: Spec
spec_DevStatus = do
  initialDevStatus <- runIO $ makeInitialDevStatus . fromIntegral <$> getCurrentPid

  describe "DevStatus JSON encoding" $ do
    it "encodes and roundtrips component statuses and URLs" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                compilation = UpToDate ["deprecated field"],
                client = ClientStatus $ Just clientUrl,
                server = ServerDevStatus $ Just serverUrl
              }
      toJSON devStatus
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= (["deprecated field"] :: [String])],
            "client" .= object ["url" .= ("http://localhost:3000" :: String)],
            "server" .= object ["url" .= ("http://localhost:3001" :: String)]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

    it "encodes and roundtrips unresolved URLs as null at startup" $ do
      let devStatus = makeInitialDevStatus 42
      toJSON devStatus
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("Compiling" :: String)],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

    it "encodes and roundtrips CompilationFailed with warnings and errors" $ do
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
            "server" .= object ["url" .= Null]
          ]
      Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus

  describe "DevStatus Inspectable" $ do
    it "renders a single Dev status table in component order" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                compilation = UpToDate [],
                client = ClientStatus $ Just clientUrl,
                server = ServerDevStatus $ Just serverUrl
              }
      inspect devStatus
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-"), ("Details", "http://localhost:3000")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "-"), ("Details", "http://localhost:3001")]
                   ]

    it "omits Details when no component has details" $ do
      let devStatus = makeInitialDevStatus 42
      inspect devStatus
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Compiling")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "-")]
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
    it "updates client and server URLs on DevUrlsUpdated without changing claim state" $
      applyEvent (DevUrlsUpdated clientUrl serverUrl) (Claimed initialDevStatus)
        `shouldBe` Claimed initialDevStatus {client = ClientStatus $ Just clientUrl, server = ServerDevStatus $ Just serverUrl}

    it "transitions compilation across compile events and marks results unclaimed" $ do
      let upToDateStatus = applyEvent (CompileSucceeded ["warn"]) (Claimed initialDevStatus)
      upToDateStatus `shouldBe` Unclaimed initialDevStatus {compilation = UpToDate ["warn"]}
      applyEvent CompileStarted upToDateStatus `shouldBe` Unclaimed initialDevStatus {compilation = Compiling}
      applyEvent (CompileFailed ["warn"] ["err"]) (Claimed initialDevStatus)
        `shouldBe` Unclaimed initialDevStatus {compilation = CompilationFailed ["warn"] ["err"]}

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
          devStatusReporter.recordEvent $ CompileSucceeded []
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
          devStatusReporter.recordEvent $ CompileSucceeded ["warn"]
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

withLockedWaspProjectDir :: (ProjectLock -> SP.Path' SP.Abs (SP.Dir WaspProjectDir) -> IO a) -> IO a
withLockedWaspProjectDir action =
  withTempDir $ \waspProjectDir ->
    bracket
      (acquireProjectLock waspProjectDir $ Just ProjectLock.Data.Compiling)
      (mapM_ releaseProjectLock)
      $ \case
        Right projectLock -> action projectLock waspProjectDir
        Left _ -> error "Expected to acquire project lock in fresh temp dir"

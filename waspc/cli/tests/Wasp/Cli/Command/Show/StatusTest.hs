module Wasp.Cli.Command.Show.StatusTest where

import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Network.URI (parseURI)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Internal
  ( CompileVersion (..),
    DevStatus (..),
    DevUrls (..),
    GeneratedAppStatus (..),
    makeInitialDevStatus,
  )
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))

spec_ShowStatus :: Spec
spec_ShowStatus = do
  describe "StatusReport JSON encoding" $ do
    it "encodes a running server" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Just devUrls,
                generatedApp = UpToDate InitialCompile,
                server = ServerRunning compileTime
              }
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("UpToDate" :: String)],
            "client" .= object ["url" .= ("http://localhost:3000" :: String)],
            "server" .= object ["url" .= ("http://localhost:3001" :: String), "status" .= ("Running" :: String), "upToDate" .= True]
          ]

    it "encodes an updating server with unresolved URLs" $ do
      let devStatus = makeInitialDevStatus 42
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("Compiling" :: String)],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null, "status" .= ("Updating" :: String), "upToDate" .= False]
          ]

    describe "encodes a down server for each reason" $
      mapM_
        ( \(downReason, expectedServerJson) -> it (show downReason) $ do
            let devStatus =
                  DevStatus
                    { pid = 42,
                      urls = Nothing,
                      generatedApp = UpToDate InitialCompile,
                      server = ServerDown downReason
                    }
            toJSON (StatusReport devStatus)
              `shouldBe` object
                [ "pid" .= (42 :: Int),
                  "compilation" .= object ["status" .= ("UpToDate" :: String)],
                  "client" .= object ["url" .= Null],
                  "server" .= expectedServerJson
                ]
        )
        [ (ServerCompilationFailed, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("CompilationFailed" :: String), "upToDate" .= False]),
          (ServerBundlingFailed, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("BundlingFailed" :: String), "upToDate" .= False]),
          (ServerProcessExited ExitSuccess, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int), "upToDate" .= False]),
          (ServerProcessExited (ExitFailure 1), object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (1 :: Int), "upToDate" .= False])
        ]

  describe "StatusReport Inspectable" $ do
    it "renders a running server with its URL" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Just devUrls,
                generatedApp = UpToDate InitialCompile,
                server = ServerRunning compileTime
              }
      inspect (StatusReport devStatus)
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-"), ("Details", "http://localhost:3000")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Running"), ("Details", "http://localhost:3001")]
                   ]

    it "marks a stale running server as out of date" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Just devUrls,
                generatedApp = CompilationFailed,
                server = ServerRunning compileTime
              }
      inspect (StatusReport devStatus)
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Running"), ("Details", "http://localhost:3001 (out of date)")]]

    it "shows the failure reason when the server is down" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Just devUrls,
                generatedApp = UpToDate InitialCompile,
                server = ServerDown ServerCompilationFailed
              }
      inspect (StatusReport devStatus)
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Down"), ("Details", "Compilation failed")]]
  where
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    compileTime = UTCTime (fromGregorian 2026 1 1) 0

module Wasp.Cli.Command.Show.StatusTest where

import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Maybe (fromJust)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Network.URI (parseURI)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus, recordDevUrls, recordGeneratedAppStatus, recordServerStatus)
import Wasp.Cli.DevStatus.GeneratedAppStatus (CompileVersion (..), GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))

spec_ShowStatus :: Spec
spec_ShowStatus = do
  describe "StatusReport JSON encoding" $ do
    it "encodes a running server" $ do
      let devStatus =
            recordServerStatus (ServerRunning compileTime)
              $ recordGeneratedAppStatus (UpToDate InitialCompile)
              $ recordDevUrls devUrls
              $ makeInitialDevStatus 42
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "urls"
              .= object
                [ "client" .= ("http://localhost:3000" :: String),
                  "server" .= ("http://localhost:3001" :: String)
                ],
            "generatedApp" .= ("UpToDate" :: String),
            "server" .= object ["status" .= ("Running" :: String), "upToDate" .= True]
          ]

    it "encodes an updating server" $ do
      let devStatus =
            recordServerStatus ServerUpdating
              $ recordGeneratedAppStatus (UpToDate InitialCompile)
              $ makeInitialDevStatus 42
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "urls" .= Null,
            "generatedApp" .= ("UpToDate" :: String),
            "server" .= object ["status" .= ("Updating" :: String), "upToDate" .= False]
          ]

    describe "encodes a down server for each reason" $
      mapM_
        ( \(downReason, expectedServerJson) -> it (show downReason) $ do
            let devStatus =
                  recordServerStatus (ServerDown downReason)
                    $ recordGeneratedAppStatus (UpToDate InitialCompile)
                    $ makeInitialDevStatus 42
            toJSON (StatusReport devStatus)
              `shouldBe` object
                [ "pid" .= (42 :: Int),
                  "urls" .= Null,
                  "generatedApp" .= ("UpToDate" :: String),
                  "server" .= expectedServerJson
                ]
        )
        [ (ServerCompilationFailed, object ["status" .= ("Down" :: String), "reason" .= ("CompilationFailed" :: String), "upToDate" .= False]),
          (ServerBundlingFailed, object ["status" .= ("Down" :: String), "reason" .= ("BundlingFailed" :: String), "upToDate" .= False]),
          (ServerProcessExited ExitSuccess, object ["status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int), "upToDate" .= False]),
          (ServerProcessExited (ExitFailure 1), object ["status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (1 :: Int), "upToDate" .= False])
        ]
  where
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    compileTime = UTCTime (fromGregorian 2026 1 1) 0

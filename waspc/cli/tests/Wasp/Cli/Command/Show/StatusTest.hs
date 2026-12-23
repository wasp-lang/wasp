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
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))

spec_ShowStatus :: Spec
spec_ShowStatus = do
  describe "StatusReport JSON encoding" $ do
    it "encodes a running server and up-to-date database" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Just devUrls,
                generatedApp = UpToDate InitialCompile [],
                server = ServerRunning compileTime,
                database = Just DbUpToDate
              }
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "urls"
              .= object
                [ "client" .= ("http://localhost:3000" :: String),
                  "server" .= ("http://localhost:3001" :: String)
                ],
            "generatedApp" .= ("UpToDate" :: String),
            "server" .= object ["status" .= ("Running" :: String), "upToDate" .= True],
            "database" .= object ["status" .= ("UpToDate" :: String)]
          ]

    it "encodes database as null before the initial check completes" $ do
      let devStatus = makeInitialDevStatus 42
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "urls" .= Null,
            "generatedApp" .= ("Compiling" :: String),
            "server" .= object ["status" .= ("Updating" :: String), "upToDate" .= False],
            "database" .= Null
          ]

    it "encodes database NeedsMigration reason" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Nothing,
                generatedApp = UpToDate InitialCompile [],
                server = ServerRunning compileTime,
                database = Just $ DbNeedsMigration SchemaChanged
              }
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "urls" .= Null,
            "generatedApp" .= ("UpToDate" :: String),
            "server" .= object ["status" .= ("Running" :: String), "upToDate" .= True],
            "database" .= object ["status" .= ("NeedsMigration" :: String), "reason" .= ("SchemaChanged" :: String)]
          ]

    it "encodes database CheckFailed" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Nothing,
                generatedApp = UpToDate InitialCompile [],
                server = ServerRunning compileTime,
                database = Just DbMigrationCheckFailed
              }
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "urls" .= Null,
            "generatedApp" .= ("UpToDate" :: String),
            "server" .= object ["status" .= ("Running" :: String), "upToDate" .= True],
            "database" .= object ["status" .= ("CheckFailed" :: String)]
          ]

    describe "encodes a down server for each reason" $
      mapM_
        ( \(downReason, expectedServerJson) -> it (show downReason) $ do
            let devStatus =
                  DevStatus
                    { pid = 42,
                      urls = Nothing,
                      generatedApp = UpToDate InitialCompile [],
                      server = ServerDown downReason,
                      database = Nothing
                    }
            toJSON (StatusReport devStatus)
              `shouldBe` object
                [ "pid" .= (42 :: Int),
                  "urls" .= Null,
                  "generatedApp" .= ("UpToDate" :: String),
                  "server" .= expectedServerJson,
                  "database" .= Null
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

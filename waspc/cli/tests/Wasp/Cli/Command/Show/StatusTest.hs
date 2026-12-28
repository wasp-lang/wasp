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
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))

spec_ShowStatus :: Spec
spec_ShowStatus = do
  describe "StatusReport JSON encoding" $ do
    it "encodes a running server and up-to-date database" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Just devUrls,
                generatedApp = UpToDate InitialCompile ["deprecated field"],
                server = ServerRunning compileTime,
                database = Just DbUpToDate
              }
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= (["deprecated field"] :: [String])],
            "client" .= object ["url" .= ("http://localhost:3000" :: String)],
            "server" .= object ["url" .= ("http://localhost:3001" :: String), "status" .= ("Running" :: String), "upToDate" .= True],
            "database" .= object ["status" .= ("UpToDate" :: String)]
          ]

    it "encodes database as Pending and unresolved URLs as null at startup" $ do
      let devStatus = makeInitialDevStatus 42
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("Compiling" :: String)],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null, "status" .= ("Updating" :: String), "upToDate" .= False],
            "database" .= object ["status" .= ("Pending" :: String)]
          ]

    it "encodes compilation failure with warnings and errors" $ do
      let devStatus =
            (makeInitialDevStatus 42)
              { generatedApp = CompilationFailed ["some warning"] ["Unknown entity 'Tak'"]
              }
      toJSON (StatusReport devStatus)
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
            "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= ([] :: [String])],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null, "status" .= ("Running" :: String), "upToDate" .= True],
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
            "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= ([] :: [String])],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null, "status" .= ("Running" :: String), "upToDate" .= True],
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
                  "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= ([] :: [String])],
                  "client" .= object ["url" .= Null],
                  "server" .= expectedServerJson,
                  "database" .= object ["status" .= ("Pending" :: String)]
                ]
        )
        [ (ServerCompilationFailed, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("CompilationFailed" :: String), "upToDate" .= False]),
          (ServerBundlingFailed, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("BundlingFailed" :: String), "upToDate" .= False]),
          (ServerProcessExited ExitSuccess, object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int), "upToDate" .= False]),
          (ServerProcessExited (ExitFailure 1), object ["url" .= Null, "status" .= ("Down" :: String), "reason" .= ("ProcessExited" :: String), "exitCode" .= (1 :: Int), "upToDate" .= False])
        ]

  describe "StatusReport Inspectable" $ do
    it "renders all four components in natural order" $ do
      let devStatus =
            DevStatus
              { pid = 42,
                urls = Just devUrls,
                generatedApp = UpToDate InitialCompile [],
                server = ServerRunning compileTime,
                database = Just $ DbNeedsMigration SchemaChanged
              }
      inspect (StatusReport devStatus)
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-"), ("Details", "http://localhost:3000")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Running"), ("Details", "http://localhost:3001")],
                     InspectionEntry "Dev status" [("Component", "Database"), ("Status", "Needs migration"), ("Details", "Schema changed (run `wasp db migrate-dev`)")]
                   ]

    it "renders Pending database and omits Details at startup" $ do
      let devStatus = makeInitialDevStatus 42
      inspect (StatusReport devStatus)
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Compiling")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "Updating")],
                     InspectionEntry "Dev status" [("Component", "Database"), ("Status", "Pending")]
                   ]

    it "summarizes diagnostics in Dev status and emits separate error and warning tables" $ do
      let devStatus =
            (makeInitialDevStatus 42)
              { generatedApp = CompilationFailed ["warn 1", "warn 2"] ["err 1"]
              }
          entries = inspect (StatusReport devStatus)
      entries `shouldContain` [InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Failed"), ("Details", "1 error, 2 warnings")]]
      entries
        `shouldContain` [ InspectionEntry "Compilation errors" [("#", "1"), ("Message", "err 1")],
                          InspectionEntry "Compilation warnings" [("#", "1"), ("Message", "warn 1")],
                          InspectionEntry "Compilation warnings" [("#", "2"), ("Message", "warn 2")]
                        ]

    it "emits compilation warnings for UpToDate and omits empty sections" $ do
      let withWarnings = (makeInitialDevStatus 42) {generatedApp = UpToDate InitialCompile ["warn 1"]}
          withoutWarnings = (makeInitialDevStatus 42) {generatedApp = UpToDate InitialCompile []}
      inspect (StatusReport withWarnings)
        `shouldContain` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date"), ("Details", "1 warning")]
                        ]
      inspect (StatusReport withWarnings)
        `shouldContain` [InspectionEntry "Compilation warnings" [("#", "1"), ("Message", "warn 1")]]
      filter (\(InspectionEntry h _) -> h == "Compilation warnings") (inspect (StatusReport withoutWarnings))
        `shouldBe` []
  where
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }
    compileTime = UTCTime (fromGregorian 2026 1 1) 0

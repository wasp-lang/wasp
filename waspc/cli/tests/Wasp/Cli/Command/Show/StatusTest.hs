module Wasp.Cli.Command.Show.StatusTest where

import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Internal (DevStatus (..), DevUrls (..), GeneratedAppStatus (..), makeInitialDevStatus)
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))

spec_ShowStatus :: Spec
spec_ShowStatus = do
  describe "StatusReport JSON encoding" $ do
    it "encodes component statuses and URLs" $ do
      let devStatus = (makeInitialDevStatus 42) {urls = Just devUrls, generatedApp = UpToDate ["deprecated field"]}
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("UpToDate" :: String), "warnings" .= (["deprecated field"] :: [String])],
            "client" .= object ["url" .= ("http://localhost:3000" :: String)],
            "server" .= object ["url" .= ("http://localhost:3001" :: String)]
          ]

    it "encodes unresolved URLs as null inside client and server objects" $ do
      let devStatus = makeInitialDevStatus 42
      toJSON (StatusReport devStatus)
        `shouldBe` object
          [ "pid" .= (42 :: Int),
            "compilation" .= object ["status" .= ("Compiling" :: String)],
            "client" .= object ["url" .= Null],
            "server" .= object ["url" .= Null]
          ]

    it "encodes CompilationFailed with warnings and errors" $ do
      let devStatus = (makeInitialDevStatus 42) {generatedApp = CompilationFailed ["some warning"] ["Unknown entity 'Tak'"]}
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
            "server" .= object ["url" .= Null]
          ]

  describe "StatusReport Inspectable" $ do
    it "renders a single Dev status table in component order" $ do
      let devStatus = (makeInitialDevStatus 42) {urls = Just devUrls, generatedApp = UpToDate []}
      inspect (StatusReport devStatus)
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-"), ("Details", "http://localhost:3000")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "-"), ("Details", "http://localhost:3001")]
                   ]

    it "omits Details when no component has details" $ do
      let devStatus = makeInitialDevStatus 42
      inspect (StatusReport devStatus)
        `shouldBe` [ InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Compiling")],
                     InspectionEntry "Dev status" [("Component", "Client"), ("Status", "-")],
                     InspectionEntry "Dev status" [("Component", "Server"), ("Status", "-")]
                   ]

    it "summarizes diagnostics in Dev status and emits separate error and warning tables" $ do
      let devStatus = (makeInitialDevStatus 42) {generatedApp = CompilationFailed ["warn 1", "warn 2"] ["err 1"]}
          entries = inspect (StatusReport devStatus)
      entries `shouldContain` [InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Failed"), ("Details", "1 error, 2 warnings")]]
      entries
        `shouldContain` [ InspectionEntry "Compilation errors" [("#", "1"), ("Message", "err 1")],
                          InspectionEntry "Compilation warnings" [("#", "1"), ("Message", "warn 1")],
                          InspectionEntry "Compilation warnings" [("#", "2"), ("Message", "warn 2")]
                        ]

    it "emits compilation warnings for UpToDate and omits empty sections" $ do
      let withWarnings = (makeInitialDevStatus 42) {generatedApp = UpToDate ["warn 1"]}
          withoutWarnings = (makeInitialDevStatus 42) {generatedApp = UpToDate []}
      inspect (StatusReport withWarnings)
        `shouldContain` [InspectionEntry "Dev status" [("Component", "Compilation"), ("Status", "Up to date"), ("Details", "1 warning")]]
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

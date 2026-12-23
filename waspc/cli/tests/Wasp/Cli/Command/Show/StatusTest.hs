module Wasp.Cli.Command.Show.StatusTest where

import Data.Aeson (object, toJSON, (.=))
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import Test.Hspec
import Wasp.Cli.Command.Show.Status (StatusReport (StatusReport))
import Wasp.Cli.DevStatus.Internal (DevStatus (..), DevUrls (..), makeInitialDevStatus)

spec_ShowStatus :: Spec
spec_ShowStatus = do
  it "encodes StatusReport to the JSON that `wasp show status --json` prints" $ do
    let devStatus = (makeInitialDevStatus 42) {urls = Just devUrls}
    toJSON (StatusReport devStatus)
      `shouldBe` object
        [ "pid" .= (42 :: Int),
          "urls"
            .= object
              [ "client" .= ("http://localhost:3000" :: String),
                "server" .= ("http://localhost:3001" :: String)
              ],
          "generatedApp" .= ("Compiling" :: String)
        ]
  where
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }

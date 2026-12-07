module Wasp.Cli.DevStatus.DataTest where

import qualified Data.Aeson as Aeson
import Data.Maybe (fromJust)
import Network.URI (parseURI)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.DevStatus.Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..))

spec_DevStatusData :: Spec
spec_DevStatusData = do
  it "encodes to the JSON that `wasp show status --json` prints" $ do
    let devStatus =
          DevStatus
            { pid = 42,
              urls = Just devUrls,
              generatedApp = UpToDate,
              server = DevServerStatus {state = ServerRunning, upToDate = True}
            }
    Aeson.decode
      "{\"pid\":42,\"urls\":{\"client\":\"http://localhost:3000\",\"server\":\"http://localhost:3001\"},\"generatedApp\":\"UpToDate\",\
      \\"server\":{\"status\":\"Running\",\"upToDate\":true}}"
      `shouldBe` Just (Aeson.toJSON devStatus)

  describe "decodes what it encodes, for each server state" $
    mapM_
      ( \serverState -> it (show serverState) $ do
          let devStatus =
                DevStatus
                  { pid = 42,
                    urls = Nothing,
                    generatedApp = Compiling,
                    server = DevServerStatus {state = serverState, upToDate = False}
                  }
          Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus
      )
      [ ServerRunning,
        ServerUpdating,
        ServerDown CompileFailed,
        ServerDown BundleFailed,
        ServerDown $ ProcessExited ExitSuccess,
        ServerDown $ ProcessExited $ ExitFailure 1
      ]
  where
    devUrls =
      DevUrls
        { client = fromJust $ parseURI "http://localhost:3000",
          server = fromJust $ parseURI "http://localhost:3001"
        }

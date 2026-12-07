module Wasp.Generator.WebSocket
  ( areWebSocketsUsed,
    webSocketsNpmDeps,
  )
where

import Data.Maybe (isJust)
import Wasp.AppSpec (AppSpec (..))
import qualified Wasp.AppSpec.App as AS.App
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.OptionalFeatureNpmDeps.Common (OptionalFeatureNpmDeps (..))

areWebSocketsUsed :: AppSpec -> Bool
areWebSocketsUsed spec = isJust $ AS.App.webSocket $ getApp spec

webSocketsNpmDeps :: OptionalFeatureNpmDeps
webSocketsNpmDeps =
  OptionalFeatureNpmDeps
    { featureDescription = "WebSockets",
      isFeatureUsed = areWebSocketsUsed,
      dependencies = ["socket.io", "socket.io-client", "@socket.io/component-emitter"],
      devDependencies = []
    }

module Wasp.Generator.WebSocket
  ( areWebSocketsUsed,
    webSocketsFeature,
  )
where

import Data.Maybe (isJust)
import Wasp.AppSpec (AppSpec (..))
import qualified Wasp.AppSpec.App as AS.App
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.OptionalFeature.Common (OptionalFeature (..))

areWebSocketsUsed :: AppSpec -> Bool
areWebSocketsUsed spec = isJust $ AS.App.webSocket $ getApp spec

webSocketsFeature :: OptionalFeature
webSocketsFeature =
  OptionalFeature
    { description = "WebSockets",
      isFeatureUsed = areWebSocketsUsed,
      dependencies = ["socket.io", "socket.io-client", "@socket.io/component-emitter"],
      devDependencies = []
    }

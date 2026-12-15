module Wasp.Generator.WebSocket
  ( areWebSocketsUsed,
    webSocketsFeature,
  )
where

import Data.Maybe (isJust)
import Wasp.AppSpec (AppSpec (..))
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.OptionalFeature.Common (OptionalFeature (..))

areWebSocketsUsed :: AppSpec -> Bool
areWebSocketsUsed spec = isJust (getApp spec).webSocket

webSocketsFeature :: OptionalFeature
webSocketsFeature =
  OptionalFeature
    { description = "WebSockets",
      isFeatureUsed = areWebSocketsUsed,
      dependencies = ["socket.io", "socket.io-client", "@socket.io/component-emitter"],
      devDependencies = []
    }

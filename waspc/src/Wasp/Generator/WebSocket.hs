module Wasp.Generator.WebSocket
  ( areWebSocketsUsed,
    serverDepsRequiredForWebSockets,
    sdkDepsRequiredForWebSockets,
  )
where

import Data.Maybe (isJust)
import Wasp.AppSpec (AppSpec (..))
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.Valid (getApp)
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.SemanticVersion qualified as SV

areWebSocketsUsed :: AppSpec -> Bool
areWebSocketsUsed spec = isJust (getApp spec).webSocket

socketIoVersionRange :: SV.Range
socketIoVersionRange = [SV.r|^4.8.4|]

socketIoComponentEmitterVersionRange :: SV.Range
socketIoComponentEmitterVersionRange = [SV.r|^4.0.0|]

serverDepsRequiredForWebSockets :: [Npm.Dependency.Dependency]
serverDepsRequiredForWebSockets =
  [ Npm.Dependency.make ("socket.io", show socketIoVersionRange),
    Npm.Dependency.make ("@socket.io/component-emitter", show socketIoComponentEmitterVersionRange)
  ]

sdkDepsRequiredForWebSockets :: [Npm.Dependency.Dependency]
sdkDepsRequiredForWebSockets =
  [ Npm.Dependency.make ("socket.io", show socketIoVersionRange),
    Npm.Dependency.make ("socket.io-client", show socketIoVersionRange),
    Npm.Dependency.make ("@socket.io/component-emitter", show socketIoComponentEmitterVersionRange)
  ]

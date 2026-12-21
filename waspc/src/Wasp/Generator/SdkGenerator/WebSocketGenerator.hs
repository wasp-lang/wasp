module Wasp.Generator.SdkGenerator.WebSocketGenerator
  ( genWebSockets,
    depsRequiredByWebSockets,
  )
where

import Data.Aeson (object, (.=))
import Data.Char (toLower)
import StrongPath (relfile)
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.WebSocket qualified as AS.App.WS
import Wasp.AppSpec.Entity qualified as AS.Entity
import Wasp.AppSpec.Valid (getApp, isAuthEnabled)
import Wasp.AppSpec.WaspRoutes qualified as WaspRoutes
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.Common (makeJsonWithEntityData)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common
  ( genFileCopy,
    mkTmplFdWithData,
  )
import Wasp.Generator.WebSocket qualified as AS.WS

genWebSockets :: AppSpec -> Generator [FileDraft]
genWebSockets spec
  | AS.WS.areWebSocketsUsed spec =
      sequence
        [ genServerWebSocketIndex spec,
          genFileCopy [relfile|client/webSocket/index.ts|],
          genClientWebSocketProvider spec
        ]
  | otherwise = return []

genServerWebSocketIndex :: AppSpec -> Generator FileDraft
genServerWebSocketIndex spec =
  return $ mkTmplFdWithData [relfile|server/webSocket/index.ts|] tmplData
  where
    tmplData =
      object
        [ "isAuthEnabled" .= isAuthEnabled spec,
          "allEntities" .= map (makeJsonWithEntityData . AS.Entity.getName) (AS.getEntities spec)
        ]

genClientWebSocketProvider :: AppSpec -> Generator FileDraft
genClientWebSocketProvider spec =
  return $ mkTmplFdWithData [relfile|client/webSocket/WebSocketProvider.tsx|] tmplData
  where
    tmplData =
      object
        [ "autoConnect" .= map toLower (show shouldAutoConnect),
          "webSocketPath" .= WaspRoutes.webSocketPath
        ]
    shouldAutoConnect = (AS.App.WS.autoConnect <$> maybeWebSocket) /= Just (Just False)
    maybeWebSocket = (getApp spec).webSocket

depsRequiredByWebSockets :: AppSpec -> [Npm.Dependency.Dependency]
depsRequiredByWebSockets spec =
  if AS.WS.areWebSocketsUsed spec
    then AS.WS.sdkDepsRequiredForWebSockets
    else []

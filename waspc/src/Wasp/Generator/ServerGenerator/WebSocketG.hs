module Wasp.Generator.ServerGenerator.WebSocketG
  ( depsRequiredByWebSockets,
    genWebSockets,
    mkWebSocketFnImport,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import StrongPath
  ( Dir,
    Path,
    Posix,
    Rel,
    reldirP,
    relfile,
  )
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.WebSocket (WebSocket)
import Wasp.AppSpec.App.WebSocket qualified as AS.App.WS
import Wasp.AppSpec.Entity qualified as AS.Entity
import Wasp.AppSpec.Valid (getApp, isAuthEnabled)
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.Common
  ( makeJsonWithEntityData,
  )
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.ServerGenerator.Common qualified as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToImportJson)
import Wasp.Generator.WebSocket qualified as AS.WS

depsRequiredByWebSockets :: AppSpec -> [Npm.Dependency.Dependency]
depsRequiredByWebSockets spec
  | AS.WS.areWebSocketsUsed spec = AS.WS.serverDepsRequiredForWebSockets
  | otherwise = []

genWebSockets :: AppSpec -> Generator [FileDraft]
genWebSockets spec
  | AS.WS.areWebSocketsUsed spec =
      sequence
        [ genWebSocketInitialization spec
        ]
  | otherwise = return []

genWebSocketInitialization :: AppSpec -> Generator FileDraft
genWebSocketInitialization spec =
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|src/webSocket/initialization.ts|])
      (C.asServerFile [relfile|src/webSocket/initialization.ts|])
      ( Just $
          object
            [ "isAuthEnabled" .= isAuthEnabled spec,
              "userWebSocketFn" .= mkWebSocketFnImport maybeWebSocket [reldirP|../|],
              "allEntities" .= map (makeJsonWithEntityData . AS.Entity.getName) (AS.getEntities spec)
            ]
      )
  where
    maybeWebSocket = (getApp spec).webSocket

mkWebSocketFnImport :: Maybe WebSocket -> Path Posix (Rel importLocation) (Dir C.ServerSrcDir) -> Aeson.Value
mkWebSocketFnImport maybeWebSocket relPathToServerSrcDir = extImportToImportJson relPathToServerSrcDir maybeWebSocketFn
  where
    maybeWebSocketFn = AS.App.WS.fn <$> maybeWebSocket

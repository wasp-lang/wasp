-- | Generates the code that connects Wasp's server to Nitro, which owns the HTTP
-- server. The Vite plugin in \@wasp/lib-client tells Nitro where these files are.
module Wasp.Generator.ServerGenerator.NitroG
  ( genNitro,
    getTraceDeps,
    npmDepsForNitro,
    nitroNpmDep,
    nitroDirInServerRootDir,
    startupFile,
    expressHandlerFile,
    notFoundHandlerFile,
    ssrPageRendererFile,
    builtPageRendererFile,
    webSocketUpgradeHandlerFile,
    webSocketPollingHandlerFile,
  )
where

import Data.Aeson (Value, object, (.=))
import Data.Maybe (fromMaybe)
import StrongPath (Dir, File', Path', Rel, reldir, relfile, (</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Server qualified as AS.App.Server
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Util (hasEntities)
import Wasp.AppSpec.Valid (getApp)
import Wasp.AppSpec.WaspRoutes qualified as WaspRoutes
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.ServerGenerator.Common qualified as C
import Wasp.Generator.WebAppGenerator.Common (getBasePath)
import Wasp.Generator.WebSocket (areWebSocketsUsed)
import Wasp.Util.Js (makeJsStringLiteral)

genNitro :: AppSpec -> Generator [FileDraft]
genNitro spec =
  return $
    [ mkNitroFileFdWithData [relfile|routes.ts|] $
        object
          [ "basePath" .= makeJsStringLiteral basePath,
            "waspApiPath" .= makeJsStringLiteral (basePath ++ WaspRoutes.waspApiPath),
            "webSocketPath" .= webSocketPath,
            "isOldHealthCheckPathFree" .= not (doesAppDeclarePath WaspRoutes.oldUpPath)
          ],
      mkNitroFileFdWithData startupFile $ object ["isDevelopment" .= AS.isDevelopment spec],
      mkNitroFileFdWithData expressHandlerFile $ object ["webSocketPath" .= webSocketPath],
      mkNitroFileFd [relfile|runningServer.ts|],
      mkNitroFileFd [relfile|virtualModules.d.ts|],
      mkNitroFileFd notFoundHandlerFile,
      mkNitroFileFd ssrPageRendererFile,
      mkNitroFileFd builtPageRendererFile
    ]
      ++ if areWebSocketsUsed spec
        then
          [ mkNitroFileFd webSocketUpgradeHandlerFile,
            mkNitroFileFd webSocketPollingHandlerFile
          ]
        else []
  where
    basePath = getBasePath spec

    webSocketPath
      | areWebSocketsUsed spec = Just $ makeJsStringLiteral (basePath ++ WaspRoutes.webSocketPath)
      | otherwise = Nothing

    doesAppDeclarePath path =
      path `elem` ((.path) <$> AS.getRoutes spec)

-- | Packages Nitro has to copy into the built app even though the server
-- doesn't import them.
getTraceDeps :: AppSpec -> [String]
getTraceDeps spec =
  prismaCliTraceDeps ++ webSocketTraceDeps ++ userTraceDeps
  where
    -- The Prisma CLI, which runs the migrations when the app starts. Nothing
    -- imports it, and it finds its engine binaries by path, so we copy both in
    -- full.
    --
    -- TODO: Drop `@prisma/engines` once we upgrade to Prisma 8, whose CLI no
    -- longer uses engine binaries.
    prismaCliTraceDeps = if hasEntities spec then ["prisma*", "@prisma/engines*"] else []

    -- Socket.IO finds the files of its client by path.
    webSocketTraceDeps = ["socket.io*" | areWebSocketsUsed spec]

    userTraceDeps = fromMaybe [] $ (getApp spec).server >>= AS.App.Server.traceDeps

-- | Nitro doesn't have a stable version yet, so any release can break Wasp. We
-- pin the exact versions of Nitro and the packages it builds on.
npmDepsForNitro :: [Npm.Dependency.Dependency]
npmDepsForNitro =
  nitroNpmDep
    : Npm.Dependency.fromList
      [ ("h3", "2.1.1"),
        ("srvx", "1.0.10"),
        ("crossws", "0.4.17")
      ]

-- | Keep the version in sync with \@wasp/lib-client's package.json.
nitroNpmDep :: Npm.Dependency.Dependency
nitroNpmDep = Npm.Dependency.make ("nitro", "3.0.261211-rc")

data NitroDir

nitroDirInServerRootDir :: Path' (Rel C.ServerRootDir) (Dir NitroDir)
nitroDirInServerRootDir = C.serverSrcDirInServerRootDir </> [reldir|nitro|]

startupFile :: Path' (Rel NitroDir) File'
startupFile = [relfile|startup.ts|]

expressHandlerFile :: Path' (Rel NitroDir) File'
expressHandlerFile = [relfile|expressHandler.ts|]

notFoundHandlerFile :: Path' (Rel NitroDir) File'
notFoundHandlerFile = [relfile|notFoundHandler.ts|]

ssrPageRendererFile :: Path' (Rel NitroDir) File'
ssrPageRendererFile = [relfile|ssrPageRenderer.ts|]

builtPageRendererFile :: Path' (Rel NitroDir) File'
builtPageRendererFile = [relfile|builtPageRenderer.ts|]

webSocketUpgradeHandlerFile :: Path' (Rel NitroDir) File'
webSocketUpgradeHandlerFile = [relfile|webSocketUpgradeHandler.ts|]

webSocketPollingHandlerFile :: Path' (Rel NitroDir) File'
webSocketPollingHandlerFile = [relfile|webSocketPollingHandler.ts|]

mkNitroFileFd :: Path' (Rel NitroDir) File' -> FileDraft
mkNitroFileFd = C.mkTmplFd . nitroFileInTemplatesDir

mkNitroFileFdWithData :: Path' (Rel NitroDir) File' -> Value -> FileDraft
mkNitroFileFdWithData nitroFile = C.mkTmplFdWithData (nitroFileInTemplatesDir nitroFile) . Just

-- | The files have the same paths in the templates dir and in the server dir.
nitroFileInTemplatesDir :: Path' (Rel NitroDir) File' -> Path' (Rel C.ServerTemplatesDir) File'
nitroFileInTemplatesDir nitroFile = SP.castRel nitroDirInServerRootDir </> nitroFile

module Wasp.Generator.SdkGenerator.Client.VitePluginG (genVitePlugin) where

import Data.Aeson (Value, object, (.=))
import Data.Maybe (fromJust)
import StrongPath (relfile, (</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid (isMcpEnabled)
import Wasp.AppSpec.WaspRoutes qualified as WaspRoutes
import Wasp.Generator.DbGenerator.Common (dbSchemaChecksumOnLastGenerateFileInGeneratedAppDir)
import Wasp.Generator.FileDraft (FileDraft, createTextFileDraft)
import Wasp.Generator.JsImport qualified as GJI
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.Common (clientEntryModuleId, routesModuleId, spaFallbackFile, ssrEntryModuleId)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualWaspModulesG (genVirtualWaspModules)
import Wasp.Generator.SdkGenerator.Common (sdkPackageName)
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.SdkGenerator.VirtualUserModules qualified as VUM
import Wasp.Generator.ServerGenerator.Common qualified as Server
import Wasp.Generator.ServerGenerator.NitroG qualified as NitroG
import Wasp.Generator.WaspLibs.AvailableLibs qualified as WaspLibs
import Wasp.Generator.WaspLibs.WaspLib qualified as WaspLib
import Wasp.Generator.WebAppGenerator (builtAppDirInWaspProjectDir, viteBuildDirPath)
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.Generator.WebSocket (areWebSocketsUsed)
import Wasp.Project.Common
  ( generatedAppDirInWaspProjectDir,
    installedNpmDepsLogFileInGeneratedAppDir,
    srcDirInWaspProjectDir,
  )
import Wasp.Project.Env (dotEnvClient)
import Wasp.Util ((<++>))
import Wasp.Util.Aeson (encodePrettyToText)

-- | The Vite plugin itself is static code in the \@wasp/lib-client package.
-- Here we just generate its configuration and virtual files.
genVitePlugin :: AppSpec -> Generator [FileDraft]
genVitePlugin spec =
  sequence
    [ genViteIndex,
      genWaspVitePluginConfigJson spec
    ]
    <++> genVirtualWaspModules spec

genViteIndex :: Generator FileDraft
genViteIndex = return $ C.mkTmplFd tmplPath
  where
    tmplPath = C.viteDirInSdkTemplatesDir </> [relfile|index.ts|]

-- | Keep in sync with the @WaspVitePluginConfig@ type in \@wasp/lib-client.
genWaspVitePluginConfigJson :: AppSpec -> Generator FileDraft
genWaspVitePluginConfigJson spec =
  return $
    createTextFileDraft
      C.vitePluginConfigFileInGeneratedAppDir
      (encodePrettyToText config <> "\n")
  where
    config =
      object
        [ "baseDir" .= SP.fromAbsDirP (WebApp.getBaseDir spec),
          "portEnvVarName" .= WebApp.clientPortEnvVarName,
          "srcDir" .= SP.fromRelDir srcDirInWaspProjectDir,
          "clientBuildDir" .= SP.fromRelDir viteBuildDirPath,
          "env"
            .= object
              [ "fileName" .= SP.fromRelFile dotEnvClient,
                "schemaValidationModulePath" .= envSchemaValidationModulePath
              ],
          "virtualWaspModuleIds"
            .= object
              [ "clientEntry" .= clientEntryModuleId,
                "routes" .= routesModuleId,
                "ssrEntry" .= ssrEntryModuleId
              ],
          "prerender"
            .= object
              [ "paths" .= concatMap AS.Route.prerender (AS.getRoutes spec),
                "spaFallbackFile" .= SP.fromRelFileP spaFallbackFile
              ],
          "depsExcludedFromOptimization" .= depsExcludedFromOptimization,
          "ssrNoExternal" .= ssrNoExternal,
          "virtualUserModuleMap"
            .= VUM.mkVirtualUserModulePathMap
              GJI.extImportToRelativeSrcImportFromViteExecution
              (VUM.getClientVirtualUserModules spec),
          "server" .= makeServerConfigJson spec
        ]

    envSchemaValidationModulePath =
      SP.fromRelFileP . fromJust . SP.relFileToPosix $
        generatedAppDirInWaspProjectDir </> C.sdkRootDirInGeneratedAppDir </> [relfile|client/env.ts|]

    ssrNoExternal =
      -- @wasp/lib-mcp/browser imports CSS, which Node can't load during SSR.
      [WaspLibs.mcpLib.packageName | isMcpEnabled spec]

    depsExcludedFromOptimization =
      -- Why do we exclude Wasp SDK from optimization?
      -- - Wasp SDK is a dep that's regenerated over time and we don't want Vite to optimize it
      --   and cache it (which would break hot module reloading).
      -- - Accidentally, we don't need to do this because Wasp SDK is symlinked and Vite would
      --   exclude it anyways - but we are keeping it here because we want to be explicit.
      --   Read more: https://vite.dev/guide/dep-pre-bundling#monorepos-and-linked-dependencies
      [sdkPackageName]

-- | Keep in sync with the @WaspServerConfig@ type in \@wasp/lib-client.
makeServerConfigJson :: AppSpec -> Value
makeServerConfigJson spec =
  object
    [ "rootDir" .= SP.fromRelDir serverRootDir,
      "buildDir" .= SP.fromRelDir builtAppDirInWaspProjectDir,
      "sdkDir" .= SP.fromRelDir (generatedAppDirInWaspProjectDir </> C.sdkRootDirInGeneratedAppDir),
      "devRestartFilePaths"
        .= [ SP.fromRelFile $ generatedAppDirInWaspProjectDir </> Server.devDotEnvInGeneratedAppDir,
             SP.fromRelFile $ generatedAppDirInWaspProjectDir </> dbSchemaChecksumOnLastGenerateFileInGeneratedAppDir,
             SP.fromRelFile $ generatedAppDirInWaspProjectDir </> installedNpmDepsLogFileInGeneratedAppDir
           ],
      "waspRoutes" .= WaspRoutes.allWaspRoutePaths,
      "startupPluginPath" .= nitroFilePath NitroG.startupFile,
      "expressHandlerPath" .= nitroFilePath NitroG.expressHandlerFile,
      "notFoundHandlerPath" .= nitroFilePath NitroG.notFoundHandlerFile,
      "ssrPageRendererPath" .= nitroFilePath NitroG.ssrPageRendererFile,
      "builtPageRendererPath" .= nitroFilePath NitroG.builtPageRendererFile,
      "webSocket" .= if areWebSocketsUsed spec then Just webSocketConfigJson else Nothing,
      "traceDeps" .= NitroG.getTraceDeps spec,
      "virtualUserModuleMap"
        .= VUM.mkVirtualUserModulePathMap
          GJI.extImportToRelativeSrcImportFromViteExecution
          (VUM.getServerVirtualUserModules spec)
    ]
  where
    serverRootDir = generatedAppDirInWaspProjectDir </> Server.serverRootDirInGeneratedAppDir
    nitroFilePath nitroFile = SP.fromRelFile $ serverRootDir </> NitroG.nitroDirInServerRootDir </> nitroFile

    webSocketConfigJson =
      object
        [ "route" .= WaspRoutes.webSocketPath,
          "upgradeHandlerPath" .= nitroFilePath NitroG.webSocketUpgradeHandlerFile,
          "pollingHandlerPath" .= nitroFilePath NitroG.webSocketPollingHandlerFile
        ]

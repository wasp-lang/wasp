module Wasp.Generator.SdkGenerator.Client.VitePluginG (genVitePlugin) where

import Data.Aeson (object, (.=))
import Data.Maybe (fromJust)
import StrongPath (relfile, (</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid (isMcpEnabled)
import Wasp.Generator.FileDraft (FileDraft, createTextFileDraft)
import Wasp.Generator.JsImport qualified as GJI
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.Common (clientEntryModuleId, routesModuleId, spaFallbackFile, ssrEntryModuleId)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualWaspModulesG (genVirtualWaspModules)
import Wasp.Generator.SdkGenerator.Common (sdkPackageName)
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.SdkGenerator.VirtualUserModules qualified as VUM
import Wasp.Generator.WaspLibs.AvailableLibs qualified as WaspLibs
import Wasp.Generator.WaspLibs.WaspLib qualified as WaspLib
import Wasp.Generator.WebAppGenerator (viteBuildDirPath)
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.Project.Common
  ( generatedAppDirInWaspProjectDir,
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
      genViteDevTools,
      genWaspVitePluginConfigJson spec
    ]
    <++> genVirtualWaspModules spec

genViteIndex :: Generator FileDraft
genViteIndex = return $ C.mkTmplFd tmplPath
  where
    tmplPath = C.viteDirInSdkTemplatesDir </> [relfile|index.ts|]

genViteDevTools :: Generator FileDraft
genViteDevTools = return $ C.mkTmplFd tmplPath
  where
    tmplPath = C.viteDirInSdkTemplatesDir </> [relfile|devtools.ts|]

-- | Keep in sync with the @WaspVitePluginConfig@ type in \@wasp/lib-client.
genWaspVitePluginConfigJson :: AppSpec -> Generator FileDraft
genWaspVitePluginConfigJson spec =
  return $
    createTextFileDraft
      (C.sdkRootDirInGeneratedAppDir </> C.viteDirInSdkRootDir </> [relfile|waspVitePluginConfig.json|])
      (encodePrettyToText config <> "\n")
  where
    config =
      object
        [ "baseDir" .= SP.fromAbsDirP (WebApp.getBaseDir spec),
          "portEnvVarName" .= WebApp.clientPortEnvVarName,
          "srcDir" .= SP.fromRelDir srcDirInWaspProjectDir,
          "buildDir" .= SP.fromRelDir viteBuildDirPath,
          "srcTsConfigPath" .= SP.fromRelFile spec.srcTsConfigPath,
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
              (VUM.getClientVirtualUserModules spec)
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

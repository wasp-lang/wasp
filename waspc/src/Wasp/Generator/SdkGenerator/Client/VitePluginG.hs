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
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.SdkGenerator.VirtualUserModules qualified as VUM
import Wasp.Generator.WebAppGenerator (viteBuildDirPath)
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.NpmPackageNames (waspMcpNpmPackageName)
import Wasp.Project.Common
  ( generatedAppDirInWaspProjectDir,
    srcDirInWaspProjectDir,
  )
import Wasp.Project.Env (dotEnvClient)
import Wasp.Util ((<++>))
import Wasp.Util.Aeson (encodePrettyToText)

-- | The Vite plugin itself is static code in the \@wasp/client package.
-- Here we just generate its configuration and virtual files.
genVitePlugin :: AppSpec -> Generator [FileDraft]
genVitePlugin spec =
  sequence [genWaspVitePluginConfigJson spec]
    <++> genVirtualWaspModules spec

-- | Keep in sync with the @WaspVitePluginConfig@ type in \@wasp/client.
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
      -- @wasp/mcp/browser imports CSS, which Node can't load during SSR.
      [waspMcpNpmPackageName | isMcpEnabled spec]

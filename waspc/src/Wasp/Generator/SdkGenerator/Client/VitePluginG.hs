module Wasp.Generator.SdkGenerator.Client.VitePluginG (genVitePlugin) where

import Data.Aeson (object, (.=))
import Data.Maybe (fromJust)
import StrongPath (relfile, (</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.Generator.FileDraft (FileDraft, createTextFileDraft)
import Wasp.Generator.JsImport qualified as GJI
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.Common (clientEntryPointPath, routesEntryPointPath, spaFallbackFile, ssrEntryPointPath)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualFilesG (genVirtualFiles)
import Wasp.Generator.SdkGenerator.Common (sdkPackageName)
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.SdkGenerator.VirtualUserModules qualified as VUM
import Wasp.Generator.WebAppGenerator (viteBuildDirPath)
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.Project.Common
  ( generatedAppDirInWaspProjectDir,
    srcDirInWaspProjectDir,
  )
import Wasp.Project.Env (dotEnvClient)
import Wasp.Util ((<++>))
import Wasp.Util.Aeson (encodePrettyToText)

-- | The Vite plugin itself is static code. The description of the client app
-- and the virtual files depend on the app.
genVitePlugin :: AppSpec -> Generator [FileDraft]
genVitePlugin spec =
  sequence
    [ genViteIndex,
      genClientAppJson spec
    ]
    <++> genPluginFiles
    <++> genVirtualFiles spec

genViteIndex :: Generator FileDraft
genViteIndex = return $ C.mkTmplFd tmplPath
  where
    tmplPath = C.viteDirInSdkTemplatesDir </> [relfile|index.ts|]

genPluginFiles :: Generator [FileDraft]
genPluginFiles =
  return $
    map
      (C.mkTmplFd . (C.viteDirInSdkTemplatesDir </>))
      [ [relfile|clientApp.ts|],
        [relfile|plugins/wasp.ts|],
        [relfile|plugins/waspConfig.ts|],
        [relfile|plugins/virtualUserModules.ts|],
        [relfile|plugins/virtualWaspModules.ts|]
      ]

-- | Keep in sync with the @ClientApp@ type in the plugin's files.
genClientAppJson :: AppSpec -> Generator FileDraft
genClientAppJson spec =
  return $
    createTextFileDraft
      (C.sdkRootDirInGeneratedAppDir </> C.viteDirInSdkRootDir </> [relfile|clientApp.json|])
      (encodePrettyToText clientApp <> "\n")
  where
    clientApp =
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
          "entryPoints"
            .= object
              [ "client" .= clientEntryPointPath,
                "routes" .= routesEntryPointPath,
                "ssr" .= ssrEntryPointPath
              ],
          "prerender"
            .= object
              [ "paths" .= concatMap AS.Route.prerender (AS.getRoutes spec),
                "spaFallbackFile" .= SP.fromRelFileP spaFallbackFile
              ],
          "depsExcludedFromOptimization" .= depsExcludedFromOptimization,
          "virtualUserModules"
            .= VUM.mkVirtualUserModulePathMap
              GJI.extImportToRelativeSrcImportFromViteExecution
              (VUM.getClientVirtualUserModules spec)
        ]

    envSchemaValidationModulePath =
      SP.fromRelFileP . fromJust . SP.relFileToPosix $
        generatedAppDirInWaspProjectDir </> C.sdkRootDirInGeneratedAppDir </> [relfile|client/env.ts|]

    depsExcludedFromOptimization =
      -- Why do we exclude Wasp SDK from optimization?
      -- - Wasp SDK is a dep that's regenerated over time and we don't want Vite to optimize it
      --   and cache it (which would break hot module reloading).
      -- - Accidentally, we don't need to do this because Wasp SDK is symlinked and Vite would
      --   exclude it anyways - but we are keeping it here because we want to be explicit.
      --   Read more: https://vite.dev/guide/dep-pre-bundling#monorepos-and-linked-dependencies
      [sdkPackageName]

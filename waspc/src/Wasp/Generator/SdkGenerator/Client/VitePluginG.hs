module Wasp.Generator.SdkGenerator.Client.VitePluginG (genVitePlugin) where

import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty qualified as AesonPretty
import Data.Maybe (fromJust)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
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

-- | The Vite plugin itself is static code in the \@wasp/client package. Here
-- we generate what it reads from the app: its config and the virtual files.
genVitePlugin :: AppSpec -> Generator [FileDraft]
genVitePlugin spec = sequence [genGeneratedViteConfig spec] <++> genVirtualFiles spec

-- | Keep in sync with the @GeneratedViteConfig@ type in \@wasp/client.
genGeneratedViteConfig :: AppSpec -> Generator FileDraft
genGeneratedViteConfig spec =
  return $
    createTextFileDraft
      (C.sdkRootDirInGeneratedAppDir </> C.viteDirInSdkRootDir </> [relfile|config.json|])
      (TL.toStrict $ TLE.decodeUtf8 $ AesonPretty.encodePretty generatedViteConfig)
  where
    generatedViteConfig =
      object
        [ "baseDir" .= SP.fromAbsDirP (WebApp.getBaseDir spec),
          "clientBuildDir" .= SP.fromRelDir viteBuildDirPath,
          "clientPortEnvVarName" .= WebApp.clientPortEnvVarName,
          "clientEnvFileName" .= SP.fromRelFile dotEnvClient,
          "clientEnvSchemaValidationModulePath" .= clientEnvSchemaValidationModulePath,
          "srcDir" .= SP.fromRelDir srcDirInWaspProjectDir,
          "srcTsConfigPath" .= SP.fromRelFile spec.srcTsConfigPath,
          "clientEntryPointPath" .= clientEntryPointPath,
          "routesEntryPointPath" .= routesEntryPointPath,
          "ssrEntryPointPath" .= ssrEntryPointPath,
          "ssrPaths" .= concatMap AS.Route.prerender (AS.getRoutes spec),
          "spaFallbackFile" .= SP.fromRelFileP spaFallbackFile,
          "virtualUserModules"
            .= VUM.mkVirtualUserModulePathMap
              GJI.extImportToRelativeSrcImportFromViteExecution
              (VUM.getClientVirtualUserModules spec)
        ]

    clientEnvSchemaValidationModulePath =
      SP.fromRelFileP . fromJust . SP.relFileToPosix $
        generatedAppDirInWaspProjectDir </> C.sdkRootDirInGeneratedAppDir </> [relfile|client/env.ts|]

module Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualFilesG
  ( genVirtualFiles,
  )
where

import Data.Aeson (Value, object, (.=))
import StrongPath ((</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Client qualified as AS.App.Client
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.JsImport (extImportToRelativeSrcImportFromViteExecution, jsImportToImportJson)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.Common (clientEntryPointFile, routesEntryPointPath, spaFallbackFile, ssrEntryPointFile, virtualFilesFilesDirInViteDir)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualFiles.VirtualRoutesG (genVirtualRoutesTsx)
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.JsImport (JsImportName (JsImportField), JsImportPath (RawImportName), makeValueJsImport)
import Wasp.Util.Js (makeJsStringLiteral)

-- | The entry points that the Vite plugin serves as virtual files.
genVirtualFiles :: AppSpec -> Generator [FileDraft]
genVirtualFiles spec =
  sequence
    [ genVirtualClientEntryTsx spec,
      genVirtualSsrEntryTsx spec,
      genVirtualRoutesTsx spec
    ]

genVirtualClientEntryTsx :: AppSpec -> Generator FileDraft
genVirtualClientEntryTsx spec =
  return $
    C.mkTmplFdWithData tmplPath tmplData
  where
    tmplPath = C.viteDirInSdkTemplatesDir </> virtualFilesFilesDirInViteDir </> clientEntryPointFile
    tmplData =
      object
        [ "routeObjects" .= routeObjectsImportJson,
          "onErrorFn" .= jsImportToImportJson (extImportToRelativeSrcImportFromViteExecution <$> maybeOnErrorJsFunction),
          "baseDir" .= makeJsStringLiteral (SP.fromAbsDirP (WebApp.getBaseDir spec))
        ]
    maybeOnErrorJsFunction = AS.App.Client.onError =<< (getApp spec).client

genVirtualSsrEntryTsx :: AppSpec -> Generator FileDraft
genVirtualSsrEntryTsx spec =
  return $
    C.mkTmplFdWithData tmplPath tmplData
  where
    tmplPath = C.viteDirInSdkTemplatesDir </> virtualFilesFilesDirInViteDir </> ssrEntryPointFile
    tmplData =
      object
        [ "routeObjects" .= routeObjectsImportJson,
          "spaFallbackFile" .= SP.fromRelFileP spaFallbackFile,
          "baseDir" .= makeJsStringLiteral (SP.fromAbsDirP (WebApp.getBaseDir spec))
        ]

routeObjectsImportJson :: Value
routeObjectsImportJson =
  jsImportToImportJson
    $ Just
    $ makeValueJsImport (RawImportName routesEntryPointPath) (JsImportField "routeObjects")

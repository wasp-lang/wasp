module Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualWaspModulesG
  ( genVirtualWaspModules,
  )
where

import Data.Aeson (Value, object, (.=))
import StrongPath ((</>))
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Client qualified as AS.App.Client
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.Common (makeJsArrayFromHaskellList)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.JsImport (extImportToRelativeSrcImportFromViteExecution, jsImportToImportJson)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.Common (clientEntryFile, clientEntryModuleId, routesModuleId, ssrEntryFile, virtualFilesDirInViteDir)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualWaspModules.VirtualRoutesG (genVirtualRoutesTsx)
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.JsImport (JsImportName (JsImportField), JsImportPath (RawImportName), makeValueJsImport)
import Wasp.Util.Js (makeJsStringLiteral)

genVirtualWaspModules :: AppSpec -> Generator [FileDraft]
genVirtualWaspModules spec =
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
    tmplPath = C.viteDirInSdkTemplatesDir </> virtualFilesDirInViteDir </> clientEntryFile
    tmplData =
      object
        [ "routeObjects" .= routeObjectsImportJson,
          "onErrorFn" .= jsImportToImportJson (extImportToRelativeSrcImportFromViteExecution <$> maybeOnErrorJsFunction),
          "routerBasename" .= makeJsStringLiteral (getRouterBasename spec)
        ]
    maybeOnErrorJsFunction = AS.App.Client.onError =<< (getApp spec).client

genVirtualSsrEntryTsx :: AppSpec -> Generator FileDraft
genVirtualSsrEntryTsx spec =
  return $
    C.mkTmplFdWithData tmplPath tmplData
  where
    tmplPath = C.viteDirInSdkTemplatesDir </> virtualFilesDirInViteDir </> ssrEntryFile
    tmplData =
      object
        [ "routeObjects" .= routeObjectsImportJson,
          "clientEntryModuleId" .= clientEntryModuleId,
          "routesModuleId" .= routesModuleId,
          "prerenderedPaths" .= makeJsArrayFromHaskellList (concatMap AS.Route.prerender (AS.getRoutes spec)),
          "routerBasename" .= makeJsStringLiteral (getRouterBasename spec)
        ]

-- | React Router only matches the base path itself (e.g. @/my-app@) if its
-- basename doesn't end with a slash.
getRouterBasename :: AppSpec -> String
getRouterBasename spec = case WebApp.getBasePath spec of
  "" -> "/"
  basePath -> basePath

routeObjectsImportJson :: Value
routeObjectsImportJson =
  jsImportToImportJson
    $ Just
    $ makeValueJsImport (RawImportName routesModuleId) (JsImportField "routeObjects")

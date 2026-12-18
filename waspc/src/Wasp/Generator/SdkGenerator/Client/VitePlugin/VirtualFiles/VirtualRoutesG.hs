module Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualFiles.VirtualRoutesG
  ( genVirtualRoutesTsx,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Maybe (fromMaybe)
import StrongPath ((</>))
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Client qualified as AS.App.Client
import Wasp.AppSpec.Page qualified as AS.Page
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid (getApp, isAuthEnabled)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.JsImport qualified as GJI
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.Common (routesEntryPointFile, virtualFilesFilesDirInViteDir)
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.JsImport (applyJsImportAlias)

genVirtualRoutesTsx :: AppSpec -> Generator FileDraft
genVirtualRoutesTsx spec =
  return $
    C.mkTmplFdWithData tmplPath tmplData
  where
    tmplPath = C.viteDirInSdkTemplatesDir </> virtualFilesFilesDirInViteDir </> routesEntryPointFile
    tmplData =
      object
        [ "routes" .= map (createRouteTemplateData spec) (AS.getRoutes spec),
          "isAuthEnabled" .= isAuthEnabled spec,
          "setupFn" .= GJI.jsImportToImportJson (GJI.extImportToRelativeSrcImportFromViteExecution <$> maybeSetupJsFunction),
          "rootComponent" .= GJI.jsImportToImportJson (GJI.extImportToRelativeSrcImportFromViteExecution <$> maybeRootComponent)
        ]
    maybeSetupJsFunction = AS.App.Client.setupFn =<< (getApp spec).client
    maybeRootComponent = AS.App.Client.rootComponent =<< (getApp spec).client

isRouteLazy :: AS.Route.Route -> Bool
isRouteLazy = fromMaybe True . AS.Route.lazy

createRouteTemplateData :: AppSpec -> AS.Route.Route -> Aeson.Value
createRouteTemplateData spec route =
  object
    [ "name" .= route.name,
      "isLazy" .= isRouteLazy route,
      "isAuthRequired" .= isAuthRequired,
      "import" .= GJI.jsImportToImportJson (Just aliasedImport)
    ]
  where
    isAuthRequired = fromMaybe False targetPage.authRequired

    targetPage = AS.resolveRef spec route.to
    jsImport = GJI.extImportToRelativeSrcImportFromViteExecution targetPage.component
    aliasedImport = applyJsImportAlias (Just targetPage.name) jsImport

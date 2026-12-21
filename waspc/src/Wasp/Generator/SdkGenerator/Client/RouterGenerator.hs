module Wasp.Generator.SdkGenerator.Client.RouterGenerator
  ( genClientRouterApi,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import StrongPath (Dir', File', Path', Rel, Rel', reldir, relfile, (</>))
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common
  ( SdkTemplatesDir,
    genFileCopy,
    mkTmplFdWithData,
  )
import Wasp.Util.Js (makeJsStringLiteral)
import Wasp.Util.WebRouterPath qualified as WebRouterPath

genClientRouterApi :: AppSpec -> Generator [FileDraft]
genClientRouterApi spec =
  sequence
    [ genIndexTs spec,
      genFileCopyInClientRouter [relfile|Link.tsx|],
      genFileCopyInClientRouter [relfile|NavLink.tsx|]
    ]

genIndexTs :: AppSpec -> Generator FileDraft
genIndexTs spec =
  return $
    mkTmplFdWithData
      (clientRouterDirInSdkTemplatesDir </> [relfile|index.ts|])
      tmplData
  where
    tmplData = object ["routes" .= map createRouteTemplateData (AS.getRoutes spec)]

createRouteTemplateData :: AS.Route.Route -> Aeson.Value
createRouteTemplateData route =
  object
    [ "name" .= route.name,
      "urlPath" .= makeJsStringLiteral path,
      "urlParams" .= map mapPathParamToJson urlParams,
      "hasUrlParams" .= (not . null $ urlParams),
      "hasOptionalStaticSegments" .= (not . null $ optionalStaticSegments)
    ]
  where
    path = route.path

    routeSegments = WebRouterPath.getRouteSegments path
    urlParams = [param | WebRouterPath.ParamSegment param <- routeSegments]
    optionalStaticSegments = [segment | (WebRouterPath.StaticSegment (WebRouterPath.OptionalStaticSegment segment)) <- routeSegments]

    mapPathParamToJson :: WebRouterPath.ParamSegment -> Aeson.Value
    mapPathParamToJson (WebRouterPath.RequiredParamSegment paramName) = object ["name" .= makeJsStringLiteral paramName, "isOptional" .= False]
    mapPathParamToJson (WebRouterPath.OptionalParamSegment paramName) = object ["name" .= makeJsStringLiteral paramName, "isOptional" .= True]

clientRouterDirInSdkTemplatesDir :: Path' (Rel SdkTemplatesDir) Dir'
clientRouterDirInSdkTemplatesDir = [reldir|client/router|]

genFileCopyInClientRouter :: Path' Rel' File' -> Generator FileDraft
genFileCopyInClientRouter =
  genFileCopy . (clientRouterDirInSdkTemplatesDir </>)

module Wasp.Generator.SdkGenerator.Client.RouterGenerator
  ( genClientRouterApi,
    getRouteUrlParams,
  )
where

import Data.Aeson (object, (.=))
import qualified Data.Aeson as Aeson
import StrongPath (Dir', File', Path', Rel, Rel', reldir, relfile, (</>))
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.Route as AS.Route
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common
  ( SdkTemplatesDir,
    genFileCopy,
    mkTmplFdWithData,
  )
import Wasp.Util.Js (makeJsStringLiteral)
import qualified Wasp.Util.WebRouterPath as WebRouterPath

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
    path = AS.Route.path route

    routeSegments = WebRouterPath.getRouteSegments path
    urlParams = getRouteUrlParams route
    optionalStaticSegments = [segment | (WebRouterPath.StaticSegment (WebRouterPath.OptionalStaticSegment segment)) <- routeSegments]

    mapPathParamToJson :: (String, Bool) -> Aeson.Value
    mapPathParamToJson (paramName, isOptional) = object ["name" .= makeJsStringLiteral paramName, "isOptional" .= isOptional]

getRouteUrlParams :: AS.Route.Route -> [(String, Bool)]
getRouteUrlParams route =
  mergeDuplicateParams
    [ (paramName param, isOptional param)
    | WebRouterPath.ParamSegment param <- WebRouterPath.getRouteSegments (AS.Route.path route)
    ]
  where
    mergeDuplicateParams = foldl addParam []

    addParam params (name, optional) =
      case break ((== name) . fst) params of
        (_, []) -> params ++ [(name, optional)]
        (before, (_, existingOptional) : after) ->
          before ++ (name, existingOptional && optional) : after

    paramName (WebRouterPath.RequiredParamSegment name _) = name
    paramName (WebRouterPath.OptionalParamSegment name _) = name
    paramName (WebRouterPath.OptionalParamValueSegment name _) = name
    paramName (WebRouterPath.OptionalParamValueAndSegment name _) = name

    isOptional (WebRouterPath.RequiredParamSegment _ _) = False
    isOptional (WebRouterPath.OptionalParamSegment _ _) = True
    isOptional (WebRouterPath.OptionalParamValueSegment _ _) = True
    isOptional (WebRouterPath.OptionalParamValueAndSegment _ _) = True

clientRouterDirInSdkTemplatesDir :: Path' (Rel SdkTemplatesDir) Dir'
clientRouterDirInSdkTemplatesDir = [reldir|client/router|]

genFileCopyInClientRouter :: Path' Rel' File' -> Generator FileDraft
genFileCopyInClientRouter =
  genFileCopy . (clientRouterDirInSdkTemplatesDir </>)

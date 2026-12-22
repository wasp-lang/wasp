-- | The client and the server share their address, so their paths can clash.
module Wasp.AppSpec.Valid.Paths
  ( validateApisDontUseWaspPaths,
    validatePagesDontUseWaspPaths,
    validateApisDontUseWaspAuthRoutes,
    validatePagesDontUseWaspAuthRoutes,
    validatePagesDontUseMcpPath,
    validateApisDontHidePages,
  )
where

import Data.Char (isAlphaNum, toLower)
import Data.List (isPrefixOf, stripPrefix)
import Data.List.Extra (stripSuffix)
import Data.List.Split (splitOn)
import Data.Maybe (isJust)
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Api (Api)
import Wasp.AppSpec.Api qualified as Api
import Wasp.AppSpec.App (App)
import Wasp.AppSpec.App qualified as App
import Wasp.AppSpec.Route (Route)
import Wasp.AppSpec.Route qualified as Route
import Wasp.AppSpec.WaspRoutes (allWaspRoutePaths, getAuthRoutes, mcpPath)
import Wasp.Util.WebRouterPath
  ( ParamSegment (OptionalParamSegment, RequiredParamSegment),
    Segment (ParamSegment, StaticSegment),
    StaticSegment (OptionalStaticSegment, RequiredStaticSegment),
    getRouteSegments,
  )
import Wasp.Valid (ValidationError (..))

validateApisDontUseWaspPaths :: AppSpec -> [ValidationError]
validateApisDontUseWaspPaths spec =
  [ GenericValidationError $
      describeApi api
        ++ " uses a path that belongs to Wasp: "
        ++ waspPath
        ++ ". Please choose a different path."
  | api <- AS.getApis spec,
    waspPath <- allWaspRoutePaths,
    Api.path api `isPathUnder` waspPath
  ]

-- | The server never answers with a page under Wasp's paths, so that a request
-- to a route of Wasp that doesn't exist gets an error.
validatePagesDontUseWaspPaths :: AppSpec -> [ValidationError]
validatePagesDontUseWaspPaths spec =
  [ GenericValidationError $
      describeRoute route
        ++ " uses a path that belongs to Wasp: "
        ++ waspPath
        ++ ". Please choose a different path."
  | route <- AS.getRoutes spec,
    waspPath <- allWaspRoutePaths,
    route.path `isPathUnder` waspPath
  ]

-- | Pages and APIs can share 'Wasp.AppSpec.WaspRoutes.authPath' with Wasp's
-- auth routes, which come first. We only report the pages that nobody could
-- open, like in 'validateApisDontHidePages'.
validatePagesDontUseWaspAuthRoutes :: AppSpec -> App -> [ValidationError]
validatePagesDontUseWaspAuthRoutes spec app =
  [ GenericValidationError $
      describeRoute route
        ++ " is hidden by Wasp's auth route "
        ++ waspRoutePath
        ++ ". Please choose a different path."
  | Just auth <- [App.auth app],
    (Api.GET, waspRoutePath) <- getAuthRoutes auth,
    route <- AS.getRoutes spec,
    waspRoutePath `doesApiPathCoverRoutePath` route.path
  ]

-- | We only report the APIs that nobody could call: an API that shares a path
-- with Wasp's auth routes still works for the other methods and paths.
validateApisDontUseWaspAuthRoutes :: AppSpec -> App -> [ValidationError]
validateApisDontUseWaspAuthRoutes spec app =
  [ GenericValidationError $
      describeApi api
        ++ " is hidden by Wasp's auth route "
        ++ show waspRouteMethod
        ++ " "
        ++ waspRoutePath
        ++ ". Please choose a different path."
  | Just auth <- [App.auth app],
    (waspRouteMethod, waspRoutePath) <- getAuthRoutes auth,
    api <- AS.getApis spec,
    Api.method api `isHandledBy` waspRouteMethod,
    toSegments (Api.path api) == toSegments waspRoutePath
  ]
  where
    -- Express answers HEAD requests with the GET routes.
    isHandledBy apiMethod waspRouteMethod =
      apiMethod == waspRouteMethod || (apiMethod == Api.HEAD && waspRouteMethod == Api.GET)

validatePagesDontUseMcpPath :: AppSpec -> App -> [ValidationError]
validatePagesDontUseMcpPath spec app =
  [ GenericValidationError $
      describeRoute route
        ++ " uses the path where MCP clients connect to your app. Please choose a different path."
  | isJust $ App.mcp app,
    route <- AS.getRoutes spec,
    toSegments route.path == toSegments mcpPath
  ]

-- | We only report the pages that nobody could open. An API can deliberately
-- take some of the paths of a page (e.g. @/tasks/export@ and @/tasks/:id@).
--
-- We don't know about the APIs that users add in @setupFn@.
validateApisDontHidePages :: AppSpec -> [ValidationError]
validateApisDontHidePages spec =
  [ GenericValidationError $
      describeRoute route
        ++ " is hidden by the "
        ++ describeApi api
        ++ ". The client and the server share their address, and APIs come first. Please change one of the paths."
  | route <- AS.getRoutes spec,
    api <- AS.getApis spec,
    Api.method api `elem` [Api.GET, Api.ALL],
    Api.path api `doesApiPathCoverRoutePath` route.path
  ]

describeApi :: Api -> String
describeApi api = "api '" ++ api.name ++ "' (" ++ show (Api.method api) ++ " " ++ Api.path api ++ ")"

describeRoute :: Route -> String
describeRoute route = "route '" ++ route.name ++ "' (" ++ route.path ++ ")"

isPathUnder :: String -> String -> Bool
isPathUnder path parentPath = toSegments parentPath `isPrefixOf` toSegments path

data ApiSegment
  = Literal String
  | AnySegment
  | OneOrMoreSegments
  | ZeroOrMoreSegments

-- | Returns whether every path that matches the page's route also matches the
-- API. We take any other syntax of the API's path literally (e.g.
-- @/:file.json@), so we miss some clashes, but we never report false ones.
doesApiPathCoverRoutePath :: String -> String -> Bool
doesApiPathCoverRoutePath apiPath routePath =
  any (covers apiSegments) (expandOptionalSegments routeSegments)
  where
    apiSegments = parseApiSegment <$> toSegments apiPath
    routeSegments = concatMap getRouteSegments $ toSegments routePath

    covers :: [ApiSegment] -> [Segment] -> Bool
    covers [] [] = True
    covers [ZeroOrMoreSegments] _ = True
    covers [OneOrMoreSegments] (_ : _) = True
    covers (Literal apiValue : apiRest) (StaticSegment (RequiredStaticSegment value) : routeRest) =
      apiValue == value && covers apiRest routeRest
    covers (AnySegment : apiRest) (segment : routeRest) =
      segment /= routeSplat && covers apiRest routeRest
    covers _ _ = False

    routeSplat = ParamSegment $ RequiredParamSegment "*"

    parseApiSegment :: String -> ApiSegment
    parseApiSegment segment
      | Just name <- stripPrefix ":" segment, isPlainName name = AnySegment
      | Just name <- stripPrefix "*" segment, isPlainName name = OneOrMoreSegments
      | Just name <- stripPrefix "{*" segment >>= stripSuffix "}", isPlainName name = ZeroOrMoreSegments
      | otherwise = Literal segment

    isPlainName = all (\char -> isAlphaNum char || char == '_')

-- | E.g. @/tasks/:id?@ is both @/tasks@ and @/tasks/:id@.
expandOptionalSegments :: [Segment] -> [[Segment]]
expandOptionalSegments = map concat . mapM expandSegment
  where
    expandSegment :: Segment -> [[Segment]]
    expandSegment segment = case segment of
      ParamSegment (OptionalParamSegment name) -> [[], [ParamSegment $ RequiredParamSegment name]]
      -- The value still has its @?@.
      StaticSegment (OptionalStaticSegment value) -> [[], [StaticSegment $ RequiredStaticSegment $ init value]]
      _ -> [[segment]]

-- | Express ignores the case and the slashes at the end when it matches a path.
toSegments :: String -> [String]
toSegments = filter (not . null) . splitOn "/" . map toLower

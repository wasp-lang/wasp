-- | The routes of the server that belong to Wasp. They share the app's address
-- with its pages and the user's APIs.
module Wasp.AppSpec.WaspRoutes
  ( authPath,
    getAuthRoutes,
    operationsPath,
    upPath,
    webSocketPath,
    mcpAppPath,
    mcpPath,
    allWaspRoutePaths,
  )
where

import Wasp.AppSpec.Api (HttpMethod (..))
import Wasp.AppSpec.App.Auth (Auth)
import Wasp.AppSpec.App.Auth qualified as Auth

-- | Pages and the user's APIs can share this path with Wasp's auth routes. Only
-- the exact routes in 'getAuthRoutes' belong to Wasp.
authPath :: String
authPath = "/auth"

-- | The routes of Wasp's auth router for the auth methods the app uses. Keep
-- them in sync with the routers in the server's templates and with the
-- provider ids in "Wasp.Generator.AuthProviders".
getAuthRoutes :: Auth -> [(HttpMethod, String)]
getAuthRoutes auth =
  [ (GET, authPath ++ "/me"),
    (POST, authPath ++ "/logout")
  ]
    ++ [(POST, authPath ++ "/exchange-code") | Auth.isExternalAuthEnabled auth]
    ++ [ (POST, providerPath "username" route)
       | Auth.isUsernameAndPasswordAuthEnabled auth,
         route <- ["login", "signup"]
       ]
    ++ [ (POST, providerPath "email" route)
       | Auth.isEmailAuthEnabled auth,
         route <- ["login", "signup", "request-password-reset", "reset-password", "verify-email"]
       ]
    ++ [ (GET, providerPath providerId route)
       | (providerId, isEnabled) <- oAuthProviders,
         isEnabled auth,
         route <- ["login", "callback"]
       ]
  where
    providerPath providerId route = authPath ++ "/" ++ providerId ++ "/" ++ route
    oAuthProviders =
      [ ("google", Auth.isGoogleAuthEnabled),
        ("keycloak", Auth.isKeycloakAuthEnabled),
        ("github", Auth.isGitHubAuthEnabled),
        ("slack", Auth.isSlackAuthEnabled),
        ("discord", Auth.isDiscordAuthEnabled),
        ("microsoft", Auth.isMicrosoftAuthEnabled)
      ]

operationsPath :: String
operationsPath = "/operations"

-- | Since our health check is just a simple liveness check, we use the same
-- name as Rails and Laravel do.
--
-- Health checks (a @/health@ route) are much more complex, so we let users
-- handle it themselves.
upPath :: String
upPath = "/up"

webSocketPath :: String
webSocketPath = "/socket.io"

mcpAppPath :: String
mcpAppPath = "/mcp-app"

-- | Where MCP clients connect. Unlike the other routes, only its exact path
-- belongs to Wasp. Keep it in sync with the default in \@wasp/lib-mcp.
mcpPath :: String
mcpPath = "/mcp"

-- | Wasp owns these paths and everything under them: pages can't use them, and
-- the server answers unknown paths under them with an error, not with a page.
-- 'authPath' isn't one of them, see 'getAuthRoutes'.
allWaspRoutePaths :: [String]
allWaspRoutePaths =
  [ operationsPath,
    upPath,
    webSocketPath,
    mcpAppPath
  ]

-- | The routes of the server that belong to Wasp. They share the app's address
-- with its pages and the user's APIs.
module Wasp.AppSpec.WaspRoutes
  ( authPath,
    operationsPath,
    upPath,
    webSocketPath,
    mcpAppPath,
    mcpPath,
    allWaspRoutePaths,
  )
where

authPath :: String
authPath = "/auth"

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
allWaspRoutePaths :: [String]
allWaspRoutePaths =
  [ authPath,
    operationsPath,
    upPath,
    webSocketPath,
    mcpAppPath
  ]

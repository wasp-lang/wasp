-- | The routes of the server that belong to Wasp. The user's APIs keep the
-- paths they declare, so all of ours start with 'waspApiPath'.
module Wasp.AppSpec.WaspRoutes
  ( waspApiPath,
    authPath,
    operationsPath,
    upPath,
    webSocketPath,
    mcpAppPath,
    mcpPath,
    oldUpPath,
    allWaspRoutePaths,
  )
where

waspApiPath :: String
waspApiPath = "/api"

authPath :: String
authPath = waspApiPath ++ "/auth"

operationsPath :: String
operationsPath = waspApiPath ++ "/operations"

-- | Since our health check is just a simple liveness check, we use the same
-- name as Rails and Laravel do.
--
-- Health checks (a @/health@ route) are much more complex, so we let users
-- handle it themselves.
upPath :: String
upPath = waspApiPath ++ "/up"

webSocketPath :: String
webSocketPath = waspApiPath ++ "/socket.io"

mcpAppPath :: String
mcpAppPath = waspApiPath ++ "/mcp-app"

-- | Where MCP clients connect. It isn't under 'waspApiPath' because people type
-- it. Keep it in sync with the default in \@wasp/lib-mcp.
mcpPath :: String
mcpPath = "/mcp"

-- | Where older Wasp versions had their health check.
oldUpPath :: String
oldUpPath = "/up"

-- | Wasp owns these paths and everything under them.
allWaspRoutePaths :: [String]
allWaspRoutePaths =
  [ authPath,
    operationsPath,
    upPath,
    webSocketPath,
    mcpAppPath
  ]

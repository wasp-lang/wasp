module Wasp.AppSpec.Valid.Mcp
  ( validateMcp,
  )
where

import Data.Char (isAsciiLower, isDigit)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec as AS
import Wasp.AppSpec.App (App)
import qualified Wasp.AppSpec.App as App
import Wasp.AppSpec.App.Mcp (Mcp)
import qualified Wasp.AppSpec.App.Mcp as Mcp
import Wasp.AppSpec.Core.Ref (Ref)
import qualified Wasp.AppSpec.Entity as Entity
import Wasp.AppSpec.Expose.McpTool (McpTool)
import qualified Wasp.AppSpec.Expose.McpTool as McpTool
import qualified Wasp.AppSpec.Operation as AS.Operation
import qualified Wasp.AppSpec.Page as Page
import qualified Wasp.AppSpec.Route as Route
import Wasp.Util (findDuplicateElems, isBlank)
import Wasp.Util.WebRouterPath (pathHasDynamicSegments)
import Wasp.Valid (ValidationError (..))

validateMcp :: AppSpec -> App -> [ValidationError]
validateMcp spec app = case App.mcp app of
  Nothing -> validateNoToolsWhenMcpDisabled exposedTools
  Just mcp ->
    concat
      [ validateAuthEnabled app,
        validateInstructions mcp,
        validateConsentRoute spec mcp,
        validateScopes mcp,
        validateInitialScopes mcp,
        validateRateLimit mcp,
        validateConfirmations spec mcp exposedTools,
        validateToolNames mcp exposedTools,
        concatMap (uncurry (validateTool mcp)) exposedTools,
        validateReservedEntityNames spec
      ]
  where
    exposedTools = AS.getMcpTools spec

validateNoToolsWhenMcpDisabled :: [(AS.Operation.Operation, McpTool)] -> [ValidationError]
validateNoToolsWhenMcpDisabled exposedTools =
  [ GenericValidationError $
      describeOperation operation
        ++ " sets expose.mcp, which requires app.mcp. Add app.mcp to your app, or remove expose.mcp."
  | (operation, _) <- exposedTools
  ]

validateAuthEnabled :: App -> [ValidationError]
validateAuthEnabled app =
  [ GenericValidationError "app.mcp requires app.auth: every MCP tool runs as a logged-in user."
  | isNothing (App.auth app)
  ]

validateInstructions :: Mcp -> [ValidationError]
validateInstructions mcp =
  [ GenericValidationError "app.mcp.instructions can't be empty: tell agents what the app is and which tool to start with."
  | isBlank (Mcp.instructions mcp)
  ]

validateConsentRoute :: AppSpec -> Mcp -> [ValidationError]
validateConsentRoute spec mcp =
  validateLoggedInStaticRoute
    spec
    "app.mcp.consentRoute"
    "it shows the consent form to a logged-in user, and it's the OAuth authorization endpoint"
    (Mcp.consentRoute mcp)

validateConfirmations :: AppSpec -> Mcp -> [(AS.Operation.Operation, McpTool)] -> [ValidationError]
validateConfirmations spec mcp tools =
  validateConfirmRouteRequired mcp tools
    ++ validateConfirmRoute spec mcp

validateConfirmRouteRequired :: Mcp -> [(AS.Operation.Operation, McpTool)] -> [ValidationError]
validateConfirmRouteRequired mcp tools =
  [ GenericValidationError $
      "The MCP tool '"
        ++ AS.Operation.getMcpToolName operation tool
        ++ "' is destructive, so it waits for the user's approval: set app.mcp.confirmRoute (the page with <McpConfirmAction />)."
  | isNothing (Mcp.confirmRoute mcp),
    (operation, tool) <- take 1 destructiveTools
  ]
  where
    destructiveTools = filter (McpTool.isDestructive . snd) tools

validateConfirmRoute :: AppSpec -> Mcp -> [ValidationError]
validateConfirmRoute spec mcp =
  maybe
    []
    (validateLoggedInStaticRoute spec "app.mcp.confirmRoute" "it shows a destructive tool call to the logged-in user who approves it")
    (Mcp.confirmRoute mcp)

validateLoggedInStaticRoute :: AppSpec -> String -> String -> Ref Route.Route -> [ValidationError]
validateLoggedInStaticRoute spec fieldName reason routeRef =
  concat
    [ [ GenericValidationError $
          "The route '"
            ++ Route.name route
            ++ "' ("
            ++ fieldName
            ++ ") must point to a page with authRequired: true, since "
            ++ reason
            ++ "."
      | Page.authRequired page /= Just True
      ],
      [ GenericValidationError $
          "The route '"
            ++ Route.name route
            ++ "' ("
            ++ fieldName
            ++ ") can't have parameters in its path, since Wasp links to it: use a static path like /connect."
      | pathHasDynamicSegments (Route.path route)
      ]
    ]
  where
    route = AS.resolveRef spec routeRef
    page = AS.resolveRef spec (Route.to route)

validateScopes :: Mcp -> [ValidationError]
validateScopes mcp =
  concat
    [ validateScopeNameFormat scopeNames,
      validateUniqueScopeNames scopeNames,
      validateScopeLabels scopes,
      validateScopeImplies scopes scopeNames,
      validateNoScopeCycles scopes scopeNames
    ]
  where
    scopes = Mcp.getScopes mcp
    scopeNames = map Mcp.name scopes

validateScopeNameFormat :: [String] -> [ValidationError]
validateScopeNameFormat scopeNames =
  [ GenericValidationError $
      "The MCP scope name " ++ show name ++ " (app.mcp.scopes) can't be empty or contain spaces, quotes or backslashes."
  | name <- scopeNames,
    not (isValidScopeToken name)
  ]

-- Per OAuth RFC 6749 section 3.3, scope tokens are printable ASCII excluding spaces, quotes, and backslashes.
isValidScopeToken :: String -> Bool
isValidScopeToken [] = False
isValidScopeToken token = all isAllowedChar token
  where
    isAllowedChar c = c >= '!' && c <= '~' && c /= '"' && c /= '\\'

validateUniqueScopeNames :: [String] -> [ValidationError]
validateUniqueScopeNames scopeNames =
  [ GenericValidationError $
      "The MCP scope '" ++ duplicate ++ "' is declared more than once in app.mcp.scopes."
  | duplicate <- findDuplicateElems scopeNames
  ]

validateScopeLabels :: [Mcp.McpScope] -> [ValidationError]
validateScopeLabels scopes =
  [ GenericValidationError $
      "The MCP scope '" ++ Mcp.name scope ++ "' needs a label: it's what the consent screen shows."
  | scope <- scopes,
    isBlank (Mcp.label scope)
  ]

validateScopeImplies :: [Mcp.McpScope] -> [String] -> [ValidationError]
validateScopeImplies scopes scopeNames =
  [ GenericValidationError $
      "The MCP scope '" ++ Mcp.name scope ++ "' implies '" ++ implied ++ "', which isn't declared in app.mcp.scopes."
  | scope <- scopes,
    implied <- fromMaybe [] (Mcp.implies scope),
    implied `notElem` scopeNames
  ]

validateNoScopeCycles :: [Mcp.McpScope] -> [String] -> [ValidationError]
validateNoScopeCycles scopes scopeNames =
  [ GenericValidationError $
      "The MCP scope '" ++ name ++ "' implies itself through `implies`. Scopes can't imply each other in a cycle."
  | name <- scopeNames,
    name `Set.member` reachableScopes name
  ]
  where
    directlyImplied name = concat [fromMaybe [] (Mcp.implies scope) | scope <- scopes, Mcp.name scope == name]
    reachableScopes name = visit Set.empty (directlyImplied name)
      where
        visit seen [] = seen
        visit seen (next : rest)
          | next `Set.member` seen = visit seen rest
          | otherwise = visit (Set.insert next seen) (directlyImplied next ++ rest)

validateInitialScopes :: Mcp -> [ValidationError]
validateInitialScopes mcp = case Mcp.initialScopes mcp of
  Nothing -> []
  Just [] ->
    [ GenericValidationError
        "app.mcp.initialScopes can't be empty: agents need at least one scope to connect. Leave it out to request every scope."
    ]
  Just initial ->
    [ GenericValidationError $
        "app.mcp.initialScopes has '" ++ name ++ "', which isn't declared in app.mcp.scopes."
    | name <- initial,
      name `notElem` declaredScopeNames
    ]
  where
    declaredScopeNames = map Mcp.name (Mcp.getScopes mcp)

validateRateLimit :: Mcp -> [ValidationError]
validateRateLimit mcp =
  [ GenericValidationError $ "app.mcp.rateLimit." ++ field ++ " must be a positive whole number."
  | Just (Mcp.RateLimitEnabled maxRequests windowSeconds) <- [Mcp.rateLimit mcp],
    (field, Just value) <- [("maxRequests", maxRequests), ("windowSeconds", windowSeconds)],
    value < 1
  ]

validateToolNames :: Mcp -> [(AS.Operation.Operation, McpTool)] -> [ValidationError]
validateToolNames mcp tools =
  concat
    [ validateToolNameFormat tools,
      validateUniqueToolNames toolNames,
      validateWhoamiToolNameCollision mcp toolNames
    ]
  where
    toolNames = map (uncurry AS.Operation.getMcpToolName) tools

validateToolNameFormat :: [(AS.Operation.Operation, McpTool)] -> [ValidationError]
validateToolNameFormat tools =
  [ GenericValidationError $
      "MCP tool name '"
        ++ toolName
        ++ "' ("
        ++ describeOperation operation
        ++ ") must start with a lowercase letter, contain only lowercase letters, digits, or underscores, and be at most 64 characters long (e.g. list_tasks)."
  | (operation, tool) <- tools,
    let toolName = AS.Operation.getMcpToolName operation tool,
    not (isValidMcpToolName toolName)
  ]

isValidMcpToolName :: String -> Bool
isValidMcpToolName [] = False
isValidMcpToolName toolName@(firstChar : restChars) =
  length toolName <= maxToolNameLength
    && isAsciiLower firstChar
    && all isAllowedChar restChars
  where
    maxToolNameLength = 64
    isAllowedChar c = isAsciiLower c || isDigit c || c == '_'

validateUniqueToolNames :: [String] -> [ValidationError]
validateUniqueToolNames toolNames =
  [ GenericValidationError $
      "More than one operation is exposed as the MCP tool '" ++ duplicate ++ "'. Tool names must be unique."
  | duplicate <- findDuplicateElems toolNames
  ]

validateWhoamiToolNameCollision :: Mcp -> [String] -> [ValidationError]
validateWhoamiToolNameCollision mcp toolNames =
  [ GenericValidationError
      "The MCP tool name 'whoami' is taken by the built-in tool. Rename your tool, or disable the built-in tool with app.mcp.whoamiTool: false."
  | Mcp.isWhoamiToolEnabled mcp,
    "whoami" `elem` toolNames
  ]

validateTool :: Mcp -> AS.Operation.Operation -> McpTool -> [ValidationError]
validateTool mcp operation tool =
  concat
    [ validateToolAuth operation,
      validateToolDescription operation tool,
      validateToolScope mcp operation tool,
      validateToolDestructive operation tool,
      validateToolInsufficientScope operation tool
    ]

validateToolAuth :: AS.Operation.Operation -> [ValidationError]
validateToolAuth operation =
  [ GenericValidationError $
      describeOperation operation
        ++ " sets expose.mcp but has auth: false. MCP tools always run as a logged-in user, so remove auth: false."
  | AS.Operation.getAuth operation == Just False
  ]

validateToolDescription :: AS.Operation.Operation -> McpTool -> [ValidationError]
validateToolDescription operation tool =
  [ GenericValidationError $
      "The MCP tool '" ++ toolName ++ "' needs a description written for agents: what it does, what it returns, and which tool to use next."
  | isBlank (McpTool.description tool)
  ]
  where
    toolName = AS.Operation.getMcpToolName operation tool

validateToolScope :: Mcp -> AS.Operation.Operation -> McpTool -> [ValidationError]
validateToolScope mcp operation tool =
  [ GenericValidationError $
      "The MCP tool '"
        ++ toolName
        ++ "' needs the scope '"
        ++ scopeName
        ++ "', which isn't declared in app.mcp.scopes."
  | Just scopeName <- [McpTool.scope tool],
    scopeName `notElem` declaredScopeNames
  ]
  where
    toolName = AS.Operation.getMcpToolName operation tool
    declaredScopeNames = map Mcp.name (Mcp.getScopes mcp)

validateToolDestructive :: AS.Operation.Operation -> McpTool -> [ValidationError]
validateToolDestructive operation tool =
  [ GenericValidationError $
      describeOperation operation
        ++ " sets expose.mcp.destructive, but queries are read-only. Make it an action if it changes data."
  | AS.Operation.isQuery operation,
    McpTool.isDestructive tool
  ]

validateToolInsufficientScope :: AS.Operation.Operation -> McpTool -> [ValidationError]
validateToolInsufficientScope operation tool =
  [ GenericValidationError $
      "The MCP tool '"
        ++ toolName
        ++ "' sets insufficientScope, which only applies to a tool with a scope. Set expose.mcp.scope, or remove insufficientScope."
  | isJust (McpTool.insufficientScope tool),
    isNothing (McpTool.scope tool)
  ]
  where
    toolName = AS.Operation.getMcpToolName operation tool

validateReservedEntityNames :: AppSpec -> [ValidationError]
validateReservedEntityNames spec =
  [ GenericValidationError $
      "The entity name '" ++ name ++ "' is reserved: Wasp adds an entity with this name for app.mcp. Rename your entity."
  | name <- Mcp.mcpEntityNames,
    name `elem` existingEntityNames
  ]
  where
    existingEntityNames = map Entity.getName (AS.getEntities spec)

describeOperation :: AS.Operation.Operation -> String
describeOperation operation =
  (if AS.Operation.isQuery operation then "The query '" else "The action '")
    ++ AS.Operation.getName operation
    ++ "'"

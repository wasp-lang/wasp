module Wasp.AppSpec.Valid.Mcp
  ( validateMcp,
  )
where

import Data.Char (isAsciiLower, isDigit)
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as Set
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App (App)
import Wasp.AppSpec.App qualified as App
import Wasp.AppSpec.App.Mcp (Mcp)
import Wasp.AppSpec.App.Mcp qualified as Mcp
import Wasp.AppSpec.Core.Ref (Ref)
import Wasp.AppSpec.Entity qualified as Entity
import Wasp.AppSpec.Expose.McpTool (McpTool)
import Wasp.AppSpec.Expose.McpTool qualified as McpTool
import Wasp.AppSpec.Operation qualified as AS.Operation
import Wasp.AppSpec.Page qualified as Page
import Wasp.AppSpec.Route qualified as Route
import Wasp.Util (findDuplicateElems, isBlank)
import Wasp.Util.TextStyle (styleCode, styleLiteral, styleUserProvidedValue)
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
        ++ " sets "
        ++ styleLiteral "expose.mcp"
        ++ ", which requires "
        ++ styleLiteral "app.mcp"
        ++ ". Add "
        ++ styleLiteral "app.mcp"
        ++ " to your app, or remove "
        ++ styleLiteral "expose.mcp"
        ++ "."
  | (operation, _) <- exposedTools
  ]

validateAuthEnabled :: App -> [ValidationError]
validateAuthEnabled app =
  [ GenericValidationError $ styleLiteral "app.mcp" ++ " requires " ++ styleLiteral "app.auth" ++ ": every MCP tool runs as a logged-in user."
  | isNothing (App.auth app)
  ]

validateInstructions :: Mcp -> [ValidationError]
validateInstructions mcp =
  [ GenericValidationError $ styleLiteral "app.mcp.instructions" ++ " can't be empty: tell agents what the app is and which tool to start with."
  | isBlank (Mcp.instructions mcp)
  ]

validateConsentRoute :: AppSpec -> Mcp -> [ValidationError]
validateConsentRoute spec mcp =
  validateLoggedInStaticRoute
    spec
    "app.mcp.consentRoute"
    "it shows the consent form to a logged-in user, and it's the OAuth authorization endpoint"
    "/connect"
    (Mcp.consentRoute mcp)

validateConfirmations :: AppSpec -> Mcp -> [(AS.Operation.Operation, McpTool)] -> [ValidationError]
validateConfirmations spec mcp tools =
  validateConfirmRouteRequired mcp tools
    ++ validateConfirmRoute spec mcp

validateConfirmRouteRequired :: Mcp -> [(AS.Operation.Operation, McpTool)] -> [ValidationError]
validateConfirmRouteRequired mcp tools =
  [ GenericValidationError $
      describeTool (AS.Operation.getMcpToolName operation tool)
        ++ " is destructive, so it waits for the user's approval: set "
        ++ styleLiteral "app.mcp.confirmRoute"
        ++ " (the page with "
        ++ styleCode "<McpConfirmAction />"
        ++ ")."
  | isNothing (Mcp.confirmRoute mcp),
    (operation, tool) <- take 1 destructiveTools
  ]
  where
    destructiveTools = filter (McpTool.isDestructive . snd) tools

validateConfirmRoute :: AppSpec -> Mcp -> [ValidationError]
validateConfirmRoute spec mcp =
  maybe
    []
    (validateLoggedInStaticRoute spec "app.mcp.confirmRoute" "it shows a destructive tool call to the logged-in user who approves it" "/mcp/confirm")
    (Mcp.confirmRoute mcp)

validateLoggedInStaticRoute :: AppSpec -> String -> String -> String -> Ref Route.Route -> [ValidationError]
validateLoggedInStaticRoute spec fieldName reason examplePath routeRef =
  concat
    [ [ GenericValidationError $
          "The route "
            ++ styleUserProvidedValue (Route.name route)
            ++ " ("
            ++ styleLiteral fieldName
            ++ ") must point to a page with "
            ++ styleCode "authRequired: true"
            ++ ", since "
            ++ reason
            ++ "."
      | Page.authRequired page /= Just True
      ],
      [ GenericValidationError $
          "The route "
            ++ styleUserProvidedValue (Route.name route)
            ++ " ("
            ++ styleLiteral fieldName
            ++ ") can't have parameters in its path, since Wasp links to it: use a static path like "
            ++ styleUserProvidedValue examplePath
            ++ "."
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
  [ GenericValidationError $ describeInvalidScopeName name
  | name <- scopeNames,
    not (isValidScopeToken name)
  ]
  where
    describeInvalidScopeName name
      | isBlank name = "An MCP scope name (" ++ styleLiteral "app.mcp.scopes" ++ ") can't be empty. It " ++ scopeNameRule
      | otherwise = "The MCP scope name " ++ styleUserProvidedValue name ++ " (" ++ styleLiteral "app.mcp.scopes" ++ ") " ++ scopeNameRule
    scopeNameRule = "must be printable ASCII without spaces, quotes, or backslashes."

-- Per OAuth RFC 6749 section 3.3, scope tokens are printable ASCII excluding spaces, quotes, and backslashes.
isValidScopeToken :: String -> Bool
isValidScopeToken [] = False
isValidScopeToken token = all isAllowedChar token
  where
    isAllowedChar c = c >= '!' && c <= '~' && c /= '"' && c /= '\\'

validateUniqueScopeNames :: [String] -> [ValidationError]
validateUniqueScopeNames scopeNames =
  [ GenericValidationError $
      "The MCP scope " ++ styleUserProvidedValue duplicate ++ " is declared more than once in " ++ styleLiteral "app.mcp.scopes" ++ "."
  | duplicate <- findDuplicateElems $ filter (not . isBlank) scopeNames
  ]

validateScopeLabels :: [Mcp.McpScope] -> [ValidationError]
validateScopeLabels scopes =
  [ GenericValidationError $
      "The MCP scope " ++ styleUserProvidedValue (Mcp.name scope) ++ " needs a label: it's what the consent screen shows."
  | scope <- scopes,
    not (isBlank (Mcp.name scope)),
    isBlank (Mcp.label scope)
  ]

validateScopeImplies :: [Mcp.McpScope] -> [String] -> [ValidationError]
validateScopeImplies scopes scopeNames =
  [ GenericValidationError $
      "The MCP scope " ++ styleUserProvidedValue (Mcp.name scope) ++ " implies " ++ describeReferencedScope implied ++ ", which isn't declared in " ++ styleLiteral "app.mcp.scopes" ++ "."
  | scope <- scopes,
    not (isBlank (Mcp.name scope)),
    implied <- fromMaybe [] (Mcp.implies scope),
    implied `notElem` scopeNames
  ]

validateNoScopeCycles :: [Mcp.McpScope] -> [String] -> [ValidationError]
validateNoScopeCycles scopes scopeNames =
  [ GenericValidationError $
      "The MCP scope " ++ styleUserProvidedValue name ++ " implies itself through " ++ styleLiteral "implies" ++ ". Scopes can't imply each other in a cycle."
  | name <- scopeNames,
    not (isBlank name),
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
    [ GenericValidationError $
        styleLiteral "app.mcp.initialScopes" ++ " can't be empty: agents need at least one scope to connect. Leave it out to request every scope."
    ]
  Just initial ->
    [ GenericValidationError $
        styleLiteral "app.mcp.initialScopes" ++ " has " ++ describeReferencedScope name ++ ", which isn't declared in " ++ styleLiteral "app.mcp.scopes" ++ "."
    | name <- initial,
      name `notElem` declaredScopeNames
    ]
  where
    declaredScopeNames = map Mcp.name (Mcp.getScopes mcp)

validateRateLimit :: Mcp -> [ValidationError]
validateRateLimit mcp =
  [ GenericValidationError $ styleLiteral ("app.mcp.rateLimit." ++ field) ++ " must be a positive whole number."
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
  [ GenericValidationError $ describeInvalidToolName operation toolName
  | (operation, tool) <- tools,
    let toolName = AS.Operation.getMcpToolName operation tool,
    not (isValidMcpToolName toolName)
  ]
  where
    describeInvalidToolName operation toolName
      | isBlank toolName = "The MCP tool name (" ++ describeOperation operation ++ ") can't be empty. It " ++ toolNameRule
      | otherwise =
          "The MCP tool name "
            ++ styleUserProvidedValue toolName
            ++ " ("
            ++ describeOperation operation
            ++ ") "
            ++ toolNameRule
    toolNameRule =
      "must start with a lowercase letter, contain only lowercase letters, digits, or underscores, and be at most 64 characters long (e.g. "
        ++ styleUserProvidedValue "list_tasks"
        ++ ")."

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
      "More than one operation is exposed as the MCP tool " ++ styleUserProvidedValue duplicate ++ ". Tool names must be unique."
  | duplicate <- findDuplicateElems $ filter (not . isBlank) toolNames
  ]

validateWhoamiToolNameCollision :: Mcp -> [String] -> [ValidationError]
validateWhoamiToolNameCollision mcp toolNames =
  [ GenericValidationError $
      "The MCP tool name "
        ++ styleUserProvidedValue "whoami"
        ++ " is taken by the built-in tool. Rename your tool, or disable the built-in tool with "
        ++ styleCode "app.mcp.whoamiTool: false"
        ++ "."
  | Mcp.isWhoamiToolEnabled mcp,
    "whoami" `elem` toolNames
  ]

validateTool :: Mcp -> AS.Operation.Operation -> McpTool -> [ValidationError]
validateTool mcp operation tool =
  concat
    [ validateToolAuth operation,
      validateToolDescription operation tool,
      validateToolScope mcp operation tool,
      validateToolDestructive operation tool
    ]

validateToolAuth :: AS.Operation.Operation -> [ValidationError]
validateToolAuth operation =
  [ GenericValidationError $
      describeOperation operation
        ++ " sets "
        ++ styleLiteral "expose.mcp"
        ++ " but has "
        ++ styleCode "auth: false"
        ++ ". MCP tools always run as a logged-in user, so remove "
        ++ styleCode "auth: false"
        ++ "."
  | AS.Operation.getAuth operation == Just False
  ]

validateToolDescription :: AS.Operation.Operation -> McpTool -> [ValidationError]
validateToolDescription operation tool =
  [ GenericValidationError $
      "The MCP tool " ++ styleUserProvidedValue toolName ++ " needs a description written for agents: what it does, what it returns, and which tool to use next."
  | not (isBlank toolName),
    isBlank (McpTool.description tool)
  ]
  where
    toolName = AS.Operation.getMcpToolName operation tool

validateToolScope :: Mcp -> AS.Operation.Operation -> McpTool -> [ValidationError]
validateToolScope mcp operation tool =
  [ GenericValidationError $
      "The MCP tool "
        ++ styleUserProvidedValue toolName
        ++ " needs "
        ++ describeReferencedScope scopeName
        ++ ", which isn't declared in "
        ++ styleLiteral "app.mcp.scopes"
        ++ "."
  | not (isBlank toolName),
    Just scopeName <- [McpTool.scope tool],
    scopeName `notElem` declaredScopeNames
  ]
  where
    toolName = AS.Operation.getMcpToolName operation tool
    declaredScopeNames = map Mcp.name (Mcp.getScopes mcp)

validateToolDestructive :: AS.Operation.Operation -> McpTool -> [ValidationError]
validateToolDestructive operation tool =
  [ GenericValidationError $
      describeOperation operation
        ++ " sets "
        ++ styleLiteral "expose.mcp.destructive"
        ++ ", but queries are read-only. Make it an action if it changes data."
  | AS.Operation.isQuery operation,
    McpTool.isDestructive tool
  ]

validateReservedEntityNames :: AppSpec -> [ValidationError]
validateReservedEntityNames spec =
  [ GenericValidationError $
      "The entity name " ++ styleUserProvidedValue name ++ " is reserved: Wasp adds an entity with this name for " ++ styleLiteral "app.mcp" ++ ". Rename your entity."
  | name <- Mcp.mcpEntityNames,
    name `elem` existingEntityNames
  ]
  where
    existingEntityNames = map Entity.getName (AS.getEntities spec)

describeOperation :: AS.Operation.Operation -> String
describeOperation operation =
  (if AS.Operation.isQuery operation then "The query " else "The action ")
    ++ styleUserProvidedValue (AS.Operation.getName operation)

describeTool :: String -> String
describeTool toolName
  | isBlank toolName = "An MCP tool with an empty name"
  | otherwise = "The MCP tool " ++ styleUserProvidedValue toolName

-- | Names a scope that something refers to. An empty name is said in words,
-- because empty quotes are easy to miss.
describeReferencedScope :: String -> String
describeReferencedScope scopeName
  | isBlank scopeName = "a scope with an empty name"
  | otherwise = "the scope " ++ styleUserProvidedValue scopeName

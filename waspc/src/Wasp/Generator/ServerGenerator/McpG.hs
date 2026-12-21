module Wasp.Generator.ServerGenerator.McpG
  ( genMcp,
    mcpAppRouteInRootRouter,
    mcpSecretEnvVarName,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Text qualified as Aeson.Text
import Data.Maybe (fromMaybe)
import StrongPath (Dir, Path, Posix, Rel, reldirP, relfile)
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Mcp qualified as AS.Mcp
import Wasp.AppSpec.Expose.McpTool qualified as AS.McpTool
import Wasp.AppSpec.Operation qualified as AS.Operation
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.JsImport (jsImportToImportJson)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.ServerGenerator.Common qualified as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToAliasedImportJson)
import Wasp.JsImport
  ( JsImportName (JsImportField),
    JsImportPath (RawImportName),
    applyJsImportAlias,
    makeValueJsImport,
  )
import Wasp.Util.Js (makeJsStringLiteral)

mcpAppRouteInRootRouter :: String
mcpAppRouteInRootRouter = "mcp-app"

mcpSecretEnvVarName :: String
mcpSecretEnvVarName = "MCP_SECRET"

genMcp :: AppSpec -> Generator [FileDraft]
genMcp spec = case AS.App.mcp (getApp spec) of
  Nothing -> return []
  Just mcp ->
    return
      [ genMcpIndex spec mcp,
        C.mkSrcTmplFd [relfile|mcp/router.ts|],
        C.mkSrcTmplFd [relfile|mcp/store.ts|]
      ]

genMcpIndex :: AppSpec -> AS.Mcp.Mcp -> FileDraft
genMcpIndex spec mcp =
  C.mkTmplFdWithData
    (C.asTmplFile [relfile|src/mcp/index.ts|])
    (Just tmplData)
  where
    app = getApp spec
    tmplData =
      object
        [ "tools" .= map toolData (AS.getMcpTools spec),
          "scopes" .= map scopeData (AS.Mcp.getScopes mcp),
          "initialScopesJson" .= (Aeson.Text.encodeToLazyText <$> AS.Mcp.initialScopes mcp),
          "insufficientScopeJson" .= (Aeson.Text.encodeToLazyText <$> AS.Mcp.insufficientScope mcp),
          "appName" .= makeJsStringLiteral (AS.App.name app),
          "appTitle" .= makeJsStringLiteral (AS.App.title app),
          "instructions" .= makeJsStringLiteral (AS.Mcp.instructions mcp),
          "whoamiTool" .= AS.Mcp.isWhoamiToolEnabled mcp,
          "consentPath" .= makeJsStringLiteral (AS.Route.path consentRoute),
          "confirmPath" .= (makeJsStringLiteral . AS.Route.path . AS.resolveRef spec <$> AS.Mcp.confirmRoute mcp),
          "rateLimitJson" .= (Aeson.Text.encodeToLazyText . rateLimitToJson <$> AS.Mcp.rateLimit mcp),
          "mcpSecretEnvVarName" .= mcpSecretEnvVarName
        ]

    consentRoute = AS.resolveRef spec (AS.Mcp.consentRoute mcp)

scopeData :: AS.Mcp.McpScope -> Aeson.Value
scopeData scope =
  object
    [ "name" .= makeJsStringLiteral (AS.Mcp.name scope),
      "label" .= makeJsStringLiteral (AS.Mcp.label scope),
      "description" .= (makeJsStringLiteral <$> AS.Mcp.description scope),
      "impliesJson" .= (Aeson.Text.encodeToLazyText <$> AS.Mcp.implies scope)
    ]

toolData :: (AS.Operation.Operation, AS.McpTool.McpTool) -> Aeson.Value
toolData (operation, tool) =
  object
    [ "operation" .= operationImport,
      "name" .= makeJsStringLiteral (AS.Operation.getMcpToolName operation tool),
      "title" .= (makeJsStringLiteral <$> AS.McpTool.title tool),
      "scope" .= (makeJsStringLiteral <$> AS.McpTool.scope tool),
      "insufficientScopeJson" .= (Aeson.Text.encodeToLazyText <$> AS.McpTool.insufficientScope tool),
      "description" .= makeJsStringLiteral (AS.McpTool.description tool),
      "input" .= schemaImport "Input" (Just $ AS.McpTool.input tool),
      "output" .= schemaImport "Output" (AS.McpTool.output tool),
      "readOnly" .= AS.Operation.isQuery operation,
      "idempotent" .= fromMaybe False (AS.McpTool.idempotent tool),
      "openWorld" .= fromMaybe False (AS.McpTool.openWorld tool),
      "destructive" .= AS.McpTool.isDestructive tool,
      "describe" .= schemaImport "Describe" (AS.McpTool.getDescribe tool)
    ]
  where
    operationName = AS.Operation.getName operation
    operationImport =
      jsImportToImportJson . Just $
        applyJsImportAlias
          (Just $ "_waspMcpOperation_" ++ operationName)
          (makeValueJsImport (RawImportName "wasp/server/operations") (JsImportField operationName))
    schemaImport suffix =
      extImportToAliasedImportJson ("_waspMcp" ++ suffix ++ "_" ++ operationName) relPathFromMcpDirToSrcDir

rateLimitToJson :: AS.Mcp.McpRateLimit -> Aeson.Value
rateLimitToJson AS.Mcp.RateLimitDisabled = Aeson.Bool False
rateLimitToJson (AS.Mcp.RateLimitEnabled maxRequests windowSeconds) =
  object $
    ["maxRequests" .= maxRequestsValue | Just maxRequestsValue <- [maxRequests]]
      ++ ["windowSeconds" .= windowSecondsValue | Just windowSecondsValue <- [windowSeconds]]

relPathFromMcpDirToSrcDir :: Path Posix (Rel ()) (Dir C.ServerSrcDir)
relPathFromMcpDirToSrcDir = [reldirP|..|]

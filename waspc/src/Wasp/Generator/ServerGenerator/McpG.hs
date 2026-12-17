module Wasp.Generator.ServerGenerator.McpG
  ( genMcp,
    mcpAppRouteInRootRouter,
    mcpSecretEnvVarName,
  )
where

import Data.Aeson (object, (.=))
import qualified Data.Aeson as Aeson
import Data.Maybe (fromMaybe)
import StrongPath (Dir, Path, Posix, Rel, reldirP, relfile)
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Mcp as AS.Mcp
import qualified Wasp.AppSpec.Expose as AS.Expose
import qualified Wasp.AppSpec.Operation as AS.Operation
import qualified Wasp.AppSpec.Route as AS.Route
import Wasp.AppSpec.Valid (getApp, isAuthEnabled)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import qualified Wasp.Generator.ServerGenerator.Common as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToAliasedImportJson)
import Wasp.Util.Js (makeJsStringLiteral)

mcpAppRouteInRootRouter :: String
mcpAppRouteInRootRouter = "mcp-app"

mcpSecretEnvVarName :: String
mcpSecretEnvVarName = "MCP_SECRET"

genMcp :: AppSpec -> Generator [FileDraft]
genMcp spec = case AS.App.mcp (getApp spec) of
  Just mcp
    | isAuthEnabled spec ->
        return
          [ genMcpIndex spec mcp,
            C.mkSrcTmplFd [relfile|mcp/router.ts|],
            C.mkSrcTmplFd [relfile|mcp/store.ts|]
          ]
  _ -> return []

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
          "appNameLiteral" .= makeJsStringLiteral (AS.App.name app),
          "appTitleLiteral" .= makeJsStringLiteral (AS.App.title app),
          "instructionsLiteral" .= makeJsStringLiteral (AS.Mcp.instructions mcp),
          "enableWhoamiTool" .= AS.Mcp.isWhoamiToolEnabled mcp,
          "consentPathLiteral" .= makeJsStringLiteral (AS.Route.path consentRoute),
          "mcpSecretEnvVarName" .= mcpSecretEnvVarName
        ]

    consentRoute = AS.resolveRef spec (AS.Mcp.consentRoute mcp)

toolData :: (AS.Operation.Operation, AS.Expose.McpTool) -> Aeson.Value
toolData (operation, tool) =
  object
    [ "operationName" .= operationName,
      "operationAlias" .= ("_waspMcpOperation_" ++ operationName),
      "nameLiteral" .= makeJsStringLiteral (AS.Operation.getMcpToolName operation tool),
      "titleLiteral" .= (makeJsStringLiteral <$> AS.Expose.title tool),
      "descriptionLiteral" .= makeJsStringLiteral (AS.Expose.description tool),
      "input" .= schemaImport "Input" (Just $ AS.Expose.input tool),
      "output" .= schemaImport "Output" (AS.Expose.output tool),
      "readOnly" .= AS.Operation.isQuery operation,
      "idempotent" .= fromMaybe False (AS.Expose.idempotent tool),
      "openWorld" .= fromMaybe False (AS.Expose.openWorld tool)
    ]
  where
    operationName = AS.Operation.getName operation
    schemaImport suffix =
      extImportToAliasedImportJson ("_waspMcp" ++ suffix ++ "_" ++ operationName) relPathFromMcpDirToSrcDir

relPathFromMcpDirToSrcDir :: Path Posix (Rel ()) (Dir C.ServerSrcDir)
relPathFromMcpDirToSrcDir = [reldirP|..|]

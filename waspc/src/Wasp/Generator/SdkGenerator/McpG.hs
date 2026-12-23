module Wasp.Generator.SdkGenerator.McpG
  ( genMcp,
    mcpFeature,
  )
where

import Data.Aeson (object, (.=))
import StrongPath (relfile)
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.Expose.McpTool qualified as AS.McpTool
import Wasp.AppSpec.Valid (getApp, isMcpEnabled)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.OptionalFeature.Common (OptionalFeature (..))
import Wasp.Generator.SdkGenerator.Common (genFileCopy, mkTmplFdWithData)
import Wasp.Generator.ServerGenerator.McpG (mcpAppRouteInRootRouter)
import Wasp.NpmPackageNames (waspMcpNpmPackageName)
import Wasp.Util.Js (makeJsStringLiteral)

genMcp :: AppSpec -> Generator [FileDraft]
genMcp spec
  | not (isMcpEnabled spec) = return []
  | otherwise =
      sequence
        [ genFileCopy [relfile|server/mcp/index.ts|],
          return $
            mkTmplFdWithData
              [relfile|client/mcp/index.ts|]
              ( object
                  [ "mcpAppRouteInRootRouter" .= mcpAppRouteInRootRouter,
                    "appTitle" .= makeJsStringLiteral (AS.App.title app),
                    "hasDestructiveTools" .= any (AS.McpTool.isDestructive . snd) (AS.getMcpTools spec)
                  ]
              )
        ]
  where
    app = getApp spec

mcpFeature :: OptionalFeature
mcpFeature =
  OptionalFeature
    { description = "the MCP server",
      isFeatureUsed = isMcpEnabled,
      dependencies = [waspMcpNpmPackageName],
      devDependencies = []
    }

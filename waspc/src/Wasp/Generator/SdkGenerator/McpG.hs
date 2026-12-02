-- | The SDK's MCP modules (experimental): `wasp/server/mcp` (the
-- `context.mcp` type) and `wasp/client/mcp` (the consent and
-- connections components).
module Wasp.Generator.SdkGenerator.McpG
  ( genMcp,
  )
where

import Data.Aeson (object, (.=))
import StrongPath (relfile)
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec.App as AS.App
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common (genFileCopy, mkTmplFdWithData)
import Wasp.Generator.ServerGenerator.McpG (mcpAppRouteInRootRouter)

genMcp :: AppSpec -> Generator [FileDraft]
genMcp spec = case AS.App.mcp (getApp spec) of
  Nothing -> return []
  Just _ ->
    sequence
      [ genFileCopy [relfile|server/mcp/index.ts|],
        return $
          mkTmplFdWithData
            [relfile|client/mcp/index.ts|]
            (object ["mcpAppRouteInRootRouter" .= mcpAppRouteInRootRouter])
      ]

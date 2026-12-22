module Wasp.Generator.SdkGenerator.McpG
  ( genMcp,
  )
where

import Data.Aeson (object, (.=))
import StrongPath (relfile)
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.Expose.McpTool qualified as AS.McpTool
import Wasp.AppSpec.Valid (getApp, isMcpEnabled)
import Wasp.AppSpec.WaspRoutes qualified as WaspRoutes
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common (genFileCopy, mkTmplFdWithData)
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
                  [ "mcpAppPath" .= WaspRoutes.mcpAppPath,
                    "appTitle" .= makeJsStringLiteral (AS.App.title app),
                    "hasDestructiveTools" .= any (AS.McpTool.isDestructive . snd) (AS.getMcpTools spec)
                  ]
              )
        ]
  where
    app = getApp spec

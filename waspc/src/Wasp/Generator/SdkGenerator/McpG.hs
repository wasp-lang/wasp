module Wasp.Generator.SdkGenerator.McpG
  ( genMcp,
  )
where

import Data.Aeson (object, (.=))
import StrongPath (relfile)
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.Expose as AS.Expose
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common (genFileCopy, mkTmplFdWithData)
import Wasp.Generator.ServerGenerator.McpG (mcpAppRouteInRootRouter)
import Wasp.Util.Js (makeJsStringLiteral)

genMcp :: AppSpec -> Generator [FileDraft]
genMcp spec = case AS.App.mcp app of
  Nothing -> return []
  Just _ ->
    sequence
      [ genFileCopy [relfile|server/mcp/index.ts|],
        return $
          mkTmplFdWithData
            [relfile|client/mcp/index.ts|]
            ( object
                [ "mcpAppRouteInRootRouter" .= mcpAppRouteInRootRouter,
                  "appTitleLiteral" .= makeJsStringLiteral (AS.App.title app),
                  "hasDestructiveTools" .= any (AS.Expose.isDestructive . snd) (AS.getMcpTools spec)
                ]
            )
      ]
  where
    app = getApp spec

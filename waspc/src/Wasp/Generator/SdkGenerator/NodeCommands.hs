module Wasp.Generator.SdkGenerator.NodeCommands
  ( compileSdk,
    copySdkAssets,
  )
where

import Wasp.Generator.NodeCommand (NodeCommand (..))
import Wasp.Generator.SdkGenerator.Common (SdkRootDir)

-- | Unlike plain `tsc`, `tsc --build` checks the build info from the previous
-- compilation and exits early when none of the SDK's files changed, which
-- makes recompiling an unchanged SDK nearly instant.
--
-- On TypeScript 6, `tsc --build` doesn't notice changes in `node_modules`
-- (e.g. a regenerated Prisma client), so the SDK is only type-checked against
-- them the next time one of its files changes. TypeScript 7 checks them too:
-- https://github.com/wasp-lang/wasp/issues/5514
compileSdk :: NodeCommand SdkRootDir
compileSdk = NodeCommand "tsc" ["--build"]

copySdkAssets :: NodeCommand SdkRootDir
copySdkAssets = NodeCommand "node" ["./scripts/copy-assets.js"]

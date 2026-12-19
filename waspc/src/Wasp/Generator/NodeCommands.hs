module Wasp.Generator.NodeCommands
  ( typeCheckUserCode,
  )
where

import StrongPath (File, Path', Rel)
import StrongPath qualified as SP
import Wasp.Generator.NodeCommand (NodeCommand (..))
import Wasp.Project.Common (SrcTsConfigFile, WaspProjectDir)

-- | Type-checks the user's code, and emits it to the project's `outDir`.
--
-- The server's `tsc --build` references this project, so emitting here lets it
-- reuse the result instead of checking the user's code a second time.
--
-- We don't use `--build` here, because in build mode `tsc` doesn't notice
-- changes in files that the project doesn't include (e.g. the SDK's types).
-- See https://github.com/wasp-lang/wasp/issues/5516.
typeCheckUserCode :: Path' (Rel WaspProjectDir) (File SrcTsConfigFile) -> NodeCommand WaspProjectDir
typeCheckUserCode srcTsConfigPath =
  NodeCommand "tsc" ["--project", SP.fromRelFile srcTsConfigPath]

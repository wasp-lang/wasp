module Wasp.Generator.ServerGenerator.NodeCommands
  ( typeCheckServer,
    bundleDbSeed,
    runDbSeed,
  )
where

import StrongPath (Dir, File', Path', Rel, relfile, (</>))
import StrongPath qualified as SP
import Wasp.Generator.Common (ServerRootDir)
import Wasp.Generator.NodeCommand (NodeCommand (..))
import Wasp.Generator.ServerGenerator.Common (serverRootDirInGeneratedAppDir)
import Wasp.Project.Common (WaspProjectDir, generatedAppDirInWaspProjectDir)

-- | Through its project reference, `tsc --build` type-checks all of the user's
-- source files, client ones included.
typeCheckServer :: NodeCommand ServerRootDir
typeCheckServer = NodeCommand "tsc" ["--build"]

bundleDbSeed :: NodeCommand WaspProjectDir
bundleDbSeed =
  NodeCommand
    "vite"
    [ "build",
      "--config",
      SP.fromRelFile (serverDirInWaspProjectDir </> [relfile|dbSeed.vite.config.ts|]),
      "--logLevel",
      "warn"
    ]

-- | The seeds run with the Wasp project dir as their working directory, so that
-- relative paths in the user's code resolve from where the user expects them to.
runDbSeed :: NodeCommand WaspProjectDir
runDbSeed =
  NodeCommand
    "node"
    [ "--enable-source-maps",
      SP.fromRelFile (serverDirInWaspProjectDir </> bundledDbSeedFile)
    ]
  where
    bundledDbSeedFile :: Path' (Rel ServerRootDir) File' = [relfile|bundle/dbSeed.js|]

serverDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir ServerRootDir)
serverDirInWaspProjectDir = generatedAppDirInWaspProjectDir </> serverRootDirInGeneratedAppDir

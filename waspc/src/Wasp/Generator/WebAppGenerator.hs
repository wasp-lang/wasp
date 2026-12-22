module Wasp.Generator.WebAppGenerator
  ( builtAppDirInWaspProjectDir,
    builtServerDirInWaspProjectDir,
    viteBuildDirPath,
    BuiltAppDir,
    WebAppViteBuildDir,
  )
where

import StrongPath (Dir, Path', Rel, reldir, (</>))
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Project.Common (WaspProjectDir, generatedAppDirInWaspProjectDir)

-- | Everything the built app needs to run: the server, and the files it serves.
data BuiltAppDir

data BuiltServerDir

data WebAppViteBuildDir

builtAppDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir BuiltAppDir)
builtAppDirInWaspProjectDir = generatedAppDirInWaspProjectDir </> builtAppDirInGeneratedAppDir

builtAppDirInGeneratedAppDir :: Path' (Rel GeneratedAppDir) (Dir BuiltAppDir)
builtAppDirInGeneratedAppDir = [reldir|build|]

-- | Nitro decides the names of the files in it.
builtServerDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir BuiltServerDir)
builtServerDirInWaspProjectDir = builtAppDirInWaspProjectDir </> [reldir|server|]

viteBuildDirPath :: Path' (Rel WaspProjectDir) (Dir WebAppViteBuildDir)
viteBuildDirPath = builtAppDirInWaspProjectDir </> [reldir|public|]

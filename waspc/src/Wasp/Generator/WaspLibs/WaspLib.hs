module Wasp.Generator.WaspLibs.WaspLib
  ( WaspLib (..),
    makeWaspLib,
    makeLocalNpmDepsFromWaspLibs,
    getTarballPathInLibsSourceDir,
    getTarballPathInGeneratedAppDir,
  )
where

import StrongPath (Dir, Dir', File', Path', Rel, Rel', fromRelFile, (</>))
import StrongPath qualified as SP
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.ExternalConfig.Npm.Tarball (TarballFilename, tarballFilenameAsRelFile)
import Wasp.ExternalConfig.Npm.Tarball qualified as Npm.Tarball
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.WaspLibs.Common (LibsRootDir, LibsSourceDir, libsRootDirInGeneratedAppDir)
import Wasp.Version (waspVersion)

{-
  `WaspLib` represents an internal Wasp npm package that are located in the
  <repo>/packages/libs directory and packed into the ./data/Generator/libs directory. This npm package contain code that is used in the generated
  Wasp app. They are packaged into npm tarballs which are copied to the
  generated Wasp app and are installed as an npm dependency.
-}
data WaspLib = WaspLib
  { packageName :: String,
    libDirName :: Path' Rel' Dir',
    tarballFilename :: TarballFilename
  }
  deriving (Eq)

-- | The package name must match the `name` in the `package.json` of the lib in
-- the <repo>/packages/libs directory.
makeWaspLib :: String -> Path' Rel' Dir' -> WaspLib
makeWaspLib waspLibPackageName libDirName =
  WaspLib
    { packageName = waspLibPackageName,
      libDirName,
      tarballFilename = Npm.Tarball.makeTarballFilename waspLibPackageName waspVersionStr
    }
  where
    waspVersionStr = show waspVersion

makeLocalNpmDepsFromWaspLibs :: Path' (Rel packageJsonDir) (Dir LibsRootDir) -> [WaspLib] -> [Npm.Dependency.Dependency]
makeLocalNpmDepsFromWaspLibs tarballSrcDir = map makeLocalNpmDepFromWaspLib
  where
    makeLocalNpmDepFromWaspLib waspLib = Npm.Dependency.make (waspLib.packageName, npmDepFilePath waspLib)
    npmDepFilePath waspLib = "file:" <> fromRelFile (tarballSrcDir </> getTarballPathInLibsRootDir waspLib)

-- | Tarballs are shipped with the CLI in subdirectories in the LibsSourceDir.
getTarballPathInLibsSourceDir :: WaspLib -> Path' (Rel LibsSourceDir) File'
getTarballPathInLibsSourceDir = getTarballPath

getTarballPathInGeneratedAppDir :: WaspLib -> Path' (Rel GeneratedAppDir) File'
getTarballPathInGeneratedAppDir = (libsRootDirInGeneratedAppDir </>) . getTarballPathInLibsRootDir

-- | Tarballs are copied to subdirectories in the LibsRootDir in the generated Wasp app.
getTarballPathInLibsRootDir :: WaspLib -> Path' (Rel LibsRootDir) File'
getTarballPathInLibsRootDir = getTarballPath

getTarballPath :: WaspLib -> Path' (Rel rel) File'
getTarballPath waspLib = SP.castRel waspLib.libDirName </> tarballFilenameAsRelFile waspLib.tarballFilename

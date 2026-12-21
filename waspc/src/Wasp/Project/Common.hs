module Wasp.Project.Common
  ( WaspProjectDir,
    DotWaspDir,
    UserSrcDir,
    NodeModulesDir,
    CompileError,
    CompileWarning,
    UserPackageJsonFile,
    SrcTsConfigFile,
    WaspTsFile,
    mainWaspTsFileInWaspProjectDir,
    waspTsFilesGlob,
    findFileInWaspProjectDir,
    dotWaspDirInWaspProjectDir,
    generatedAppDirInDotWaspDir,
    waspProjectDirFromGeneratedAppDir,
    dotWaspRootFileInWaspProjectDir,
    dotWaspInfoFileInGeneratedAppDir,
    installedNpmDepsLogFileInGeneratedAppDir,
    userPackageJsonInWaspProjectDir,
    packageLockJsonInWaspProjectDir,
    publicDirInWaspProjectDir,
    nodeModulesDirInWaspProjectDir,
    srcDirInWaspProjectDir,
    prismaSchemaFileInWaspProjectDir,
    tsConfigPaths,
    TsConfigPaths (..),
    WaspTsConfigFile,
    RootTsConfigFile,
    waspProjectDirFromGeneratedAppComponentDir,
    generatedAppDirInWaspProjectDir,
    makeAppUniqueId,
  )
where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Data (Data)
import StrongPath (Abs, Dir, File, File', Path', Rel, fromAbsDir, reldir, relfile, toFilePath, (</>))
import System.Directory (doesFileExist)
import Wasp.ExternalConfig.Npm.PackageJson (PackageJsonFile)
import Wasp.ExternalConfig.TsConfig (TsConfigFile)
import Wasp.Generator.Common qualified as G.Common
import Wasp.Util qualified as U
import Wasp.Util.StrongPath (invertRelDir)

type CompileError = String

type CompileWarning = String

data WaspProjectDir -- Root dir of Wasp project, containing source files.

data NodeModulesDir

data DotWaspDir -- Here we put everything that wasp generates.

-- | The src/ dir of the Wasp project, where the user's code lives.
data UserSrcDir deriving (Data)

data UserPackageJsonFile

instance PackageJsonFile UserPackageJsonFile

data WaspTsFile

mainWaspTsFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File WaspTsFile)
mainWaspTsFileInWaspProjectDir = [relfile|main.wasp.ts|]

-- | Matches the project's spec files (e.g. `main.wasp.ts`,
-- `src/auth/auth.wasp.ts`), relative to the project dir. It is valid both as a
-- tsconfig glob and as a "System.FilePath.Glob" pattern.
waspTsFilesGlob :: String
waspTsFilesGlob = "**/*.wasp.ts"

data SrcTsConfigFile

instance TsConfigFile SrcTsConfigFile

data WaspTsConfigFile

instance TsConfigFile WaspTsConfigFile

data PublicDir

data RootTsConfigFile

instance TsConfigFile RootTsConfigFile

data TsConfigPaths = TsConfigPaths
  { srcTsConfig :: Path' (Rel WaspProjectDir) (File SrcTsConfigFile),
    waspTsConfig :: Maybe (Path' (Rel WaspProjectDir) (File WaspTsConfigFile)),
    rootTsConfig :: Maybe (Path' (Rel WaspProjectDir) (File RootTsConfigFile))
  }

-- TODO: Should this be renamed to include word "root"?
dotWaspDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir DotWaspDir)
dotWaspDirInWaspProjectDir = [reldir|.wasp|]

-- | Vite serves the files in it as they are.
publicDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir PublicDir)
publicDirInWaspProjectDir = [reldir|public|]

nodeModulesDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir NodeModulesDir)
nodeModulesDirInWaspProjectDir = [reldir|node_modules|]

generatedAppDirInDotWaspDir :: Path' (Rel DotWaspDir) (Dir G.Common.GeneratedAppDir)
generatedAppDirInDotWaspDir = [reldir|out|]

generatedAppDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir G.Common.GeneratedAppDir)
generatedAppDirInWaspProjectDir = dotWaspDirInWaspProjectDir </> generatedAppDirInDotWaspDir

-- TODO: This backwards relative path relies on multiple forward relative path
-- definitions. We should find a better way to express it (e.g., by somehow
-- calculating it from existing definitions)
waspProjectDirFromGeneratedAppComponentDir :: (G.Common.GeneratedAppComponentDir d) => Path' (Rel d) (Dir WaspProjectDir)
waspProjectDirFromGeneratedAppComponentDir = [reldir|../|] </> waspProjectDirFromGeneratedAppDir

waspProjectDirFromGeneratedAppDir :: Path' (Rel G.Common.GeneratedAppDir) (Dir WaspProjectDir)
waspProjectDirFromGeneratedAppDir = invertRelDir generatedAppDirInWaspProjectDir

dotWaspRootFileInWaspProjectDir :: Path' (Rel WaspProjectDir) File'
dotWaspRootFileInWaspProjectDir = [relfile|.wasproot|]

dotWaspInfoFileInGeneratedAppDir :: Path' (Rel G.Common.GeneratedAppDir) File'
dotWaspInfoFileInGeneratedAppDir = [relfile|.waspinfo|]

-- | Changes after every successful install of npm packages.
installedNpmDepsLogFileInGeneratedAppDir :: Path' (Rel G.Common.GeneratedAppDir) File'
installedNpmDepsLogFileInGeneratedAppDir = [relfile|installedNpmDepsLog.json|]

userPackageJsonInWaspProjectDir :: Path' (Rel WaspProjectDir) (File UserPackageJsonFile)
userPackageJsonInWaspProjectDir = [relfile|package.json|]

tsConfigPaths :: TsConfigPaths
tsConfigPaths =
  TsConfigPaths
    { srcTsConfig = [relfile|tsconfig.src.json|],
      rootTsConfig = Just [relfile|tsconfig.json|],
      waspTsConfig = Just [relfile|tsconfig.wasp.json|]
    }

packageLockJsonInWaspProjectDir :: Path' (Rel WaspProjectDir) File'
packageLockJsonInWaspProjectDir = [relfile|package-lock.json|]

prismaSchemaFileInWaspProjectDir :: Path' (Rel WaspProjectDir) File'
prismaSchemaFileInWaspProjectDir = [relfile|schema.prisma|]

srcDirInWaspProjectDir :: Path' (Rel WaspProjectDir) (Dir UserSrcDir)
srcDirInWaspProjectDir = [reldir|src|]

findFileInWaspProjectDir ::
  Path' Abs (Dir WaspProjectDir) ->
  Path' (Rel WaspProjectDir) (File f) ->
  IO (Maybe (Path' Abs (File f)))
findFileInWaspProjectDir waspDir file = do
  let fileAbsFp = waspDir </> file
  fileExists <- doesFileExist $ toFilePath fileAbsFp
  return $ if fileExists then Just fileAbsFp else Nothing

-- Returns a unique id that can be used for global identification of a specific Wasp project.
-- Id is no longer than 30 chars, all of them ascii letters, numbers, hyphen or underscore.
-- It is designed this way to make it easily usable in many scenarios.
-- It contains app name (or big part of it), to make it also readable for humans.
-- It is not resistant to Wasp project moving or being renamed, and will change in that case.
makeAppUniqueId :: Path' Abs (Dir WaspProjectDir) -> String -> String
makeAppUniqueId waspProjectDir appName = take 19 sanitizedAppName <> "-" <> take 10 projectPathHash
  where
    projectPathHash = U.hexToString $ U.checksumFromString $ fromAbsDir waspProjectDir
    sanitizedAppName = filter isSafeChar appName
    isSafeChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'

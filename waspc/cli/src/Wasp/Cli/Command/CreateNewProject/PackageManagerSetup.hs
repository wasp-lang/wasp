module Wasp.Cli.Command.CreateNewProject.PackageManagerSetup
  ( setUpProjectForPackageManager,
  )
where

import Control.Monad (forM_, unless, when)
import Data.Text qualified as T
import StrongPath (Abs, Dir, File, File', Path', relfile, (</>))
import Wasp.Cli.Command.CreateNewProject.PackageManagerSetup.Conversion
  ( addDevEnginesVersion,
    getAllowScriptsPackageNames,
    makePnpmWorkspaceFileContent,
    removeAllowScriptsField,
    useCommandsOfPackageManager,
  )
import Wasp.Node.PackageManager (PackageManager, npmPackageManager, pnpmPackageManager)
import Wasp.Node.Version (getUserPackageManagerVersion)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import Wasp.SemanticVersion qualified as SV
import Wasp.Util.IO qualified as IOUtil

-- | Sets the version of the project's package manager. The starter templates
-- are set up for npm, so for the other package managers this also turns what is
-- specific to npm into what they use.
setUpProjectForPackageManager :: PackageManager -> Path' Abs (Dir WaspProjectDir) -> IO ()
setUpProjectForPackageManager packageManager projectDir = do
  pinMajorVersionOfPackageManager
  unless (packageManager == npmPackageManager) $ do
    packagesAllowedToRunScripts <- removeNpmSettings
    -- Bun allows the install scripts of well-known packages on its own, and
    -- gets no release age setting.
    when (packageManager == pnpmPackageManager)
      $ IOUtil.writeFile pnpmWorkspaceFile
      $ makePnpmWorkspaceFileContent packagesAllowedToRunScripts
    useCommandsOfPackageManagerInDocs
  where
    -- A new major version could break the project's installs, e.g. in Docker.
    -- The minor version is left out, since npm fails to install when it is
    -- older than what the project asks for.
    pinMajorVersionOfPackageManager :: IO ()
    pinMajorVersionOfPackageManager =
      getUserPackageManagerVersion packageManager >>= \case
        Left _unknownVersion -> return ()
        Right version ->
          findUserPackageJsonFile projectDir >>= mapM_ (updateFile $ addDevEnginesVersion packageManager $ makeMajorVersionRange version)

    makeMajorVersionRange :: SV.Version -> SV.Range
    makeMajorVersionRange version = SV.backwardsCompatibleWith $ SV.releaseVersion version.major 0 0

    -- Returns the names of the packages that npm was allowed to run install
    -- scripts of.
    removeNpmSettings :: IO [String]
    removeNpmSettings = do
      IOUtil.deleteFileIfExists npmSettingsFile
      findUserPackageJsonFile projectDir >>= \case
        Nothing -> return []
        Just packageJsonFile -> do
          packageJsonText <- IOUtil.readFileStrict packageJsonFile
          IOUtil.writeFileFromText packageJsonFile $ removeAllowScriptsField packageJsonText
          return $ getAllowScriptsPackageNames packageJsonText

    useCommandsOfPackageManagerInDocs =
      forM_ docFiles $ \docFile -> do
        doesDocFileExist <- IOUtil.doesFileExist docFile
        when doesDocFileExist $ updateFile (useCommandsOfPackageManager packageManager) docFile

    updateFile :: (T.Text -> T.Text) -> Path' Abs (File f) -> IO ()
    updateFile updateText file = IOUtil.readFileStrict file >>= IOUtil.writeFileFromText file . updateText

    npmSettingsFile :: Path' Abs File'
    npmSettingsFile = projectDir </> [relfile|.npmrc|]

    pnpmWorkspaceFile :: Path' Abs File'
    pnpmWorkspaceFile = projectDir </> [relfile|pnpm-workspace.yaml|]

    docFiles :: [Path' Abs File']
    docFiles = (projectDir </>) <$> [[relfile|README.md|], [relfile|AGENTS.md|]]

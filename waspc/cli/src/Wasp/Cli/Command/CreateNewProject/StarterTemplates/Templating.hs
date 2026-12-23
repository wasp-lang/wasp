module Wasp.Cli.Command.CreateNewProject.StarterTemplates.Templating
  ( fillInTemplate,
  )
where

import Control.Monad (forM_, when)
import Data.Text (Text)
import Data.Text qualified as T
import StrongPath (Abs, Dir, File, File', Path', Rel, relfile, (</>))
import Wasp.Cli.Command.CreateNewProject.ProjectDescription (NewProjectAppName (..), NewProjectDescription (..), NewProjectName, getAbsWaspProjectDir)
import Wasp.Cli.Command.CreateNewProject.StarterTemplates.PackageManagerTemplate (addPackageManagerTemplateToPackage)
import Wasp.Cli.Command.CreateNewProject.StarterTemplates.StarterPackage (StarterPackageDir, findStarterPackageDirs, packageJsonInStarterPackageDir)
import Wasp.Node.PackageManager (PackageManager (..), makeInstallCommand, makeRunScriptCommand, makeRunScriptCommandPrefix, showPackageManagerCommand)
import Wasp.Node.Version (getUserPackageManagerVersion)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.WaspFile (findWaspFile)
import Wasp.SemanticVersion qualified as SV
import Wasp.Util (camelToKebabCase)
import Wasp.Util.IO qualified as IOUtil
import Wasp.Version (getWaspCliNpmPackageVersion)

-- | Turns the starter's files on disk into the user's project: sets every
-- package up for the package manager, and replaces the placeholders.
fillInTemplate :: NewProjectDescription -> IO ()
fillInTemplate projectDescription@(NewProjectDescription {appName, projectName, packageManager}) = do
  waspNpmPackageVersion <- show <$> getWaspCliNpmPackageVersion
  packageManagerVersion <- getUserPackageManagerVersion packageManager >>= either (ioError . userError) return
  replaceTemplatePlaceholdersInWaspSpec appName projectName $ getAbsWaspProjectDir projectDescription
  packageDirs <- findStarterPackageDirs projectDescription.absTemplateOutputDir
  forM_ packageDirs $ \packageDir -> do
    addPackageManagerTemplateToPackage packageManager packageDir
    replaceTemplatePlaceholdersInPackageJson waspNpmPackageVersion packageManagerVersion appName projectName packageDir
    replaceTemplatePlaceholdersInDocs packageManager packageDir

replaceTemplatePlaceholdersInWaspSpec ::
  NewProjectAppName -> NewProjectName -> Path' Abs (Dir WaspProjectDir) -> IO ()
replaceTemplatePlaceholdersInWaspSpec appName projectName projectDir =
  findWaspFile projectDir >>= \case
    Left _error -> return ()
    Right absMainTsFile ->
      replaceTemplatePlaceholdersInFileOnDisk
        [ ("__waspAppName__", show appName),
          ("__waspProjectName__", show projectName)
        ]
        absMainTsFile

replaceTemplatePlaceholdersInPackageJson ::
  String -> SV.Version -> NewProjectAppName -> NewProjectName -> Path' Abs (Dir StarterPackageDir) -> IO ()
replaceTemplatePlaceholdersInPackageJson waspNpmPackageVersion packageManagerVersion appName projectName packageDir =
  replaceTemplatePlaceholdersInFileOnDisk
    [ ("__waspNpmPackageVersion__", waspNpmPackageVersion),
      ("__waspAppName__", camelToKebabCase $ show appName),
      ("__waspProjectName__", show projectName),
      ("__waspPackageManagerVersionRange__", show $ makeMajorVersionRange packageManagerVersion)
    ]
    (packageDir </> packageJsonInStarterPackageDir)
  where
    -- A new major version could break the project's installs, e.g. in Docker.
    -- The minor version is left out, so an older one doesn't count as wrong.
    makeMajorVersionRange :: SV.Version -> SV.Range
    makeMajorVersionRange version = SV.backwardsCompatibleWith $ SV.releaseVersion version.major 0 0

replaceTemplatePlaceholdersInDocs :: PackageManager -> Path' Abs (Dir StarterPackageDir) -> IO ()
replaceTemplatePlaceholdersInDocs packageManager packageDir =
  forM_ docFiles $ \docFile -> do
    doesExist <- IOUtil.doesFileExist docFile
    when doesExist $
      replaceTemplatePlaceholdersInFileOnDisk
        [ ("__waspInstallCommand__", showPackageManagerCommand $ makeInstallCommand packageManager),
          ("__waspDevCommand__", showPackageManagerCommand $ makeRunScriptCommand packageManager "dev" []),
          ("__waspRunScriptCommand__", unwords [packageManager.executableName, "run"]),
          ("__waspCommand__", showPackageManagerCommand $ makeRunScriptCommandPrefix packageManager "wasp")
        ]
        docFile
  where
    docFiles :: [Path' Abs File']
    docFiles = (packageDir </>) <$> ([[relfile|README.md|], [relfile|AGENTS.md|]] :: [Path' (Rel StarterPackageDir) File'])

replaceTemplatePlaceholdersInFileOnDisk :: [(String, String)] -> Path' Abs (File f) -> IO ()
replaceTemplatePlaceholdersInFileOnDisk placeholdersWithValues file =
  updateFileContentWith (replacePlaceholders placeholdersWithValues) file
  where
    updateFileContentWith :: (Text -> Text) -> Path' Abs (File f) -> IO ()
    updateFileContentWith updateFn absFilePath = IOUtil.readFileStrict absFilePath >>= IOUtil.writeFileFromText absFilePath . updateFn

    replacePlaceholders :: [(String, String)] -> Text -> Text
    replacePlaceholders replacements content = foldl' replacePlaceholder content replacements
      where
        replacePlaceholder content' (placeholder, value) = T.replace (T.pack placeholder) (T.pack value) content'

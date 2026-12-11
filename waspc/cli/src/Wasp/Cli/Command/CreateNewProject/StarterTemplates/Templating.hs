module Wasp.Cli.Command.CreateNewProject.StarterTemplates.Templating
  ( replaceTemplatePlaceholdersInTemplateFiles,
  )
where

import Data.List (foldl')
import Data.Text (Text)
import qualified Data.Text as T
import StrongPath (Abs, Dir, File, Path')
import Wasp.Cli.Command.CreateNewProject.PackageManagerSetup (setUpProjectForPackageManager)
import Wasp.Cli.Command.CreateNewProject.ProjectDescription (NewProjectAppName (..), NewProjectName)
import Wasp.Node.PackageManager (PackageManager (..))
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Project.ExternalConfig.PackageJson (findUserPackageJsonFile)
import Wasp.Project.WaspFile (findWaspFile)
import Wasp.Util (camelToKebabCase)
import qualified Wasp.Util.IO as IOUtil
import Wasp.Version (getWaspCliNpmPackageVersion)

replaceTemplatePlaceholdersInTemplateFiles :: NewProjectAppName -> NewProjectName -> PackageManager -> Path' Abs (Dir WaspProjectDir) -> IO ()
replaceTemplatePlaceholdersInTemplateFiles appName projectName packageManager projectDir = do
  waspNpmPackageVersion <- show <$> getWaspCliNpmPackageVersion
  replaceTemplatePlaceholdersInWaspSpec appName projectName projectDir
  replaceTemplatePlaceholdersInPackageJson waspNpmPackageVersion appName projectName packageManager projectDir
  setUpProjectForPackageManager packageManager projectDir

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
  String -> NewProjectAppName -> NewProjectName -> PackageManager -> Path' Abs (Dir WaspProjectDir) -> IO ()
replaceTemplatePlaceholdersInPackageJson waspNpmPackageVersion appName projectName packageManager projectDir =
  findUserPackageJsonFile projectDir >>= \case
    Nothing -> return ()
    Just absPackageJsonFile ->
      replaceTemplatePlaceholdersInFileOnDisk
        [ ("__waspNpmPackageVersion__", waspNpmPackageVersion),
          ("__waspAppName__", camelToKebabCase $ show appName),
          ("__waspProjectName__", show projectName),
          ("__waspPackageManagerExecutableName__", packageManager.executableName)
        ]
        absPackageJsonFile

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

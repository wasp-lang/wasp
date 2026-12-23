module Wasp.Cli.Command.CreateNewProject.StarterTemplates.PackageManagerTemplate
  ( addPackageManagerTemplateToProject,
    appendPackageJsonFields, -- Exported for testing.
  )
where

import Control.Monad (forM_, unless)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Text qualified as T
import StrongPath (Abs, Dir, File', Path', Rel, reldir, (</>))
import StrongPath qualified as SP
import Wasp.Cli.Command.CreateNewProject.StarterTemplates (restoreLeadingDot)
import Wasp.Data qualified as Data
import Wasp.Node.PackageManager (PackageManager (..))
import Wasp.Project.Common (WaspProjectDir, userPackageJsonInWaspProjectDir)
import Wasp.Util.IO qualified as IOUtil

data PackageManagerTemplateDir

-- | The starter templates work with every package manager. This adds what is
-- specific to the project's package manager, like its settings files, from
-- @data/Cli/starters/package-managers@.
--
-- What the project already has stays as it is.
addPackageManagerTemplateToProject :: PackageManager -> Path' Abs (Dir WaspProjectDir) -> IO ()
addPackageManagerTemplateToProject packageManager projectDir = do
  templateDir <- getPackageManagerTemplateDir packageManager
  (templateFiles, _dirs) <- IOUtil.listDirectory templateDir
  forM_ templateFiles $ \templateFile ->
    if SP.fromRelFile templateFile == SP.fromRelFile userPackageJsonInWaspProjectDir
      then addPackageJsonFields $ templateDir </> templateFile
      else copyFileUnlessExists templateDir templateFile
  where
    addPackageJsonFields :: Path' Abs File' -> IO ()
    addPackageJsonFields templatePackageJsonFile = do
      let projectPackageJsonFile = projectDir </> userPackageJsonInWaspProjectDir
      fields <- IOUtil.readFileStrict templatePackageJsonFile
      packageJson <- IOUtil.readFileStrict projectPackageJsonFile
      IOUtil.writeFileFromText projectPackageJsonFile $ appendPackageJsonFields packageJson fields

    copyFileUnlessExists :: Path' Abs (Dir PackageManagerTemplateDir) -> Path' (Rel PackageManagerTemplateDir) File' -> IO ()
    copyFileUnlessExists templateDir templateFile = do
      fileNameInProject <- SP.parseRelFile $ restoreLeadingDot $ SP.fromRelFile templateFile
      let fileInProject = projectDir </> fileNameInProject
      doesExist <- IOUtil.doesFileExist fileInProject
      unless doesExist $ IOUtil.copyFile (templateDir </> templateFile) fileInProject

getPackageManagerTemplateDir :: PackageManager -> IO (Path' Abs (Dir PackageManagerTemplateDir))
getPackageManagerTemplateDir packageManager = do
  dataDir <- Data.getAbsDataDirPath
  packageManagerDir <- SP.parseRelDir packageManager.executableName
  return $ dataDir </> [reldir|Cli/starters/package-managers|] </> packageManagerDir

-- | Adds the top-level fields of the second package.json to the end of the
-- first one. Works on the text, because writing parsed JSON back would reorder
-- the fields.
--
-- Changes nothing if the first package.json already has any of the fields.
appendPackageJsonFields :: T.Text -> T.Text -> T.Text
appendPackageJsonFields packageJson fields =
  case (Aeson.decodeStrictText packageJson, Aeson.decodeStrictText fields) of
    (Just (Aeson.Object existingFields), Just (Aeson.Object newFields))
      | KM.null newFields || not (KM.null $ KM.intersection existingFields newFields) -> packageJson
      | KM.null existingFields -> fields
      | otherwise -> T.stripEnd (T.dropEnd 1 $ T.stripEnd packageJson) <> "," <> T.drop 1 (T.stripStart fields)
    _notObjects -> packageJson

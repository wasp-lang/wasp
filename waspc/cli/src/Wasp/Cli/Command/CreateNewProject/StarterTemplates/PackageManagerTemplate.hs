module Wasp.Cli.Command.CreateNewProject.StarterTemplates.PackageManagerTemplate
  ( addPackageManagerTemplateToPackage,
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
import Wasp.Cli.Command.CreateNewProject.StarterTemplates.StarterPackage (StarterPackageDir, packageJsonInStarterPackageDir)
import Wasp.Data qualified as Data
import Wasp.Node.PackageManager (PackageManager (..))
import Wasp.Util.IO qualified as IOUtil

data PackageManagerTemplateDir

-- | The starter templates work with every package manager. This adds what is
-- specific to one package manager, like its settings files, to a package of a
-- starter, from @data/Cli/starters/package-managers@.
--
-- What the package already has stays as it is.
addPackageManagerTemplateToPackage :: PackageManager -> Path' Abs (Dir StarterPackageDir) -> IO ()
addPackageManagerTemplateToPackage packageManager packageDir = do
  templateDir <- getPackageManagerTemplateDir packageManager
  (templateFiles, _dirs) <- IOUtil.listDirectory templateDir
  forM_ templateFiles $ \templateFile ->
    if SP.fromRelFile templateFile == SP.fromRelFile packageJsonInStarterPackageDir
      then addPackageJsonFields $ templateDir </> templateFile
      else copyFileUnlessExists templateDir templateFile
  where
    addPackageJsonFields :: Path' Abs File' -> IO ()
    addPackageJsonFields templatePackageJsonFile = do
      let packageJsonFile = packageDir </> packageJsonInStarterPackageDir
      fields <- IOUtil.readFileStrict templatePackageJsonFile
      packageJson <- IOUtil.readFileStrict packageJsonFile
      IOUtil.writeFileFromText packageJsonFile $ appendPackageJsonFields packageJson fields

    copyFileUnlessExists :: Path' Abs (Dir PackageManagerTemplateDir) -> Path' (Rel PackageManagerTemplateDir) File' -> IO ()
    copyFileUnlessExists templateDir templateFile = do
      fileNameInPackage <- SP.parseRelFile $ restoreLeadingDot $ SP.fromRelFile templateFile
      let fileInPackage = packageDir </> fileNameInPackage
      doesExist <- IOUtil.doesFileExist fileInPackage
      unless doesExist $ IOUtil.copyFile (templateDir </> templateFile) fileInPackage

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

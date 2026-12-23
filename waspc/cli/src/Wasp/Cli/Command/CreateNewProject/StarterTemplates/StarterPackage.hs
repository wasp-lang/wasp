module Wasp.Cli.Command.CreateNewProject.StarterTemplates.StarterPackage
  ( StarterPackageDir,
    findStarterPackageDirs,
    packageJsonInStarterPackageDir,
  )
where

import StrongPath (Abs, Dir, File', Path', Rel, relfile, (</>))
import StrongPath qualified as SP
import System.FilePath qualified as FP
import Wasp.Cli.Command.CreateNewProject.Common (TemplateOutputDir)
import Wasp.Util.IO qualified as IOUtil

-- | A dir with a package.json. A starter can have more of them than the Wasp
-- project, e.g. a blog next to it.
data StarterPackageDir

findStarterPackageDirs :: Path' Abs (Dir TemplateOutputDir) -> IO [Path' Abs (Dir StarterPackageDir)]
findStarterPackageDirs templateOutputDir = do
  files <- IOUtil.listDirectoryDeep templateOutputDir
  return $ map (SP.castDir . SP.parent . (templateOutputDir </>)) $ filter isPackageJson files
  where
    isPackageJson :: Path' (Rel TemplateOutputDir) File' -> Bool
    isPackageJson file = FP.takeFileName (SP.fromRelFile file) == SP.fromRelFile packageJsonInStarterPackageDir

packageJsonInStarterPackageDir :: Path' (Rel StarterPackageDir) File'
packageJsonInStarterPackageDir = [relfile|package.json|]

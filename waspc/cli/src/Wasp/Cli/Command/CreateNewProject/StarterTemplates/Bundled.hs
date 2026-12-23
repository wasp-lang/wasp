module Wasp.Cli.Command.CreateNewProject.StarterTemplates.Bundled
  ( createProjectOnDiskFromBundledTemplate,
  )
where

import Path.IO (copyDirRecur)
import StrongPath (Dir', Path', Rel', fromAbsDir, reldir, (</>))
import StrongPath.Path (toPathAbsDir)
import System.Directory (renameFile)
import System.FilePath qualified as FP
import Wasp.Cli.Command.CreateNewProject.ProjectDescription (NewProjectDescription (..), getAbsWaspProjectDir)
import Wasp.Cli.Command.CreateNewProject.StarterTemplates (restoreLeadingDot)
import Wasp.Cli.Command.CreateNewProject.StarterTemplates.PackageManagerTemplate (addPackageManagerTemplateToProject)
import Wasp.Cli.Command.CreateNewProject.StarterTemplates.Templating (replaceTemplatePlaceholdersInTemplateFiles)
import Wasp.Data qualified as Data

createProjectOnDiskFromBundledTemplate ::
  NewProjectDescription -> Path' Rel' Dir' -> IO ()
createProjectOnDiskFromBundledTemplate newProjectDescription templatePath = do
  copyBundledTemplateToNewProjectDir templatePath
  addPackageManagerTemplateToProject newProjectDescription.packageManager absWaspProjectDir
  replaceTemplatePlaceholdersInTemplateFiles newProjectDescription.appName newProjectDescription.projectName newProjectDescription.packageManager absWaspProjectDir
  where
    copyBundledTemplateToNewProjectDir :: Path' Rel' Dir' -> IO ()
    copyBundledTemplateToNewProjectDir templateDir = do
      dataDir <- Data.getAbsDataDirPath
      let absLocalTemplateDir =
            dataDir </> [reldir|Cli/starters|] </> templateDir
      let absSkeletonTemplateDir =
            dataDir </> [reldir|Cli/starters/skeleton|]
      -- First we copy skeleton files, which form the basis of any Wasp project,
      -- and then on top of that we add files specific to the specified local template.
      copyDirRecur (toPathAbsDir absSkeletonTemplateDir) (toPathAbsDir absWaspProjectDir)
      renameFile (fromAbsDir absWaspProjectDir FP.</> gitignore) (fromAbsDir absWaspProjectDir FP.</> restoreLeadingDot gitignore)
      copyDirRecur (toPathAbsDir absLocalTemplateDir) (toPathAbsDir absWaspProjectDir)

    gitignore = "gitignore"

    absWaspProjectDir = getAbsWaspProjectDir newProjectDescription

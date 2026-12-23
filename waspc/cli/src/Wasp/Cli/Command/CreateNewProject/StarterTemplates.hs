module Wasp.Cli.Command.CreateNewProject.StarterTemplates
  ( StarterTemplate (..),
    TemplateMetadata (..),
    findTemplateByString,
    getTemplateStartingInstructions,
    restoreLeadingDot,
    getWaspProjectDirFromTemplateOutputDir,
  )
where

import Data.Foldable (find)
import StrongPath (Dir, Dir', Path', Rel, Rel', reldir)
import Wasp.Cli.Command.CreateNewProject.Common (TemplateOutputDir)
import Wasp.Cli.Console.Prompter qualified as Prompter
import Wasp.Cli.GithubRepo qualified as GhRepo
import Wasp.Node.PackageManager (PackageManager (..))
import Wasp.Project (WaspProjectDir)

-- More on how starter templates work in Wasp, including the development process,
-- can be found in the `waspc/data/Cli/starters/README.md` file.

data StarterTemplate
  = -- | Template from an archive added to a named GitHub Release as an asset.
    GhRepoReleaseArchiveTemplate
      { repo :: !GhRepo.GithubRepoRef,
        archiveName :: !GhRepo.GithubReleaseArchiveName,
        archivePath :: Path' Rel' Dir',
        waspProjectDirFromTemplateOutputDir :: Path' (Rel TemplateOutputDir) (Dir WaspProjectDir),
        metadata :: !TemplateMetadata
      }
  | -- | Template from disk, that comes bundled with wasp CLI.
    BundledStarterTemplate
      { bundledPath :: Path' Rel' Dir',
        -- No `waspProjectDirFromTemplateOutputDir` here, since for the two-step
        -- skeleton+template copy we assume it's `.`.
        -- You will have to update `getWaspProjectDirFromTemplateOutputDir` and
        -- `ProjectDescription.getAbsWaspProjectDir` if you want to change
        -- this assumption.
        metadata :: !TemplateMetadata
      }

getWaspProjectDirFromTemplateOutputDir :: StarterTemplate -> Path' (Rel TemplateOutputDir) (Dir WaspProjectDir)
getWaspProjectDirFromTemplateOutputDir (BundledStarterTemplate {}) =
  [reldir|.|]
getWaspProjectDirFromTemplateOutputDir template@(GhRepoReleaseArchiveTemplate {}) =
  template.waspProjectDirFromTemplateOutputDir

data TemplateMetadata = TemplateMetadata
  { name :: !String,
    description :: !String,
    -- | Whether `wasp new` should try to create and apply the project's initial
    -- database migration. Only meant for templates whose database doesn't need any
    -- setup (i.e. SQLite) and that define entities.
    migratesDbOnCreation :: !Bool,
    -- | Given the project's package manager and the name of the project
    -- directory, makes the starting instructions.
    buildStartingInstructions :: !(PackageManager -> String -> String)
  }

instance Show StarterTemplate where
  show (GhRepoReleaseArchiveTemplate {metadata}) = metadata.name
  show (BundledStarterTemplate {metadata}) = metadata.name

instance Prompter.IsOption StarterTemplate where
  showOption = show

  showOptionDescription (GhRepoReleaseArchiveTemplate {metadata}) = Just metadata.description
  showOptionDescription (BundledStarterTemplate {metadata}) = Just metadata.description

{- HLINT ignore getTemplateStartingInstructions "Redundant $" -}

-- | Returns instructions for running the newly created (from the template) Wasp project.
-- Instructions assume that user is positioned right next to the just created project directory,
-- whose name is provided via projectDirName.
getTemplateStartingInstructions :: PackageManager -> String -> StarterTemplate -> String
getTemplateStartingInstructions packageManager projectDirName = \case
  GhRepoReleaseArchiveTemplate {metadata} -> metadata.buildStartingInstructions packageManager projectDirName
  BundledStarterTemplate {metadata} -> metadata.buildStartingInstructions packageManager projectDirName

findTemplateByString :: [StarterTemplate] -> String -> Maybe StarterTemplate
findTemplateByString templates query = find ((== query) . show) templates

-- | Gives the name that a template's file has in the project. Some dotfiles are
-- stored without their leading dot, because tools (e.g. npm) would strip them
-- during packaging.
restoreLeadingDot :: FilePath -> FilePath
restoreLeadingDot fileName
  | fileName `elem` ["gitignore", "npmrc"] = "." ++ fileName
  | otherwise = fileName

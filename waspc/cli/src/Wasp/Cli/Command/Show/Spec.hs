module Wasp.Cli.Command.Show.Spec
  ( specShowSubcommand,
  )
where

import Control.Monad.IO.Class (liftIO)
import Wasp.AppSpec.Inspectable (InspectableAppSpec (InspectableAppSpec))
import Wasp.Cli.Command (Command, require)
import Wasp.Cli.Command.Compile (analyzeWithDiagnosticsOnStderr)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Command.Require.WaspNpmPackageAvailable (WaspNpmPackageAvailable (WaspNpmPackageAvailable))
import Wasp.Cli.Command.Show.Subcommand (ShowSubcommand (..))
import Wasp.Version (getWaspCliNpmPackageVersion)

specShowSubcommand :: ShowSubcommand
specShowSubcommand =
  ShowSubcommand
    { name = "spec",
      description = "Prints an overview of your app: routes, pages, queries, actions, and more",
      getData = analyzeAppSpec
    }

analyzeAppSpec :: Command InspectableAppSpec
analyzeAppSpec = do
  ValidNodeAndProjectPackageManager <- require
  InWaspProject waspDir <- require
  WaspNpmPackageAvailable <- require
  InspectableAppSpec <$> analyzeWithDiagnosticsOnStderr waspDir <*> liftIO getWaspCliNpmPackageVersion

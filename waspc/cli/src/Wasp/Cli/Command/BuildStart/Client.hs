module Wasp.Cli.Command.BuildStart.Client
  ( buildClient,
    startClient,
  )
where

import System.Exit (ExitCode)
import Wasp.Cli.Command.BuildStart.Config (BuildStartConfig (..))
import Wasp.Generator.NodeCommand qualified as NodeCommand
import Wasp.Generator.WebAppGenerator.NodeCommands qualified as WebAppNodeCommands
import Wasp.Job qualified as Job

buildClient :: BuildStartConfig -> Job.Job ExitCode
buildClient config =
  Job.fromProc
    . Job.addEnvVarsOverride envVars
    $ NodeCommand.proc config.projectDir WebAppNodeCommands.buildWebApp
  where
    envVars = config.mergedClientEnvVars

startClient :: BuildStartConfig -> Job.Job ExitCode
startClient config =
  Job.fromProc
    . Job.addEnvVarsOverride envVars
    $ NodeCommand.proc config.projectDir WebAppNodeCommands.previewWebApp
  where
    envVars = config.mergedClientEnvVars

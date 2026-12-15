module Wasp.Cli.Command.BuildStart.Server
  ( buildServer,
    startServer,
  )
where

import StrongPath qualified as SP
import System.Exit (ExitCode)
import Wasp.Cli.Command.BuildStart.Config (BuildStartConfig (..))
import Wasp.Cli.Command.BuildStart.Config qualified as Config
import Wasp.Job qualified as Job

buildServer :: BuildStartConfig -> Job.Job ExitCode
buildServer config =
  Job.fromProc $
    Job.proc
      "docker"
      ["build", "--tag", dockerImageName, dockerContextDir]
  where
    dockerContextDir = SP.fromAbsDir buildDir
    buildDir = config.buildDir
    dockerImageName = Config.dockerImageName config

startServer :: BuildStartConfig -> Job.Job ExitCode
startServer config =
  Job.fromProc $
    Job.proc
      "docker"
      ( ["run", "--name", dockerContainerName, "--rm", "--network", "host"]
          <> envVarParams
          <> [dockerImageName]
      )
  where
    envVarParams = toEnvVarParams config.mergedServerEnvVars
    dockerContainerName = Config.dockerContainerName config
    dockerImageName = Config.dockerImageName config

    toEnvVarParams list =
      list >>= \(name, value) -> ["--env", name <> "=" <> value]

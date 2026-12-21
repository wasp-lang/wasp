module Wasp.Cli.Command.BuildStart.App
  ( buildApp,
    startApp,
  )
where

import Data.Text qualified as T
import StrongPath qualified as SP
import System.Exit (ExitCode)
import Wasp.Cli.Command.BuildStart.Config (BuildStartConfig (..))
import Wasp.Cli.Command.BuildStart.Config qualified as Config
import Wasp.Env (envVarsToDotEnvContent)
import Wasp.Generator.DockerGenerator (clientEnvBuildArgName)
import Wasp.Job qualified as Job

buildApp :: BuildStartConfig -> Job.Job ExitCode
buildApp config =
  Job.fromProc $
    Job.proc
      "docker"
      [ "build",
        "--build-arg",
        clientEnvBuildArgName <> "=" <> T.unpack (envVarsToDotEnvContent config.clientEnvVars),
        "--tag",
        Config.dockerImageName config,
        SP.fromAbsDir config.buildDir
      ]

startApp :: BuildStartConfig -> Job.Job ExitCode
startApp config =
  Job.fromProc $
    Job.proc
      "docker"
      ( ["run", "--name", Config.dockerContainerName config, "--rm", "--network", "host"]
          <> envVarParams
          <> [Config.dockerImageName config]
      )
  where
    envVarParams = toEnvVarParams config.mergedServerEnvVars

    toEnvVarParams list =
      list >>= \(name, value) -> ["--env", name <> "=" <> value]

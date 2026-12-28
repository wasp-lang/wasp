module Wasp.Generator.WebAppGenerator.RunConfig
  ( makeEnvVars,
  )
where

import System.Environment (getExecutablePath)
import Wasp.Env (EnvVar)
import Wasp.Generator.WebAppGenerator.Common qualified as Common
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Util.Network.URI (showUri)

-- | The env vars that tell the web app where to run and how to reach the other
-- components. The web app also reads its own dotenv files and the inherited
-- environment: https://github.com/wasp-lang/wasp/issues/4739.
makeEnvVars :: ProjectRunConfig -> IO [EnvVar]
makeEnvVars config = do
  waspExePath <- getExecutablePath
  return
    [ (Common.serverUrlEnvVarName, showUri config.serverUrl),
      (Common.clientPortEnvVarName, show config.clientPort),
      (Common.waspExePathEnvVarName, waspExePath)
    ]

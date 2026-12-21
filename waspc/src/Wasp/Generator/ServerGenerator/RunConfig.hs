module Wasp.Generator.ServerGenerator.RunConfig
  ( makeEnvVars,
  )
where

import Wasp.Env (EnvVar)
import Wasp.Generator.ServerGenerator.Common qualified as Common
import Wasp.Project.Db.Dev (devDatabaseEnvVars)
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Util.Network.URI (showUri)

-- | The env vars that tell the app where to run, how it's reached, and which
-- database to use. The app also reads its own dotenv files and the inherited
-- environment: https://github.com/wasp-lang/wasp/issues/4739.
makeEnvVars :: ProjectRunConfig -> [EnvVar]
makeEnvVars config =
  [ (Common.clientUrlEnvVarName, showUri config.appUrl),
    (Common.serverUrlEnvVarName, showUri config.appUrl),
    (Common.serverPortEnvVarName, show config.port)
  ]
    ++ devDatabaseEnvVars config.databaseUrl

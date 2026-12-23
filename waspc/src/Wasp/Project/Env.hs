module Wasp.Project.Env
  ( readDotEnvServer,
    readDotEnvClient,
    warnIfTheDotEnvPresent,
    dotEnvServer,
    dotEnvClient,
  )
where

import StrongPath (Abs, Dir, File', Path', Rel, relfile)
import Wasp.Env (EnvVar, parseDotEnvFile)
import Wasp.Problem (problem)
import Wasp.Project.Common (CompileWarning, WaspProjectDir, findFileInWaspProjectDir)
import Wasp.Util.TextStyle (styleLiteral)

dotEnvServer :: Path' (Rel WaspProjectDir) File'
dotEnvServer = [relfile|.env.server|]

dotEnvClient :: Path' (Rel WaspProjectDir) File'
dotEnvClient = [relfile|.env.client|]

readDotEnvServer :: Path' Abs (Dir WaspProjectDir) -> IO [EnvVar]
readDotEnvServer waspDir = readDotEnvFileInWaspProjectDir waspDir dotEnvServer

readDotEnvClient :: Path' Abs (Dir WaspProjectDir) -> IO [EnvVar]
readDotEnvClient waspDir = readDotEnvFileInWaspProjectDir waspDir dotEnvClient

-- | Checks if .env exists in wasp dir, and produces a warning if so.
-- We have this function because Wasp doesn't use ".env", but still user
-- might assume it does and then bother quite a bit trying to figure it out,
-- so this way we warn if they assume so.
warnIfTheDotEnvPresent :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe CompileWarning)
warnIfTheDotEnvPresent waspDir = (warningMessage <$) <$> findFileInWaspProjectDir waspDir [relfile|.env|]
  where
    warningMessage = problem $ "Wasp " ++ styleLiteral ".env" ++ " files should be named " ++ styleLiteral ".env.server" ++ " or " ++ styleLiteral ".env.client" ++ ", depending on their use."

-- Reads specified dotenv file and returns its values.
-- If file doesn't exist, returns an empty list.
-- If file can't be parsed, it will crash with an error.
readDotEnvFileInWaspProjectDir ::
  Path' Abs (Dir WaspProjectDir) ->
  Path' (Rel WaspProjectDir) File' ->
  IO [(String, String)]
readDotEnvFileInWaspProjectDir waspDir envFileInWaspDir = do
  findFileInWaspProjectDir waspDir envFileInWaspDir >>= \case
    Nothing -> return []
    Just envFile -> parseDotEnvFile envFile

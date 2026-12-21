module Wasp.Generator.WebAppGenerator.Common
  ( getBaseDir,
    getBasePath,
    clientPortEnvVarName,
  )
where

import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe)
import StrongPath (Abs, Dir, Path, Posix, absdirP)
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Client qualified as AS.App.Client
import Wasp.AppSpec.Valid (getApp)

getBaseDir :: AppSpec -> Path Posix Abs (Dir ())
getBaseDir spec = fromMaybe [absdirP|/|] maybeBaseDir
  where
    maybeBaseDir = SP.parseAbsDirP =<< (AS.App.Client.baseDir =<< (getApp spec).client)

-- | The base dir without the trailing slash, so it can go before a path. It's
-- empty when the app is served from the root.
getBasePath :: AppSpec -> String
getBasePath = dropWhileEnd (== '/') . SP.fromAbsDirP . getBaseDir

clientPortEnvVarName :: String
clientPortEnvVarName =
  -- Not prefixed with `WASP_` because many deployment platforms use this env.
  "PORT"

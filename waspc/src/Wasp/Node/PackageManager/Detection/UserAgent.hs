module Wasp.Node.PackageManager.Detection.UserAgent
  ( detectPackageManagerFromUserAgent,
    userAgentEnvVarName,

    -- * Exported for testing only
    parseUserAgentPackageManager,
  )
where

import System.Environment (lookupEnv)
import Wasp.Node.PackageManager.Detection.Common (Detection (..), DetectionSource (..))
import Wasp.Node.PackageManager.PackageManager (PackageManager, parsePackageManagerExecutableName)

-- | The package manager that launched Wasp, if any.
detectPackageManagerFromUserAgent :: IO (Maybe Detection)
detectPackageManagerFromUserAgent =
  fmap (`Detection` UserAgent) . (>>= parseUserAgentPackageManager) <$> lookupEnv userAgentEnvVarName

-- | Package managers set this for every process they spawn, such as package
-- scripts, @npx@, @pnpm dlx@ and @npm create@.
userAgentEnvVarName :: String
userAgentEnvVarName = "npm_config_user_agent"

-- | Reads the package manager a user agent starts with, like
-- @pnpm/9.13.2 npm/? node/v22.11.0 darwin arm64@.
parseUserAgentPackageManager :: String -> Maybe PackageManager
parseUserAgentPackageManager userAgent = case words userAgent of
  firstWord : _ -> parsePackageManagerExecutableName $ takeWhile (/= '/') firstWord
  [] -> Nothing

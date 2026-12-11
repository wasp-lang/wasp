module Wasp.Node.PackageManager.Detection
  ( UnsupportedPackageManager,
    detectProjectPackageManager,
    detectProjectPackageManagerOrDefault,
    detectInvokingPackageManager,
    getUnsupportedPackageManagerErrorMessage,
  )
where

import Control.Monad.Extra (firstJustM)
import Data.Either (fromRight)
import Data.List (intercalate)
import StrongPath (Abs, Dir, Path', fromAbsFile)
import Wasp.Node.PackageManager.Detection.Common (Detection (..), DetectionSource (..))
import Wasp.Node.PackageManager.Detection.ProjectFiles (detectPackageManagerFromProjectFiles)
import Wasp.Node.PackageManager.Detection.UserAgent (detectPackageManagerFromUserAgent)
import Wasp.Node.PackageManager.PackageManager (PackageManager (..), defaultPackageManager, supportedPackageManagers)
import Wasp.Project.Common (WaspProjectDir)

-- | A package manager that was detected, but that Wasp can't use.
newtype UnsupportedPackageManager = UnsupportedPackageManager Detection
  deriving (Eq, Show)

-- | Gives the package manager Wasp should use in an existing project.
--
-- Detects it from the files of the given Wasp project, then from its
-- workspace root (if any), then from the package manager that launched Wasp.
-- If none of them say anything, gives 'defaultPackageManager'.
--
-- Fails if Wasp doesn't support the detected package manager.
detectProjectPackageManager :: Path' Abs (Dir WaspProjectDir) -> IO (Either UnsupportedPackageManager PackageManager)
detectProjectPackageManager waspProjectDir =
  choosePackageManagerToUse <$> firstJustM id [detectPackageManagerFromProjectFiles waspProjectDir, detectPackageManagerFromUserAgent]

-- | For telling the user which command to run, where a wrong guess does less
-- harm than no command at all.
detectProjectPackageManagerOrDefault :: Path' Abs (Dir WaspProjectDir) -> IO PackageManager
detectProjectPackageManagerOrDefault waspProjectDir =
  fromRight defaultPackageManager <$> detectProjectPackageManager waspProjectDir

-- | Gives the package manager Wasp should use when there is no project yet,
-- for example when using @wasp new@.
--
-- Detects it from the package manager that launched Wasp. If that says
-- nothing, gives 'defaultPackageManager'.
--
-- Fails if Wasp doesn't support the detected package manager.
detectInvokingPackageManager :: IO (Either UnsupportedPackageManager PackageManager)
detectInvokingPackageManager = choosePackageManagerToUse <$> detectPackageManagerFromUserAgent

choosePackageManagerToUse :: Maybe Detection -> Either UnsupportedPackageManager PackageManager
choosePackageManagerToUse = \case
  Nothing -> Right defaultPackageManager
  Just detection
    | detection.packageManager `elem` supportedPackageManagers -> Right detection.packageManager
    | otherwise -> Left $ UnsupportedPackageManager detection

getUnsupportedPackageManagerErrorMessage :: UnsupportedPackageManager -> String
getUnsupportedPackageManagerErrorMessage (UnsupportedPackageManager detection) =
  "Wasp detected "
    ++ detection.packageManager.name
    ++ " from "
    ++ describeSource detection.source
    ++ ", but doesn't support it yet. Wasp supports "
    ++ intercalate ", " ((.name) <$> supportedPackageManagers)
    ++ "."
  where
    describeSource = \case
      PackageManagerField file -> "the packageManager field in " ++ fromAbsFile file
      DevEnginesField file -> "the devEngines field in " ++ fromAbsFile file
      ConfigFile file -> fromAbsFile file
      Lockfile file -> fromAbsFile file
      InstallMetadata file -> fromAbsFile file
      UserAgent -> "the command that started it"

module Wasp.Node.PackageManager.Detection
  ( DetectionWarning,
    detectProjectPackageManager,
    detectInvokingPackageManager,
  )
where

import Control.Monad.Extra (firstJustM)
import StrongPath (Abs, Dir, Path', fromAbsFile)
import Wasp.Node.PackageManager.Detection.Common (Detection (..), DetectionSource (..))
import Wasp.Node.PackageManager.Detection.ProjectFiles (detectPackageManagerFromProjectFiles)
import Wasp.Node.PackageManager.Detection.UserAgent (detectPackageManagerFromUserAgent)
import Wasp.Node.PackageManager.PackageManager (PackageManager, defaultPackageManager, packageManagerName, supportedPackageManagers)
import Wasp.Project.Common (WaspProjectDir)

type DetectionWarning = String

-- | Gives the package manager Wasp should use in an existing project.
--
-- Detects it from the files of the given Wasp project, then from its
-- workspace root (if any), then from the package manager that launched Wasp.
-- If none of them say anything, gives 'defaultPackageManager'.
--
-- If Wasp doesn't support the detected package manager, gives
-- 'defaultPackageManager' and a warning to show to the user.
detectProjectPackageManager :: Path' Abs (Dir WaspProjectDir) -> IO (PackageManager, Maybe DetectionWarning)
detectProjectPackageManager waspProjectDir =
  choosePackageManagerToUse <$> firstJustM id [detectPackageManagerFromProjectFiles waspProjectDir, detectPackageManagerFromUserAgent]

-- | Gives the package manager Wasp should use when there is no project yet,
-- for example when using @wasp new@.
--
-- Detects it from the package manager that launched Wasp. If that says
-- nothing, gives 'defaultPackageManager'.
--
-- If Wasp doesn't support the detected package manager, gives
-- 'defaultPackageManager' and a warning to show to the user.
detectInvokingPackageManager :: IO (PackageManager, Maybe DetectionWarning)
detectInvokingPackageManager = choosePackageManagerToUse <$> detectPackageManagerFromUserAgent

choosePackageManagerToUse :: Maybe Detection -> (PackageManager, Maybe DetectionWarning)
choosePackageManagerToUse = \case
  Nothing -> (defaultPackageManager, Nothing)
  Just detection
    | detection.packageManager `elem` supportedPackageManagers -> (detection.packageManager, Nothing)
    | otherwise -> (defaultPackageManager, Just $ unsupportedWarning detection)
  where
    unsupportedWarning detection =
      "Wasp detected "
        ++ packageManagerName detection.packageManager
        ++ " from "
        ++ describeSource detection.source
        ++ ", but doesn't support it yet. Wasp will use "
        ++ packageManagerName defaultPackageManager
        ++ " instead."

    describeSource = \case
      PackageManagerField file -> "the packageManager field in " ++ fromAbsFile file
      DevEnginesField file -> "the devEngines field in " ++ fromAbsFile file
      LockfileOrWorkspaceFile file -> fromAbsFile file
      InstallMetadata file -> fromAbsFile file
      UserAgent -> "the command that started it"

module Wasp.Node.PackageManager.Detection
  ( UnsupportedPackageManager,
    detectProjectPackageManager,
    detectInvokingPackageManager,
    getUnsupportedPackageManagerErrorMessage,
  )
where

import Control.Monad.Extra (firstJustM)
import Data.List (intercalate)
import StrongPath (Abs, Dir, Path', fromAbsFile)
import Wasp.Node.PackageManager.Detection.Common (Detection (..), DetectionSource (..))
import Wasp.Node.PackageManager.Detection.ProjectFiles (detectPackageManagerFromProjectFiles)
import Wasp.Node.PackageManager.Detection.UserAgent (detectPackageManagerFromUserAgent)
import Wasp.Node.PackageManager.PackageManager (PackageManager (..), defaultPackageManager, supportedPackageManagers)
import Wasp.Project.Common (WaspProjectDir)
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)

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
      PackageManagerField file -> "the " ++ styleLiteral "packageManager" ++ " field in " ++ describeFile file
      DevEnginesField file -> "the " ++ styleLiteral "devEngines" ++ " field in " ++ describeFile file
      ConfigFile file -> describeFile file
      Lockfile file -> describeFile file
      InstallMetadata file -> describeFile file
      UserAgent -> "the command that started it"

    describeFile = styleUserProvidedValue . fromAbsFile

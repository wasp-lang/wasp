{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.ExternalConfig.Npm.PackageJson
  ( PackageJson (..),
    Workspaces (..),
    DevEngines (..),
    DevEnginePackageManager (..),
    WaspConfig (..),
    getWorkspaceGlobs,
    DependenciesMap,
    PackageName,
    PackageVersion,
    getDependencies,
    getDevDependencies,
    getOverriddenDeps,
    PackageJsonFile,
    parsePackageJsonFile,
  )
where

import Data.Aeson (FromJSON, (.!=), (.:), (.:?))
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import Data.Map (Map)
import qualified Data.Map as M
import GHC.Generics (Generic)
import StrongPath (Abs, File, Path')
import Wasp.ExternalConfig.Npm.Dependency (Dependency)
import qualified Wasp.ExternalConfig.Npm.Dependency as D
import qualified Wasp.Util.IO as IOUtil

data PackageJson = PackageJson
  { name :: !(Maybe String),
    version :: !(Maybe String),
    dependencies :: !DependenciesMap,
    devDependencies :: !DependenciesMap,
    workspaces :: !(Maybe Workspaces),
    packageManager :: !(Maybe String),
    devEngines :: !(Maybe DevEngines),
    wasp :: !(Maybe WaspConfig)
  }
  deriving (Show)

instance FromJSON PackageJson where
  parseJSON = Aeson.withObject "PackageJson" $ \v ->
    PackageJson
      <$> v .:? "name"
      <*> v .:? "version"
      -- `dependencies` and `devDependencies` are both optional, so a missing
      -- field is read as an empty map rather than a parse error. This saves us
      -- from dealing with two "empty" states (Nothing + an empty map).
      <*> v .:? "dependencies" .!= M.empty
      <*> v .:? "devDependencies" .!= M.empty
      <*> v .:? "workspaces"
      <*> v .:? "packageManager"
      <*> v .:? "devEngines"
      <*> v .:? "wasp"

data Workspaces
  = -- | E.g. @"workspaces": ["apps/*"]@.
    WorkspacesArray ![String]
  | -- | E.g. @"workspaces": { "packages": ["apps/*"] }@.
    WorkspacesObject ![String]
  deriving (Show, Eq)

getWorkspaceGlobs :: Workspaces -> [String]
getWorkspaceGlobs = \case
  WorkspacesArray globs -> globs
  WorkspacesObject globs -> globs

instance FromJSON Workspaces where
  parseJSON = \case
    Aeson.Object v -> WorkspacesObject <$> v .:? "packages" .!= []
    value -> WorkspacesArray <$> Aeson.parseJSON value

-- | E.g. @"devEngines": { "packageManager": { "name": "pnpm" } }@.
-- The spec also allows a list of alternatives, in order of preference.
newtype DevEngines = DevEngines
  { packageManager :: [DevEnginePackageManager]
  }
  deriving (Show, Eq)

instance FromJSON DevEngines where
  parseJSON = Aeson.withObject "DevEngines" $ \v ->
    DevEngines . maybe [] (\(OneOrMany packageManagers) -> packageManagers) <$> v .:? "packageManager"

newtype DevEnginePackageManager = DevEnginePackageManager
  { name :: String
  }
  deriving (Show, Eq)

instance FromJSON DevEnginePackageManager where
  parseJSON = Aeson.withObject "DevEnginePackageManager" $ \v ->
    DevEnginePackageManager <$> v .: "name"

-- | A field that holds either one value or a list of them.
-- E.g. both @{ "name": "pnpm" }@ and @[{ "name": "pnpm" }, { "name": "npm" }]@ parse into a list.
newtype OneOrMany a = OneOrMany [a]

instance (FromJSON a) => FromJSON (OneOrMany a) where
  parseJSON = \case
    array@(Aeson.Array _) -> OneOrMany <$> Aeson.parseJSON array
    single -> OneOrMany . (: []) <$> Aeson.parseJSON single

-- | Configuration for Wasp-specific features in package.json.
data WaspConfig = WaspConfig
  { -- | Users can provide a map of dependencies they want to override. We
    -- require them to specify which existing Wasp-required version they want to
    -- override -- their desired version is instead defined in the
    -- `package.json#dependencies`. This ensures users consciously acknowledge
    -- they're deviating from tested versions, and must update their overrides
    -- when Wasp's requirements change.
    overriddenDeps :: !(Maybe DependenciesMap)
  }
  deriving (Show, Generic, FromJSON)

type DependenciesMap = Map PackageName PackageVersion

type PackageName = String

type PackageVersion = String

getDependencies :: PackageJson -> [Dependency]
getDependencies packageJson = D.fromList . M.toList $ dependencies packageJson

getDevDependencies :: PackageJson -> [Dependency]
getDevDependencies packageJson = D.fromList . M.toList $ devDependencies packageJson

getOverriddenDeps :: PackageJson -> [Dependency]
getOverriddenDeps pkgJson =
  maybe [] (D.fromList . M.toList) $ overriddenDeps =<< wasp pkgJson

class PackageJsonFile f

parsePackageJsonFile :: (PackageJsonFile f) => Path' Abs (File f) -> IO (Either String PackageJson)
parsePackageJsonFile packageJsonFile = do
  byteString <- IOUtil.readFileBytes packageJsonFile
  return $ first ("Error parsing the package.json file: " ++) $ Aeson.eitherDecode byteString

{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.ExternalConfig.Npm.PackageJson
  ( PackageJson (..),
    Workspaces (..),
    DevEngines (..),
    DevEnginePackageManager (..),
    WaspConfig (..),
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
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, explicitParseFieldMaybe)
import Data.Bifunctor (first)
import Data.Map (Map)
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)
import StrongPath (Abs, File, Path')
import Wasp.ExternalConfig.Npm.Dependency (Dependency)
import Wasp.ExternalConfig.Npm.Dependency qualified as D
import Wasp.Util.IO qualified as IOUtil
import Wasp.Util.TextStyle (styleLiteral)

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
    WorkspacesArray {globs :: ![String]}
  | -- | E.g. @"workspaces": { "packages": ["apps/*"] }@.
    WorkspacesObject {globs :: ![String]}
  deriving (Show, Eq)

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
    DevEngines . fromMaybe [] <$> explicitParseFieldMaybe parseOneOrMany v "packageManager"

newtype DevEnginePackageManager = DevEnginePackageManager
  { name :: String
  }
  deriving (Show, Eq)

instance FromJSON DevEnginePackageManager where
  parseJSON = Aeson.withObject "DevEnginePackageManager" $ \v ->
    DevEnginePackageManager <$> v .: "name"

-- | Reads a field that holds either one value or a list of them.
-- E.g. both @{ "name": "pnpm" }@ and @[{ "name": "pnpm" }, { "name": "npm" }]@ parse into a list.
parseOneOrMany :: (FromJSON a) => Aeson.Value -> Parser [a]
parseOneOrMany = \case
  array@(Aeson.Array _) -> Aeson.parseJSON array
  single -> (: []) <$> Aeson.parseJSON single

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
getDependencies packageJson = D.fromList . M.toList $ packageJson.dependencies

getDevDependencies :: PackageJson -> [Dependency]
getDevDependencies packageJson = D.fromList . M.toList $ packageJson.devDependencies

getOverriddenDeps :: PackageJson -> [Dependency]
getOverriddenDeps pkgJson =
  maybe [] (D.fromList . M.toList) $ overriddenDeps =<< pkgJson.wasp

class PackageJsonFile f

parsePackageJsonFile :: (PackageJsonFile f) => Path' Abs (File f) -> IO (Either String PackageJson)
parsePackageJsonFile packageJsonFile = do
  byteString <- IOUtil.readFileBytes packageJsonFile
  return $ first (("Error parsing the " ++ styleLiteral "package.json" ++ " file: ") ++) $ Aeson.eitherDecode byteString

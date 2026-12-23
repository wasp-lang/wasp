{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.ExternalConfig.Npm.PackageJson
  ( PackageJson (..),
    Workspaces (..),
    DevEngines (..),
    DevEnginePackageManager (..),
    DependenciesMap,
    PackageName,
    PackageVersion,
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
import StrongPath (Abs, File, Path')
import Wasp.Util.IO qualified as IOUtil

data PackageJson = PackageJson
  { name :: !(Maybe String),
    version :: !(Maybe String),
    dependencies :: !DependenciesMap,
    devDependencies :: !DependenciesMap,
    peerDependencies :: !DependenciesMap,
    workspaces :: !(Maybe Workspaces),
    packageManager :: !(Maybe String),
    devEngines :: !(Maybe DevEngines)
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
      <*> v .:? "peerDependencies" .!= M.empty
      <*> v .:? "workspaces"
      <*> v .:? "packageManager"
      <*> v .:? "devEngines"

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

-- | E.g. @"devEngines": { "packageManager": { "name": "pnpm", "version": "^12.0.0" } }@.
-- The spec also allows a list of alternatives, in order of preference.
newtype DevEngines = DevEngines
  { packageManager :: [DevEnginePackageManager]
  }
  deriving (Show, Eq)

instance FromJSON DevEngines where
  parseJSON = Aeson.withObject "DevEngines" $ \v ->
    DevEngines . fromMaybe [] <$> explicitParseFieldMaybe parseOneOrMany v "packageManager"

data DevEnginePackageManager = DevEnginePackageManager
  { name :: !String,
    versionRange :: !(Maybe String)
  }
  deriving (Show, Eq)

instance FromJSON DevEnginePackageManager where
  parseJSON = Aeson.withObject "DevEnginePackageManager" $ \v ->
    DevEnginePackageManager
      <$> v .: "name"
      <*> v .:? "version"

-- | Reads a field that holds either one value or a list of them.
-- E.g. both @{ "name": "pnpm" }@ and @[{ "name": "pnpm" }, { "name": "npm" }]@ parse into a list.
parseOneOrMany :: (FromJSON a) => Aeson.Value -> Parser [a]
parseOneOrMany = \case
  array@(Aeson.Array _) -> Aeson.parseJSON array
  single -> (: []) <$> Aeson.parseJSON single

type DependenciesMap = Map PackageName PackageVersion

type PackageName = String

type PackageVersion = String

class PackageJsonFile f

parsePackageJsonFile :: (PackageJsonFile f) => Path' Abs (File f) -> IO (Either String PackageJson)
parsePackageJsonFile packageJsonFile = do
  byteString <- IOUtil.readFileBytes packageJsonFile
  return $ first ("Error parsing the package.json file: " ++) $ Aeson.eitherDecode byteString

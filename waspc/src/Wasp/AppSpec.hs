{-# LANGUAGE TypeApplications #-}

module Wasp.AppSpec
  ( AppSpec (..),
    Decl,
    getDecls,
    takeDecls,
    Ref,
    refName,
    getActions,
    getQueries,
    getClientActions,
    getClientQueries,
    getOperations,
    getMcpTools,
    getApis,
    getEntities,
    getPages,
    getRoutes,
    getJobs,
    resolveRef,
    getApp,
    getApiNamespaces,
    getCruds,
    userNodeVersionRange,
    isProduction,
    isDevelopment,
  )
where

import Data.List (find)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import StrongPath (Abs, Dir, File, Path', Rel)
import Wasp.AppSpec.Action (Action)
import Wasp.AppSpec.Api (Api)
import Wasp.AppSpec.ApiNamespace (ApiNamespace)
import Wasp.AppSpec.App (App)
import Wasp.AppSpec.Core.Decl (Decl, takeDecls)
import Wasp.AppSpec.Core.IsDecl (IsDecl (declName))
import Wasp.AppSpec.Core.Ref (Ref, refName)
import Wasp.AppSpec.Crud (Crud)
import Wasp.AppSpec.Entity (Entity)
import Wasp.AppSpec.Expose (McpTool)
import Wasp.AppSpec.Job (Job)
import Wasp.AppSpec.Operation (Operation)
import qualified Wasp.AppSpec.Operation as AS.Operation
import Wasp.AppSpec.Page (Page)
import Wasp.AppSpec.Query (Query)
import Wasp.AppSpec.Route (Route)
import Wasp.Env (EnvVar)
import Wasp.ExternalConfig.Npm.PackageJson (PackageJson)
import Wasp.Node.Version (oldestWaspSupportedNodeVersion)
import qualified Wasp.Project.BuildType as BuildType
import Wasp.Project.Common (SrcTsConfigFile, WaspProjectDir)
import Wasp.Project.Db.Migrations (DbMigrationsDir)
import qualified Wasp.Psl.Ast.Schema as Psl.Schema
import qualified Wasp.SemanticVersion as SV

-- | AppSpec is the main/central intermediate representation (IR) of the whole Wasp compiler,
-- describing the web app specification with all the details needed to generate it.
-- It is standalone and de-coupled from other parts of the compiler and knows nothing about them,
-- instead other parts are using it: Analyzer produces AppSpec while Generator consumes it.
--
-- IMPORTANT: Do not change this data structure without updating the AppSpec in
-- packages/spec/src/appSpec.ts. That module is a TypeScript mirror
-- implementation of AppSpec's FromJSON.
data AppSpec = AppSpec
  { -- | List of declarations like App, Page, Route, ... that describe the web app.
    decls :: [Decl],
    -- | Parsed Prisma schema file.
    prismaSchema :: Psl.Schema.Schema,
    -- | The contents of the package.json file found in the root directory of the wasp project.
    packageJson :: PackageJson,
    -- | Absolute path to the directory containing the wasp project.
    waspProjectDir :: Path' Abs (Dir WaspProjectDir),
    migrationsDir :: Maybe (Path' Abs (Dir DbMigrationsDir)),
    -- | Env variables to be provided to the server only during the development.
    devEnvVarsServer :: [EnvVar],
    -- | Env variables to be provided to the client only during the development.
    devEnvVarsClient :: [EnvVar],
    buildType :: BuildType.BuildType,
    -- | The contents of the optional user Dockerfile found in the root of the wasp project source.
    userDockerfileContents :: Maybe Text,
    srcTsConfigPath :: Path' (Rel WaspProjectDir) (File SrcTsConfigFile)
  }

getDecls :: (IsDecl a) => AppSpec -> [a]
getDecls = takeDecls . decls

getEntities :: AppSpec -> [Entity]
getEntities = getDecls

getQueries :: AppSpec -> [Query]
getQueries = getDecls

getActions :: AppSpec -> [Action]
getActions = getDecls

-- | Actions with an HTTP route and a client export (see 'AS.Operation.isExposedToClient').
getClientActions :: AppSpec -> [Action]
getClientActions = filter (AS.Operation.isExposedToClient . AS.Operation.ActionOp) . getActions

-- | Queries with an HTTP route and a client export (see 'AS.Operation.isExposedToClient').
getClientQueries :: AppSpec -> [Query]
getClientQueries = filter (AS.Operation.isExposedToClient . AS.Operation.QueryOp) . getQueries

getOperations :: AppSpec -> [Operation]
getOperations spec =
  map AS.Operation.QueryOp (getQueries spec)
    <> map AS.Operation.ActionOp (getActions spec)

-- | The operations exposed as MCP tools (`expose.mcp`), with their tool config.
getMcpTools :: AppSpec -> [(Operation, McpTool)]
getMcpTools spec =
  [(op, tool) | op <- getOperations spec, Just tool <- [AS.Operation.getMcpTool op]]

getApis :: AppSpec -> [Api]
getApis = getDecls

getApiNamespaces :: AppSpec -> [ApiNamespace]
getApiNamespaces = getDecls

getCruds :: AppSpec -> [Crud]
getCruds = getDecls

getPages :: AppSpec -> [Page]
getPages = getDecls

getRoutes :: AppSpec -> [Route]
getRoutes = getDecls

getJobs :: AppSpec -> [Job]
getJobs = getDecls

getApp :: [Decl] -> Maybe App
getApp = listToMaybe . takeDecls @App

resolveRef :: (IsDecl d) => AppSpec -> Ref d -> d
resolveRef spec ref =
  fromMaybe
    ( error $
        "Failed to resolve declaration reference: "
          ++ refName ref
          ++ "."
          ++ " This should never happen, as Analyzer should ensure all references in AppSpec are valid."
    )
    $ find ((== refName ref) . declName)
    $ getDecls spec

-- This is the node version range that user expects his code to work on.
-- TODO: Once user will be able to specify package.json, extract this range from
--   `engines` field in package.json.
--   In the meantime, we determine it based on the oldest node version that Wasp supports.
userNodeVersionRange :: AppSpec -> SV.Range
userNodeVersionRange _ = SV.backwardsCompatibleWith oldestWaspSupportedNodeVersion

isProduction :: AppSpec -> Bool
isProduction spec = buildType spec == BuildType.Production

isDevelopment :: AppSpec -> Bool
isDevelopment spec = buildType spec == BuildType.Development

module Fixtures.AppSpec where

import qualified Data.Map as M
import qualified Data.Set as S
import Fixtures.Paths (systemSPRoot)
import NeatInterpolation (trimming)
import StrongPath (relfile)
import qualified StrongPath as SP
import qualified Util.Prisma as Util
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Wasp as AS.Wasp
import qualified Wasp.ExternalConfig.Npm.PackageJson as Npm.PackageJson
import qualified Wasp.Generator.NpmWorkspaces as NW
import qualified Wasp.Project.BuildType as BuildType
import qualified Wasp.Psl.Ast.Schema as Psl.Schema
import qualified Wasp.Version as WV

basicApp :: AS.App.App
basicApp =
  AS.App.App
    { AS.App.name = "TestApp",
      AS.App.wasp = AS.Wasp.Wasp {AS.Wasp.version = "^" ++ show WV.waspVersion},
      AS.App.title = "Test App",
      AS.App.deployment = Nothing,
      AS.App.db = Nothing,
      AS.App.server = Nothing,
      AS.App.client = Nothing,
      AS.App.auth = Nothing,
      AS.App.head = Nothing,
      AS.App.emailSender = Nothing,
      AS.App.webSocket = Nothing,
      AS.App.mcp = Nothing
    }

basicAppSpec :: AS.AppSpec
basicAppSpec =
  AS.AppSpec
    { AS.decls = [],
      AS.prismaSchema = basicPrismaSchema,
      AS.waspProjectDir = systemSPRoot SP.</> [SP.reldir|test/|],
      AS.packageJson =
        Npm.PackageJson.PackageJson
          { Npm.PackageJson.name = Just "testApp",
            Npm.PackageJson.version = Nothing,
            Npm.PackageJson.dependencies = M.empty,
            Npm.PackageJson.devDependencies = M.empty,
            Npm.PackageJson.workspaces = Just $ Npm.PackageJson.WorkspacesArray $ S.toList NW.requiredWorkspaceGlobs,
            Npm.PackageJson.packageManager = Nothing,
            Npm.PackageJson.devEngines = Nothing,
            Npm.PackageJson.wasp = Nothing
          },
      AS.buildType = BuildType.Development,
      AS.migrationsDir = Nothing,
      AS.devEnvVarsClient = [],
      AS.devEnvVarsServer = [],
      AS.userDockerfileContents = Nothing,
      AS.srcTsConfigPath = [relfile|tsconfig.json|]
    }

basicPrismaSchema :: Psl.Schema.Schema
basicPrismaSchema =
  Util.getPrismaSchema
    [trimming|
      datasource db {
        provider = "postgresql"
        url = env("DATABASE_URL")
      }
      generator client {
        provider = "prisma-client-js"
      }
    |]

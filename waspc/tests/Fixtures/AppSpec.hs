module Fixtures.AppSpec where

import Data.Map qualified as M
import Data.Set qualified as S
import Fixtures.Paths (systemSPRoot)
import NeatInterpolation (trimming)
import StrongPath (relfile)
import StrongPath qualified as SP
import Util.Prisma qualified as Util
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Wasp qualified as AS.Wasp
import Wasp.ExternalConfig.Npm.PackageJson qualified as Npm.PackageJson
import Wasp.Generator.NpmWorkspaces qualified as NW
import Wasp.Project.BuildType qualified as BuildType
import Wasp.Psl.Ast.Schema qualified as Psl.Schema
import Wasp.Version qualified as WV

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

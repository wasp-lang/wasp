module Fixtures.AppSpec where

import Data.Map qualified as M
import Fixtures.Paths (systemSPRoot)
import NeatInterpolation (trimming)
import StrongPath (relfile)
import StrongPath qualified as SP
import Util.Prisma qualified as Util
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.ExternalConfig.Npm.PackageJson qualified as Npm.PackageJson
import Wasp.Node.PackageManager (npmPackageManager)
import Wasp.Project.BuildType qualified as BuildType
import Wasp.Psl.Ast.Schema qualified as Psl.Schema

basicApp :: AS.App.App
basicApp =
  AS.App.App
    { AS.App.name = "TestApp",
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
      AS.userPackageJson = makeEmptyPackageJson "testApp",
      AS.waspPackageJson = makeEmptyPackageJson "@wasp/wasp",
      AS.packageManager = npmPackageManager,
      AS.buildType = BuildType.Development,
      AS.migrationsDir = Nothing,
      AS.devEnvVarsClient = [],
      AS.devEnvVarsServer = [],
      AS.userDockerfileContents = Nothing,
      AS.srcTsConfigPath = [relfile|tsconfig.json|]
    }

makeEmptyPackageJson :: String -> Npm.PackageJson.PackageJson
makeEmptyPackageJson packageName =
  Npm.PackageJson.PackageJson
    { Npm.PackageJson.name = Just packageName,
      Npm.PackageJson.dependencies = M.empty,
      Npm.PackageJson.devDependencies = M.empty,
      Npm.PackageJson.peerDependencies = M.empty,
      Npm.PackageJson.workspaces = Nothing,
      Npm.PackageJson.packageManager = Nothing,
      Npm.PackageJson.devEngines = Nothing,
      Npm.PackageJson.version = Nothing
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

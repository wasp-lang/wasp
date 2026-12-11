module Fixtures.AppSpec where

import qualified Data.Map as M
import Fixtures.Paths (systemSPRoot)
import NeatInterpolation (trimming)
import StrongPath (relfile)
import qualified StrongPath as SP
import qualified Util.Prisma as Util
import qualified Wasp.AppSpec as AS
import qualified Wasp.ExternalConfig.Npm.PackageJson as Npm.PackageJson
import Wasp.Node.PackageManager (npmPackageManager)
import qualified Wasp.Project.BuildType as BuildType
import qualified Wasp.Psl.Ast.Schema as Psl.Schema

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

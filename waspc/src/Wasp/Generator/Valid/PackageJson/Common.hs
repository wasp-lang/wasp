module Wasp.Generator.Valid.PackageJson.Common where

import Data.Map (Map)
import Data.Map qualified as M
import Wasp.AppSpec qualified as AS
import Wasp.ExternalConfig.Npm.Dependency qualified as D
import Wasp.ExternalConfig.Npm.PackageJson qualified as P
import Wasp.Generator.NpmDependencies qualified as N
import Wasp.Generator.ServerGenerator qualified as Server

type DependencySpecification = (P.PackageName, P.PackageVersion)

-- | List of dependencies that the user should NOT include in their package.json.
forbiddenUserDeps :: [P.PackageName]
forbiddenUserDeps =
  [ -- The `wasp` package is used in the `workspaces` field of the user's package.json.
    -- It shouldn't be listed as a dependency so it's not overwritten.
    "wasp"
  ]

-- | TODO(#4824): Once the optional dependencies move to the user's project, the
-- generated server lists none, so this check and `wasp.overriddenDeps` go away.
--
-- The dependencies of the generated server, regular and dev. If the user's
-- package.json lists one of them too, it must use the same version, so npm
-- installs one copy.
getGeneratedServerDeps :: AS.AppSpec -> Map P.PackageName P.PackageVersion
getGeneratedServerDeps spec =
  M.fromListWithKey dedupeVersions serverDeps
  where
    serverDeps = getAllDepsFromPackage (Server.npmDepsFromWasp spec).fromWasp

    dedupeVersions pkgName v1 v2
      | v1 == v2 = v1
      | otherwise =
          -- This should never happen, as we never require two different
          -- versions of the same package. If it does, it's an internal error.
          error $
            "Internal error: Found two different versions for required package "
              ++ show pkgName
              ++ ": "
              ++ show v1
              ++ " /= "
              ++ show v2
              ++ ". This should never happen."

    getAllDepsFromPackage :: N.NpmDepsForPackage -> [DependencySpecification]
    getAllDepsFromPackage pkg =
      concatMap
        (\getDeps -> D.toPair <$> getDeps pkg)
        [ N.dependencies,
          N.devDependencies
        ]

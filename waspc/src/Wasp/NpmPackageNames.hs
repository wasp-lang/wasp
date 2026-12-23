-- | The names of the npm packages Wasp publishes. A Wasp project depends on
-- \@wasp/wasp, which brings the others at its own version.
module Wasp.NpmPackageNames
  ( waspNpmPackageName,
    waspCliNpmPackageName,
    waspSpecNpmPackageName,
    waspMcpNpmPackageName,
  )
where

waspNpmScope :: String
waspNpmScope = "@wasp/"

waspNpmPackageName :: String
waspNpmPackageName = waspNpmScope ++ "wasp"

waspCliNpmPackageName :: String
waspCliNpmPackageName = waspNpmScope ++ "cli"

waspSpecNpmPackageName :: String
waspSpecNpmPackageName = waspNpmScope ++ "spec"

waspMcpNpmPackageName :: String
waspMcpNpmPackageName = waspNpmScope ++ "mcp"

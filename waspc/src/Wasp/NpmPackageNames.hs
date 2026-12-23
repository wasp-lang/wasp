-- | The names of the npm packages Wasp publishes, and how a project imports
-- them. A Wasp project depends on \@wasp/wasp, which brings the others at its
-- own version.
module Wasp.NpmPackageNames
  ( waspNpmPackageName,
    waspCliNpmPackageName,
    waspSpecImportSpecifier,
    waspMcpNpmPackageName,
  )
where

waspNpmScope :: String
waspNpmScope = "@wasp/"

waspNpmPackageName :: String
waspNpmPackageName = waspNpmScope ++ "wasp"

waspCliNpmPackageName :: String
waspCliNpmPackageName = waspNpmScope ++ "cli"

-- | What a project imports the Wasp Spec through. It is a TypeScript alias for
-- the \@wasp/spec package, which comes with \@wasp/wasp.
waspSpecImportSpecifier :: String
waspSpecImportSpecifier = "wasp/spec"

waspMcpNpmPackageName :: String
waspMcpNpmPackageName = waspNpmScope ++ "mcp"

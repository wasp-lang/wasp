module Wasp.Generator.DepVersions
  ( prismaVersionRange,
    superjsonVersionRange,
    typescriptVersionRange,
    reactVersionRange,
    reactDomVersionRange,
    reactTypesVersionRange,
    reactDomTypesVersionRange,
    reactRouterVersionRange,
    reactQueryVersionRange,
    expressVersionRange,
    expressTypesVersionRange,
    viteVersionRange,
    dotenvVersionRange,
    kyVersionRange,
    nodeTypesVersionRange,
  )
where

import Wasp.Generator.DepVersions.Catalog (catalogVersionRange)
import qualified Wasp.SemanticVersion as SV

-- If you change the Prisma version, also update
-- `data/Generator/templates/sdk/wasp/prisma-runtime-library.d.ts` to match it.
prismaVersionRange :: SV.Range
prismaVersionRange = [catalogVersionRange|prisma|]

superjsonVersionRange :: SV.Range
superjsonVersionRange = [catalogVersionRange|superjson|]

typescriptVersionRange :: SV.Range
typescriptVersionRange = [catalogVersionRange|typescript|]

-- `react` and `react-dom` must always have the same version range.
reactVersionRange :: SV.Range
reactVersionRange = [catalogVersionRange|react|]

-- Must be the same as `reactVersionRange`.
reactDomVersionRange :: SV.Range
reactDomVersionRange = [catalogVersionRange|react-dom|]

-- Its major version must match the major version of `reactVersionRange`.
reactTypesVersionRange :: SV.Range
reactTypesVersionRange = [catalogVersionRange|@types/react|]

-- Its major version must match the major version of `reactVersionRange`.
reactDomTypesVersionRange :: SV.Range
reactDomTypesVersionRange = [catalogVersionRange|@types/react-dom|]

reactRouterVersionRange :: SV.Range
reactRouterVersionRange = [catalogVersionRange|react-router|]

reactQueryVersionRange :: SV.Range
reactQueryVersionRange = [catalogVersionRange|@tanstack/react-query|]

expressVersionRange :: SV.Range
expressVersionRange = [catalogVersionRange|express|]

expressTypesVersionRange :: SV.Range
expressTypesVersionRange = [catalogVersionRange|@types/express|]

viteVersionRange :: SV.Range
viteVersionRange = [catalogVersionRange|vite|]

dotenvVersionRange :: SV.Range
dotenvVersionRange = [catalogVersionRange|dotenv|]

kyVersionRange :: SV.Range
kyVersionRange = [catalogVersionRange|ky|]

-- Its major version must match the major version of Wasp's lowest supported
-- Node version (`Wasp.Node.Version.oldestWaspSupportedNodeVersion`, see
-- `/.node-version`).
nodeTypesVersionRange :: SV.Range
nodeTypesVersionRange = [catalogVersionRange|@types/node|]

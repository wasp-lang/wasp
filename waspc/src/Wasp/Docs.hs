module Wasp.Docs
  ( versionedWaspDocsUrl,
  )
where

import qualified Wasp.SemanticVersion as SV
import Wasp.Version (waspVersion)

waspDocsUrl :: String
waspDocsUrl = "https://wasp.sh/docs"

-- | The URL of a page in the docs of this Wasp version
versionedWaspDocsUrl :: String -> String
versionedWaspDocsUrl pagePath = waspDocsUrl ++ "/" ++ docsVersion ++ "/" ++ pagePath
  where
    -- The docs have one version per Wasp minor version, e.g. `0.27`.
    -- Keep in sync with @web/README.md#whenhow-do-we-create-new-version-of-docs-from-current-docs@.
    docsVersion = show (SV.major waspVersion) ++ "." ++ show (SV.minor waspVersion)

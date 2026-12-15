module Wasp.Version (waspVersion) where

import Data.Version qualified as DV
import Paths_waspc qualified
import Wasp.SemanticVersion qualified as SV

waspVersion :: SV.Version
waspVersion = case Paths_waspc.version of
  DV.Version [major, minor, patch] _ -> SV.releaseVersion (toEnum major) (toEnum minor) (toEnum patch)
  _ -> error "This should never happen. Wasp binary version must have exactly three digits, but it doesn't."

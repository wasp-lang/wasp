module Wasp.AppSpec.Inspectable
  ( InspectableAppSpec (..),
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Inspectable (Inspectable (..), InspectionEntry (InspectionEntry))
import Wasp.SemanticVersion qualified as SV

data InspectableAppSpec = InspectableAppSpec
  { getAppSpec :: AS.AppSpec,
    -- | The Wasp version that analyzed the app spec.
    getWaspVersion :: SV.Version
  }

instance ToJSON InspectableAppSpec where
  toJSON (InspectableAppSpec spec waspVersion) =
    object
      [ "waspVersion" .= show waspVersion,
        "dbSystem" .= ASV.getValidDbSystem spec,
        "decls" .= spec.decls
      ]

instance Inspectable InspectableAppSpec where
  inspect (InspectableAppSpec spec waspVersion) =
    InspectionEntry
      "Spec"
      [ ("Version", show waspVersion),
        ("Database", show (ASV.getValidDbSystem spec))
      ]
      : concatMap inspect spec.decls

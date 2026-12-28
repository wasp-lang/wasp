module Wasp.AppSpec.Inspectable
  ( InspectableAppSpec (..),
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (nub, sortOn)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Inspectable (Inspectable (..), InspectionEntry (..))
import Wasp.Version (waspVersion)

newtype InspectableAppSpec
  = InspectableAppSpec {getAppSpec :: AS.AppSpec}

instance ToJSON InspectableAppSpec where
  toJSON (InspectableAppSpec spec) =
    object
      [ "waspVersion" .= show waspVersion,
        "dbSystem" .= ASV.getValidDbSystem spec,
        "decls" .= spec.decls
      ]

instance Inspectable InspectableAppSpec where
  inspect (InspectableAppSpec spec) =
    InspectionEntry
      "Spec"
      [ ("Version", show waspVersion),
        ("Database", show (ASV.getValidDbSystem spec))
      ]
      : sortEntriesPerHeading (concatMap inspect spec.decls)
    where
      sortEntriesPerHeading :: [InspectionEntry] -> [InspectionEntry]
      sortEntriesPerHeading entries =
        concatMap (\h -> sortOn firstColumnValue $ filter ((== h) . heading) entries) headings
        where
          headings = nub $ map heading entries

      firstColumnValue :: InspectionEntry -> String
      firstColumnValue entry = case entry.datapoints of
        ((_, value) : _) -> value
        [] -> ""

{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.DevStatus.Urls
  ( DevUrls (..),
    makeDevUrls,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Network.URI (URI)
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Project.RunConfig (ProjectRunConfig (..))
import Wasp.Util.Network.URI (showUri)

data DevUrls = DevUrls
  { client :: URI,
    server :: URI
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON)

instance Inspectable DevUrls where
  inspect devUrls =
    [ InspectionEntry
        "URLs"
        [ ("Client", showUri devUrls.client),
          ("Server", showUri devUrls.server)
        ]
    ]

makeDevUrls :: ProjectRunConfig -> DevUrls
makeDevUrls projectRunConfig =
  DevUrls
    { client = projectRunConfig.clientUrl,
      server = projectRunConfig.serverUrl
    }

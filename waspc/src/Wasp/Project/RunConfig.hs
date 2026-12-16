module Wasp.Project.RunConfig
  ( ProjectRunConfig (..),
    makeLocalUrl,
  )
where

import Network.Socket (PortNumber)
import Network.URI (URI (..), URIAuth (..), escapeURIString, isUnescapedInURIComponent)
import StrongPath (Abs, Dir, Path, Posix)
import StrongPath qualified as SP

-- | URLs used to reach each component and ports on which they listen.
-- These can differ when a component runs behind a proxy.
data ProjectRunConfig = ProjectRunConfig
  { clientUrl :: URI,
    serverUrl :: URI,
    clientPort :: PortNumber,
    serverPort :: PortNumber,
    -- | Connection URL of the database Wasp provides to the app. 'Nothing'
    -- when the app is expected to get its database from its own environment.
    databaseUrl :: Maybe String
  }
  deriving (Show, Eq)

-- | The URL under which a component listening on the given port is reachable
-- on this machine.
makeLocalUrl :: PortNumber -> Maybe (Path Posix Abs (Dir ())) -> URI
makeLocalUrl port path =
  URI
    { uriScheme = "http:",
      uriAuthority = Just $ URIAuth "" "localhost" (":" ++ show port),
      uriPath = maybe "" (escapeURIString isAllowedInPath . SP.fromAbsDirP) path,
      uriQuery = "",
      uriFragment = ""
    }
  where
    isAllowedInPath c = c == '/' || isUnescapedInURIComponent c

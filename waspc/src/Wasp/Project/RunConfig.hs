module Wasp.Project.RunConfig
  ( ProjectRunConfig (..),
    makeLocalUrl,
  )
where

import Network.Socket (PortNumber)
import Network.URI (URI (..), URIAuth (..))
import StrongPath (Abs, Dir, Path, Posix)
import StrongPath qualified as SP
import Wasp.Util.Network.URI (escapeUriPath)

data ProjectRunConfig = ProjectRunConfig
  { -- | The URL used to reach the app: its pages and its server. Its port can
    -- be different from the one the app listens on, e.g. behind a proxy.
    appUrl :: URI,
    port :: PortNumber,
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
      uriPath = maybe "" (escapeUriPath . SP.fromAbsDirP) path,
      uriQuery = "",
      uriFragment = ""
    }

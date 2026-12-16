module Wasp.Util.Network.URI
  ( showUri,
    escapeUriPath,
  )
where

import Network.URI (URI, escapeURIString, isUnreserved, uriToString)

showUri :: URI -> String
showUri uri = uriToString id uri ""

-- | Percent-encodes a URI path so it is safe to put in 'uriPath'.
-- network-uri has no path-specific helper: 'isUnescapedInURI' leaves '?' and '#'
-- unescaped (which starts a query or fragment), while 'isUnescapedInURIComponent'
-- also escapes '/', '@', ':', and '+' which are valid in URL paths.
escapeUriPath :: String -> String
escapeUriPath = escapeURIString isUnescapedInPath
  where
    -- Unreserved chars plus '/' and other characters allowed in URL path segments.
    isUnescapedInPath c = isUnreserved c || c `elem` ("!$&'()*+,;=:@/" :: String)

module Wasp.Util.Network.URI
  ( showUri,
    escapeUriPath,
  )
where

import Data.Char (isHexDigit)
import Network.URI (URI, escapeURIChar, isUnreserved, uriToString)

showUri :: URI -> String
showUri uri = uriToString id uri ""

-- | Percent-encodes a URI path so it is safe to put in 'uriPath', matching how
-- browsers and Vite handle paths: existing @%HH@ escapes are kept as-is, while
-- spaces, bare @%@ signs, and query/fragment delimiters are encoded.
--
-- network-uri has no path-specific helper: 'isAllowedInURI' leaves '?' and '#'
-- unescaped (which starts a query or fragment) and allows bare '%', while
-- 'isUnescapedInURIComponent' also escapes '/', '@', ':', and '+' which are
-- valid in URL paths.
escapeUriPath :: String -> String
escapeUriPath [] = []
-- Preserve existing %HH escapes (like JS's `new URL`), so pre-encoded paths aren't double-encoded.
escapeUriPath ('%' : h1 : h2 : rest)
  | isHexDigit h1 && isHexDigit h2 = '%' : h1 : h2 : escapeUriPath rest
escapeUriPath (c : rest) = escapeURIChar isUnescapedInPath c ++ escapeUriPath rest
  where
    -- Unreserved chars plus '/' and other characters allowed in URL path segments.
    isUnescapedInPath ch = isUnreserved ch || ch `elem` ("!$&'()*+,;=:@/" :: String)

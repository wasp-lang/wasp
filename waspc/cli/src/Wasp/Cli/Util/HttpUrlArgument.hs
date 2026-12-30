module Wasp.Cli.Util.HttpUrlArgument
  ( httpUrlParser,
    parseHttpUrl,
  )
where

import Data.Either (isRight)
import Data.Maybe (isJust)
import Network.URI (URI (..), URIAuth (..), parseAbsoluteURI)
import Options.Applicative qualified as Opt
import Wasp.Cli.Util.PortArgument (parsePort)
import Wasp.Util (isBlank)
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)

httpUrlParser :: String -> String -> Opt.Parser URI
httpUrlParser optionName helpText =
  Opt.option
    (Opt.eitherReader parseHttpUrl)
    ( Opt.long optionName
        <> Opt.metavar "URL"
        <> Opt.help helpText
    )

-- | Parses an absolute http(s) URL with a host, and without a query or a
-- fragment.
parseHttpUrl :: String -> Either String URI
parseHttpUrl input | isBlank input = Left $ "the URL can't be empty, it must start with " ++ styleUserProvidedValue "http://" ++ " or " ++ styleUserProvidedValue "https://"
parseHttpUrl input = case parseAbsoluteURI input of
  Nothing -> Left $ styleUserProvidedValue input ++ " is not a valid absolute URL"
  Just uri
    | uriScheme uri `notElem` ["http:", "https:"] -> Left $ styleUserProvidedValue input ++ " must start with " ++ styleUserProvidedValue "http://" ++ " or " ++ styleUserProvidedValue "https://"
    | not (hasHost uri) -> Left $ styleUserProvidedValue input ++ " must contain a host"
    | not (hasValidPort uri) -> Left $ styleUserProvidedValue input ++ " has an invalid port, it must be between " ++ styleLiteral "1" ++ " and " ++ styleLiteral "65535"
    | not (null $ uriQuery uri) || not (null $ uriFragment uri) -> Left $ styleUserProvidedValue input ++ " must not contain a query or a fragment"
    | otherwise -> Right uri
  where
    hasHost uri = isJust $ uriAuthority uri >>= nonEmpty . uriRegName
    nonEmpty "" = Nothing
    nonEmpty s = Just s

    -- `network-uri` follows the URI RFC (3986), which allows a port with any
    -- number of digits, so we check it with the same rules as the port options.
    hasValidPort uri = case uriPort <$> uriAuthority uri of
      Just (':' : digits) -> isRight $ parsePort digits
      _ -> True

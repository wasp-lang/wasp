module Wasp.Node.Internal
  ( parseVersionFromCommandOutput,
  )
where

import Text.Parsec qualified as P
import Wasp.SemanticVersion qualified as SV
import Wasp.Util (isBlank, trim)
import Wasp.Util.TextStyle (styleUserProvidedValue)

type ErrorMessage = String

parseVersionFromCommandOutput :: String -> Either ErrorMessage SV.Version
parseVersionFromCommandOutput commandOutput =
  case findAndParseVersion commandOutput of
    Left parseError -> Left $ makeFailedToParseVersionErrorMessage parseError
    Right version -> Right version
  where
    findAndParseVersion = P.parse versionParser ""
    versionParser = skipAnyCharTillMatch SV.versionParser
    skipAnyCharTillMatch p = P.manyTill P.anyChar (P.lookAhead $ P.try p) >> p

    makeFailedToParseVersionErrorMessage parseError
      | isBlank commandOutput = "Wasp failed to parse a version, because the command printed nothing.\n"
      | otherwise =
          unlines
            [ "Wasp failed to parse version from string " ++ styleUserProvidedValue (trim commandOutput) ++ ".",
              show parseError
            ]

module Wasp.Cli.Util.EnvVarArgument
  ( EnvVarArgument (..),
    envVarArgumentFileParser,
    envVarArgumentLiteralParser,
    envVarFromString,
  )
where

import Options.Applicative qualified as Opt
import Wasp.Cli.Util.PathArgument (FilePathArgument, filePathReader)
import Wasp.Env (EnvVar)
import Wasp.Util (isBlank)
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)

data EnvVarArgument
  = EnvVarArgumentFile FilePathArgument
  | EnvVarArgumentLiteral EnvVar
  deriving (Show, Eq)

-- | Defines the parser for a flag that takes a file path argument and returns
-- an FilePathArgument that can be later parsed.
-- e.g. `--client-env-file path/to/file.env`.
envVarArgumentFileParser :: String -> String -> Opt.Parser EnvVarArgument
envVarArgumentFileParser fileOptionName helpText =
  EnvVarArgumentFile
    <$> Opt.option
      filePathReader
      ( Opt.long fileOptionName
          <> Opt.metavar "FILE_PATH"
          <> Opt.help helpText
          <> Opt.action "file"
      )

-- | Defines the parser for a flag that takes a "NAME=VALUE" argument and
-- returns an EnvVar.
-- e.g. `--client-env GOOGLE_KEY=1234`.
envVarArgumentLiteralParser :: Char -> String -> String -> Opt.Parser EnvVarArgument
envVarArgumentLiteralParser shortOptionName longOptionName helpText =
  EnvVarArgumentLiteral
    <$> Opt.option
      (Opt.eitherReader envVarFromString)
      ( Opt.long longOptionName
          <> Opt.short shortOptionName
          <> Opt.metavar "NAME=VALUE"
          <> Opt.help helpText
      )

-- | Converts a string to an EnvVar, throwing an error if the string is not in
-- the correct format. The input format is expected to be "NAME=VALUE".
envVarFromString :: String -> Either String EnvVar
envVarFromString var | isBlank var = Left $ "the environment variable can't be empty, it " ++ envVarFormatRule
envVarFromString var =
  case break (== '=') var of
    ([], _) -> failure
    (name, '=' : value) -> Right (name, value)
    _ -> failure
  where
    failure = Left $ "the environment variable " ++ envVarFormatRule ++ ": " ++ styleUserProvidedValue var

envVarFormatRule :: String
envVarFormatRule = "must be in the format " ++ styleLiteral "NAME=VALUE"

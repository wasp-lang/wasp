module Wasp.Cli.Command.BuildStart.ArgumentsParser
  ( buildStartArgsParser,
    BuildStartArgs (..),
  )
where

import Data.Maybe (fromMaybe)
import Network.Socket (PortNumber)
import Network.URI (URI)
import Options.Applicative qualified as Opt
import Wasp.Cli.Command.Dev.ArgumentsParser (clientUrlParser, ignoredServerPortParser, ignoredServerUrlParser)
import Wasp.Cli.ProjectRunConfig (defaultDevPort)
import Wasp.Cli.Util.EnvVarArgument (EnvVarArgument, envVarArgumentFileParser, envVarArgumentLiteralParser)
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Cli.Util.PortArgument (portParser)

data BuildStartArgs = BuildStartArgs
  { clientPort :: PortNumber,
    serverPort :: Maybe PortNumber,
    clientUrl :: Maybe URI,
    serverUrl :: Maybe URI,
    clientEnvVars :: [EnvVarArgument],
    serverEnvVars :: [EnvVarArgument]
  }

buildStartArgsParser :: ArgsParser BuildStartArgs
buildStartArgsParser =
  ArgsParser "wasp build start" $
    BuildStartArgs
      <$> clientPortParser
      <*> Opt.optional ignoredServerPortParser
      <*> Opt.optional clientUrlParser
      <*> Opt.optional ignoredServerUrlParser
      <*> environmentVariableParsersForComponent 'c' "client"
      <*> environmentVariableParsersForComponent 's' "server"
  where
    clientPortParser =
      fromMaybe defaultDevPort
        <$> Opt.optional
          (portParser "client-port" ("Port to run the app on (default: " ++ show defaultDevPort ++ ")"))

    environmentVariableParsersForComponent shortOptionName name =
      liftA2
        (<>)
        (envVarInlinesParserForComponent shortOptionName name)
        (envVarFilesParserForComponent name)

    envVarInlinesParserForComponent shortOptionName name =
      Opt.many $
        envVarArgumentLiteralParser
          shortOptionName -- e.g. 'c', for "-c"
          (name ++ "-env") -- e.g. "--client-env"
          ("Set an environment variable for the " ++ name ++ " (can be used multiple times)")

    envVarFilesParserForComponent name =
      Opt.many $
        envVarArgumentFileParser
          (name ++ "-env-file") -- e.g. "--client-env-file"
          ("Load environment variables for the " ++ name ++ " from a file (can be used multiple times)")

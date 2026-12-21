module Wasp.Cli.Command.Dev.ArgumentsParser
  ( DevArgs (..),
    devArgsParser,
    clientUrlParser,
    ignoredServerPortParser,
    ignoredServerUrlParser,
  )
where

import Network.Socket (PortNumber)
import Network.URI (URI)
import Options.Applicative qualified as Opt
import Wasp.Cli.DevDb.ArgumentsParser (DevDbOptions, devDbOptionsParser)
import Wasp.Cli.Util.HttpUrlArgument (httpUrlParser)
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Cli.Util.PortArgument (portParser)

data DevArgs = DevArgs
  { clientPort :: Maybe PortNumber,
    serverPort :: Maybe PortNumber,
    clientUrl :: Maybe URI,
    serverUrl :: Maybe URI,
    devDbOptions :: DevDbOptions
  }
  deriving (Eq, Show)

devArgsParser :: ArgsParser DevArgs
devArgsParser =
  ArgsParser "wasp dev" $
    DevArgs
      <$> Opt.optional (portParser "client-port" "Port to run the app on")
      <*> Opt.optional ignoredServerPortParser
      <*> Opt.optional clientUrlParser
      <*> Opt.optional ignoredServerUrlParser
      <*> devDbOptionsParser

clientUrlParser :: Opt.Parser URI
clientUrlParser = httpUrlParser "client-url" "URL at which the app is reachable"

-- | See 'Wasp.Cli.ProjectRunConfig.warnAboutRemovedServerOptions'.
ignoredServerPortParser :: Opt.Parser PortNumber
ignoredServerPortParser = portParser "server-port" "Ignored, the server runs on the client's port"

ignoredServerUrlParser :: Opt.Parser URI
ignoredServerUrlParser = httpUrlParser "server-url" "Ignored, the server is reachable at the client's URL"

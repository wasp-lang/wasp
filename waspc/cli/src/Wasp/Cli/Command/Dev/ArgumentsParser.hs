module Wasp.Cli.Command.Dev.ArgumentsParser
  ( DevArgs (..),
    devArgsParser,
  )
where

import Network.Socket (PortNumber)
import Network.URI (URI)
import qualified Options.Applicative as Opt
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
      <$> Opt.optional (portParser "client-port" "Port to run the client on")
      <*> Opt.optional (portParser "server-port" "Port to run the server on")
      <*> Opt.optional (httpUrlParser "client-url" "URL at which the client is reachable")
      <*> Opt.optional (httpUrlParser "server-url" "URL at which the server is reachable")
      <*> devDbOptionsParser

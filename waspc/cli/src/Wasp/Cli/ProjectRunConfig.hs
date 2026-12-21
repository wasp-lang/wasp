module Wasp.Cli.ProjectRunConfig
  ( defaultDevPort,
    makeDefaultDevProjectRunConfig,
    makeDevProjectRunConfig,
    makeProjectRunConfig,
    showRunConfigUrls,
    warnAboutRemovedServerOptions,
  )
where

import Control.Monad (unless)
import Data.Maybe (catMaybes, fromMaybe, maybeToList)
import Network.Socket (PortNumber)
import Network.URI (URI)
import Wasp.AppSpec (AppSpec)
import Wasp.Cli.Command (Command)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Generator.WebAppGenerator.Common qualified as WebAppG
import Wasp.Message qualified as Msg
import Wasp.Project.Db.Dev (findDevDatabaseUrl)
import Wasp.Project.RunConfig (ProjectRunConfig (..), makeLocalUrl)
import Wasp.Util.Network.URI (showUri)

defaultDevPort :: PortNumber
defaultDevPort = 3000

makeDefaultDevProjectRunConfig :: AppSpec -> IO ProjectRunConfig
makeDefaultDevProjectRunConfig appSpec =
  makeDevProjectRunConfig appSpec defaultDevPort Nothing

-- | Run config for the app in development, which connects it to the dev
-- database Wasp manages, if there is one.
makeDevProjectRunConfig :: AppSpec -> PortNumber -> Maybe URI -> IO ProjectRunConfig
makeDevProjectRunConfig appSpec port customUrl =
  makeProjectRunConfig appSpec port customUrl <$> findDevDatabaseUrl appSpec

-- | Builds the run config from the port the app listens on, optionally, a
-- custom URL to use instead of @http://localhost:<port>@, and optionally, the
-- database Wasp provides to the app.
makeProjectRunConfig :: AppSpec -> PortNumber -> Maybe URI -> Maybe String -> ProjectRunConfig
makeProjectRunConfig appSpec port customUrl databaseUrl =
  ProjectRunConfig
    { appUrl = fromMaybe (makeLocalAppUrl appSpec port) customUrl,
      port,
      databaseUrl
    }

showRunConfigUrls :: AppSpec -> ProjectRunConfig -> String
showRunConfigUrls appSpec config =
  unlines $
    showUrl config.appUrl localUrl
      : maybeToList (showDatabaseUrl <$> config.databaseUrl)
  where
    localUrl = makeLocalAppUrl appSpec config.port

    showUrl url localUrl' =
      concat
        [ " ℹ App: ",
          showUri url,
          if url /= localUrl' then " (local: " ++ showUri localUrl' ++ ")" else ""
        ]

    showDatabaseUrl url = " ℹ Managed dev database: " ++ url

makeLocalAppUrl :: AppSpec -> PortNumber -> URI
makeLocalAppUrl appSpec port = makeLocalUrl port (Just $ WebAppG.getBaseDir appSpec)

-- | The server used to run on its own port and URL. Now the app has one of
-- each, so we still accept the old options, but tell the user we ignore them.
warnAboutRemovedServerOptions :: (Maybe PortNumber, Maybe URI) -> Command ()
warnAboutRemovedServerOptions (serverPort, serverUrl) =
  unless (null usedOptions)
    $ cliSendMessageC
    $ Msg.Warning "Ignoring the server's options"
    $ "The client and the server now run together, on the client's port and URL, so Wasp ignores "
      ++ unwords usedOptions
      ++ ". Use --client-port and --client-url instead."
  where
    usedOptions =
      catMaybes
        [ "--server-port" <$ serverPort,
          "--server-url" <$ serverUrl
        ]

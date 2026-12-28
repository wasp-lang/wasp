module Wasp.Cli.Command.Show.Status
  ( statusShowSubcommand,
    StatusReport (..),
  )
where

import Control.Monad.Except (throwError)
import Data.Aeson (ToJSON (..), Value, object, (.=))
import Wasp.Cli.Command (Command, CommandError (..))
import Wasp.Cli.Command.Show.Subcommand (ShowSubcommand (..))
import Wasp.Cli.DevStatus (DevStatus (..), DevUrls (..), GeneratedAppStatus (..))
import Wasp.Cli.DevStatus qualified as DevStatus
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))
import Wasp.Util.Network.URI (showUri)

statusShowSubcommand :: ShowSubcommand
statusShowSubcommand =
  ShowSubcommand
    { name = "status",
      description = "Information about the running `wasp dev` session.",
      getData = StatusReport <$> getDevStatus
    }

getDevStatus :: Command DevStatus
getDevStatus =
  DevStatus.readDevStatus >>= maybe (throwError noDevSessionError) return
  where
    noDevSessionError = CommandError "No dev session running" "`wasp dev` is not running for this project."

-- | User-facing presentation of 'DevStatus' for `wasp show status` and
-- `wasp show status --json`.
newtype StatusReport = StatusReport DevStatus
  deriving (Show, Eq)

instance ToJSON StatusReport where
  toJSON (StatusReport devStatus) =
    object
      [ "pid" .= devStatus.pid,
        "compilation" .= compilationJson devStatus.generatedApp,
        "client" .= clientJson devStatus.urls,
        "server" .= serverJson devStatus.urls
      ]
    where
      compilationJson :: GeneratedAppStatus -> Value
      compilationJson = \case
        Compiling -> object ["status" .= ("Compiling" :: String)]
        UpToDate -> object ["status" .= ("UpToDate" :: String)]
        CompilationFailed -> object ["status" .= ("Failed" :: String)]

      clientJson :: Maybe DevUrls -> Value
      clientJson maybeUrls = object ["url" .= ((.client) <$> maybeUrls)]

      serverJson :: Maybe DevUrls -> Value
      serverJson maybeUrls = object ["url" .= ((.server) <$> maybeUrls)]

instance Inspectable StatusReport where
  inspect (StatusReport devStatus) =
    [ compilationRow devStatus.generatedApp,
      clientRow devStatus.urls,
      serverRow devStatus.urls
    ]
    where
      compilationRow :: GeneratedAppStatus -> InspectionEntry
      compilationRow = \case
        Compiling -> componentRow "Compilation" "Compiling" Nothing
        UpToDate -> componentRow "Compilation" "Up to date" Nothing
        CompilationFailed -> componentRow "Compilation" "Failed" Nothing

      clientRow :: Maybe DevUrls -> InspectionEntry
      clientRow maybeUrls = componentRow "Client" "-" (showUri . (.client) <$> maybeUrls)

      serverRow :: Maybe DevUrls -> InspectionEntry
      serverRow maybeUrls = componentRow "Server" "-" (showUri . (.server) <$> maybeUrls)

      componentRow :: String -> String -> Maybe String -> InspectionEntry
      componentRow component status maybeDetails =
        InspectionEntry "Dev status" $
          [("Component", component), ("Status", status)]
            ++ maybe [] (\details -> [("Details", details)]) maybeDetails

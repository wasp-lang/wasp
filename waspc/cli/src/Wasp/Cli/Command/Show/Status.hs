module Wasp.Cli.Command.Show.Status
  ( statusShowSubcommand,
    StatusReport (..),
  )
where

import Control.Monad.Except (throwError)
import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.Aeson.Types (Pair)
import System.Exit (ExitCode (..))
import Wasp.Cli.Command (Command, CommandError (..))
import Wasp.Cli.Command.Show.Subcommand (ShowSubcommand (..))
import Wasp.Cli.DevStatus (DevStatus (..), DevUrls (..), GeneratedAppStatus (..), isServerUpToDate)
import Wasp.Cli.DevStatus qualified as DevStatus
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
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
        "server" .= serverJson devStatus
      ]
    where
      compilationJson :: GeneratedAppStatus -> Value
      compilationJson = \case
        Compiling -> object ["status" .= ("Compiling" :: String)]
        UpToDate _ -> object ["status" .= ("UpToDate" :: String)]
        CompilationFailed -> object ["status" .= ("Failed" :: String)]

      clientJson :: Maybe DevUrls -> Value
      clientJson maybeUrls = object ["url" .= ((.client) <$> maybeUrls)]

      serverJson :: DevStatus -> Value
      serverJson status =
        object $
          ("url" .= ((.server) <$> status.urls))
            : serverStatusPairs status.server
            ++ ["upToDate" .= isServerUpToDate status]

      serverStatusPairs :: ServerStatus -> [Pair]
      serverStatusPairs = \case
        ServerRunning _ -> ["status" .= ("Running" :: String)]
        ServerUpdating -> ["status" .= ("Updating" :: String)]
        ServerDown downReason -> ("status" .= ("Down" :: String)) : serverDownReasonPairs downReason

      serverDownReasonPairs :: ServerDownReason -> [Pair]
      serverDownReasonPairs = \case
        ServerCompilationFailed -> ["reason" .= ("CompilationFailed" :: String)]
        ServerBundlingFailed -> ["reason" .= ("BundlingFailed" :: String)]
        ServerProcessExited ExitSuccess -> ["reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int)]
        ServerProcessExited (ExitFailure code) -> ["reason" .= ("ProcessExited" :: String), "exitCode" .= code]

instance Inspectable StatusReport where
  inspect (StatusReport devStatus) =
    [ compilationRow devStatus.generatedApp,
      clientRow devStatus.urls,
      serverRow devStatus
    ]
    where
      compilationRow :: GeneratedAppStatus -> InspectionEntry
      compilationRow = \case
        Compiling -> componentRow "Compilation" "Compiling" Nothing
        UpToDate _ -> componentRow "Compilation" "Up to date" Nothing
        CompilationFailed -> componentRow "Compilation" "Failed" Nothing

      clientRow :: Maybe DevUrls -> InspectionEntry
      clientRow maybeUrls = componentRow "Client" "-" (showUri . (.client) <$> maybeUrls)

      serverRow :: DevStatus -> InspectionEntry
      serverRow status = case status.server of
        ServerRunning _ ->
          componentRow "Server" "Running" $ runningServerDetails status
        ServerUpdating ->
          componentRow "Server" "Updating" Nothing
        ServerDown downReason ->
          componentRow "Server" "Down" $ Just $ showServerDownReason downReason

      runningServerDetails :: DevStatus -> Maybe String
      runningServerDetails status = case (showUri . (.server) <$> status.urls, isServerUpToDate status) of
        (Just url, True) -> Just url
        (Just url, False) -> Just $ url ++ " (out of date)"
        (Nothing, True) -> Nothing
        (Nothing, False) -> Just "out of date"

      showServerDownReason ServerCompilationFailed = "Compilation failed"
      showServerDownReason ServerBundlingFailed = "Bundling failed"
      showServerDownReason (ServerProcessExited ExitSuccess) = "Process exited"
      showServerDownReason (ServerProcessExited (ExitFailure code)) = "Process exited with code " ++ show code

      componentRow :: String -> String -> Maybe String -> InspectionEntry
      componentRow component status maybeDetails =
        InspectionEntry "Dev status" $
          [("Component", component), ("Status", status)]
            ++ maybe [] (\details -> [("Details", details)]) maybeDetails

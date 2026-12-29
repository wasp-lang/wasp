module Wasp.Cli.Command.Show.Status
  ( statusShowSubcommand,
    StatusReport (..),
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.List (intercalate)
import Data.Maybe (catMaybes)
import Wasp.Cli.Command (Command, CommandError (..), require)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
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
getDevStatus = do
  InWaspProject waspProjectDir <- require
  liftIO (DevStatus.readDevStatus waspProjectDir)
    >>= maybe (throwError noDevSessionError) return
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
        Compiling ->
          object ["status" .= ("Compiling" :: String)]
        UpToDate warnings ->
          object
            [ "status" .= ("UpToDate" :: String),
              "warnings" .= warnings
            ]
        CompilationFailed warnings errors ->
          object
            [ "status" .= ("Failed" :: String),
              "warnings" .= warnings,
              "errors" .= errors
            ]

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
      ++ diagnosticTables devStatus.generatedApp
    where
      compilationRow :: GeneratedAppStatus -> InspectionEntry
      compilationRow = \case
        Compiling -> componentRow "Compilation" "Compiling" Nothing
        UpToDate warnings -> componentRow "Compilation" "Up to date" $ formatDiagnosticSummary warnings []
        CompilationFailed warnings errors -> componentRow "Compilation" "Failed" $ formatDiagnosticSummary warnings errors

      formatDiagnosticSummary :: [a] -> [b] -> Maybe String
      formatDiagnosticSummary warnings errors =
        case catMaybes [formatCount (length errors) "error", formatCount (length warnings) "warning"] of
          [] -> Nothing
          parts -> Just $ intercalate ", " parts
        where
          formatCount 0 _ = Nothing
          formatCount 1 noun = Just $ "1 " ++ noun
          formatCount n noun = Just $ show n ++ " " ++ noun ++ "s"

      clientRow :: Maybe DevUrls -> InspectionEntry
      clientRow maybeUrls = componentRow "Client" "-" (showUri . (.client) <$> maybeUrls)

      serverRow :: Maybe DevUrls -> InspectionEntry
      serverRow maybeUrls = componentRow "Server" "-" (showUri . (.server) <$> maybeUrls)

      diagnosticTables :: GeneratedAppStatus -> [InspectionEntry]
      diagnosticTables Compiling = []
      diagnosticTables (UpToDate warnings) =
        diagnosticEntries "Compilation warnings" warnings
      diagnosticTables (CompilationFailed warnings errors) =
        diagnosticEntries "Compilation errors" errors
          ++ diagnosticEntries "Compilation warnings" warnings

      diagnosticEntries :: String -> [String] -> [InspectionEntry]
      diagnosticEntries heading =
        zipWith (\idx msg -> InspectionEntry heading [("#", show idx), ("Message", msg)]) [1 :: Int ..]

      componentRow :: String -> String -> Maybe String -> InspectionEntry
      componentRow component status maybeDetails =
        InspectionEntry "Dev status" $
          [("Component", component), ("Status", status)]
            ++ maybe [] (\details -> [("Details", details)]) maybeDetails

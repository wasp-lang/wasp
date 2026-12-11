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
import Wasp.Cli.DevStatus (DevStatus (..), GeneratedAppStatus (..), isServerUpToDate)
import qualified Wasp.Cli.DevStatus as DevStatus
import Wasp.Cli.DevStatus.Urls (DevUrls (..))
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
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
        "urls" .= devStatus.urls,
        "generatedApp" .= generatedAppJson devStatus.generatedApp,
        "server" .= object (serverPairs devStatus.server ++ ["upToDate" .= isServerUpToDate devStatus]),
        "database" .= (databaseJson <$> devStatus.database)
      ]
    where
      generatedAppJson :: GeneratedAppStatus -> String
      generatedAppJson Compiling = "Compiling"
      generatedAppJson (UpToDate _) = "UpToDate"
      generatedAppJson CompilationFailed = "CompilationFailed"

      databaseJson :: DbMigrationStatus -> Value
      databaseJson DbUpToDate = object ["status" .= ("UpToDate" :: String)]
      databaseJson (DbNeedsMigration reason) =
        object ["status" .= ("NeedsMigration" :: String), "reason" .= reason]
      databaseJson DbMigrationCheckFailed = object ["status" .= ("CheckFailed" :: String)]

      serverPairs :: ServerStatus -> [Pair]
      serverPairs = \case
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
    [ InspectionEntry "wasp dev" [("PID", show devStatus.pid)],
      InspectionEntry "Generated app" [("Status", showGeneratedAppStatus devStatus.generatedApp)],
      InspectionEntry "Server" $
        [ ("Status", showServerStatus devStatus.server),
          ("Up to date", if isServerUpToDate devStatus then "Yes" else "No")
        ]
          ++ serverDownReasonRows devStatus.server
    ]
      ++ maybe [] inspectDatabase devStatus.database
      ++ maybe [] inspectUrls devStatus.urls
    where
      inspectDatabase :: DbMigrationStatus -> [InspectionEntry]
      inspectDatabase DbUpToDate =
        [InspectionEntry "Database" [("Status", "Up to date")]]
      inspectDatabase (DbNeedsMigration reason) =
        [ InspectionEntry
            "Database"
            [ ("Status", "Needs migration"),
              ("Reason", showDbMigrationReason reason)
            ]
        ]
      inspectDatabase DbMigrationCheckFailed =
        [ InspectionEntry
            "Database"
            [ ("Status", "Check failed"),
              ("Reason", "Unable to verify database (run `wasp db migrate-dev`)")
            ]
        ]

      showDbMigrationReason reason = reasonText reason ++ " (run `wasp db migrate-dev`)"
        where
          reasonText SchemaChanged = "Schema changed"
          reasonText UnappliedMigrations = "Unapplied migrations"
          reasonText SchemaDiffersFromDb = "Schema does not match database"
          reasonText DbDoesNotExist = "Database has not been created yet"

      showGeneratedAppStatus Compiling = "Compiling"
      showGeneratedAppStatus (UpToDate _) = "Up to date"
      showGeneratedAppStatus CompilationFailed = "Compilation failed"

      showServerStatus (ServerRunning _) = "Running"
      showServerStatus ServerUpdating = "Updating"
      showServerStatus (ServerDown _) = "Down"

      serverDownReasonRows (ServerDown downReason) = [("Reason", showServerDownReason downReason)]
      serverDownReasonRows _ = []

      showServerDownReason ServerCompilationFailed = "Compilation failed"
      showServerDownReason ServerBundlingFailed = "Bundling failed"
      showServerDownReason (ServerProcessExited ExitSuccess) = "Process exited"
      showServerDownReason (ServerProcessExited (ExitFailure code)) = "Process exited with code " ++ show code

      inspectUrls :: DevUrls -> [InspectionEntry]
      inspectUrls devUrls =
        [ InspectionEntry
            "URLs"
            [ ("Client", showUri devUrls.client),
              ("Server", showUri devUrls.server)
            ]
        ]

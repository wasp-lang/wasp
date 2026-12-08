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
import Wasp.Cli.DevStatus (DevStatus (..), GeneratedAppStatus (..))
import qualified Wasp.Cli.DevStatus as DevStatus
import Wasp.Cli.DevStatus.Data (isServerUpToDate)
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))
import Wasp.Inspectable (Inspectable (inspect), InspectionEntry (InspectionEntry))

statusShowSubcommand :: ShowSubcommand
statusShowSubcommand =
  ShowSubcommand
    { name = "status",
      description = "Information about the running `wasp dev` session.",
      getData = StatusReport <$> getDevStatus
    }

getDevStatus :: Command DevStatus
getDevStatus =
  DevStatus.read >>= maybe (throwError noDevSessionError) return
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
        "generatedApp" .= devStatus.generatedApp,
        "server" .= object (serverPairs devStatus.server ++ ["upToDate" .= isServerUpToDate devStatus]),
        "database" .= (databaseJson <$> devStatus.database)
      ]
    where
      databaseJson :: DbMigrationStatus -> Value
      databaseJson DbUpToDate = object ["status" .= ("UpToDate" :: String)]
      databaseJson (DbNeedsMigration reason) =
        object ["status" .= ("NeedsMigration" :: String), "reason" .= dbMigrationReasonName reason]

      dbMigrationReasonName :: DbMigrationReason -> String
      dbMigrationReasonName SchemaChanged = "SchemaChanged"
      dbMigrationReasonName UnappliedMigrations = "UnappliedMigrations"
      dbMigrationReasonName SchemaDiffersFromDb = "SchemaDiffersFromDb"
      dbMigrationReasonName DbDoesNotExist = "DbDoesNotExist"
      dbMigrationReasonName CheckFailed = "CheckFailed"
      serverPairs :: ServerStatus -> [Pair]
      serverPairs = \case
        ServerRunning _ -> ["status" .= ("Running" :: String)]
        ServerUpdating -> ["status" .= ("Updating" :: String)]
        ServerDown downReason -> ("status" .= ("Down" :: String)) : downReasonPairs downReason

      downReasonPairs :: ServerDownReason -> [Pair]
      downReasonPairs = \case
        CompileFailed -> ["reason" .= ("CompileFailed" :: String)]
        BundleFailed -> ["reason" .= ("BundleFailed" :: String)]
        ProcessExited ExitSuccess -> ["reason" .= ("ProcessExited" :: String), "exitCode" .= (0 :: Int)]
        ProcessExited (ExitFailure code) -> ["reason" .= ("ProcessExited" :: String), "exitCode" .= code]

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
      ++ maybe [] inspect devStatus.urls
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

      showDbMigrationReason SchemaChanged = "Schema changed (run `wasp db migrate-dev`)"
      showDbMigrationReason UnappliedMigrations = "Unapplied migrations (run `wasp db migrate-dev`)"
      showDbMigrationReason SchemaDiffersFromDb = "Schema does not match database (run `wasp db migrate-dev`)"
      showDbMigrationReason DbDoesNotExist = "Database has not been created yet (run `wasp db migrate-dev`)"
      showDbMigrationReason CheckFailed = "Unable to verify database (run `wasp db migrate-dev`)"
      showGeneratedAppStatus Compiling = "Compiling"
      showGeneratedAppStatus UpToDate = "Up to date"
      showGeneratedAppStatus CompilationFailed = "Compilation failed"

      showServerStatus (ServerRunning _) = "Running"
      showServerStatus ServerUpdating = "Updating"
      showServerStatus (ServerDown _) = "Down"

      serverDownReasonRows (ServerDown downReason) = [("Reason", showServerDownReason downReason)]
      serverDownReasonRows _ = []

      showServerDownReason CompileFailed = "Compilation failed"
      showServerDownReason BundleFailed = "Bundling failed"
      showServerDownReason (ProcessExited ExitSuccess) = "Process exited"
      showServerDownReason (ProcessExited (ExitFailure code)) = "Process exited with code " ++ show code

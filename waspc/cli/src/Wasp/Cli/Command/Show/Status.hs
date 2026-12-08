module Wasp.Cli.Command.Show.Status
  ( statusShowSubcommand,
    StatusReport (..),
  )
where

import Control.Monad.Except (throwError)
import Data.Aeson (ToJSON (..), object, (.=))
import Wasp.Cli.Command (Command, CommandError (..))
import Wasp.Cli.Command.Show.Subcommand (ShowSubcommand (..))
import Wasp.Cli.DevStatus (DevStatus (..), DevUrls (..), GeneratedAppStatus (..))
import qualified Wasp.Cli.DevStatus as DevStatus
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
        "generatedApp" .= devStatus.generatedApp
      ]

instance Inspectable StatusReport where
  inspect (StatusReport devStatus) =
    [ InspectionEntry "wasp dev" [("PID", show devStatus.pid)],
      InspectionEntry "Generated app" [("Status", showGeneratedAppStatus devStatus.generatedApp)]
    ]
      ++ maybe [] inspectUrls devStatus.urls
    where
      showGeneratedAppStatus Compiling = "Compiling"
      showGeneratedAppStatus UpToDate = "Up to date"
      showGeneratedAppStatus CompilationFailed = "Compilation failed"

      inspectUrls :: DevUrls -> [InspectionEntry]
      inspectUrls devUrls =
        [ InspectionEntry
            "URLs"
            [ ("Client", showUri devUrls.client),
              ("Server", showUri devUrls.server)
            ]
        ]
